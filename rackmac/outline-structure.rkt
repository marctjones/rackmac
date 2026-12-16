#lang racket/base
;; Promote/Demote heading and Move Section Up/Down (#299, docs/UI-DESIGN.md "Promote / Demote
;; heading" and "Move Section Up / Down", docs/REPLAN.md E17.M2 outline-structure): reuse of
;; Outdent/Indent Lines (⌘[ / ⌘]) and Move Line Up/Down (⌥↑ / ⌥↓) when the caret is on a heading
;; line, bound ahead of those commands in markdown-mode's own keymap (rackmac/modes.rkt), the same
;; way md-lists.rkt's Enter/Tab/Shift-Tab are: outside a heading line, and outside Markdown
;; altogether, they fall through to the plain commands unchanged.
;;
;; The headings are the tab's structure's outline (buffer-api.rkt's buffer-structure and
;; structure-outline; TEXT-ENGINE-DESIGN §4.5, S4 #561), so the commands read the same parse in the
;; Source and Formatted views and on either engine, and make none of their own. Siblings and
;; subtrees come from md-outline.rkt's pure model, fed from that outline.
;;
;; Renumbering a heading's '#'s (or converting a setext underline) is handled by
;; rackmac-markdown's own `set-heading-level-edits` (the same operation Heading 1-3/Body Text use,
;; md-format.rkt), given the parsed document the Markdown structure holds; splicing a moved
;; section's text is one text-replacement edit. Both are applied through buffer-api.rkt's
;; replace-range! inside one call-with-edit-group, one undo step on either engine.
;;
;; The commands run on a tab whose structure is Markdown's. Today that is a Markdown note on text%
;; (the menus and keys are Markdown's, behind markdown-editable?); an engine tab whose Language has
;; Markdown's structure provider gets the same results from move-section! and retarget-headings!,
;; and their gates follow when Markdown opens in the engine (Wave F).
(require racket/class "buffer-api.rkt"
         racket/list
         "command.rkt" "editor.rkt" "md-view-commands.rkt" "md-outline.rkt"
         "../rackmac-markdown/main.rkt")
(provide markdown-structure move-section! retarget-headings!)

;; `b`'s structure when it is Markdown's, else #f.
(define (markdown-structure b)
  (and (text-buffer? b)
       (let ([st (buffer-structure b)])
         (and (eq? (structure-provider-name st) 'markdown) st))))

;; The outline md-outline.rkt's model reads: level and span per top-level heading.
(define (structure->outline st)
  (for/list ([h (in-list (structure-outline st))])
    (outline-heading (structure-heading-level h) (structure-heading-from h) (structure-heading-to h))))

;; Applies `edits` (sorted, non-overlapping, offsets into the old text) as one undo step: last
;; first, so earlier offsets stay valid.
(define (apply-edits! b edits)
  (call-with-edit-group
   (lambda ()
     (for ([e (in-list (reverse edits))])
       (replace-range! (edit-start e) (edit-end e) (edit-text e) b)))
   b))

;; ---- caret/selection -> heading(s) -------------------------------------------------------------

;; The heading (if any) whose own line(s) hold buffer position `pos`.
(define (heading-at-position b outline pos)
  (define p (sub1 (buffer-position->line pos b)))
  (for/or ([h (in-list outline)])
    (and (<= (sub1 (buffer-position->line (outline-heading-start h) b))
             p
             (sub1 (buffer-position->line (max (outline-heading-start h) (sub1 (outline-heading-end h))) b)))
         h)))

;; Paragraph range covered by the selection (mirrors commands.rkt's private `selected-lines`,
;; not exported: a selection ending at a line's very start does not count that line).
(define (selected-paragraphs b)
  (define s (buffer-selection-start b))
  (define e (buffer-selection-end b))
  (define e* (if (and (> e s) (= e (buffer-line-start (add1 (sub1 (buffer-position->line e b))) b))) (sub1 e) e))
  (values (sub1 (buffer-position->line s b)) (sub1 (buffer-position->line e* b))))

;; Every heading with a line inside the current selection -- a single heading when the caret is
;; simply on one (docs/REPLAN.md: "the heading containing the caret, or a selection spanning
;; headings").
(define (headings-in-selection b outline)
  (define-values (p1 p2) (selected-paragraphs b))
  (for/list ([h (in-list outline)]
             #:when (<= p1 (sub1 (buffer-position->line (outline-heading-start h) b)) p2))
    h))

;; ---- Promote / Demote ---------------------------------------------------------------------------

;; `h`'s new level moving `delta` (-1 promote, +1 demote), or #f at the boundary: H1 can't promote
;; past level 1, H6 can't demote past level 6. (0 is deliberately excluded even though
;; `set-heading-level-edits` accepts it -- that call makes body text, not "no lower heading level".)
(define (retarget-level h delta)
  (define lvl (+ (outline-heading-level h) delta))
  (and (<= 1 lvl 6) lvl))

;; Promote (delta -1) or Demote (+1) every heading in `b`'s selection; `fallback`, a command name,
;; runs when the selection holds none. `b`'s structure must be Markdown's.
(define (retarget-headings! b delta fallback)
  (define st (markdown-structure b))
  (define outline (structure->outline st))
  (define targets (headings-in-selection b outline))
  (define doc (structure-root st))
  (define edits
    (append*
     (for*/list ([h (in-list targets)] [lvl (in-value (retarget-level h delta))] #:when lvl)
       (set-heading-level-edits doc (outline-heading-start h) (outline-heading-start h) lvl))))
  (cond
    [(null? targets) (run-command fallback)]
    [(null? edits) (void)]            ; every targeted heading is already at the boundary
    [else
     (define-values (s e) (buffer-selection b))
     (define ns (map-position edits s 'after)) (define ne (map-position edits e 'before))
     (apply-edits! b edits)
     (set-buffer-selection! ns (max ns ne) b)]))

(define-command (promote-heading)
  #:title "Promote Heading" #:aliases ("promote heading" "outdent heading" "heading level up")
  #:help "Decrease the heading's level by one, or the editor's normal Outdent Lines elsewhere."
  #:when markdown-editable?
  (define b (current-buffer))
  (if (markdown-structure b) (retarget-headings! b -1 'outdent-lines) (run-command 'outdent-lines)))

(define-command (demote-heading)
  #:title "Demote Heading" #:aliases ("demote heading" "indent heading" "heading level down")
  #:help "Increase the heading's level by one, or the editor's normal Indent Lines elsewhere."
  #:when markdown-editable?
  (define b (current-buffer))
  (if (markdown-structure b) (retarget-headings! b 1 'indent-lines) (run-command 'indent-lines)))

;; ---- Move Section Up / Down -----------------------------------------------------------------

;; The sibling `h` would swap with in `dir` ('up or 'down), or #f (the top/bottom of its level).
(define (move-target outline h dir)
  (if (eq? dir 'up) (previous-sibling outline h) (next-sibling outline h)))

;; Move the section whose heading holds `b`'s caret past its sibling in `dir` ('up or 'down);
;; `fallback`, a command name, runs off a heading line. `b`'s structure must be Markdown's.
(define (move-section! b dir fallback)
  (define outline (structure->outline (markdown-structure b)))
  (define pos (buffer-selection-start b))
  (define h (heading-at-position b outline pos))
  (cond
    [(not h) (run-command fallback)]
    [else
     (define sib (move-target outline h dir))
     (when sib
       (define doc-end (buffer-length b))
       (define h-start (outline-heading-start h))
       (define h-end (heading-subtree-end outline h doc-end))
       (define-values (region-start mid region-end)
         (if (eq? dir 'up)
             (values (outline-heading-start sib) h-start h-end)
             (values h-start h-end (heading-subtree-end outline sib doc-end))))
       (define before-text (buffer-substring region-start mid b))
       ;; The section moving into the middle of the document must keep its own line to itself: it
       ;; only lacks a trailing newline when it was the document's last line (no final newline),
       ;; which is fine there but would otherwise glue it to what follows.
       (define after-raw (buffer-substring mid region-end b))
       (define after-text (if (regexp-match? #rx"\n$" after-raw) after-raw (string-append after-raw "\n")))
       (define delta (- pos h-start))                  ; caret's offset within h's own text
       (define new-caret (if (eq? dir 'up) (+ region-start delta) (+ region-start (string-length after-text) delta)))
       (apply-edits! b (list (edit region-start region-end (string-append after-text before-text))))
       (set-buffer-selection! new-caret new-caret b))]))

(define-command (move-section-up)
  #:title "Move Section Up" #:aliases ("move section up" "move heading up")
  #:help "Move this heading and its section above the previous one, or the editor's normal Move Line Up elsewhere."
  #:when markdown-editable?
  (define b (current-buffer))
  (if (markdown-structure b) (move-section! b 'up 'move-line-up) (run-command 'move-line-up)))

(define-command (move-section-down)
  #:title "Move Section Down" #:aliases ("move section down" "move heading down")
  #:help "Move this heading and its section below the next one, or the editor's normal Move Line Down elsewhere."
  #:when markdown-editable?
  (define b (current-buffer))
  (if (markdown-structure b) (move-section! b 'down 'move-line-down) (run-command 'move-line-down)))
