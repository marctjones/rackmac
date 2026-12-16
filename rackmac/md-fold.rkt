#lang racket/base
;; Collapse/Expand Section (#300 outline-fold, docs/UI-DESIGN.md §2.2 "v0.4 fold snip", §2.5): in the
;; Formatted view a section (a top-level heading's body, up to the next heading of the same or an
;; outer level) is swapped, outside undo, for ONE fold snip drawn as a dim "…" after the heading.
;; Like the checkbox (md-checkbox.rkt) the snip is a `source-snip<%>`: its `get-text` is the hidden
;; source and its count is the source's length (its grapheme count is 1), so positions are still
;; source offsets and save, copy, search, export and the parser read the full text (doc-text.rkt).
;;
;;  * What is hidden: from the end of the heading's own line(s) to the end of the section, keeping
;;    the newline that precedes the next heading (so that heading stays on its own line).
;;  * Caret: the caret never rests inside the snip (buffer.rkt moves it to the edge); folding with
;;    the caret in the section puts it at the end of the heading line, before the snip. A click on
;;    the snip, or Expand Section, puts the characters back.
;;  * Find: the find bar runs the 'reveal-range hook before it selects a match; any fold the match
;;    touches is expanded first, so the match is on screen.
;;  * Stale folds: after each restyle a fold whose heading is gone (edited, deleted) goes back to
;;    text, as do all folds in the Source view or another Language. Folds are not saved (the file
;;    is plain Markdown); the fold state lives only in the open document.
(require racket/class racket/gui/base racket/list
         "doc-text.rkt" "hook.rkt" "command.rkt" "editor.rkt" "md-style.rkt" "md-view.rkt"
         "md-view-commands.rkt" "md-outline.rkt" "document-kind.rkt"
         (rename-in "ui/tokens.rkt" [token color-token])
         ;; Markdown in the engine (F2): the commands below fold there too, by decorations
         (prefix-in engine: "text-engine/md-engine-folds.rkt"))
(provide fold-snip% fold-snip? fold-snips collapse-section! expand-section! expand-all-folds!
         reveal-range! section-fold-range)

;; ---- the snip ------------------------------------------------------------------------------

(define fold-snip-class
  (let ([c (make-object snip-class%)])
    (send c set-classname "rackmac:fold")
    (send c set-version 1)
    c))

(define fold-snip%
  (class* snip% (clickable-snip<%>)
    (init-field source)                       ; the hidden characters
    (init [(label* label) "…"])               ; what is drawn
    (init-field [pill? #t])                   ; boxed (a section's …), or a plain dim line
    (field [label label*])
    (super-new)
    (send this set-snipclass fold-snip-class)
    (send this set-char-and-grapheme-count (string-length source) 1)

    (define/public (get-source) source)
    (define/public (get-label) label)
    ;; 'section for what Collapse Section makes; md-front-matter.rkt's snips say otherwise
    (define/public (kind) 'section)
    ;; Put the hidden characters back for find (the snip's own idea of "shown"); see reveal-range!
    (define/public (reveal! b pos)
      (send b insert source pos (+ pos (string-length source)) #f))

    (define/override (get-text offset num [flattened? #f])
      (define n (string-length source))
      (substring source (min n offset) (min n (+ offset (max 0 num)))))
    (define/override (grapheme-position i [end? #f]) (if (<= i 0) 0 (string-length source)))
    (define/override (position-grapheme i) (if (< i (string-length source)) 0 1))
    (define/override (copy)
      (define c (new fold-snip% [source source] [label label]))
      (send c set-style (send this get-style))
      c)
    ;; Only undo or redo of an edit made before the snip existed reaches inside it; the pieces
    ;; are then plain text, and the next restyle drops a fold that has no heading.
    (define/override (split pos first second)
      (set-box! first (make-object string-snip% (substring source 0 pos)))
      (set-box! second (make-object string-snip% (substring source pos))))

    (define/public (click editor)
      (define pos (send editor get-snip-position this))
      (when pos (unfold! editor pos this)))

    ;; ---- drawing: a dim pill with the label, sitting on the heading's baseline ------------
    (define pad 6)
    (define (text-size dc)
      (define-values (w h d a) (send dc get-text-extent label (send (send this get-style) get-font)))
      (values w h d))
    (define/override (get-extent dc x y [w #f] [h #f] [descent #f] [space #f] [lspace #f] [rspace #f])
      (define-values (tw th td) (text-size dc))
      (when w (set-box! w (+ tw (if pill? (+ (* 2 pad) 4) 4))))
      (when h (set-box! h th))
      (when descent (set-box! descent td))
      (when space (set-box! space 0))
      (when lspace (set-box! lspace 0))
      (when rspace (set-box! rspace 0)))
    (define/override (draw dc x y left top right bottom dx dy caret)
      (define-values (tw th td) (text-size dc))
      (define old-pen (send dc get-pen))
      (define old-brush (send dc get-brush))
      (define old-font (send dc get-font))
      (define old-fg (send dc get-text-foreground))
      (define old-mode (send dc get-text-mode))
      (when pill?
        (send dc set-pen (color-token 'stroke) 1 'solid)
        (send dc set-brush (color-token 'surface) 'solid)
        (send dc draw-rounded-rectangle (+ x 2) (+ y 1) (+ tw (* 2 pad)) (- th 2) 4))
      (send dc set-font (send (send this get-style) get-font))
      (send dc set-text-foreground (color-token 'text-2))
      (send dc set-text-mode 'transparent)
      (send dc draw-text label (+ x 2 (if pill? pad 0)) y)
      (send dc set-text-mode old-mode)
      (send dc set-text-foreground old-fg)
      (send dc set-font old-font)
      (send dc set-brush old-brush)
      (send dc set-pen old-pen))))

(define (fold-snip? s) (is-a? s fold-snip%))

;; ---- finding folds and the section a heading owns -----------------------------------------

(define (formatted? b)
  (and (eq? (send b get-mode) 'markdown-mode) (not (eq? (markdown-view b) 'source))))

;; The fold snips of the document, as (pos . snip).
(define (fold-snips b #:kind [kind #f])
  (let loop ([s (send b find-first-snip)] [p 0] [acc '()])
    (if s
        (loop (send s next) (+ p (send s get-count)) (if (and (fold-snip? s) (or (not kind) (eq? kind (send s kind)))) (cons (cons p s) acc) acc))
        (reverse acc))))

;; The span a fold of heading `h` hides, as (cons start end), or #f when the section is empty:
;; from the end of the heading's line(s) to the section's end, less the newline before the next
;; heading so that heading keeps its own line.
(define (section-fold-range outline h doc-end)
  (define start (outline-heading-end h))
  (define sub-end (heading-subtree-end outline h doc-end))
  (define end (if (< sub-end doc-end) (sub1 sub-end) sub-end))
  (and (< start end) (cons start end)))

;; ---- fold and unfold, outside undo ------------------------------------------------------------

(define (unfold! b pos snip)
  (define style (send snip get-style))
  (define src (send snip get-source))
  (send b call-as-decoration
        (lambda ()
          (send b insert src pos (+ pos (send snip get-count)) #f)
          (send b change-style style pos (+ pos (string-length src)))))
  ;; the characters come back in one style; the parser styles them
  (render-markdown! b)
  (send b set-position pos pos))
(provide unfold!)

(define (fold! b range)
  (define s (car range))
  (define e (cdr range))
  (define src (send b document-text s e))
  (define here (send b find-snip s 'before))
  (define caret-in? (< s (send b get-start-position) (add1 e)))
  (send b call-as-decoration
        (lambda ()
          (define snip (new fold-snip% [source src]))
          (send snip set-style (send here get-style))
          (send b insert snip s e #f)))
  (when caret-in? (send b set-position s s)))

;; Every fold back to its characters (the Source view, another Language, leaving Markdown).
(define (expand-all-folds! b)
  (define have (fold-snips b #:kind 'section))
  (when (pair? have)
    (send b call-as-decoration
          (lambda ()
            (for ([h (in-list (reverse have))])   ; back to front: earlier positions stay valid
              (define snip (cdr h))
              (send b insert (send snip get-source) (car h) (+ (car h) (send snip get-count)) #f))))
    (render-markdown! b)))

;; ---- the commands' bodies ---------------------------------------------------------------------

(define (outline-of b) (document-outline (markdown-parser-document b)))

;; The deepest top-level heading whose section holds `pos`.
(define (heading-for outline pos doc-end)
  (for/last ([h (in-list outline)]
             #:when (and (<= (outline-heading-start h) pos)
                         (<= pos (heading-subtree-end outline h doc-end))))
    h))

;; Fold the section the caret is in. Returns #t when something was folded.
(define (collapse-section! b [pos (send b get-start-position)])
  (define doc (and (formatted? b) (markdown-parser-document b)))
  (cond
    [(not doc) #f]
    [else
     (define outline (document-outline doc))
     (define doc-end (send b last-position))
     (define h (heading-for outline pos doc-end))
     (define range (and h (section-fold-range outline h doc-end)))
     (cond
       [(not range) #f]
       [else
        ;; folds inside the section go back to text first, so the new fold holds all of it
        (for ([f (in-list (reverse (fold-snips b #:kind 'section)))]
              #:when (<= (car range) (car f) (cdr range)))
          (unfold-silently! b (car f) (cdr f)))
        (fold! b range)
        #t])]))

(define (unfold-silently! b pos snip)
  (send b call-as-decoration
        (lambda () (send b insert (send snip get-source) pos (+ pos (send snip get-count)) #f))))

;; Expand the fold on the caret's line (the heading's own), or the one the caret is next to.
(define (expand-section! b [pos (send b get-start-position)])
  (define para (send b position-paragraph pos))
  (define f (for/first ([f (in-list (fold-snips b #:kind 'section))]
                        #:when (= para (send b position-paragraph (car f))))
              f))
  (and f (begin (unfold! b (car f) (cdr f)) #t)))

;; Expand every fold that touches [start, end] (find is about to select a match there).
(define (reveal-range! b start end)
  (define hit (filter (lambda (f) (and (< (car f) end) (> (+ (car f) (send (cdr f) get-count)) start)))
                      (fold-snips b)))
  (when (pair? hit)
    (send b call-as-decoration
          (lambda ()
            (for ([f (in-list (reverse hit))]) (send (cdr f) reveal! b (car f)))))
    (render-markdown! b)))

;; ---- keeping folds in step with the text ------------------------------------------------------

;; A fold must sit directly after a top-level heading; one that does not (the heading was edited
;; away) goes back to text.
(define (drop-stale-folds! b . _)
  (define have (fold-snips b #:kind 'section))
  (when (and (pair? have) (not (send b is-locked?)))
    (define doc (and (formatted? b) (markdown-parser-document b)))
    (define ends (if doc (map outline-heading-end (document-outline doc)) '()))
    (define stale (filter (lambda (f) (not (memv (car f) ends))) have))
    (when (pair? stale)
      (send b call-as-decoration
            (lambda ()
              (for ([f (in-list (reverse stale))])
                (send b insert (send (cdr f) get-source) (car f) (+ (car f) (send (cdr f) get-count)) #f))))
      (render-markdown! b))))

(add-hook! 'document-restyled drop-stale-folds!)
(add-hook! 'reveal-range reveal-range!)
(add-hook! 'markdown-view-changed (lambda (b) (unless (formatted? b) (expand-all-folds! b))))
(add-hook! 'mode-changed (lambda (b) (unless (formatted? b) (expand-all-folds! b))))

;; ---- commands ---------------------------------------------------------------------------------

;; A Markdown note in the engine (Settings > Experimental; text-engine/md-engine-folds.rkt, F2): the
;; same commands fold there with decorations. The lead allowed this one change to this text% file
;; (TEXT-ENGINE-DESIGN §8, "F2 as built"); the text% path is as it was.
(define (engine-note?) (and (document-open?) (engine:engine-markdown-document? (current-document))))

(define-command (collapse-section)
  #:title "Collapse Section" #:menu "View" #:menu-order 26
  #:aliases ("collapse section" "fold section" "fold heading")
  #:help "Hide the body of the section the caret is in, leaving its heading and a … to click."
  #:keys/mac ("Mod-Alt-[")
  #:when (lambda () (or (markdown-editable?) (engine-note?)))
  (if (engine-note?) (engine:collapse-section! (current-document)) (collapse-section! (current-buffer))))

(define-command (expand-section)
  #:title "Expand Section" #:menu "View" #:menu-order 27
  #:aliases ("expand section" "unfold section" "unfold heading")
  #:help "Show the hidden body of the folded section on the caret's line."
  #:keys/mac ("Mod-Alt-]")
  #:when (lambda () (or (markdown-editable?) (engine-note?)))
  (if (engine-note?) (engine:expand-section! (current-document)) (expand-section! (current-buffer))))

;; Every section at once: in the engine only (text% is not extended; it is to be deleted, Wave G).
;; No keys of their own (no owner decision on them).
(define-command (collapse-all-sections)
  #:title "Collapse All Sections" #:menu "View" #:menu-order 28
  #:aliases ("collapse all" "fold all" "collapse all headings")
  #:help "Hide the body of every section, leaving the headings and a … to click on each."
  #:when engine-note?
  (engine:collapse-all-sections! (current-document)))

(define-command (expand-all-sections)
  #:title "Expand All Sections" #:menu "View" #:menu-order 29
  #:aliases ("expand all" "unfold all" "expand all headings")
  #:help "Show the hidden body of every folded section."
  #:when engine-note?
  (engine:expand-all-sections! (current-document)))
