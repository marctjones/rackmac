#lang racket/base
;; The Outline (#298 outline-panel; docs/UI-DESIGN.md §2.1, §2.5): heading extraction and
;; indentation (rackmac/headings.rkt), the painted depth-indented list (rackmac/ui/outline.rkt),
;; and the sidebar section (rackmac/library/sidebar.rkt, rackmac/library/outline.rkt) -- it
;; updates live as the text changes (the `headings-changed` hook), a click or Enter jumps
;; the caret, its selection follows the caret's section, and it is keyboard reachable like
;; Recent and Folders. Notes are driven through the editor-neutral API (rackmac/buffer-api.rkt), so
;; this runs on whichever editor Markdown opens in.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/runtime-path racket/class racket/gui/base racket/list
         "ui-harness.rkt"
         "../rackmac/headings.rkt" "../rackmac-markdown/main.rkt"
         (prefix-in md: (only-in "../rackmac-markdown/headings.rkt" document-headings doc-heading-level
                                 doc-heading-start doc-heading-end doc-heading-text))
         "../rackmac/ext/library/outline.rkt" "../rackmac/ext/library/sidebar.rkt"
         "../rackmac/ext/library/ui/outline.rkt" (only-in "../rackmac/ui/tokens.rkt" token-hex)
         "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/hook.rkt" "../rackmac/panel.rkt" "../rackmac/eval.rkt"
         (only-in "../rackmac/ext/markdown/md-view.rkt" set-markdown-view!)
         (only-in "../rackmac/buffer-api.rkt" insert-text replace-range! buffer-length
                  buffer-selection-start buffer-selection-end set-buffer-selection!))

;; Tags (a built-in extension's sidebar section since G3) sits between Folders and the Outline.
;; Every built-in as a plain module, here, after the window (rule 6: Library's modules are required above, so the
;; built-ins are too, never through the loader, which would make a second Library).
(define-runtime-path builtins "builtins.rkt")
(dynamic-require builtins #f)

;; ---- heading extraction and indentation (pure) -----------------------------------------------

;; The Markdown library's walk, as the core's doc-heading (the Outline's value type, every format's)
(define (headings-of text)
  (for/list ([h (in-list (md:document-headings (parse-document text)))])
    (doc-heading (md:doc-heading-level h) (md:doc-heading-start h) (md:doc-heading-end h) (md:doc-heading-text h))))
(define (levels+labels text) (map (lambda (h) (cons (doc-heading-level h) (doc-heading-text h))) (headings-of text)))

(test-case "every ATX level, in document order, with plain text"
  (check-equal? (levels+labels "# One\n\n## Two\n\n###### Six\n")
                '((1 . "One") (2 . "Two") (6 . "Six"))))

(test-case "setext headings (level 1 '===', level 2 '---')"
  (check-equal? (levels+labels "Title\n=====\n\nSubtitle\n--------\n")
                '((1 . "Title") (2 . "Subtitle"))))

(test-case "inline markup is stripped to plain text, but not hidden entirely"
  (check-equal? (levels+labels "## **Bold** and `code` and _emph_\n")
                '((2 . "Bold and code and emph"))))

(test-case "a heading with nothing after the hashes still has a span (label-for gives it a name)"
  (check-equal? (levels+labels "##\n\nParagraph\n") '((2 . ""))))

(test-case "headings nested in a block quote, list item or fenced block are not outline entries (#413: agrees with md-outline.rkt)"
  (check-equal? (levels+labels "# Top\n\n> ## Quoted\n\n- ## In a list item\n\n```\n## Fenced\n```\n\n## Next\n")
                '((1 . "Top") (2 . "Next"))))

(test-case "no headings: an empty list, not an error"
  (check-equal? (headings-of "Just a paragraph.\n") '()))

(test-case "start/end are the heading block's span, usable as buffer offsets"
  (define text "Intro\n\n## Section\n\nBody\n")
  (define h (car (headings-of text)))
  (check-equal? (substring text (doc-heading-start h) (doc-heading-end h)) "## Section"))

(test-case "outline-rows-for: one heading-row per heading, indented by level; empty doc gets the empty-state row"
  (define hs (headings-of "# A\n\n## B\n\n### C\n"))
  (define rows (for/list ([h (in-list hs)]) (heading-row (doc-heading-level h) (doc-heading-text h) h)))
  (check-equal? (map outline-row-level rows) '(1 2 3))
  (check-equal? (map outline-row-label rows) '("A" "B" "C"))
  (check-true (andmap outline-row-selectable? rows))
  (define empty-row (empty-outline-row empty-outline-text))
  (check-equal? (outline-row-level empty-row) 0)
  (check-false (outline-row-selectable? empty-row)))

;; ---- the painted list's layout: depth increases with level, indentation is monotone ----------

(define (slot-for lst row) (findf (lambda (s) (eq? (outline-slot-row s) row)) (send lst current-slots 240)))

(test-case "rows are indented by level: each deeper heading starts further right"
  (define rows (list (heading-row 1 "H1" 'a) (heading-row 3 "H3" 'b) (heading-row 2 "H2" 'c)))
  (define lst (new outline-list% [parent (new frame% [label "t"])]))
  (send lst set-rows! rows)
  (define xs (map (lambda (r) (outline-slot-text-x (slot-for lst r))) rows))
  (check-true (apply < (list (car xs) (caddr xs) (cadr xs))) "H1 < H2 < H3's left edge")
  (check-equal? (map outline-slot-depth (map (lambda (r) (slot-for lst r)) rows)) '(0 2 1)))

(test-case "the empty state does not indent (depth 0) and is not selectable"
  (define lst (new outline-list% [parent (new frame% [label "t"])]))
  (send lst set-rows! (list (empty-outline-row "No headings yet. Start a line with # to make one.")))
  (check-equal? (outline-slot-depth (car (send lst current-slots 240))) 0)
  (send lst on-char (new key-event% [key-code 'down]))
  (check-false (send lst get-selected) "nothing selectable to move to"))

;; ---- painted on the bench: no white boxes, a marker on the selection --------------------------

(test-case "the Outline list paints on the bench like Recent and Folders"
  (for ([a appearances])
    (with-appearance a
      (lambda ()
        (define rows (list (heading-row 1 "Introduction" 'a) (heading-row 2 "Details" 'b)))
        (define lst (new outline-list% [parent (new frame% [label "t"])]))
        (send lst set-rows! rows)
        (send lst select-quietly! (car rows))
        (define bm (render-bitmap 240 100 (lambda (dc) (send lst paint-to-dc dc 240 100 #:focused? #f))))
        (write-tour-png! (format "outline-~a" a) bm)
        (check-false (hash-ref (bitmap-colors bm) "#FFFFFF" #f) "no white boxes")
        (check-equal? (dominant-color bm) (token-hex 'bench a))
        (define-values (x y w h) (apply values (outline-slot-rect (slot-for lst (car rows)))))
        (check-equal? (bitmap-pixel-hex bm 0 (+ y (/ h 2))) (token-hex 'accent a)
                      "the selected row has the accent marker, as Recent/Folders do")))))

;; ---- in the window: live refresh, click-to-jump, keyboard, follow-the-caret -------------------

(define f (make-main-frame))     ; hidden: show is never called
(define (panel) (main-sidebar))
(define (outline) (send (panel) get-outline-list))
(define (labels) (map outline-row-label (send (outline) all-rows)))
(define (row-for label) (findf (lambda (r) (equal? (outline-row-label r) label)) (send (outline) all-rows)))

(define (note text)
  (define b (new-buffer! "outline-note" #:mode 'markdown-mode))
  (insert-text text b)
  b)

;; Where a jump to heading h lands. In Formatted view (a note's default) the `## ` prefix is
;; hidden, and the caret stops at the first character that shows, as Home does (UI-DESIGN §5.3);
;; in Source view it is the line's start. The headings here are ATX with one space after the `#`s.
(define (jump-target h) (+ (doc-heading-start h) (doc-heading-level h) 1))

(test-case "the Outline shows the current document's headings, indented, in order"
  (define b (note "# Title\n\nIntro text.\n\n## First\n\nBody.\n\n## Second\n\n### Nested\n"))
  (set-current-buffer! b)
  (send (panel) refresh-outline!)
  (check-equal? (labels) '("Title" "First" "Second" "Nested"))
  (check-equal? (map outline-row-level (send (outline) all-rows)) '(1 2 2 3)))

(test-case "a document with no headings shows the empty state, not a blank list"
  (define b (note "Just a paragraph, no headings.\n"))
  (set-current-buffer! b)
  (send (panel) refresh-outline!)
  (check-equal? (labels) (list empty-outline-text))
  (check-false (outline-row-selectable? (car (send (outline) all-rows)))))

(test-case "updates live: typing a new heading rebuilds the Outline"
  (define b (note "# Only\n"))
  (set-current-buffer! b)
  (send (panel) refresh-outline!)
  (check-equal? (labels) '("Only"))
  ;; an edit's 'text-changed relays to 'headings-changed (headings.rkt: the engine's structure field
  ;; is updated with the text) -- the Outline listens for it directly (rackmac/library/sidebar.rkt),
  ;; not through refresh-outline! called by hand.
  (replace-range! (buffer-length b) (buffer-length b) "\n\n## Added While Typing\n" b)
  (check-equal? (labels) '("Only" "Added While Typing"))
  (replace-range! 4 4 "!" b)   ; "# Only" -> "# On!ly": the label changes, no heading added or removed
  (check-equal? (labels) '("On!ly" "Added While Typing")))

(test-case "an edit in another buffer never touches the Outline"
  (define b (note "# Shown\n"))
  (set-current-buffer! b)
  (send (panel) refresh-outline!)
  (define other (new-buffer! "other" #:mode 'markdown-mode))
  (insert-text "# Not Shown\n" other)
  (check-equal? (labels) '("Shown")))

(test-case "a click on a row jumps the caret to that heading and scrolls it into view"
  (define b (note "# Title\n\nIntro.\n\n## Target\n\nBody text here.\n"))
  (set-current-buffer! b)
  (send (panel) refresh-outline!)
  (define row (row-for "Target"))
  (check-not-false row)
  (send (outline) click-row! row)
  (check-equal? (buffer-selection-start b) (jump-target (outline-row-data row)))
  (check-equal? (buffer-selection-end b) (jump-target (outline-row-data row))))

(test-case "in Source view a jump lands at the heading line's start, on its `#`"
  (define b (note "# Title\n\nIntro.\n\n## Target\n\nBody text here.\n"))
  (set-current-buffer! b)
  (set-markdown-view! b 'source)
  (send (panel) refresh-outline!)
  (define row (row-for "Target"))
  (send (outline) click-row! row)
  (check-equal? (buffer-selection-start b) (doc-heading-start (outline-row-data row)))
  (check-equal? (buffer-selection-end b) (doc-heading-start (outline-row-data row))))

(test-case "keyboard reachable: Tab from Folders reaches the Outline; arrows move; Enter jumps"
  (define b (note "# Title\n\n## Alpha\n\n## Beta\n"))
  (set-current-buffer! b)
  (send (panel) refresh-outline!)
  (define p (panel))
  (check-eq? (send p next-focus (send p get-folders-list) #f) (send p get-tags-list))   ; #296: Tags sits before the Outline
  (check-eq? (send p next-focus (send p get-tags-list) #f) (outline))
  (check-eq? (send p next-focus (outline) #f) (send p get-linked-list))                  ; #305: Linked From follows it
  (check-eq? (send p next-focus (send p get-linked-list) #f) 'document)
  (check-eq? (send p next-focus (outline) #t) (send p get-tags-list))
  (send (outline) on-char (new key-event% [key-code 'down]))
  (check-equal? (outline-row-label (send (outline) get-selected)) "Title")
  (send (outline) on-char (new key-event% [key-code 'down]))
  (check-equal? (outline-row-label (send (outline) get-selected)) "Alpha")
  (send (outline) on-char (new key-event% [key-code 'end]))
  (check-equal? (outline-row-label (send (outline) get-selected)) "Beta")
  (send (outline) on-char (new key-event% [key-code 'home]))
  (check-equal? (outline-row-label (send (outline) get-selected)) "Title")
  ;; Return, dispatched through the panel as Folders' Return is (#273's on-subwindow-char)
  (send p on-subwindow-char (outline) (new key-event% [key-code #\return]))
  (check-equal? (buffer-selection-start b) (jump-target (outline-row-data (row-for "Title")))))

(test-case "the Outline's selection follows the caret's section"
  (define b (note "# Title\n\nIntro.\n\n## Alpha\n\nAlpha body.\n\n## Beta\n\nBeta body.\n"))
  (set-current-buffer! b)
  (send (panel) refresh-outline!)
  (define beta-start (doc-heading-start (outline-row-data (row-for "Beta"))))
  (set-buffer-selection! beta-start beta-start b)
  (run-hook 'status-changed)
  (check-equal? (outline-row-label (send (outline) get-selected)) "Beta")
  (set-buffer-selection! 0 0 b)
  (run-hook 'status-changed)
  (check-equal? (outline-row-label (send (outline) get-selected)) "Title" "back at the top, the first section again"))

;; ---- the Outline as a panel description (for the sidebar's panel renderers) -------------------

(test-case "outline-panel-rows nests each heading under the nearest higher one, with stable keys"
  (define rows (outline-panel-rows (headings-of "# A\n\n## B\n\n### C\n\n## B\n\n# D\n\n### E\n")))
  (check-equal? (map (lambda (d+r) (cons (car d+r) (car (row-cells (cdr d+r))))) (flatten-rows rows))
                '((0 . "A") (1 . "B") (2 . "C") (1 . "B") (0 . "D") (1 . "E")))
  (check-equal? (map row-key (row-children (car rows))) '((2 "B" 0) (2 "B" 1)) "two equal headings, two keys")
  (check-equal? (outline-panel-rows '()) '()))

(test-case "outline-panel-view shows the document's headings, and selecting one jumps there"
  (define b (new-buffer! "outline-view" #:mode 'markdown-mode))
  (insert-text "# Intro\n\nText.\n\n## Terms\n" b)
  (define v (outline-panel-view #:document (lambda () b)))
  (check-equal? (view-lines v) '("Intro" "  Terms"))
  (check-equal? (view-refresh-on v) '(headings-changed current-buffer-changed))
  (define terms (car (row-children (car ((view-rows v))))))
  ((view-on-select v) terms)
  (check-equal? (buffer-selection-start b) (jump-target (row-data terms)))
  (check-equal? ((view-rows (outline-panel-view #:document (lambda () #f)))) '()))
