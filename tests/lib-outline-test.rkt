#lang racket/base
;; The Outline (#298 outline-panel; the old UI design §2.1 and §2.5 (git history)): heading extraction and
;; indentation (rackmac/headings.rkt), and the sidebar section on Rally (ext/library/ui/sidebar.rkt,
;; ext/library/outline.rkt) -- it nests headings by level, updates live as the text changes (the
;; `headings-changed` hook), a click (or Return) jumps the caret, its selection follows the caret's
;; section, and it sits after Tags and before Linked From. Notes are driven through the editor-neutral API (rackmac/buffer-api.rkt), so
;; this runs on whichever editor Markdown opens in.
(require "headless-host.rkt")   ; first: the Library's sidebar is Rally elements; no racket/gui
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/runtime-path racket/class racket/list
         "library-sidebar-harness.rkt"
         "../rackmac/headings.rkt" "../rackmac-markdown/main.rkt"
         (prefix-in md: (only-in "../rackmac-markdown/headings.rkt" document-headings doc-heading-level
                                 doc-heading-start doc-heading-end doc-heading-text))
         "../rackmac/ext/library/outline.rkt" "../rackmac/ext/library/sidebar.rkt"
         "../rackmac/ext/library/rows.rkt" (only-in "../rackmac/ext/library/ui/sidebar.rkt" nest-outline-rows)
         "../rackmac/editor.rkt" "../rackmac/hook.rkt" "../rackmac/panel.rkt" "../rackmac/eval.rkt"
         (only-in "../rackmac/ext/markdown/md-view.rkt" set-markdown-view!)
         (only-in "../rackmac/buffer-api.rkt" insert-text replace-range! buffer-length
                  buffer-selection-start buffer-selection-end set-buffer-selection!))

;; Tags (a built-in extension's sidebar section since G3) sits between Folders and the Outline.
;; Every built-in as a plain module, here, after the sidebar (rule 6: Library's modules are required above, so the
;; built-ins are too, never through the loader, which would make a second Library).
(void (test-sidebar))             ; the Library's sidebar, never shown in a window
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

;; ---- the tree the sidebar shows: each heading under the one above it --------------------------

(test-case "rows nest by level: each heading under the nearest one above it with a lower level"
  (define rows (list (heading-row 1 "H1" 'a) (heading-row 3 "H3" 'b) (heading-row 2 "H2" 'c)))
  ;; nodes are (list index row children)
  (define (shape ns) (for/list ([n (in-list ns)]) (cons (outline-row-label (cadr n)) (shape (caddr n)))))
  (check-equal? (shape (nest-outline-rows rows)) '(("H1" ("H3") ("H2")))))

(test-case "the empty state is a row of its own, not selectable"
  (define e (empty-outline-row "No headings yet. Start a line with # to make one."))
  (check-false (outline-row-selectable? e))
  (check-equal? (map car (nest-outline-rows (list e))) '(0)))

;; ---- in the sidebar: live refresh, click-to-jump, its place, follow-the-caret -------------------

(define (labels) (outline-labels))
(define (row-for label) (findf (lambda (r) (equal? (outline-row-label r) label)) (outline-rows)))
(define (click! label) (activate-row! 'outline (lambda (l) (equal? l label))))

(define (note text)
  (define b (new-buffer! "outline-note" #:mode 'markdown-mode))
  (insert-text text b)
  b)

;; Where a jump to heading h lands. In Formatted view (a note's default) the `## ` prefix is
;; hidden, and the caret stops at the first character that shows, as Home does (the old UI design §5.3 (git history));
;; in Source view it is the line's start. The headings here are ATX with one space after the `#`s.
(define (jump-target h) (+ (doc-heading-start h) (doc-heading-level h) 1))

(test-case "the Outline shows the current document's headings, indented, in order"
  (define b (note "# Title\n\nIntro text.\n\n## First\n\nBody.\n\n## Second\n\n### Nested\n"))
  (set-current-buffer! b)
  (refresh-sidebar!)
  (check-equal? (labels) '("Title" "First" "Second" "Nested"))
  (check-equal? (map outline-row-level (outline-rows)) '(1 2 2 3)))

(test-case "a document with no headings shows the empty state, not a blank list"
  (define b (note "Just a paragraph, no headings.\n"))
  (set-current-buffer! b)
  (refresh-sidebar!)
  (check-equal? (labels) (list empty-outline-text))
  (check-false (outline-row-selectable? (car (outline-rows)))))

(test-case "updates live: typing a new heading rebuilds the Outline"
  (define b (note "# Only\n"))
  (set-current-buffer! b)
  (refresh-sidebar!)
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
  (refresh-sidebar!)
  (define other (new-buffer! "other" #:mode 'markdown-mode))
  (insert-text "# Not Shown\n" other)
  (check-equal? (labels) '("Shown")))

(test-case "a click on a row jumps the caret to that heading and scrolls it into view"
  (define b (note "# Title\n\nIntro.\n\n## Target\n\nBody text here.\n"))
  (set-current-buffer! b)
  (refresh-sidebar!)
  (define row (row-for "Target"))
  (check-not-false row)
  (click! (outline-row-label row))
  (check-equal? (buffer-selection-start b) (jump-target (outline-row-data row)))
  (check-equal? (buffer-selection-end b) (jump-target (outline-row-data row))))

(test-case "in Source view a jump lands at the heading line's start, on its `#`"
  (define b (note "# Title\n\nIntro.\n\n## Target\n\nBody text here.\n"))
  (set-current-buffer! b)
  (set-markdown-view! b 'source)
  (refresh-sidebar!)
  (define row (row-for "Target"))
  (click! (outline-row-label row))
  (check-equal? (buffer-selection-start b) (doc-heading-start (outline-row-data row)))
  (check-equal? (buffer-selection-end b) (doc-heading-start (outline-row-data row))))

(test-case "it sits after Tags and before Linked From; a click on a heading jumps there"
  (define b (note "# Title\n\n## Alpha\n\n## Beta\n"))
  (set-current-buffer! b)
  (refresh-sidebar!)
  (check-equal? (shown-list-names) '("Recent" "Folders" "Tags" "Outline" "Linked From"))   ; #296, #305
  (click! "Beta")
  (check-equal? (buffer-selection-start b) (jump-target (outline-row-data (row-for "Beta")))))

(test-case "the Outline's selection follows the caret's section"
  (define b (note "# Title\n\nIntro.\n\n## Alpha\n\nAlpha body.\n\n## Beta\n\nBeta body.\n"))
  (set-current-buffer! b)
  (refresh-sidebar!)
  (define beta-start (doc-heading-start (outline-row-data (row-for "Beta"))))
  (set-buffer-selection! beta-start beta-start b)
  (run-hook 'status-changed)
  (check-equal? (outline-row-label (outline-selected-row)) "Beta")
  (set-buffer-selection! 0 0 b)
  (run-hook 'status-changed)
  (check-equal? (outline-row-label (outline-selected-row)) "Title" "back at the top, the first section again"))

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
