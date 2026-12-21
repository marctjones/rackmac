#lang racket/base
;; The Format toolbar group for notes (#336, docs/PRODUCT.md, "The toolbar"), as registered: Bold, Italic, Link, a
;; Heading popup (Heading 1-3, Body Text), Bulleted, Numbered, Checklist, an Export popup (Word,
;; PDF) and the Formatted/Source toggle, for Markdown only (the same #:mode scoping that shows Run only for
;; Racket). The row that draws them is #836.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Language, so a Racket tab is one
(require (only-in "../rackmac/mode.rkt" find-mode))
(require rackunit racket/class  racket/list
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt"
         "../rackmac/editor.rkt" "../rackmac/toolbar.rkt"
         "../rackmac/ext/markdown/md-format.rkt" "../rackmac/ext/markdown/md-toolbar.rkt"
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")        ; markdown-mode, as app.rkt loads it
         "../rackmac/ext/export/office.rkt" "../rackmac/ext/export/pdf-export.rkt" "../rackmac/ext/export/pandoc.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text buffer-length buffer-substring
                  set-buffer-selection!))

(define (names groups) (map (lambda (g) (map toolbar-item-command g)) groups))
(define expected-format
  '(toggle-bold toggle-italic insert-link heading-menu
    toggle-bulleted-list toggle-numbered-list toggle-checklist export-menu toggle-markdown-view))

;; ---- registry ----------------------------------------------------------------------

(test-case "the Format group is registered for markdown-mode only, in the design's order"
  (check-not-false (find-mode 'racket-mode) "racket-mode is registered: its Language is required above")
  (check-not-false (member expected-format (names (toolbar-items-for 'markdown-mode))))
  (check-false (member expected-format (names (toolbar-items-for 'racket-mode)))))

(test-case "Bold, Italic, Bulleted and Numbered show a letter tile, not an icon"
  (define (tile name) (toolbar-item-label (findf (lambda (it) (eq? (toolbar-item-command it) name)) (toolbar-items))))
  (check-equal? (tile 'toggle-bold) "B")
  (check-equal? (tile 'toggle-italic) "I")
  (check-equal? (tile 'toggle-bulleted-list) "•")
  (check-equal? (tile 'toggle-numbered-list) "1.")
  (check-equal? (tile 'heading-menu) "H▾")
  (check-equal? (tile 'export-menu) "⇪▾"))

(test-case "the Export button pops up Export to Word and Export as PDF"
  (define it (findf (lambda (it) (eq? (toolbar-item-command it) 'export-menu)) (toolbar-items)))
  (check-equal? (toolbar-item-items it) '(export-word export-pdf)))

;; The row of buttons in the window, its popups and their clicks: the Rally window's toolbar row, #836.
