#lang racket/base
;; The Format toolbar group for notes (#336, docs/UI-DESIGN.md §2.3): Bold, Italic, Link, a
;; Heading popup (Heading 1-3, Body Text), Bulleted, Numbered, Checklist, an Export popup (Word,
;; PDF) and the Formatted/Source toggle, shown only for Markdown (the same #:mode scoping that already shows Run only for
;; Racket) and dimming from #:when. Driven through the real (hidden) window.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Language, so a Racket tab is one
(require (only-in "../rackmac/mode.rkt" find-mode))
(require rackunit racket/class racket/gui/base racket/list
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt" "../rackmac/frame.rkt"
         "../rackmac/editor.rkt" "../rackmac/toolbar.rkt" "../rackmac/ui/context-menu.rkt" (only-in "../rackmac/ui/controls/main.rkt" toolbar-button-control%)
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

(test-case "the Heading button pops up Heading 1-3 and Body Text"
  (define it (findf (lambda (it) (eq? (toolbar-item-command it) 'heading-menu)) (toolbar-items)))
  (check-equal? (toolbar-item-items it) '(heading-1 heading-2 heading-3 body-text))
  (define menu (build-popup-menu (list (toolbar-item-items it))))
  ;; labels carry their shortcut, like any other menu (command-menu-label, frame.rkt)
  (check-equal? (for/list ([i (send menu get-items)]) (send i get-label))
                '("Heading 1    ⌥⌘1" "Heading 2    ⌥⌘2" "Heading 3    ⌥⌘3" "Body Text    ⌥⌘0")))

;; ---- the button row in the window ------------------------------------------------------

(define f (make-main-frame))
(define tb (main-toolbar))
;; A Markdown document opens in the engine; the test drives it through rackmac/api.
(define (doc text mode)
  (define b (new-buffer! "tb-format" #:mode mode))
  (set-current-buffer! b)
  (insert-text text b)
  (sel! b 0)
  b)
(define (sel! b s [e s]) (set-buffer-selection! s e b))
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (click name) (send (send tb button-for name) command (new control-event% [event-type 'button])))
(define (enabled? name) (send (send tb button-for name) is-enabled?))

(test-case "the Format group shows for a Markdown document, not for Racket"
  (check-not-false (find-mode 'racket-mode) "racket-mode is registered: its Language is required above")
  (doc "hello" 'markdown-mode)
  (check-equal? (filter (lambda (n) (memq n expected-format)) (send tb button-commands)) expected-format)
  (doc "" 'racket-mode)
  (check-false (memq 'toggle-bold (send tb button-commands))))

(test-case "Format buttons are enabled for a Markdown document (dim from #:when otherwise)"
  (doc "hello" 'markdown-mode)
  (for ([n expected-format]) (check-true (enabled? n) (format "~a enabled" n))))

(test-case "clicking Bold runs the command, like a plain toolbar button"
  (define b (doc "hello" 'markdown-mode))
  (sel! b 0 5)
  (click 'toggle-bold)
  (check-equal? (text b) "**hello**"))

(test-case "clicking the Formatted/Source toggle button flips the view"
  (doc "hello" 'markdown-mode)
  (check-true (is-a? (send tb button-for 'toggle-markdown-view) toolbar-button-control%))
  (click 'toggle-markdown-view)
  (check-equal? (command-checked? (find-command 'toggle-markdown-view)) #t)
  (click 'toggle-markdown-view))

;; ---- the popups: built as the button builds them, never shown; picking an item runs it ----

(define (labels menu) (for/list ([i (send menu get-items)]) (send i get-label)))
(define (pick menu prefix)
  (define item (for/first ([i (send menu get-items)] #:when (regexp-match? (regexp (string-append "^" prefix)) (send i get-label))) i))
  (send item command (new control-event% [event-type 'menu])))

(test-case "picking a Heading popup item runs that command on the paragraph"
  (define b (doc "hello" 'markdown-mode))
  (define menu (send tb popup-for 'heading-menu))
  (check-equal? (labels menu) '("Heading 1    ⌥⌘1" "Heading 2    ⌥⌘2" "Heading 3    ⌥⌘3" "Body Text    ⌥⌘0"))
  (pick menu "Heading 2")
  (check-equal? (text b) "## hello")
  (pick (send tb popup-for 'heading-menu) "Heading 1")
  (check-equal? (text b) "# hello")
  (pick (send tb popup-for 'heading-menu) "Heading 3")
  (check-equal? (text b) "### hello")
  (pick (send tb popup-for 'heading-menu) "Body Text")
  (check-equal? (text b) "hello"))

(test-case "plain buttons have no popup"
  (doc "hello" 'markdown-mode)
  (check-false (send tb popup-for 'toggle-bold)))

(test-case "the Export popup offers Word and PDF; Word dims without pandoc"
  (doc "hello" 'markdown-mode)
  (define (enabled menu prefix)
    (for/first ([i (send menu get-items)] #:when (regexp-match? (regexp (string-append "^" prefix)) (send i get-label)))
      (send i is-enabled?)))
  (parameterize ([pandoc-candidates '()])
    (reset-pandoc!)
    (define menu (send tb popup-for 'export-menu))
    (check-equal? (length (labels menu)) 2)
    (check-false (enabled menu "Export to Word"))
    (check-true (enabled menu "Export as PDF")))
  (reset-pandoc!))

(test-case "picking Export as PDF runs export-pdf (the save dialog answered by the test)"
  (define b (doc "hello" 'markdown-mode))
  (define asked #f)
  (parameterize ([ask-pdf-path (lambda (suggested dir) (set! asked suggested) #f)])
    (pick (send tb popup-for 'export-menu) "Export as PDF"))
  (check-not-false asked))
