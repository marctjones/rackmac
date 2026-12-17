#lang racket/base
;; A Markdown note in the engine is a Markdown note to the rest of the app (the switch of 2026-12-16):
;; its kind is 'markdown, so the menus and toolbar are a note's; View > Show Markdown Source switches
;; the engine's view field, with no edit and no undo step; the status segment names the view; a note
;; opens in the view the setting names; a file dropped on it inserts a link.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/frame.rkt" "../rackmac/commands.rkt"
         "../rackmac/command.rkt" "../rackmac/document-kind.rkt" "../rackmac/md-view.rkt"
         "../rackmac/md-view-commands.rkt"
         (only-in "../rackmac/lang-markdown-engine.rkt" markdown-engine-mode-name)
         (only-in "../rackmac/library/drop-link.rkt" insert-dropped-link!)
         (only-in "../rackmac/buffer-api.rkt" buffer-length buffer-substring)
         "../rackmac/text-engine/md-engine-view.rkt")

(setting-set! 'text-engine-markdown #t #:save? #f)
(define f (make-main-frame))
(send f reflow-container)                             ; geometry only; the frame is never shown

(define dir (make-temporary-file "rackmac-mdwire~a" 'directory))
(define (open-note! name text)
  (define p (build-path dir name))
  (display-to-file text p #:exists 'replace)
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
(define (text-of b) (buffer-substring 0 (buffer-length b) b))

(test-case "an engine note is a Markdown note: its kind, the view and the status segment"
  (define b (open-note! "kind.md" "# Title\n\nSome **bold** words.\n"))
  (check-eq? (send b get-mode) markdown-engine-mode-name)
  (check-true (markdown-note?))
  (check-eq? (active-kind) 'markdown)
  (check-eq? (active-view) 'formatted)
  (check-equal? (markdown-view-label b) "Formatted")
  (kill-buffer! b))

(test-case "Show Markdown Source switches the engine's view: no edit, no undo step, and back"
  (define b (open-note! "view.md" "# Title\n\nSome **bold** words.\n"))
  (define d (engine-markdown-note b))
  (check-not-false d)
  (check-true (command-enabled? (find-command 'toggle-markdown-view)))
  (run-command 'toggle-markdown-view)
  (check-eq? (engine-markdown-view d) 'source)
  (check-eq? (active-view) 'source)
  (check-equal? (markdown-view-label b) "Markdown")
  (check-false (send d is-modified?) "switching the view is not an edit")
  (check-equal? (text-of b) "# Title\n\nSome **bold** words.\n")
  (run-command 'toggle-markdown-view)
  (check-eq? (engine-markdown-view d) 'formatted)
  (check-eq? (markdown-view b) 'formatted)
  (kill-buffer! b))

(test-case "a note opens in the view the setting names"
  (setting-set! 'markdown-default-view 'source #:save? #f)
  (define b (open-note! "source.md" "# Title\n"))
  (check-eq? (engine-markdown-view (engine-markdown-note b)) 'source)
  (check-eq? (active-view) 'source)
  (setting-set! 'markdown-default-view 'formatted #:save? #f)
  (kill-buffer! b))

(test-case "a file dropped on an engine note inserts a link to it"
  (define other (build-path dir "Other note.md"))
  (display-to-file "# Other\n" other #:exists 'replace)
  (define b (open-note! "drop.md" "Start\n"))
  (check-true (insert-dropped-link! b other 6))
  (check-equal? (text-of b) "Start\n[Other note.md](Other%20note.md)")
  (kill-buffer! b))
