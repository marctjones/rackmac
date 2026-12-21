#lang racket/base
;; The tabs the app makes (rackmac/editor.rkt's new-buffer!; the old 2026-12-13 plan G2): plain text is an engine
;; tab, born with its text unmodified; choosing Plain Text keeps it
;; in the engine with its undo; a Markdown tab and a code tab are engine tabs too (E1); a new file that does not exist yet
;; is one; the Activity log is a locked engine page whose lines are not undo steps.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file
         (only-in "../rackmac/hook.rkt" add-hook! remove-hook!)
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/modes.rkt"
         (only-in "../rackmac/lang-plain-text.rkt" text-mode-name)
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt" markdown-mode-name)
         (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt")
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer? insert-text buffer-length buffer-substring
                  buffer-selection-start replace-range!)
         (only-in "../rackmac/buffer-caret.rkt" text-model-document))

(define (text-of b) (buffer-substring 0 (buffer-length b) b))

(test-case "a plain-text tab the app makes is an engine tab, "
  (define b (new-buffer! "made"))
  (check-true (text-engine-buffer? b))
  (check-eq? (send b get-mode) text-mode-name)
  (check-equal? (text-of b) "")
  (kill-buffer! b))

(test-case "#:text: born holding it, unmodified, the caret at the start, nothing to undo"
  (define b (new-buffer! "born" #:text "first\nsecond"))
  (check-equal? (text-of b) "first\nsecond")
  (check-false (send b is-modified?))
  (check-equal? (buffer-selection-start b) 0)
  (check-false (send (text-model-document b) can-undo?))
  (kill-buffer! b))

(test-case "choosing Plain Text keeps the tab in the engine, its text and its undo"
  (define b (new-buffer! "plain"))
  (insert-text "typed" b)
  (send b set-mode! 'text-mode)
  (check-true (text-engine-buffer? b) "still in the engine")
  (check-eq? (send b get-mode) text-mode-name)
  (check-equal? (text-of b) "typed")
  (send (text-model-document b) undo)
  (check-equal? (text-of b) "" "Undo still works")
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "a Markdown tab is an engine tab, holding #:text unmodified"
  (define m (new-buffer! "note2.md" #:mode 'markdown-mode #:text "# Hi\n"))
  (check-true (text-engine-buffer? m))
  (check-eq? (send m get-mode) markdown-mode-name)
  (check-equal? (text-of m) "# Hi\n")
  (check-false (send m is-modified?))
  (kill-buffer! m))

(test-case "a code tab is an engine tab, holding #:text unmodified"
  (define b (new-buffer! "Scratch" #:mode 'racket-mode #:text "(+ 1 2)\n"))
  (check-true (text-engine-buffer? b))
  (check-equal? (text-of b) "(+ 1 2)\n")
  (check-false (send b is-modified?))
  (kill-buffer! b))

(test-case "a new file that does not exist yet opens as an engine tab"
  (define dir (make-temporary-file "rackmac-gen~a" 'directory))
  (define on (open-file! (build-path dir "new2.txt")))
  (check-true (text-engine-buffer? on))
  (check-equal? (send on get-path) (build-path dir "new2.txt"))
  (insert-text "x" on)
  (check-true (send on is-modified?))
  (send on set-modified #f)
  (kill-buffer! on))

(test-case "the Activity log is a locked engine page; its lines are not undo steps"
  (log-message "one line")
  (log-message "another line")
  (define mb (messages-buffer))
  (check-true (text-engine-buffer? mb))
  (check-regexp-match #rx"one line\nanother line\n$" (text-of mb))
  (check-false (send mb is-modified?))
  (check-false (send (text-model-document mb) can-undo?))
  (check-false (replace-range! 0 0 "typed" mb) "a person cannot type into it"))

;; Its flag never changes, so a line runs no 'buffer-modified-changed: the window rebuilt its menu bar on
;; that hook, and a menu check that failed logged its failure, a line, a rebuild, in a loop
(test-case "a line in the Activity log is no change of a modified flag"
  (log-message "first")
  (define seen 0)
  (define (count! b) (set! seen (add1 seen)))
  (add-hook! 'buffer-modified-changed count!)
  (log-message "second")
  (remove-hook! 'buffer-modified-changed count!)
  (check-equal? seen 0))

(test-case "typing into a modified tab runs the flag's hook once, when it became modified"
  (define b (new-buffer! "typed"))
  (define seen 0)
  (define (count! x) (when (eq? x b) (set! seen (add1 seen))))
  (add-hook! 'buffer-modified-changed count!)
  (insert-text "a" b)
  (insert-text "b" b)
  (insert-text "c" b)
  (check-equal? seen 1 "unmodified to modified, once")
  (send b set-modified #f)
  (check-equal? seen 2 "and back, once")
  (remove-hook! 'buffer-modified-changed count!)
  (kill-buffer! b))
