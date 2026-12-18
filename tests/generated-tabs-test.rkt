#lang racket/base
;; The tabs the app makes (rackmac/editor.rkt's new-buffer!; PLAN-2026-12-13 G2): plain text is an engine
;; tab, born with its text unmodified; choosing Plain Text keeps it
;; in the engine with its undo; a Markdown tab and a code tab are engine tabs too (E1); a new file that does not exist yet
;; is one; the Activity log is a locked engine page whose lines are not undo steps.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/modes.rkt"
         (only-in "../rackmac/lang-plain-text.rkt" plain-text-engine-mode-name)
         (only-in "../rackmac/lang-markdown-engine.rkt" markdown-engine-mode-name)
         (only-in "../rackmac/lang-code-engine.rkt")
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer? insert-text buffer-length buffer-substring
                  buffer-selection-start replace-range!)
         (only-in "../rackmac/buffer-caret.rkt" text-model-document))

(define (text-of b) (buffer-substring 0 (buffer-length b) b))

(test-case "a plain-text tab the app makes is an engine tab, "
  (define b (new-buffer! "made"))
  (check-true (text-engine-buffer? b))
  (check-eq? (send b get-mode) plain-text-engine-mode-name)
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
  (check-eq? (send b get-mode) plain-text-engine-mode-name)
  (check-equal? (text-of b) "typed")
  (send (text-model-document b) undo)
  (check-equal? (text-of b) "" "Undo still works")
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "a Markdown tab is an engine tab, holding #:text unmodified"
  (define m (new-buffer! "note2.md" #:mode 'markdown-engine-mode #:text "# Hi\n"))
  (check-true (text-engine-buffer? m))
  (check-eq? (send m get-mode) markdown-engine-mode-name)
  (check-equal? (text-of m) "# Hi\n")
  (check-false (send m is-modified?))
  (kill-buffer! m))

(test-case "a code tab is an engine tab, holding #:text unmodified"
  (define b (new-buffer! "Scratch" #:mode 'racket-engine-mode #:text "(+ 1 2)\n"))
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
