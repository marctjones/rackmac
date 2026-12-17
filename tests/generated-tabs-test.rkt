#lang racket/base
;; The tabs the app makes (rackmac/editor.rkt's new-buffer!; PLAN-2026-12-13 G2): plain text is an engine
;; tab whatever the setting for files says, born with its text unmodified; choosing Plain Text keeps it
;; in the engine with its undo; a Markdown tab goes where Markdown files go; a code tab goes where
;; code files go (E1); a new file that does not exist yet goes where a file of its Language
;; would; the Activity log is a locked engine page whose lines are not undo steps.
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
(setting-set! 'text-engine-plain-text #f #:save? #f)
(setting-set! 'text-engine-markdown #f #:save? #f)

(test-case "a plain-text tab the app makes is an engine tab, with the setting for files off"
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

(test-case "a Markdown tab goes where Markdown files go: text% now, the engine with its setting on"
  (define b (new-buffer! "note.md" #:mode 'markdown-mode #:text "# Hi\n"))
  (check-false (text-engine-buffer? b))
  (check-eq? (send b get-mode) 'markdown-mode)
  (check-equal? (send b get-text) "# Hi\n")
  (kill-buffer! b)
  (setting-set! 'text-engine-markdown #t #:save? #f)
  (define m (new-buffer! "note2.md" #:mode 'markdown-mode #:text "# Hi\n"))
  (setting-set! 'text-engine-markdown #f #:save? #f)
  (check-true (text-engine-buffer? m))
  (check-eq? (send m get-mode) markdown-engine-mode-name)
  (check-equal? (text-of m) "# Hi\n")
  (kill-buffer! m))

(test-case "a code tab goes where code files go (E1), holding #:text unmodified either way"
  (define was (setting-ref 'text-engine-code))
  (setting-set! 'text-engine-code #t #:save? #f)
  (define b (new-buffer! "Scratch" #:mode 'racket-mode #:text "(+ 1 2)\n"))
  (check-true (text-engine-buffer? b))
  (check-equal? (text-of b) "(+ 1 2)\n")
  (check-false (send b is-modified?))
  (kill-buffer! b)
  (setting-set! 'text-engine-code #f #:save? #f)
  (define t (new-buffer! "Scratch" #:mode 'racket-mode #:text "(+ 1 2)\n"))
  (setting-set! 'text-engine-code was #:save? #f)
  (check-false (text-engine-buffer? t))
  (check-eq? (send t get-mode) 'racket-mode)
  (check-equal? (send t get-text) "(+ 1 2)\n")
  (check-false (send t is-modified?))
  (kill-buffer! t))

(test-case "a new file that does not exist yet goes where a file of its Language would"
  (define dir (make-temporary-file "rackmac-gen~a" 'directory))
  (define p (build-path dir "new.txt"))
  (define off (open-file! p))
  (check-false (text-engine-buffer? off) "the setting for files off: as a .txt file opens")
  (kill-buffer! off)
  (setting-set! 'text-engine-plain-text #t #:save? #f)
  (define on (open-file! (build-path dir "new2.txt")))
  (setting-set! 'text-engine-plain-text #f #:save? #f)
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
