#lang racket/base
;; Quitting and closing without Base: rackmac/saving.rkt is core, so a modified document is asked about, `before-quit`
;; runs and the app exits, with commands.rkt (Base's commands) never loaded.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class
         "../rackmac/saving.rkt" (only-in "../rackmac/buffer-api.rkt" insert-text) "../rackmac/editor.rkt" "../rackmac/hook.rkt" "../rackmac/frame.rkt")

(define (exit-code-of thunk)
  (let/ec k (parameterize ([exit-handler k]) (thunk) 'returned)))

(test-case "quit with a modified document asks; Cancel keeps the app and skips before-quit"
  (define b (new-buffer! "untitled"))
  (insert-text "unsaved" b)
  (define ran? #f)
  (define h (lambda () (set! ran? #t)))
  (add-hook! 'before-quit h)
  (define asked '())
  (define r (parameterize ([confirm-save-changes (lambda (d) (set! asked (cons d asked)) 'cancel)])
              (exit-code-of quit-app!)))
  (check-eq? r 'returned)
  (check-not-false (memq b asked))
  (check-false ran?)
  (remove-hook! 'before-quit h)
  (parameterize ([confirm-save-changes (lambda (d) 'discard)]) (kill-buffer! b)))

(test-case "quit with nothing to lose runs before-quit and exits 0"
  (for ([b (in-list (all-buffers))]) (parameterize ([confirm-save-changes (lambda (d) 'discard)]) (kill-buffer! b)))
  (define ran? #f)
  (define h (lambda () (set! ran? #t)))
  (add-hook! 'before-quit h)
  (check-equal? (exit-code-of quit-app!) 0)
  (check-true ran?)
  (remove-hook! 'before-quit h))
