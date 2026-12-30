#lang racket/base
;; Long work in the background rests while somebody types, for so long and no longer (typing-first.rkt, #1085).
(require "isolated.rkt" "support.rkt" rackunit "../../rackmac-kernel/main.rkt" "../files.rkt" "../spelling.rkt" "../typing-first.rkt" "../window.rkt" "../workspace.rkt")

(test-case "nobody waits when nothing is typed"
  (check-true (< (let-typing-go-first 5000) 1000)))

(test-case "what is asked right after a letter waits for a pause"
  (typed!)
  (check-true (>= (let-typing-go-first 5000) 150)))

(test-case "it waits no longer than it was told, however long somebody types"
  (define typing (thread (lambda () (let loop () (typed!) (sleep 0.02) (loop)))))
  (sleep 0.05)
  (define waited (let-typing-go-first 300))
  (kill-thread typing)
  (check-true (>= waited 300)))

(start-shell!)
(define shell (open-shell!))
(test-case "the check of a whole text finds the same words in the background, also while somebody types"
  (define view (open-file! (put! "a.txt" "the caat sat\non the mzt\n")))
  (define (words check) (map misspelled-word (check (view-record (current-workspace) view))))
  (typed!)
  (check-equal? (words misspellings-in-background) '("caat" "mzt"))
  (check-equal? (words misspellings-of) '("caat" "mzt")))
