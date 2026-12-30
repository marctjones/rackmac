#lang racket/base
;; What is typed goes before long work in the background that takes turns with the window, such as the spelling check of a whole file. Each question that the window asks
;; a part waits for a turn of that work, and the first letter after a file was opened has some fifty of them (#1085).
(require racket/contract/base)
(provide (contract-out
          [typed! (-> void?)]                              ; a letter was typed just now
          ;; Waits until nobody has typed for a moment, but no longer than so many milliseconds, and gives how many it waited. Not on the window's thread.
          [let-typing-go-first (-> (>=/c 0) (>=/c 0))]))

(define pause 200)               ; milliseconds: longer than between two letters
(define last-typed -inf.0)
(define (now) (current-inexact-monotonic-milliseconds))
(define (typed!) (unless (equal? (getenv "WHICH") "goes-on") (set! last-typed (now))))

(define (let-typing-go-first most)
  (define began (now))
  (let wait ()
    (define left (- (min (+ began most) (+ last-typed pause)) (now)))
    (when (positive? left)
      (sleep (/ left 1000))
      (wait)))
  (- (now) began))
