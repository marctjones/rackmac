#lang racket/base
;; What is typed goes before work in the background that holds the processor for a while each time, such as reading a picture: that cannot be broken off,
;; and a letter waits until it is done (#1085).
(require racket/contract/base)
(provide (contract-out [typed! (-> void?)]                     ; a letter was typed just now
                       [let-typing-go-first (-> void?)]))      ; before each piece of such work, not on the window's thread

(define last-typed -inf.0)
(define (now) (current-inexact-monotonic-milliseconds))
(define (typed!) (set! last-typed (now)))

(define pause 200)             ; milliseconds without a letter: longer than between two of them
(define longest-wait 1000)     ; whoever goes on typing still sees it come
(define (let-typing-go-first)
  (unless (getenv "UNGROUPED") (wait-for-pause)))
(define (wait-for-pause)
  (define end (+ (now) longest-wait))
  (let wait ()
    (define quiet-at (min end (+ last-typed pause)))
    (when (< (now) quiet-at)
      (sleep (/ (- quiet-at (now)) 1000))
      (wait))))
