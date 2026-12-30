#lang racket/base
;; What holds the processor for a while waits until nobody types, but not for ever (#1085).
(require "isolated.rkt" rackunit "../typing-first.rkt")

(define (now) (current-inexact-monotonic-milliseconds))
(define (waits) (let ([start (now)]) (let-typing-go-first) (- (now) start)))

(test-case "it waits for a pause after the last letter, and not when nobody typed"
  (define before (waits))
  (typed!)
  (define after (waits))
  (check-true (>= after 150) (format "~a ms" after))
  (check-true (< before after)))

(test-case "somebody who types without a pause does not hold it up for good"
  (define typist (thread (lambda () (let loop () (typed!) (sleep 0.02) (loop)))))
  (define work (thread let-typing-go-first))
  (check-not-false (sync/timeout 30 work))
  (check-false (thread-dead? typist))
  (kill-thread typist))
