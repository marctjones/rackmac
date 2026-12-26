#lang racket/base
;; For ending-test.rkt, in a process of its own: ends a part again and again while its threads work and allocate, and says whether the registry
;; is as it was. A freeze here stops this program and not the test (rackmac #935).
(require "../../main.rkt" "../made-part.rkt" "../support.rkt")

(define d (open! "text"))
(define before (current-registry))
(for ([round 40])
  (define p
    (load-made! 'busy #:needs '((documents read))
                '(define (work) (for/list ([i 200]) (make-vector 100 i)) (sleep 0) (work))
                '(define (start _grants)
                   (register! 'command 'busy (make-command 'busy void #:title "Busy" #:help "Does nothing."))
                   (register! 'change-listener 'busy (lambda (_c) (void)))
                   (for ([_ 4]) (start-work work)))))
  (insert! d 0 "x")
  (sleep (/ (modulo round 4) 1000))
  (end-part! p))
(displayln (if (and (equal? (current-registry) before) (= (string-length (text-now d)) 44)) "as it was" "changed"))
