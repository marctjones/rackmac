#lang racket/base
(require rackunit "../brackets.rkt")
(define (everywhere _) #t)
(test-case "each bracket has its partner, both ways"
  (define s "f(a[1], {b})")
  (for ([pair '((1 . 11) (3 . 5) (8 . 10))])
    (check-equal? (partner-of s (car pair) everywhere) (cdr pair))
    (check-equal? (partner-of s (cdr pair) everywhere) (car pair))))
(test-case "one in a string does not count"
  (check-equal? (partner-of "(\")\")" 0 (lambda (i) (not (<= 1 i 3)))) 4))
(test-case "none, or one of another sort"
  (check-false (partner-of "(a" 0 everywhere))
  (check-false (partner-of "a)" 1 everywhere))
  (check-equal? (partner-of "(a]" 0 everywhere) 'wrong)
  (check-equal? (partner-of "[a)" 2 everywhere) 'wrong))
