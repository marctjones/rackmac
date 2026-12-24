#lang racket/base
;; Lines round shapes as outlines to be filled.
(require rackunit racket/list "../outline.rkt")
;; Twice the area that a part goes round: its sign says which way.
(define (area points)
  (for/sum ([a (in-list points)] [b (in-list (append (cdr points) (list (car points))))]) (- (* (car a) (cdr b)) (* (car b) (cdr a)))))
(define square '((move 0 0) (line 10 0) (line 10 10) (line 0 10) (close)))

(test-case "parts and curves as corners"
  (check-equal? (flatten-steps square) '((#t (0 . 0) (10 . 0) (10 . 10) (0 . 10))))
  (define curved (cdr (first (flatten-steps '((move 0 0) (curve 0 5 5 10 10 10)) 4))))
  (check-equal? (length curved) 5)
  (check-equal? (last curved) '(10 . 10)))
(test-case "all that a line is made of goes round the same way, whichever way the shape does"
  (for ([steps (in-list (list square '((move 0 0) (line 0 10) (line 10 10) (line 10 0) (close)) '((move 0 0) (line 9 1) (line 2 8) (line 9 9))))])
    (for ([p (in-list (flatten-steps (line-steps steps 2)))]) (check-true (positive? (area (cdr p)))))))
(test-case "a corner is filled out"
  (define points (append-map cdr (flatten-steps (line-steps square 2))))
  (check-true (for/or ([p (in-list points)]) (and (< (abs (+ (car p) 1)) 1e-6) (< (abs (+ (cdr p) 1)) 1e-6)))))
(test-case "dashes: drawn and left out in turn"
  (define dashes (flatten-steps (line-steps '((move 0 0) (line 10 0)) 1 #:dashes '(2 2))))
  (check-equal? (map (lambda (p) (apply min (map car (cdr p)))) dashes) '(0 4 8)))
(test-case "an arrow, a line of no length, and nothing"
  (check-equal? (length (flatten-steps (line-steps '((move 0 0) (line 50 0)) 2 #:tail? #t))) 2)
  (check-equal? (line-steps '((move 0 0) (line 0 0)) 2 #:tail? #t) '())
  (check-equal? (line-steps '() 2) '()))
