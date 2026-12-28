#lang racket/base
;; Where a picture is in its pane, and how large.
(require "isolated.rkt" "part-code.rkt" (only-in "support.rkt" start-shell!) rackunit (only-in "../shown-picture.rkt" level-for))

(start-shell!)
(part-names 'pictures "place.rkt" fit-zoom held-zoom next-zoom start-of middle-about largest-zoom)

(test-case "fit: all of it, and never larger than it is"
  (check-equal? (fit-zoom 1000 500 500 500) 1/2)
  (check-equal? (fit-zoom 500 1000 500 500) 1/2)
  (check-equal? (fit-zoom 10 10 500 500) 1)
  (check-equal? (fit-zoom 10 10 0 0) 1))

(test-case "steps"
  (check-equal? (next-zoom 1 #t) 5/4)
  (check-equal? (next-zoom 1 #f) 3/4)
  (check-equal? (next-zoom 0.4 #t) 1/2)
  (check-equal? (next-zoom largest-zoom #t) largest-zoom)
  (check-equal? (held-zoom 1000 1) largest-zoom)
  (check-equal? (held-zoom 1/1000 1/100) 1/100))      ; a huge picture may be as small as it takes to fit

(test-case "a small picture is in the middle, and a large one leaves no gap"
  (check-equal? (start-of 0 100 1 300) 100)
  (check-equal? (start-of 0 1000 1 300) 0)
  (check-equal? (start-of 1000 1000 1 300) -700)
  (check-equal? (start-of 500 1000 1 300) -350))

(test-case "zooming leaves the point under the pointer where it is"
  (define (point middle zoom at) (/ (- at (start-of middle 1000 zoom 300)) zoom))
  (define new (middle-about 500 1000 1 2 300 40))
  (check-equal? (point new 2 40) (point 500 1 40)))

(test-case "the halving that is drawn has enough pixels"
  (check-equal? (level-for 1 5) 0)
  (check-equal? (level-for 0.6 5) 0)
  (check-equal? (level-for 1/2 5) 1)
  (check-equal? (level-for 0.2 5) 2)
  (check-equal? (level-for 1/1000 3) 2)
  (check-equal? (level-for 1/8 1) 0))
