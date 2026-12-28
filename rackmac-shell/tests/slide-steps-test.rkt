#lang racket/base
;; Where a slide show goes, without a window (rackmac-parts/slides/steps.rkt).
(require "isolated.rkt" "part-code.rkt" (only-in "support.rkt" start-shell!) rackunit)

(start-shell!)
(part-names 'slides "steps.rkt" show-step show-displays clock-text)

(define (go at to hidden #:count [count 5]) (show-step at to #:count count #:hidden? (lambda (i) (memv i hidden))))

(test-case "from slide to slide, without the hidden ones"
  (check-equal? (go 0 'next '()) 1)
  (check-equal? (go 0 'next '(1 2)) 3)
  (check-equal? (go 3 'previous '(1 2)) 0)
  (check-equal? (go 0 'first '(0)) 1)
  (check-equal? (go 0 'last '(4)) 3)
  (check-equal? (go 2 'next '(2)) 3 "a show may begin with a hidden one"))
(test-case "after the last slide is the end, and one can go back from it"
  (check-equal? (go 4 'next '()) 'end)
  (check-equal? (go 3 'next '(4)) 'end)
  (check-equal? (go 'end 'next '()) 'end)
  (check-equal? (go 'end 'previous '(4)) 3)
  (check-equal? (go 'end 'first '()) 0))
(test-case "where there is nothing to go to it stays"
  (check-equal? (go 0 'previous '()) 0)
  (check-equal? (go 1 'previous '(0)) 1)
  (check-equal? (go 2 'first '(0 1 2 3 4)) 2)
  (check-equal? (go 'end 'previous '(0 1 2 3 4)) 'end))
(test-case "which display has what"
  (define (displays n #:swapped? [swapped? #f]) (call-with-values (lambda () (show-displays n #:swapped? swapped?)) list))
  (check-equal? (displays 1) '(0 #f))
  (check-equal? (displays 1 #:swapped? #t) '(0 #f))
  (check-equal? (displays 2) '(1 0))
  (check-equal? (displays 3) '(1 0))
  (check-equal? (displays 2 #:swapped? #t) '(0 1)))
(test-case "the clock"
  (check-equal? (map clock-text '(0 999 61000 3725000.5)) '("0:00" "0:00" "1:01" "1:02:05")))
