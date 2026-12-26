#lang racket/base
(require rackunit "../pdf-place.rkt")
(define sizes (vector '(300 . 600) '(600 . 300) '(300 . 600)))
(define p (place-pages sizes 1))
(test-case "pages stand one below another"
  (check-equal? (pages-placed-tops p) #(12 824 1236 2048))
  (check-equal? (list (pages-placed-width p) (pages-placed-height p)) '(824 2048))
  (check-equal? (list (page-width p 1) (page-height p 1)) '(800 400))
  (check-equal? (map (lambda (y) (page-at p y)) '(-5 12 823 824 1235 1236 9999)) '(0 0 0 1 1 2 2))
  (define-values (from to) (pages-between p 700 1000))
  (check-equal? (list from to) '(0 1)))
(test-case "zoom"
  (check-equal? (fitting-zoom '(300 . 600) 'width 424 100) 1)
  (check-equal? (fitting-zoom '(300 . 600) 'page 424 424) 1/2)
  (check-equal? (fitting-zoom '(300 . 600) 'page 10 10) smallest-zoom)
  (check-equal? (map (lambda (z) (next-zoom z 'in)) '(1 1.1 0.999 16)) '(5/4 5/4 5/4 16))
  (check-equal? (map (lambda (z) (next-zoom z 'out)) '(1 1.1 1/10)) '(3/4 1 1/10)))
(test-case "what was in the middle stays there"
  (define double (place-pages sizes 2))
  (define offset (offset-after p double 924 200))       ; the middle of the second page
  (check-equal? (+ offset 100) (+ (vector-ref (pages-placed-tops double) 1) 400))
  (check-equal? (offset-after double p offset 200) 924))
(test-case "tiles"
  (check-equal? (tiles-between 1000 1200 0 0 1000 500) '((0 0 512 512) (512 0 488 512)))
  (check-equal? (tiles-between 1000 1200 600 1100 700 9999) '((512 1024 488 176)))
  (check-equal? (tiles-between 1000 1200 0 1300 1000 1400) '()))
