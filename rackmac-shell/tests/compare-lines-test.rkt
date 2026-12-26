#lang racket/base
(require rackunit racket/list racket/string "../compare-lines.rkt")
(define (rows a b #:most [most 2000]) (for/list ([p (lines-beside (string-split a "," #:trim? #f) (string-split b "," #:trim? #f) #:most most)]) (list (line-pair-left p) (line-pair-right p) (line-pair-same? p))))
(test-case "lines that are in both stand beside one another, with a gap where one side has none"
  (check-equal? (rows "a,b,c" "a,c") '((1 1 #t) (2 #f #f) (3 2 #t)))
  (check-equal? (rows "a,c" "a,b,c") '((1 1 #t) (#f 2 #f) (2 3 #t)))
  (check-equal? (rows "a,b,c,d" "a,x,d") '((1 1 #t) (2 2 #f) (3 #f #f) (4 3 #t)))
  (check-equal? (rows "" "") '() "an empty text has no lines"))
(test-case "the differences, by where they start"
  (check-equal? (differences (lines-beside '("a" "b" "c" "d") '("x" "y" "c" "e"))) '(0 3))
  (check-equal? (differences (lines-beside '("a") '("a"))) '()))
(test-case "where two lines differ"
  (define (mid a b) (call-with-values (lambda () (middle a b)) list))
  (check-equal? (mid "a = 1;" "a = 23;") '(4 5 6))
  (check-equal? (mid "aa" "aaa") '(2 2 3))
  (check-equal? (mid "same" "same") '(4 4 4)))
(test-case "both sides have all of their lines, in order, however much differs"
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed 904)
    (for* ([_ 200] [most '(0 2 2000)])
      (define (some) (for/list ([_ (random 12)]) (string (string-ref "abcd" (random 4)))))
      (define-values (a b) (values (some) (some)))
      (define pairs (lines-beside a b #:most most))
      (check-equal? (filter-map line-pair-left pairs) (range 1 (add1 (length a))))
      (check-equal? (filter-map line-pair-right pairs) (range 1 (add1 (length b))))
      (for ([p pairs] #:when (line-pair-same? p)) (check-equal? (list-ref a (sub1 (line-pair-left p))) (list-ref b (sub1 (line-pair-right p))))))))
