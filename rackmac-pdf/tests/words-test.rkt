#lang racket/base
(require rackunit racket/list "../answers.rkt" "../words.rkt")
;; Lines of letters 6 wide and 10 high, 20 from one to the next.
(define (page . lines)
  (define text (apply string-append (add-between lines "\n")))
  (define places
    (for/fold ([all '()] [x 0] [y 0] #:result (reverse all)) ([c (in-string text)])
      (if (char=? c #\newline) (values (list* 0 0 0 0 all) 0 (+ y 20)) (values (list* (+ y 10) (+ x 6) y x all) (+ x 6) y))))
  (words-of text places))
(define (words-of text places) (pdf-words text (vector->immutable-vector (list->vector (map exact->inexact places)))))
(define w (page "Hi there" "you two"))
(test-case "places"
  (check-equal? (words-place-at w 1 5) 0)
  (check-equal? (words-place-at w 5 5) 1)
  (check-equal? (words-place-at w 400 5) 8 "beside the line is its end")
  (check-equal? (words-place-at w 1 24) 9)
  (check-equal? (words-place-at w 1 900) 9)
  (check-equal? (words-place-at (page "") 5 5) 0)
  (check-true (words-at? w 3 3))
  (check-false (words-at? w 3 15)))
(test-case "boxes, a word and a line"
  (check-equal? (words-boxes w 0 2) '((0.0 0.0 12.0 10.0)))
  (check-equal? (words-boxes w 3 12) '((18.0 0.0 48.0 10.0) (0.0 20.0 18.0 30.0)))
  (check-equal? (words-boxes w 5 5) '())
  (check-equal? (words-boxes w 90 99) '())
  (check-equal? (words-word-at w 5) '(3 . 8))
  (check-equal? (words-word-at w 8) '(3 . 8) "right after it")
  (check-equal? (words-word-at (page "a  b") 2) '(2 . 2))
  (check-equal? (words-line-at w 10) '(9 . 16)))
(test-case "columns do not become one box"
  (check-equal? (words-boxes (words-of "ab" '(0 0 6 10 200 0 206 10)) 0 2) '((0.0 0.0 6.0 10.0) (200.0 0.0 206.0 10.0))))
(test-case "finding"
  (check-equal? (words-find "Tea and tea" "tea") '((0 . 3) (8 . 11)))
  (check-equal? (words-find "Tea and tea" "tea" #:case? #t) '((8 . 11)))
  (check-equal? (words-find "one\ntwo" "one two") '((0 . 7)))
  (check-equal? (words-find "a contin-\nued line" "continued") '((2 . 13)))
  (check-equal? (words-find "1.5 (x)" "(X)") '((4 . 7)))
  (check-equal? (words-find "abc" "  ") '()))
