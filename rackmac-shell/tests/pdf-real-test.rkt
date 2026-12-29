#lang racket/base
;; A PDF file that is read by the program that Rackmac is shipped with, in the system's sandbox. A checkout has that program after `racket tools/package/pdf-program.rkt`; without it
;; there is nothing to test here.
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/draw.rkt" picture-pixels)
         "../../rackmac-pdf/tests/sample.rkt" "../pdf.rkt" "../pdf-program.rkt" "../start.rkt")
(define there? (procedure? (pdf-program)))

(define (color-at s page scale x y [turn 0])          ; x and y in points
  (define-values (at-x at-y) (values (inexact->exact (floor (* x scale))) (inexact->exact (floor (* y scale)))))
  (define-values (_w _h pixels) (picture-pixels (shown-pdf-picture s (pdf-area page scale at-x at-y 8 8 turn))))
  (for/list ([i 3]) (bytes-ref pixels i)))
(define-values (red white) (values '(255 0 0) '(255 255 255)))

(cond
  [(not there?) (printf "not tested: ~a\n" (pdf-program))]
  [else
   (start-shell!)
   (define s (read-shown-pdf (sample-pdf)))
   (test-case "it opens, with its sizes, names, headings and text"
     (check-pred shown-pdf? s)
     (check-equal? (shown-pdf-sizes s) #((612 . 792) (792 . 612) (612 . 792)))
     (check-equal? (for/list ([i 3]) (shown-pdf-page-name s i)) '("i" "ii" "1"))
     (check-equal? (map (lambda (h) (list (pdf-heading-title h) (pdf-heading-page h))) (shown-pdf-outline s)) '(("Welcome" 0) ("The end" 2)))
     (check-regexp-match #rx"Garden Open Day.*See the last page.*The web site" (shown-pdf-text s 0))
     (check-true (regexp-match? (regexp-quote sample-japanese) (shown-pdf-text s 0)))
     (check-regexp-match #rx"Scanned sideways" (shown-pdf-text s 1)))
   (test-case "its links"
     (define links #f)
     (shown-pdf-read-page! s 0 0 (lambda (_words its _marks) (set! links its)))
     (until "the links" (lambda () links))
     (check-equal? (map car (map pdf-link-target links)) '(place address))
     (check-equal? (second (pdf-link-target (first links))) 2)
     (check-equal? (second (pdf-link-target (second links))) "https://example.com/garden"))
   (test-case "its pictures, from the smallest to the largest"
     (for ([scale '(1/4 1 25/6 8 16)])
       (check-equal? (color-at s 2 scale 100 100) red (format "~a" scale))
       (check-equal? (color-at s 2 scale 300 100) white (format "~a" scale))))
   (test-case "a page that somebody turns"
     (check-true (shown-pdf-turn! s 2 90))
     (check-equal? (vector-ref (shown-pdf-sizes s) 2) '(792 . 612))
     (check-equal? (color-at s 2 1 (- 792 100) 100 90) red)
     (check-equal? (color-at s 2 1 100 100 90) white))
   (test-case "a file that is none"
     (check-regexp-match #rx"^This file cannot be read" (read-shown-pdf #"hello")))])
