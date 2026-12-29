#lang racket/base
;; The pages of a PDF file on paper: which ones are meant, and their pictures. With the stand-in of rackmac-pdf for the program that reads PDF.
(require "isolated.rkt" "support.rkt" rackunit compiler/find-exe racket/list
         (only-in "../../rally/rally/print.rkt" print-page-draw print-page-height print-page-width) (only-in "../../rally/rally/draw.rkt" picture-pixels render-picture)
         (only-in "../../rackmac-pdf/main.rkt" program) "../../rackmac-pdf/tests/stand-in.rkt" "../pdf.rkt" "../pdf-paper.rkt" "../pdf-program.rkt" "../start.rkt")
(start-shell!)
(use-pdf-program!
 (lambda ()
   (define-values (p out in err) (subprocess #f #f #f (find-exe) stand-in-program))
   (program in out err p (lambda () (subprocess-kill p #t)))))
(define (read-file . said) (read-shown-pdf (apply stand-in-file said)))

(test-case "the pages that somebody asks for, by the names that the file gives"
  (define s (read-file '(labels "i" "II" "1" "") '(page 10 10) '(page 10 10) '(page 10 10) '(page 10 10)))
  (check-equal? (map (lambda (w) (pdf-pages-named s w)) '(#f "ii" "i-1" "1, 4" "4-i" "x" "")) '((0 1 2 3) (1) (0 1 2) (2 3) () () ()))
  (check-equal? (pdf-pages-named (read-file '(labels "A-1" "A-2") '(page 10 10) '(page 10 10)) "A-1-A-2") '(0 1)))

(test-case "for paper each page is a picture, made when the page is drawn, and one that cannot be shown stops it"
  (define s (read-file '(page 72 36 (part 255 0 0 0 0 36 36)) '(page 72 36 (crash)) '(page 612 792)))
  (define (on-paper pages) (set! wrong #f) (define got #f) (set! stop! (pdf-on-paper s pages (lambda (its) (set! got its)) (lambda (e) (set! wrong (exn-message e))))) (until "the pages" (lambda () (or got wrong))))
  (define-values (wrong stop!) (values #f void))
  (define (draw page) (picture-pixels (render-picture (print-page-width page) (print-page-height page) (print-page-draw page))))
  (define page (first (on-paper '(0))))
  (check-equal? (list (print-page-width page) (print-page-height page)) '(72 36))
  (define-values (w _h pixels) (picture-pixels (render-picture 72 36 (print-page-draw page))))
  (define (color x y) (for/list ([i 3]) (bytes-ref pixels (+ (* 4 (+ x (* w y))) i))))
  (check-equal? (list (color 10 10) (color 60 10)) '((255 0 0) (255 255 255)))
  (check-regexp-match #rx"^Page 2 cannot be shown" (on-paper '(1)))
  (define with-a-bad-one (on-paper '(0 1 2)))
  (check-equal? (length with-a-bad-one) 3)
  (define (draws? page) (define-values (across down _pixels) (draw page)) (and (positive? across) (positive? down)))
  (check-true (draws? (first with-a-bad-one)))
  (check-false wrong)
  (check-exn #rx"^Page 2 cannot be shown" (lambda () (draw (second with-a-bad-one))))
  (check-regexp-match #rx"^Page 2 cannot be shown" wrong "the person is told")
  ;; however many they are, in any order, and again
  (define many (on-paper (append (for/list ([_ 1000]) 0) '(2))))
  (check-equal? (length many) 1001)
  (define-values (w2 _h2 far) (draw (list-ref many 700)))
  (check-equal? (for/list ([i 3]) (bytes-ref far (+ (* 4 (+ 10 (* w2 10))) i))) '(255 0 0))
  (check-true (and (draws? (last many)) (draws? (first many))))
  (stop!)
  (check-exn #rx"stopped" (lambda () (draw (second many))))
  (check-false wrong "whoever stopped it knows")
  (define stopped? #t)
  ((pdf-on-paper s '(0) (lambda _ (set! stopped? #f)) void))
  (for ([_ 5]) (sleep 0.05) (turns 3))
  (check-true stopped?))
