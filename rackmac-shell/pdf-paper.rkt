#lang racket/base
;; The pages of a PDF file for a printer (rackmac #1022). The program that reads the file is kept apart, and the system's own reader is not given a stranger's file, so what goes to the
;; printer is a picture of each page, as fine as printers print text. Rally holds all pages until it has made them into one job, so many pages are less fine, and very many cannot go at once.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon)
         (only-in "../rally/rally/print.rkt" print-page print-page?) (only-in "../rally/rally/draw.rkt" draw-image-scaled!)
         (only-in "../rackmac-pdf/main.rkt" most-drawn) "pdf.rkt")
(define count/c exact-nonnegative-integer?)
(provide
 (contract-out
  ;; The pages that a person writes, by the names the file gives them: 3, iv, 12-40, or several of these with commas. #f is all of them. '() when one is not there.
  [pdf-pages-named (-> shown-pdf? (or/c #f string?) (listof count/c))]
  [most-pdf-pages (-> shown-pdf? (and/c (listof count/c) pair?) count/c)]        ; how many such pages can go at once
  ;; Makes them, away from the window's thread, and gives what stops it: then neither is called. done and failed are called on the window's thread.
  [pdf-on-paper (-> shown-pdf? (and/c (listof count/c) pair?) (-> (listof print-page?) any) (-> exn:fail? any) (-> any))]))

(define (pdf-pages-named s words)
  (define (named w) (shown-pdf-page-named s w))
  ;; a name can have a hyphen in it, such as A-3
  (define (range w)
    (cond [(named w) => list]
          [else (for/or ([at (in-list (regexp-match-positions* #rx"[-\u2013]" w))])
                  (define-values (from to) (values (named (substring w 0 (car at))) (named (substring w (cdr at)))))
                  (and from to (<= from to) (range-of from to)))]))
  (cond [(not words) (range-of 0 (sub1 (shown-pdf-count s)))]
        [else (define all (for/list ([w (in-list (string-split words ","))]) (range w)))
              (if (andmap values all) (append* all) '())]))
(define (range-of from to) (for/list ([i (in-range from (add1 to))]) i))

(define-values (finest coarsest most-bytes) (values 300 150 400000000))      ; dots to an inch, and all pictures together
(define (inches s i) (let ([size (vector-ref (shown-pdf-sizes s) i)]) (/ (* (car size) (cdr size)) 72 72)))      ; square ones
(define (bytes-at dots s pages) (* 4 dots dots (for/sum ([i (in-list pages)]) (min (inches s i) (/ most-drawn dots dots)))))
(define (most-pdf-pages s pages)
  (define all (bytes-at coarsest s pages))
  (if (<= all most-bytes) (length pages) (max 1 (inexact->exact (floor (* (length pages) (/ most-bytes all)))))))

(define (pdf-on-paper s pages done failed)
  (define dots (max coarsest (min finest (sqrt (/ most-bytes (max 1 (bytes-at 1 s pages)))))))
  (define turns (shown-pdf-turns s))
  (define sizes (shown-pdf-sizes s))
  (define going? #t)
  (define (on-window proc v) (call-soon (lambda () (when going? (set! going? #f) (proc v)))))
  (define (page i)
    (define-values (w h) (let ([size (vector-ref sizes i)]) (values (car size) (cdr size))))
    ;; a little under the most, since each side is rounded up
    (define scale (min (/ dots 72) (sqrt (/ (* 0.99 most-drawn) (* w h)))))
    (define (whole v) (max 1 (inexact->exact (ceiling (* scale v)))))
    (define picture (shown-pdf-picture s (pdf-area i scale 0 0 (whole w) (whole h) (hash-ref turns i 0))))
    (unless picture (error (format "Page ~a cannot be shown. Print Pages in the File menu prints the others." (shown-pdf-page-name s i))))
    (print-page w h (lambda (g) (draw-image-scaled! g picture 0 0 (/ (whole w) scale) (/ (whole h) scale)))))
  (void (thread (lambda ()
                  (with-handlers ([exn:fail? (lambda (e) (on-window failed e))])
                    (define made (for/list ([i (in-list pages)] #:break (not going?)) (page i)))
                    (when going? (on-window done made))))))
  (lambda () (set! going? #f)))
