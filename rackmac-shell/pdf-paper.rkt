#lang racket/base
;; The pages of a PDF file for a printer (rackmac #1022). The program that reads the file is kept apart, and the system's own reader is not given a stranger's file, so what goes to the
;; printer is a picture of each page, as fine as printers print text. Rally draws one page at a time and lets go of it before the next (rally #661), so each picture is made when its page is
;; drawn, and that of the page after it meanwhile. However many there are, two are in memory.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon)
         (only-in "../rally/rally/print.rkt" print-page print-page?) (only-in "../rally/rally/draw.rkt" draw-image-scaled! picture?)
         (only-in "../rackmac-pdf/main.rkt" most-drawn) "pdf.rkt")
(define count/c exact-nonnegative-integer?)
(provide
 (contract-out
  ;; The pages that a person writes, by the names the file gives them: 3, iv, 12-40, or several of these with commas. #f is all of them. '() when one is not there.
  [pdf-pages-named (-> shown-pdf? (or/c #f string?) (listof count/c))]
  ;; done: is given the pages when the picture of the first is made. failed: why a page cannot be printed, the first one or a later one when it is drawn. Both are called on the
  ;; window's thread. Gives what stops it: then neither is called, and no page can be drawn any more.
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

(define dots 300)      ; to an inch, unless that is more than the program draws at once
(define home (current-custodian))      ; the pages are drawn after the command that asked for them has ended

(define (pdf-on-paper s pages done failed)
  (define turns (shown-pdf-turns s))
  (define asked (list->vector pages))
  (define going? #t)
  (define (stop!) (set! going? #f))
  (define (fail! e) (when going? (stop!) (failed e)))
  (define (size-of i) (let ([size (vector-ref (shown-pdf-sizes s) i)]) (values (car size) (cdr size))))
  ;; of a page: how many pixels to a point, and how many across and down. A little under the most, since each side is rounded up.
  (define (pixels-of i)
    (define-values (w h) (size-of i))
    (define scale (min (/ dots 72) (sqrt (/ (* 0.99 most-drawn) (* w h)))))
    (define (whole v) (max 1 (inexact->exact (ceiling (* scale v)))))
    (values scale (whole w) (whole h)))
  (define (picture-of i)
    (define-values (scale across down) (pixels-of i))
    (or (shown-pdf-picture s (pdf-area i scale 0 0 across down (hash-ref turns i 0)))
        (error (format "Page ~a cannot be shown. Print Pages in the File menu prints the others." (shown-pdf-page-name s i)))))
  ;; Begins to make the picture for a place in asked, and gives what waits for it: the picture, or what went wrong.
  (define (begin-picture n)
    (define its #f)
    (define maker (parameterize ([current-custodian home]) (thread (lambda () (set! its (with-handlers ([exn:fail? values]) (picture-of (vector-ref asked n))))))))
    (lambda () (thread-wait maker) its))
  ;; The printer may want only some of the pages, or one again: then its picture is made when it is asked for.
  (define-values (ahead ahead-picture) (values 0 (begin-picture 0)))
  (define (take-picture! n)
    (define its ((if (eqv? n ahead) ahead-picture (begin-picture n))))
    (define next (add1 n))
    (cond [(< next (vector-length asked)) (set! ahead next) (set! ahead-picture (begin-picture next))]
          [else (set! ahead #f) (set! ahead-picture #f)])
    its)
  (define (page n)
    (define i (vector-ref asked n))
    (define-values (w h) (size-of i))
    (define-values (scale across down) (pixels-of i))
    (print-page w h
                (lambda (g)
                  (define its (and going? (take-picture! n)))
                  (unless (picture? its)
                    (define wrong (or its (exn:fail "Printing was stopped." (current-continuation-marks))))
                    (fail! wrong)
                    (raise wrong))
                  (draw-image-scaled! g its 0 0 (/ across scale) (/ down scale)))))
  (define first-picture ahead-picture)
  (void (thread (lambda ()
                  (define its (first-picture))
                  (call-soon (lambda () (when going? (if (picture? its) (done (for/list ([n (in-range (vector-length asked))]) (page n))) (fail! its))))))))
  stop!)
