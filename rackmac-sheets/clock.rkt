#lang racket/base
;; Formulas that ask for the day or the time, TODAY and NOW: a file has what they came to when it was saved, and it is shown on another day.
(require racket/contract/base racket/list "calculate.rkt" "formula.rkt" "sheet.rkt")
(provide
 (contract-out
  [clock-cells (-> (vectorof sheet? #:flat? #t) (listof list?))]          ; (list sheet row column) of each that asks for it
  [time-now (-> boolean? real?)]                                          ; here, as a number of the calendar that begins in 1904, or else in 1900
  ;; Values worked out again, put in their cells: (list sheet row column value) for each.
  [with-values (-> (vectorof sheet? #:flat? #t) (listof list?) (vectorof sheet? #:flat? #t))]
  ;; The sheets of a file with those cells as of now, and the ones that use them. All its sheets, also those that do not show, with rows and columns as the file counts
  ;; them. hidden: the hidden rows of each, in order; filtered?: for each, whether a filter hides them. What cannot be worked out here stays as the file has it.
  [as-of-now (-> (vectorof sheet? #:flat? #t) #:hidden (vectorof vector?) #:filtered? (vectorof boolean?) #:date1904? boolean? (vectorof sheet? #:flat? #t))]))

(define clock #px"(?i:\\b(?:TODAY|NOW)\\s*[(])")
(define (clock-cells sheets)
  (for*/list ([(s i) (in-parallel (in-vector sheets) (in-naturals))] [l (in-vector (sheet-lines s))] [c (in-vector (line-cells l))]
              #:when (let ([f (cell-formula c)]) (and f (regexp-match? clock (cond [(string? f) f] [(moved? f) (moved-text f)] [else (spread-text f)])))))
    (list i (line-row l) (cell-column c))))

(define (time-now date1904?)
  (define now (current-seconds))
  (+ (/ (+ now (date-time-zone-offset (seconds->date now))) 86400) (if date1904? 24107 25569)))

(define (with-values sheets results)
  (define by-sheet
    (for/fold ([all (hasheqv)]) ([r (in-list results)])
      (hash-update all (first r) (lambda (h) (hash-update h (second r) (lambda (its) (hash-set its (third r) (fourth r))) (hasheqv))) (hasheqv))))
  (for/vector #:length (vector-length sheets) ([s (in-vector sheets)] [i (in-naturals)])
    (define its (hash-ref by-sheet i #f))
    (if its
        (with-cells s (for/hasheqv ([(r cells) (in-hash its)])
                        (values r (for/hasheqv ([(c v) (in-hash cells)])
                                    (define old (cell-at s r c))
                                    (values c (cell c v (if old (cell-style old) 0) (and old (cell-formula old))))))))
        s)))

(define (as-of-now sheets #:hidden hidden #:filtered? filtered? #:date1904? date1904?)
  (define asking (clock-cells sheets))
  (if (null? asking)
      sheets
      (with-values sheets
        (filter (lambda (r) (not (eq? (fourth r) '?)))
                (recalculated #:sheets sheets #:changed asking #:names (hash) #:tables '() #:hidden hidden #:date1904? date1904? #:today (time-now date1904?)
                              #:filtered (lambda (i) (if (vector-ref filtered? i) (list (cons 0 (sheet-rows (vector-ref sheets i)))) '())))))))
