#lang racket/base
;; What a view answered as a table of Markdown, which follows nothing: for Freeze Results, and for a note that leaves Rackmac (rackmac #769). Days are written as
;; dates, since "Friday" is another day next week.
(require racket/contract/base racket/list racket/string (only-in "../rackmac-markdown/tables.rkt" new-table) "view-query.rkt")
(provide (contract-out [answer-table (-> answer? #:line-break string? string?)]))       ; of an answer that has a row

(define (answer-table a #:line-break break)
  (define grouped (answer-grouped-by a))
  (define rows (for*/list ([g (in-list (answer-groups a))] [r (in-list (group-rows g))]) (append (if grouped (list (value-words (group-name g))) '()) (map value-words (row-cells r)))))
  (define totals (if (answer-totals a) (list (append (if grouped '("") '()) (cons "Total" (map (lambda (t) (if t (value-words t) "")) (rest (answer-totals a)))))) '()))
  (new-table (append (list (map string-titlecase (append (if grouped (list grouped) '()) (answer-columns a)))) rows totals) #:line-break break))
