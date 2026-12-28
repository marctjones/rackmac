#lang racket/base
;; A formula as it stands in a cell. A file writes one that fills a column of cells once, for the first of them, and the others say only that they
;; have the same one: that is a moved, whose text is made when somebody looks at it.
(require racket/contract/base "references.rkt")
(provide
 letters->column column->letters
 (struct-out moved) (struct-out spread)      ; without a contract, for the reason in sheet.rkt
 (contract-out [formula->string (-> (or/c string? moved? spread?) string?)]
               [one-cell? (-> spread? boolean?)]))      ; an array formula with one result

(struct moved (text rows columns) #:authentic)     ; a string, and two whole numbers: how far it is from the cell that has the text
;; One whose result fills a range of cells, as "B2:B9" names it, or a table of what-ifs, which has no text.
(struct spread (text range) #:authentic)

(define (one-cell? f) (not (regexp-match? #rx":" (spread-range f))))

(define (formula->string f)
  (cond [(string? f) f]
        [(spread? f) (spread-text f)]
        [else (formula-shifted (moved-text f) (moved-rows f) (moved-columns f))]))
