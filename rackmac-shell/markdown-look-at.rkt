#lang racket/base
;; What a note's look says of a place, without a parse: a menu asks at every key whether its commands apply. The Markdown part makes the look (rackmac-parts/markdown/look.rkt).
(require racket/contract/base
         (only-in "../rally/rally/editor.rkt" decoration-from decoration-set? decoration-to decorations-in)
         (only-in "../rackmac-kernel/main.rkt" document-record-derived document-record?))
(provide (contract-out
          [look-at (-> document-record? exact-nonnegative-integer? list?)]))             ; empty until there is a look

;; The decorations that a place is in or at an end of.
(define (look-at record position)
  (define look (hash-ref (document-record-derived record) 'markdown-look #f))
  (if (decoration-set? look)
      (filter (lambda (d) (<= (decoration-from d) position (decoration-to d))) (decorations-in look (max 0 (sub1 position)) (add1 position)))
      '()))
