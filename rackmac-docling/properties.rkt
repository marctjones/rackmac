#lang racket/base
;; What is needed to know a Docling document by its bytes, and of the properties of its text (text.rkt), without what reads and writes one. So it is quick to load.
(require racket/contract/base)
(provide (contract-out
          [docling-mark byte-regexp?]                                        ; what the bytes of every such document have in them
          [plain-paragraph (listof pair?)]                                   ; what the break of an ordinary paragraph says
          [heading-number (-> string? (or/c #f exact-integer?) (or/c #f exact-positive-integer?))]
          [outline-pairs (-> string? (or/c #f exact-integer?) list?)]))

;; It can be anywhere, for the keys can be sorted.
(define docling-mark #px#"\"schema_name\"\\s*:\\s*\"DoclingDocument\"")
(define plain-paragraph '((docling-item . ("text" #f))))
;; A document's title is the first level and a section's heading of level 1 the second, as in what Docling makes of it.
(define (heading-number label level)
  (cond [(string=? label "title") 1]
        [(member label '("section_header" "field_heading")) (max 2 (min 6 (add1 (or level 1))))]
        [else #f]))
(define (outline-pairs label level)
  (define n (heading-number label level))
  (if n (list (cons 'word-outline n) (cons 'word-next plain-paragraph)) '()))
