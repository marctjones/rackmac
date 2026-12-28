#lang racket/base
;; What a note's look says of a place, without a parse: a menu asks at every key whether its commands apply. The Markdown part makes the look (rackmac-parts/markdown/look.rkt).
(require racket/contract/base
         (only-in "../rally/rally/editor.rkt" decoration-from decoration-kind decoration-set? decoration-spec decoration-to decorations-in rope-ref-string styled-style styled?)
         (only-in "../rackmac-kernel/main.rkt" document-record-derived document-record-value document-record?) (only-in "../rackmac-kernel/part/text.rkt" document-text))
(provide (contract-out
          [look-at (-> document-record? exact-nonnegative-integer? list?)]             ; empty until there is a look
          [link-in-brackets-at? (-> document-record? exact-nonnegative-integer? boolean?)]))

;; The decorations that a place is in or at an end of.
(define (look-at record position)
  (define look (hash-ref (document-record-derived record) 'markdown-look #f))
  (if (decoration-set? look)
      (filter (lambda (d) (<= (decoration-from d) position (decoration-to d))) (decorations-in look (max 0 (sub1 position)) (add1 position)))
      '()))
(define (link-in-brackets-at? record position)
  (define text (document-text (document-record-value record)))
  (for/or ([d (in-list (look-at record position))])
    (define spec (decoration-spec d))
    (and (eq? (decoration-kind d) 'mark) (styled? spec) (eq? (styled-style spec) 'link) (< (decoration-from d) (decoration-to d))
         (string=? (rope-ref-string text (decoration-from d) (add1 (decoration-from d))) "["))))
