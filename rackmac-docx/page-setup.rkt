#lang racket/base
;; The page of a section (sections.rkt), without what reads and writes one: whoever only has such values need not load that.
(require racket/contract/base)
(provide section-start/c
         (contract-out
          ;; In twips. start: how it begins.
          [struct page ([start section-start/c] [width real?] [height real?] [top real?] [bottom real?] [left real?] [right real?])]))
(define section-start/c (or/c 'next-page 'continuous 'even-page 'odd-page 'column))
(struct page (start width height top bottom left right) #:transparent)
