#lang racket/base
;; Files that hold one list of plain data, `(require rackmac/data)`: read with where each element stands, so that a part can
;; change one element and leave the rest as the person wrote it.
(require racket/contract/base "../private/data-reader.rkt")
(provide (contract-out
          [data? (-> any/c boolean?)]
          [read-elements (-> string? (listof (list/c data? exact-nonnegative-integer? exact-nonnegative-integer? exact-positive-integer?)))]))
