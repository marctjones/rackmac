#lang racket/base
;; What a filter knows a cell by: its text, "" for an empty one; or its date, of which a filter may name only the year, or the year and the month.
(require racket/contract/base)
(provide key/c)
(define key/c (or/c string? (list/c exact-integer?) (list/c exact-integer? exact-integer?) (list/c exact-integer? exact-integer? exact-integer?)))
