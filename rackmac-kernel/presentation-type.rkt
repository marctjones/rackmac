#lang racket/base
;; Presentation types: what an argument of a command must be (docs/PRESENTATIONS.md §4).
(require racket/contract/base (only-in "private/doors.rkt" file-to-read-type file-to-write-type folder-to-read-type folder-to-write-type)
         "private/presentation-type.rkt" "private/registry.rkt")

(provide
 define-presentation-type
 (contract-out
  [struct presentation-type
    ([name symbol?] [contract flat-contract?] [parent (or/c #f symbol?)] [noun string?] [read (or/c #f procedure?)]
     [candidates (or/c #f procedure?)] [default (or/c #f symbol?)] [reference (or/c #f procedure?)]
     [dereference (or/c #f procedure?)] [examples list?] [doc (or/c #f string?)])
    #:omit-constructor]
  [presentation-type-accepts? (-> presentation-type? any/c boolean?)]
  [presentation-type-ancestors (-> presentation-type? registry? (listof symbol?))]
  [value-type presentation-type?]
  [text-type presentation-type?]
  [text-range-type presentation-type?]
  [document-type presentation-type?]
  [number-type presentation-type?]
  [string-type presentation-type?]
  [boolean-type presentation-type?]
  [symbol-type presentation-type?]
  [one-of-type (-> string? (or/c (non-empty-listof string?) (-> any/c (listof string?))) presentation-type?)]
  [file-to-read-type presentation-type?]
  [file-to-write-type presentation-type?]
  [folder-to-read-type presentation-type?]
  [folder-to-write-type presentation-type?]))
