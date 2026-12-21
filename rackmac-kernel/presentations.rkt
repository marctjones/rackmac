#lang racket/base
;; Richer presentations of a value, as registry data (docs/PRESENTATIONS.md §9).
(require racket/contract/base "private/presentation.rkt" "private/presented.rkt" "private/resolve.rkt")

(provide
 define-presentation define-inline-presentation
 (contract-out
  [struct presentation ([name symbol?] [for symbol?] [title string?] [view any/c] [priority real?]) #:omit-constructor]
  [struct inline-presentation ([name symbol?] [for symbol?] [size procedure?] [draw procedure?] [replace? boolean?]) #:omit-constructor]
  [presentations-for (-> presented? scope-chain? (listof presentation?))]))
