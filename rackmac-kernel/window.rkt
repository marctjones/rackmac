#lang racket/base
;; For the program that has the window: the libraries it offers to parts, and a part's code on the window's thread
;; (docs/ELEMENTS.md, docs/KERNEL.md §9.7).
(require racket/contract/base "private/compartment.rkt" "private/grant.rkt" "private/libraries.rkt")
(provide
 (contract-out
  [offer-library! (->* (symbol? path? namespace? #:identity string?) (#:needs (or/c #f known-request?)) void?)]
  [hand-over (-> any/c (-> procedure? any/c) any/c)]
  [handed-over? (-> any/c boolean?)]
  [call-window (-> (-> any) any)]
  [call-view (-> procedure? any)]))
(define (handed-over? v) (in-place? v))
