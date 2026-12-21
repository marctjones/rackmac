#lang racket/base
;; The loader: a manifest read as data, and a unit loaded inside its owner and limits (docs/KERNEL.md §9.3, docs/TRUST.md
;; §5).
(require racket/contract/base "private/ambient.rkt" "private/loader.rkt")

(provide
 (contract-out
  [struct manifest
    ([name string?] [id string?] [version string?] [api exact-positive-integer?] [main string?] [layer (or/c 'confined 'trusted)]
     [requests (listof capability-request?)] [source (or/c #f string?)])
    #:omit-constructor]
  [capability-request? (-> any/c boolean?)]
  [read-manifest (-> path-string? manifest?)]
  [exn:fail:rackmac:manifest? (-> any/c boolean?)]
  [exn:fail:rackmac:manifest-field (-> exn:fail:rackmac:manifest? symbol?)]
  [load-unit!
   (->* (path-string?) (#:layer (or/c 'service 'trusted 'confined) #:limits limits? #:id (or/c #f symbol?))
        (values owner? (or/c 'loaded (list/c 'failed string?))))]))
