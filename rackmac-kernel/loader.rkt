#lang racket/base
;; The loader: a part, read as data, compiled and run in a compartment of its own (docs/REDESIGN.md §3.3, §3.5). Until
;; grants replace the layers of trust there is also the older kind, an extension loaded inside its owner and limits
;; (docs/KERNEL.md §9.3, docs/TRUST.md §5).
(require racket/contract/base "private/ambient.rkt" "private/loader.rkt" "private/part.rkt")

(provide
 (contract-out
  [load-part! (->* (path-string?) (#:limits limits? #:kept-in (or/c #f path-string?)) part?)]
  [part? (-> any/c boolean?)]
  [part-declaration (-> part? part-manifest?)]
  [part-hash (-> part? string?)]
  [part-owner (-> part? owner?)]
  [part-started (-> part? any/c)]
  [part-ended? (-> part? boolean?)]
  [call-part (->* (part? procedure?) (#:deadline-ms (or/c #f (and/c real? positive?))) #:rest list? any)]
  [end-part! (-> part? void?)]
  [struct part-manifest
    ([id symbol?] [provides (listof request?)] [needs (listof request?)] [compartment (or/c 'language 'place 'process)] [main string?])
    #:omit-constructor]
  [request? (-> any/c boolean?)]
  [exn:fail:rackmac:part? (-> any/c boolean?)]
  [exn:fail:rackmac:part-field (-> exn:fail:rackmac:part? symbol?)]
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
