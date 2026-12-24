#lang racket/base
;; The loader: a part, read as data, compiled and run in a compartment of its own with the grants it was approved for
;; (docs/REDESIGN.md §3.3 to §3.5), and the kernel's file of approvals.
(require racket/contract/base "private/ambient.rkt" "private/grant.rkt" "private/kernel-file.rkt" "private/loader.rkt" "private/part.rkt")

(provide
 (contract-out
  [load-part!
   (->* (path-string?)
        (#:from (or/c 'person 'installed 'shipped) #:approval (or/c #f approval?) #:limits limits? #:kept-in (or/c #f path-string?))
        part?)]
  [part? (-> any/c boolean?)]
  [part-declaration (-> part? part-manifest?)]
  [part-hash (-> part? string?)]
  [part-owner (-> part? owner?)]
  [part-started (-> part? any/c)]
  [part-ended? (-> part? boolean?)]
  [call-part (->* (part? procedure?) (#:deadline-ms (or/c #f (and/c real? positive?))) #:rest list? any)]
  [end-part! (-> part? void?)]
  [struct part-manifest
    ([id symbol?] [provides (listof list?)] [needs (listof request?)] [compartment (or/c 'language 'place 'process)] [main string?])
    #:omit-constructor]
  [exn:fail:rackmac:part? (-> any/c boolean?)]
  [exn:fail:rackmac:part-field (-> exn:fail:rackmac:part? symbol?)]
  [make-approval (-> string? symbol? (listof known-request?) approval?)]
  [approval? (-> any/c boolean?)]
  [approval-hash (-> approval? string?)]
  [approval-part (-> approval? symbol?)]
  [approval-grants (-> approval? list?)]
  [read-part-manifest (-> path-string? (values part-manifest? string?))]))

;; What a part asks for, and the hash that an approval of it names, without running anything of it.
(define (read-part-manifest path)
  (define written (read-part-source (simplify-path (path->complete-path path))))
  (values (part-source-manifest written) (part-source-hash written)))
