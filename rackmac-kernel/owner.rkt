#lang racket/base
;; Layers of trust: whose code is running, and what it registered (docs/KERNEL.md §9). Making an owner and running code
;; as one are the kernel's alone: nothing here takes an owner from an extension to act in its name.
(require racket/contract/base
         "private/ambient.rkt" "private/capability.rkt" "private/errors.rkt" "private/invoker.rkt" "private/register.rkt" "private/registry.rkt")

(provide
 (contract-out
  [owner? (-> any/c boolean?)]
  [owner-id (-> owner? symbol?)]
  [owner-layer (-> owner? (or/c 'kernel 'service 'trusted 'confined))]
  [owner-builtin? (-> owner? boolean?)]
  [owner-source (-> owner? any/c)]
  [owner-rank (-> owner? exact-nonnegative-integer?)]
  [rename owner-now current-owner (-> owner?)]
  [person-owner owner?]
  [struct limits
    ([memory exact-positive-integer?] [callback-ms (and/c real? positive?)] [command-ms (and/c real? positive?)] [load-ms (and/c real? positive?)])]
  [default-limits limits?]
  [owned? (-> any/c boolean?)]
  [unload-owner! (-> owner? void?)]
  [loaded-owners (-> (listof owner?))]
  [owner-entries (-> owner? (listof entry?))]
  [turned-off? (-> symbol? boolean?)]
  [capability? (-> any/c boolean?)]
  [exn:fail:kernel? (-> any/c boolean?)]
  [exn:fail:kernel:stale? (-> any/c boolean?)]
  [exn:fail:kernel:unknown? (-> any/c boolean?)]
  [exn:fail:kernel:refused? (-> any/c boolean?)]
  [exn:fail:kernel:owner? (-> any/c boolean?)]
  [exn:fail:kernel:owner-owner (-> exn:fail:kernel:owner? owner?)]
  [exn:fail:kernel:owner-cause (-> exn:fail:kernel:owner? any/c)]))

;; A reader only: the parameter itself could be set.
(define (owner-now) (current-owner))
