#lang racket/base
;; Owners: whose code is running, what it registered and what it was given (docs/KERNEL.md §9). Making an owner and running
;; code as one are the kernel's alone: nothing here takes an owner from a part to act in its name.
(require racket/contract/base
         "private/ambient.rkt" "private/errors.rkt" "private/grant.rkt" "private/invoker.rkt" "private/register.rkt" "private/registry.rkt")

(provide
 (contract-out
  [owner? (-> any/c boolean?)]
  [owner-id (-> owner? symbol?)]
  [owner-from (-> owner? (or/c 'kernel 'person 'installed 'shipped))]
  [owner-requests (-> owner? (listof known-request?))]
  [holds? (-> owner? known-request? boolean?)]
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
  [turn-on! (-> symbol? void?)]
  [grant? (-> any/c boolean?)]
  [grant-request (-> grant? known-request?)]
  [rename known-request? request? (-> any/c boolean?)]
  [exn:fail:kernel? (-> any/c boolean?)]
  [exn:fail:kernel:stale? (-> any/c boolean?)]
  [exn:fail:kernel:unknown? (-> any/c boolean?)]
  [exn:fail:kernel:refused? (-> any/c boolean?)]
  [exn:fail:kernel:owner? (-> any/c boolean?)]
  [exn:fail:kernel:owner-owner (-> exn:fail:kernel:owner? owner?)]
  [exn:fail:kernel:owner-cause (-> exn:fail:kernel:owner? any/c)]))

;; A reader only: the parameter itself could be set.
(define (owner-now) (current-owner))
;; What it was given, for the list of parts and Explain. The kernel and the person are held to no list, and have none.
(define (owner-requests o) (hash-keys (owner-grants o)))
