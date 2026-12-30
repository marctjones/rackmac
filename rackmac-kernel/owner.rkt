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
  [grant-live? (-> grant? boolean?)]
  [rename grant-now make-grant (->* (known-request?) (#:for (or/c #f owner?)) grant?)]
  [rename revoke-now! revoke-grant! (-> grant? void?)]
  [rename take-back-now! take-back-grant! (-> owner? known-request? boolean?)]
  [rename known-request? request? (-> any/c boolean?)]
  [exn:fail:kernel? (-> any/c boolean?)]
  [exn:fail:kernel:unknown? (-> any/c boolean?)]
  [exn:fail:kernel:refused? (-> any/c boolean?)]
  [exn:fail:kernel:refused:asking? (-> any/c boolean?)]        ; the person is asked whether the part may, and has not answered yet
  [exn:fail:kernel:owner? (-> any/c boolean?)]
  [exn:fail:kernel:owner-owner (-> exn:fail:kernel:owner? owner?)]
  [exn:fail:kernel:owner-cause (-> exn:fail:kernel:owner? any/c)]
  [error-line (-> any/c (or/c #f (cons/c string? exact-positive-integer?)))]))      ; where in a part: its file and the line

;; A reader only: the parameter itself could be set.
(define (owner-now) (current-owner))
;; What it was given and still has, for the list of parts and Explain. The kernel and the person are held to no list, and have none.
(define (owner-requests o) (for/list ([(q g) (in-hash (owner-grants o))] #:when (and (grant-live? g) (known-request? q))) q))

;; For what the person picked, such as a file in a dialog, to hand to a command as its argument. It ends with the owner, or
;; when it is revoked.
(define (grant-now q #:for [o #f])
  (only-kernel 'make-grant)
  (make-grant q (owner-id (or o kernel-owner)) (if o (owner-custodian o) kernel-custodian)))
(define (revoke-now! g) (only-kernel 'revoke-grant!) (revoke-grant! g))
(define (take-back-now! o q) (only-kernel 'take-back-grant!) (take-back-grant! o q))
(define (only-kernel who) (when (held? (current-owner)) (raise-refused "~a: ~a may not" who (owner-id (current-owner)))))
