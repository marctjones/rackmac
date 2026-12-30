#lang racket/base
;; Registry: every extension point is an entry in one value (docs/KERNEL.md §6), and replaceable services (§7.6.1).
(require racket/contract/base
         "private/ambient.rkt" "private/cell.rkt" (only-in "private/document-services.rkt") "private/grant.rkt" "private/invoker.rkt" "private/kinds.rkt" "private/register.rkt" (except-in "private/registry.rkt" registry-entries) "private/resolve.rkt" "private/strikes.rkt"
         "private/provide.rkt" "private/scope.rkt" "private/service.rkt")

(define entry-id? eid?)

(provide
 register! define-registry-kind
 (contract-out
  [current-registry (-> registry?)]
  [registry? (-> any/c boolean?)]
  [registry-generation (-> registry? exact-nonnegative-integer?)]
  [registry-evt (-> exact-nonnegative-integer? evt?)]
  [entry-id? (-> any/c boolean?)]
  [struct entry
    ([id entry-id?] [kind symbol?] [key any/c] [value any/c] [scope scope?] [owner owner?] [site (or/c #f srcloc?)] [doc (or/c #f string?)])
    #:omit-constructor]
  [struct registry-kind
    ([name symbol?] [key/c contract?] [value/c contract?] [combine (or/c 'resolve 'all)] [doc string?]
     [role (or/c 'callback 'commit 'command 'service 'data 'task)] [prepare (or/c #f procedure?)]
     [access (or/c 'anyone 'kernel known-request? procedure?)] [shared? boolean?] [taken (or/c 'refuse 'leave-out)])
    #:omit-constructor]
  [struct left-out ([entry entry?] [for entry?]) #:omit-constructor]
  [unregister! (-> (or/c #f entry-id?) void?)]
  ;; In the place of what the same owner had under that kind, key and scope.
  [register-in-place! (->* (symbol? any/c any/c) (#:scope scope?) void?)]
  [rename entries-now registry-entries (->* (symbol?) (any/c) (listof entry?))]
  [registry-lookup (-> symbol? any/c (or/c #f entry?))]
  [entry-wraps (-> entry? (listof entry?))]
  [struct service-slot
    ([name symbol?] [contract contract?] [default any/c] [deadline (and/c real? positive?)] [scopes (listof symbol?)] [doc string?]
     [operations (hash/c symbol? operation? #:immutable #t)] [cell (or/c #f cell?)] [follows (or/c #f symbol?)]
     [provider-needs (listof known-request?)])
    #:omit-constructor]
  [make-service-slot
   (->* (symbol? contract? any/c #:doc string?)
        (#:deadline (and/c real? positive?) #:scopes (listof symbol?) #:operations (hash/c symbol? operation? #:immutable #t)
         #:cell-form (or/c #f cell-form?) #:cell-value any/c #:follows (or/c #f symbol?) #:provider-needs (listof known-request?))
        service-slot?)]
  [struct operation ([needs (or/c #f 'anyone known-request?)] [kept? boolean?])]
  [struct provider ([name symbol?] [implementation any/c] [title string?] [cell-grant (or/c #f cell-grant?)]) #:omit-constructor]
  [make-provider (-> symbol? any/c string? provider?)]
  [appoint-provider! (->* (owner? symbol?) (#:on-trial? boolean?) void?)]
  [appointed-provider (-> symbol? (or/c #f owner?))]
  [provider-on-trial? (-> symbol? boolean?)]
  [accept-provider! (-> symbol? void?)]
  [restore-provider! (-> owner? symbol? (listof refused-call?))]
  [ship-provider! (-> symbol? symbol? (-> owner?) void?)]
  [struct refused-call ([call any/c] [reason exn?]) #:omit-constructor]
  [struct report
    ([level (or/c 'error 'refused 'slow 'stopped 'load-failed 'info)] [owner owner?] [subject any/c] [message string?] [detail any/c])
    #:omit-constructor]
  [recent-reports (-> exact-nonnegative-integer? (listof report?))]
  [service-ref (-> symbol? scope-chain? any/c)]
  [set-provider-aside! (-> symbol? scope-chain? string? void?)]
  [call-service (->* (symbol? symbol?) #:rest list? any)]))

(define (make-provider name implementation title) (provider name implementation title #f))

(define none (string->uninterned-symbol "none"))
(define (entries-now kind [key none])
  (define r (current-registry))
  (if (eq? key none) (entries-of r kind) (entries-for r kind key)))
(define (registry-lookup kind key) (newest-entry (current-registry) kind key))
