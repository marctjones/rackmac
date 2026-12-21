#lang racket/base
;; Registry: every extension point is an entry in one value (docs/KERNEL.md §6), and replaceable services (§7.6.1).
(require racket/contract/base
         "private/ambient.rkt" "private/invoker.rkt" "private/kinds.rkt" "private/register.rkt" (except-in "private/registry.rkt" registry-entries) "private/resolve.rkt" "private/strikes.rkt"
         "private/scope.rkt" "private/service.rkt")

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
     [role (or/c 'callback 'command 'service 'data 'task)] [prepare (or/c #f procedure?)])
    #:omit-constructor]
  [unregister! (-> entry-id? void?)]
  [rename entries-now registry-entries (->* (symbol?) (any/c) (listof entry?))]
  [registry-lookup (-> symbol? any/c (or/c #f entry?))]
  [entry-wraps (-> entry? (listof entry?))]
  [struct service-slot
    ([name symbol?] [contract contract?] [default any/c] [deadline (and/c real? positive?)] [scopes (listof symbol?)] [doc string?])]
  [struct provider ([name symbol?] [implementation any/c] [title string?])]
  [struct report
    ([level (or/c 'error 'refused 'slow 'stopped 'load-failed 'info)] [owner owner?] [subject any/c] [message string?] [detail any/c])
    #:omit-constructor]
  [recent-reports (-> exact-nonnegative-integer? (listof report?))]
  [service-ref (-> symbol? scope-chain? any/c)]))

(define none (string->uninterned-symbol "none"))
(define (entries-now kind [key none])
  (define r (current-registry))
  (if (eq? key none) (entries-of r kind) (entries-for r kind key)))
(define (registry-lookup kind key) (newest-entry (current-registry) kind key))
