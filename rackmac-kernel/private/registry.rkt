#lang racket/base
;; The registry as a value, and the one box that holds it (docs/KERNEL.md §6.1; docs/DATA-IDIOMS.md §9). Registering, with
;; its checks and owners, is register.rkt's; here an entry is only data.
(require racket/list racket/contract/base "scope.rkt" "ambient.rkt")
(provide (struct-out eid) (struct-out entry) (struct-out registry) (struct-out registry-kind)
         current-registry registry-evt registry-swap! registry-add registry-remove
         entries-of entries-for newest-entry owner-entries-in)

;; The struct is `eid` because `entry-id` is the entry's accessor.
(struct eid (n)
  #:transparent
  #:property prop:custom-write (lambda (i port mode) (fprintf port "#<entry-id:~a>" (eid-n i))))
(struct entry (id kind key value scope owner site doc) #:transparent)

;; combine: 'resolve (one entry wins, by scope) or 'all (every entry applies).
;; role: how the invoker treats a procedure in a value of this kind (invoker.rkt). prepare: (registry entry) -> the
;; value to store, raising to refuse the entry, for a check the two contracts cannot say. access: what a part must have been
;; given to add an entry: 'anyone, 'kernel (no part may), a request, or (registry entry) -> one of these. shared?: whether
;; each owner may have an entry of one name without taking the name from another. taken: what becomes of a part that registers a name of another's
;; which it may not replace: it is refused, or only the entry is left out and the reporter told.
(struct registry-kind (name key/c value/c combine doc role prepare access shared? taken)
  #:transparent
  #:guard (struct-guard/c symbol? contract? contract? (or/c 'resolve 'all) string? (or/c 'callback 'commit 'command 'service 'data 'task) (or/c #f procedure?)
                          (or/c 'anyone 'kernel list? procedure?) boolean? (or/c 'refuse 'leave-out)))

;; entries: eid -> entry. index: kind -> (key -> entries, newest first). changed: posted when this value is replaced.
(struct registry (entries index generation next-id changed)
  #:authentic
  #:methods gen:equal+hash
  [(define (equal-proc a b rec) (rec (registry-entries a) (registry-entries b)))
   (define (hash-proc a rec) (rec (registry-entries a)))
   (define (hash2-proc a rec) (hash-count (registry-entries a)))]
  #:property prop:custom-write
  (lambda (r port mode) (fprintf port "#<registry: ~a entries>" (hash-count (registry-entries r)))))

(define (registry-add r kind key value scope owner site doc)
  (define id (eid (registry-next-id r)))
  (define e (entry id kind key value scope owner site doc))
  (values (registry (hash-set (registry-entries r) id e)
                    (hash-update (registry-index r) kind (lambda (keys) (hash-update keys key (lambda (es) (cons e es)) '())) (hash))
                    (add1 (registry-generation r)) (add1 (registry-next-id r)) (make-semaphore))
          id))

;; The registry without the entries, and nothing left of a key or a kind that had only them, so unloading is exact.
(define (registry-remove r es)
  (define-values (entries index)
    (for/fold ([entries (registry-entries r)] [index (registry-index r)]) ([e (in-list es)])
      (define keys (hash-ref index (entry-kind e) (hash)))
      (define kept (filter (lambda (x) (not (equal? (entry-id x) (entry-id e)))) (hash-ref keys (entry-key e) '())))
      (define keys* (if (null? kept) (hash-remove keys (entry-key e)) (hash-set keys (entry-key e) kept)))
      (values (hash-remove entries (entry-id e))
              (if (hash-empty? keys*) (hash-remove index (entry-kind e)) (hash-set index (entry-kind e) keys*)))))
  (registry entries index (add1 (registry-generation r)) (registry-next-id r) (make-semaphore)))

(define (entries-for r kind key) (hash-ref (hash-ref (registry-index r) kind (hash)) key '()))
(define (newest-entry r kind key)
  (define es (entries-for r kind key))
  (and (pair? es) (car es)))
(define (entries-of r kind)
  (sort (append* (hash-values (hash-ref (registry-index r) kind (hash)))) > #:key (lambda (e) (eid-n (entry-id e)))))
(define (owner-entries-in r o)
  (sort (for/list ([e (in-hash-values (registry-entries r))] #:when (eq? (entry-owner e) o)) e)
        > #:key (lambda (e) (eid-n (entry-id e)))))

;; ---- the box --------------------------------------------------------------------------------------

;; The one entry nobody registers: the kind of kinds.
(define kind-of-kinds
  (registry-kind 'kind symbol? registry-kind? 'resolve "A kind of registry entry: an extension point." 'callback #f 'kernel #f 'refuse))
(define the-registry
  (box (let-values ([(r _id) (registry-add (registry (hash) (hasheq) 0 0 (make-semaphore))
                                           'kind 'kind kind-of-kinds everywhere kernel-owner #f (registry-kind-doc kind-of-kinds))])
         r)))
(define (current-registry) (unbox the-registry))

;; f: registry -> (values registry any). Tried again when another thread won. Waiters are woken before the swap: one that
;; looks too early finds its semaphore still posted and looks again, so a thread killed here strands nobody.
(define (registry-swap! f)
  (let retry ()
    (define old (unbox the-registry))
    (define-values (new result) (f old))
    (cond
      [(eq? new old) result]
      [else
       (semaphore-post (registry-changed old))
       (if (box-cas! the-registry old new) result (retry))])))

(define (registry-evt generation)
  (guard-evt
   (lambda ()
     (define r (unbox the-registry))
     (if (> (registry-generation r) generation)
         (wrap-evt always-evt (lambda (_) r))
         (replace-evt (semaphore-peek-evt (registry-changed r)) (lambda (_) (registry-evt generation)))))))
