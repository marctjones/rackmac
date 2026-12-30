#lang racket/base
;; Registering (docs/KERNEL.md §6.2, §6.3, §6.5): the checks between a part and the registry, what a part needs to take or
;; go round another's name (docs/REDESIGN.md §3.4), and the list of owners.
(require (for-syntax racket/base racket/syntax syntax/parse) racket/contract/base (only-in racket/contract/combinator contract-first-order-passes?)
         racket/match
         "ambient.rkt" "errors.rkt" "grant.rkt" "scope.rkt" "registry.rkt" "invoker.rkt" "service.rkt")
(provide (for-syntax site-of) registered-value
         register! register!* register-in-place! unregister! (struct-out left-out) define-registry-kind make-registry-kind own-name? entry-wraps wrapped-value
         add-owner! unload-owner! loaded-owners owner-entries may-manage?)

;; ---- registering ----------------------------------------------------------------------------------

;; The detail of the report about an entry that the registry does not have, since the name is that of the entry `for`.
(struct left-out (entry for) #:transparent)

;; Gives the id of the entry, or #f when it was left out (who-has-it).
(define (register!* kind key value #:scope [scope everywhere] #:doc [doc #f] #:site [site #f])
  (unless (symbol? kind) (raise-argument-error 'register! "symbol?" kind))
  (unless (scope? scope) (raise-argument-error 'register! "scope?" scope))
  (unless (or (not doc) (string? doc)) (raise-argument-error 'register! "(or/c #f string?)" doc))
  (add-entry! (current-owner) kind key value scope doc site))

(define (add-entry! owner kind key value scope doc site)
  (define spec (find-kind kind))
  (define (complain what v expected)
    (raise-arguments-error 'register! (format "the ~a does not satisfy the kind's contract" what)
                           "kind" kind "registered by" (owner-id owner) "expected" (unquoted-printing-string (format "~a" (contract-name expected))) what v))
  (define key/c (registry-kind-key/c spec))
  (define value/c (registry-kind-value/c spec))
  (case (first-failed key/c key value/c value)
    [(key) (complain "key" key key/c)]
    [(value) (complain "value" value value/c)]
    [else (void)])
  ;; What the contract cannot check now (a procedure's results) it checks at each call, blaming the owner. A predicate has checked it all.
  (define guarded (if (owned? value/c) value (contract value/c value (owner-id owner) 'kernel key site)))
  (define ready (own guarded owner (registry-kind-role spec)))
  (define added
    (registry-swap!
     (lambda (r)
       (unless (newest-entry r 'kind kind) (raise-unknown "register!: there is no kind of entry named ~a" kind))
       (define e (entry #f kind key ready scope owner site doc))
       (check-access r spec e)
       (define first-one (who-has-it r spec e))
       (cond
         [first-one (values r (list #f (left-out e first-one)))]
         [else
          (define prepare (registry-kind-prepare spec))
          (define stored (if prepare (prepare r e) ready))
          (define gone (squatters r spec e))
          (define-values (new id) (registry-add (if (null? gone) r (registry-remove r gone)) kind key stored scope owner site doc))
          (values new (cons id (for/list ([x (in-list gone)]) (left-out x e))))]))))
  (for ([l (in-list (cdr added))])
    (define e (left-out-entry l))
    (report! (report 'refused (entry-owner e) key
                     (format "its ~a ~a was ~a: the name is ~a's, and it was not given that name to replace"
                             kind key (if (car added) "removed" "left out") (owner-id (entry-owner (left-out-for l))))
                     l)))
  (car added))

;; Registers it in the place of what the same owner had under that kind, key and scope, so that a form at the top of a part can be run again while the part goes on.
;; old?: tells which of the owner's entries of that kind and scope are meant, when it is not those with the same key.
(define (register-in-place! kind key value #:scope [scope everywhere] #:old [old? (lambda (e) (equal? (entry-key e) key))])
  (define gone (filter (lambda (e) (and (eq? (entry-kind e) kind) (equal? (entry-scope e) scope) (old? e))) (owner-entries (current-owner))))
  (for ([e (in-list gone)]) (unregister! (entry-id e)))
  (void (register!* kind key value #:scope scope)))

;; Which of the two does not satisfy its contract: 'key, 'value or #f. A predicate is its kind's owner's, and each call of one from a part
;; is a crossing, with threads of its own. So two predicates of one owner are asked in one crossing.
(define (first-failed key/c key value/c value)
  (define (check key value)
    (cond
      [(not (contract-first-order-passes? key/c key)) 'key]
      [(not (contract-first-order-passes? value/c value)) 'value]
      [else #f]))
  (if (and (owned? key/c) (owned? value/c) (eq? (owned-owner key/c) (owned-owner value/c)))
      ((own check (owned-owner key/c) 'callback) key value)
      (check key value)))

;; ---- names that are someone's ---------------------------------------------------------------------

;; Whoever has a name first has it. A part that registers an entry of that name in any scope, however narrow, stands in for
;; the other one and needs the grant to replace it (#936). For kinds whose entries all apply there is no name to take.
(define (names-taken? spec) (and (eq? (registry-kind-combine spec) 'resolve) (not (registry-kind-shared? spec))))
(define (others-of r e)
  (filter (lambda (x) (not (same-owner? (entry-owner x) (entry-owner e)))) (entries-for r (entry-kind e) (entry-key e))))

(define (check-access r spec e)
  (define o (entry-owner e))
  (when (held? o)
    (define kind (entry-kind e))
    (define key (entry-key e))
    (define doing (format "register the ~a ~a" kind key))
    (define asked (registry-kind-access spec))
    (match (if (procedure? asked) (asked r e) asked)
      ['anyone (void)]
      ['kernel (raise-refused "~a may not ~a: only the kernel does" (owner-id o) doing)]
      [needed (need! o needed doing)])
    (when (and (names-taken? spec) (eq? (registry-kind-taken spec) 'refuse) (pair? (others-of r e)))
      (need! o (name-request 'replace kind key) (format "take the name of the ~a ~a from ~a" kind key (owner-id (entry-owner (car (others-of r e)))))))))

;; For a kind that says so a part goes on without the name (#996): the entry that has it, or #f when this one may be registered.
(define (who-has-it r spec e)
  (define others (if (and (names-taken? spec) (held? (entry-owner e))) (others-of r e) '()))
  (and (pair? others) (not (holds? (entry-owner e) (name-request 'replace (entry-kind e) (entry-key e)))) (car others)))

;; The kernel is refused nothing, so when it registers a name that a part had first, the part's entry goes.
(define (squatters r spec e)
  (if (and (names-taken? spec) (not (held? (entry-owner e))))
      (for/list ([x (in-list (others-of r e))]
                 #:unless (holds? (entry-owner x) (name-request 'replace (entry-kind e) (entry-key e))))
        x)
      '()))

;; Whether the name is the owner's, and nobody else's.
(define (own-name? r kind key o)
  (define es (entries-for r kind key))
  (and (pair? es) (for/and ([e (in-list es)]) (same-owner? (entry-owner e) o))))

(define (registered-value id) (entry-value (hash-ref (registry-entries (current-registry)) id)))

(define (find-kind kind)
  (define e (newest-entry (current-registry) 'kind kind))
  (if e (entry-value e) (raise-unknown "register!: there is no kind of entry named ~a" kind)))

(define-syntax (register! stx)
  (syntax-parse stx
    ;; The options go anywhere, as in a call: before a long procedure they are easier to see.
    [(_ (~alt (~optional (~seq #:scope scope:expr)) (~optional (~seq #:doc doc:expr)) argument:expr) ...)
     #:fail-unless (= (length (syntax->list #'(argument ...))) 3) "expected a kind, a key and a value"
     (define call #`(register!* argument ... #:scope (~? scope everywhere) #:doc (~? doc #f) #:site #,(site-of stx)))
     ;; At the top of a module nothing takes the id, and Racket would print it.
     (if (memq (syntax-local-context) '(module module-begin)) #`(void #,call) call)]
    [_:id #'register!*]))
(define-for-syntax (site-of stx)
  #`(srcloc '#,(let ([s (syntax-source stx)]) (if (path? s) (path->string s) (and (or (string? s) (symbol? s)) s)))
            '#,(syntax-line stx) '#,(syntax-column stx) '#,(syntax-position stx) '#,(syntax-span stx)))

;; A part manages its own entries; the kernel manages anyone's.
(define (may-manage? caller o) (or (eq? caller o) (not (held? caller))))

(define (unregister! id)
  (define e (hash-ref (registry-entries (current-registry)) id #f))
  (when e
    (unless (may-manage? (current-owner) (entry-owner e))
      (raise-refused "~a may not remove an entry of ~a" (owner-id (current-owner)) (owner-id (entry-owner e))))
    (registry-swap! (lambda (r) (values (if (hash-has-key? (registry-entries r) id) (registry-remove r (list e)) r) (void)))))
  (void))

;; ---- kinds ----------------------------------------------------------------------------------------

(define (make-registry-kind name #:key key/c #:value value/c #:combine [combine 'resolve] #:doc doc
                            #:role [role 'callback] #:prepare [prepare #f] #:access [access 'anyone] #:shared? [shared? #f] #:taken [taken 'refuse])
  (registry-kind name key/c value/c combine doc role prepare access shared? taken))

(define-syntax (define-registry-kind stx)
  (syntax-parse stx
    [(_ name:id (~alt (~once (~seq #:key key:expr)) (~once (~seq #:value value:expr)) (~once (~seq #:doc doc:expr))
                      (~optional (~seq #:combine combine:expr)) (~optional (~seq #:role role:expr))
                      (~optional (~seq #:prepare prepare:expr)) (~optional (~seq #:access access:expr))
                      (~optional (~seq #:shared? shared?:expr)) (~optional (~seq #:taken taken:expr))) ...)
     #:with kind-id (format-id #'name "~a-kind" #'name #:source #'name)
     #`(define kind-id
         (let ([k (make-registry-kind 'name #:key key #:value value #:combine (~? combine 'resolve) #:doc doc
                                      #:role (~? role 'callback) #:prepare (~? prepare #f)
                                      #:access (~? access 'anyone) #:shared? (~? shared? #f) #:taken (~? taken 'refuse))])
           (register!* 'kind 'name k #:doc doc #:site #,(site-of stx))
           k))]))

;; ---- wraps (§6.5) ---------------------------------------------------------------------------------

;; Oldest first: the order they are applied in, the oldest innermost. A part's wrap of its own entry does not go round one
;; that another owner registered under that name later.
(define (entry-wraps e)
  (define kind (entry-kind e))
  (define key (entry-key e))
  (for/list ([w (in-list (reverse (entries-for (current-registry) 'wrap (cons kind key))))]
             #:when (or (same-owner? (entry-owner w) (entry-owner e)) (holds? (entry-owner w) (name-request 'wrap kind key))))
    w))
;; A procedure of the entry with its wraps around it, as they are now. What a wrap returns is its owner's code too.
(define (wrapped-value e proc)
  (for/fold ([proc proc]) ([w (in-list (entry-wraps e))])
    (own ((entry-value w) proc) (entry-owner w) 'command)))

;; ---- owners (§9.1, §9.3) --------------------------------------------------------------------------

;; An owner is loaded while the registry has an entry for it. Two copies of one part may be, while one replaces the other.
(define (add-owner! o)
  (void (registry-swap! (lambda (r) (registry-add r 'owner (owner-id o) o everywhere o #f #f)))))

(define (unload-owner! o)
  (when (eq? o kernel-owner) (raise-refused "the kernel cannot be unloaded"))
  (unless (may-manage? (current-owner) o)
    (raise-refused "~a may not unload ~a" (owner-id (current-owner)) (owner-id o)))
  (unload! o))
(define (loaded-owners) (map entry-value (entries-of (current-registry) 'owner)))

(define (owner-entries o)
  (unless (may-manage? (current-owner) o)
    (raise-refused "~a may not read the entries of ~a" (owner-id (current-owner)) (owner-id o)))
  (owner-entries-in (current-registry) o))
