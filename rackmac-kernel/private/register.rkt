#lang racket/base
;; Registering (docs/KERNEL.md §6.2, §6.3, §6.5): the checks between an extension and the registry, and loading an owner.
(require (for-syntax racket/base racket/syntax syntax/parse) racket/contract/base (only-in racket/contract/combinator contract-first-order-passes?)
         "ambient.rkt" "errors.rkt" "scope.rkt" "registry.rkt" "invoker.rkt" "service.rkt")
(provide (for-syntax site-of) registered-value
         register! register!* unregister! define-registry-kind make-registry-kind entry-wraps wrapped-value
         make-owner load-owner! unload-owner! loaded-owners owner-entries may-manage?)

;; ---- registering ----------------------------------------------------------------------------------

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
  (unless (contract-first-order-passes? (registry-kind-key/c spec) key) (complain "key" key (registry-kind-key/c spec)))
  (unless (contract-first-order-passes? (registry-kind-value/c spec) value) (complain "value" value (registry-kind-value/c spec)))
  (when (and (eq? (owner-layer owner) 'confined) (memq kind trusted-only))
    (raise-refused "~a is confined, and only trusted code may register a ~a" (owner-id owner) kind))
  ;; What the contract cannot check now (a procedure's results) it checks at each call, blaming the owner.
  (define guarded (contract (registry-kind-value/c spec) value (owner-id owner) 'kernel key site))
  (define ready (own guarded owner (registry-kind-role spec)))
  (registry-swap!
   (lambda (r)
     (unless (newest-entry r 'kind kind) (raise-unknown "register!: there is no kind of entry named ~a" kind))
     (define prepare (registry-kind-prepare spec))
     (define stored (if prepare (prepare r (entry #f kind key ready scope owner site doc)) ready))
     (registry-add r kind key stored scope owner site doc))))

(define (registered-value id) (entry-value (hash-ref (registry-entries (current-registry)) id)))

;; A provider sees all its service sees, so replacing one takes trust (DECISIONS.md entry 9). Owners are the loader's.
(define trusted-only '(service service-slot))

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

;; An owner manages its own entries; the person, services and the kernel manage anyone's.
(define (may-manage? caller o) (or (eq? caller o) (eq? caller person-owner) (memq (owner-layer caller) '(kernel service))))

(define (unregister! id)
  (define e (hash-ref (registry-entries (current-registry)) id #f))
  (when e
    (unless (may-manage? (current-owner) (entry-owner e))
      (raise-refused "~a may not remove an entry of ~a" (owner-id (current-owner)) (owner-id (entry-owner e))))
    (registry-swap! (lambda (r) (values (if (hash-has-key? (registry-entries r) id) (registry-remove r (list e)) r) (void)))))
  (void))

;; ---- kinds ----------------------------------------------------------------------------------------

(define (make-registry-kind name #:key key/c #:value value/c #:combine [combine 'resolve] #:doc doc
                            #:role [role 'callback] #:prepare [prepare #f])
  (registry-kind name key/c value/c combine doc role prepare))

(define-syntax (define-registry-kind stx)
  (syntax-parse stx
    [(_ name:id (~alt (~once (~seq #:key key:expr)) (~once (~seq #:value value:expr)) (~once (~seq #:doc doc:expr))
                      (~optional (~seq #:combine combine:expr)) (~optional (~seq #:role role:expr))
                      (~optional (~seq #:prepare prepare:expr))) ...)
     #:with kind-id (format-id #'name "~a-kind" #'name #:source #'name)
     #`(define kind-id
         (let ([k (make-registry-kind 'name #:key key #:value value #:combine (~? combine 'resolve) #:doc doc
                                      #:role (~? role 'callback) #:prepare (~? prepare #f))])
           (register!* 'kind 'name k #:doc doc #:site #,(site-of stx))
           k))]))

;; ---- wraps (§6.5) ---------------------------------------------------------------------------------

;; Oldest first: the order they are applied in, the oldest innermost.
(define (entry-wraps e) (reverse (entries-for (current-registry) 'wrap (cons (entry-kind e) (entry-key e)))))
;; A procedure of the entry with its wraps around it, as they are now. What a wrap returns is its owner's code too.
(define (wrapped-value e proc)
  (for/fold ([proc proc]) ([w (in-list (entry-wraps e))])
    (own ((entry-value w) proc) (entry-owner w) 'command)))

;; ---- owners (§9.1, §9.3) --------------------------------------------------------------------------

(define (make-owner id layer source #:limits [limits default-limits] #:builtin? [builtin? #f])
  (define custodian (make-custodian kernel-custodian))
  (when (eq? layer 'confined) (custodian-limit-memory custodian (limits-memory limits)))
  (owner id layer builtin? source custodian limits))

;; Runs the thunk (an extension's modules being read, expanded and instantiated) as the owner. Failing part-way leaves
;; nothing behind.
(define (load-owner! o thunk)
  (define id (owner-id o))
  (when (newest-entry (current-registry) 'owner id) (raise-arguments-error 'load-owner! "an owner of that name is loaded" "id" id))
  (add-entry! o 'owner id o everywhere #f #f)
  (with-handlers ([exn:break? (lambda (e) (unload! o) (raise e))]   ; stopped half-way: nothing of it stays
                  [exn:fail? (lambda (e)
                               (unload! o)
                               (report! (report 'load-failed o id (exn-message e) e))
                               (list 'failed (exn-message e)))])
    (call-as-owner o thunk #:role 'load #:subject id)
    'loaded))

(define (unload-owner! o)
  (when (eq? o kernel-owner) (raise-refused "the kernel cannot be unloaded"))
  (unless (may-manage? (current-owner) o)
    (raise-refused "~a may not unload ~a" (owner-id (current-owner)) (owner-id o)))
  (unload! o))
(define (loaded-owners) (map entry-value (entries-of (current-registry) 'owner)))

(define (owner-entries o)
  (unless (or (eq? o (current-owner)) (not (eq? (owner-layer (current-owner)) 'confined)))
    (raise-refused "~a may not read the entries of ~a" (owner-id (current-owner)) (owner-id o)))
  (owner-entries-in (current-registry) o))
