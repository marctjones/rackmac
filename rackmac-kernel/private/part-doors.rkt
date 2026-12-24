#lang racket/base
;; What `#lang rackmac/part` gives a part of the kernel (docs/REDESIGN.md §3.4, docs/KERNEL.md §9.4). Each runs on the
;; part's own thread, as the part, so what it registers and calls is in its name. That thread can be ended or suspended
;; anywhere: a door changes shared state only by one compare-and-set, and holds no lock.
;;
;; A context's scope chain, workspace and registry are not here: they reach every document.
(require "ambient.rkt" "cell.rkt" "command.rkt" "context.rkt" "errors.rkt" "grant.rkt" "invoker.rkt" "key-chord.rkt" "kinds.rkt" "kstate.rkt"
         "loop.rkt" "part-kind.rkt" "presentation-type.rkt" "provide.rkt" "register.rkt" "registry.rkt" "resolve.rkt" "scope.rkt" "settings.rkt")
(provide (rename-out [part-register! register!] [part-context-setting context-setting] [string->key-chord key-chord]
                     [make-part-kind make-document-kind])
         provide-service! call-service current-caller caller-holds? make-document-handle document-handle-value
         (rename-out [handle? document-handle?]) grant? grant-request grant-live? cell-ref cell-swap!
         everywhere in-region in-mode in-kind
         make-command make-argument run-named-command ask-for-command make-invocation cancelled cancelled?
         context? context-view context-document context-subject context-source context-extend? context-caller context-value
         text-type string-type number-type boolean-type symbol-type value-type
         invocation-template make-setting-spec kind-value? kind-value-data kind-change)

(define (part-register! kind key value #:scope [scope everywhere] #:doc [doc #f])
  (void (register!* kind key value #:scope scope #:doc doc)))

;; (provide-service! 'picker search), or by operation: (provide-service! 'documents #:read read #:commit commit).
(define provide-service!
  (make-keyword-procedure
   (lambda (names procedures service . whole)
     (offer-service! service
                     (cond
                       [(and (pair? whole) (null? (cdr whole)) (null? names)) (car whole)]
                       [(and (null? whole) (pair? names))
                        (for/hasheq ([n (in-list names)] [p (in-list procedures)]) (values (string->symbol (keyword->string n)) p))]
                       [else (raise-arguments-error 'provide-service! "expected one procedure, or one for each operation by keyword" "service" service)])))))

;; operation: a name, or the service's own for one that is a single procedure.
(define (call-service service operation . arguments)
  (define implementation (service-ref service (global-scope-chain (current-workspace) (current-registry))))
  (define f (if (hash? implementation)
                (hash-ref implementation operation (lambda () (raise-unknown "the service ~a has no operation ~a" service operation)))
                implementation))
  (apply f arguments))

;; ---- for a part that is called --------------------------------------------------------------------

;; The kernel says who calls, and not the caller. #f when nobody is: on a thread of the part's own.
(define (current-caller) (let ([o (caller-now)]) (and o (owner-id o))))
(define (caller-holds? request) (let ([o (caller-now)]) (and o (holds? o request))))

;; A handle for one thing of a service that this part provides, such as a document: whoever is given it may have these
;; operations done with it, passing it as the first argument, and learns nothing from it.
(define (check-provider who service)
  (unless (holds? (current-owner) (list 'provide service))
    (raise-refused "~a: ~a does not provide the service ~a" who (owner-id (current-owner)) service)))
(define (make-document-handle service value operations)
  (unless (and (list? operations) (andmap symbol? operations)) (raise-argument-error 'make-document-handle "(listof symbol?)" operations))
  (check-provider 'make-document-handle service)
  (make-handle service (crossing value (current-owner)) operations))
(define (document-handle-value h)
  (unless (handle? h) (raise-argument-error 'document-handle-value "document-handle?" h))
  (check-provider 'document-handle-value (handle-service h))
  (handle-value h))

;; ---- commands and settings ------------------------------------------------------------------------

;; Runs a command inside the one that is running, on the document of this context, and gives what it returned.
(define (run-named-command name ctx . arguments) (call-command name ctx arguments))
;; Has the loop run it after what it is doing now.
(define (ask-for-command name ctx . arguments) (invoke name ctx #:arguments arguments))

;; A setting that the part declared, or one it was given to call.
(define (part-context-setting ctx name)
  (define o (current-owner))
  (unless (own-name? (current-registry) 'setting name o)
    (need! o (name-request 'call 'setting name) (format "read the setting ~a" name)))
  (context-setting ctx name))
