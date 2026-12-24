#lang racket/base
;; The kinds of entry the kernel starts with (docs/KERNEL.md §6.4), its own settings and its three services (§7.6). The
;; kinds `command`, `key-binding`, `hook`, `hook-entry`, `derived` and `presentation-type` are registered by the modules
;; that define their values.
(require racket/contract/base (only-in racket/contract/combinator contract-first-order-passes?)
         "ambient.rkt" "errors.rkt" "grant.rkt" "invoker.rkt" "kstate.rkt" "log.rkt" "part-kind.rkt" "register.rkt" "registry.rkt" "scope.rkt" "service.rkt"
         "settings.rkt" "text-kind.rkt" "transaction.rkt" "value.rkt")
(provide (struct-out mode-spec) kernel-setting-names)

(define-registry-kind document-kind
  #:key symbol? #:value document-kind? #:role 'data
  #:prepare (lambda (r e)
              (define k (entry-value e))
              (unless (eq? (entry-key e) (document-kind-name k))
                (raise-arguments-error 'register! "a document kind is registered under its own name" "key" (entry-key e) "name" (document-kind-name k)))
              ;; Its methods run while a person waits, so they have a command's time and not a load's.
              (define methods (document-kind-methods k))
              (if methods
                  (struct-copy document-kind k
                               [value/c (value-of-kind? (entry-key e))]
                               [methods (for/hasheq ([(name m) (in-hash methods)])
                                          (values name (if (owned? m) (owned (owned-owner m) 'command (owned-proc m)) m)))])
                  k))
  #:doc "A kind of document: how its files are read, and what its values are.")

;; ---- settings (§8.4) ------------------------------------------------------------------------------

(define (name-starts? name prefix)
  (define s (symbol->string name))
  (and (>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)))

(define-registry-kind setting
  #:key symbol? #:value setting-spec?
  #:prepare (lambda (r e)
              (define s (entry-value e))
              (unless ((flat-contract-predicate (setting-spec-contract s)) (setting-spec-default s))
                (raise-arguments-error 'register! "a setting's default must satisfy its contract" "setting" (entry-key e) "default" (setting-spec-default s)))
              s)
  #:doc "Something a person can set: its contract, its default and where it may be set.")

;; The kernel's limits and the choice of services are the person's alone (§10.2): a part's value is refused. A part gives
;; values to the settings it declared; for another's it needs the grant to replace that setting.
(define-registry-kind setting-value
  #:key symbol? #:value any/c #:role 'data #:shared? #t
  #:access (lambda (r e) (if (own-name? r 'setting (entry-key e) (entry-owner e)) 'anyone (name-request 'replace 'setting (entry-key e))))
  #:prepare
  (lambda (r e)
    (define name (entry-key e))
    (define declared (newest-entry r 'setting name))
    (unless declared (raise-unknown "register!: there is no setting named ~a" name))
    (when (and (not (memq (entry-owner e) (list person-owner kernel-owner))) (or (name-starts? name "kernel.") (name-starts? name "services.")))
      (raise-refused "~a may not set ~a: only the person can" (owner-id (entry-owner e)) name))
    (define spec (entry-value declared))
    (unless (memq (scope-level (entry-scope e)) (setting-spec-scopes spec))
      (raise-arguments-error 'register! "the setting cannot be set there" "setting" name "scope" (scope-level (entry-scope e))))
    (unless ((flat-contract-predicate (setting-spec-contract spec)) (entry-value e))
      (raise-arguments-error 'register! "the setting does not accept the value" "setting" name "value" (entry-value e)))
    (entry-value e))
  #:doc "A value of a setting, in a scope.")

(define-syntax-rule (define-settings names (name contract default doc) ...)
  (define names
    (begin
      (register! 'setting 'name (make-setting-spec 'name contract default #:doc doc #:scopes '(everywhere)) #:doc doc) ...
      '(name ...))))
(define-settings kernel-setting-names
  (kernel.typing-group-ms exact-nonnegative-integer? 500 "The longest pause, in milliseconds, inside one Undo step of typing.")
  (kernel.commit-log-size exact-positive-integer? 10000 "How many recent changes the kernel keeps.")
  (kernel.folder-root (or/c #f string?) #f "The folder above which no folder's settings are looked for; none for the disk's root.")
  (kernel.budget.callback-ms (and/c real? positive?) 2 "How long, in milliseconds, an extension's callback may take before it is reported as slow.")
  (kernel.budget.command-ms (and/c real? positive?) 50 "How long, in milliseconds, a command may take before it is reported as slow.")
  (kernel.place-count exact-nonnegative-integer? 0 "How many places compute in the background; 0 for one fewer than the computer's cores."))

;; ---- scopes (§8.3, §8.6) --------------------------------------------------------------------------

;; applies-to: the document kinds the mode is for, or '() for any.
(struct mode-spec (name title doc applies-to) #:transparent)
(define-registry-kind mode
  #:key symbol? #:value mode-spec?
  #:doc "A named bundle of entries that apply while it is on.")

(define-registry-kind region-provider
  #:key symbol? #:combine 'all #:access '(documents read)
  #:value (-> any/c exact-nonnegative-integer? (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))
  #:doc "Finds the region of this name that holds a position of a document's value.")

;; ---- the stream (§4.6) ----------------------------------------------------------------------------

(define-registry-kind commit-filter
  #:key symbol? #:combine 'all #:access '(documents change) #:value (-> transaction? workspace? (or/c #f transaction?))
  #:doc "Sees each transaction before it is applied: gives it back, another in its place, or #f to refuse it.")
(define-registry-kind commit-listener
  #:key symbol? #:combine 'all #:access '(documents read) #:value (-> commit? any)
  #:doc "Told of each commit, after it.")

;; ---- services (§7.6.1) ----------------------------------------------------------------------------

(define-registry-kind service-slot
  #:key symbol? #:value service-slot? #:role 'service #:access 'kernel
  #:prepare (lambda (r e)
              (define s (entry-value e))
              (define default (service-slot-default s))
              (struct-copy service-slot s [default (and default (contract (service-slot-contract s) default (owner-id (entry-owner e)) 'kernel))]))
  #:doc "A replaceable service: its contract and the provider that is always there.")

(define-registry-kind service
  #:key symbol? #:value provider? #:combine 'all #:role 'service
  #:access (lambda (r e) (list 'provide (entry-key e)))
  #:prepare (lambda (r e)
              (define slot (newest-entry r 'service-slot (entry-key e)))
              (unless slot (raise-unknown "register!: there is no service named ~a" (entry-key e)))
              (define p (entry-value e))
              (define c (service-slot-contract (entry-value slot)))
              (unless (contract-first-order-passes? c (provider-implementation p))
                (raise-arguments-error 'register! "the provider does not satisfy the service's contract" "service" (entry-key e) "provider" (provider-name p)))
              (struct-copy provider p [implementation (contract c (provider-implementation p) (owner-id (entry-owner e)) 'kernel)]))
  #:doc "A provider offered for a service. The setting services.<name> chooses one, or the kernel appoints one when the service has a cell.")

(define-registry-kind shipped-provider
  #:key symbol? #:value (-> any) #:role 'service #:access 'kernel
  #:doc "For a service with a cell: loads Rackmac's own provider and gives it the service, when nothing provides it.")

;; ---- the rest -------------------------------------------------------------------------------------

(define-registry-kind wrap
  #:key (cons/c symbol? any/c) #:combine 'all #:role 'command #:value (-> procedure? procedure?)
  #:access (lambda (r e)
             (define key (entry-key e))
             (if (own-name? r (car key) (cdr key) (entry-owner e)) 'anyone (name-request 'wrap (car key) (cdr key))))
  #:doc "Goes around the procedure of another entry, which it names by kind and key.")
(define-registry-kind owner
  #:key symbol? #:value owner? #:access 'kernel
  #:doc "An owner of registrations that is loaded.")
(define-registry-kind undo-action
  #:key symbol? #:combine 'all #:value (-> any)
  #:doc "Run when its owner is unloaded, for what is not an entry.")

(register! 'document-kind 'text text-kind #:doc (document-kind-doc text-kind))
(register! 'document-kind 'settings settings-kind #:doc (document-kind-doc settings-kind))
(register! 'owner 'kernel kernel-owner)
(register! 'owner 'person person-owner)

;; ---- the kernel's three services (§7.6) -----------------------------------------------------------

(define (declare-service! name contract default doc)
  (register! 'service-slot name (make-service-slot name contract default #:doc doc) #:doc doc)
  (define setting (string->symbol (format "services.~a" name)))
  (void (register! 'setting setting (make-setting-spec setting symbol? 'default #:doc (format "Which provider the service ~a uses." name)))))

(declare-service! 'clock (-> real?) current-inexact-milliseconds "The time, in milliseconds.")
(declare-service! 'reporter (-> report? any)
                  (lambda (r) (log-kernel-problem "~a: ~a: ~a" (report-level r) (owner-id (report-owner r)) (report-message r)))
                  "Told of errors, refusals, slow work, failed loads and Stop.")
;; The asker's contract names commands, so command.rkt declares it, through this.
(provide declare-service!)
