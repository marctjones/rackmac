#lang racket/base
;; What `#lang rackmac/part` gives a part of the kernel (docs/REDESIGN.md §3.4, docs/KERNEL.md §9.4). Each runs on the
;; part's own thread, as the part, so what it registers and calls is in its name. That thread can be ended or suspended
;; anywhere: a door changes shared state only by one compare-and-set, and holds no lock.
;;
;; A context's scope chain, workspace and registry are not here: they reach every document.
(require (for-syntax racket/base) racket/list "ambient.rkt" "apart.rkt" "cell.rkt" "command.rkt" "context.rkt" "document-services.rkt" (only-in "documents.rkt" edit-change edit-note) "errors.rkt" "grant.rkt" "invoker.rkt" "key-chord.rkt" "kinds.rkt"
         "loop.rkt" "part-kind.rkt" "person-settings.rkt" "presentation-type.rkt" "presented.rkt" "provide.rkt" "register.rkt" "registry.rkt" "resolve.rkt" "scope.rkt" "service.rkt" "settings.rkt" "strikes.rkt" "text.rkt" "value.rkt")
(provide (rename-out [part-register! register!] [part-context-setting context-setting] [string->key-chord key-chord]
                     [make-part-kind make-document-kind])
         make-text-kind
         provide-service! call-service current-caller caller-holds? make-document-handle document-handle-value
         (rename-out [handle? document-handle?]) document-handle-allows? grant? grant-request grant-live? cell-ref (rename-out [part-cell-swap! cell-swap!])
         registered call-registered call-origin
         everywhere in-region in-mode in-kind (rename-out [in-open-document in-document]) tell-settings!
         (rename-out [part-log-info log-info] [part-log-warning log-warning] [part-log-error log-error])
         make-command make-command-limit make-argument run-named-command ask-for-command make-invocation cancelled cancelled?
         context? context-view context-document context-subject context-source context-extend? context-caller context-value context-derived context-selection context-modes context-focus
         text-type string-type number-type boolean-type symbol-type value-type document-handle-type (rename-out [part-one-of-type one-of-type])
         invocation-template make-setting-spec (rename-out [part-mode-spec mode-spec]) kind-value? kind-value-data kind-change)

;; What an argument may be: one of these texts.
(define (part-one-of-type noun texts)
  (unless (string? noun) (raise-argument-error 'one-of-type "string?" 0 noun texts))
  (unless (or (procedure? texts) (and (pair? texts) (list? texts) (andmap string? texts)))
    (raise-argument-error 'one-of-type "(or/c (non-empty-listof string?) (-> context? (listof string?)))" 1 noun texts))
  (one-of-type (string->immutable-string noun) texts))

;; What the kind `mode` takes. kinds: the kinds of document that it is for, none for any.
(define (part-mode-spec name title doc kinds)
  (unless (symbol? name) (raise-argument-error 'mode-spec "symbol?" 0 name title doc kinds))
  (unless (string? title) (raise-argument-error 'mode-spec "string?" 1 name title doc kinds))
  (unless (string? doc) (raise-argument-error 'mode-spec "string?" 2 name title doc kinds))
  (unless (and (list? kinds) (andmap symbol? kinds)) (raise-argument-error 'mode-spec "(listof symbol?)" 3 name title doc kinds))
  (mode-spec name (string->immutable-string title) (string->immutable-string doc) kinds))

;; Where it is written goes with the entry; not when it is given to another procedure, as in (for-each register! ...).
(define-syntax (part-register! stx)
  (syntax-case stx ()
    [(_ argument ...) #`(register-at #,(site-of stx) argument ...)]
    [_ (identifier? stx) #'register-somewhere]))
(define (register-at site kind key value #:scope [scope everywhere] #:doc [doc #f])
  (void (register!* kind key value #:scope scope #:doc doc #:site site)))
(define register-somewhere
  (let ([register! (lambda (kind key value #:scope [scope everywhere] #:doc [doc #f]) (register-at #f kind key value #:scope scope #:doc doc))]) register!))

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

;; Whether whoever holds the handle may have this operation done with it: for a part that passes it on in its own name.
(define (document-handle-allows? h operation)
  (unless (handle? h) (raise-argument-error 'document-handle-allows? "document-handle?" h))
  (handle-opens? h (handle-service h) operation))

;; Stop kills the loop's thread and then has the stopped run's changes taken back. A call it had made may run on for a
;; moment, and must not change the cell after that.
(define (part-cell-swap! g old new) (cell-swap! g old new refuse-abandoned))
(define (refuse-abandoned)
  (when (call-abandoned?) (raise-refused "cell-swap!: the command was stopped"))
  ;; It would be asked again after its own change, without end.
  (when (filtering?) (raise-refused "a filter may change nothing itself")))

;; For an entry that applies in one document only, by its number.
(define (in-open-document number)
  (unless (exact-positive-integer? number) (raise-argument-error 'in-document "exact-positive-integer?" number))
  (in-document number))

;; What others registered for the provider of a service to call, such as the listeners to changes, oldest first: what applies
;; everywhere, in this document, or in its kind.
(define (registered kind number document-kind)
  (define service (hash-ref service-kinds kind (lambda () (raise-argument-error 'registered "a kind of entry that a service calls" kind))))
  (check-provider 'registered service)
  (define r (current-registry))
  (define (applies? s)
    (case (scope-level s)
      [(everywhere) #t]
      [(document) (eqv? (scope-value s) number)]
      [(kind) (memq (scope-value s) (kind-ancestors document-kind r))]
      [else #f]))
  (define idle (replaced-providers r))
  (define kind-entry (newest-entry r 'document-kind document-kind))
  (define only-shown? (and (eq? kind 'change-filter) kind-entry (document-kind-read-only? (entry-value kind-entry))))
  (for/fold ([values (if only-shown? (list (list kind 'kernel refuse-to-change)) '())]) ([e (in-list (entries-of r kind))] #:when (and (applies? (entry-scope e)) (not (memq (entry-owner e) idle))))
    (cons (list kind (owner-id (entry-owner e)) (entry-value e)) values)))
;; For a document of a kind that can only be shown: what a person or a part would change in it. What its file has become since is no such change.
(define (refuse-to-change e _value) (and (eq? (hash-ref (edit-note e) 'purpose 'edit) 'background) (edit-change e)))
;; The parts that offer a service with a cell and are not the ones that provide it, such as a shipped one while another is in its
;; place. They have nothing to do with what the service tells.
(define (replaced-providers r)
  (for*/list ([e (in-list (entries-of r 'service))]
              [cell (in-value (service-slot-cell (entry-value (newest-entry r 'service-slot (entry-key e)))))]
              #:when (and cell (not (eq? (cell-provider cell) (entry-owner e)))))
    (entry-owner e)))
;; Calls one of them. One that fails is reported and gives `otherwise`, so that it stops neither the others nor the caller.
(define (call-registered r otherwise . arguments)
  (with-handlers ([exn:fail:kernel:owner? (lambda (_) otherwise)]   ; reported
                  [exn:fail? (lambda (e) (report! (report 'error (current-owner) (second r) (exn-message e) e)) otherwise)])
    (when (>= (commit-depth) depth-limit) (raise-refused "listeners kept making changes in answer to each other"))
    (parameterize ([commit-depth (add1 (commit-depth))] [filtering? (or (filtering?) (eq? (first r) 'change-filter))])
      (apply (third r) arguments))))
(define depth-limit 20)

;; Who asked for the change that this call makes, the number of the command's run or #f, and the time in milliseconds. When a
;; trial's calls are played again it says what it said the first time.
(define (call-origin)
  (define from (current-provenance))
  (if from
      (list (provenance-caller from) (provenance-run from) (provenance-time from))
      (list (current-caller) (current-run-id) (current-inexact-milliseconds))))

;; ---- the log ---------------------------------------------------------------------------------------

;; As Racket's own, but procedures: a format string and what goes in it, or the words alone. The reporter is told, as of a report whose detail says that the part
;; wrote it itself. It is not among the recent reports, which say what is wrong with a part.
(define ((part-logs detail who) words . values)
  (unless (string? words) (raise-argument-error who "string?" words))
  (define o (current-owner))
  (define text (if (null? values) words (apply format words values)))
  (define (tell! text) (report! #:keep? #f (report 'info o #f text detail)))
  (define nth (nth-line-now o))
  (cond [(not nth) (void)]
        [(<= nth lines-in-a-second) (tell! (string->immutable-string (if (> (string-length text) longest-line) (string-append (substring text 0 longest-line) "\u2026") text)))]
        [else (tell! "It wrote so much to the log that some of it is left out.")]))
(define part-log-info (part-logs 'logged-info 'log-info))
(define part-log-warning (part-logs 'logged-warning 'log-warning))
(define part-log-error (part-logs 'logged-error 'log-error))
(define longest-line 2000)
(define lines-in-a-second 50)
;; How many lines the part wrote in the last second, this one included, or #f when it is past the one that said so: those are not counted, however many they are.
(define (nth-line-now o)
  (define key (cons 'line (owner-id o)))
  (define now (current-inexact-monotonic-milliseconds))
  (define before (strikes-of key))
  (and (not (and (> (length before) lines-in-a-second) (<= (- now (list-ref before lines-in-a-second)) 1000)))
       (strike! key now #:within 1000)))

;; ---- commands and settings ------------------------------------------------------------------------

;; Runs a command inside the one that is running, on the document of this context, and gives what it returned.
(define (run-named-command name ctx . arguments) (call-command name ctx arguments))
;; Has the loop run it after what it is doing now.
(define (ask-for-command name ctx . arguments)
  (define there (elsewhere))
  (if there (there 'ask-for-command name ctx arguments) (invoke name ctx #:arguments arguments)))

;; What was last worked out from the document that the command was run in, under the name of an entry of the kind `derived`, or #f.
(define (context-derived ctx name)
  (define r (context-record ctx))
  (and r (hash-ref (document-record-derived r) name #f)))

;; What is chosen in the text that the command was run in, as (list from to), the same twice where only the caret is; #f without one.
(define (context-selection ctx)
  (define v (and (context-view ctx) (hash-ref (workspace-views (context-workspace ctx)) (context-view ctx) #f)))
  (define s (and v (view-state-selection v)))
  (and (selection? s) (list (sel-range-from (selection-main s)) (sel-range-to (selection-main s)))))

;; The ways of showing the document that are on in the view that the command was run in, by name.
(define (context-modes ctx)
  (define v (and (context-view ctx) (hash-ref (workspace-views (context-workspace ctx)) (context-view ctx) #f)))
  (if v (view-state-modes v) '()))
;; What the person was at when they ran the command, such as the row of a panel that they clicked, or #f.
(define (context-focus ctx)
  (define focus (subject-focus (context-subject ctx)))
  (if (presented? focus) (presented-value focus) focus))

;; A setting that the part declared, or one it was given to call.
(define (part-context-setting ctx name)
  (define o (current-owner))
  (unless (own-name? (current-registry) 'setting name o)
    (need! o (name-request 'call 'setting name) (format "read the setting ~a" name)))
  (context-setting ctx name))
