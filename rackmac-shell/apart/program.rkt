#lang racket/base
;; The program that a part of somebody else's runs in (docs/PARTS-APART.md): the kernel without a window, a file or a document of its own. stand-in.rkt starts it, through Rally's
;; rally/extensions, in the system's sandbox. Its arguments: the part's folder, the hash of its files as the person allowed them, and what it was given.
;;
;; It loads the part as Rackmac would, tells what that has registered, and then does what it is asked to. All that the part does outside its own memory it asks Rackmac for: there it is
;; looked at again, so nothing here has to keep the part from anything.
(require json racket/list racket/match racket/treelist
         (only-in "../../rally/rally/text.rkt" selection-single)
         (only-in "../../rally/rally/extension-program.rkt" ask-application run-extension show-view!)
         "../../rackmac-kernel/main.rkt" "../../rackmac-kernel/window.rkt"
         (only-in "../../rackmac-kernel/part/text.rkt" change-apply document-change? document-change-edits document-change-removals document-change-sets make-document bytes->rope string->rope)
         (only-in "../../rackmac-kernel/part/documents.rkt" snapshot)
         (only-in "../../rackmac-kernel/private/provide.rkt" offer-service!)
         (only-in "../../rackmac-kernel/private/part-doors.rkt" make-text-kind)
         (only-in "../../rackmac-kernel/private/grant.rkt" handle? handle-value make-handle)
         "../offering.rkt" "../entries.rkt" (only-in "../../rackmac-elements/kinds.rkt" described? described-bell described-describe described-on-event)
         (only-in "../../rackmac-elements/views.rkt") "wire.rkt")

;; ---- asking Rackmac ----------------------------------------------------------------------------------

;; Rally takes eight questions at a time; one is always there to hear what Rackmac wants.
(define turns (make-semaphore 6))
(define (say . m) (call-with-semaphore turns (lambda () (json->value (ask-application "say" (hasheq 'm (value->json m)))))))
(define (hear) (json->value (ask-application "hear")))

;; ---- what a part may add from here --------------------------------------------------------------------

;; Rackmac has these kinds in modules that load its window. There each entry is checked as any part's is.
(define-registry-kind menu #:key symbol? #:value menu-title? #:doc "A menu of the menu bar.")
(define-registry-kind menu-item #:key symbol? #:value menu-item? #:doc "Something a menu shows.")
(define-registry-kind toolbar-item #:key symbol? #:value toolbar-item? #:doc "A button of the toolbar.")
(define-registry-kind panel #:key symbol? #:value panel? #:doc "Something beside the documents.")
(define-registry-kind part-check #:key string? #:value (lambda (_) #t) #:doc "What a part is expected to do. It is checked where its author has it.")

(define-offer offer!)
(offer! 'rackmac/shell "../entries.rkt")
(offer! 'rackmac/views "../../rackmac-elements/views.rkt")

;; What is only possible inside Rackmac. stand-in.rkt tells the person so.
(struct only-inside exn:fail ())
(define (inside-only! what . vs) (raise (only-inside (apply format what vs) (current-continuation-marks))))

;; ---- the document that a command is run in -------------------------------------------------------------

;; There is one at a time, a copy of what Rackmac has. run: the number by which Rackmac knows the run. value: #f when it is no text.
(struct open-one (run kind version value name selection))
(define now (box #f))
(define the-number 1)
(define (view-of run) (string->symbol (format "run-~a" run)))
(define (run-of ctx) (cond [(and (context-view ctx) (regexp-match #rx"^run-([0-9]+)$" (symbol->string (context-view ctx)))) => (lambda (m) (string->number (cadr m)))] [else #f]))

(define (workspace-now)
  (match (unbox now)
    [(open-one run kind version (? values value) name selection)
     (define record (new-document-record the-number kind value (and name (build-path (find-system-path 'temp-dir) name)) #:version version))
     (define id (view-of run))
     (struct-copy workspace empty-workspace
                  [documents (hasheqv the-number record)] [order (treelist the-number)]
                  [views (hash id (make-view-state the-number #:selection (and selection (selection-single (first selection) (second selection)))))]
                  [version (add1 version)])]
    [_ empty-workspace]))
(void (register! 'workspace-source 'apart workspace-now))

(define (the-open) (or (unbox now) (raise-user-error "The document is there only while the command runs.")))
(define (read-it _document)
  (match-define (open-one _ kind version value _ _) (the-open))
  (snapshot the-number kind version value))
;; Rackmac makes the change, in the run that is going on there, and says what version the document has then; #f when it was refused.
(define (change-it! _document base change note)
  (match-define (and o (open-one run kind _ value name selection)) (the-open))
  (unless (document-change? change) (raise-user-error "Only a text can be changed from here."))
  (define version (say 'change run base (document-change-edits change) (document-change-sets change) (document-change-removals change) note))
  (when version
    (define-values (new _inverse) (change-apply change value))
    (set-box! now (struct-copy open-one o [version version] [value new])))
  version)
(define (not-here . _) (raise-user-error "A part that runs apart from Rackmac can only read and change the document that its command is run in."))
(void
 (register! 'document-kind 'text
            (make-text-kind 'text #:parent #f #:doc "Text."))
 (offer-service! 'documents
                 (hasheq 'read read-it 'commit-one change-it! 'hand (lambda (number operations) (make-handle 'documents number operations))
                         'open not-here 'close void 'commit not-here 'since not-here 'take-back void 'change-kind not-here)))
(appoint-provider! (current-owner) 'documents #:on-trial? #f)

;; ---- doors ------------------------------------------------------------------------------------------------

;; What goes across in place of what is only good on one side.
(define (sent v)
  (cond [(grant? v) (list '#:grant (grant-request v))] [(handle? v) '#:document] [(list? v) (map sent v)] [else v]))
(define (use-there name . arguments)
  (define (ask . more) (apply say more))
  (case name
    [(ask-for-command)
     (match-define (list command ctx given) arguments)
     (void (say 'command command (run-of ctx) (sent given)))]
    [(program-start) (raise-user-error "A program that goes on running can only be started by a part inside Rackmac.")]
    [else
     (define run (and (current-run-id) (let ([o (unbox now)]) (and o (open-one-run o)))))
     (match (ask 'door run name (sent arguments))
       [(list 'gave results ...)
        (case name
          [(network-connect) (connection (first results))]
          [(folder-list) (for/list ([its (in-list (first results))]) (cons (first its) (second its)))]
          [else (apply values results)])]
       [(list 'refused why) (raise-user-error why)])]))
;; The two ends of a connection that Rackmac has.
(define (connection id)
  (define-values (in fill) (make-pipe 65536))
  (void (thread (lambda ()
                  (let loop ()
                    (define got (with-handlers ([exn:fail? (lambda (_) #f)]) (say 'read-connection id)))
                    (cond [(bytes? got) (write-bytes got fill) (loop)] [else (close-output-port fill)])))))
  (values in
          (make-output-port 'connection always-evt
                            (lambda (bytes from to _wait? _break?)
                              (when (< from to) (unless (say 'write-connection id (subbytes bytes from to)) (error "The connection is closed.")))
                              (- to from))
                            (lambda () (void (say 'close-connection id))))))
(doors-elsewhere! use-there)

;; ---- telling what was registered ----------------------------------------------------------------------------

(define views (make-hasheq))       ; the name of a view of Rally's -> what the part described
(define (scope-data s) (list (scope-level s) (scope-value s) (scope-kind s)))
(define simple-types (hasheq 'value value-type 'text text-type 'string string-type 'number number-type 'boolean boolean-type 'symbol symbol-type))
(define (document-argument? a) (eq? (presentation-type-name (argument-type a)) 'document-handle))
(define (argument-data a)
  (define t (argument-type a))
  (define type (presentation-type-name t))
  (define candidates (presentation-type-candidates t))
  (unless (hash-has-key? simple-types type) (inside-only! "a command that takes a ~a" (presentation-type-noun t)))
  (when (argument-default a) (inside-only! "a command that proposes an answer"))
  (when (and candidates (not (presentation-type-read t))) (inside-only! "a command that works out what there is to choose from"))
  (list (argument-name a) type (presentation-type-noun t) (argument-prompt a) (argument-optional? a) (argument-from-subject? a) (argument-many? a)
        (and candidates (candidates #f))))
;; Whether the command is only for a text, as its predicate says of an empty one and of none: Rackmac asks for every menu, and cannot wait for this program.
(define (for-text? c)
  (define (applies-with? o)
    (set-box! now o)
    (define ctx (if o (make-context (workspace-now) #:view (view-of 0)) (make-context (workspace-now))))
    (begin0 (with-handlers ([exn:fail? (lambda (_) #f)]) (and ((command-applies c) ctx) #t)) (set-box! now #f)))
  (or (ormap (lambda (a) (and (document-argument? a) (not (argument-optional? a)))) (command-arguments c))
      (and (applies-with? (open-one 0 'text 0 (make-document (string->rope "")) #f '(0 0))) (not (applies-with? #f)))))
(define (command-data c)
  (define its (command-arguments c))
  (list (command-title c) (command-help c) (map argument-data (filter (lambda (a) (not (document-argument? a))) its)) (for-text? c)
        (ormap document-argument? its) (command-repeatable? c)))
(define (entry-data e)
  (define v (entry-value e))
  (define what
    (case (entry-kind e)
      [(command) (command-data v)]
      [(key-binding) (list (invocation-template-command v) (invocation-template-arguments v))]
      [(menu) (list (menu-title-label v) (menu-title-order v))]
      [(menu-item) (list (menu-item-what v) (menu-item-menu v) (menu-item-group v) (menu-item-order v))]
      [(toolbar-item) (list (toolbar-item-what v) (toolbar-item-icon v) (toolbar-item-group v) (toolbar-item-order v))]
      [(panel)
       (define view (panel-content v))
       (unless (described? view) (inside-only! "a panel that is not described as data"))
       (define name (string->symbol (format "view-~a" (add1 (hash-count views)))))
       (hash-set! views name view)
       (list (panel-title v) (panel-place v) name)]
      [(part-check) #f]
      [else (inside-only! "an entry of the kind ~a" (entry-kind e))]))
  (list (entry-kind e) (if (key-chord? (entry-key e)) (key-chord->string (entry-key e)) (entry-key e)) (scope-data (entry-scope e)) what))

;; ---- the part ---------------------------------------------------------------------------------------------------

(define (load-it! folder hash requests)
  (define-values (manifest its-hash) (read-part-manifest folder))
  (unless (equal? hash its-hash) (raise-user-error "Its files have changed since they were allowed."))
  (define p (load-part! folder #:approval (make-approval hash (part-manifest-id manifest) requests)))
  (define entries (filter (lambda (e) (not (eq? (entry-kind e) 'owner))) (reverse (owner-entries (part-owner p)))))
  (filter (lambda (d) (not (eq? (first d) 'part-check))) (map entry-data entries)))

;; What of it fails is told as a report of the part's, since Rackmac shows that.
(define (tell-report! r)
  (when (memq (report-level r) '(error refused slow)) (void (thread (lambda () (say 'report (format "~a" (report-subject r)) (report-message r)))))))

(define (describe! name)
  (define d (hash-ref views name))
  (with-handlers ([exn:fail? void])       ; it was reported, and the view stays as it was
    (show-view! ((described-describe d)) name)))
(define (follow-bells!)
  (for ([(name d) (in-hash views)])
    (describe! name)
    (void (thread (lambda () (let loop () (semaphore-wait (described-bell d)) (sleep 1/60) (let drain () (when (semaphore-try-wait? (described-bell d)) (drain))) (describe! name) (loop)))))))

;; ---- running a command -----------------------------------------------------------------------------------------------

(define (run! run name given document)
  (match-define (list kind version text settings its-name selection) document)
  (when kind (ensure-kind! kind))
  (set-box! now (open-one run (or kind 'text) (or version 0) (and text (make-document (bytes->rope text) settings)) its-name selection))
  (define c (entry-value (registry-lookup 'command name)))
  (define left given)
  ;; the document's own places are filled by the kernel here, as in Rackmac
  (define arguments
    (for/list ([a (in-list (command-arguments c))])
      (cond [(document-argument? a) (if text '#:document '#:none)]
            [(null? left) '#:none]
            [else (begin0 (car left) (set! left (cdr left)))])))
  (define ctx (if text (make-context (workspace-now) #:view (view-of run)) (make-context (workspace-now))))
  (define outcome
    (with-handlers ([exn:fail? (lambda (e) (list 'failed (cause-of e)))])
      (define said (run-command name ctx #:arguments arguments))
      (if (memq said '(done stopped)) (list 'done) (list 'failed "The command does not apply here."))))
  (set-box! now #f)
  (say 'ran run outcome))
(define (cause-of e)
  (define cause (and (exn:fail:kernel:owner? e) (exn:fail:kernel:owner-cause e)))
  (if (exn? cause) (exn-message cause) (exn-message e)))
;; A kind of entry, or a library, that is not here is one that Rackmac's window has.
(define (load-failure e)
  (define why (cause-of e))
  (cond [(regexp-match #rx"there is no kind of entry named ([^ ]+)" why) => (lambda (m) (list 'only-inside (format "an entry of the kind ~a" (cadr m))))]
        [(regexp-match? #rx"a part has this library only in a program with a window" why) (list 'only-inside "a library of Rackmac\u2019s window")]
        [else (list 'failed why)]))
(define (ensure-kind! kind)
  (unless (registry-lookup 'document-kind kind) (register! 'document-kind kind (make-text-kind kind #:doc "A kind of text that Rackmac has."))))

(define (follow-orders!)
  (let loop ()
    (match (hear)
      [(list 'run run name given document) (run! run name given document)]
      [_ (void)])
    (loop)))

(module+ main
  (define-values (folder hash requests)
    (match (current-command-line-arguments)
      [(vector folder hash requests) (values (string->path folder) hash (json->value (string->jsexpr requests)))]))
  (void (register! 'service 'reporter (make-provider 'apart tell-report! "Rackmac")))
  (define (start)
    (void
     (thread
      (lambda ()
        (match (with-handlers ([only-inside? (lambda (e) (list 'only-inside (exn-message e)))]
                               [exn:fail? load-failure])
                 (list 'loaded (load-it! folder hash requests)))
          [(list 'loaded entries)
           (say 'loaded entries)
           (follow-bells!)
           (follow-orders!)]
          [failed (apply say failed)])))))
  (run-extension #:start start
                 #:on-event (lambda (name event)
                              (define d (hash-ref views name #f))
                              (when d
                                (with-handlers ([exn:fail? void]) ((described-on-event d) event))
                                (describe! name)))))
