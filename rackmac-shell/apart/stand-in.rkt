#lang racket/base
;; What stands for a part of somebody else's in Rackmac, while the part itself is in a program of its own (docs/PARTS-APART.md, program.rkt). It registers what the part has registered there,
;; under the part's name and with its grants, and hands each call over. After (run-strangers-apart!) such parts run so; a test says itself whether it wants that.
;;
;; What the program says is believed as far as anything a part says is: what is done with it here runs as the part, with the grants that the person gave.
(require racket/list racket/match racket/runtime-path json (only-in racket/port read-bytes-avail!-evt)
         (only-in "../../rally/rally/extensions.rkt" door-operation extension-ending extension-problem extension-state extension-stop! extension-title? extension-view start-extension)
         (only-in "../../rally/rally/door-tools.rkt" door-tool)
         (only-in "../../rally/rally/main.rkt" signal-peek)
         (only-in "../../rally/rally/private/base/own-program.rkt" startable-again!)
         (only-in "../../rally/rally/text.rkt" sel-range-from sel-range-to selection-main)
         "../../rackmac-kernel/main.rkt" "../../rackmac-kernel/window.rkt"
         (except-in "../../rackmac-kernel/private/doors.rkt" file-to-read-type file-to-write-type folder-to-read-type folder-to-write-type)
         (only-in "../../rackmac-kernel/private/document-services.rkt" document-handle-type) (only-in "../../rackmac-kernel/private/service.rkt" [report make-report]) (only-in "../../rackmac-kernel/private/invoker.rkt" report!)
         (only-in "../../rackmac-kernel/part/documents.rkt" snapshot-value snapshot-version)
         (only-in "../../rackmac-kernel/part/text.rkt" document? document-properties document-text property-set->list rope->bytes text-change)
         (only-in "../../rackmac-elements/kinds.rkt" make-apart-view)
         "../entries.rkt" (only-in "../program.rkt" packaged-racket) (only-in "../panel.rkt") (only-in "../menus.rkt") "wire.rkt")
(provide run-strangers-apart!
         programs-now         ; -> the owners of the parts whose programs run
         what-it-reads)       ; the folders that such a program may read, for a part in this one: Rackmac's own that it is made of, and the part's

(define-runtime-path program "program.rkt")
(define-runtime-path kernel-folder "../../rackmac-kernel")
(define-runtime-path elements-folder "../../rackmac-elements")
(define-runtime-path shell-folder "..")

(define (swap! b f) (let retry () (define old (unbox b)) (define new (f old)) (if (box-cas! b old new) new (retry))))

;; owner: the part. enter: calls something as the part. orders: what the program is to do, oldest first; more: posted for each. runs: number -> run, those that go on and the last that
;; ended. work: what the part does without a command, for its own thread to take. connections: number -> its two ports. gone: ready once the program has ended.
(struct apart (owner path enter orders more runs next work connections gone))
;; One run of a command. thread: the one it runs on here. asks: a channel on which that gets what the program asks for meanwhile, each with a channel for the answer.
(struct run (context document thread asks))

;; The packaged application has a Racket for them beside its program (tools/package/main.rkt). Rally looks for that only when raco rally-bundle's start has said that there is one, which it says to
;; its own Rally: Rackmac's is another, in a namespace of its own (tools/package/start.rkt), and has no public way to be told (docs/RALLY-USE.md, section 6).
(define (run-strangers-apart!)
  (when (packaged-racket) (startable-again!))
  (run-apart-with! #:problem extension-problem #:start start-apart!))

;; owner -> the extension of Rally's that is its program
(define programs (box (hasheq)))
(define (programs-now) (hash-keys (unbox programs)))
(define (what-it-reads folder) (list kernel-folder elements-folder shell-folder folder))

(define views (for/list ([n (in-range 1 9)]) (string->symbol (format "view-~a" n))))
(define (title-of id) (let ([s (symbol->string id)]) (if (extension-title? s) s "Part")))
(define hear-tool (door-tool "hear" 'read #:description "What Rackmac wants to have done."))
(define say-tool (door-tool "say" 'act #:description "What the part did, or asks for."
                           #:inputs (hasheq 'type "object" 'properties (hasheq 'm (hasheq 'type "array")) 'required '("m"))))

;; Returns at once: the part's entries come when the program has loaded it, so that no start of Rackmac's waits for it.
(define (start-apart! owner path hash requests enter)
  (define gone (make-semaphore))
  (define a (apart owner path enter (box '()) (make-semaphore) (box (hasheqv)) (box 0) (make-channel) (box (hasheqv)) (semaphore-peek-evt gone)))
  (define e #f)
  (set! e
    (start-extension program #:name (title-of (owner-id owner)) #:views views
                     #:operations (list (door-operation hear-tool (lambda (_input _caller) (next-order a)) #:thread 'session)
                                        (door-operation say-tool (lambda (input _caller) (value->json (answer a (json->value (hash-ref input 'm #f)) (lambda () e)))) #:thread 'session))
                     #:read (what-it-reads path)
                     #:arguments (list (path->string path) hash (jsexpr->string (value->json requests)))))
  (swap! programs (lambda (h) (hash-set h owner e)))
  (define (gone!) (semaphore-post gone) (swap! programs (lambda (h) (hash-remove h owner))))
  (define (ended!)
    (gone!)
    (define why (signal-peek (extension-ending e)))
    (when (loaded? owner)
      (tell! owner 'load-failed (format "It has ended, and is off until it is turned on again. ~a" (or why "")))
      (unload-owner! owner)))
  ;; a thread of the kernel's for what waits
  (void
   (thread (lambda ()
             (let loop ()
               (cond [(eq? 'ended (signal-peek (extension-state e))) (ended!)]
                     [(not (loaded? owner)) (extension-stop! e) (gone!)]
                     [else (sleep 0.25) (loop)])))))
  ;; the part's own thread, which does what it asks for outside of a command
  (enter (lambda () (start-work (lambda () (let loop () (define do-it (channel-get (apart-work a))) (start-work do-it) (loop)))) (void)))
  a)
(define (loaded? o) (and (memq o (loaded-owners)) #t))
(define (tell! o kind words) (report! (make-report kind o (owner-id o) words #f)))

(define (order! a o)
  (swap! (apart-orders a) (lambda (l) (append l (list o))))
  (semaphore-post (apart-more a)))
(define (next-order a)
  (cond [(eq? (sync (apart-more a) (wrap-evt (apart-gone a) (lambda (_) 'gone))) 'gone) (value->json '(gone))]
        [else (define first-one (box #f))
              (swap! (apart-orders a) (lambda (l) (set-box! first-one (car l)) (cdr l)))
              (value->json (unbox first-one))]))

;; ---- what the program says ---------------------------------------------------------------------------------

(define (answer a m extension)
  (match m
    [(list 'loaded (? list? entries)) (take-entries! a entries extension) #t]
    [(list 'only-inside (? string? what))
     (forget-approval! a)
     (fail! a (format "It has ~a, which only a part inside Rackmac can have. Turn it on again to be asked whether it may run there." what))]
    [(list 'failed (? string? why)) (fail! a why)]
    [(list 'report (? string? about) (? string? words)) (tell! (apart-owner a) 'error (format "~a: ~a" (short about) (short words))) #t]
    [(list (or 'change 'ran) (? exact-integer? id) _ ...) (ask-in-run a id m)]
    [(list 'door (? exact-integer? id) name arguments) (ask-in-run a id m)]
    [(list 'door #f (? symbol? name) (? list? arguments)) (ask-the-part a (lambda () (use-door a name arguments)))]
    [(list 'command (? symbol? name) id (? list? given)) (ask-the-part a (lambda () (ask-for a name id given)))]
    [(list 'read-connection (? exact-integer? id)) (read-from a id)]
    [(list 'write-connection (? exact-integer? id) (? bytes? content)) (write-to a id content)]
    [(list 'close-connection (? exact-integer? id)) (close-ports a id)]
    [_ (raise-user-error "Rackmac does not know this request.")]))
(define (short s) (if (> (string-length s) 2000) (substring s 0 2000) s))
(define (fail! a why)
  (tell! (apart-owner a) 'load-failed (short why))
  (unload-owner! (apart-owner a))
  #f)
(define (forget-approval! a)
  (for ([p (in-list (approvals-now))] #:when (eq? (approval-part p) (owner-id (apart-owner a)))) (withdraw-approval! p)))

;; Done by the thread of the run, as the part and within its time. '(refused ...) when that has ended.
(define (ask-in-run a id m)
  (define r (hash-ref (unbox (apart-runs a)) id #f))
  (define reply (make-channel))
  (define ended (and r (wrap-evt (thread-dead-evt (run-thread r)) (lambda (_) #f))))
  (define got (and r (sync ended (channel-put-evt (run-asks r) (cons m reply))) (sync ended reply)))
  (if got (unbox got) (if (eq? (first m) 'door) '(refused "The command has ended.") #f)))
;; Done as work of the part's own.
(define (ask-the-part a thunk)
  (define reply (make-channel))
  (define me (current-thread))
  (define (do-it) (define got (thunk)) (sync (channel-put-evt reply (box got)) (thread-dead-evt me)))
  (define got (and (sync (wrap-evt (apart-gone a) (lambda (_) #f)) (channel-put-evt (apart-work a) do-it)) (sync (wrap-evt (apart-gone a) (lambda (_) #f)) reply)))
  (if got (unbox got) '(refused "It has ended.")))

;; ---- what the part registered --------------------------------------------------------------------------------

(define (take-entries! a entries extension)
  (define o (apart-owner a))
  (with-handlers ([exn:fail? (lambda (e) (fail! a (exn-message e)))])
    ((apart-enter a)
     (lambda ()
       (for ([e (in-list (sort entries < #:key (lambda (e) (if (eq? (first e) 'command) 0 1))))])
         (match-define (list kind key scope data) e)
         (define its-key (if (eq? kind 'key-binding) (key-chord key) key))
         (register! kind its-key (entry-value-of a kind key data extension) #:scope (scope-of scope)))))))
(define (scope-of s)
  (match s
    [(list 'everywhere #f #f) everywhere]
    [(list 'kind (? symbol? kind) #f) (in-kind kind)]
    [(list 'mode (? symbol? mode) kind) (in-mode mode #:kind kind)]
    [(list 'region (? symbol? region) kind) (in-region region #:kind kind)]))
(define (entry-value-of a kind key data extension)
  (match* (kind data)
    [('command (list title help arguments for-text? document? repeatable?)) (command-of a key title help arguments for-text? document? repeatable?)]
    [('key-binding (list name arguments)) (invocation-template name arguments)]
    [('menu (list label order)) (menu-title label order)]
    [('menu-item (list what menu group order)) (menu-item what menu group order)]
    [('toolbar-item (list what icon group order)) (toolbar-item what icon group order)]
    [('panel (list title place (? (lambda (v) (memq v views)) view)))
     (panel title place (make-apart-view title (lambda () (extension-view (extension) #:view view))))]))

(define types (hasheq 'value value-type 'text text-type 'string string-type 'number number-type 'boolean boolean-type 'symbol symbol-type))
(define (argument-of data)
  (match-define (list name type noun prompt optional? from-subject? many? texts) data)
  (make-argument name (if texts (one-of-type noun texts) (hash-ref types type)) #:prompt prompt #:optional? optional? #:from-subject? from-subject? #:many? many?))
(define (command-of a name title help arguments for-text? takes-document? repeatable?)
  (define its (map argument-of arguments))
  (define (do-it context . given)
    (define-values (values documents) (split-at given (length its)))
    (run-there a name context values (and (pair? documents) (car documents))))
  (make-command name do-it #:title title #:help help #:repeatable? repeatable?
                #:applies (if for-text? (lambda (context) (document? (context-value context))) (lambda (_) #t))
                #:arguments (append its (if (or takes-document? for-text?) (list (make-argument 'its-document document-handle-type #:optional? (not for-text?))) '()))))

;; ---- running one of its commands --------------------------------------------------------------------------------

(define kept-runs 50)       ; those that ended whose document work of the part's own can still ask to have changed
(define largest-text (* 3 1024 1024))
(define (run-there a name context given document)
  (define id (swap! (apart-next a) add1))
  (define r (run context document (current-thread) (make-channel)))
  (swap! (apart-runs a) (lambda (h) (hash-remove (hash-set h id r) (- id kept-runs))))
  (define its-text (and document (let ([s (call-service 'documents 'read document)]) (and (document? (snapshot-value s)) s))))
  (define record (context-record context))
  (define content (and its-text (rope->bytes (document-text (snapshot-value its-text)))))
  (when (and content (> (bytes-length content) largest-text)) (raise-user-error "This text is too long for a part that runs apart from Rackmac."))
  (order! a (list 'run id name (map plain given)
                  (if its-text
                      (list (document-record-kind record) (snapshot-version its-text) content
                            (filter crosses? (property-set->list (document-properties (snapshot-value its-text)))) (document-name record) (selection-in context))
                      (list #f #f #f '() #f #f))))
  (let loop ()
    (match (sync (run-asks r) (wrap-evt (apart-gone a) (lambda (_) 'gone)))
      ['gone (raise-user-error "The part has ended.")]
      [(cons m reply)
       (define (reply! v) (sync (channel-put-evt reply (box v)) (apart-gone a)))
       (match m
         [(list 'ran _ (list 'done)) (reply! #t) (void)]
         [(list 'ran _ (list 'failed (? string? why))) (reply! #t) (raise-user-error (short why))]
         [(list 'change _ base edits sets removals note) (reply! (change! its-text document base edits sets removals note)) (loop)]
         [(list 'door _ (? symbol? name) (? list? arguments)) (reply! (use-door a name arguments)) (loop)])])))
(define (plain v) (if (string? v) (string->immutable-string v) v))
(define (crosses? v) (with-handlers ([exn:fail? (lambda (_) #f)]) (value->json v) #t))
(define (selection-in context)
  (define v (and (context-view context) (hash-ref (workspace-views (context-workspace context)) (context-view context) #f)))
  (define s (and v (view-state-selection v)))
  (and s (list (sel-range-from (selection-main s)) (sel-range-to (selection-main s)))))

;; The document's version after it, or #f when it is another one than the program had, or was refused.
(define (change! its-text document base edits sets removals note)
  (define s (and its-text (call-service 'documents 'read document)))
  (and s (eqv? base (snapshot-version s))
       (call-service 'documents 'commit-one document base (text-change (snapshot-value s) edits #:set sets #:remove removals) note)))

;; Work of the part's own asks for a command: with the document of the run that it came from.
(define (ask-for a name id given)
  (define r (or (hash-ref (unbox (apart-runs a)) id #f) (raise-user-error "It was not asked for by a command.")))
  ;; the document stands last in what is registered here
  (define values (filter (lambda (v) (not (eq? v '#:document))) given))
  (invoke name (run-context r) #:arguments values)
  #t)

;; ---- doors --------------------------------------------------------------------------------------------------------

;; Runs as the part. What a door gives, or why it refused. A question to the person goes on as it is raised: the command is run again when they allow it.
(define (use-door a name arguments)
  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:kernel:refused:asking? e)))) (lambda (e) (list 'refused (short (exn-message e))))])
    (define given (map (lambda (v) (match v [(list '#:grant q) (grant-of (apart-owner a) q)] [_ v])) arguments))
    (define (gave . results) (cons 'gave results))
    (match* (name given)
      [('file-read (list g)) (gave (file-read g))]
      [('file-write! (list g content)) (file-write! g content) (gave (void))]
      [('file-facts (list g)) (gave (file-facts g))]
      [('file-trash! (list g)) (file-trash! g) (gave (void))]
      [('file-delete! (list g)) (file-delete! g) (gave (void))]
      [('folder-list (list g)) (gave (for/list ([p (in-list (folder-list g))]) (list (car p) (cdr p))))]
      [('folder-make! (list g)) (folder-make! g) (gave (void))]
      [('folder-rename! (list g from to)) (folder-rename! g from to) (gave (void))]
      [('environment-read (list g)) (gave (environment-read g))]
      [('clipboard-text (list g)) (gave (clipboard-text g))]
      [('open-with-system (list g what)) (open-with-system g what) (gave (void))]
      [('program-run (list g words input folder ms)) (call-with-values (lambda () (program-run g words #:input input #:in folder #:within-ms ms)) gave)]
      [('network-connect (list g tls?))
       (define-values (in out) (network-connect g #:tls? tls?))
       (gave (keep-ports! a in out))]
      [(_ _) (raise-user-error (format "~a is not possible from a part that runs apart from Rackmac." name))])))

;; The part's grant for the request, or one narrowed from that for a folder. The program made its own from the same requests; which file that is, is looked at here.
(define (grant-of o q)
  (or (owner-grant o q)
      (match q
        [(list (and kind (or 'file 'folder)) (? string? place) (and mode (or 'read 'read-write)))
         (for/or ([has (in-list (owner-requests o))])
           (match has
             [(list 'folder folder _)
              (define above (path->string (path->directory-path (path-of folder))))
              (and (< (string-length above) (string-length place)) (string=? above (substring place 0 (string-length above)))
                   ((if (eq? kind 'file) folder-file folder-subfolder) (owner-grant o has) (substring place (string-length above)) mode))]
             [_ #f]))]
        [_ #f])
      (raise-user-error (format "It was not given ~s." q))))
(define (path-of written) (if (regexp-match? #rx"^~/" written) (build-path (find-system-path 'home-dir) (substring written 2)) (string->path written)))

;; Connections: the ports stay here, and belong to the grant.
(define most-connections 20)
(define (keep-ports! a in out)
  (define id (swap! (apart-next a) add1))
  (when (>= (hash-count (unbox (apart-connections a))) most-connections) (raise-user-error "It has too many connections open."))
  (swap! (apart-connections a) (lambda (h) (hash-set h id (cons in out))))
  id)
(define (ports a id) (hash-ref (unbox (apart-connections a)) id #f))
(define (read-from a id)
  (define p (ports a id))
  (define room (make-bytes 65536))
  (define n (and p (with-handlers ([exn:fail? (lambda (_) #f)]) (sync (read-bytes-avail!-evt room (car p)) (wrap-evt (apart-gone a) (lambda (_) #f))))))
  (and (exact-integer? n) (subbytes room 0 n)))
(define (write-to a id content)
  (define p (ports a id))
  (and p (with-handlers ([exn:fail? (lambda (_) #f)]) (write-bytes content (cdr p)) (flush-output (cdr p)) #t)))
(define (close-ports a id)
  (define p (ports a id))
  (when p
    (swap! (apart-connections a) (lambda (h) (hash-remove h id)))
    (with-handlers ([exn:fail? void]) (close-output-port (cdr p)) (close-input-port (car p))))
  #t)
