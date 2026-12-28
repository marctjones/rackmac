#lang racket/base
;; Parts and their grants (docs/REDESIGN.md §3.3 to §3.5): a manifest is data, nothing of a part runs outside its compartment,
;; loading and ending are exact, and a part does nothing that it was not given.
(require rackunit racket/contract/base racket/file racket/list racket/runtime-path "../main.rkt" "../private/data-reader.rkt" "support.rkt")

(define-runtime-path shipped-parts "../../rackmac-parts")
(define dir (make-temporary-file "kernel-loader-~a" 'directory))
(define (write-in folder name . lines)
  (make-directory* (build-path dir folder))
  (define file (build-path dir folder name))
  (with-output-to-file file #:exists 'truncate (lambda () (for ([l (in-list lines)]) (write-string l) (newline))))
  file)

;; A part's folder: what else its manifest says, as data, and the forms of its one module.
(define (part-folder id fields . forms)
  (define folder (symbol->string id))
  (write-in folder "part.rktd" (format "~s" `(part 1 (id ,id) ,@fields)))
  (apply write-in folder "main.rkt" "#lang rackmac/part" (for/list ([f (in-list forms)]) (format "~s" f)))
  (build-path dir folder))
;; Loads it, approved for all that it asks for or for `approved`.
(define quick (limits (* 64 1024 1024) 200 400 3000))
(define (load! folder #:approved [approved #f])
  (define-values (manifest hash) (read-part-manifest folder))
  (define asked (append (for/list ([p (in-list (part-manifest-provides manifest))]) (list 'provide (second p))) (part-manifest-needs manifest)))
  (load-part! folder #:limits quick #:approval (make-approval hash (part-manifest-id manifest) (or approved asked))))
(define-syntax-rule (refused rx body ...) (check-exn rx (lambda () body ...)))

;; ---- the data reader ------------------------------------------------------------------------------

(test-case "a data file holds only plain data"
  (define (read-it s) (read-data (open-input-string s)))
  (check-equal? (read-it "(a \"b\" 1.5 #t #:k (c))") '(a "b" 1.5 #t #:k (c)))
  (for ([bad '("#s(evil 1)" "#&1" "#hash((a . 1))" "#(1 2)" "#0=(a . #0#)" "#reader racket/base 1" "#lang racket/base" "(a . b)" "1 2" "" "(a" "#~compiled" "#\\a" "#rx\"a\"")])
    (check-exn exn:fail? (lambda () (read-it bad)) bad))
  (check-exn #rx"too large" (lambda () (read-it (make-string 70000 #\a)))))

;; ---- manifests ------------------------------------------------------------------------------------

(test-case "a manifest is read, and what is wrong names its field"
  (define (wrong-field fields)
    (with-handlers ([exn:fail:rackmac:part? exn:fail:rackmac:part-field])
      (read-part-manifest (apply part-folder 'm fields '((provide start) (define (start grants) 1))))
      #f))
  (check-false (wrong-field '((provides (service picker)) (needs (documents read) (network "example.com" 443) (call (command save))))))
  (check-equal? (wrong-field '((provides (command picker)))) 'provides)
  (check-equal? (wrong-field '((needs (everything)))) 'needs)
  (check-equal? (wrong-field '((needs (file "notes/../../x" read)))) 'needs)
  (check-equal? (wrong-field '((main "../x.rkt"))) 'main)
  (check-equal? (wrong-field '((colour "red"))) 'colour)
  (check-equal? (wrong-field '((main "main.rkt") (main "main.rkt"))) 'main)
  (for ([taken '(kernel person)])
    (check-exn exn:fail:rackmac:part? (lambda () (read-part-manifest (part-folder taken '() '(provide start)))))))

;; ---- definitions ----------------------------------------------------------------------------------

(test-case "a module's definitions are found where they stand, whatever its letters and line ends"
  (define module #"#lang rackmac/part\r\n;; \303\251\r\n(define ((twice n) m) (* 2 n))\r\n(provide twice)\r\n(define-values (a b) (values 1 2)) (define two \"\303\251\")")
  (define ds (module-definitions module))
  (check-equal? (map module-definition-name ds) '(twice a two))
  (check-equal? (map module-definition-text ds) '(#"(define ((twice n) m) (* 2 n))" #"(define-values (a b) (values 1 2))" #"(define two \"\303\251\")"))
  (for ([d (in-list ds)]) (check-equal? (subbytes module (module-definition-from d) (module-definition-to d)) (module-definition-text d)))
  (check-equal? (module-definitions #"#lang rackmac/part") '()))

(test-case "a shipped part with some definitions of the person's: the rest is as shipped, and what cannot be put together says why"
  (define shipped (file->bytes (build-path shipped-parts "text" "main.rkt")))
  (define original (findf (lambda (d) (eq? 'replace (module-definition-name d))) (module-definitions shipped)))
  (define (changed changes text)
    (write-in "changed-text" "part.rktd" (format "~s" `(part 1 (id text) (changes ,@changes))))
    (write-in "changed-text" "main.rkt" "#lang rackmac/part" text)
    (build-path dir "changed-text"))
  (define its-hash (module-definition-hash original))
  (define-values (whole _) (read-part-manifest (build-path shipped-parts "text")))
  (define-values (manifest hash) (read-part-manifest (changed `(("main.rkt" replace ,its-hash)) "(define (replace d from to new note) (void))")))
  (check-equal? (part-manifest-needs manifest) (part-manifest-needs whole))
  (check-equal? (part-manifest-changes manifest) `(("main.rkt" replace ,its-hash)))
  (check-true (string? (part-manifest-copy-of manifest)))
  (define-values (_again other) (read-part-manifest (changed `(("main.rkt" replace ,its-hash)) "(define (replace d from to new note) 1)")))
  (check-not-equal? hash other)
  ;; a line of what runs, in the person's file, which has only what is theirs
  (define line-there (add1 (length (regexp-match* #rx#"\n" (subbytes shipped 0 (module-definition-from original))))))
  (define own (changed `(("main.rkt" replace ,its-hash)) "(define (helper) 1)\n(define (replace d from to new note)\n  (helper))"))
  (check-equal? (written-line own "main.rkt" line-there) 3)
  (check-equal? (written-line own "main.rkt" (add1 line-there)) 4)
  (check-false (written-line own "main.rkt" 1))
  (check-equal? (written-line (build-path shipped-parts "text") "main.rkt" line-there) line-there)
  (refused #rx"is another than the one you changed" (read-part-manifest (changed `(("main.rkt" replace "0")) "(define (replace) 1)")))
  (refused #rx"not defined in both" (read-part-manifest (changed `(("main.rkt" replace ,its-hash)) "(define (other) 1)")))
  (refused #rx"no file" (read-part-manifest (changed `(("gone.rkt" replace ,its-hash)) "")))
  (refused #rx"is not .file name hash." (read-part-manifest (changed '(("main.rkt" replace)) "")))
  (write-in "changed-text" "part.rktd" "(part 1 (id text) (needs) (changes))")
  (refused #rx"beside it stands only the id" (read-part-manifest (build-path dir "changed-text"))))

;; ---- loading and ending ---------------------------------------------------------------------------

(test-case "a part loads into this registry, runs, ends exactly, and loads again as it is then"
  (define before (current-registry))
  (define (greeter title)
    (part-folder 'greeter '() '(provide start)
                 `(define (start grants)
                    (register! 'command 'greet (make-command 'greet (lambda (ctx) (void)) #:title ,title #:help "Greets.")))))
  (for ([title '("Hi" "Yo")])
    (define p (load! (greeter title)))
    (check-equal? (list (owner-id (part-owner p)) (owner-from (part-owner p))) '(greeter installed))
    (check-equal? (command-title (entry-value (registry-lookup 'command 'greet))) title)
    (check-equal? (run-command 'greet (context-on (open! "you"))) 'done)
    (end-part! p)
    (check-true (part-ended? p))
    (check-equal? (current-registry) before)))

(test-case "a part that fails or never ends while it loads leaves nothing"
  (define before (current-registry))
  (for ([body '((error "oh no") (let loop () (loop)))] [said (list #rx"oh no" #rx"stopped after 3000 ms")])
    (refused said (load! (part-folder 'broken '() '(provide start) `(define (start grants) (register! 'undo-action 'half void) ,body))))
    (check-equal? (current-registry) before)))

(test-case "a part's language names no file, and requires only what is listed or its own"
  (for ([form '((define s (open-input-file "/etc/hosts")) (require racket/system) (require (file "/etc/hosts")) (require "../greeter/main.rkt"))])
    (check-exn exn:fail? (lambda () (load! (part-folder 'nosy '() form '(provide start) '(define (start grants) 1)))) (format "~s" form))))

(test-case "a part is held to what was approved, for the very content that was approved"
  (define folder (part-folder 'asks '((needs (documents read) (clipboard-read))) '(provide start) '(define (start grants) (hash-keys grants))))
  (define p (load! folder #:approved '((documents read) (documents change))))
  ;; What it did not ask for it is not given, though it was approved; (view data) is everyone's.
  (check-equal? (sort (part-started p) string<? #:key (lambda (q) (format "~s" q))) '((documents read) (view data)))
  (end-part! p)
  (define-values (_m hash) (read-part-manifest folder))
  (part-folder 'asks '((needs (documents read))) '(provide start) '(define (start grants) "changed"))
  (refused #rx"changed since it was approved" (load-part! folder #:approval (make-approval hash 'asks '((documents read))))))

(test-case "a part cannot load or end another"
  (define other (load! (part-folder 'other '() '(provide start) '(define (start grants) 1))))
  (define folder (part-folder 'late '() '(provide start) '(define (start grants) 1)))
  (define-values (_a s1) (with-part 'sneaky (lambda () (load-part! folder) (void))))
  (check-regexp-match #rx"was not given access to" (second s1))
  (define-values (_b s2) (with-part 'bully (lambda () (end-part! other))))
  (check-regexp-match #rx"may not unload" (second s2))
  (check-false (part-ended? other))
  (end-part! other))

(test-case "a part that never answers is ended each time, then turned off until the person turns it on"
  (define folder (part-folder 'endless '() '(provide start) '(define (start grants) (lambda () (let loop () (loop))))))
  (define p (load! folder))
  (for ([_ 3]) (check-exn exn:fail:kernel:owner? (part-started p)))
  (check-true (part-ended? p))
  (check-true (turned-off? 'endless))
  (refused #rx"turned off" (load! folder))
  (turn-on! 'endless)
  (end-part! (load! folder)))

(test-case "nothing that can still change crosses, and a string that can is copied"
  (define p (load! (part-folder 'leaky '() '(provide start)
                                '(define (start grants) (list (lambda () (make-hash)) (lambda () (box 1)) (lambda () (make-string 2 #\a)))))))
  (define made (part-started p))
  (refused #rx"can still change" ((first made)))
  (refused #rx"can still change" ((second made)))
  (check-true (immutable? ((third made))))
  (end-part! p))

;; ---- names that are someone's (#936, #937) --------------------------------------------------------

(define-command (kernel-save) #:title "Save" #:help "The kernel's own." (void))

(test-case "another's name takes the grant to replace it, in a narrower scope too"
  (define (taker id needs scope)
    (part-folder id `((needs ,@needs)) '(provide start)
                 `(define (start grants)
                    (register! 'command 'kernel-save #:scope ,scope (make-command 'kernel-save (lambda (ctx) "mine") #:title "Save" #:help "Not the kernel's.")))))
  (for ([scope '(everywhere (in-kind 'text) (in-mode 'focus))])
    (refused #rx"take the name of the command kernel-save from kernel" (load! (taker 'thief '() scope))))
  (define p (load! (taker 'heir '((replace (command kernel-save))) '(in-kind 'text))))
  (check-equal? (length (registry-entries 'command 'kernel-save)) 2)
  (end-part! p))

(test-case "a key that another's command has is left out, and the part goes on (#996)"
  (define key (key-chord "Mod+Shift+F9"))
  (define ours (register! 'key-binding key (invocation-template 'kernel-save '())))
  (define (binder id needs scope)
    (part-folder id `((needs ,@needs)) '(provide start)
                 `(define (start grants)
                    (register! 'command ',id (make-command ',id (lambda (ctx) "mine") #:title "Mine" #:help "Mine."))
                    (register! 'key-binding (key-chord "Mod+Shift+F9") (invocation-template ',id '()) #:scope ,scope))))
  (for ([scope '(everywhere (in-kind 'text))] [id '(loses-one loses-another)])
    (define p (load! (binder id '() scope)))
    (check-not-false (registry-lookup 'command id))
    (check-equal? (map (lambda (e) (owner-id (entry-owner e))) (registry-entries 'key-binding key)) '(kernel))
    (define told (first (reports-about id)))
    (check-regexp-match #rx"was left out: the name is kernel's" (report-message told))
    (check-true (left-out? (report-detail told)))
    (end-part! p))
  (define p (load! (binder 'keeps-it '((replace (key-binding "Mod+Shift+F9"))) 'everywhere)))
  (check-equal? (length (registry-entries 'key-binding key)) 2)
  (end-part! p)
  (unregister! ours))

(test-case "a name a part had first goes to the kernel when it registers it, and the part is told"
  (define p (load! (part-folder 'squatter '() '(provide start)
                                '(define (start grants) (register! 'command 'later-name (make-command 'later-name (lambda (ctx) 1) #:title "L" #:help "L."))))))
  (define id (register! 'command 'later-name (make-command 'later-name (lambda (ctx) 2) #:title "Ours" #:help "Ours.")))
  (check-equal? (map (lambda (e) (owner-id (entry-owner e))) (registry-entries 'command 'later-name)) '(kernel))
  (check-regexp-match #rx"was removed" (report-message (first (reports-about 'squatter))))
  (unregister! id)
  (end-part! p))

(test-case "to go round, hear or bind what is another's takes a grant"
  (define (part-doing id form) (part-folder id '() '(provide start) `(define (start grants) ,form)))
  (refused #rx"was not given .wrap .command kernel-save.." (load! (part-doing 'rounder '(register! 'wrap (cons 'command 'kernel-save) (lambda (next) next)))))
  (refused #rx"was not given .call .command kernel-save.." (load! (part-doing 'binder '(register! 'key-binding (key-chord "Mod+S") (invocation-template 'kernel-save '())))))
  (refused #rx"was not given .documents read." (load! (part-doing 'listener '(register! 'change-listener 'all (lambda (c) c)))))
  (refused #rx"was not given .documents change." (load! (part-doing 'filter '(register! 'change-filter 'all (lambda (e value) #f)))))
  (refused #rx"only the kernel does" (load! (part-doing 'definer '(register! 'workspace-source 'mine (lambda () 1))))))

;; ---- commands, and one document (#919) ------------------------------------------------------------

(test-case "a part runs another's command only with the grant, or when it is open to anyone"
  (define-command (anyones) #:title "Anyone's" #:help "Open." (void))
  (define (runner id needs)
    (part-folder id `((needs ,@needs)) '(provide start)
                 '(define (start grants)
                    (register! 'command 'relay (make-command 'relay (lambda (ctx) (run-named-command 'kernel-save ctx)) #:title "Relay" #:help "Runs another.")))))
  (define ref (open! ""))
  (define p (load! (runner 'pushy '())))
  (refused #rx"was not given .call .command kernel-save.." (run-command 'relay (context-on ref)))
  (end-part! p)
  (define q (load! (runner 'allowed '((call (command kernel-save))))))
  (check-equal? (run-command 'relay (context-on ref)) 'done)
  (end-part! q))

(test-case "a part's command sees the one document it was run on, whoever hands it the context"
  (open! "another")
  (define ref (open! "this one"))
  (define seen (box #f))
  (define (look! ctx) (set-box! seen (hash-count (workspace-documents (context-workspace ctx)))))
  (define (looking id . given)
    (define-values (o status)
      (with-part id #:given given
        (lambda () (register! 'command 'look (make-command 'look (lambda (ctx) (look! ctx) (void)) #:title "Look" #:help "Looks.")))))
    (check-equal? status 'loaded)
    (run-command 'look (context-on ref))
    (unload o)
    (unbox seen))
  (check-equal? (looking 'narrow-one) 1)
  (check-true (> (looking 'wide-one '(documents read)) 1)))

(test-case "Stop ends the threads that the stopped command of a part started"
  (define p
    (load! (part-folder 'starter '() '(provide start) '(define ended #f)
                        '(define (forever) (sleep 0.01) (forever))
                        '(define (start grants)
                           (register! 'command 'start-and-stay
                                      (make-command 'start-and-stay (lambda (ctx) (set! ended (start-work forever)) (forever)) #:title "Stay" #:help "Stays."))
                           (lambda () (cond [(not ended) 'none] [(sync/timeout 0 ended) 'ended] [else 'running]))))))
  (define ctx (context-on (open! "")))
  (define result (make-channel))
  (void (thread (lambda () (channel-put result (run-command 'start-and-stay ctx)))))
  (check-true (eventually (lambda () (eq? ((part-started p)) 'running))))
  (stop!)
  (check-equal? (sync/timeout 5 result) 'stopped)
  (check-true (eventually (lambda () (eq? ((part-started p)) 'ended))))
  (end-part! p))

;; ---- services, and who calls ----------------------------------------------------------------------

(register! 'service-slot 'greeting
           (make-service-slot 'greeting (-> string? string?) (lambda (name) (string-append "Hello " name)) #:deadline 100 #:doc "Greets."))
(register! 'setting 'services.greeting (make-setting-spec 'services.greeting symbol? 'default #:doc "Which."))
(define asker '(define (start grants) (lambda (what) (call-service 'greeting 'greeting what))))

(test-case "a service is offered and called with a grant, and is told by the kernel who calls"
  (define offering '(define (start grants) (provide-service! 'greeting (lambda (name) (format "~a from ~a" name (current-caller)))) (void)))
  (refused #rx"was not given .provide greeting." (load! (part-folder 'usurper '() '(provide start) offering)))
  (define host (load! (part-folder 'host '((provides (service greeting))) '(provide start) offering)))
  (define (choose! v) (set-setting! 'services.greeting v))
  (choose! 'host)
  (define stranger (load! (part-folder 'stranger '() '(provide start) asker)))
  (refused #rx"was not given .call .service greeting.." ((part-started stranger) "Al"))
  (define guest (load! (part-folder 'guest '((needs (call (service greeting)))) '(provide start) asker)))
  (check-equal? ((part-started guest) "Al") "Al from guest")
  (choose! 'default)
  (for-each end-part! (list guest stranger host)))

;; ---- a service with a cell, a trial, and a handle for one document --------------------------------

(register! 'service-slot 'shelf
           (make-service-slot 'shelf (hash/c symbol? procedure?) #f #:deadline 200 #:doc "Keeps texts by name."
                              #:operations (hasheq 'read (operation #f #f))
                              #:cell-form 'hash #:cell-value (hash)))
(define (shelf id)
  (part-folder id '((provides (service shelf))) '(provide start)
               '(define (start grants)
                  (define cell
                    (provide-service! 'shelf
                                      #:write (lambda (name text)
                                                (when (string=? text "") (error "nothing to keep"))
                                                (let retry ()
                                                  (define now (cell-ref cell))
                                                  (unless (cell-swap! cell now (hash-set now name text)) (retry))))
                                      #:read (lambda (what)
                                               (hash-ref (cell-ref cell) (if (document-handle? what) (document-handle-value what) what)))))
                  (lambda (name) (make-document-handle 'shelf name '(read))))))
(define (shelf-call operation . arguments)
  (apply (hash-ref (service-ref 'shelf (root-scope-chain (current-workspace) (current-registry) 'workspace)) operation) arguments))

(test-case "a replaced provider: what it did can be taken back, and the one before plays the calls again"
  (define first-one (load! (shelf 'first-shelf)))
  (define second-one (load! (shelf 'second-shelf)))
  (check-false (appointed-provider 'shelf))
  (appoint-provider! (part-owner first-one) 'shelf #:on-trial? #f)
  (shelf-call 'write 'a "one")
  (appoint-provider! (part-owner second-one) 'shelf)
  (shelf-call 'write 'b "two")
  (check-equal? (shelf-call 'read 'a) "one")
  (check-equal? (restore-provider! (part-owner first-one) 'shelf) '())
  (accept-provider! 'shelf)
  (check-equal? (owner-id (appointed-provider 'shelf)) 'first-shelf)
  (check-equal? (list (shelf-call 'read 'a) (shelf-call 'read 'b)) '("one" "two"))
  ;; It has no provider to fall back to, so the caller is told of a failure.
  (check-exn #rx"nothing to keep" (lambda () (shelf-call 'write 'c "")))
  (end-part! second-one)

  ;; A handle for one of its texts is all that a part without the grant needs, and it opens nothing else.
  (define reader
    (load! (part-folder 'reader '() '(provide start) '(define (start grants) (lambda (operation what) (call-service 'shelf operation what))))))
  (define handle ((part-started first-one) 'a))
  (check-equal? ((part-started reader) 'read handle) "one")
  (refused #rx"was not given .call .service shelf.." ((part-started reader) 'read 'a))
  (refused #rx"was not given .call .service shelf.." ((part-started reader) 'write handle))
  (for-each end-part! (list reader first-one)))

;; ---- a kind of document that a part defines (#918) ------------------------------------------------

(test-case "a part's kind of document: its functions run as the part, under its limits"
  (define p
    (load! (part-folder 'counting '() '(provide start)
                        '(define (start grants)
                           (register! 'document-kind 'count
                                      (make-document-kind 'count #:empty 0 #:doc "A number."
                                                          #:apply (lambda (n old) (values (+ old n) (- n)))
                                                          #:present number->string
                                                          #:encode (lambda (n) (string->bytes/utf-8 (number->string n)))
                                                          #:decode (lambda (b) (string->number (bytes->string/utf-8 b)))))
                           (lambda (n) (kind-change 'count n))))))
  (define kind (entry-value (registry-lookup 'document-kind 'count)))
  (define ref (open! ((document-kind-decode kind) #"5") #:kind 'count))
  (call-service 'documents 'commit-one ref 0 ((part-started p) 3) (hasheq))
  (define (now) ((document-kind-encode kind) (workspace-ref (current-workspace) ref)))
  (check-equal? (now) #"8")
  (undo! ref)
  (check-equal? (now) #"5")
  (end-part! p)
  (refused #rx"counting is not loaded" (now)))

;; ---- one thread loads the kernel (#923) -----------------------------------------------------------

(define-runtime-path loader-door "../loader.rkt")
(test-case "the first load may be killed at any moment, or be two at once, and the kernel is whole for the next"
  (define (plain id) (part-folder id '() '(provide start) '(define (start grants) "started")))
  (define folders (map plain '(killed one two)))
  (for ([ms '(0 1 3 10 30)])
    ;; A kernel of its own, of which only the loader is loaded yet.
    (parameterize ([current-namespace (make-base-namespace)])
      (define load-there! (dynamic-require loader-door 'load-part!))
      (define started (dynamic-require loader-door 'part-started))
      (define (load-one folder) (started (load-there! folder)))
      (define killed (thread (lambda () (load-one (first folders)))))
      (sleep (/ ms 1000))
      (kill-thread killed)
      (define answers (make-channel))
      (for ([folder (in-list (rest folders))]) (thread (lambda () (channel-put answers (load-one folder)))))
      (check-equal? (list (sync/timeout 20 answers) (sync/timeout 20 answers)) '("started" "started") (format "killed after ~a ms" ms)))))

(delete-directory/files dir)

;; ---- where it went wrong --------------------------------------------------------------------------

(test-case "an error in a part names the file and the line, also from the compiled form that is kept"
  (define (failure-of thunk) (with-handlers ([exn:fail? values]) (thunk) #f))
  (define (lines-in folder #:needs [needs '()] . modules)
    (write-in folder "part.rktd" (format "~s" `(part 1 (id ,(string->symbol folder)) ,@needs)))
    (for ([m (in-list modules)]) (apply write-in folder m))
    (build-path dir folder))
  (define (where folder #:kept-in [kept #f] [use void])
    (define-values (manifest hash) (read-part-manifest folder))
    (define approval (make-approval hash (part-manifest-id manifest) (part-manifest-needs manifest)))
    (define p #f)
    (define e (failure-of (lambda () (set! p (load-part! folder #:limits quick #:kept-in kept #:approval approval)) (use p))))
    (when p (end-part! p))
    (error-line e))
  (check-equal? (where (lines-in "unread" '("main.rkt" "#lang rackmac/part" "(provide start)" "(define (start g)" "  (list 1 2)"))) '("main.rkt" . 3))
  (check-equal? (where (lines-in "unbound" '("main.rkt" "#lang rackmac/part" "(provide start)" "(define (start g)" "  (no-such-name 1))"))) '("main.rkt" . 4))
  (check-equal? (where (lines-in "starting" '("main.rkt" "#lang rackmac/part" "(provide start)" "(define (start g)" "  (define l 1)" "  (set! l '())" "  (list 1" "        (car l)))"))) '("main.rkt" . 7))
  (define helped
    (lines-in "helped" '("main.rkt" "#lang rackmac/part" "(require \"helper.rkt\")" "(provide start)" "(define (start g)" "  (lambda (l)" "    (map third-of" "         l)))")
              '("helper.rkt" "#lang rackmac/part" "(provide third-of)" "" "(define-syntax-rule (its l) (car (cdr (cdr l))))" "(define (third-of l)" "  (cond" "    [(null? l) #f]" "    [else" "     (its l)]))")))
  (define kept (make-temporary-file "kernel-kept-~a" 'directory))
  (for ([_ 2])
    (check-equal? (where helped #:kept-in kept (lambda (p) (call-part p (part-started p) '((1 2 3) (1 2))))) '("helper.rkt" . 9)))
  (check-equal? (length (directory-list kept)) 1)
  (delete-directory/files kept)
  (check-equal? (where (lines-in "ordinary" #:needs '((needs (full))) '("main.rkt" "#lang racket/base" "(provide start)" "(define (start g)" "  (vector-ref" "   (vector)" "   1))"))) '("main.rkt" . 4))
  (check-false (error-line (failure-of (lambda () (car '())))))
  (check-false (error-line 'nothing)))

;; ---- trying something inside a part ---------------------------------------------------------------

(define (tried p text)
  (define out (open-output-string))
  (define wrong (try-in-part (part-owner p) text out))
  (list (get-output-string out) wrong))
(define (tried-wrong p text) (let ([w (cadr (tried p text))]) (and w (car w))))
(test-case "what is typed runs in the part's main module, with its names and its language"
  (define p (load! (part-folder 'tried '()
                                '(require racket/list) '(provide start)
                                '(define secret 41) '(define (add n) (+ n secret)) '(define-syntax-rule (twice e) (list e e))
                                '(define (start grants) (hash-keys grants)))))
  (check-equal? (tried p "(add 1) \"a\" 'b (void) (values 1 2)") '("42\n\"a\"\n'b\n1\n2\n" #f))
  (check-equal? (tried p "(display \"so \") (for/list ([i 3]) (* i i)) (twice (first '(1)))") '("so '(0 1 4)\n'(1 1)\n" #f))
  (check-equal? (tried p "(define more (add 9)) (define-syntax-rule (thrice e) (list e e e))") '("" #f))
  (check-equal? (tried p "(thrice more)") '("'(50 50 50)\n" #f) "it stays")
  (check-equal? (tried p "(define more 1) more") '("1\n" #f) "and can be defined again")
  (check-equal? (tried p "(require racket/string) (string-trim \" a \")") '("\"a\"\n" #f))
  (check-equal? (tried p "1 (car '()) 2") (list "1\n" (cons (tried-wrong p "(car '())") #f)) "a mistake ends it")
  (check-regexp-match #rx"^car: contract violation" (tried-wrong p "(car '())"))
  (check-regexp-match #rx"expected a `\\)`" (tried-wrong p "(list 1"))
  (check-equal? (cddr (cadr (tried p "(add 'a)"))) 5 "the line of the part's file")
  (check-false (part-ended? p))
  (end-part! p)
  (refused #rx"not loaded" (tried p "1")))
(test-case "it reaches no more than the part does, and mistakes do not turn the part off"
  (define p (load! (part-folder 'tried-hard '() '(provide start) '(define (start grants) (void)))))
  (for ([text '("(call-with-output-file \"x\" write)" "(eval 1)" "(current-namespace)" "(require racket/base)" "(require racket/file)" "(require (file \"/etc/x.rkt\"))"
                "(require '#%kernel)" "(module m '#%kernel)" "(#%require racket/base)" "(#%variable-reference)" "(begin-for-syntax 1)" "(dynamic-require 'racket/base 'eval)" "#reader racket/base 1"
                "(thread void)" "(exit 1)" "(current-security-guard)" "(unsafe-car 1)")])
    (check-true (string? (tried-wrong p text)) text))
  (check-false (part-ended? p))
  (check-equal? (tried p "(+ 1 1)") '("2\n" #f))
  (end-part! p))
(test-case "it ends with the thread that asked for it"
  (define p (load! (part-folder 'tried-long '() '(provide start) '(define (start grants) (void)))))
  (define-values (in out) (make-pipe))
  (define asking (thread (lambda () (try-in-part (part-owner p) "(define n 0) (let loop () (set! n (add1 n)) (when (= n 1000) (display \"on\")) (loop))" out))))
  (check-equal? (read-string 2 in) "on")
  (kill-thread asking)
  (define (count) (read (open-input-string (car (tried p "n")))))
  (sleep 0.2)
  (define then (count))
  (sleep 0.2)
  (check-equal? (count) then)
  (end-part! p))
(test-case "one in ordinary Racket has its own language"
  (write-in "tried-full" "part.rktd" "(part 1 (id tried-full) (needs (full)))")
  (write-in "tried-full" "main.rkt" "#lang racket/base" "(provide start)" "(define its 3)" "(define (start grants) its)")
  (define p (load! (build-path dir "tried-full")))
  (check-equal? (tried p "(string->path \"a\") its (define (f) (vector-ref (vector) its))") '("#<path:a>\n3\n" #f))
  (check-regexp-match #rx"out of range" (tried-wrong p "(f)"))
  (end-part! p))
(test-case "what is no part cannot be asked"
  (check-exn #rx"is not a part" (lambda () (try-in-part (current-owner) "1" (open-output-string)))))
