#lang racket/base
;; The doors to what is outside Rackmac (docs/REDESIGN.md §3.4, docs/TRUST.md §9.3): files, the network, programs, the
;; environment, the clipboard, and the system's own way of opening things. Each takes the grant for it as its first argument.
;; Whoever has the value may use it, so a command that writes a file is handed the file, and there is no path to check.
;;
;; The work is the kernel's: it runs outside the part's guard, and Stop ends it. What it opens belongs to the grant's custodian,
;; so it is closed when the grant is taken back or its part ends.
(require racket/async-channel racket/file racket/lazy-require racket/list racket/match racket/port racket/tcp
         (only-in "awake.rkt" awake-alarm-evt) "ambient.rkt" "errors.rkt" "grant.rkt" "invoker.rkt" "places.rkt" "presentation-type.rkt" "register.rkt" "registry.rkt" "whole-file.rkt")
(provide file-read file-write! file-facts file-trash! file-delete! folder-list folder-file folder-subfolder folder-make! folder-rename!
         network-connect program-run environment-read clipboard-text open-with-system
         file-to-read-type file-to-write-type folder-to-read-type folder-to-write-type)
(lazy-require [openssl (ssl-connect ssl-secure-client-context)])

;; What the kernel cannot do itself, since it has no window: whoever has one adds these, and only the kernel's own code may.
;;   clipboard-text   (-> (-> (or/c string? #f) any) any)   calls back once with the clipboard's text, at once or later
;;   open-url         (-> string? any)
;;   open-file        (-> path? any)                       it refuses what would run
;;   trash            (-> path? any)                       moves it to the system's trash; raises when it cannot
;;   flush-to-disk    (-> (or/c output-port? path?) any)   returns when the disk has the file's content, or the folder's names; raises when it
;;                                                         does not take the content (whole-file.rkt)
(define-registry-kind host-door
  #:key (lambda (v) (and (memq v '(clipboard-text open-url open-file trash flush-to-disk)) #t)) #:value procedure? #:access 'kernel
  #:doc "Something outside Rackmac that needs the window's program: the clipboard, opening a link or a file, the trash, or having the disk keep what was written.")
(define (host-door name)
  (define e (newest-entry (current-registry) 'host-door name))
  (if e (entry-value e) (raise-refused "~a: there is no window to do it" name)))

;; ---- what every door does ------------------------------------------------------------------------

;; The grant's request, when the grant is of one of the kinds and still good.
(define (request-of who g . kinds)
  (unless (and (grant? g) (memq (car (grant-request g)) kinds))
    (raise-argument-error who (format "a grant for ~a" (apply string-append (add-between (map symbol->string kinds) " or "))) g))
  (unless (grant-live? g) (raise-refused "~a: the grant ~s was taken back, or its part has ended" who (grant-request g)))
  (grant-request g))
(define (check-writable who g)
  (unless (eq? (caddr (grant-request g)) 'read-write) (raise-refused "~a: ~s is for reading only" who (grant-request g))))

(define (outside who thunk) (call-as-owner kernel-owner thunk #:subject who))

;; Nobody may wait for what can take long: so a part does it on a thread of its own, and asks for a command when it is done.
(define (check-own-thread who)
  (when (and (held? (current-owner)) (visit-now))
    (raise-refused "~a may take long: use it in start-work, and ask-for-command when it is done" who)))

;; Runs proc with a custodian for what it opens, below the grant's, and shuts that down when proc has returned or its thread was
;; killed, which runs no clean-up. Not when proc called the thunk it is given: then the grant's custodian goes on owning it.
(define (with-means g proc)
  (define means (make-custodian (grant-custodian g)))
  (define here (current-thread))
  (define kept (make-semaphore))
  (define done (make-semaphore))
  (define (finish) (unless (sync/timeout 0 (semaphore-peek-evt kept)) (custodian-shutdown-all means)))
  (call-in-kernel (lambda () (thread (lambda () (sync done (thread-dead-evt here)) (finish)))))
  (dynamic-wind
   void
   (lambda () (parameterize ([current-custodian means]) (proc (lambda () (semaphore-post kept)))))
   (lambda () (finish) (semaphore-post done))))

;; ---- files and folders ---------------------------------------------------------------------------

;; The bytes of the file. One larger than half of what the part may hold is refused before it is read.
(define (file-read g)
  (request-of 'file-read g 'file)
  (define o (current-owner))
  (outside 'file-read
           (lambda ()
             (define p (grant-place g))
             (define size (file-size p))
             (when (and (held? o) (> size (quotient (limits-memory (owner-limits o)) 2)))
               (raise-refused "file-read: ~a is too large for ~a to hold" p (owner-id o)))
             (with-means g (lambda (_keep!) (file->bytes p))))))

;; The file is always the old one or the new one (whole-file.rkt). Finished also when the part or the grant ends meanwhile.
(define (file-write! g content)
  (request-of 'file-write! g 'file)
  (check-writable 'file-write! g)
  (unless (bytes? content) (raise-argument-error 'file-write! "bytes?" content))
  (outside 'file-write! (lambda () (write-whole-file! (grant-place g) content))))

;; Its size in bytes and when it was changed, in seconds, or #f when there is no such file.
(define (file-facts g)
  (request-of 'file-facts g 'file)
  (outside 'file-facts
           (lambda ()
             (define p (grant-place g))
             (and (file-exists? p) (hasheq 'size (file-size p) 'modified (file-or-directory-modify-seconds p))))))

;; The file itself where the grant is for a link: the door has to do with the name in the folder, and not with where that leads. Both
;; have to be in what was given.
(define (named-place g)
  (grant-place g)
  (define-values (base name _dir?) (split-path (written-path (cadr (grant-request g)))))
  (build-path (real-place base) name))
(define (existing-file who g)
  (define p (named-place g))
  (unless (file-exists? p) (raise-refused "~a: there is no file ~a" who p))
  p)

;; Moves the file to the system's trash, where the person can take it back. Raises when the system has none for it.
(define (file-trash! g)
  (request-of 'file-trash! g 'file)
  (check-writable 'file-trash! g)
  (outside 'file-trash! (lambda () ((host-door 'trash) (existing-file 'file-trash! g))))
  (void))
;; For good.
(define (file-delete! g)
  (request-of 'file-delete! g 'file)
  (check-writable 'file-delete! g)
  (outside 'file-delete! (lambda () (delete-file (existing-file 'file-delete! g)))))

;; What is in the folder, by name: (list (cons "notes.md" 'file) (cons "old" 'folder)).
(define (folder-list g)
  (request-of 'folder-list g 'folder)
  (outside 'folder-list
           (lambda ()
             (define p (grant-place g))
             (for/list ([name (in-list (directory-list p))])
               (cons (string->immutable-string (path->string name)) (if (directory-exists? (build-path p name)) 'folder 'file))))))

;; A grant for one file, or one folder, in the folder: to use a door with, or to hand to a command that takes no more than that.
;; It need not exist yet. mode: 'read or 'read-write, no more than the folder's. It ends with the folder's.
(define ((narrower who kind) g relative [mode #f])
  (match-define (list _ _ had) (request-of who g 'folder))
  (unless (memq mode '(#f read read-write)) (raise-argument-error who "(or/c 'read 'read-write)" mode))
  (when (eq? mode 'read-write) (check-writable who g))
  (narrow-grant g (list kind (string->immutable-string (path->string (place-in g relative who))) (or mode had))
                (or (grant-within g) (written-path (cadr (grant-request g))))))
(define folder-file (narrower 'folder-file 'file))
(define folder-subfolder (narrower 'folder-subfolder 'folder))

;; Makes the folder, and those above it, when it is not there.
(define (folder-make! g)
  (request-of 'folder-make! g 'folder)
  (check-writable 'folder-make! g)
  (outside 'folder-make! (lambda () (make-directory* (grant-place g)))))

;; Gives a file in the folder another name, or another place in it. A name that is taken is refused, except that capitals may be
;; changed where the disk takes both spellings for one name.
(define (folder-rename! g from to)
  (request-of 'folder-rename! g 'folder)
  (check-writable 'folder-rename! g)
  (define-values (old new) (values (folder-file g from) (folder-file g to)))
  (outside 'folder-rename!
           (lambda ()
             (define-values (a b) (values (existing-file 'folder-rename! old) (named-place new)))
             (define same?
               (and (file-exists? b) (string=? (string-foldcase (path->string a)) (string-foldcase (path->string b)))
                    (= (file-or-directory-identity a) (file-or-directory-identity b))))
             (when (and (not same?) (or (file-exists? b) (directory-exists? b) (link-exists? b)))
               (raise-refused "folder-rename!: the name ~a is taken" b))
             (rename-file-or-directory a b same?))))

;; ---- the network ---------------------------------------------------------------------------------

(define connect-seconds 30)

;; Two ports, to read from and to write to the one host and port. With TLS, unless told otherwise, the host has to prove its name.
(define (network-connect g #:tls? [tls? #t])
  (match-define (list _ host port) (request-of 'network-connect g 'network))
  (check-own-thread 'network-connect)
  (define (connect)
    (if tls? (ssl-connect host port (ssl-secure-client-context)) (tcp-connect host port)))
  (outside 'network-connect
           (lambda ()
             (when tls? (load-tls))
             (with-means g
               (lambda (keep!)
                 (define answer (make-async-channel))
                 (thread (lambda ()
                           (async-channel-put answer (with-handlers ([exn:fail? values]) (call-with-values connect list)))))
                 (define got (sync answer (wrap-evt (awake-alarm-evt (* 1000 connect-seconds)) (lambda (_) #f))))
                 (cond [(not got) (raise-refused "network-connect: ~a did not answer in ~a seconds" host connect-seconds)]
                       [(exn? got) (raise got)]
                       [else (keep!) (apply values got)]))))))

;; The library is loaded when it is first needed, by a thread that nobody ends, one at a time: a module whose loading is cut off,
;; or is done by two threads at once, stays broken (#923). What is wrong with it shows when it is used.
(define loading (make-semaphore 1))
(define (load-tls)
  (define (load) (with-handlers ([exn:fail? void]) (ssl-secure-client-context)))
  (sync (thread-dead-evt (call-in-kernel (lambda () (thread (lambda () (call-with-semaphore loading load))))))))

;; ---- programs and the environment ----------------------------------------------------------------

(define most-output (* 16 1024 1024))

;; Runs the program with these arguments, each passed on as it is: no shell reads them. folder: a grant for the one it starts
;; in. Gives its exit code, what it wrote, and what it wrote as errors. When its time is over it is ended, and what it started.
(define (program-run g arguments #:input [input #""] #:in [folder #f] #:within-ms [ms 60000])
  (define path (written-path (cadr (request-of 'program-run g 'program))))
  (unless (and (list? arguments) (andmap string? arguments)) (raise-argument-error 'program-run "(listof string?)" arguments))
  (unless (bytes? input) (raise-argument-error 'program-run "bytes?" input))
  (unless (and (real? ms) (positive? ms)) (raise-argument-error 'program-run "a positive number of milliseconds" ms))
  (when folder (request-of 'program-run folder 'folder))
  (check-own-thread 'program-run)
  ;; Windows hands these to its shell, which reads the arguments again.
  (when (and (eq? (system-type) 'windows) (regexp-match? #rx"[.](?i:bat|cmd)$" (path->string path)))
    (raise-refused "program-run: ~a is a script of the Windows shell" path))
  (outside 'program-run
           (lambda ()
             (with-means g
               (lambda (_keep!)
                 (define late (awake-alarm-evt ms))
                 (define (await e)
                   (sync e (handle-evt late (lambda (_) (raise-refused "program-run: ~a was ended after ~a ms" path ms)))))
                 (define-values (program out in errors)
                   (parameterize ([current-subprocess-custodian-mode 'kill]
                                  [subprocess-group-enabled #t]
                                  [current-directory (if folder (grant-place folder) (current-directory))])
                     (apply subprocess #f #f #f path (map string->immutable-string arguments))))
                 (thread (lambda ()
                           (with-handlers ([exn:fail? void])   ; it need not read it all
                             (write-bytes input in))
                           (close-output-port in)))
                 (define-values (written wrong) (values (collect out) (collect errors)))
                 (define (whole c)
                   (define content (await c))
                   (when (> (bytes-length content) most-output)
                     (raise-refused "program-run: ~a wrote more than ~a bytes" path most-output))
                   content)
                 (define output (whole written))
                 (define error-output (whole wrong))
                 (await program)
                 (values (subprocess-status program) output error-output))))))

;; Reads the port on a thread of its own. An event: up to one byte more than is allowed.
(define (collect port)
  (define answer (make-async-channel))
  (thread (lambda () (async-channel-put answer (port->bytes (make-limited-input-port port (add1 most-output) #f)))))
  answer)

;; The variable's value, or #f.
(define (environment-read g)
  (define name (cadr (request-of 'environment-read g 'environment)))
  (outside 'environment-read (lambda () (getenv name))))

;; ---- the clipboard and other programs ------------------------------------------------------------

(define clipboard-seconds 5)

;; The clipboard's text, or #f when it has none. The program that copied it may have to be asked.
(define (clipboard-text g)
  (request-of 'clipboard-text g 'clipboard-read)
  (check-own-thread 'clipboard-text)
  (outside 'clipboard-text
           (lambda ()
             (define answer (make-async-channel))
             ((host-door 'clipboard-text) (lambda (text) (async-channel-put answer (list text))))
             (define got (sync/timeout clipboard-seconds answer))
             (unless got (raise-refused "clipboard-text: the clipboard did not answer in ~a seconds" clipboard-seconds))
             (car got))))

;; what: a link to the web or a mail address, as a string, or a grant for a file. Never a path: a link to a file is refused.
(define (open-with-system g what)
  (request-of 'open-with-system g 'open-with-system)
  (cond
    [(grant? what)
     (request-of 'open-with-system what 'file)
     (outside 'open-with-system (lambda () ((host-door 'open-file) (grant-place what))))]
    [else
     (define url (and (string? what) (string->immutable-string what)))
     (unless (and url (regexp-match? #px"^(?i:https?://|mailto:)[^\u0000-\u0020\u007f\"<>]+$" url))
       (raise-argument-error 'open-with-system "an http, https or mailto link, or a grant for a file" what))
     (outside 'open-with-system (lambda () ((host-door 'open-url) url)))])
  (void))

;; ---- as arguments of a command -------------------------------------------------------------------

;; A command that takes a file declares one of these. Whoever fills the argument in, such as a dialog, makes the grant.
(define ((grant-for? kind modes) v)
  (and (grant? v) (grant-live? v) (eq? (car (grant-request v)) kind) (memq (caddr (grant-request v)) modes) #t))
(define-presentation-type file-to-read #:contract (grant-for? 'file '(read read-write)) #:parent #f #:noun "file"
  #:doc "A file that the command may read: a grant.")
(define-presentation-type file-to-write #:contract (grant-for? 'file '(read-write)) #:parent 'file-to-read #:noun "file to write"
  #:doc "A file that the command may write: a grant.")
(define-presentation-type folder-to-read #:contract (grant-for? 'folder '(read read-write)) #:parent #f #:noun "folder"
  #:doc "A folder that the command may read: a grant.")
(define-presentation-type folder-to-write #:contract (grant-for? 'folder '(read-write)) #:parent 'folder-to-read #:noun "folder to write in"
  #:doc "A folder that the command may write in: a grant.")
