#lang racket/base
;; The doors to what is outside Rackmac (docs/REDESIGN.md §3.4, docs/TRUST.md §9.3): files, the network, programs, the
;; environment, the clipboard, and the system's own way of opening things. Each takes the grant for it as its first argument.
;; Whoever has the value may use it, so a command that writes a file is handed the file, and there is no path to check.
;;
;; The work is the kernel's: it runs outside the part's guard, and Stop ends it. What it opens belongs to the grant's custodian,
;; so it is closed when the grant is taken back or its part ends.
(require racket/async-channel racket/file racket/lazy-require racket/list racket/match racket/port racket/tcp
         (only-in "awake.rkt" awake-alarm-evt) "ambient.rkt" "apart.rkt" "errors.rkt" "grant.rkt" "invoker.rkt" "permission.rkt" "places.rkt" "presentation-type.rkt" "register.rkt" "registry.rkt" "running.rkt" "whole-file.rkt")
(provide file-read file-write! file-facts file-trash! file-delete! folder-list folder-file folder-subfolder folder-make! folder-rename!
         network-connect program-run program-start program? program-next-evt program-write! program-close-input! program-stop! environment-read clipboard-text open-with-system
         file-to-read-type file-to-write-type folder-to-read-type folder-to-write-type)
(lazy-require [openssl (ssl-connect ssl-secure-client-context)])

;; What the kernel cannot do itself, since it has no window: whoever has one adds these, and only the kernel's own code may.
;;   clipboard-text   (-> (-> (or/c string? #f) any) any)   calls back once with the clipboard's text, at once or later
;;   open-url         (-> string? any)
;;   open-file        (-> path? any)                       it refuses what would run
;;   trash            (-> path? any)                       moves it to the system's trash; raises when it cannot
;;   limited-program  (-> path? (listof string?) (or/c #f megabytes) (values subprocess? input-port? output-port? input-port? (-> (or/c #t #f 'unknown))))
;;                                                         starts a program that the system ends when it takes more memory; the last tells afterwards
;;                                                         whether it was that
;;   flush-to-disk    (-> (or/c output-port? path?) any)   returns when the disk has the file's content, or the folder's names; raises when it
;;                                                         does not take the content (whole-file.rkt)
(define-registry-kind host-door
  #:key (lambda (v) (and (memq v '(clipboard-text open-url open-file trash limited-program flush-to-disk)) #t)) #:value procedure? #:access 'kernel
  #:doc "Something outside Rackmac that needs the window's program: the clipboard, opening a link or a file, the trash, a program with a limit on its memory, or having the disk keep what was written.")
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
  (door-elsewhere (file-read g)
    (request-of 'file-read g 'file)
    (permit! g)
    (define o (current-owner))
    (outside 'file-read
             (lambda ()
               (define p (grant-place g))
               (define size (file-size p))
               (when (and (held? o) (> size (quotient (limits-memory (owner-limits o)) 2)))
                 (raise-refused "file-read: ~a is too large for ~a to hold" p (owner-id o)))
               (with-means g (lambda (_keep!) (file->bytes p)))))))

;; The file is always the old one or the new one (whole-file.rkt). Finished also when the part or the grant ends meanwhile.
(define (file-write! g content)
  (door-elsewhere (file-write! g content)
    (request-of 'file-write! g 'file)
    (check-writable 'file-write! g)
    (permit! g)
    (unless (bytes? content) (raise-argument-error 'file-write! "bytes?" content))
    (outside 'file-write! (lambda () (write-whole-file! (grant-place g) content)))))

;; Its size in bytes and when it was changed, in seconds, or #f when there is no such file.
(define (file-facts g)
  (door-elsewhere (file-facts g)
    (request-of 'file-facts g 'file)
    (permit! g)
    (outside 'file-facts
             (lambda ()
               (define p (grant-place g))
               (and (file-exists? p) (hasheq 'size (file-size p) 'modified (file-or-directory-modify-seconds p)))))))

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
  (door-elsewhere (file-trash! g)
    (request-of 'file-trash! g 'file)
    (check-writable 'file-trash! g)
    (permit! g)
    (outside 'file-trash! (lambda () ((host-door 'trash) (existing-file 'file-trash! g))))
    (void)))
;; For good.
(define (file-delete! g)
  (door-elsewhere (file-delete! g)
    (request-of 'file-delete! g 'file)
    (check-writable 'file-delete! g)
    (permit! g)
    (outside 'file-delete! (lambda () (delete-file (existing-file 'file-delete! g))))))

;; What is in the folder, by name: (list (cons "notes.md" 'file) (cons "old" 'folder)).
(define (folder-list g)
  (door-elsewhere (folder-list g)
    (request-of 'folder-list g 'folder)
    (permit! g)
    (outside 'folder-list
             (lambda ()
               (define p (grant-place g))
               (for/list ([name (in-list (directory-list p))])
                 (cons (string->immutable-string (path->string name)) (if (directory-exists? (build-path p name)) 'folder 'file)))))))

;; A grant for one file, or one folder, in the folder: to use a door with, or to hand to a command that takes no more than that.
;; It need not exist yet. mode: 'read or 'read-write, no more than the folder's. It ends with the folder's.
(define ((narrower who kind) g relative [mode #f])
  (match-define (list _ _ had) (request-of who g 'folder))
  (unless (memq mode '(#f read read-write)) (raise-argument-error who "(or/c 'read 'read-write)" mode))
  (when (eq? mode 'read-write) (check-writable who g))
  ;; in a program of the part's own there is no disk to look at: Rackmac looks when it is asked to use the grant
  (define place (if (elsewhere) (string-append (path->string (path->directory-path (written-path (cadr (grant-request g))))) (checked-name who relative)) (path->string (place-in g relative who))))
  (narrow-grant g (list kind (string->immutable-string place) (or mode had))
                (or (grant-within g) (written-path (cadr (grant-request g))))))
;; Its steps are looked at by place-in in Rackmac; here only that it is a name.
(define (checked-name who relative)
  (unless (and (string? relative) (path-string? relative) (relative-path? relative)) (raise-argument-error who "the name of something in the folder" relative))
  relative)
(define folder-file (narrower 'folder-file 'file))
(define folder-subfolder (narrower 'folder-subfolder 'folder))

;; Makes the folder, and those above it, when it is not there.
(define (folder-make! g)
  (door-elsewhere (folder-make! g)
    (request-of 'folder-make! g 'folder)
    (check-writable 'folder-make! g)
    (permit! g)
    (outside 'folder-make! (lambda () (make-directory* (grant-place g))))))

;; Gives a file in the folder another name, or another place in it. A name that is taken is refused, except that capitals may be
;; changed where the disk takes both spellings for one name.
(define (folder-rename! g from to)
  (door-elsewhere (folder-rename! g from to)
    (request-of 'folder-rename! g 'folder)
    (check-writable 'folder-rename! g)
    (permit! g)
    (define-values (old new) (values (folder-file g from) (folder-file g to)))
    (outside 'folder-rename!
             (lambda ()
               (define-values (a b) (values (existing-file 'folder-rename! old) (named-place new)))
               (define same?
                 (and (file-exists? b) (string=? (string-foldcase (path->string a)) (string-foldcase (path->string b)))
                      (= (file-or-directory-identity a) (file-or-directory-identity b))))
               (when (and (not same?) (or (file-exists? b) (directory-exists? b) (link-exists? b)))
                 (raise-refused "folder-rename!: the name ~a is taken" b))
               (rename-file-or-directory a b same?)))))

;; ---- the network ---------------------------------------------------------------------------------

(define connect-seconds 30)

;; Two ports, to read from and to write to the one host and port. With TLS, unless told otherwise, the host has to prove its name.
(define (network-connect g #:tls? [tls? #t])
  (door-elsewhere (network-connect g tls?)
    (match-define (list _ host port) (request-of 'network-connect g 'network))
    (check-own-thread 'network-connect)
    (permit! g)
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
                         [else (keep!) (apply values got)])))))))

;; The library is loaded when it is first needed, by a thread that nobody ends, one at a time: a module whose loading is cut off,
;; or is done by two threads at once, stays broken (#923). What is wrong with it shows when it is used. The system's library is asked for by its name, and where
;; the system has none Racket goes on to the current folder: so meanwhile that is one where only the system writes.
(define loading (make-semaphore 1))
(define (load-tls)
  (define (load) (with-handlers ([exn:fail? void]) (parameterize ([current-directory (find-system-path 'sys-dir)]) (ssl-secure-client-context))))
  (sync (thread-dead-evt (call-in-kernel (lambda () (thread (lambda () (call-with-semaphore loading load))))))))

;; ---- programs and the environment ----------------------------------------------------------------

;; What both ways to run a program ask first. Gives the program's path.
(define (check-program who g arguments folder)
  (request-of who g 'program)
  (unless (and (list? arguments) (andmap string? arguments)) (raise-argument-error who "(listof string?)" arguments))
  (when folder (request-of who folder 'folder) (permit! folder))
  (define chosen (permit! g))
  (define path (or (grant-program g) (and chosen (written-path chosen)) (raise-refused "~a: it was not said which program ~a is" who (cadr (grant-request g)))))
  ;; Windows hands these to its shell, which reads the arguments again.
  (when (and (eq? (system-type) 'windows) (regexp-match? #rx"[.](?i:bat|cmd)$" (path->string path)))
    (raise-refused "~a: ~a is a script of the Windows shell" who path))
  path)

;; On Windows a custodian ends a program and not what that started; the program with the window can end both.
(define (ends-by-host?) (and (eq? (system-type) 'windows) (newest-entry (current-registry) 'host-door 'limited-program) #t))

;; Starts it under the current custodian, with which it ends, and what it started too. Each argument is passed on as it is: no shell reads them.
;; Gives what the door limited-program does.
(define (spawn g path arguments folder megabytes)
  (define words (map string->immutable-string arguments))
  (define-values (process out in errors limited?)
    (parameterize ([current-subprocess-custodian-mode 'kill]
                   [subprocess-group-enabled #t]
                   [current-directory (if folder (grant-place folder) (current-directory))])
      (cond [(or megabytes (ends-by-host?)) ((host-door 'limited-program) path words megabytes)]
            [else (define-values (process out in errors) (apply subprocess #f #f #f path words))
                  (values process out in errors (lambda () #f))])))
  (watch-program! (grant-holder g) path process (current-custodian))
  (values process out in errors limited?))

(define most-output (* 16 1024 1024))

;; Runs the program with these arguments. folder: a grant for the one it starts in. Gives its exit code, what it wrote, and what it wrote as
;; errors. When its time is over it is ended, and what it started.
(define (program-run g arguments #:input [input #""] #:in [folder #f] #:within-ms [ms 60000])
  (door-elsewhere (program-run g arguments input folder ms)
    (request-of 'program-run g 'program)
    (check-own-thread 'program-run)
    (define path (check-program 'program-run g arguments folder))
    (unless (bytes? input) (raise-argument-error 'program-run "bytes?" input))
    (unless (and (real? ms) (positive? ms)) (raise-argument-error 'program-run "a positive number of milliseconds" ms))
    (outside 'program-run
             (lambda ()
               (with-means g
                 (lambda (_keep!)
                   (define late (handle-evt (awake-alarm-evt ms) (lambda (_) (raise-refused "program-run: ~a was ended after ~a ms" path ms))))
                   (define stopped (handle-evt (make-custodian-box (current-custodian) #t) (lambda (_) (raise-refused "program-run: ~a was stopped" path))))
                   (define (await e) (sync e late stopped))
                   (define-values (process out in errors _limited?) (spawn g path arguments folder #f))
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
                   (await process)
                   (values (subprocess-status process) output error-output)))))))

;; Reads the port on a thread of its own. An event: up to one byte more than is allowed.
(define (collect port)
  (define answer (make-async-channel))
  (thread (lambda () (async-channel-put answer (port->bytes (make-limited-input-port port (add1 most-output) #f)))))
  answer)

;; ---- a program that keeps running ----

;; A program that a part started. news: the channel on which its thread hands out what it writes. in: its input. means: the custodian that has all of
;; it: shutting that down ends the program, whether the part, Stop, the grant or the end of the part does it. shut-down: an event, that it was.
(struct program (path news in means shut-down) #:authentic #:sealed
  #:property prop:custom-write (lambda (p port mode) (fprintf port "#<program:~a>" (program-path p))))

;; Starts the program and returns. It goes on after the call, until it ends by itself, or is ended by program-stop!, by Stop, or with the grant.
;; megabytes: how much memory it may take, as far as the system can see to it; #f: as much as any program.
(define (program-start g arguments #:in [folder #f] #:memory-mb [megabytes #f])
  (door-elsewhere (program-start g arguments folder megabytes)
    (define path (check-program 'program-start g arguments folder))
    (unless (or (not megabytes) (exact-positive-integer? megabytes)) (raise-argument-error 'program-start "(or/c #f exact-positive-integer?)" megabytes))
    (outside 'program-start
             (lambda ()
               (with-means g
                 (lambda (keep!)
                   (define-values (process out in errors limited?) (spawn g path arguments folder megabytes))
                   (define news (make-channel))
                   (thread (lambda () (tell-news process out in errors limited? news)))
                   (keep!)
                   (program path news in (current-custodian) (make-custodian-box (current-custodian) #t))))))))

(define largest-piece 65536)

;; Hands out what the program writes, piece by piece, and then its end, as often as it is asked. A piece is read only when the one before was
;; taken. So nothing is kept here of a program that writes faster than its part reads: the system has the program wait.
(define (tell-news process out in errors limited? news)
  (define (piece port)
    (define buffer (make-bytes largest-piece))
    (define n (read-bytes-avail!* buffer port))
    (if (eof-object? n) n (bytes->immutable-bytes (subbytes buffer 0 n))))
  (define (ready ports) (for/first ([p (in-list ports)] #:when (sync/timeout 0 (cdr p))) p))
  ;; ports: those that are open. What was written comes before what was written as errors when both are there. After the program's end only what is
  ;; there already is read: something that it started may hold the ports for ever.
  (let loop ([ports (list (cons 'output out) (cons 'errors errors))] [ended? #f])
    (define p (ready ports))
    (cond
      [p (define got (piece (cdr p)))
         (cond [(eof-object? got) (loop (remq p ports) ended?)]
               [else (unless (equal? got #"") (channel-put news (list (car p) got)))
                     (loop ports ended?)])]
      [ended? (void)]
      [else (apply sync process (map cdr ports))
            (loop ports (and (sync/timeout 0 process) #t))]))
  (for-each close-input-port (list out errors))
  (with-handlers ([exn:fail? void]) (close-output-port in))   ; what it did not read
  (define end (list 'ended (if (eq? #t (limited?)) 'memory (subprocess-status process))))
  (let again () (channel-put news end) (again)))

(define (check-started who p) (unless (program? p) (raise-argument-error who "program?" p)))
(define (check-running who p)
  (check-started who p)
  (when (custodian-shut-down? (program-means p)) (raise-refused "~a: ~a was ended" who (program-path p))))

;; An event: the next piece of what it writes, (list 'output bytes) or (list 'errors bytes), or (list 'ended code) once there is no more.
;; code: its exit code; 'memory when it took more than it may; #f when it was ended from here.
(define (program-next-evt p)
  (check-started 'program-next-evt p)
  (choice-evt (program-news p)
              (wrap-evt (program-shut-down p) (lambda (_) (list 'ended #f)))))

;; Returns when the program, or the system for it, has taken all of it.
(define (program-write! p content)
  (check-running 'program-write! p)
  (unless (bytes? content) (raise-argument-error 'program-write! "bytes?" content))
  (check-own-thread 'program-write!)
  (outside 'program-write!
           (lambda ()
             (with-handlers ([exn:fail? (lambda (_) (raise-refused "program-write!: ~a takes no more input" (program-path p)))])
               (write-bytes content (program-in p))
               (flush-output (program-in p)))
             (void))))
;; Tells the program that no more is coming.
(define (program-close-input! p)
  (check-running 'program-close-input! p)
  (outside 'program-close-input! (lambda () (close-output-port (program-in p)))))

;; Ends it, and what it started. Does nothing when it has ended.
(define (program-stop! p)
  (check-started 'program-stop! p)
  (outside 'program-stop! (lambda () (custodian-shutdown-all (program-means p)))))

;; The variable's value, or #f.
(define (environment-read g)
  (door-elsewhere (environment-read g)
    (define name (cadr (request-of 'environment-read g 'environment)))
    (permit! g)
    (outside 'environment-read (lambda () (getenv name)))))

;; ---- the clipboard and other programs ------------------------------------------------------------

(define clipboard-seconds 5)

;; The clipboard's text, or #f when it has none. The program that copied it may have to be asked.
(define (clipboard-text g)
  (door-elsewhere (clipboard-text g)
    (request-of 'clipboard-text g 'clipboard-read)
    (check-own-thread 'clipboard-text)
    (permit! g)
    (outside 'clipboard-text
             (lambda ()
               (define answer (make-async-channel))
               ((host-door 'clipboard-text) (lambda (text) (async-channel-put answer (list text))))
               (define got (sync/timeout clipboard-seconds answer))
               (unless got (raise-refused "clipboard-text: the clipboard did not answer in ~a seconds" clipboard-seconds))
               (car got)))))

;; what: a link to the web or a mail address, as a string, or a grant for a file. Never a path: a link to a file is refused.
(define (open-with-system g what)
  (door-elsewhere (open-with-system g what)
    (request-of 'open-with-system g 'open-with-system)
    (permit! g)
    (cond
      [(grant? what)
       (request-of 'open-with-system what 'file)
       (outside 'open-with-system (lambda () ((host-door 'open-file) (grant-place what))))]
      [else
       (define url (and (string? what) (string->immutable-string what)))
       (unless (and url (regexp-match? #px"^(?i:https?://|mailto:)[^\u0000-\u0020\u007f\"<>]+$" url))
         (raise-argument-error 'open-with-system "an http, https or mailto link, or a grant for a file" what))
       (outside 'open-with-system (lambda () ((host-door 'open-url) url)))])
    (void)))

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
