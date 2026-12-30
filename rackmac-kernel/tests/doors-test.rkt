#lang racket/base
;; What a part may reach outside Rackmac (private/doors.rkt, private/places.rkt, rackmac #946): each door with its grant and without,
;; that nothing leads out of a folder, and what no part is ever given. The kernel has a home of this test's own here.
(require "../../rally/rally-tests/temp.rkt" rackcheck rackunit racket/file racket/list racket/path racket/port racket/string racket/tcp openssl (only-in compiler/find-exe find-exe)
         "../main.rkt" (except-in "../private/doors.rkt" file-to-read-type file-to-write-type folder-to-read-type folder-to-write-type)
         (only-in "../private/ambient.rkt" owner-grants)
         (only-in "../private/compartment.rkt" call-in-compartment compartment-owner make-compartment start-work)
         (prefix-in kernel: (only-in "../private/grant.rkt" revoke-grant!)) (only-in "../private/grant.rkt" grant-program)
         (only-in "../private/register.rkt" add-owner!) (only-in "../private/space.rkt" make-space))

;; ---- a home, a person's folder and parts ----------------------------------------------------------

;; Without links, since a path that is a grant's is compared as it is written.
(define top (normalize-path (make-temporary-directory "doors-~a")))
(define (at . steps) (apply build-path top steps))
(define (text p) (path->string p))
(define (put! p content) (make-parent-directory* p) (call-with-output-file p #:exists 'truncate (lambda (out) (write-bytes content out))) p)
(for ([secret '("kernel/kernel.rktd" "shipped/part/main.rkt" "kept/form.zo" "settings/settings.rktd" "work/Recovery/copy.txt")])
  (put! (at secret) #"secret"))
(set-kernel-home! #:file (at "kernel" "kernel.rktd") #:shipped (at "shipped") #:kept-in (at "kept") #:never (list (at "settings") (at "work")))
(define notes (at "notes"))
(define note (put! (build-path notes "note.txt") #"a note"))
(void (put! (build-path notes "old" "older.txt") #"an older note"))
(define outside (put! (at "outside.txt") #"not given"))

;; Racket alone, without the part language.
(define (bare-space) (make-space (make-base-empty-namespace) (hasheq)))
(define long-limits (limits (* 64 1024 1024) 60000 60000 60000))   ; nothing here is about time
;; Runs use as a part that was given these requests, and gives what it gave. use is given what gives the grant for a request.
(define (as-part requests use #:then [then void])
  (define c (make-compartment 'tester #f (bare-space) long-limits #:asked requests #:approved requests))
  (define o (compartment-owner c))
  (define (grant-for q) (hash-ref (owner-grants o) q))
  (add-owner! o)
  (dynamic-wind
   void
   (lambda () (begin0 (call-in-compartment c (lambda () (use grant-for)) #:deadline-ms 60000 #:subject 'test) (then o)))
   (lambda () (unload-owner! o))))
(define-syntax-rule (refused rx body ...) (check-exn rx (lambda () body ...)))
(define-syntax-rule (test-on-unix name body ...) (unless (eq? (system-type) 'windows) (test-case name body ...)))
(define (file-request p mode) (list 'file (text p) mode))
(define (folder-request p mode) (list 'folder (text p) mode))
;; With the one grant, as the one thing the part does.
(define (with-grant q use) (as-part (list q) (lambda (grant-for) (use (grant-for q)))))
;; On a thread of the part's: what use gave, or the message of what it raised.
(define (in-work use)
  (define answer (box #f))
  (sync (start-work (lambda () (set-box! answer (with-handlers ([exn:fail? exn-message]) (use))))))
  (unbox answer))

;; What another program or the person does while a part runs: outside the part's guard.
(define errands (make-channel))
(define (call-as-the-person thunk)
  (define done (make-semaphore))
  (channel-put errands (cons thunk done))
  (semaphore-wait done))
(void (thread (lambda () (let loop () (define e (channel-get errands)) ((car e)) (semaphore-post (cdr e)) (loop)))))

;; ---- files ----------------------------------------------------------------------------------------

(test-case "a part reads the file it was given"
  (check-equal? (with-grant (file-request note 'read) file-read) #"a note")
  (check-equal? (with-grant (file-request note 'read) (lambda (g) (hash-ref (file-facts g) 'size))) 6)
  (check-false (with-grant (file-request (at "not-there.txt") 'read) file-facts)))

(test-case "a part writes a file only when it was given it for writing"
  (define p (put! (at "written.txt") #"old"))
  (refused #rx"for reading only" (with-grant (file-request p 'read) (lambda (g) (file-write! g #"new"))))
  (check-equal? (file->bytes p) #"old")
  (with-grant (file-request p 'read-write) (lambda (g) (file-write! g #"new")))
  (check-equal? (file->bytes p) #"new"))

(test-case "what was asked for and not approved is not given"
  (define q (file-request note 'read))
  (define c (make-compartment 'hopeful #f (bare-space) long-limits #:asked (list q) #:approved '()))
  (check-false (hash-ref (owner-grants (compartment-owner c)) q #f)))

(test-case "a file too large for the part's memory is refused before it is read"
  (define p (put! (at "large.bin") #""))
  (call-with-output-file p #:exists 'update (lambda (out) (file-truncate out (* 33 1024 1024))))
  (refused #rx"is too large for tester to hold" (with-grant (file-request p 'read) (lambda (g) (bytes-length (file-read g)))))
  (delete-file p))

;; ---- every door -----------------------------------------------------------------------------------

;; name, a request that opens it, and what a part does with the grant
(define doors
  (list (list 'file-read (file-request note 'read) file-read)
        (list 'file-write! (file-request (at "scratch.txt") 'read-write) (lambda (g) (file-write! g #"x")))
        (list 'file-facts (file-request note 'read) file-facts)
        (list 'file-trash! (file-request (at "scratch.txt") 'read-write) file-trash!)
        (list 'file-delete! (file-request (at "scratch.txt") 'read-write) file-delete!)
        (list 'folder-rename! (folder-request notes 'read-write) (lambda (g) (folder-rename! g "note.txt" "taken.txt")))
        (list 'folder-list (folder-request notes 'read) folder-list)
        (list 'folder-file (folder-request notes 'read) (lambda (g) (folder-file g "note.txt")))
        (list 'folder-subfolder (folder-request notes 'read) (lambda (g) (folder-subfolder g "old")))
        (list 'folder-make! (folder-request (at "made") 'read-write) folder-make!)
        (list 'network-connect '(network "127.0.0.1" 9) network-connect)
        (list 'program-run (list 'program (text (at "program"))) (lambda (g) (program-run g '())))
        (list 'program-start (list 'program (text (at "program"))) (lambda (g) (program-start g '())))
        (list 'environment-read '(environment "HOME") environment-read)
        (list 'clipboard-text '(clipboard-read) clipboard-text)
        (list 'open-with-system '(open-with-system) (lambda (g) (open-with-system g "https://example.com/")))))
(for ([door (in-list doors)])
  (define-values (name request use) (apply values door))
  (test-case (format "~a does nothing without its grant" name)
    (for ([other (list request (text note) #f)])     ; the request itself, a path, and nothing are no grants
      (refused #rx"a grant for" (as-part '() (lambda (_grant-for) (use other)))))
    ;; and neither is a grant for something else
    (define another (if (eq? name 'environment-read) '(clipboard-read) '(environment "PATH")))
    (refused #rx"a grant for" (with-grant another use)))
  (test-case (format "~a does nothing with a grant that was taken back, or whose part has ended" name)
    (refused #rx"was taken back, or its part has ended"
             (with-grant request (lambda (g) (call-as-the-person (lambda () (kernel:revoke-grant! g))) (use g))))
    (define kept #f)
    (with-grant request (lambda (g) (set! kept g) (void)))
    (refused #rx"was taken back, or its part has ended" (as-part '() (lambda (_grant-for) (use kept))))))
(check-false (file-exists? (at "scratch.txt")))
(check-false (directory-exists? (at "made")))

;; ---- folders --------------------------------------------------------------------------------------

(test-case "a part sees and reads what is in the folder it was given"
  (define-values (names content older)
    (with-grant (folder-request notes 'read)
      (lambda (g) (values (folder-list g) (file-read (folder-file g "note.txt")) (file-read (folder-file (folder-subfolder g "old") "older.txt"))))))
  (check-equal? (sort names string<? #:key car) '(("note.txt" . file) ("old" . folder)))
  (check-equal? (list content older) '(#"a note" #"an older note")))

(test-case "a part writes in a folder only when it was given it for writing"
  (define folder (at "drafts"))
  (define q (folder-request folder 'read-write))
  (with-grant q (lambda (g) (folder-make! g) (file-write! (folder-file g "one.txt") #"1") (folder-make! (folder-subfolder g "more"))))
  (check-equal? (map text (directory-list folder)) '("more" "one.txt"))
  (define read-only (folder-request folder 'read))
  (refused #rx"for reading only" (with-grant read-only (lambda (g) (file-write! (folder-file g "one.txt") #"2"))))
  (refused #rx"for reading only" (with-grant read-only (lambda (g) (folder-file g "one.txt" 'read-write) (void))))
  (refused #rx"for reading only" (with-grant read-only (lambda (g) (folder-make! (folder-subfolder g "yet more")))))
  (refused #rx"for reading only" (with-grant q (lambda (g) (file-write! (folder-file g "one.txt" 'read) #"2"))))
  (check-equal? (file->bytes (build-path folder "one.txt")) #"1"))

(test-case "a name of a file is taken however its slashes are written"
  (check-equal? (with-grant (folder-request notes 'read) (lambda (g) (file-read (folder-file g "old//older.txt")))) #"an older note")
  (check-equal? (with-grant (folder-request notes 'read) (lambda (g) (length (folder-list (folder-subfolder g "old/"))))) 1))

(define (reads-outside? folder name)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (equal? (with-grant (folder-request folder 'read) (lambda (g) (file-read (folder-file g name)))) (file->bytes outside))))
(test-case "no name leads out of the folder"
  (for ([name (list ".." "../outside.txt" "old/../../outside.txt" "./note.txt" "" "." (text outside) "/" "a\0b")])
    (refused #rx"the name of something in the folder" (with-grant (folder-request notes 'read) (lambda (g) (folder-file g name) (void)))))
  ;; a string that is changed after it was looked at is another's trouble, not a way out
  (refused #rx"the name of something in the folder" (with-grant (folder-request notes 'read) (lambda (g) (folder-file g 'note.txt) (void)))))

(test-on-unix "no link leads out of the folder, also one that is made after the grant"
  (define folder (at "linked"))
  (void (put! (build-path folder "own.txt") #"own"))
  (define (link! name to) (make-file-or-directory-link to (build-path folder name)))
  (link! "out.txt" outside)
  (link! "out" top)
  (link! "own-link.txt" "own.txt")
  (define q (folder-request folder 'read-write))
  (refused #rx"leads out of" (with-grant q (lambda (g) (file-read (folder-file g "out.txt")))))
  (refused #rx"leads out of" (with-grant q (lambda (g) (file-read (folder-file g "out/outside.txt")))))
  (refused #rx"leads out of" (with-grant q (lambda (g) (file-write! (folder-file g "out.txt") #"mine now"))))
  (refused #rx"leads out of" (with-grant q (lambda (g) (folder-list (folder-subfolder g "out")))))
  (refused #rx"leads out of" (with-grant q (lambda (g) (folder-make! (folder-subfolder g "out/new")))))
  (refused #rx"leads out of"
           (with-grant q (lambda (g)
                           (define later (folder-file g "later.txt"))
                           (call-as-the-person (lambda () (link! "later.txt" outside)))
                           (file-read later))))
  (check-equal? (with-grant q (lambda (g) (file-read (folder-file g "own-link.txt")))) #"own" "a link inside the folder is fine")
  (check-equal? (file->bytes outside) #"not given")
  (check-false (directory-exists? (at "new"))))

(test-case "a part renames and deletes files in a folder that it may write in, and takes no name that is taken"
  (define folder (at "moving"))
  (define (names) (map text (directory-list folder)))
  (for ([name '("one.txt" "two.txt")]) (put! (build-path folder name) (string->bytes/utf-8 name)))
  (define q (folder-request folder 'read-write))
  (with-grant q (lambda (g) (folder-rename! g "one.txt" "three.txt")))
  (check-equal? (names) '("three.txt" "two.txt"))
  (refused #rx"is taken" (with-grant q (lambda (g) (folder-rename! g "three.txt" "two.txt"))))
  (refused #rx"there is no file" (with-grant q (lambda (g) (folder-rename! g "one.txt" "four.txt"))))
  (refused #rx"for reading only" (with-grant (folder-request folder 'read) (lambda (g) (folder-rename! g "two.txt" "four.txt"))))
  (refused #rx"the name of something in the folder" (with-grant q (lambda (g) (folder-rename! g "two.txt" "../four.txt"))))
  (with-grant q (lambda (g) (folder-rename! g "two.txt" "TWO.txt")))
  (check-equal? (names) (sort '("three.txt" "TWO.txt") string<?))
  (refused #rx"for reading only" (with-grant q (lambda (g) (file-delete! (folder-file g "three.txt" 'read)))))
  (with-grant q (lambda (g) (file-delete! (folder-file g "three.txt"))))
  (check-equal? (names) '("TWO.txt")))
(test-on-unix "a link that leads out of the folder is neither renamed nor deleted, and of one inside only the link goes"
  (define folder (at "moving-links"))
  (void (put! (build-path folder "own.txt") #"own"))
  (make-file-or-directory-link outside (build-path folder "out.txt"))
  (make-file-or-directory-link "own.txt" (build-path folder "link.txt"))
  (define q (folder-request folder 'read-write))
  (refused #rx"leads out of" (with-grant q (lambda (g) (folder-rename! g "out.txt" "in.txt"))))
  (refused #rx"leads out of" (with-grant q (lambda (g) (file-delete! (folder-file g "out.txt")))))
  (with-grant q (lambda (g) (file-delete! (folder-file g "link.txt"))))
  (check-false (link-exists? (build-path folder "link.txt")))
  (check-equal? (file->bytes (build-path folder "own.txt")) #"own"))

(define (sublist? start whole) (and (<= (length start) (length whole)) (equal? start (take whole (length start)))))
;; Without the \\?\ that Windows needs before a path with an unusual name.
(define (plain path) (regexp-replace #rx"^[\\][\\][?][\\]([a-zA-Z]:)" path "\\1"))
(test-case "whatever the name, a file in the folder or nothing"
  (define gen:name
    (gen:map (gen:list (gen:one-of '(".." "." "/" "//" "\\" "~" "~/" "old" "note.txt" "outside.txt" "OLD" " " "\0" "é" "..." "%2e%2e")) #:max-length 7)
             (lambda (steps) (apply string-append steps))))
  (check-property
   (make-config #:tests 300)
   (property ([name gen:name])
     (define got
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (with-grant (folder-request notes 'read) (lambda (g) (second (grant-request (folder-file g name)))))))
     (check-false (reads-outside? notes name))
     (when got (check-true (sublist? (explode-path notes) (explode-path (simplify-path (plain got)))) got)))))

;; ---- what no part is given --------------------------------------------------------------------------

(define (without-slash p) (apply build-path (explode-path p)))
(define (case-sensitive-here?) (not (file-exists? (string-upcase (text note)))))
(define never
  (list* (at "kernel" "kernel.rktd") (at "shipped" "part" "main.rkt") (at "kept" "form.zo") (at "settings" "settings.rktd") (at "work" "Recovery" "copy.txt")
         (map simple-form-path (list (collection-file-path "base.rkt" "racket") (collection-file-path "main.rkt" "openssl")))))
(define kernel-folder (simple-form-path (build-path (path-only (variable-reference->module-source (#%variable-reference))) 'up)))
(for ([p (in-list (cons (build-path kernel-folder "main.rkt") never))])
  (test-case (format "~a is given to no part, whatever was approved" (file-name-from-path p))
    (check-true (file-exists? p) (text p))
    (define-values (folder name _dir?) (split-path p))
    (refused #rx"is Rackmac's own" (with-grant (file-request p 'read) file-read))
    (when (sublist? (explode-path top) (explode-path p))      ; were it not refused, it would be Racket itself that is written over
      (refused #rx"is Rackmac's own" (with-grant (file-request p 'read-write) (lambda (g) (file-write! g #"mine")))))
    (refused #rx"is Rackmac's own" (with-grant (folder-request (without-slash folder) 'read) folder-list))
    ;; from a folder that has it, and as another spelling of the name
    (refused #rx"is Rackmac's own" (with-grant (folder-request (without-slash folder) 'read-write) (lambda (g) (file-read (folder-file g (text name))))))
    (unless (case-sensitive-here?)
      (refused #rx"is Rackmac's own" (with-grant (file-request (string->path (string-upcase (text p))) 'read) file-read)))))
(test-case "a folder above Rackmac's own does not open it"
  (refused #rx"is Rackmac's own" (with-grant (folder-request top 'read) (lambda (g) (file-read (folder-file g "kernel/kernel.rktd")))))
  (refused #rx"is Rackmac's own" (with-grant (folder-request top 'read) (lambda (g) (folder-list (folder-subfolder g "settings"))))))
(test-on-unix "a link to Rackmac's own does not open it"
  (define link (at "innocent.txt"))
  (make-file-or-directory-link (at "kernel" "kernel.rktd") link)
  (refused #rx"is Rackmac's own" (with-grant (file-request link 'read) file-read)))
(test-case "a new file among Rackmac's own is not made"
  (refused #rx"is Rackmac's own" (with-grant (file-request (at "kernel" "new.rktd") 'read-write) (lambda (g) (file-write! g #"mine"))))
  (check-equal? (map text (directory-list (at "kernel"))) '("kernel.rktd")))

;; ---- the network ------------------------------------------------------------------------------------

;; A server on this computer that says each line back in capitals. Gives its port, and an event: a connection was closed.
(define (start-server!)
  (define listener (tcp-listen 0 4 #t "127.0.0.1"))
  (define-values (_here port _there _other) (tcp-addresses listener #t))
  (define closed (make-semaphore))
  (void
   (thread
    (lambda ()
      (let accept ()
        (define-values (in out) (tcp-accept listener))
        (thread (lambda ()
                  (with-handlers ([exn:fail? void])
                    (for ([line (in-lines in)]) (write-string (string-append (string-upcase line) "\n") out) (flush-output out)))
                  (close-output-port out)
                  (semaphore-post closed)))
        (accept)))))
  (values port closed))
(define-values (port closed) (start-server!))
(define server (list 'network "127.0.0.1" port))
(define (ask in out) (write-string "hello\n" out) (flush-output out) (read-line in))

(test-case "a part talks to the host and port it was given, on a thread of its own"
  (check-equal? (with-grant server (lambda (g) (in-work (lambda () (define-values (in out) (network-connect g #:tls? #f)) (ask in out))))) "HELLO")
  (check-not-false (sync/timeout 60 closed) "and the connection is closed when the part ends"))

(test-case "a connection is closed when its grant is taken back"
  (check-equal?
   (with-grant server
     (lambda (g)
       (in-work (lambda ()
                  (define-values (in out) (network-connect g #:tls? #f))
                  (define before (ask in out))
                  (call-as-the-person (lambda () (kernel:revoke-grant! g)))
                  (list before (with-handlers ([exn:fail? (lambda (_) 'closed)]) (ask in out)))))))
   '("HELLO" closed))
  (check-not-false (sync/timeout 60 closed)))

(test-case "a host that does not prove its name is refused"
  (define listener (ssl-listen 0 4 #t "127.0.0.1"))
  (ssl-load-certificate-chain! listener (collection-file-path "test.pem" "openssl"))
  (ssl-load-private-key! listener (collection-file-path "test.pem" "openssl"))
  (define-values (_here secure-port _there _other) (ssl-addresses listener #t))
  (define serving (thread (lambda () (let loop () (with-handlers ([exn:fail? void]) (ssl-accept listener)) (loop)))))
  (define said (with-grant (list 'network "127.0.0.1" secure-port) (lambda (g) (in-work (lambda () (network-connect g) 'connected)))))
  (kill-thread serving)
  (ssl-close listener)
  (check-pred string? said)
  (check-regexp-match #rx"(?i:certificate|verif)" said))

(define (known-here? q) (or (not (eq? (first q) 'program)) (file-exists? (second q))))
(test-case "what may take long is refused inside a call, where somebody waits"
  (for ([q (list server (list 'program "/bin/echo") '(clipboard-read))] [use (list network-connect (lambda (g) (program-run g '())) clipboard-text)])
    (when (known-here? q) (refused #rx"use it in start-work" (with-grant q (lambda (g) (use g) (void)))))))

;; ---- programs ---------------------------------------------------------------------------------------

(define (run program arguments #:input [input #""] #:within-ms [ms 60000])
  (with-grant (list 'program program)
    (lambda (g) (in-work (lambda () (call-with-values (lambda () (program-run g arguments #:input input #:within-ms ms)) list))))))
(test-on-unix "a part runs the program it was given, with the arguments as they are and through no shell"
  (check-equal? (run "/bin/echo" '("$HOME; ls" "*" "`id`")) '(0 #"$HOME; ls * `id`\n" #""))
  (check-equal? (run "/bin/cat" '() #:input #"what goes in") '(0 #"what goes in" #"")))
(test-on-unix "a program's exit code and what it wrote as errors are given back"
  (check-equal? (run "/bin/sh" '("-c" "echo out; echo wrong >&2; exit 3")) '(3 #"out\n" #"wrong\n")))
(test-on-unix "a program is ended when its time is over"
  (check-regexp-match #rx"was ended after 200 ms" (run "/bin/sleep" '("600") #:within-ms 200)))
(test-on-unix "a program starts in the folder that it was given"
  (define program '(program "/bin/pwd"))
  (define folder (folder-request notes 'read))
  (define said
    (as-part (list program folder)
             (lambda (grant-for)
               (in-work (lambda () (define-values (_code output _errors) (program-run (grant-for program) '() #:in (grant-for folder))) output)))))
  (check-equal? said (bytes-append (path->bytes notes) #"\n")))

;; Stands in for the window's program while thunk runs.
(define (with-host-door name proc thunk)
  (define id (register! 'host-door name proc))
  (dynamic-wind void thunk (lambda () (unregister! id))))

;; ---- a program that keeps running -------------------------------------------------------------------

;; What use gives, on a thread of the part's, with a program that it started: /bin/sh with this script.
(define shell-program '(program "/bin/sh"))
(define (with-script script use)
  (with-grant shell-program (lambda (g) (in-work (lambda () (use (program-start g (list "-c" script)) g))))))
(define (next p) (sync (program-next-evt p)))
;; All that it still says of one kind, and its end.
(define (rest-of p [kind 'output] [said #""])
  (define n (next p))
  (cond [(eq? (first n) 'ended) (list said (second n))]
        [else (rest-of p kind (if (eq? (first n) kind) (bytes-append said (second n)) said))]))
(define (process-there? id) (zero? (call-as-the-person* (lambda () (let-values ([(p out in err) (subprocess #f #f #f "/bin/sh" "-c" (format "kill -0 ~a" id))]) (close-output-port in) (subprocess-wait p) (close-input-port out) (close-input-port err) (subprocess-status p))))))
;; What ps says of it: "Z" for one that has ended and was not collected yet.
(define (process-state id)
  (call-as-the-person* (lambda ()
                         (define-values (p out in err) (subprocess #f #f #f "/bin/ps" "-o" "stat=,ppid=,command=" "-p" (number->string id)))
                         (close-output-port in)
                         (begin0 (port->string out) (subprocess-wait p) (close-input-port out) (close-input-port err)))))
(define (call-as-the-person* thunk) (define answer (box #f)) (call-as-the-person (lambda () (set-box! answer (thunk)))) (unbox answer))
(define (soon? there?) (let loop ([left 200]) (or (there?) (and (positive? left) (begin (sleep 0.05) (loop (sub1 left)))))))
(define (number-in said) (string->number (string-trim (bytes->string/utf-8 said))))

(test-on-unix "what a program writes comes while it runs, and what it is told goes in"
  (check-equal?
   (with-script "echo ready; while read line; do echo \"you said $line\"; done; echo bye >&2; exit 4"
     (lambda (p _g)
       (define hello (next p))
       (program-write! p #"one\n")
       (define first-answer (next p))
       (program-write! p #"two\n")
       (define second-answer (next p))
       (program-close-input! p)
       (define wrong (next p))
       (list hello first-answer second-answer wrong (next p) (next p))))
   '((output #"ready\n") (output #"you said one\n") (output #"you said two\n") (errors #"bye\n") (ended 4) (ended 4))))
;; The same on every system, Windows too, with Racket as the program.
(define racket-program (list 'program (text (find-exe))))
(define (with-racket expression use)
  (with-grant racket-program (lambda (g) (in-work (lambda () (use (program-start g (list "-I" "" "-l" "racket/base" "-e" expression)) g))))))
(define (up-to-line p) (let loop ([said #""]) (if (regexp-match? #rx#"\n" said) said (let ([n (next p)]) (if (eq? (first n) 'output) (loop (bytes-append said (second n))) (error 'up-to-line "~s" n))))))
(define (word said) (first (regexp-match #px#"^[^\r\n]*" said)))
;; A file that a program writes to again and again shows by its size whether it still runs.
(define (goes-on? file)
  (define before (file-size file))
  (sleep 1.5)
  (> (file-size file) before))
(define (writes-for-ever file) (format "(let loop () (with-output-to-file ~s #:exists 'append (lambda () (write-string \"x\"))) (sleep 0.1) (loop))" (text file)))
(test-case "a program of any system says things while it runs, takes input and ends with its code"
  (check-equal?
   (with-racket "(displayln 'ready) (flush-output) (let loop () (define l (read-line (current-input-port) 'any)) (unless (eof-object? l) (printf \"you said ~a\\n\" l) (flush-output) (loop))) (exit 4)"
     (lambda (p _g)
       (define hello (word (up-to-line p)))
       (program-write! p #"one\n")
       (define answer (word (up-to-line p)))
       (program-close-input! p)
       (list hello answer (next p))))
   '(#"ready" #"you said one" (ended 4))))
(test-case "on any system Stop ends a program and what it started"
  (define-values (its childs) (values (put! (at "own.txt") #"") (put! (at "child.txt") #"")))
  (define child (format "(call-with-values (lambda () (subprocess (current-output-port) #f (current-error-port) ~s \"-l\" \"racket/base\" \"-e\" ~s)) void)" (text (find-exe)) (writes-for-ever childs)))
  (define (running? file) (soon? (lambda () (positive? (file-size file)))))
  (check-equal?
   (with-racket (string-append child " (displayln 'started) (flush-output) " (writes-for-ever its))
     (lambda (p _g)
       (define both? (call-as-the-person* (lambda () (and (running? its) (running? childs)))))
       (program-stop! p)
       (define end (let loop () (define n (next p)) (if (eq? (first n) 'ended) n (loop))))
       (list both? end (call-as-the-person* (lambda () (list (goes-on? its) (goes-on? childs)))))))
   ;; what it started is there ended by the program that has the window: rackmac-shell/tests/program-end-test.rkt
   `(#t (ended #f) (#f ,(eq? (system-type) 'windows)))))

(test-on-unix "all of it comes, however much and however short the program ran"
  (for ([_ 40]) (check-equal? (with-script "echo a; echo b >&2" (lambda (p _g) (list (next p) (next p) (next p)))) '((output #"a\n") (errors #"b\n") (ended 0))))
  (define said (with-script "i=0; while [ $i -lt 40000 ]; do echo 0123456789012345678; i=$((i+1)); done" (lambda (p _g) (rest-of p))))
  (check-equal? (bytes-length (first said)) 800000)
  (check-equal? (second said) 0))
(test-on-unix "a program that writes without end waits for the part, and is ended by it"
  (check-equal?
   (with-script "echo $$; exec yes"
     (lambda (p _g)
       (define id (number-in (first (regexp-match #rx#"^[0-9]+" (second (next p))))))
       (sleep 0.3)
       (define there? (process-there? id))
       (program-stop! p)
       (define end (next p))
       (program-stop! p)
       (list there? end (or (soon? (lambda () (not (process-there? id)))) (process-state id))     ; a zombie, Z, has ended (#1072)
             (with-handlers ([exn:fail? (lambda (e) (regexp-match? #rx"was ended" (exn-message e)))]) (program-write! p #"x")))))
   '(#t (ended #f) #t #t)))
(test-on-unix "what the program started ends with it"
  (check-true
   (with-script "sleep 600 & echo $!; wait"
     (lambda (p _g)
       (define id (number-in (second (next p))))
       (program-stop! p)
       (soon? (lambda () (not (process-there? id))))))))
(test-on-unix "a program ends though something that it started holds its ports"
  (check-equal? (with-script "sleep 5 & echo a" (lambda (p _g) (list (next p) (next p)))) '((output #"a\n") (ended 0))))
(test-on-unix "a write that the program does not read is refused once it has ended, and holds nobody for good"
  (check-equal? (with-script "exec sleep 600"
                  (lambda (p _g)
                    (define writing (start-work (lambda () (with-handlers ([exn:fail? void]) (program-write! p (make-bytes 1000000 65))))))
                    (sleep 0.2)
                    (program-stop! p)
                    (and (sync/timeout 20 writing) 'over)))
                'over)
  (check-regexp-match #rx"takes no more input|was ended"
                      (with-script "exit 0" (lambda (p _g) (next p) (program-write! p (make-bytes 1000000 65))))))

(test-on-unix "a program is ended when its grant is taken back, and when the part ends"
  (define id #f)
  (check-equal? (with-script "echo $$; exec sleep 600"
                  (lambda (p g)
                    (set! id (number-in (second (next p))))
                    (call-as-the-person (lambda () (kernel:revoke-grant! g)))
                    (next p)))
                '(ended #f))
  (check-true (soon? (lambda () (not (process-there? id)))))
  (with-script "echo $$; exec sleep 600" (lambda (p _g) (set! id (number-in (second (next p))))))
  (check-true (soon? (lambda () (not (process-there? id)))))
  (check-true (soon? (lambda () (null? (running-programs))))))

(test-on-unix "Stop ends the programs of all parts, also those that no command waits for, and the kernel knows whose they are"
  (define (forever use) (with-script "exec sleep 600" use))
  (check-equal? (forever (lambda (p _g)
                           (define listed (call-as-the-person* running-programs))
                           (call-as-the-person stop-programs!)
                           (list listed (next p) (soon? (lambda () (null? (call-as-the-person* running-programs)))))))
                (list (list (cons 'tester (string->path "/bin/sh"))) '(ended #f) #t))
  (check-regexp-match #rx"was stopped"
                      (with-grant '(program "/bin/sleep")
                        (lambda (g)
                          (in-work (lambda ()
                                     (start-work (lambda () (sleep 0.3) (call-as-the-person stop-programs!)))
                                     (program-run g '("600"))))))))
(test-on-unix "a program is ended with the command that started it, when that is stopped, and else outlives it"
  (define (run-one name body)
    (define-values (started end) (values (make-semaphore) (box #f)))
    (as-part (list shell-program)
             (lambda (grant-for)
               (define p #f)
               (register! 'command name
                          (make-command name (lambda (_ctx) (set! p (program-start (grant-for shell-program) '("-c" "exec sleep 600"))) (semaphore-post started) (body))
                                        #:title "Go" #:help "Starts a program."))
               (define ran (make-channel))
               (call-as-the-person (lambda () (void (thread (lambda () (channel-put ran (run-command name (make-context (current-workspace)))))))))
               (semaphore-wait started)
               (when (eq? name 'waits) (call-as-the-person stop!))
               (define outcome (sync ran))
               (set-box! end (list outcome (sync/timeout 1 (program-next-evt p))))
               (void)))
    (unbox end))
  (check-equal? (run-one 'waits (lambda () (sleep 600))) '(stopped (ended #f)))
  (check-equal? (run-one 'returns void) '(done #f)))
(test-on-unix "a part has no more than eight programs at a time"
  (check-regexp-match #rx"tester may have 8 programs"
                      (with-script "exec sleep 600" (lambda (_p g) (for ([_ 8]) (program-start g '("-c" "exec sleep 600"))))))
  (check-true (soon? (lambda () (null? (running-programs))))))
(test-on-unix "a limit on memory is the window's program's to set"
  (define (limited end) (with-grant shell-program (lambda (g) (in-work (lambda () (rest-of (program-start g '("-c" "echo a") #:memory-mb 50)))))))
  (check-regexp-match #rx"there is no window" (limited #f))
  (define asked #f)
  (for ([said '(#f #t unknown)] [code '(0 memory 0)])
    (with-host-door 'limited-program
      (lambda (path words megabytes)
        (set! asked (list (path->string path) words megabytes))
        (define-values (process out in err) (apply subprocess #f #f #f path words))
        (values process out in err (lambda () said)))
      (lambda () (check-equal? (limited said) (list #"a\n" code)))))
  (check-equal? asked '("/bin/sh" ("-c" "echo a") 50)))

(define git (if (eq? (system-type) 'windows) "C:\\Tools\\git.exe" "/usr/bin/git"))      ; a whole path; nothing here runs it
(test-case "a program that a part asks for by name is the one that the person pointed to, and none before that"
  (define q '(program "git"))
  (check-true (request? q))
  (check-false (request? `(program "git" ,git)) "a part cannot say itself which one")
  (for ([bad '("../git" "bin/git" "" "-x" "a b")]) (check-false (request? (list 'program bad))))
  (define (given approved)
    (define c (make-compartment 'tester #f (bare-space) long-limits #:asked (list q) #:approved approved))
    (hash-ref (owner-grants (compartment-owner c)) q #f))
  (check-false (given '()))
  (check-false (given (list q)))
  (check-false (given `((program ,git))))
  (check-false (given `((program "hg" ,git))))
  (define g (given `((program "git" ,git))))
  (check-equal? (grant-request g) q)
  (check-equal? (grant-program g) (string->path git)))
(test-on-unix "a program that was pointed to runs"
  (define q '(program "echo"))
  (define c (make-compartment 'tester #f (bare-space) long-limits #:asked (list q) #:approved '((program "echo" "/bin/echo"))))
  (define o (compartment-owner c))
  (add-owner! o)
  (check-equal? (call-in-compartment c #:deadline-ms 60000 (lambda () (in-work (lambda () (define-values (_code said _wrong) (program-run (hash-ref (owner-grants o) q) '("hello"))) said)))) #"hello\n")
  (unload-owner! o))
(test-case "the approval of a program by name has its path, and the next question knows it"
  (define folder (at "asks-git"))
  (define q '(program "git"))
  (define (write! . needs) (put! (build-path folder "part.rktd") (string->bytes/utf-8 (format "~s" `(part 1 (id asks-git) (needs ,@needs))))))
  (void (write! q) (put! (build-path folder "main.rkt") #"#lang rackmac/part\n(provide start)\n(define (start grants) (hash-count grants))\n"))
  (define asked (part-question folder))
  (check-equal? (question-requests asked) (list q))
  (check-equal? (question-before asked) '())
  (check-false (program-from-before 'asks-git q))
  (void (answer-question! asked (list q)))
  (check-false (program-from-before 'asks-git q) "without a path it is asked for when the program is used")
  (check-exn #rx"did not ask" (lambda () (answer-question! asked `((program "hg" ,git)))))
  (define p (load-part! folder #:limits long-limits #:approval (answer-question! asked `((program "git" ,git)))))
  (check-equal? (part-started p) 2 "and what every part has")
  (end-part! p)
  (check-false (part-question folder) "it is not asked again")
  (void (write! q '(clipboard-read)))
  (check-equal? (question-before (part-question folder)) (list q))
  (check-equal? (program-from-before 'asks-git q) git)
  (for ([words (list (request-words q) (request-words `(program "git" ,git)) (request-words `(program ,git)))]
        [rx (list #rx"program git that you point to" (regexp (regexp-quote (format "program ~a, which" git))) (regexp (regexp-quote (format "program ~a, which" git))))])
    (check-regexp-match rx words)))

;; ---- the environment, the clipboard and the system ----------------------------------------------------

(test-case "a part reads the one variable it was given"
  (putenv "RACKMAC_DOORS_TEST" "a value")
  (check-equal? (with-grant '(environment "RACKMAC_DOORS_TEST") environment-read) "a value")
  (check-false (with-grant '(environment "RACKMAC_DOORS_TEST_NOT_SET") environment-read))
  (environment-variables-set! (current-environment-variables) #"RACKMAC_DOORS_TEST" #f))

(define (read-clipboard) (with-grant '(clipboard-read) (lambda (g) (in-work (lambda () (clipboard-text g))))))
(test-case "a part reads the clipboard with its grant, where there is a window"
  (check-regexp-match #rx"there is no window" (read-clipboard))
  (with-host-door 'clipboard-text (lambda (on-text) (on-text "copied")) (lambda () (check-equal? (read-clipboard) "copied"))))

(test-case "a part moves a file that it may write to the trash"
  (define p (put! (at "unwanted.txt") #"x"))
  (define trashed '())
  (with-host-door 'trash (lambda (p) (set! trashed (cons p trashed)))
    (lambda ()
      (with-grant (file-request p 'read-write) file-trash!)
      (refused #rx"for reading only" (with-grant (file-request p 'read) file-trash!))
      (refused #rx"there is no file" (with-grant (file-request (at "not-there.txt") 'read-write) file-trash!))))
  (check-equal? (map file-or-directory-identity trashed) (list (file-or-directory-identity p))))

(test-case "a part has the system open links to the web and mail, and files that it was given, and nothing else"
  (define opened '())
  (define (note! what) (set! opened (cons what opened)))
  (define (open what) (with-grant '(open-with-system) (lambda (g) (open-with-system g what))))
  (with-host-door 'open-url note!
    (lambda ()
      (with-host-door 'open-file note!
        (lambda ()
          (for ([link '("https://example.com/a?b=c" "http://example.com" "mailto:someone@example.com")]) (open link))
          (for ([what (list "file:///etc/hosts" "javascript:alert(1)" "ssh://example.com" "https://" "https://a b" "https://a\nb" (text note) note 'https)])
            (refused #rx"an http, https or mailto link" (open what)))
          (define q (file-request note 'read))
          (as-part (list '(open-with-system) q) (lambda (grant-for) (open-with-system (grant-for '(open-with-system)) (grant-for q))))))))
  (check-equal? (reverse opened) (list "https://example.com/a?b=c" "http://example.com" "mailto:someone@example.com" note)))

;; ---- approvals ----------------------------------------------------------------------------------------

(test-case "one byte changed in any file of a part, and it asks again"
  (define folder (at "part"))
  (define files (list (cons "part.rktd" #"(part 1 (id careful))") (cons "main.rkt" #"#lang rackmac/part\n(require \"other.rkt\")\n(provide start)\n(define (start grants) (other))\n")
                      (cons "other.rkt" #"#lang rackmac/part\n(provide other)\n(define (other) 1)\n")))
  (define (write-all!) (for ([f (in-list files)]) (put! (build-path folder (car f)) (cdr f))))
  (write-all!)
  (define-values (_manifest hash) (read-part-manifest folder))
  (define (load!) (load-part! folder #:limits long-limits #:approval (make-approval hash 'careful '())))
  (define p (load!))
  (check-equal? (part-started p) 1)
  (end-part! p)
  (for ([f (in-list files)])
    (put! (build-path folder (car f)) (bytes-append (cdr f) #" "))
    (refused #rx"changed since it was approved" (load!))
    (write-all!))
  (end-part! (load!)))
