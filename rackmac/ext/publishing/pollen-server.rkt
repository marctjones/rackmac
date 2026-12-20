#lang racket/base
;; Start Pollen Server / Stop Pollen Server (#428, epic E22 Publishing). Pollen's project server
;; (`raco pollen start`) serves a project's pages so they can be viewed as they are written. It runs
;; the project's own code, so (docs/PUBLISHING-DESIGN.md principle 4):
;;   - it starts only when asked for: nothing here runs on open or on save;
;;   - it always runs in a separate process (never in Rackmac's), started as `racket -l- raco
;;     pollen start --local` in the project folder, which is what the `raco` launcher itself runs,
;;     so no separate `raco` has to be found. That process leads its own process group, so Stop
;;     kills the server and anything it started;
;;   - it listens on this Mac only: `--local` makes Pollen bind to 127.0.0.1. Without it Pollen
;;     listens on every network address and says "permitting access to all clients", so anyone on
;;     the same network could read the project's pages and run its code;
;;   - every project asks first, inside a Library folder or not (the server is not sandboxed, so a
;;     folder that synced or was shared into the Library is no reason to trust it), with the same
;;     kind of answerable parameter Preview uses (rackmac/scribble-preview.rkt); declining runs
;;     nothing, and the Publishing setting "Build files outside the Library" may forbid projects
;;     outside it altogether. A yes lasts for that project until Rackmac quits and is never saved;
;;   - the process gets a scrubbed environment (only what Racket needs to find its libraries), so
;;     the app's secrets are not handed to the project's code;
;;   - quitting Rackmac stops every server it started (a flush callback on the plumber that `exit`
;;     runs, plus the custodian's kill-on-shutdown as a second guard).
;; Unlike the Scribble build, the server is NOT sandboxed: Pollen's server has to read and write its
;; project and Racket's caches, so the process has the person's own file access. The confirmation
;; is the guard, not a limit on what the project may do once it is trusted.
;;
;; The address comes from the server's own output ("Project server is http://localhost:8080 ..."),
;; and goes to the Activity log. Nothing here opens a browser.
;;
;; Not verified against a real Pollen (none is installed on the development machine): the wording
;; of Pollen's start-up line, and that `racket -l- raco pollen start` reaches it. Tests use a
;; stand-in launcher and prove the process handling, not Pollen.
(require racket/class racket/gui/base racket/list racket/path racket/string
         "../../command.rkt" "../../editor.rkt" "../../hook.rkt" "../../owner.rkt"
         "pollen-detect.rkt" "publish-settings.rkt"
         (only-in "scribble-build.rkt" find-scribble-racket racket-install-hint)
         (only-in "scribble-preview.rkt" enclosing-library-folder))
(provide start-pollen-server! stop-pollen-server! stop-all-pollen-servers!
         pollen-server-running? pollen-servers-running
         pollen-project-folder pollen-server-command pollen-server-url-in
         confirm-run-untrusted-pollen confirm-run-pollen-text forget-pollen-approvals!
         pollen-url-wait)

;; ---- what to run ---------------------------------------------------------------------------

;; project folder -> the command as a list (program, then arguments), or #f when Racket cannot
;; be found. A parameter so tests can supply a stand-in that is not Pollen.
(define pollen-server-command
  (make-parameter
   (lambda (project)
     (define racket (find-scribble-racket))
     (and racket (list (path->string racket) "-l-" "raco" "pollen" "start" "--local")))))

;; Seconds to wait for the server to say where it is before reporting that it did not.
(define pollen-url-wait (make-parameter 15))

;; The first web address in a line of the server's output, or #f.
(define (pollen-server-url-in line)
  (define m (regexp-match #px"https?://[^\\s)\"'<>]+" line))
  (and m (car m)))

;; "Start the Pollen server for X?" -> #t to start. Asked for every project; the first line says
;; when the project is also outside the Library. A parameter so tests can answer.
(define (confirm-run-pollen-text project)
  (define name (let-values ([(base name dir?) (split-path (path->directory-path project))])
                 (if (path? name) (path->string name) (path->string project))))
  ;; Checked with a path inside the project: normalizing the folder itself drops its trailing
  ;; separator, so a project that IS a Library folder would not match that folder's prefix.
  (string-append
   (if (enclosing-library-folder (build-path project "pollen.rkt"))
       (format "Start the Pollen server for “~a”?\n\n" name)
       (format "“~a” is not in your Library.\n\n" name))
   "Starting the server runs the code in this project, with your access to files and the "
   "network. Only start servers for projects you trust.\n\n"
   "The server can be reached only from this Mac."))

(define confirm-run-untrusted-pollen
  (make-parameter
   (lambda (project)
     (eq? 1 (message-box/custom
             "Rackmac" (confirm-run-pollen-text project)
             "Start Server" "Cancel" #f (ui-parent) '(caution default=2) 2)))))

;; ---- the project folder --------------------------------------------------------------------

(define (normalize p)
  (with-handlers ([exn:fail? (lambda (e) (simplify-path (path->complete-path p)))])
    (normalize-path p)))
(define (dir-of p) (path->directory-path (normalize p)))

;; The folder to serve for `file`: the nearest folder at or above the file's own that holds a
;; pollen.rkt (Pollen's project file), never looking above the Library folder that holds the file
;; or the person's home folder; otherwise the file's own folder.
(define (pollen-project-folder file)
  (define here (let-values ([(base name dir?) (split-path (simple-form-path file))]) (dir-of base)))
  (define lib (let ([l (enclosing-library-folder file)]) (and l (dir-of l))))
  (define home (dir-of (find-system-path 'home-dir)))
  (let loop ([d here])
    (define parent (let-values ([(base name dir?) (split-path d)]) (and (path? base) (dir-of base))))
    (cond [(file-exists? (build-path d "pollen.rkt")) d]
          [(or (not parent) (equal? d home) (and lib (equal? d lib))) here]
          [else (loop parent)])))

;; ---- running servers -----------------------------------------------------------------------

;; project: the folder (directory path); sp: the subprocess; state: 'running or 'stopping.
(struct server (project name sp [url #:mutable] [tail #:mutable] [state #:mutable] lock))

(define servers (make-hash))            ; project key (string) -> server
(define (key-of project) (path->string (dir-of project)))

(define (pollen-server-running? [project #f])
  (if project (and (hash-ref servers (key-of project) #f) #t) (positive? (hash-count servers))))
(define (pollen-servers-running) (hash-values servers))

(define approved (make-hash))           ; project key -> #t, for this session only
(define (forget-pollen-approvals!) (hash-clear! approved))

;; Only what Racket itself needs to start and find its libraries (the same list the Preview build
;; uses, rackmac/scribble-build.rkt): the project's code must not be able to read the app's secrets.
(define kept-environment-rx #rx#"^(PATH|HOME|TMPDIR|USER|LANG|LC_[A-Z_]*|PLT.*)$")
(define (scrubbed-environment)
  (define src (current-environment-variables))
  (define env (make-environment-variables))
  (for ([name (in-list (environment-variables-names src))]
        #:when (regexp-match? kept-environment-rx name))
    (environment-variables-set! env name (environment-variables-ref src name)))
  env)

(define (kill-server! s)
  (set-server-state! s 'stopping)
  (define sp (server-sp s))
  (when (eq? (subprocess-status sp) 'running)
    (subprocess-kill sp #t))            ; SIGKILL to the whole process group
  (subprocess-wait sp)
  (hash-remove! servers (key-of (server-project s))))

;; Every server, at once, with nothing said: what runs when the app quits or the Language
;; extension unloads. Safe from any thread.
(define (stop-all-pollen-servers!)
  (for ([s (in-list (hash-values servers))])
    (with-handlers ([exn:fail? void]) (kill-server! s))))

;; `exit` (Quit, and every other way out) flushes the original plumber first. The handle is kept
;; here because flush callbacks are held weakly.
(define flush-handle
  (plumber-add-flush! (current-plumber) (lambda (h) (stop-all-pollen-servers!))))
(register-undo! 'pollen-servers
                (lambda ()
                  (stop-all-pollen-servers!)
                  (plumber-flush-handle-remove! flush-handle)))

(define tail-lines 12)
(define (add-line! s line)
  (semaphore-wait (server-lock s))
  (set-server-tail! s (let ([t (append (server-tail s) (list line))])
                        (if (> (length t) tail-lines) (take-right t tail-lines) t)))
  (semaphore-post (server-lock s)))

(define (tail-text s)
  (string-join (filter (lambda (l) (not (string=? (string-trim l) ""))) (server-tail s)) "\n"))

;; Reads `in` line by line on a thread; the first web address seen is the server's.
(define (watch-output s in)
  (thread
   (lambda ()
     (let loop ()
       (define line (read-line in 'any))
       (unless (eof-object? line)
         (add-line! s line)
         (define url (and (not (server-url s)) (pollen-server-url-in line)))
         (when url
           (set-server-url! s url)
           (queue-callback
            (lambda ()
              (when (eq? (server-state s) 'running)
                (message "The Pollen server for ~a is running at ~a. Choose Stop Pollen Server to stop it."
                         (server-name s) url)))))
         (loop)))
     (close-input-port in))))

;; ---- start and stop ------------------------------------------------------------------------

;; Starts the server for `b`'s project. Returns the server, or #f when nothing was started (Pollen
;; missing, the document not saved, already running, declined, or the launch failed); each of
;; those says why.
(define (start-pollen-server! b)
  (define p (send b get-path))
  (cond
    [(not (pollen-available?))
     (message "Pollen is not installed. Choose Get Pollen in the Help menu to see how to install it.") #f]
    [(not (and p (file-exists? p)))
     (message "Save ~a first, so Rackmac knows which project folder to serve." (send b get-name)) #f]
    [else
     (define project (pollen-project-folder p))
     (define key (key-of project))
     (define name (let-values ([(base n d) (split-path project)]) (if (path? n) (path->string n) key)))
     (define inside? (enclosing-library-folder p))
     (cond
       [(hash-ref servers key #f)
        => (lambda (s)
             (message "The Pollen server for ~a is already running~a." name
                      (if (server-url s) (format " at ~a" (server-url s)) ""))
             #f)]
       [(and (not inside?) (eq? (publish-setting 'publish-outside-library b) 'never))
        (message "Your Publishing settings do not allow running projects outside your Library, so ~a was not started." name)
        #f]
       ;; Asked for every project, inside the Library or not: unlike a Scribble build (sandboxed), the
       ;; server runs the project's own pollen.rkt with the person's full file and network access, so a
       ;; folder that synced or was shared into the Library is not a reason to trust it. One yes per
       ;; project until Rackmac quits.
       [(not (or (hash-ref approved key #f)
                 (and ((confirm-run-untrusted-pollen) project)
                      (begin (hash-set! approved key #t) #t))))
        (message "Cancelled; nothing in ~a was run." name) #f]
       [else
        (define cmd (with-handlers ([exn:fail? (lambda (e) #f)]) ((pollen-server-command) project)))
        (cond
          [(not cmd) (report-error! 'Pollen racket-install-hint) #f]
          ;; a program that is not there would start "successfully" and exit at once with nothing to say
          [(not (or (file-exists? (car cmd)) (find-executable-path (car cmd))))
           (report-error! 'Pollen (format "Could not start the Pollen server: ~a was not found." (car cmd))) #f]
          [else (launch! project key name cmd)])])]))

(define (launch! project key name cmd)
  (define-values (sp out in err)
    (with-handlers ([exn:fail? (lambda (e)
                                 (report-error! 'Pollen (format "Could not start the Pollen server: ~a" (exn-message e)))
                                 (values #f #f #f #f))])
      (parameterize ([current-directory project]
                     [current-environment-variables (scrubbed-environment)]
                     [subprocess-group-enabled #t]
                     [current-subprocess-custodian-mode 'kill])
        (apply subprocess #f #f #f (car cmd) (cdr cmd)))))
  (cond
    [(not sp) #f]
    [else
     (close-output-port in)
     (define s (server project name sp #f '() 'running (make-semaphore 1)))
     (hash-set! servers key s)
     (message "Starting the Pollen server for ~a…" name)
     (define readers (list (watch-output s out) (watch-output s err)))
     ;; When the process ends by itself (a broken project, a port already in use, no Pollen for
     ;; that Racket), say so with what it printed; a Stop the person asked for says nothing more.
     (thread
      (lambda ()
        (subprocess-wait sp)
        (for ([t (in-list readers)]) (sync/timeout 2 t))
        (queue-callback
         (lambda ()
           (define ours? (eq? (hash-ref servers key #f) s))
           (when ours? (hash-remove! servers key))
           (when (and ours? (eq? (server-state s) 'running))
             (set-server-state! s 'stopping)
             (define tail (tail-text s))
             (if (server-url s)
                 (message "The Pollen server for ~a has stopped." name)
                 (report-error! 'Pollen
                                (format "The Pollen server for ~a stopped (exit status ~a).~a" name
                                        (subprocess-status sp)
                                        (if (string=? tail "") "" (string-append " It said:\n" tail))))))))))
     ;; A server that runs but never says where: report what is known instead of staying silent.
     (thread
      (lambda ()
        (sleep (pollen-url-wait))
        (queue-callback
         (lambda ()
           (when (and (eq? (server-state s) 'running) (not (server-url s))
                      (eq? (subprocess-status sp) 'running))
             (message "The Pollen server for ~a is running, but did not say where; Pollen's usual address is http://localhost:8080."
                      name))))))
     s]))

;; Stops the server for `b`'s project; when that project has none, stops every server Rackmac
;; started. Returns the number stopped.
(define (stop-pollen-server! [b #f])
  (define p (and b (send b get-path)))
  (define mine (and p (hash-ref servers (key-of (pollen-project-folder p)) #f)))
  (define victims (cond [mine (list mine)] [else (hash-values servers)]))
  (cond
    [(null? victims) (message "No Pollen server is running.") 0]
    [else
     (for ([s (in-list victims)])
       (define was-running? (eq? (server-state s) 'running))
       (kill-server! s)
       (when was-running? (message "Stopped the Pollen server for ~a." (server-name s))))
     (length victims)]))

;; ---- commands --------------------------------------------------------------------------------

(define-command (start-pollen-server)
  #:when (lambda () (and (pollen-available?) (send (current-buffer) get-path) #t))
  #:aliases ("pollen start" "start pollen" "run pollen server" "pollen preview" "serve pollen project")
  #:help "Start Pollen's preview server for this document's project, in a separate process."
  #:title "Start Pollen Server"
  #:doc "Runs `raco pollen start --local` in this document's project folder (the nearest folder with a pollen.rkt, else the document's own folder) in a separate process, and says its web address in the Activity log. The server can be reached only from this Mac. The project's code runs, so Rackmac asks first, once per project until you quit. Stop it with Stop Pollen Server; quitting Rackmac stops it too."
  (void (start-pollen-server! (current-buffer))))

(define-command (stop-pollen-server)
  #:when pollen-server-running?
  #:aliases ("pollen stop" "stop pollen" "quit pollen server" "end pollen server")
  #:help "Stop the Pollen server that Rackmac started."
  #:title "Stop Pollen Server"
  (void (stop-pollen-server! (current-buffer))))
