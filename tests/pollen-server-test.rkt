#lang racket/base
;; Start Pollen Server / Stop Pollen Server (#428, rackmac/pollen-server.rkt). Pollen is not
;; installed, so the launcher is a parameter and these tests run a shell script that behaves like
;; the server (prints its address, starts a child, waits). What is proved here is the process
;; handling: runs only when asked for, in the project folder, in its own process group that Stop and
;; quitting kill whole, with a scrubbed environment; asks first for every project, saying so when it
;; is outside the Library; reports the address, a server that fails, and a missing Racket, in the
;; Activity log and never raises. That `raco pollen start` really serves a Pollen project is NOT
;; tested. No window is created, and no dialog: `with-pollen` fails any test that is asked without
;; answering.
(require "headless-host.rkt")   ; first: Rally's host is the headless one; racket/gui is never loaded
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "rally-window.rkt" pump! pump-for!))   ; Rally's loop
(require (only-in "../rackmac/buffer-api.rkt" insert-text))
(require rackunit racket/file racket/class racket/path racket/string racket/port racket/system
         "../rackmac/ext/publishing/pollen-server.rkt" "../rackmac/ext/publishing/pollen-detect.rkt" "../rackmac/ext/publishing/lang-pollen.rkt"
         "../rackmac/ext/publishing/scribble-build.rkt" "../rackmac/ext/library/folders.rkt" "../rackmac/settings.rkt"
         "../rackmac/editor.rkt" "../rackmac/command.rkt" "../rackmac/ext/base/commands.rkt"
         "../rackmac/ext/publishing/publish-settings.rkt")

(define home (make-temporary-directory "rackmac-pollen-server-~a"))
(void (putenv "RACKMAC_HOME" (path->string home)))
(define lib (build-path home "Library"))
(define outside (build-path home "Downloads"))
(make-directory* lib)
(make-directory* outside)
(setting-set! 'library-folders '())
(add-library-folder-path! lib)

(define (file! dir name body)
  (make-directory* dir)
  (define p (build-path dir name))
  (display-to-file body p #:exists 'truncate/replace)
  p)

(define (activity) (buffer-string (messages-buffer)))
(define (activity-since mark) (substring (activity) mark))
(define (close-all!) (for ([b (all-buffers)] #:unless (messages-buffer? b)) (kill-buffer! b)))

;; Runs the GUI's queued callbacks until `pred` holds (or about five seconds pass).
(define (wait-for pred)
  (let loop ([n 0])
    (pump! 1)
    (cond [(pred) #t]
          [(> n 250) #f]
          [else (sleep 0.02) (loop (add1 n))])))

(define (alive? pid)
  (parameterize ([current-output-port (open-output-nowhere)] [current-error-port (open-output-nowhere)])
    (system* "/bin/kill" "-0" (number->string pid))))
(define (read-pid f) (string->number (string-trim (file->string f))))
(define (same-folder? a b) (equal? (normalize-path a) (normalize-path b)))

;; A stand-in for `raco pollen start`: says where it is, records where and with what environment it
;; ran, starts a child of its own, and waits.
(define server-script
  (string-append
   "pwd > ran-in.txt\n"
   "echo \"${RACKMAC_TEST_SECRET-unset}\" > secret-seen.txt\n"
   "sleep 300 &\n"
   "echo $! > child.pid\n"
   "echo 'Welcome to Pollen'\n"
   "echo 'Project server is http://localhost:8123 (Control-C to exit)'\n"
   "echo 'Project dashboard is http://localhost:8123/index.ptree'\n"
   "wait\n"))

(define spawns 0)
(define (fake-server project)
  (set! spawns (add1 spawns))
  (list "/bin/sh" "-c" server-script))
(define (counting-command project) (set! spawns (add1 spawns)) (list "/bin/sh" "-c" "exit 0"))

(define (never-ask p) (error 'test "asked about ~a, which should not have been asked about" p))
(define asked '())
(define (say-yes p) (set! asked (cons p asked)) #t)
(define (approve p) #t)

;; Inside, a test that does not answer the confirmation itself fails loudly instead of opening the
;; real dialog on the screen and waiting for a click.
(define-syntax-rule (with-pollen present? body ...)
  (dynamic-wind
   (lambda ()
     (pollen-candidates (if present? (list (lambda () (build-path home "pollen-collection"))) '()))
     (reset-pollen!) (refresh-pollen-languages!))
   (lambda () (parameterize ([confirm-run-untrusted-pollen never-ask]) body ...))
   (lambda ()
     (stop-all-pollen-servers!)
     (pollen-candidates (list (lambda () #f)))
     (reset-pollen!) (refresh-pollen-languages!)
     (forget-pollen-approvals!))))

;; ---- the project folder -------------------------------------------------------------------------

(test-case "the project is the nearest folder with a pollen.rkt, else the document's own folder"
  (define site (build-path lib "site"))
  (file! site "pollen.rkt" "#lang racket/base\n")
  (define page (file! (build-path site "pages" "deep") "a.pmd" "x"))
  (check-true (same-folder? (pollen-project-folder page) site))
  (define lone (file! (build-path lib "loose" "notes") "b.pmd" "x"))
  (check-true (same-folder? (pollen-project-folder lone) (build-path lib "loose" "notes"))
              "no pollen.rkt: the file's own folder")
  ;; a pollen.rkt above the Library folder is never adopted
  (file! home "pollen.rkt" "#lang racket/base\n")
  (check-true (same-folder? (pollen-project-folder lone) (build-path lib "loose" "notes")))
  (delete-file (build-path home "pollen.rkt"))
  (delete-directory/files site) (delete-directory/files (build-path lib "loose")))

(test-case "the address is the first web address in a line of the server's output"
  (check-equal? (pollen-server-url-in "Project server is http://localhost:8080 (Control-C to exit)")
                "http://localhost:8080")
  (check-equal? (pollen-server-url-in "see (http://127.0.0.1:9000/x)") "http://127.0.0.1:9000/x")
  (check-false (pollen-server-url-in "Welcome to Pollen 3.2")))

(test-case "the default launcher is racket running `raco pollen start --local`, and #f without Racket"
  (define c ((pollen-server-command) home))
  (when (find-scribble-racket)
    (check-equal? (cdr c) '("-l-" "raco" "pollen" "start" "--local"))
    (check-not-false (member "--local" c) "the server listens on this Mac only, not on the network")
    (check-true (file-exists? (car c))))
  (parameterize ([scribble-racket-candidates '()])
    (check-false ((pollen-server-command) home))))

;; ---- Pollen absent -----------------------------------------------------------------------------

(test-case "absent: the commands are not offered, and running Start says Pollen is missing"
  (with-pollen #f
    (define b (open-file! (file! (build-path lib "s1") "a.pmd" "x")))
    (set-current-buffer! b)
    (set! spawns 0)
    (define mark (string-length (activity)))
    (check-false (command-enabled? (find-command 'start-pollen-server)))
    (check-false (command-enabled? (find-command 'stop-pollen-server)))
    (parameterize ([pollen-server-command counting-command])
      (check-false (start-pollen-server! b))
      (run-command 'start-pollen-server))            ; a key binding ignores #:when, so the body checks too
    (check-equal? spawns 0)
    (check-regexp-match #rx"Pollen is not installed" (activity-since mark))
    (check-regexp-match #rx"Get Pollen" (activity-since mark))
    (close-all!)))

;; ---- Pollen present ----------------------------------------------------------------------------

(test-case "nothing starts on open or save"
  (with-pollen #t
    (set! spawns 0)
    (parameterize ([pollen-server-command counting-command] [confirm-run-untrusted-pollen never-ask])
      (define p (file! (build-path lib "s2") "a.pmd" "x"))
      (define b (open-file! p))
      (set-current-buffer! b)
      (insert-text "edited" b)
      (save-buffer! b)
      (reload-buffer! b))
    (check-equal? spawns 0)
    (check-false (pollen-server-running?))
    (close-all!)))

(test-case "Start and Stop are enabled only when they apply"
  (with-pollen #t
    ;; (the .pmd file below, which does enable Start, shows this tab is disabled for being unsaved, not for its Language)
    (define unsaved (new-buffer! "unsaved.pmd" #:mode 'pollen-mode))
    (set-current-buffer! unsaved)
    (check-false (command-enabled? (find-command 'start-pollen-server)) "no project folder yet")
    (define mark (string-length (activity)))
    (parameterize ([pollen-server-command counting-command])
      (check-false (start-pollen-server! unsaved)))
    (check-regexp-match #rx"Save unsaved.pmd first" (activity-since mark))
    (define b (open-file! (file! (build-path lib "s3") "a.pmd" "x")))
    (set-current-buffer! b)
    (check-true (command-enabled? (find-command 'start-pollen-server)))
    (check-false (command-enabled? (find-command 'stop-pollen-server)) "nothing is running")
    (close-all!)))

(test-case "a project in the Library asks once (the server is not sandboxed), runs in its folder, reports the address, and Stop kills the process group"
  (with-pollen #t
    (define site (build-path lib "site"))
    (file! site "pollen.rkt" "#lang racket/base\n")
    (define b (open-file! (file! (build-path site "pages") "index.html.pmd" "◊h1{Hi}\n")))
    (set-current-buffer! b)
    (void (putenv "RACKMAC_TEST_SECRET" "hunter2"))
    (set! spawns 0)
    (define mark (string-length (activity)))
    (define s
      (parameterize ([pollen-server-command fake-server] [confirm-run-untrusted-pollen say-yes])
        (set! asked '())
        (begin0 (start-pollen-server! b)
                (check-equal? (length asked) 1 "asked exactly once, even though the project is in the Library"))))
    (check-not-false s)
    (check-equal? spawns 1)
    (check-true (wait-for (lambda () (regexp-match? #rx"running at http://localhost:8123" (activity-since mark)))))
    (check-regexp-match #rx"Pollen server for site is running at http://localhost:8123" (activity-since mark))
    (check-true (pollen-server-running?))
    (check-true (command-enabled? (find-command 'stop-pollen-server)))
    (check-true (wait-for (lambda () (file-exists? (build-path site "child.pid")))))
    (check-true (same-folder? (string->path (string-trim (file->string (build-path site "ran-in.txt")))) site)
                "ran in the project folder, not the document's own")
    (check-equal? (string-trim (file->string (build-path site "secret-seen.txt"))) "unset"
                  "the app's environment does not reach the project's code")
    (define child (read-pid (build-path site "child.pid")))
    (check-true (alive? child))
    ;; starting again does not start a second one
    (define before (string-length (activity)))
    (parameterize ([pollen-server-command fake-server])
      (check-false (start-pollen-server! b)))
    (check-equal? spawns 1)
    (check-regexp-match #rx"already running at http://localhost:8123" (activity-since before))
    ;; Stop, through the command
    (run-command 'stop-pollen-server)
    (check-false (pollen-server-running?))
    (check-regexp-match #rx"Stopped the Pollen server for site" (activity))
    (check-true (wait-for (lambda () (not (alive? child)))) "the server's child died with its group")
    (check-false (command-enabled? (find-command 'stop-pollen-server)))
    (delete-directory/files site)
    (putenv "RACKMAC_TEST_SECRET" "")
    (close-all!)))

(test-case "a project outside the Library asks first, declining runs nothing, yes is remembered"
  (with-pollen #t
    (define proj (build-path outside "proj"))
    (define b (open-file! (file! proj "a.pmd" "x")))
    (set-current-buffer! b)
    (set! spawns 0)
    (define asked '())
    (parameterize ([pollen-server-command fake-server]
                   [confirm-run-untrusted-pollen (lambda (p) (set! asked (cons p asked)) #f)])
      (check-false (start-pollen-server! b))
      (run-command 'start-pollen-server))
    (check-equal? (length asked) 2)
    (check-true (same-folder? (car asked) proj))
    (check-equal? spawns 0 "nothing was started")
    (check-regexp-match #rx"Cancelled; nothing in proj was run" (activity))
    (define asks 0)
    (define s
      (parameterize ([pollen-server-command fake-server]
                     [confirm-run-untrusted-pollen (lambda (p) (set! asks (add1 asks)) #t)])
        (begin0 (start-pollen-server! b)
                (stop-pollen-server! b)
                (start-pollen-server! b))))
    (check-not-false s)
    (check-equal? asks 1 "a yes lasts for the project until quit")
    (check-equal? spawns 2)
    (check-true (pollen-server-running?))
    (stop-pollen-server! b)
    (forget-pollen-approvals!)
    (parameterize ([pollen-server-command fake-server]
                   [confirm-run-untrusted-pollen (lambda (p) (set! asks (add1 asks)) #f)])
      (start-pollen-server! b))
    (check-equal? asks 2 "forgotten approvals ask again")
    (delete-directory/files proj)
    (close-all!)))

(test-case "the question says \"not in your Library\" only for a project outside it"
  ;; real project folders exist (each is a document's folder), so these are made first
  (define in-lib (build-path lib "w1"))
  (make-directory* in-lib)
  (make-directory* (build-path outside "elsewhere"))
  (define inside-text (confirm-run-pollen-text in-lib))
  (check-regexp-match #rx"^Start the Pollen server for “w1”\\?" inside-text)
  (check-false (regexp-match? #rx"not in your Library" inside-text))
  (check-regexp-match #rx"^Start the Pollen server for “Library”\\?" (confirm-run-pollen-text lib)
                      "the Library folder itself is inside")
  (check-regexp-match #rx"^“elsewhere” is not in your Library\\."
                      (confirm-run-pollen-text (build-path outside "elsewhere")))
  (check-regexp-match #rx"runs the code in this project" inside-text)
  (check-regexp-match #rx"can be reached only from this Mac" inside-text))

(test-case "the Publishing setting can forbid running projects outside the Library"
  (with-pollen #t
    (define proj (build-path outside "proj2"))
    (define b (open-file! (file! proj "a.pmd" "x")))
    (set-current-buffer! b)
    (setting-set! 'publish-outside-library 'never #:document b)
    (set! spawns 0)
    (define mark (string-length (activity)))
    (parameterize ([pollen-server-command fake-server] [confirm-run-untrusted-pollen never-ask])
      (check-false (start-pollen-server! b)))
    (check-equal? spawns 0)
    (check-regexp-match #rx"do not allow running projects outside your Library" (activity-since mark))
    (delete-directory/files proj)
    (close-all!)))

(test-case "a server that fails is reported with what it said, and is not left registered"
  (with-pollen #t
    (define b (open-file! (file! (build-path lib "s4") "a.pmd" "x")))
    (set-current-buffer! b)
    (define mark (string-length (activity)))
    (parameterize ([pollen-server-command
                    (lambda (p) (list "/bin/sh" "-c" "echo 'raco: unknown command pollen' >&2; exit 3"))]
                   [confirm-run-untrusted-pollen approve])
      (start-pollen-server! b))
    (check-true (wait-for (lambda () (regexp-match? #rx"stopped \\(exit status 3\\)" (activity-since mark)))))
    (check-regexp-match #rx"Pollen: The Pollen server for s4 stopped \\(exit status 3\\)\\. It said:\nraco: unknown command pollen"
                        (activity-since mark))
    (check-false (pollen-server-running?))
    (close-all!)))

(test-case "no Racket to run it with, or a launcher that cannot start, is reported and raises nothing"
  (with-pollen #t
    (define b (open-file! (file! (build-path lib "s5") "a.pmd" "x")))
    (set-current-buffer! b)
    (define mark (string-length (activity)))
    (parameterize ([scribble-racket-candidates '()] [confirm-run-untrusted-pollen approve])
      (check-false (start-pollen-server! b)))
    (check-regexp-match #rx"Pollen: Starting Pollen needs Racket installed|Pollen: Preview needs Racket installed"
                        (activity-since mark))
    (define mark2 (string-length (activity)))
    (parameterize ([pollen-server-command (lambda (p) (list "/no/such/program"))])
      (check-false (start-pollen-server! b)))
    (check-regexp-match #rx"Could not start the Pollen server" (activity-since mark2))
    (parameterize ([pollen-server-command (lambda (p) (error "boom"))])
      (check-false (start-pollen-server! b)))
    (check-false (pollen-server-running?))
    (close-all!)))

(test-case "a server that never says where is reported after a wait"
  (with-pollen #t
    (define b (open-file! (file! (build-path lib "s6") "a.pmd" "x")))
    (set-current-buffer! b)
    (define mark (string-length (activity)))
    (parameterize ([pollen-url-wait 0.2]
                   [pollen-server-command (lambda (p) (list "/bin/sh" "-c" "echo hello; sleep 30"))]
                   [confirm-run-untrusted-pollen approve])
      (check-not-false (start-pollen-server! b)))
    (check-true (wait-for (lambda () (regexp-match? #rx"did not say where" (activity-since mark)))))
    (check-regexp-match #rx"http://localhost:8080" (activity-since mark))
    (stop-pollen-server! b)
    (close-all!)))

(test-case "Stop with nothing running says so; Stop from another document stops the server that runs"
  (with-pollen #t
    (define a (open-file! (file! (build-path lib "s7") "a.pmd" "x")))
    (define other (open-file! (file! (build-path lib "s8") "b.pmd" "x")))
    (set-current-buffer! a)
    (define mark (string-length (activity)))
    (check-equal? (stop-pollen-server! a) 0)
    (check-regexp-match #rx"No Pollen server is running" (activity-since mark))
    (parameterize ([pollen-server-command fake-server] [confirm-run-untrusted-pollen approve])
      (start-pollen-server! a))
    (check-true (pollen-server-running?))
    (check-false (pollen-server-running? (build-path lib "s8")))
    (check-true (pollen-server-running? (build-path lib "s7")))
    (check-equal? (stop-pollen-server! other) 1 "the only running server is stopped")
    (check-false (pollen-server-running?))
    (close-all!)))

(test-case "quitting stops every server it started: the plumber flush that `exit` runs"
  (with-pollen #t
    (define site (build-path lib "s9"))
    (define a (open-file! (file! site "a.pmd" "x")))
    (set-current-buffer! a)
    (parameterize ([pollen-server-command fake-server] [confirm-run-untrusted-pollen approve])
      (start-pollen-server! a))
    (check-true (wait-for (lambda () (file-exists? (build-path site "child.pid")))))
    (define child (read-pid (build-path site "child.pid")))
    (define pids (for/list ([s (in-list (pollen-servers-running))]) s))
    (check-equal? (length pids) 1)
    (plumber-flush-all (current-plumber))            ; what `exit` does first
    (check-false (pollen-server-running?))
    (check-true (wait-for (lambda () (not (alive? child)))) "the child died with the group")
    (close-all!)))

(stop-all-pollen-servers!)
(delete-directory/files home)
