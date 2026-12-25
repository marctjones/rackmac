#lang racket/base
;; Runs a block of code from a note (rackmac #770). The code may be a stranger's, so it never runs in Rackmac: it is a program of its own that the system holds
;; (Rally's launch-sandboxed-worker). It has the language's own files and the file with its text, and nothing else: no files of the person's, no writing, no network, no other
;; program, no input. Where the system cannot hold it, it does not run. Which program runs it is decided here, and nothing in the note has a say in that.
;; Whoever calls this has asked the person first (code-approvals.rkt).
(require racket/contract/base racket/file racket/list racket/path racket/port racket/string (only-in compiler/find-exe find-exe)
         (only-in "../rally/rally/platform/processes.rkt" launch-sandboxed-worker sandbox-problem worker-kill! worker-memory-limited? worker-stderr worker-stdin worker-stdout worker-subprocess worker-wait))
(provide
 (contract-out
  [code-languages (listof string?)]                 ; as a block is called
  [language-name (-> string? string?)]
  ;; Starts the text, and returns at once with what stops it. on-end: called on another thread, once, with what it printed and with why it ended early, or #f.
  [run-code (-> (apply or/c code-languages) string? #:on-end (-> string? (or/c #f string?) any) (-> any))]
  [code-runner (-> procedure?)]                      ; run-code, or the stand-in of a test
  [run-code-with! (-> procedure? void?)]
  [clean-output (-> string? string?)]))              ; without what a text could hide or steer with, and not longer than a note bears

(define code-languages '("racket" "python"))
(define (language-name l) (if (string=? l "racket") "Racket" "Python"))
(define most-seconds 60)
(define most-megabytes 1024)
(define most-bytes 200000)     ; that are read of what it prints; more ends it

;; ---- the programs -----------------------------------------------------------------------------------

(define (followed path)
  (let loop ([p (simplify-path (path->complete-path path))] [n 0])
    (if (and (link-exists? p) (< n 40)) (loop (simplify-path (path->complete-path (resolve-path p) (path-only p))) (add1 n)) p)))
(define (up path n) (if (zero? n) path (up (simplify-path (build-path path 'up)) (sub1 n))))
(define (there paths) (filter (lambda (p) (and p (or (file-exists? p) (directory-exists? p)))) paths))
(define (first-program names)
  (for/or ([n (in-list names)])
    (define p (if (string? n) (find-executable-path n) n))
    (and p (file-exists? p) (followed p))))
;; What a program below this folder reads: all of it, but for the system's own, of which it is given the parts that are the language's.
(define (files-of folder name)
  (if (member (path->string (path->directory-path folder)) '("/usr/" "/usr/local/"))
      (append (there (list (build-path folder "share" name) (build-path "/etc" name)))
              (for/list ([p (in-list (if (directory-exists? (build-path folder "lib")) (directory-list (build-path folder "lib") #:build? #t) '()))]
                         #:when (string-prefix? (path->string (file-name-from-path p)) name)) p))
      (list folder)))

;; -> the program, its arguments before the file, and what it reads; or #f three times when the language is not on this computer
(define (program-for language)
  (cond
    [(string=? language "racket")
     (define exe (first-program (list (find-exe) "racket" (string->path "/opt/homebrew/bin/racket") (string->path "/usr/local/bin/racket"))))
     (define folder (and exe (if (eq? (system-type) 'windows) (path-only exe) (up (path-only exe) 1))))
     (if exe (values exe '() (files-of folder "racket")) (values #f #f #f))]
    [else
     (define windows? (eq? (system-type) 'windows))
     (define found
       (first-program (if windows? '("python.exe") (append (map string->path '("/opt/homebrew/bin/python3" "/usr/local/bin/python3" "/Library/Frameworks/Python.framework/Versions/Current/bin/python3")) '("python3")))))
     ;; macOS's own python3 only starts another program, and so does the one in WindowsApps
     (define exe (and found (not (and (eq? (system-type) 'macosx) (string=? (path->string found) "/usr/bin/python3"))) (not (regexp-match? #rx"WindowsApps" (path->string found))) found))
     (define folder (and exe (if windows? (path-only exe) (up (path-only exe) 1))))
     ;; the python3 of a framework starts the one that is in an application inside it, which the system does not let it do here
     (define inner (and exe (build-path folder "Resources" "Python.app" "Contents" "MacOS" "Python")))
     (define homebrew (if (and exe (regexp-match? #rx"^/opt/homebrew/" (path->string exe))) (there (map string->path '("/opt/homebrew/opt" "/opt/homebrew/Cellar"))) '()))
     (if exe
         (values (if (file-exists? inner) inner exe) '("-I" "-B") (append (files-of folder "python") homebrew))
         (values #f #f #f))]))

;; ---- running ----------------------------------------------------------------------------------------

(define (run-code language text #:on-end on-end)
  (define stopped (make-semaphore 0))
  (void (thread (lambda ()
                  (define-values (printed why)
                    (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a block of code did not run: ~a" (exn-message e)) (values "" "The code could not be started."))])
                      (run! language text stopped)))
                  (on-end printed why))))
  (lambda () (semaphore-post stopped)))
(define runner run-code)      ; no parameter: the window's callbacks would not see a test's
(define (code-runner) runner)
(define (run-code-with! proc) (set! runner proc))

(define (run! language text stopped)
  (define problem (sandbox-problem))
  (define-values (exe arguments read) (if problem (values #f #f #f) (program-for language)))
  (cond
    [problem (values "" (string-append "Code cannot be run safely on this computer, so it was not run. " problem))]
    [(not exe) (values "" (format "~a was not found on this computer." (language-name language)))]
    [else
     (define folder (make-temporary-directory "rackmac-code-~a"))
     (dynamic-wind
      void
      (lambda ()
        (define file (build-path folder (if (string=? language "racket") "block.rkt" "block.py")))
        (call-with-output-file file #:permissions #o600 (lambda (out) (write-string (if (string=? language "racket") (as-module text) text) out)))
        (define w (launch-sandboxed-worker exe (append arguments (list (path->string file))) #:read (append read (list file)) #:memory-limit most-megabytes))
        (dynamic-wind void (lambda () (wait-for w stopped folder)) (lambda () (worker-kill! w))))
      (lambda () (delete-directory/files folder #:must-exist? #f)))]))

;; On the first line, so that a message names the lines as they are in the note.
(define (as-module text) (if (regexp-match? #px"^\\s*(?:#lang\\s|#!|\\(module\\s)" text) text (string-append "#lang racket " text)))

(define (wait-for w stopped folder)
  (close-output-port (worker-stdin w))
  (define too-much (make-semaphore 0))
  (define (reader port)
    (define kept (open-output-bytes))
    (values kept (thread (lambda ()
                           (copy-port (make-limited-input-port port most-bytes #f) kept)
                           (unless (eof-object? (peek-byte port)) (semaphore-post too-much))))))
  (define-values (out out-thread) (reader (worker-stdout w)))
  (define-values (err err-thread) (reader (worker-stderr w)))
  (define why
    (sync (wrap-evt (worker-subprocess w) (lambda (_) #f))
          (wrap-evt stopped (lambda (_) "Stopped."))
          (wrap-evt too-much (lambda (_) "Stopped, since it printed too much."))
          (wrap-evt (alarm-evt (+ (current-inexact-monotonic-milliseconds) (* 1000 most-seconds)) #t) (lambda (_) (format "Stopped after ~a seconds." most-seconds)))))
  (worker-kill! w)
  (void (sync/timeout 2 (thread-dead-evt out-thread)) (sync/timeout 2 (thread-dead-evt err-thread)))
  (define (words port) (let ([s (bytes->string/utf-8 (get-output-bytes port) #\?)]) (for/fold ([s s]) ([f (in-list (list (path->string (path->directory-path (followed folder))) (path->string (path->directory-path folder))))]) (string-replace s f ""))))
  (define-values (printed errors) (values (words out) (words err)))
  (values (string-append printed (if (or (string=? printed "") (string=? errors "") (string-suffix? printed "\n")) "" "\n") errors)
          (or why (and (eq? #t (worker-memory-limited? w)) "Stopped, since it used too much memory."))))

;; ---- what it printed --------------------------------------------------------------------------------

(define most-lines 200)
(define most-characters 20000)
(define (clean-output s)
  (define plain
    (regexp-replaces s '([#px"\e\\[[0-9;?]*[A-Za-z]" ""] [#rx"\r\n?" "\n"] [#px"(?![\n\t])\\p{Cc}" ""] [#px"[\u200E\u200F\u202A-\u202E\u2028\u2029\u2060-\u206F\uFEFF]" ""] [#px"\\s+$" ""])))
  (define short (if (> (string-length plain) most-characters) (substring plain 0 most-characters) plain))
  (define lines (string-split short "\n" #:trim? #f))
  (define fewer (if (> (length lines) most-lines) (take lines most-lines) lines))
  (define cut? (or (< (string-length short) (string-length plain)) (< (length fewer) (length lines))))
  (string-append (string-join fewer "\n") (if cut? "\n\u2026 (the rest was left out)" "")))
