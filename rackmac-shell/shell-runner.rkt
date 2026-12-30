#lang racket/base
;; Runs a shell's code from a document (rackmac #1023) as the person's terminal would: with their rights, in the folder of the document. A shell is there to start other programs and to
;; work on files, so the sandbox of code-runner.rkt would leave nothing of it. Whoever calls this has asked the person first, each time for a text and a folder that are new (code-question.rkt).
(require racket/contract/base racket/file racket/port racket/string
         (only-in "../rally/rally/platform/processes.rkt" launch-worker worker-kill! worker-stderr worker-stdin worker-stdout worker-subprocess))
(provide
 (contract-out
  [shell-languages (listof string?)]                 ; "shell" is the person's own, when it is one of the others
  [shell-name (-> string? string?)]
  ;; Starts the text in a folder, and returns at once with what stops it and all that it started. on-end: called on another thread, once, with what it printed, what it printed as errors,
  ;; and why it ended otherwise than well, or #f.
  [run-shell (-> (apply or/c shell-languages) string? path? #:on-end (-> string? string? (or/c #f string?) any) (-> any))]
  [shell-runner (-> procedure?)]                     ; run-shell, or the stand-in of a test
  [run-shell-with! (-> procedure? void?)]))

(define names (hash "sh" "shell" "shell" "shell" "bash" "Bash" "zsh" "Zsh"))
(define shell-languages (sort (hash-keys names) string<?))
(define (shell-name l) (hash-ref names l))
(define most-bytes 200000)     ; that are read of what it prints; more ends it. It has no limit of time: Stop Code ends it

(define windows? (eq? (system-type) 'windows))
;; An application on a Mac is started without the folders that a terminal has on its path.
(define more-folders (if (eq? (system-type) 'macosx) '("/opt/homebrew/bin" "/usr/local/bin") '()))
(define (the-path)
  (define its (or (getenv "PATH") ""))
  (string-join (append (filter (lambda (f) (and (directory-exists? f) (not (member f (string-split its ":"))))) more-folders) (list its)) (if windows? ";" ":")))

(define (program-of language)
  (define own (let ([m (regexp-match #rx"/(sh|bash|zsh)$" (or (getenv "SHELL") ""))]) (and m (cadr m))))
  (define name (if (string=? language "shell") (or own "sh") language))
  (cond
    ;; the bash.exe of Windows itself starts another system, where the files of this one have other names
    [windows? (define git (build-path (or (getenv "ProgramFiles") "C:\\Program Files") "Git" "bin" (string-append name ".exe")))
              (define found (find-executable-path (string-append name ".exe")))
              (cond [(file-exists? git) git] [(and found (not (regexp-match? #rx"(?i:system32|windowsapps)" (path->string found)))) found] [else #f])]
    [else (for/or ([f (in-list (string-split (the-path) ":"))]) (define p (build-path f name)) (and (absolute-path? f) (file-exists? p) p))]))

(define (run-shell language text folder #:on-end on-end)
  (define stopped (make-semaphore 0))
  (void (thread (lambda ()
                  (define-values (printed errors why)
                    (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a shell's code did not run: ~a" (exn-message e)) (values "" "" "The code could not be started."))])
                      (run! language text folder stopped)))
                  (on-end printed errors why))))
  (lambda () (semaphore-post stopped)))
(define runner run-shell)
(define (shell-runner) runner)
(define (run-shell-with! proc) (set! runner proc))

(define (run! language text folder stopped)
  (define exe (program-of language))
  (cond
    [(not exe) (values "" "" (format "~a was not found on this computer." (if (string=? (shell-name language) "shell") "A shell" (shell-name language))))]
    [else
     ;; From a file, so that the code itself is not what a program in it reads as its input
     (define script (make-temporary-file "rackmac-code-~a.sh"))
     (dynamic-wind
      void
      (lambda ()
        (call-with-output-file script #:exists 'truncate (lambda (out) (write-string text out) (newline out)))
        (define environment (environment-variables-copy (current-environment-variables)))
        (environment-variables-set! environment #"PATH" (string->bytes/locale (the-path)))
        (wait-for (parameterize ([current-directory folder] [current-environment-variables environment] [current-subprocess-custodian-mode 'kill] [subprocess-group-enabled #t]) (launch-worker exe (list (path->string script))))
                  stopped))
      (lambda () (delete-directory/files script #:must-exist? #f)))]))

(define (wait-for w stopped)
  (close-output-port (worker-stdin w))
  (define too-much (make-semaphore 0))
  (define (reading in)         ; -> the bytes, and the thread that reads them
    (define kept (open-output-bytes))
    (values kept (thread (lambda () (copy-port (make-limited-input-port in most-bytes #f) kept) (when (>= (file-position kept) most-bytes) (semaphore-post too-much))))))
  (define-values (printed reads-printed) (reading (worker-stdout w)))
  (define-values (errors reads-errors) (reading (worker-stderr w)))
  (define why
    (sync (wrap-evt (worker-subprocess w) (lambda (p) (let ([code (subprocess-status p)]) (and (not (eqv? code 0)) (format "The code ended with the error ~a." code)))))
          (wrap-evt stopped (lambda (_) "Stopped."))
          (wrap-evt too-much (lambda (_) "Stopped, since it printed too much."))))
  (worker-kill! w)
  (for ([t (in-list (list reads-printed reads-errors))]) (sync/timeout 0.5 t))
  (define (words port) (bytes->string/utf-8 (get-output-bytes port) #\?))
  (values (words printed) (words errors) why))
