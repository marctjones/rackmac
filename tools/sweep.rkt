#lang racket/base
;; The house sweep: every tests/*.rkt file one at a time, each under an alarm, the way the lead
;; session checks `main` before a push (docs/DEVELOPMENT.md, Tests; PLAN-2026-12-13 §1.5).
;;
;;   racket tools/sweep.rkt [--timeout SECS] [--log DIR] [FILE ...]
;;
;; One way only, the engine (wave 3, 2026-12-17: the --text% and --engine runs are gone; the tests no
;; longer drive text%). Files run one at a time, so the two Scribble files never overlap (their worker
;; check scans the whole machine). Each file's output goes to DIR/<name>.log; a summary line per file
;; and a final tally are printed. Compile first: this tool does not run `raco make`.
;;
;; The log gate: a file whose exit status is 0 still fails when its log holds Racket's
;; "send: no such method" error. Hooks (hook.rkt's run-hook) and the event loop print an exception
;; and go on, so a send of a method a class no longer has (text%'s, as wave 3 removes it) would
;; otherwise pass. The summary line says LOG and the method, class and log line.
(require racket/list racket/string racket/file racket/port racket/system racket/runtime-path
         racket/cmdline)

(define-runtime-path tests-dir "../tests")

(provide log-problems)

(define timeout (make-parameter 240))   ; parameters: main (a submodule) sets them
(define log-dir (make-parameter (build-path (find-system-path (quote temp-dir)) "rackmac-sweep")))

;; What in a file's log fails it although the file exited 0: each "send: no such method" error, as
;; a string "METHOD on CLASS (log line N)". Racket prints the method and class on the two lines after it.
(define (log-problems text)
  (define lines (list->vector (string-split text "\n" #:trim? #f)))
  (define (field i key)
    (and (< i (vector-length lines))
         (let ([m (regexp-match (pregexp (string-append "^\\s*" key ":\\s*(.*?)\\s*$")) (vector-ref lines i))])
           (and m (cadr m)))))
  (for/list ([i (in-range (vector-length lines))]
             #:when (regexp-match? #rx"send: no such method" (vector-ref lines i)))
    (format "~a on ~a (log line ~a)"
            (or (field (+ i 1) "method name") "?") (or (field (+ i 2) "class name") "?") (add1 i))))

(define (all-test-files)
  (sort (for/list ([p (in-list (directory-list tests-dir #:build? #t))]
                   #:when (regexp-match? #rx"[.]rkt$" (path->string p)))
          p)
        string<? #:key path->string))

;; Runs one file; returns (values status seconds name problems), status 'pass, 'fail, 'log or 'timeout;
;; problems are log-problems' strings ('log: the file passed but its log has them).
(define (run-one f)
  (define name (let-values ([(_d n _) (split-path f)]) (path->string n)))
  (define log (build-path (log-dir) (string-append name ".log")))
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RACKMAC_NO_FRONT" #"1")
  (define raco (find-executable-path "raco"))
  (define start (current-inexact-milliseconds))
  (define-values (proc out in err)
    (parameterize ([current-environment-variables env])
      (subprocess #f #f 'stdout raco "test" (path->string f))))
  (close-output-port in)
  (define sink (open-output-file log #:exists 'truncate))
  (define pump (thread (lambda () (copy-port out sink) (close-output-port sink))))
  (define done (sync/timeout (timeout) proc))
  (unless done (subprocess-kill proc #t))
  (thread-wait pump)
  (close-input-port out)
  (define secs (/ (- (current-inexact-milliseconds) start) 1000.0))
  (define problems (log-problems (file->string log)))
  (values (cond [(not done) 'timeout]
                [(not (zero? (subprocess-status proc))) 'fail]
                [(pair? problems) 'log]
                [else 'pass])
          secs
          name
          problems))

(module+ main
  (define files
    (command-line
     #:once-each
     [("--timeout") secs "Seconds per file (default 240)" (timeout (string->number secs))]
     [("--log") dir "Folder for each file's output" (log-dir (string->path dir))]
     #:args fs fs))
  (make-directory* (log-dir))
  (define targets (if (null? files) (all-test-files) (map string->path files)))
  (printf "sweep: ~a files, timeout ~as, logs in ~a\n" (length targets) (timeout) (log-dir))
  ;; A tripwire: the racket executable has twice vanished mid-sweep (2026-12-16 16:57, 2026-12-17
  ;; 00:01; cause unknown). After each file the sweep checks it is still there, and stops naming the
  ;; file that just ran when it is not, so the next time says which test did it.
  (define racket-exe (let ([p (find-executable-path "racket")]) (and p (resolve-path p))))
  (define (racket-gone?) (and racket-exe (not (file-exists? racket-exe))))
  (define results
    (for/list ([f (in-list targets)])
      (define-values (status secs name problems) (run-one f))
      (when (racket-gone?)
        (eprintf "\nsweep: STOPPED: ~a no longer exists after ~a ran; that test (or something it ran) removed it\n"
                 racket-exe name)
        (exit 2))
      (printf "~a ~a ~as\n" (case status [(pass) "ok     "] [(fail) "FAIL   "] [(log) "LOG    "] [else "TIMEOUT"])
              name (real->decimal-string secs 1))
      (for ([p (in-list problems)]) (printf "          no such method: ~a\n" p))
      (flush-output)
      (cons name status)))
  (define bad (filter (lambda (r) (not (eq? (cdr r) 'pass))) results))
  (printf "\n~a of ~a files passed\n" (- (length results) (length bad)) (length results))
  (for ([r (in-list bad)]) (printf "  ~a ~a\n" (cdr r) (car r)))
  (exit (if (null? bad) 0 1)))
