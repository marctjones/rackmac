#lang racket/base
;; The house sweep: every tests/*.rkt file one at a time, each under an alarm, the way the lead
;; session checks `main` before a push (docs/DEVELOPMENT.md, Tests; PLAN-2026-12-13 §1.5).
;;
;;   racket tools/sweep.rkt [--engine | --text%] [--timeout SECS] [--log DIR] [FILE ...]
;;
;; Plain text opens in the new text engine by default since 2026-12-16, so a plain run is the engine
;; run; --text% sets RACKMAC_TEXT_ENGINE=0 for what is still on text% until Wave G removes it, and
;; --engine (kept for old commands) sets RACKMAC_TEXT_ENGINE=1 for every file, so plain text opens in the new text engine
;; unless a test or a settings file says otherwise (rackmac/lang-plain-text.rkt). Files run one at a
;; time, so the two Scribble files never overlap (their worker check scans the whole machine).
;; Each file's output goes to DIR/<name>.log; a summary line per file and a final tally are printed.
;; Compile first: this tool does not run `raco make`.
(require racket/list racket/string racket/file racket/port racket/system racket/runtime-path
         racket/cmdline)

(define-runtime-path tests-dir "../tests")

(define engine? #f)
(define text%? #f)
(define timeout 240)
(define log-dir (build-path (find-system-path 'temp-dir) "rackmac-sweep"))

(define files
  (command-line
   #:once-each
   #:once-any
   [("--engine") "Run with RACKMAC_TEXT_ENGINE=1 (the default now)" (set! engine? #t)]
   [("--text%") "Run with RACKMAC_TEXT_ENGINE=0: plain text in text%" (set! text%? #t)]
   #:once-each
   [("--timeout") secs "Seconds per file (default 240)" (set! timeout (string->number secs))]
   [("--log") dir "Folder for each file's output" (set! log-dir (string->path dir))]
   #:args fs fs))

(define (all-test-files)
  (sort (for/list ([p (in-list (directory-list tests-dir #:build? #t))]
                   #:when (regexp-match? #rx"[.]rkt$" (path->string p)))
          p)
        string<? #:key path->string))

;; Runs one file; returns (values status seconds name), status 'pass, 'fail or 'timeout.
(define (run-one f)
  (define name (let-values ([(_d n _) (split-path f)]) (path->string n)))
  (define log (build-path log-dir (string-append name ".log")))
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RACKMAC_NO_FRONT" #"1")
  (when engine? (environment-variables-set! env #"RACKMAC_TEXT_ENGINE" #"1"))
  (when text%? (environment-variables-set! env #"RACKMAC_TEXT_ENGINE" #"0"))
  (define raco (find-executable-path "raco"))
  (define start (current-inexact-milliseconds))
  (define-values (proc out in err)
    (parameterize ([current-environment-variables env])
      (subprocess #f #f 'stdout raco "test" (path->string f))))
  (close-output-port in)
  (define sink (open-output-file log #:exists 'truncate))
  (define pump (thread (lambda () (copy-port out sink) (close-output-port sink))))
  (define done (sync/timeout timeout proc))
  (unless done (subprocess-kill proc #t))
  (thread-wait pump)
  (close-input-port out)
  (define secs (/ (- (current-inexact-milliseconds) start) 1000.0))
  (values (cond [(not done) 'timeout]
                [(zero? (subprocess-status proc)) 'pass]
                [else 'fail])
          secs
          name))

(module+ main
  (make-directory* log-dir)
  (define targets (if (null? files) (all-test-files) (map string->path files)))
  (printf "sweep: ~a files, engine ~a, timeout ~as, logs in ~a\n"
          (length targets) (if text%? "off (text%)" "on") timeout log-dir)
  ;; A tripwire: the racket executable has twice vanished mid-sweep (2026-12-16 16:57, 2026-12-17
  ;; 00:01; cause unknown). After each file the sweep checks it is still there, and stops naming the
  ;; file that just ran when it is not, so the next time says which test did it.
  (define racket-exe (let ([p (find-executable-path "racket")]) (and p (resolve-path p))))
  (define (racket-gone?) (and racket-exe (not (file-exists? racket-exe))))
  (define results
    (for/list ([f (in-list targets)])
      (define-values (status secs name) (run-one f))
      (when (racket-gone?)
        (eprintf "\nsweep: STOPPED: ~a no longer exists after ~a ran; that test (or something it ran) removed it\n"
                 racket-exe name)
        (exit 2))
      (printf "~a ~a ~as\n" (case status [(pass) "ok     "] [(fail) "FAIL   "] [else "TIMEOUT"])
              name (real->decimal-string secs 1))
      (flush-output)
      (cons name status)))
  (define bad (filter (lambda (r) (not (eq? (cdr r) 'pass))) results))
  (printf "\n~a of ~a files passed\n" (- (length results) (length bad)) (length results))
  (for ([r (in-list bad)]) (printf "  ~a ~a\n" (cdr r) (car r)))
  (exit (if (null? bad) 0 1)))
