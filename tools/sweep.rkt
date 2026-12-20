#lang racket/base
;; The house sweep: every tests/*.rkt file one at a time, each under an alarm, the way the lead
;; session checks `main` before a push (docs/DEVELOPMENT.md, Tests; PLAN-2026-12-13 §1.5).
;;
;;   racket tools/sweep.rkt [--timeout SECS] [--log DIR] [--jobs N] [--times FILE]
;;                          [--affected] [--list] [FILE ...]
;;
;; --jobs N     run N files side by side (default 1: serial, as before). The files on `serial-files`
;;              below (timing tests, load-sensitive tests, the Scribble pair, pasteboard users) run
;;              alone, one at a time, after the parallel part: one run each, no retry, and that run's
;;              result counts in the exit code like any other (decisions §11). Output lines and the
;;              tally are the same as a serial run's; only their order differs (a line prints when its
;;              file finishes).
;; --times FILE write each file's wall time, slowest first, then the total of the file times.
;; --known-failures FILE
;;              FILE is a list of (file-name "reason") of failures recorded for this system (the Linux job:
;;              tools/linux-known-failures.rktd, decisions §12, 12a). A listed file that fails is printed
;;              "known" and does not fail the sweep; a listed file that passes fails it ("fixed: take it off
;;              the list"), so the list only shrinks. Every listed file still runs and its log is kept. An
;;              entry (file-name "reason" timing) is a timing test whose result depends on the runner's load, and
;;              (file-name "reason" runner) one that fails on the CI runner but passes elsewhere: either may pass
;;              or fail without failing the sweep.
;; --affected   the FILEs are source files that changed: run only the tests whose compiled
;;              dependency closure (compiled/*_rkt.dep) includes one of them, or is one of them.
;;              Needs the tree compiled. With --list, print those tests and run nothing.
;;
;; One way only, the engine (wave 3, 2026-12-17: the --text% and --engine runs are gone; the tests no
;; longer drive text%). Files run one at a time, so the two Scribble files never overlap (their worker
;; check scans the whole machine). Each file's output goes to DIR/<name>.log; a summary line per file
;; and a final tally are printed. Compile first: this tool does not run `raco make`.
;;
;; Every file runs with RACKMAC_TEST=1 (and RACKMAC_NO_FRONT=1). platform.rkt's config-dir then raises
;; when RACKMAC_HOME is unset, so a test that forgot tests/isolated-home.rkt fails instead of reading
;; or writing the person's real config folder.
;;
;; The log gate: a file whose exit status is 0 still fails when its log holds Racket's
;; "send: no such method" error. Hooks (hook.rkt's run-hook) and the event loop print an exception
;; and go on, so a send of a method a class no longer has (text%'s, as wave 3 removes it) would
;; otherwise pass. The summary line says LOG and the method, class and log line.
(require racket/list racket/string racket/file racket/port racket/system racket/runtime-path
         racket/cmdline)

(define-runtime-path tests-dir "../tests")

;; Tests that must not overlap another test file, each with the reason. --jobs runs them alone,
;; one at a time, after the parallel part. Found by grep on 2026-12-19: tests/timing.rkt's `budget`,
;; assertions on elapsed ms or µs, the system clipboard (`the-clipboard`), and /bin/ps scans.
(define serial-files
  '(;; medians of many rounds, or a budget in ms: another test's load would move them
    ("hook-budget-test.rkt"        . "median-of-rounds cost of the hook budget")
    ("repeat-test.rkt"             . "the recorder must cost under 1 µs a command (paired rounds)")
    ("command-wrap-test.rkt"       . "a wrapped command's cost: median of 41 rounds under 1 µs")
    ("bench-table-test.rkt"        . "a thousand rows shown and painted under 1500 ms")
    ("text-engine-f1-styles-test.rkt" . "ms per typed character against a budget")
    ("text-engine-spell-test.rkt"  . "time budget")
    ("md-view-test.rkt"            . "time budget (tests/timing.rkt)")
    ("fileio-test.rkt"             . "time budget (tests/timing.rkt)")
    ("lib-index-test.rkt"          . "time budgets (tests/timing.rkt)")
    ("lib-search-test.rkt"          . "time budgets (tests/timing.rkt)")
    ("lib-watch-test.rkt"          . "time budgets and file-watch latency")
    ("workflow-test.rkt"           . "time budget, and the system clipboard")
    ("docx-edit-test.rkt"          . "time budget")
    ("docx-view-test.rkt"          . "time budget")
    ("annotation-panel-test.rkt"   . "time budget")
    ("pandoc-test.rkt"             . "time budget (a subprocess)")
    ("pdf-export-test.rkt"         . "time budget (a subprocess)")
    ("recovery-test.rkt"           . "time budget")
    ;; load-sensitive: they passed alone and failed or timed out beside other files (restart plan 2.1)
    ("command-context-test.rkt"    . "load-sensitive: a 1 µs budget for the command context")
    ("code-engine-test.rkt"        . "load-sensitive: timing on a 5 MB file")
    ("status-bar-test.rkt"         . "load-sensitive: times out at 240 s under load")
    ("outline-engines-test.rkt"    . "load-sensitive: times out at 240 s under load")
    ("docling-structure-law-test.rkt" . "load-sensitive: times out at 240 s under load")
    ;; the Scribble pair: the worker check scans the whole machine's processes (/bin/ps)
    ("scribble-build-test.rkt"     . "scans every process for build workers")
    ("scribble-preview-test.rkt"   . "scans every process for build workers")
    ;; the system pasteboard is one per machine
    ("clipboard-history-test.rkt"  . "system clipboard")
    ("context-menu-test.rkt"       . "system clipboard")
    ("lib-sidebar-test.rkt"        . "system clipboard")
    ("md-copy-test.rkt"            . "system clipboard")
    ("paste-table-test.rkt"        . "system clipboard")
    ("task-heading-test.rkt"       . "system clipboard")))

(define (serial-file? f)
  (define-values (_d n _) (split-path f))
  (and (assoc (path->string n) serial-files) #t))

(provide log-problems serial-files serial-file? run-all affected-tests timeout log-dir)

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
  (environment-variables-set! env #"RACKMAC_TEST" #"1")   ; config-dir refuses the real home without RACKMAC_HOME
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

;; ---- affected-only: the compiled dependency closure -------------------------------------------

;; The files a compiled module's .dep lists. A .dep is one s-expression
;; (version vm (sha . sha) dependency ...); a dependency is a complete path as bytes, (indirect . bytes)
;; for a path reached through another module, or (collects ...) for the installation (skipped).
(define (dep-file src)
  (define-values (dir name _) (split-path src))
  (build-path dir "compiled" (path-add-extension (path-replace-extension name #"") #"_rkt.dep")))

(define (direct-deps src)
  (define dep (dep-file src))
  (define d (and (file-exists? dep) (with-handlers ([void (lambda (_) #f)]) (call-with-input-file dep read))))
  (if (and (pair? d) (list? d) (> (length d) 3))
      (for*/list ([x (in-list (cdddr d))]
                  [b (in-value (if (and (pair? x) (eq? (car x) 'indirect)) (cdr x) x))]
                  #:when (bytes? b))
        (simplify-path (bytes->path b)))
      '()))

;; All files `src` depends on, directly or not, among files with a .dep (the project's own).
(define (closure src)
  (define seen (make-hash))
  (let loop ([f (simplify-path (path->complete-path src))])
    (unless (hash-ref seen f #f)
      (hash-set! seen f #t)
      (for-each loop (direct-deps f))))
  seen)

;; The tests (paths) whose closure includes any of `changed` (or that is one of them).
(define (affected-tests tests changed)
  (define want (for/list ([c (in-list changed)]) (simplify-path (path->complete-path c))))
  (for/list ([t (in-list tests)]
             #:when (let ([cl (closure t)]) (for/or ([w (in-list want)]) (hash-ref cl w #f))))
    t))

;; ---- running a list of files ------------------------------------------------------------------

(define racket-exe (let ([p (find-executable-path "racket")]) (and p (resolve-path p))))
(define (racket-gone?) (and racket-exe (not (file-exists? racket-exe))))

;; Runs `targets` with `jobs` at once (the serial-list ones alone afterwards when jobs > 1) and calls
;; (report status secs name problems) as each finishes, under a lock so lines never interleave.
;; Returns a list of (name status secs) in the order of `targets`.
(define (run-all targets jobs report #:runner [runner run-one])
  (define lock (make-semaphore 1))
  (define (do-one f)
    (define-values (status secs name problems) (runner f))
    (call-with-semaphore lock
      (lambda ()
        (when (racket-gone?)
          (eprintf "\nsweep: STOPPED: ~a no longer exists after ~a ran; that test (or something it ran) removed it\n"
                   racket-exe name)
          (exit 2))
        (report status secs name problems)))
    (list name status secs))
  (define-values (alone parallel)
    (if (> jobs 1) (partition serial-file? targets) (values '() targets)))
  (define by-file (make-hash))
  ;; a pool of `jobs` workers pulling from one queue, in the order given (slow ones are not sorted first)
  (define queue (make-channel))
  (define workers
    (for/list ([_ (in-range (max 1 jobs))])
      (thread (lambda ()
                (let loop ()
                  (define f (channel-get queue))
                  (when f
                    (hash-set! by-file f (do-one f))
                    (loop)))))))
  (for ([f (in-list parallel)]) (channel-put queue f))
  (for ([_ workers]) (channel-put queue #f))
  (for-each thread-wait workers)
  (for ([f (in-list alone)]) (hash-set! by-file f (do-one f)))
  (for/list ([f (in-list targets)]) (hash-ref by-file f)))

(module+ main
  (define jobs 1)
  (define times-file #f)
  (define affected? #f)
  (define list-only? #f)
  (define known '())   ; (file-name reason) recorded failures, from --known-failures
  (define files
    (command-line
     #:once-each
     [("--timeout") secs "Seconds per file (default 240)" (timeout (string->number secs))]
     [("--log") dir "Folder for each file's output" (log-dir (string->path dir))]
     [("--jobs") n "Files side by side (default 1); the serial list still runs alone" (set! jobs (string->number n))]
     [("--times") f "Write each file's wall time, slowest first" (set! times-file f)]
     [("--affected") "The FILEs are changed sources: run only the tests that depend on them" (set! affected? #t)]
     [("--list") "With --affected: print the tests and run nothing" (set! list-only? #t)]
     [("--known-failures") f "Recorded failures for this system: they run, and may only be fixed"
                           (set! known (call-with-input-file f read))]
     #:args fs fs))
  (make-directory* (log-dir))
  (define all (all-test-files))
  (define targets
    (cond [affected? (affected-tests all files)]
          [(null? files) all]
          [else (map string->path files)]))
  (when list-only?
    (for ([t (in-list targets)]) (displayln (path->string t)))
    (exit 0))
  (printf "sweep: ~a files, timeout ~as, logs in ~a~a\n" (length targets) (timeout) (log-dir)
          (if (> jobs 1) (format ", ~a jobs" jobs) ""))
  ;; A tripwire: the racket executable has twice vanished mid-sweep (2026-12-16 16:57, 2026-12-17
  ;; 00:01; cause unknown). After each file the sweep checks it is still there, and stops naming the
  ;; file that just ran when it is not, so the next time says which test did it.
  (define results
    (run-all targets jobs
             (lambda (status secs name problems)
               (printf "~a ~a ~as\n" (case status [(pass) "ok     "] [(fail) "FAIL   "] [(log) "LOG    "] [else "TIMEOUT"])
                       name (real->decimal-string secs 1))
               (for ([p (in-list problems)]) (printf "          no such method: ~a\n" p))
               (flush-output))))
  (when times-file
    (with-output-to-file times-file #:exists 'truncate
      (lambda ()
        (for ([r (in-list (sort results > #:key caddr))])
          (printf "~a ~a\n" (real->decimal-string (caddr r) 1) (car r)))
        (printf "total ~a (sum of file times)\n" (real->decimal-string (apply + (map caddr results)) 1)))))
  (define (known? r) (assoc (car r) known))
  (define bad (filter (lambda (r) (not (eq? (cadr r) 'pass))) results))
  (define bad-known (filter known? bad))
  (define bad-new (filter (lambda (r) (not (known? r))) bad))
  ;; an entry ending in 'timing or 'runner passes or fails with the machine: passing is not "fixed"
  (define fixed (filter (lambda (r) (and (known? r) (eq? (cadr r) 'pass) (not (or (memq 'timing (known? r)) (memq 'runner (known? r)))))) results))
  (printf "\n~a of ~a files passed\n" (- (length results) (length bad)) (length results))
  (for ([r (in-list bad-new)]) (printf "  ~a ~a\n" (cadr r) (car r)))
  (for ([r (in-list bad-known)]) (printf "  known ~a ~a: ~a\n" (cadr r) (car r) (cadr (known? r))))
  (for ([r (in-list fixed)]) (printf "  fixed ~a: it passes now, take it off the known-failures list\n" (car r)))
  (exit (if (and (null? bad-new) (null? fixed)) 0 1)))
