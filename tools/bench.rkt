#lang racket/base
;; Absolute performance numbers for one tree (#617 follow-up): startup, memory, large files, keystroke latency.
;;
;;   racket tools/bench.rkt [--tree DIR] [--rounds N] [--out FILE.rktd] [--summary FILE.md] [--gate]
;;
;; Every measurement runs in a fresh process with a throwaway RACKMAC_HOME; each is taken ROUNDS times (default 5)
;; and the median is kept. RALLY_HOST picks the window system as for the app (cocoa on macOS, gtk on Linux under a
;; display: `xvfb-run -a racket tools/bench.rkt`; RALLY_HOST=headless measures everything but the window system).
;;
;; What it measures:
;;   launch-ms            process start to the window open on a short note, as app.rkt's main does it:
;;                        host-ms + require-ms + builtins-ms + window-ms + documents-ms + Racket's own start
;;   mem-launch-mb        memory in use then
;;   host-ms              requiring Rally's host, the window system (tools/bench-worker.rkt)
;;   require-ms           requiring rackmac/app.rkt after it: the core
;;   builtins-ms          loading the built-ins a launch loads, in one batch (those that load on first use wait, #618);
;;                        builtins-deferred-ms loading those after the launch is ready; builtins-gc-ms the collector's share;
;;                        builtin:NAME-ms each one's share
;;   mem-core-mb          memory in use after the core; mem-builtins-mb after the built-ins
;;   NOTE:open-ms         reading a note, building its state and drawing the first frame
;;   NOTE:mem-mb          memory in use with that note open
;;   NOTE:key-ms          one keystroke (insert, caret, a full frame at 1100x800 @2x), the median of 40
;;   NOTE:key-alloc-kb    what one keystroke allocates, the median of 40: work counted, not time
;;   for NOTE in 300k-plain, 300k-formatted (the fixture notes-300k.md), 512k-* (the largest normal note: the fixture
;;   and more of it, cut at a paragraph) and 5mb-plain, 5mb-formatted (the fixture 17 times)
;;
;; Budgets are in tools/bench-budgets.rktd. A number over its budget is reported, never failed: a shared CI machine's
;; absolute times vary too much to gate on (tools/keystroke-ab.rkt gates relative slowdowns). The budgets are for a
;; fixed machine, such as the owner's Mac.
;;
;; --gate (owner, 2026-12-21): typing in a normal note, up to 512 KB, stays within one 60 Hz frame (16 ms). It measures
;; only the 512k notes and fails when a budget marked `gate` is over. Those budgets are allocations, which do not vary
;; with the machine's load as times do (#717). Huge notes (5 MB) are best effort: reported, never gated.
(require racket/cmdline racket/file racket/list racket/math racket/port racket/pretty racket/runtime-path
         racket/string racket/system)

(define-runtime-path here ".")
(define tree (simplify-path (build-path here 'up)))
(define rounds 5)
(define out-file #f)
(define summary-file (getenv "GITHUB_STEP_SUMMARY"))
(define gate? #f)
(command-line
 #:once-each
 [("--tree") dir "The checkout to measure (default: this one)" (set! tree (path->complete-path dir))]
 [("--rounds") n "Measurements per number (default 5)" (set! rounds (string->number n))]
 [("--out") f "Write the results here as a .rktd" (set! out-file f)]
 [("--summary") f "Append a Markdown table here (default: $GITHUB_STEP_SUMMARY)" (set! summary-file f)]
 [("--gate") "Only the normal-note keystroke work, failing on a gated budget" (set! gate? #t)])

(define racket-exe (find-executable-path (find-system-path 'exec-file)))
(define keys 40)

;; Runs racket with ARGS and EXTRA environment in a fresh throwaway home; the output and the wall time in ms.
(define (run-racket args #:env [extra '()])
  (define home (make-temporary-file "rackmac-bench~a" 'directory))
  (with-output-to-file (build-path home "init.rkt")
    (lambda () (printf "#lang rackmac\n(define-command (bench-smoke) (insert-text \"x\"))\n")))
  (define env (environment-variables-copy (current-environment-variables)))
  (for ([kv (in-list (append `(("RACKMAC_HOME" . ,(path->string home)) ("RACKMAC_NO_FRONT" . "1")) extra))])
    (environment-variables-set! env (string->bytes/utf-8 (car kv)) (string->bytes/utf-8 (cdr kv))))
  (define t0 (current-inexact-milliseconds))
  (define-values (proc out in err)
    (parameterize ([current-environment-variables env] [current-directory tree])
      (apply subprocess #f #f 'stdout racket-exe (map (lambda (a) (if (path? a) (path->string a) a)) args))))
  (close-output-port in)
  (define text (port->string out))
  (close-input-port out)
  (subprocess-wait proc)
  (define ms (- (current-inexact-milliseconds) t0))
  (delete-directory/files home #:must-exist? #f)
  (values text (subprocess-status proc) ms home t0))

(define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))

;; name -> list of samples
(define samples (make-hash))
(define order '())
(define (record! name v)
  (unless (hash-ref samples name #f) (set! order (cons name order)))
  (hash-update! samples name (lambda (l) (cons v l)) '()))

(define (fail what text)
  (eprintf "bench: ~a failed:\n~a\n" what text)
  (exit 1))

;; Each "key value" (or "key name value") line of a worker's output, recorded under PREFIX.
(define (record-lines! text prefix keep)
  (for ([line (in-list (string-split text "\n"))])
    (define parts (string-split line))
    (cond [(and (= (length parts) 2) (member (car parts) keep) (string->number (cadr parts)))
           (record! (string-append prefix (car parts)) (string->number (cadr parts)))]
          [(and (= (length parts) 3) (member (car parts) keep) (string->number (caddr parts)))
           (record! (string-append prefix (car parts) ":" (cadr parts)) (string->number (caddr parts)))])))

(define big-note
  (let ([p (make-temporary-file "rackmac-bench-5mb~a.md")]
        [src (file->string (build-path tree "rackmac-markdown" "tests" "fixtures" "notes-300k.md"))])
    (call-with-output-file p #:exists 'truncate
      (lambda (o) (for ([i 17]) (write-string src o))))
    p))
;; The largest normal note: the fixture and as much more of it as fits in 512 KB, cut after a paragraph.
(define normal-note
  (let* ([p (make-temporary-file "rackmac-bench-512k~a.md")]
         [src (file->string (build-path tree "rackmac-markdown" "tests" "fixtures" "notes-300k.md"))]
         [both (string-append src src)]
         [cut (let loop ([n (min (string-length both) (* 512 1024))])
                (if (and (> n 1) (not (and (char=? (string-ref both (- n 1)) #\newline)
                                           (char=? (string-ref both (- n 2)) #\newline))))
                    (loop (sub1 n))
                    n))])
    (call-with-output-file p #:exists 'truncate (lambda (o) (write-string (substring both 0 cut) o)))
    p))


(for ([r (in-range rounds)])
  (eprintf "bench: round ~a of ~a\n" (add1 r) rounds)
  ;; The launch and its breakdown.
  (unless gate?
   (let-values ([(text status ms home spawned) (run-racket (list (build-path tree "tools" "bench-worker.rkt") tree)
                                                          #:env '(("RACKMAC_TEST" . "1")))])
    (unless (eqv? status 0) (fail "bench-worker" text))
    (for ([line (in-list (string-split text "\n"))])
      (define parts (string-split line))
      (when (pair? parts)
        (case (car parts)
          [("host") (record! "host-ms" (string->number (cadr parts)))]
          [("require") (record! "require-ms" (string->number (cadr parts)))]
          [("mem-core") (record! "mem-core-mb" (string->number (cadr parts)))]
          [("builtins") (record! "builtins-ms" (string->number (cadr parts)))]
          [("builtins-gc") (record! "builtins-gc-ms" (string->number (cadr parts)))]
          [("mem-builtins") (record! "mem-builtins-mb" (string->number (cadr parts)))]
          [("builtin") (record! (format "builtin:~a-ms" (cadr parts)) (string->number (caddr parts)))]
          [("window") (record! "window-ms" (string->number (cadr parts)))]
          [("documents") (record! "documents-ms" (string->number (cadr parts)))]
          [("mem-launch") (record! "mem-launch-mb" (string->number (cadr parts)))]
          [("ready-at") (record! "launch-ms" (- (string->number (cadr parts)) spawned))]
          [("deferred") (record! "builtins-deferred-ms" (string->number (cadr parts)))]
          [else (void)])))))
  ;; Notes: open time, memory, keystroke latency.
  (for* ([note (in-list (if gate?
                             (list (cons "512k" normal-note))
                             (list (cons "300k" #f) (cons "512k" normal-note) (cons "5mb" big-note))))]
         [mode (in-list '("plain" "formatted"))])
    (define name (format "~a-~a" (car note) mode))
    (define-values (text status ms home spawned)
      (run-racket (list (build-path tree "tools" "keystroke-ab-worker.rkt") tree mode (number->string keys))
                  #:env (append '(("RACKMAC_TEST" . "1"))
                                (if (cdr note) `(("KAB_NOTE" . ,(path->string (cdr note)))) '()))))
    (define ok (regexp-match #px"(?m:^ok (\\S+) \\S+$)" text))
    (unless (and (eqv? status 0) ok) (fail name text))
    (record! (string-append name ":key-ms") (string->number (cadr ok)))
    (cond [(regexp-match #px"(?m:^open (\\S+)$)" text) => (lambda (m) (record! (string-append name ":open-ms") (string->number (cadr m))))])
    (cond [(regexp-match #px"(?m:^mem (\\S+)$)" text) => (lambda (m) (record! (string-append name ":mem-mb") (string->number (cadr m))))])
    (cond [(regexp-match #px"(?m:^alloc (\\S+)$)" text) => (lambda (m) (record! (string-append name ":key-alloc-kb") (string->number (cadr m))))])))

(delete-file big-note)
(delete-file normal-note)

(define budgets
  (let ([f (build-path tree "tools" "bench-budgets.rktd")])
    (if (file-exists? f) (call-with-input-file f read) '())))

(define results
  (for/list ([name (in-list (reverse order))])
    (define xs (hash-ref samples name))
    (list name (median xs) (apply min xs) (apply max xs)
          (cond [(assoc (string->symbol name) budgets) => cadr] [else #f]))))

(define (fmt x) (real->decimal-string x 1))
(define (status-of med budget) (cond [(not budget) ""] [(<= med budget) "within"] [else "OVER"]))

(printf "~a\n" (string-join (list "measure" "median" "min" "max" "budget" "") "\t"))
(for ([r (in-list results)])
  (define-values (name med lo hi budget) (apply values r))
  (printf "~a\t~a\t~a\t~a\t~a\t~a\n" name (fmt med) (fmt lo) (fmt hi) (if budget (fmt budget) "-") (status-of med budget)))

(when out-file
  (with-output-to-file out-file #:exists 'truncate
    (lambda ()
      (pretty-write
       `((racket ,(version)) (system ,(system-type 'os*) ,(system-type 'arch)) (rounds ,rounds)
         (results ,@(for/list ([r (in-list results)]) (list (car r) (cadr r) (caddr r) (cadddr r)))))))))

(when (and summary-file (not (string=? summary-file "")))
  (with-output-to-file summary-file #:exists 'append
    (lambda ()
      (printf "### Benchmarks (~a ~a, Racket ~a, median of ~a)\n\n" (system-type 'os*) (system-type 'arch) (version) rounds)
      (printf "Absolute times on a shared CI machine vary; budgets are for a fixed machine and are reported, not enforced.\n\n")
      (printf "| Measure | Median | Min | Max | Budget |\n|---|---:|---:|---:|---|\n")
      (for ([r (in-list results)])
        (define-values (name med lo hi budget) (apply values r))
        (printf "| ~a | ~a | ~a | ~a | ~a |\n" name (fmt med) (fmt lo) (fmt hi)
                (if budget (format "~a ~a" (fmt budget) (status-of med budget)) "")))
      (newline))))

;; --gate: a gated budget over fails the run; one with no measurement fails too, so a renamed measure is not
;; silently ungated.
(when gate?
  (define gated (for/list ([b (in-list budgets)] #:when (memq 'gate (cddr b))) b))
  (define problems
    (for*/list ([b (in-list gated)]
                [r (in-value (assoc (symbol->string (car b)) results))]
                #:unless (and r (<= (cadr r) (cadr b))))
      (if r
          (format "~a is ~a, over its budget of ~a" (car b) (fmt (cadr r)) (cadr b))
          (format "~a was not measured" (car b)))))
  (for ([p (in-list problems)]) (eprintf "bench --gate: ~a\n" p))
  (unless (null? problems) (exit 1)))
