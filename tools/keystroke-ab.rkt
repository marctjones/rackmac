#lang racket/base
;; One A/B timing tool for the keystroke gates (docs/HARD-PARTS-PLAN-2026-12-19.md §3.3): "no slower than
;; `main` beyond the A/A spread" measured the same way every time, at the same load.
;;
;;   racket tools/keystroke-ab.rkt [--mode plain|formatted|carets N|launch] [--rounds R] [--keys K] [--floor PCT]
;;                                 WORKTREE-A WORKTREE-B
;;
;; What is timed, in a fresh process per measurement, from each worktree's own code (tools/keystroke-ab-worker.rkt
;; loads the tree's modules by path, so a tree needs no copy of this tool):
;;   plain      a character typed half way into the 300 KB note (rackmac-markdown/tests/fixtures/notes-300k.md)
;;              in a real text-view% (never shown): insert, bring the caret into view, draw the frame
;;   formatted  the same in the Markdown note's Formatted view (styles, decorations)
;;   carets N   N carets in the model alone: one multi-insert transaction applied, no view (CURSORS' first
;;              measurement); "not supported on this tree" when the tree lacks `multi-insert-transaction`
;;   launch     the wall time of `racket main.rkt` with RACKMAC_SMOKE=1 (startup, init and extensions, the
;;              window built and never shown, then exit), a throwaway RACKMAC_HOME each time
;;
;; The rounds alternate, so both trees meet the same load: each round runs A, B and A again (A'), starting
;; with a different one of the three each round. A measurement is the median of K keystrokes (default 40,
;; after 5 not counted); a side's figure is the median of its rounds, A's being A and A' pooled. The A/A spread is |median A - median A'|:
;; the same tree measured twice, so the noise the comparison has to beat. Verdict: B is "no slower than A beyond
;; the A/A spread" when median B - median A is at most the spread (or 2% of A, 5% for launch, whichever is larger: a lucky
;; spread near zero is not a gate; --floor sets that percentage, as CI does). Exit 0 for that verdict, 1 for the other, 2 when a tree does not support the mode.
(require racket/list racket/string racket/port racket/file racket/system racket/runtime-path racket/cmdline)

(provide median summarize verdict-for)

(define-runtime-path worker "keystroke-ab-worker.rkt")

(define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))

;; (values baseline medB medA' spread-used raw-spread): the baseline is A and A' pooled (twice the rounds
;; for the side B is held to), the raw spread is |median A - median A'|, and the spread used is that or
;; `floor` (a fraction of the baseline: 2% for a keystroke, 5% for a launch, which the machine moves more),
;; whichever is larger, so a lucky near-zero spread is not a gate.
(define (summarize as bs a2s #:floor [floor 0.02])
  (define ma (median (append as a2s))) (define mb (median bs)) (define ma2 (median a2s))
  (define raw (abs (- (median as) ma2)))
  (values ma mb ma2 (max raw (* floor ma)) raw))

;; 'ok when B is no slower than A beyond the spread
(define (verdict-for ma mb spread) (if (<= (- mb ma) spread) 'ok 'slower))

(define racket-exe (find-executable-path "racket"))

;; Runs a command (a list of strings) in dir with env additions; returns (values stdout-string status wall-ms).
(define (run-process args #:env [extra '()] #:dir [dir (current-directory)])
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RACKMAC_NO_FRONT" #"1")
  (for ([e extra]) (environment-variables-set! env (string->bytes/utf-8 (car e)) (string->bytes/utf-8 (cdr e))))
  (define t0 (current-inexact-milliseconds))
  (define-values (proc out in err)
    (parameterize ([current-environment-variables env] [current-directory dir])
      (apply subprocess #f #f 'stdout args)))
  (close-output-port in)
  (define text (port->string out))
  (close-input-port out)
  (subprocess-wait proc)
  (values text (subprocess-status proc) (- (current-inexact-milliseconds) t0)))

;; One measurement of `tree` in `mode`: a number (ms), or (list 'unsupported reason).
(define (measure tree mode n keys)
  (case mode
    [(launch)
     (define home (make-temporary-file "keystroke-ab-home~a" 'directory))
     ;; the smoke run checks that init.rkt loaded and registered a command (smoke.rkt's check-init)
     (display-to-file "#lang rackmac\n(define-command (keystroke-ab-cmd) (message \"hi\"))\n"
                      (build-path home "init.rkt"))
     (define-values (text status ms)
       (run-process (list (path->string racket-exe) (path->string (build-path tree "main.rkt")))
                    #:env (list (cons "RACKMAC_SMOKE" "1") (cons "RACKMAC_HOME" (path->string home)))))
     (delete-directory/files home)
     (if (zero? status) ms (list 'unsupported (format "smoke run exited ~a: ~a" status (last-line text))))]
    [else
     (define-values (text status ms)
       (run-process (list (path->string racket-exe) (path->string worker) (path->string tree)
                          (symbol->string mode) (number->string keys) (number->string n))))
     (define m (regexp-match #px"(?m:^ok (\\S+) \\S+$)" text))
     (cond [m (string->number (cadr m))]
           [else (list 'unsupported (let ([u (regexp-match #px"(?m:^unsupported (.*)$)" text)])
                                      (if u (cadr u) (format "worker exited ~a: ~a" status (last-line text)))))])]))

(define (last-line s) (let ([ls (string-split (string-trim s) "\n")]) (if (null? ls) "" (last ls))))

(define (load-average)
  (define-values (text status ms) (run-process '("/usr/bin/uptime")))
  (string-trim (cond [(regexp-match #rx"load averages?: *(.*)$" text) => cadr] [else text])))

(define (fmt x) (real->decimal-string x (if (< x 10) 3 1)))

;; "--mode carets 100" is "--mode carets --carets 100".
(define (merge-carets-arg argv)
  (let loop ([l argv])
    (cond [(null? l) '()]
          [(and (equal? (car l) "--mode") (pair? (cdr l)) (equal? (cadr l) "carets")
                (pair? (cddr l)) (string->number (caddr l)))
           (list* "--mode" "carets" "--carets" (caddr l) (loop (cdddr l)))]
          [else (cons (car l) (loop (cdr l)))])))

(module+ main
  (define mode 'plain) (define n 100) (define rounds 7) (define keys 40) (define floor-pct #f)
  (define trees
    (command-line
     #:argv (merge-carets-arg (vector->list (current-command-line-arguments)))
     #:once-each
     [("--mode") m "plain, formatted, carets or launch (carets takes N after it: --mode carets --carets 100)"
                 (set! mode (string->symbol m))]
     [("--carets") c "How many carets, for --mode carets (default 100)" (set! n (string->number c))]
     [("--rounds") r "Rounds (default 7)" (set! rounds (string->number r))]
     [("--keys") k "Keystrokes per measurement (default 40; ignored by launch)" (set! keys (string->number k))]
     [("--floor") f "The least spread B is allowed, in % of A (default 2, 5 for launch; CI's shared machines use 25)"
                  (set! floor-pct (string->number f))]
     #:args (a b) (list a b)))
  (unless (memq mode '(plain formatted carets launch)) (error 'keystroke-ab "unknown mode ~a" mode))
  (define (pct) (or floor-pct (if (eq? mode 'launch) 5 2)))
  (define a (path->complete-path (car trees)))
  (define b (path->complete-path (cadr trees)))
  (define load-before (load-average))
  (define sides (vector (cons 'A a) (cons 'B b) (cons 'A2 a)))
  (define results (make-hasheq))
  (define unsupported #f)
  (for ([r (in-range rounds)] #:unless unsupported)
    (for ([i (in-range 3)] #:unless unsupported)
      (define side (vector-ref sides (modulo (+ r i) 3)))
      (define v (measure (cdr side) mode n keys))
      (cond [(pair? v) (set! unsupported (list (car side) (cadr v)))]
            [else (hash-update! results (car side) (lambda (l) (cons v l)) '())
                  (eprintf "round ~a ~a ~a ms\n" (add1 r) (car side) (fmt v))])))
  (define label (if (eq? mode 'carets) (format "carets ~a" n) (symbol->string mode)))
  (cond
    [unsupported
     (printf "mode ~a: not supported on this tree (~a: ~a)\n" label (car unsupported) (cadr unsupported))
     (exit 2)]
    [else
     (define-values (ma mb ma2 spread raw) (summarize (hash-ref results 'A) (hash-ref results 'B) (hash-ref results 'A2)
                                                           #:floor (/ (pct) 100.0)))
     (define verdict (verdict-for ma mb spread))
     (define unit (if (eq? mode 'launch) "ms per launch" "ms per keystroke"))
     (printf "mode ~a, ~a rounds~a, ~a\n" label rounds (if (eq? mode 'launch) "" (format " of ~a keystrokes" keys)) unit)
     (printf "A  ~a  (A and A' pooled)\nB  ~a\nA' ~a  (A again, alone)\n" (fmt ma) (fmt mb) (fmt ma2))
     (printf "A/A spread ~a (raw ~a; floor ~a% of A)\nB - A      ~a\n" (fmt spread) (fmt raw) (pct) (fmt (- mb ma)))
     (printf "load average before ~a, after ~a\n" load-before (load-average))
     (printf "verdict: ~a\n" (if (eq? verdict 'ok)
                                 "B no slower than A beyond the A/A spread"
                                 "B SLOWER than A beyond the A/A spread"))
     (exit (if (eq? verdict 'ok) 0 1))]))
