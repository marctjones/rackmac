#lang racket/base
;; tools/sweep.rkt: --jobs runs files side by side and gives the same results as a serial run; a LOG in
;; one file fails it; a file on the serial list never overlaps another; --affected finds the tests that
;; depend on a changed file. Fixtures are tiny files in tests/data/sweep-fixtures (not in tests/, so the
;; real sweep never runs them). No GUI.
(require rackunit racket/file racket/list racket/runtime-path
         "../tools/sweep.rkt")

(define-runtime-path fixtures "data/sweep-fixtures")
(define-runtime-path here ".")
(define (fx name) (build-path fixtures name))

(define stamps (make-temporary-file "sweep-stamps~a" 'directory))
(define logs (make-temporary-file "sweep-logs~a" 'directory))
(putenv "SWEEP_FIXTURE_STAMPS" (path->string stamps))
(log-dir logs)

(define (run files jobs)
  (for ([f (directory-list stamps #:build? #t)]) (delete-file f))
  (define t0 (current-inexact-milliseconds))
  (define lines '())
  (define results (run-all files jobs (lambda (status secs name problems) (set! lines (cons (list name status) lines)))))
  (values results (- (current-inexact-milliseconds) t0) (reverse lines)))

(define (summary results) (for/list ([r (in-list results)]) (list (car r) (cadr r))))

(define plain (list (fx "pass-a.rkt") (fx "pass-b.rkt") (fx "fail-c.rkt") (fx "log-d.rkt")))

(test-case "serial and parallel give the same pass, fail and LOG results, in the order given"
  (define-values (serial _t1 _l1) (run plain 1))
  (define-values (par _t2 lines2) (run plain 3))
  (check-equal? (summary serial) '(("pass-a.rkt" pass) ("pass-b.rkt" pass) ("fail-c.rkt" fail) ("log-d.rkt" log)))
  (check-equal? (summary par) (summary serial))
  (check-equal? (length lines2) 4 "one report line per file"))

(test-case "every file runs with RACKMAC_TEST and RACKMAC_NO_FRONT set, so a test cannot reach the real home"
  (define-values (r _t _l) (run (list (fx "env-e.rkt")) 1))
  (check-equal? (summary r) '(("env-e.rkt" pass))))

(test-case "a LOG in one file fails it although it exited 0"
  (define-values (r _t _l) (run (list (fx "pass-a.rkt") (fx "log-d.rkt")) 2))
  (check-equal? (summary r) '(("pass-a.rkt" pass) ("log-d.rkt" log))))

(test-case "files really run side by side: two 0.4 s files take well under their sum at 2 jobs"
  (define-values (_r serial-ms _l) (run (list (fx "pass-a.rkt") (fx "pass-b.rkt")) 1))
  (define-values (_r2 par-ms _l2) (run (list (fx "pass-a.rkt") (fx "pass-b.rkt")) 2))
  ;; the process start costs more than the 0.4 s sleep, so compare the two runs, not a fixed number
  (check-true (< par-ms (* 0.85 serial-ms)) (format "parallel ~a ms, serial ~a ms" par-ms serial-ms)))

(define (stamp name)
  (define p (build-path stamps name))
  (define m (regexp-match #px"^\\S+ (\\S+) (\\S+)" (file->string p)))
  (cons (string->number (cadr m)) (string->number (caddr m))))

(test-case "a serial-list file never overlaps another file"
  (check-true (serial-file? (fx "hook-budget-test.rkt")))
  (check-true (serial-file? (fx "repeat-test.rkt")))
  (check-false (serial-file? (fx "pass-a.rkt")))
  (define-values (r _t _l)
    (run (list (fx "hook-budget-test.rkt") (fx "pass-a.rkt") (fx "repeat-test.rkt") (fx "pass-b.rkt")) 4))
  (check-equal? (map cadr r) '(pass pass pass pass))
  (define spans (for/list ([n '("hook-budget-test" "repeat-test" "pass-a" "pass-b")]) (stamp n)))
  (define (overlap? a b) (and (< (car a) (cdr b)) (< (car b) (cdr a))))
  (define-values (serial-spans par-spans) (values (take spans 2) (drop spans 2)))
  (check-false (overlap? (first serial-spans) (second serial-spans)) "the two serial files are one at a time")
  (for* ([s serial-spans] [p par-spans])
    (check-false (overlap? s p) "a serial file runs alone, after the parallel part")))

(test-case "every serial-list entry names a real test and gives a reason"
  (for ([e serial-files])
    (check-true (file-exists? (build-path here (car e))) (format "~a exists" (car e)))
    (check-true (and (string? (cdr e)) (> (string-length (cdr e)) 5)) (format "~a has a reason" (car e)))))

(test-case "--affected: the tests whose compiled closure includes a changed file"
  (define tests (list (build-path here "hook-budget-test.rkt") (build-path here "sweep-tool-test.rkt")))
  (define hook (build-path here ".." "rackmac" "hook.rkt"))
  (define sweep (build-path here ".." "tools" "sweep.rkt"))
  (check-equal? (map (lambda (p) (let-values ([(_d n _) (split-path p)]) (path->string n)))
                     (affected-tests tests (list hook)))
                '("hook-budget-test.rkt"))
  (check-equal? (length (affected-tests tests (list sweep))) 1 "the tool's own test depends on the tool")
  (check-equal? (length (affected-tests tests (list (build-path here "hook-budget-test.rkt")))) 1
                "a test is affected by its own change"))

(delete-directory/files stamps)
(delete-directory/files logs)
