#lang racket/base
;; BUDGET (docs/PLAN-2026-12-18-BEYOND-EMACS.md §4, §10): a hook function an extension added is timed, and a slow
;; one is named by its extension, once per extension, hook and interval, through the reporter that filters and
;; listeners use (rackmac/extension-budget.rkt). Built-in hook functions are not timed; nothing is stopped.
;; No GUI: hook.rkt, owner.rkt and the reporter only.
(require rackunit racket/list
         "../rackmac/hook.rkt"
         (only-in "../rackmac/owner.rkt" make-extension current-extension unload-extension!)
         (prefix-in b: "../rackmac/extension-budget.rkt")
         (prefix-in x: "../rackmac/text-engine/ext-transactions.rkt"))

;; Every report, newest first, as (list kind who item text).
(define reports '())
(define app-reporter (b:extension-reporter))
(b:set-extension-reporter! (lambda (kind who item text) (set! reports (cons (list kind who item text) reports))))
(define (fresh!) (set! reports '()) (b:reset-report-throttle!))
(define (slow-reports) (filter (lambda (r) (eq? (first r) 'slow)) reports))

(define (loading ext thunk) (parameterize ([current-extension ext]) (thunk)))

(test-case "the filters' reporter is the hooks' reporter: ext-transactions re-exports it"
  (check-eq? x:extension-reporter b:extension-reporter)
  (check-eq? x:report-extension-problem! b:report-extension-problem!)
  (check-eq? x:transaction-budget-ms b:transaction-budget-ms)
  (check-equal? (b:transaction-budget-ms) 4.0))

(test-case "an extension's slow after-save function is named once over two saves"
  (fresh!)
  (define ext (make-extension "slow-saver"))
  (define calls 0)
  (loading ext (lambda () (add-hook! 'budget-after-save (lambda args (set! calls (add1 calls)) (sleep 0.05)))))
  (run-hook 'budget-after-save 'a-file)
  (run-hook 'budget-after-save 'a-file)
  (check-equal? calls 2 "the function ran both times: nothing is stopped")
  (check-equal? (length (slow-reports)) 1 "named once, not once per save")
  (define r (first (slow-reports)))
  (check-equal? (second r) "slow-saver")
  (check-equal? (third r) "hook budget-after-save")
  (check-regexp-match #rx"slow-saver: its hook function for budget-after-save took [0-9.]+ ms" (fourth r))
  (check-regexp-match #rx"budget is 4.0 ms" (fourth r))
  (check-regexp-match #rx"so Rackmac waits for it[.]$" (fourth r) "a hook is not always typing")
  (unload-extension! ext))

(test-case "once per interval: a new interval names it again"
  (fresh!)
  (define ext (make-extension "again"))
  (loading ext (lambda () (add-hook! 'budget-again (lambda () (sleep 0.01)))))
  (define old (b:report-interval-ms))
  (b:set-report-interval-ms! 0.0)
  (run-hook 'budget-again)
  (run-hook 'budget-again)
  (b:set-report-interval-ms! old)
  (check-equal? (length (slow-reports)) 2)
  (unload-extension! ext))

(test-case "each extension is named for its own function; a fast one is not named"
  (fresh!)
  (define a (make-extension "ext-a"))
  (define b (make-extension "ext-b"))
  (define c (make-extension "ext-c"))
  (loading a (lambda () (add-hook! 'budget-many (lambda () (sleep 0.01)))))
  (loading b (lambda () (add-hook! 'budget-many (lambda () (sleep 0.01)))))
  (loading c (lambda () (add-hook! 'budget-many void)))
  (run-hook 'budget-many)
  (check-equal? (sort (map second (slow-reports)) string<?) '("ext-a" "ext-b"))
  (for-each unload-extension! (list a b c)))

(test-case "a built-in function is not timed; a raising one is still reported and skipped"
  (fresh!)
  (define ran '())
  (add-hook! 'budget-builtin (lambda () (sleep 0.01) (set! ran (cons 'builtin ran))))
  (define ext (make-extension "raiser"))
  (loading ext (lambda () (add-hook! 'budget-builtin (lambda () (error 'raiser "boom")) #:priority 5)))
  (loading ext (lambda () (add-hook! 'budget-builtin (lambda () (set! ran (cons 'after ran))) #:priority 1)))
  (define errors '())
  (parameterize ([error-reporter (lambda (who e) (set! errors (cons (list who (exn-message e)) errors)))])
    (run-hook 'budget-builtin))
  (check-equal? (reverse ran) '(after builtin) "the others still ran, in priority order")
  (check-equal? (length errors) 1)
  (check-equal? (slow-reports) '() "the built-in's 10 ms is not named")
  (unload-extension! ext))

(test-case "unloading the extension removes its function: nothing slow is left to name"
  (fresh!)
  (define ext (make-extension "gone"))
  (loading ext (lambda () (add-hook! 'budget-gone (lambda () (sleep 0.01)))))
  (unload-extension! ext)
  (run-hook 'budget-gone)
  (check-equal? (slow-reports) '()))

;; The cost of timing. The baseline is the same loop with the same error handler and no clock. The median of
;; many rounds, so one slow round on a loaded machine does not fail it.
(test-case "timing costs under 1 microsecond a function (median of many rounds)"
  (fresh!)
  (define n 500)
  (define rounds 41)
  (define ext (make-extension "cheap"))
  (define procs (for/list ([i (in-range n)]) (lambda (x) x)))
  (loading ext (lambda () (for ([p (in-list procs)]) (add-hook! 'budget-cost p))))
  (define (baseline)
    (for ([p (in-list procs)])
      (with-handlers ([exn:fail? (lambda (e) (report-error! 'budget-cost e))])
        (p 1))))
  (define (timed thunk) (collect-garbage 'minor)
    (define t0 (current-inexact-monotonic-milliseconds))
    (thunk)
    (- (current-inexact-monotonic-milliseconds) t0))
  (define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))
  (for ([_ (in-range 5)]) (baseline) (run-hook 'budget-cost 1))          ; warm up
  (define base (median (for/list ([_ (in-range rounds)]) (timed baseline))))
  (define with (median (for/list ([_ (in-range rounds)]) (timed (lambda () (run-hook 'budget-cost 1))))))
  (define per-function-us (/ (* 1000.0 (- with base)) n))
  (check-true (< per-function-us 1.0) (format "~a us a function over the plain loop" per-function-us))
  (check-equal? (slow-reports) '())
  (unload-extension! ext))

(b:set-extension-reporter! app-reporter)
