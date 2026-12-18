#lang racket/base
;; Pure (no GUI). The one place that says an extension is slow, or has failed, and who it was.
;; It holds the reporter, the time budget and the once-per-interval throttle, so that
;; everything an extension can run on a keystroke reports through the same few lines:
;;   - text-engine/ext-transactions.rkt: filters and listeners (re-exports everything here);
;;   - hook.rkt: hook functions an extension added;
;;   - WRAP (a command wrap) and VIEW-API (a view-side callback) call the same
;;     `report-extension-problem!` when they land, so one budget and one throttle cover them all.
;; It requires nothing of the app, so hook.rkt (pure core) and the engine can both sit above it.
;; No limit is enforced and nothing is stopped: a slow extension is only named.
(provide extension-reporter set-extension-reporter!
         transaction-budget-ms set-transaction-budget-ms!
         report-interval-ms set-report-interval-ms! reset-report-throttle!
         report-extension-problem! report-slow-hook-function!
         monotonic-ms)

;; (kind who item text) -> any. kind: 'error, 'slow, 'refused (a filter's reason, for the status bar)
;; or 'unsupported (a tab that cannot honour them). who: the extension's name; item: the filter's,
;; listener's, field's or hook's name.
(define reporter (lambda (kind who item text) (log-warning "rackmac extensions: ~a" text)))
(define (extension-reporter) reporter)
(define (set-extension-reporter! f) (set! reporter f))

;; The time the extensions' filters together, or listeners together, may take for one transaction;
;; also what one hook function of an extension may take. A keystroke has about 16 ms to be drawn;
;; the extensions get a few of them.
(define budget-ms 4.0)
(define (transaction-budget-ms) budget-ms)
(define (set-transaction-budget-ms! ms) (set! budget-ms ms))

(define interval-ms 60000.0)
(define (report-interval-ms) interval-ms)
(define (set-report-interval-ms! ms) (set! interval-ms ms))
(define last-reported (make-hash))   ; (list kind who item) -> monotonic ms
(define (reset-report-throttle!) (hash-clear! last-reported))

(define (monotonic-ms) (current-inexact-monotonic-milliseconds))

;; Reports unless the same kind, extension and item was reported within the interval. 'refused is
;; never throttled: it answers what the person just did.
(define (report-extension-problem! kind who item text)
  (define key (list kind who item))
  (define t (monotonic-ms))
  (define last (hash-ref last-reported key #f))
  (when (or (eq? kind 'refused) (not last) (>= (- t last) interval-ms))
    (hash-set! last-reported key t)
    (with-handlers ([exn:fail? (lambda (e) (log-error "rackmac extensions: reporting failed: ~a" (exn-message e)))])
      (reporter kind who item text))))

;; A hook function of extension `who` took `ms` for hook `name`: named if over the budget (once per
;; extension, hook and interval). Returns #t when it was over.
(define (report-slow-hook-function! who name ms)
  (and (> ms budget-ms)
       (begin
         (report-extension-problem!
          'slow who (format "hook ~a" name)
          (format "~a: its hook function for ~a took ~a ms (the budget is ~a ms), so Rackmac waits for it."
                  who name (real->decimal-string ms 1) (real->decimal-string budget-ms 1)))
         #t)))
