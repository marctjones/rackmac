#lang racket/base
;; Named hooks. A failing hook function is reported and skipped, never propagated,
;; so one broken extension cannot take the editor down. A function an extension added is timed
;; and, if it took longer than the budget, named by its extension (extension-budget.rkt, once per
;; extension, hook and interval); built-in functions are not timed. Nothing is stopped or limited.
(require racket/list "owner.rkt" "extension-budget.rkt")
(provide add-hook! remove-hook! run-hook error-reporter report-error! launch-points failed-launch-handlers)

;; who: the extension loading when the function was added (its name, as a string), or #f for a built-in.
;; ext: that extension's record, or #f.
(struct hook-entry (priority proc who ext))

;; The launch points (fast-path rule 5; hook-names.rkt). A function on one runs with its own extension current and
;; under its custodian, so what it adds (hooks, keys, threads, timers: most enable-* functions start them only when
;; run) is that extension's and goes when it unloads. Other hooks run as before (no parameterize per keystroke).
(define launch-points '(launch-enable launch-before-extensions launch-documents-opened))
;; A launch-point function that raised: (list extension-name hook message), oldest first. Launch goes on; the
;; hook launch-handler-failed tells a banner (Safety's) which extension it was.
(define failed-handlers '())
(define (failed-launch-handlers) failed-handlers)
(define hooks (make-hasheq))   ; name -> list of hook-entry, highest priority first

(define error-reporter
  (make-parameter
   (lambda (who e)
     (eprintf "~a: ~a\n" who (if (exn? e) (exn-message e) e)))))

(define (report-error! who e) ((error-reporter) who e))

(define (loading-extension-name)
  (define e (current-extension))
  (and e (let ([n (extension-name e)]) (if (string? n) n (format "~a" n)))))

(define (add-hook! name proc #:priority [priority 0])
  (define others (filter (lambda (p) (not (eq? (hook-entry-proc p) proc))) (hash-ref hooks name '())))
  (hash-set! hooks name (sort (cons (hook-entry priority proc (loading-extension-name) (current-extension)) others) > #:key hook-entry-priority))
  (register-undo! 'hook (lambda () (remove-hook! name proc))))

(define (remove-hook! name proc)
  (hash-set! hooks name (filter (lambda (p) (not (eq? (hook-entry-proc p) proc))) (hash-ref hooks name '()))))

(define (run-hook name . args)
  (if (memq name launch-points)
      (for ([p (in-list (hash-ref hooks name '()))]) (run-launch-entry name p args))
      (run-entries name args)))

(define (run-launch-entry name p args)
  (define e (hook-entry-ext p))
  (unless (and e (not (extension-loaded? e)))            ; an unloaded extension's entry is already removed
    (with-handlers ([exn:fail? (lambda (x)
                                 (define who (or (hook-entry-who p) "the core"))
                                 (set! failed-handlers (append failed-handlers (list (list who name (exn-message x)))))
                                 (report-error! name x)
                                 (run-hook 'launch-handler-failed who name (exn-message x)))])
      (parameterize ([current-extension e]
                     [current-custodian (or (and e (extension-custodian e)) (current-custodian))])
        (apply (hook-entry-proc p) args)))))

(define (run-entries name args)
  (for ([p (in-list (hash-ref hooks name '()))])
    (define who (hook-entry-who p))
    (define t0 (and who (monotonic-ms)))
    (with-handlers ([exn:fail? (lambda (e) (report-error! name e))])
      (apply (hook-entry-proc p) args))
    (when who (report-slow-hook-function! who name (- (monotonic-ms) t0)))))
