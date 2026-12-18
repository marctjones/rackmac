#lang racket/base
;; Named hooks. A failing hook function is reported and skipped, never propagated,
;; so one broken extension cannot take the editor down. A function an extension added is timed
;; and, if it took longer than the budget, named by its extension (extension-budget.rkt, once per
;; extension, hook and interval); built-in functions are not timed. Nothing is stopped or limited.
(require racket/list "owner.rkt" "extension-budget.rkt")
(provide add-hook! remove-hook! run-hook error-reporter report-error!)

;; who: the extension loading when the function was added (its name, as a string), or #f for a built-in.
(struct hook-entry (priority proc who))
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
  (hash-set! hooks name (sort (cons (hook-entry priority proc (loading-extension-name)) others) > #:key hook-entry-priority))
  (register-undo! 'hook (lambda () (remove-hook! name proc))))

(define (remove-hook! name proc)
  (hash-set! hooks name (filter (lambda (p) (not (eq? (hook-entry-proc p) proc))) (hash-ref hooks name '()))))

(define (run-hook name . args)
  (for ([p (in-list (hash-ref hooks name '()))])
    (define who (hook-entry-who p))
    (define t0 (and who (monotonic-ms)))
    (with-handlers ([exn:fail? (lambda (e) (report-error! name e))])
      (apply (hook-entry-proc p) args))
    (when who (report-slow-hook-function! who name (- (monotonic-ms) t0)))))
