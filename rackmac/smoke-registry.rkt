#lang racket/base
;; Pure (no GUI). The startup smoke test's checks that features add (fast path §4, Export): smoke.rkt is
;; private (rule 1), so a feature that has something a bundled app needs at runtime registers a check here,
;; and the smoke runs every registered one after its own. Export's pandoc.rkt registers "pandoc".
;;
;; A check is a name (a string, as the smoke prints it) and a thunk returning (list ok? detail). One
;; registered while an extension loads goes when it unloads (owner.rkt). Registering a name again
;; replaces the earlier check in its place.
(require racket/list "owner.rkt")
(provide register-smoke-check! smoke-check-names smoke-check-registered? run-registered-smoke-checks)

(define checks '())                     ; (cons name thunk), in registration order

(define (register-smoke-check! name thunk)
  (define entry (cons name thunk))
  (define old (assoc name checks))
  (set! checks (if old
                   (for/list ([c (in-list checks)]) (if (eq? c old) entry c))
                   (append checks (list entry))))
  (register-undo! 'smoke-check
                  (lambda () (set! checks (for/list ([c (in-list checks)] #:unless (eq? c entry))
                                            c)))))

(define (smoke-check-names) (map car checks))
(define (smoke-check-registered? name) (and (assoc name checks) #t))

;; Each registered check as the smoke prints it: (list name ok? detail). A check that raises fails with
;; the exception's message; one that returns something else fails and says so.
(define (run-registered-smoke-checks)
  (for/list ([c (in-list checks)])
    (define name (car c))
    (with-handlers ([exn:fail? (lambda (e) (list name #f (exn-message e)))])
      (eprintf "smoke-trace: check ~a\n" name) (flush-output (current-error-port))   ; TEMPORARY
      (when (getenv "RACKMAC_GC_STRESS") (collect-garbage 'major) (eprintf "smoke-trace: gc done\n") (flush-output (current-error-port)))
      (define r ((cdr c)))
      (if (and (list? r) (= 2 (length r)) (string? (second r)))
          (list name (and (first r) #t) (second r))
          (list name #f (format "the check returned ~e, not (list ok? detail)" r))))))
