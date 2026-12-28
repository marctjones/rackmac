#lang racket/base
;; For a test of code that is in a part and not in the shell: names from a module of the part that is running, after start-shell!. A procedure runs as the part, as when the
;; window or a command calls it, so what it gives is what the part itself has.
;;
;;   (start-shell!)
;;   (part-names 'slides "steps.rkt" show-step clock-text)
(require (for-syntax racket/base) racket/list
         (only-in "../../rackmac-kernel/owner.rkt" loaded-owners owner-id) (only-in "../../rackmac-kernel/private/ambient.rkt" owner-enter))
(provide part-names)

(define-syntax-rule (part-names part file name ...) (define-values (name ...) (values (part-name part file 'name) ...)))

(define longest-ms 60000)
(define (as-part part thunk)
  (define o (or (findf (lambda (o) (eq? (owner-id o) part)) (loaded-owners)) (error 'part-names "~a is not running" part)))
  (call-with-values (lambda () ((owner-enter o) (lambda () (call-with-values thunk list)) longest-ms 'test)) (lambda (all . _) (apply values all))))
(define (part-name part file name)
  (define v (as-part part (lambda () (dynamic-require (list 'quote (string->symbol file)) name))))
  (if (procedure? v)
      (make-keyword-procedure (lambda (keywords their . arguments) (as-part part (lambda () (keyword-apply v keywords their arguments)))))
      v))
