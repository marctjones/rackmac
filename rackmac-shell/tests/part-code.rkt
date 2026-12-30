#lang racket/base
;; For a test of code that is in a part and not in the shell: names from a module of the part that is running, after start-shell!. A procedure runs as the part, as when the
;; window or a command calls it, so what it gives is what the part itself has.
;;
;;   (start-shell!)
;;   (part-names 'slides "steps.rkt" show-step clock-text)
(require (for-syntax racket/base) racket/list
         (only-in "support.rkt")      ; so that Rackmac loads in its usual order
         (only-in "../../rackmac-kernel/owner.rkt" loaded-owners owner-id) (only-in "../../rackmac-kernel/private/ambient.rkt" owner-enter)
         (only-in "../../rackmac-kernel/window.rkt" call-view hand-over))
(provide part-names)

(define-syntax-rule (part-names part file name ...) (define-values (name ...) (values (part-name part file 'name) ...)))

(define longest-ms 60000)
(define (as-part part thunk)
  (define o (or (findf (lambda (o) (eq? (owner-id o) part)) (loaded-owners)) (error 'part-names "~a is not running" part)))
  (call-with-values (lambda () ((owner-enter o) (lambda () (call-with-values thunk list)) longest-ms 'test)) (lambda (all . _) (apply values all))))
(define (where-it-finds part)
  (define both (box #f))      ; past what makes a value fit to cross, as below
  (as-part part (lambda () (set-box! both (cons (current-namespace) (current-module-name-resolver)))))
  (values (car (unbox both)) (cdr (unbox both))))
(define (part-name part file name)
  ;; as the kernel: a procedure with keywords is exported as a macro, and to expand that Racket reads files that the part may not. Where the part finds its modules is the
  ;; part's: compiled for the package it is in the program's own namespace, and its resolver alone knows by what name (rackmac-kernel/private/space.rkt)
  (define-values (namespace resolver) (where-it-finds part))
  (define v (parameterize ([current-namespace namespace] [current-module-name-resolver resolver]) (dynamic-require (list 'quote (string->symbol file)) name)))
  (if (procedure? v)
      ;; on this thread, which is the window's, as Rally calls what a part gave it
      (make-keyword-procedure
       (lambda (keywords their . arguments)
         (define call (box #f))   ; what as-part gives is made fit to cross, and is then no longer the procedure that was handed over
         (as-part part (lambda () (set-box! call (hand-over (lambda () (keyword-apply v keywords their arguments)) (lambda (_) #f)))))
         (call-view (unbox call))))
      v))
