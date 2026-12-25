#lang racket/base
;; How a name of Rally's is passed on to a part (docs/ELEMENTS.md). As it is: `provide`. Where it takes a procedure or changes
;; something: `provide-handed`, and then every procedure that the part gives runs as the part, with its limits, and Rally's own
;; work runs with the kernel's settings, since it can reach code of the shell's.
(require (for-syntax racket/base) (only-in "../rally/rally/main.rkt" action?) "../rackmac-kernel/window.rkt")
(provide handed hand provide-handed (struct-out windows-own))

;; An action is a procedure, and so is a spring for a transition; both are Rally's structs, and what the part put in an action was
;; handed over when it was made.
;; A procedure that Rally gave a part, such as the one that ends an observation. It is no code of the part's, so it does its work also when
;; the part has ended.
(struct windows-own (proc) #:property prop:procedure (lambda (self) (call-window (windows-own-proc self))))
(define (rallys-own? p) (or (action? p) (windows-own? p) (struct? p)))
(define (hand v) (hand-over v rallys-own?))

(define (handed f)
  (procedure-rename
   (make-keyword-procedure
    (lambda (ks vs . args)
      (define-values (given-vs given) (values (map hand vs) (map hand args)))
      (call-window (lambda () (keyword-apply f ks given-vs given))))
    (lambda args
      (define given (map hand args))
      (call-window (lambda () (apply f given)))))
   (or (object-name* f) 'rally)))
(define (object-name* f) (let ([n (object-name f)]) (and (symbol? n) n)))

(define-syntax (provide-handed stx)
  (syntax-case stx ()
    [(_ name ...)
     (with-syntax ([(its ...) (generate-temporaries #'(name ...))])
       #'(begin (define its (handed name)) ... (provide (rename-out [its name] ...))))]))
