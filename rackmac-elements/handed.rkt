#lang racket/base
;; How a name of Rally's is passed on to a part (docs/ELEMENTS.md). As it is: `provide`. Where it takes a procedure or changes
;; something: `provide-handed`, and then every procedure that the part gives runs as the part, with its limits, and Rally's own
;; work runs with the kernel's settings, since it can reach code of the shell's.
;; `provide-owned` is the same for Rally's names in the libraries of elements: what they make is the part's (owners.rkt). Under `handed` it is Rackmac's.
(require (only-in "../rally/rally/main.rkt" action?) (only-in "../rally/rally/editor.rkt" text-search?)
         (only-in "../rally/rally/private/tree/text-decoration.rkt" decoration-source-key)
         "../rackmac-kernel/window.rkt" "owners.rkt" "passed.rkt")
(provide handed owned hand provide-handed provide-owned (struct-out windows-own) (struct-out rallys-keeper))

;; An action is a procedure, and so is a spring for a transition; both are Rally's structs, and what the part put in an action was
;; handed over when it was made.
;; A procedure that Rally gave a part, such as the one that ends an observation. It is no code of the part's, so it does its work also when
;; the part has ended.
(struct windows-own (proc) #:property prop:procedure (lambda (self) (call-as-part (windows-own-proc self))))
;; What keeps a part's answers for Rally (blocks.rkt). It keeps them outside the part, and enters the part by itself when one is missing.
(struct rallys-keeper (proc) #:property prop:procedure (struct-field-index proc))
(define (rallys-own? p) (or (action? p) (windows-own? p) (rallys-keeper? p) (struct? p) (rallys-source? p)))
;; What marks a text and says by a key what it goes by, such as search-source. Rally keeps the heights of a text's lines by that key, and one that is wrapped
;; has none: then all pages of a document were laid out again for each letter typed in Find. The search for a pattern is still handed over, since a
;; pattern can take for ever, and the part's limits are what ends it.
(define (rallys-source? p)
  (define key (and (procedure-arity-includes? p 3) (decoration-source-key p)))
  (and key (not (and (eq? (car key) 'text) (text-search? (cddr key)) (search-pattern (cddr key))))))
(define (search-pattern s) (vector-ref (struct->vector s) 4))     ; Rally has no name for it: (search query case? whole-word? pattern error)
(define (hand v) (hand-over v rallys-own?))
(rallys-values-in! rallys-own?)

(define (handed f) (handed-through call-window f))
(define (owned f) (handed-through call-as-part f))
(define (handed-through call f)
  (procedure-rename
   (make-keyword-procedure
    (lambda (ks vs . args)
      (define-values (given-vs given) (values (map hand vs) (map hand args)))
      (call (lambda () (keyword-apply f ks given-vs given))))
    (lambda args
      (define given (map hand args))
      (call (lambda () (apply f given)))))
   (or (object-name* f) 'rally)))
(define (object-name* f) (let ([n (object-name f)]) (and (symbol? n) n)))

(define-syntax-rule (provide-handed name ...) (provide-through handed name ...))
(define-syntax-rule (provide-owned name ...) (provide-through owned name ...))
