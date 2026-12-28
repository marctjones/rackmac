#lang racket/base
;; Types of element of a part's own (docs/ELEMENTS.md, "What is here"). Rally calls what a type is given, such as its paint and its on-event, and what its properties
;; hold, and Rally's own work runs as the window's program. So here each procedure among them is handed over (handed.rkt), and runs as the part that wrote it, with
;; its grants and its limits. Without this it would run as the kernel, which is held to no grant.
(require (for-syntax racket/base racket/syntax) (only-in racket/contract/base flat-contract-predicate)
         (only-in "../rally/rally/element.rkt" perform property [define-element rallys-define-element])
         (only-in "../rally/rally/private/tree/property.rkt" property-spec property-spec-affects property-spec-comparable? property-spec-contract property-spec-default
                  property-spec-default-source property-spec-described property-spec-inherits? property-spec-name property-spec-required?)
         "../rackmac-kernel/window.rkt" "handed.rkt")
(provide define-element run-callback!)

;; As Rally's, but that a property it does not have is refused when an element is made, and not when the module compiles.
(define-syntax (define-element stx)
  (syntax-case stx ()
    [(_ name given ...)
     (with-syntax* ([its ((make-syntax-introducer) #'name)]      ; the type has the part's name for it
                    [its? (format-id #'its "~a?" #'its)]
                    [its-type (format-id #'its "~a-type" #'its)]
                    [name? (format-id #'name "~a?" #'name)]
                    [name-type (format-id #'name "~a-type" #'name)]
                    [(option ...)
                     (let next ([all (syntax->list #'(given ...))])
                       (cond [(null? all) '()]
                             [(null? (cdr all)) all]
                             [else (list* (car all)
                                          (case (syntax-e (car all))
                                            [(#:properties) #`(hand-properties #,(cadr all))]
                                            [(#:style-names) (cadr all)]
                                            [else #`(hand #,(cadr all))])
                                          (next (cddr all)))]))])
       #'(begin
           (rallys-define-element its option ...)
           (define name (handed its))
           (define name? its?)
           (define name-type its-type)))]))

;; What a property starts with, and what says whether a value will do: a contract of Rally's as it is, a procedure of the part's handed over.
(define (hand-properties specs)
  (for/list ([p (in-list specs)])
    (property-spec (property-spec-name p) (hand (property-spec-default p)) (property-spec-inherits? p) (property-spec-affects p) (let ([c (property-spec-contract p)]) (if (eq? (flat-contract-predicate c) c) (hand c) c))
                   (property-spec-comparable? p) (property-spec-required? p) (property-spec-default-source p) (property-spec-described p))))

;; As Rally's. What the property holds is handed over once more, for one that was put there in another way.
(define (run-callback! el name . arguments)
  (define f (hand (property el name)))
  (define given (map hand arguments))
  (when f (call-window (lambda () (apply perform #:element el #:name name f given))))
  (void))
