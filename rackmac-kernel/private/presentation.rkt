#lang racket/base
;; Richer ways to show a value (docs/PRESENTATIONS.md §9), as registry data: the kernel keeps the procedures and never
;; calls them. The shell does, through the owner's guard that registering put on them.
(require (for-syntax racket/base syntax/parse) racket/contract/base
         "presented.rkt" "presentation-type.rkt" "register.rkt" "registry.rkt" "resolve.rkt")
(provide (struct-out presentation) (struct-out inline-presentation) make-presentation make-inline-presentation
         define-presentation define-inline-presentation presentations-for)

;; for: a presentation type's name. view: (presented -> any), or a view as data. The highest priority that applies wins.
(struct presentation (name for title view priority)
  #:transparent
  #:guard (struct-guard/c symbol? symbol? string? any/c real?))
;; size: (value context -> (values width height)). draw: (value graphics width height context -> any).
;; replace?: drawn in place of the text it presents, or beside it.
(struct inline-presentation (name for size draw replace?)
  #:transparent
  #:guard (struct-guard/c symbol? symbol? procedure? procedure? boolean?))

(define (make-presentation name #:for for #:title title #:view view #:priority [priority 0]) (presentation name for title view priority))
(define (make-inline-presentation name #:for for #:size size #:draw draw #:replace? [replace? #t])
  (inline-presentation name for size draw replace?))

(define ((type-exists type-of) r e)
  (unless (newest-entry r 'presentation-type (type-of (entry-value e)))
    (raise-arguments-error 'register! "there is no such presentation type" "presentation" (entry-key e) "type" (type-of (entry-value e))))
  (entry-value e))
(define-registry-kind presentation
  #:key symbol? #:value presentation? #:combine 'all #:prepare (type-exists presentation-for)
  #:doc "A way to show values of a type, beside their text.")
(define-registry-kind inline-presentation
  #:key symbol? #:value inline-presentation? #:combine 'all #:prepare (type-exists inline-presentation-for)
  #:doc "Something drawn for a value inside a text view.")

(define-syntaxes (define-presentation define-inline-presentation)
  (let ([definer
         (lambda (kind maker)
           (lambda (stx)
             (syntax-parse stx
               [(_ name:id (~seq kw:keyword value:expr) ...)
                #`(define name
                    (registered-value
                     (register!* '#,kind 'name (#,maker 'name (~@ kw value) ...) #:site #,(site-of stx))))])))])
    (values (definer 'presentation #'make-presentation) (definer 'inline-presentation #'make-inline-presentation))))

;; The presentations of a presented value, best first. One of the type named beats one of a parent only by priority.
(define (presentations-for p chain)
  (define r (scope-chain-registry chain))
  (sort (for/list ([e (in-list (resolve-every 'presentation chain))]
                   #:when (presentation-type-accepts? (entry-value (newest-entry r 'presentation-type (presentation-for (entry-value e))))
                                                      (presented-value p)))
          (entry-value e))
        > #:key presentation-priority))
