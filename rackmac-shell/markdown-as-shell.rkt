#lang racket/base
;; The Markdown part registers the kind, the look and the commands, so they go with the part. The procedures are the
;; shell's: they read files and set the window, which a part may not. Each one registered here runs as the shell.
(require (for-syntax racket/base racket/syntax syntax/parse)
         (only-in "../rackmac-kernel/window.rkt" kernels-own)
         (only-in "../rackmac-kernel/private/command.rkt" call-command)
         "../rackmac-kernel/main.rkt")
(provide (rename-out [shell-register! register!] [shell-define-command define-command]))

(define (command-caller name)
  (procedure-rename (lambda (ctx . arguments) (call-command name ctx arguments)) name))

(define (as-shell v)
  (cond
    [(procedure? v) (kernels-own v)]
    [(pair? v) (cons (as-shell (car v)) (as-shell (cdr v)))]
    [(and (struct? v) (let-values ([(type skipped?) (struct-info v)]) (and type (not skipped?))))
     (define fields (cdr (vector->list (struct->vector v))))
     (define new (map as-shell fields))
     (if (for/and ([a (in-list fields)] [b (in-list new)]) (eq? a b))
         v
         (apply (struct-type-make-constructor (let-values ([(type _) (struct-info v)]) type)) new))]
    [else v]))

(define-syntax (shell-register! stx)
  (syntax-parse stx
    [(_ (~alt (~optional (~seq #:scope scope:expr)) (~optional (~seq #:doc doc:expr)) argument:expr) ...)
     #:fail-unless (= (length (syntax->list #'(argument ...))) 3) "expected a kind, a key and a value"
     (with-syntax ([(kind key value) #'(argument ...)])
       #'(register! kind key (as-shell value) (~? (~@ #:scope scope)) (~? (~@ #:doc doc))))]
    [_:id #'register!]))

(begin-for-syntax
  (define-splicing-syntax-class argument-option
    #:attributes (code)
    (pattern (~seq #:prompt e:expr) #:with code #'(#:prompt e))
    (pattern (~seq #:default e:expr) #:with code #'(#:default (as-shell e)))
    (pattern (~seq #:optional) #:with code #'(#:optional? #t))
    (pattern (~seq #:from-subject) #:with code #'(#:from-subject? #t))
    (pattern (~seq #:many) #:with code #'(#:many? #t)))
  (define-syntax-class argument-spec
    #:attributes (id code)
    #:description "an argument, [name type option ...]"
    (pattern [id:id type:expr o:argument-option ...]
      #:with (part ...) (apply append (map syntax->list (syntax->list #'(o.code ...))))
      #:with code #'(make-argument 'id type part ...))
    (pattern id:id
      #:fail-when #'id (format "the argument ~a has no type: write [~a type]" (syntax-e #'id) (syntax-e #'id))
      #:with code #'#f)
    (pattern [id:id]
      #:fail-when #'id (format "the argument ~a has no type: write [~a type]" (syntax-e #'id) (syntax-e #'id))
      #:with code #'#f)))

(define-syntax (shell-define-command stx)
  (syntax-parse stx
    [(_ (name:id a:argument-spec ...)
        (~alt (~once (~seq #:title title:expr) #:name "#:title option") (~once (~seq #:help help:expr) #:name "#:help option")
              (~optional (~seq #:applies applies:expr)) (~optional (~seq #:repeatable? repeatable:expr))
              (~optional (~seq #:open? open:expr))
              (~optional (~seq #:scope scope:expr))) ...
        body:expr ...+)
     #:with ctx (format-id #'name "ctx" #:source #'name)
     #`(define name
         (begin
           (register! 'command 'name
                      (make-command 'name (as-shell (let ([name (lambda (ctx a.id ...) body ...)]) name))
                                    #:title title #:help help #:arguments (list a.code ...)
                                    (~? (~@ #:applies (as-shell applies))) (~? (~@ #:repeatable? repeatable)) (~? (~@ #:open? open)))
                      #:scope (~? scope everywhere) #:doc help)
           (command-caller 'name)))]))
