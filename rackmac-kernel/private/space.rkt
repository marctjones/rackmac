#lang racket/base
;; Where a part's code finds the modules that it is given: a namespace, and by what names it has them. They are asked for by a quoted name, such as
;; 'rackmac/text, and the space says which module of the running program that is. So a part's compiled form says nothing of where Rackmac's files are,
;; and is good wherever they are put; and nothing has to be compiled to give a module another name.
(provide make-space space-namespace space-resolver current-space in-space name-in)

(struct space (namespace resolver) #:authentic)

;; names: name -> the module that it is, which is declared in the namespace: its file, or another quoted name.
(define (make-space namespace names)
  (define otherwise (current-module-name-resolver))
  (define (named path) (or (and (pair? path) (eq? (car path) 'quote) (hash-ref names (cadr path) #f)) path))
  (space namespace
         (case-lambda
           [(name from) (otherwise name from)]     ; tells that a module was declared
           [(path relative-to stx load?) (otherwise (named path) relative-to stx load?)])))

;; What a module goes by there that the code names so: a resolved module path.
(define (name-in s name)
  (in-space s (lambda () (module-path-index-resolve (module-path-index-join `(quote ,name) #f)))))

;; That of the code that is running.
(define (current-space) (space (current-namespace) (current-module-name-resolver)))
(define (in-space s thunk)
  (parameterize ([current-namespace (space-namespace s)] [current-module-name-resolver (space-resolver s)]) (thunk)))
