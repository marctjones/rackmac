#lang racket/base
;; The module language of `#lang rackmac/toolbar` files: every form must be a toolbar entry
;; (shape.rkt), and the module is just their data, `layout`, a list of (list command add-or-hide
;; language). Rackmac never instantiates the file; it parses the text, so it can never run code.
(require (for-syntax racket/base "shape.rkt"))
(provide (rename-out [toolbar-module-begin #%module-begin]) #%datum)

(define-syntax (toolbar-module-begin stx)
  (syntax-case stx ()
    [(_ form ...)
     (let ([rows (for/list ([f (in-list (syntax->list #'(form ...)))])
                   (define-values (name what) (layout-shape f))
                   (unless name (raise-syntax-error 'rackmac/toolbar what f))
                   (list (car name) what (cdr name)))])
       #`(#%plain-module-begin
          (provide layout)
          (define layout '#,rows)))]))
