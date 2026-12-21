#lang racket/base
;; The module language of `#lang rackmac/keymap` files (#916 (old text-first surfaces design §3.2)):
;; every form must be a shortcut (shape.rkt), and the module is just their data, `shortcuts`, a
;; list of (list keys command language). It exists so a shortcuts file is a real module to Racket's
;; tools; Rackmac never instantiates the file, it parses the text, so the file can never run code.
(require (for-syntax racket/base "shape.rkt"))
(provide (rename-out [keymap-module-begin #%module-begin]) #%datum)

(define-syntax (keymap-module-begin stx)
  (syntax-case stx ()
    [(_ form ...)
     (let ([rows (for/list ([f (in-list (syntax->list #'(form ...)))])
                   (define-values (name command) (binding-shape f))
                   (unless name (raise-syntax-error 'rackmac/keymap command f))
                   (define d (syntax->datum f))
                   (list (car d) command (cdr name)))])
       #`(#%plain-module-begin
          (provide shortcuts)
          (define shortcuts '#,rows)))]))
