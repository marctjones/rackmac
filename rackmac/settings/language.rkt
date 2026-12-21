#lang racket/base
;; The module language of `#lang rackmac/settings` files (#916 (old text-first surfaces design §3)):
;; every form must be an entry (shape.rkt), and the module is just their data, `settings`, an
;; association list. It exists so a settings file is a real module to Racket's tools (`raco make`
;; and DrRacket report a bad entry at its line); Rackmac itself never instantiates the file, it
;; parses the text (grammar.rkt), so a settings file can never run code.
(require (for-syntax racket/base "shape.rkt"))
(provide (rename-out [settings-module-begin #%module-begin]) #%datum)

(define-syntax (settings-module-begin stx)
  (syntax-case stx ()
    [(_ form ...)
     (let ([pairs (for/list ([f (in-list (syntax->list #'(form ...)))])
                    (define-values (name value) (entry-shape f))
                    (unless name (raise-syntax-error 'rackmac/settings value f))
                    (cons name value))])
       #`(#%plain-module-begin
          (provide settings)
          (define settings '#,pairs)))]))
