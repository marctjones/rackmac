#lang racket/base
;; How the shell offers the parts a library that is a module beside the one that uses this: (define-offer offer!), then (offer! 'rackmac/code "code-lib.rkt" #:needs request).
;; The module that uses it requires the libraries too, so that it is compiled again when one of them is. The mark that is made then tells the loader to compile the parts again that
;; were compiled with the ones before.
(require (for-syntax racket/base) (only-in "../rackmac-kernel/window.rkt" offer-library!))
(provide define-offer)

(define-syntax (mark stx) (datum->syntax #'here (format "~a-~a" (current-inexact-milliseconds) (random 1000000000))))
(define-syntax-rule (define-offer offer!)
  (begin
    (define identity (mark))
    (define (offer! name file #:needs [needs #f])
      (offer-library! name
                      (resolved-module-path-name
                       (module-path-index-resolve (module-path-index-join file (variable-reference->module-path-index (#%variable-reference)))))
                      (variable-reference->empty-namespace (#%variable-reference))
                      #:needs needs #:identity identity))))
