#lang racket/base
;; What the window's program offers parts beside Rally's (rackmac-elements): `(require rackmac/shell)` and `(require rackmac/docx)`.
;; Neither takes a grant. Requiring this module offers them.
(require (for-syntax racket/base) (only-in "../rackmac-kernel/window.rkt" offer-library!) (only-in "entries.rkt") (only-in "docx.rkt"))

;; Another one whenever one of the two, or this, was compiled again.
(define-syntax (mark stx) (datum->syntax #'here (format "~a-~a" (current-inexact-milliseconds) (random 1000000000))))
(define identity (mark))
(define (offer! name file)
  (offer-library! name
                  (resolved-module-path-name
                   (module-path-index-resolve (module-path-index-join file (variable-reference->module-path-index (#%variable-reference)))))
                  (variable-reference->empty-namespace (#%variable-reference))
                  #:identity identity))
(offer! 'rackmac/shell "entries.rkt")
(offer! 'rackmac/docx "docx.rkt")
