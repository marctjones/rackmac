#lang racket/base
;; Which build of the libraries for parts this is, for the parts that are kept compiled (as rackmac-kernel/part/identity.rkt is for the
;; part language): marked anew whenever one of them, or anything it requires, was compiled again.
(require (for-syntax racket/base) (only-in "editor.rkt") (only-in "elements.rkt") (only-in "live-forms.rkt") (only-in "views.rkt"))
(provide libraries-identity)
(define-syntax (mark stx) (datum->syntax #'here (format "~a-~a" (current-inexact-milliseconds) (random 1000000000))))
(define libraries-identity (mark))
