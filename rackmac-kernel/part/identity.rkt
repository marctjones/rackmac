#lang racket/base
;; Which build of the part language this is. A part that was compiled and kept is good only for the language it was
;; checked against (private/part.rkt). This module is compiled again whenever the language, or anything it requires,
;; has changed, and is marked anew each time.
(require (for-syntax racket/base) (only-in "language.rkt"))
(provide language-identity)
(define-syntax (mark stx) (datum->syntax #'here (format "~a-~a" (current-inexact-milliseconds) (random 1000000000))))
(define language-identity (mark))
