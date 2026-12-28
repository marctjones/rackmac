#lang racket/base
;; The text of a file as a string, taken in when the module that names it is compiled: a packaged Rackmac has no source files beside it.
;;   (embedded-text "console-worker.rkt")     from the folder of the module that says this
(require (for-syntax racket/base racket/file compiler/cm-accomplice))
(provide embedded-text)
(define-syntax (embedded-text stx)
  (define file (simplify-path (path->complete-path (syntax-e (cadr (syntax-e stx))) (or (current-load-relative-directory) (current-directory)))))
  (register-external-module file)
  (datum->syntax stx (file->string file)))
