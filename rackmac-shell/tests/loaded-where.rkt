#lang racket/base
;; For late-test.rkt: which folder was the current one when this was loaded.
(provide folder-when-loaded)
(define folder (current-directory))
(define (folder-when-loaded) folder)
