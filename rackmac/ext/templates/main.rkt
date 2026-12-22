#lang racket/base
;; The templates extension (fast path): its entry module, edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads templates.
(require "templates.rkt"
         "insert-date.rkt")
(module load-order racket/base (provide priority) (define priority 50))
