#lang racket/base
;; The export extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads export.
(require "office.rkt"
         "pandoc.rkt"
         "pdf-export.rkt")
(module load-order racket/base (provide priority) (define priority 50))
