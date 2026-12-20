#lang racket/base
;; The code-languages extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads code-languages.
(require "colorers.rkt"
         "colors.rkt"
         "worker.rkt"
         "highlight.rkt"
         "lang-code-engine.rkt")
(module load-order racket/base (provide priority) (define priority 30))
