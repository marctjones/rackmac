#lang racket/base
;; The spelling extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads spelling.
(require "spell-checker.rkt"
         "spell-engine.rkt"
         "spell-mac.rkt"
         "spell.rkt"
         "spell-marks.rkt"
         "spell-worker.rkt")
(module load-order racket/base (provide priority) (define priority 40))
