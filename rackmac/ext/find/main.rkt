#lang racket/base
;; The find extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads find.
(require "find-highlight.rkt"
         "find-marks.rkt"
         "find-bar.rkt")
(module load-order racket/base (provide priority) (define priority 40))
