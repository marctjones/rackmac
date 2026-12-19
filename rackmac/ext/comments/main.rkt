#lang racket/base
;; The comments extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads comments.
(require "annotation-panel.rkt")
(module load-order racket/base (provide priority) (define priority 40))
