#lang racket/base
;; The text-tools extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads text-tools.
(require "selection-tools.rkt"
         "record-actions.rkt"
         "tools-menu.rkt")
(module load-order racket/base (provide priority) (define priority 40))
