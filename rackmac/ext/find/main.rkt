#lang racket/base
;; The find extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads find.
(require "find-highlight.rkt"
         "find-marks.rkt"
         "find-bar.rkt")
;; For tools that drive the bar through the loaded extension (extension-ref), never a second, static instance:
;; tools/window-render.rkt's --find render.
(provide show-find-bar! hide-find-bar! set-find-options! main-find-bar)
(module load-order racket/base (provide priority) (define priority 40))
