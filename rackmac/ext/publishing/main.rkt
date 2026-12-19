#lang racket/base
;; The publishing extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads publishing.
(require "lang-pollen.rkt"
         "lang-scribble.rkt"
         "pollen-detect.rkt"
         "pollen-server.rkt"
         "preview-sanitize.rkt"
         "publish-settings.rkt"
         "scribble-build.rkt"
         "scribble-preview.rkt"
         "scribble-worker.rkt")
(module load-order racket/base (provide priority) (define priority 50))
