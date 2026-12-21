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
         "scribble-preview.rkt")
;; Not scribble-worker.rkt: scribble-build.rkt starts it by path (define-runtime-path) in a separate `racket`
;; process, never in Rackmac's own, so nothing here instantiates it (its work is in `module+ main`).
(module load-order racket/base (provide priority opens) (define priority 50) (define opens '("scrbl" "pmd" "pm" "p" "pp" "ptree")))
