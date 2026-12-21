#lang info
;; The flowing-text model (rackmac#730): blocks, runs, layers, operations with inverses and the lens
;; interface every flowing-text format joins through. Needs only racket/base: no gui-lib, no draw-lib,
;; nothing of rackmac/ (tests/format-layering-test.rkt checks it).
(define collection "rackmac-flow")
(define deps '("base"))
;; rackcheck-lib: property tests only (test-only; owner approved rackcheck for tests, 2026-12-21).
(define build-deps (quote ("rackunit-lib" "rackcheck-lib" "rackmac-lens" "scribble-lib" "racket-doc")))
(define scribblings '(("scribblings/rackmac-flow.scrbl" ())))
(define pkg-desc "Rackmac's flowing-text document model: blocks, runs, layers, invertible operations and lenses")
(define pkg-authors '("marctjones"))
(define license 'MIT)
