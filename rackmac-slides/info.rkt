#lang info
;; The slide model (rackmac#740): GUI-free, racket/base and rackmac-flow only (tests/format-layering-test.rkt).
(define collection "rackmac-slides")
(define deps '("base" "rackmac-flow"))
;; rackcheck-lib: property tests only (owner approved rackcheck for tests, 2026-12-21).
(define build-deps '("rackunit-lib" "rackcheck-lib" "scribble-lib" "racket-doc"))
(define scribblings '(("scribblings/rackmac-slides.scrbl" ())))
(define pkg-desc "Rackmac's slide model: decks, slides, frames holding flowing text, builds, layout, invertible operations and lenses")
(define pkg-authors '("marctjones"))
(define license 'MIT)
