#lang info
(define collection "rackmac-text")
(define deps '("base"))
(define build-deps '("rackunit-lib"))
;; The benchmarks compare against racket/gui's text%, which this package does not depend on: they are
;; run by hand (`racket rackmac-text/bench/bench.rkt`), never built or tested with the package.
(define compile-omit-paths '("bench"))
(define test-omit-paths '("bench"))
(define pkg-desc "Rackmac's text engine model: a chunk tree, change sets, markers, decorations, an undo tree and editor states, with no GUI")
(define pkg-authors '("marctjones"))
(define license 'MIT)
