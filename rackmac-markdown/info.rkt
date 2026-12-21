#lang info
(define collection "rackmac-markdown")
;; draw-lib is racket/draw (not gui-lib), for pdf.rkt's pdf-dc%; nothing else needs it, and
;; `(require rackmac-markdown)` never loads it.
;; rackmac-flow: flow.rkt, the Markdown -> flowing-text view (rackmac#726, D2: get only, no put).
(define deps '("base" "draw-lib" "rackmac-text" "rackmac-flow"))
;; commonmark-lib is the differential-test oracle (design §5, §0), used only by
;; tests/oracle-test.rkt, which skips cleanly when it is absent; never a runtime dependency.
;; rackcheck-lib: property tests (tests/outline-test.rkt), test-only, as in Rally (owner, 2026-12-21).
(define build-deps '("rackunit-lib" "rackcheck-lib" "commonmark-lib" "scribble-lib" "racket-doc"))
;; Scribble docs for the modules that have them so far (README.md covers the rest).
(define scribblings '(("scribblings/flow.scrbl" ())))
(define pkg-desc "Rackmac's own pure-Racket CommonMark implementation")
(define pkg-authors '("marctjones"))
(define license 'MIT)
(define test-omit-paths '("tests/fixtures"))
