#lang info
;; Rackmac's kernel (docs/KERNEL.md, DECISIONS.md entry 15): the seven concepts of docs/ARCHITECTURE.md as code, with no GUI. It requires
;; the text package and racket/base's libraries only; tests/layering-test.rkt holds that for every module.
(define collection "rackmac-kernel")
(define deps '("base" "rackmac-text"))
;; rackcheck-lib: property tests only (owner approved rackcheck for tests, 2026-12-21).
(define build-deps '("rackunit-lib" "rackcheck-lib" "rackmac-lens" "scribble-lib" "at-exp-lib" "racket-doc"))
(define scribblings '(("scribblings/rackmac-kernel.scrbl" (multi-page))))
;; The benchmark is run by hand and by the quick check (`racket rackmac-kernel/bench/keystroke.rkt --gate`).
(define compile-omit-paths '("bench"))
(define test-omit-paths '("bench" "scribblings"))
(define pkg-desc "Rackmac's kernel: values, transactions, presentations, commands, the registry, scope, layers of trust and time, with no GUI")
(define pkg-authors '("marctjones"))
(define license 'MIT)
