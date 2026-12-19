#lang racket/base
;; Fixture for tests/sweep-tool-test.rkt: passes (sleeps briefly, records its start and end).
(require racket/file)
(define dir (getenv "SWEEP_FIXTURE_STAMPS"))
(define t0 (current-inexact-milliseconds))
(sleep 0.4)
(when dir (display-to-file (format "~a ~a ~a\n" "hook-budget-test" t0 (current-inexact-milliseconds)) (build-path dir "hook-budget-test") #:exists 'truncate))
