#lang racket/base
;; The Phase 2 spike's layout moved into the app in Phase 3 (docs/TEXT-ENGINE-DESIGN.md §8):
;; rackmac/text-engine/layout.rkt. This shim keeps the spike's benchmark and tools running.
(require "../../rackmac/text-engine/layout.rkt")
(provide (all-from-out "../../rackmac/text-engine/layout.rkt"))
