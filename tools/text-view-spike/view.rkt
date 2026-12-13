#lang racket/base
;; The Phase 2 spike's view moved into the app in Phase 3 (docs/TEXT-ENGINE-DESIGN.md §8):
;; rackmac/text-engine/view.rkt. This shim keeps the spike's benchmark and tools running.
(require "../../rackmac/text-engine/view.rkt")
(provide (all-from-out "../../rackmac/text-engine/view.rkt"))
