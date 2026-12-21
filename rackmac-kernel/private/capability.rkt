#lang racket/base
;; Permission to reach outside the editor, as a value (docs/TRUST.md §9.4). Only the broker makes one (Core 4); it cannot
;; be forged, taken apart, or sent to a place.
(provide (struct-out capability))
(struct capability () #:authentic)
