#lang racket/base
;; rackmac-slides: the slide model (rackmac#740). A deck of slides whose text frames and speaker notes
;; are rackmac-flow documents, builds as data, a layout that places frames in points, operations with
;; exact inverses, and the lens interface slide formats join through. Documented in
;; scribblings/rackmac-slides.scrbl.
(require "model.rkt" "layout.rkt" "ops.rkt" "lens.rkt")
(provide (all-from-out "model.rkt" "layout.rkt" "ops.rkt" "lens.rkt"))
