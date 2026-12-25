#lang racket/base
;; SVG drawings, to read (docs/SVG.md): `read-svg` gives a drawing, which says from the back to the front what to fill, write and place.
(require "bounds.rkt" "drawing.rkt" "reader.rkt" "steps.rkt" "tree.rkt" "values.rkt")
(provide (all-from-out "drawing.rkt" "reader.rkt") looks-like-svg? ops-box box-steps moved-steps steps-box matrix/c rgba/c matrix-times matrix-inverse matrix-at matrix-growth scaling shift unmoved color-text)
