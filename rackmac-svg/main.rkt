#lang racket/base
;; Drawings, to read (docs/SVG.md): `read-drawing` gives one, of SVG or of Windows' formats, which says from the back to the front what to fill, write and place.
(require "any.rkt" "bounds.rkt" "drawing.rkt" "reader.rkt" "steps.rkt" "tree.rkt" "values.rkt")
(provide (all-from-out "any.rkt" "drawing.rkt" "reader.rkt") looks-like-svg? ops-box box-steps moved-steps steps-box matrix/c rgba/c matrix-times matrix-inverse matrix-at matrix-growth scaling shift unmoved color-text)
