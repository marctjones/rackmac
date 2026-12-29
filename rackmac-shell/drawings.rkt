#lang racket/base
;; `(require rackmac/drawings)` in a part with (view elements): what lies on the sheets, slides and pages of office files, drawn in a canvas of the part's.
;; paint-chart! draws a chart of rackmac-sheets/chart.rkt in a box (chart-paint.rkt). make-slide-pictures and what goes with it decode picture files as they
;; are first drawn, and keep them while they show (slide-pictures.rkt). The part says where, how large and when, and its drawing runs as the part.
(require "late.rkt" "slide-pictures.rkt")
(require-late "chart-paint.rkt" paint-chart!)
(provide paint-chart! (all-from-out "slide-pictures.rkt"))
