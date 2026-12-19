#lang racket/base
(require racket/class racket/gui/base "../../ui/gfx.rkt")
(provide draw-probe probe-drawn)
(define probe-drawn #f)
(define (draw-probe)
  (define bm (make-bitmap 40 20))
  (fill-rounded-rect! (image-gfx bm) (make-color 0 0 0) 2 2 30 10 2)   ; drawn through the core's ui/gfx.rkt
  (define px (make-bytes 4))
  (send bm get-argb-pixels 10 5 1 1 px)
  (set! probe-drawn (= 255 (bytes-ref px 0)))
  probe-drawn)
(void (draw-probe))
