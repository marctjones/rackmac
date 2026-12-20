#lang racket/base
;; Measures whether an active clip that cuts no glyph changes how racket/draw (Cairo and Pango) rasterises
;; text, at 1x and 2x, against the same line drawn with no clip; then a clip that cuts the line, counted
;; inside and outside the cut. For the widget toolkit design (canopy/, its §9): run it on each platform,
;; macOS in particular, where Pango draws through CoreText. `racket tools/clip-text-measure.rkt`
(require racket/class racket/draw)
(define (render scale clip)
  (define bm (make-bitmap 400 60 #:backing-scale scale))
  (define dc (send bm make-dc))
  (send dc set-smoothing 'aligned)
  (send dc set-font (make-font #:size 15 #:family 'swiss #:size-in-pixels? #t))
  (when clip (send dc set-clipping-rect (car clip) (cadr clip) (caddr clip) (cadddr clip)))
  (send dc draw-text "The parties agree that fees are billed monthly. Wq" 4 10)
  (define w (* scale 400)) (define h (* scale 60))
  (define b (make-bytes (* 4 w h)))
  (send bm get-argb-pixels 0 0 w h b #f #t #:unscaled? #t)
  b)
(define (diff a b) (for/sum ([x (in-bytes a)] [y (in-bytes b)]) (if (= x y) 0 1)))
(for ([scale '(1 2)])
  (define none (render scale #f))
  (for ([c (list '(0 0 400 60) '(2 2 396 56) '(0 0 400 60.5) '(0.5 0.5 399 59) '(1 8 398 30))])
    (printf "scale ~a clip ~a: bytes differing from unclipped ~a\n" scale c (diff none (render scale c)))))
(for ([scale '(1 2)])
  (define none (render scale #f))
  (define cut (render scale '(0 0 200 60)))
  (define w (* scale 400))
  (printf "scale ~a, clip cutting mid-text at x=200: ~a bytes differ; in the uncut left 180 px: ~a\n" scale (diff none cut)
          (for*/sum ([y (in-range (* scale 60))] [x (in-range (* scale 180))] [k 4])
            (define i (+ k (* 4 (+ x (* y w))))) (if (= (bytes-ref none i) (bytes-ref cut i)) 0 1))))
