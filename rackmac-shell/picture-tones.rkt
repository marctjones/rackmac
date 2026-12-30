#lang racket/base
;; A picture with other colors, or with each pixel as a square: what a slide says of its pictures (slide-paint.rkt) and an SVG of those in it (svg-paint.rkt). Rally's filters
;; are for elements, and it draws a picture that is made larger only smoothed (rackmac #1003).
(require racket/contract/base racket/fixnum racket/match racket/unsafe/ops
         (only-in "../rally/rally/draw.rkt" picture-pixels picture-scale picture? pixels->picture))
(provide
 (contract-out
  ;; Between two colours, by how light each pixel is: the first for black.
  [toned-picture (-> picture? string? string? picture?)]
  ;; more: what is added to each colour's part, from 0 to 1, after it was moved so many times as far from the middle.
  [leveled-picture (-> picture? real? real? picture?)]
  ;; Without what has that colour, or nearly.
  [cleared-picture (-> picture? string? picture?)]
  ;; Each pixel as a square of n by n, for what is to be seen in squares when it is large.
  [enlarged-picture (-> picture? exact-positive-integer? picture?)]))

(define (channels color) (let ([n (string->number (substring color (- (string-length color) 6)) 16)]) (list (quotient n 65536) (modulo (quotient n 256) 256) (modulo n 256))))

(define (leveled-picture p more times)
  (define-values (w h from) (picture-pixels p))
  (define to (bytes-copy from))
  (define table (apply bytes (for/list ([i (in-range 256)]) (max 0 (min 255 (inexact->exact (round (* 255 (+ 0.5 more (* times (- (/ i 255.0) 0.5)))))))))))
  (for* ([i (in-range 0 (bytes-length to) 4)] [k (in-range 3)])
    (define at (unsafe-fx+ i k))
    (unsafe-bytes-set! to at (unsafe-bytes-ref table (unsafe-bytes-ref from at))))
  (pixels->picture w h to #:scale (picture-scale p)))

(define near-enough 9)      ; of 255; a JPEG file changes its colours a little
(define (cleared-picture p color)
  (define-values (w h from) (picture-pixels p))
  (define to (bytes-copy from))
  (match-define (list red green blue) (channels color))
  (for ([i (in-range 0 (bytes-length to) 4)])
    (define-syntax-rule (near? k v) (unsafe-fx<= (fxabs (unsafe-fx- (unsafe-bytes-ref from (unsafe-fx+ i k)) v)) near-enough))
    (when (and (near? 0 red) (near? 1 green) (near? 2 blue)) (unsafe-bytes-set! to (unsafe-fx+ i 3) 0)))
  (pixels->picture w h to #:scale (picture-scale p)))

(define (toned-picture p dark light)
  (define-values (w h from) (picture-pixels p))
  (define to (bytes-copy from))
  (define tables
    (for/list ([a (in-list (channels dark))] [b (in-list (channels light))])
      (apply bytes (for/list ([i (in-range 256)]) (quotient (+ (* (- 255 i) a) (* i b) 127) 255)))))
  (define-values (reds greens blues) (apply values tables))
  (for ([i (in-range 0 (bytes-length to) 4)])
    (define how-light
      (unsafe-fxrshift (unsafe-fx+ (unsafe-fx* 77 (unsafe-bytes-ref from i)) (unsafe-fx+ (unsafe-fx* 150 (unsafe-bytes-ref from (unsafe-fx+ i 1))) (unsafe-fx* 29 (unsafe-bytes-ref from (unsafe-fx+ i 2))))) 8))
    (unsafe-bytes-set! to i (unsafe-bytes-ref reds how-light))
    (unsafe-bytes-set! to (unsafe-fx+ i 1) (unsafe-bytes-ref greens how-light))
    (unsafe-bytes-set! to (unsafe-fx+ i 2) (unsafe-bytes-ref blues how-light)))
  (pixels->picture w h to #:scale (picture-scale p)))

(define (enlarged-picture p n)
  (define-values (w h from) (picture-pixels p))
  (define wide (* w n))
  (define to (make-bytes (* 4 wide h n)))
  (for ([y (in-range h)])
    (define first-row (* 4 y n wide))
    (for* ([x (in-range w)] [i (in-range n)])
      (define source (* 4 (+ x (* y w))))
      (bytes-copy! to (+ first-row (* 4 (+ i (* x n)))) from source (+ source 4)))
    (for ([j (in-range 1 n)]) (bytes-copy! to (+ first-row (* 4 j wide)) to first-row (+ first-row (* 4 wide)))))
  (pixels->picture wide (* h n) to #:scale (* n (picture-scale p))))
