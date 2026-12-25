#lang racket/base
;; What Rally's drawing calls cannot do yet (rally #491), done to pixels, which are made for the size that is drawn: a picture that shows only where another does,
;; a picture that is turned or slanted, and a gradient that is not round. Each gives a picture whose top left is at a whole unit.
(require racket/contract/base racket/fixnum racket/flonum racket/match
         (only-in "../rally/rally/draw.rkt" picture-pixels picture-scale picture? pixels->picture)
         "../rackmac-svg/main.rkt")
(provide
 (contract-out
  ;; by-light?: whether how light the cover is counts too. They have the same size.
  [covered-picture (-> picture? picture? boolean? picture?)]
  ;; m: from the picture's units to those of the result, which is w by h units, so many pixels to each, and has x, y at its top left.
  [turned-picture (-> picture? matrix/c real? real? exact-positive-integer? exact-positive-integer? real? picture?)]
  ;; m: from the result's units to the drawing's.
  [radial-picture (-> radial? matrix/c real? real? exact-positive-integer? exact-positive-integer? real? picture?)]
  [color-between (-> (listof (cons/c real? rgba/c)) real? rgba/c)]))      ; the places may be any that rise

(define (covered-picture p cover by-light?)
  (define-values (w h from) (picture-pixels p))
  (define-values (_w _h over) (picture-pixels cover))
  (define to (bytes-copy from))
  (for ([i (in-range 0 (bytes-length to) 4)])
    (define a (bytes-ref over (fx+ i 3)))
    (define shows
      (if by-light?
          (fxquotient (fx* a (fxquotient (fx+ (fx* 54 (bytes-ref over i)) (fx+ (fx* 183 (bytes-ref over (fx+ i 1))) (fx* 19 (bytes-ref over (fx+ i 2))))) 256)) 255)
          a))
    (bytes-set! to (fx+ i 3) (fxquotient (fx+ (fx* shows (bytes-ref from (fx+ i 3))) 127) 255)))
  (pixels->picture w h to #:scale (picture-scale p)))

(define (pixels-wide units scale) (inexact->exact (ceiling (* units scale))))

;; Between the four nearest pixels. A quarter turn looks once for each pixel, and any other four times, so that lines stay even.
(define (turned-picture p m x y w h scale)
  (define-values (wide high from) (picture-pixels p))
  (define-values (to-w to-h) (values (pixels-wide w scale) (pixels-wide h scale)))
  (define to (make-bytes (* 4 to-w to-h)))
  (define back (matrix-inverse m))
  (when back
    (match-define (vector a b c d e f) back)
    (define straight? (or (< (+ (abs a) (abs d)) 1e-9) (< (+ (abs b) (abs c)) 1e-9)))
    (define looks (if straight? '((0.5 . 0.5)) '((0.25 . 0.25) (0.75 . 0.25) (0.25 . 0.75) (0.75 . 0.75))))
    (define n (->fl (length looks)))
    (define its (real->double-flonum (picture-scale p)))
    (define units (real->double-flonum scale))
    (define-values (left top) (values (real->double-flonum x) (real->double-flonum y)))
    (define sums (make-flvector 4))
    (define (add! px py part)
      (when (and (fx>= px 0) (fx>= py 0) (fx< px wide) (fx< py high) (fl> part 0.0))
        (define i (fx* 4 (fx+ px (fx* py wide))))
        (define alpha (fl* part (->fl (bytes-ref from (fx+ i 3)))))
        (flvector-set! sums 3 (fl+ (flvector-ref sums 3) alpha))
        (for ([k (in-range 3)]) (flvector-set! sums k (fl+ (flvector-ref sums k) (fl* alpha (->fl (bytes-ref from (fx+ i k)))))))))
    (for* ([row (in-range to-h)] [column (in-range to-w)])
      (for ([k (in-range 4)]) (flvector-set! sums k 0.0))
      (for ([look (in-list looks)])
        (define-values (ux uy) (values (fl+ left (fl/ (fl+ (->fl column) (car look)) units)) (fl+ top (fl/ (fl+ (->fl row) (cdr look)) units))))
        (define sx (fl- (fl* its (fl+ (fl+ (fl* a ux) (fl* c uy)) e)) 0.5))
        (define sy (fl- (fl* its (fl+ (fl+ (fl* b ux) (fl* d uy)) f)) 0.5))
        (when (and (fl< -1.0 sx (->fl wide)) (fl< -1.0 sy (->fl high)))
          (define-values (fx* fy*) (values (flfloor sx) (flfloor sy)))
          (define-values (right down) (values (fl- sx fx*) (fl- sy fy*)))
          (define-values (px py) (values (fl->fx fx*) (fl->fx fy*)))
          (add! px py (fl* (fl- 1.0 right) (fl- 1.0 down)))
          (add! (fx+ px 1) py (fl* right (fl- 1.0 down)))
          (add! px (fx+ py 1) (fl* (fl- 1.0 right) down))
          (add! (fx+ px 1) (fx+ py 1) (fl* right down))))
      (define alpha (flvector-ref sums 3))
      (when (fl> alpha 0.0)
        (define i (fx* 4 (fx+ column (fx* row to-w))))
        (for ([k (in-range 3)]) (bytes-set! to (fx+ i k) (fxmin 255 (fl->fx (flround (fl/ (flvector-ref sums k) alpha))))))
        (bytes-set! to (fx+ i 3) (fxmin 255 (fl->fx (flround (fl/ alpha n))))))))
  (pixels->picture to-w to-h to #:scale scale))

(define (color-between stops t)
  (let find ([stops stops] [before #f])
    (match stops
      ['() (cdr before)]
      [(cons (cons at color) more)
       (cond [(> t at) (find more (car stops))]
             [(or (not before) (= at (car before))) color]
             [else
              (define part (/ (- t (car before)) (- at (car before))))
              (define (mix a b) (+ a (* part (- b a))))
              (match* ((cdr before) color)
                [((list r g b a) (list R G B A))
                 (define (whole v) (inexact->exact (round v)))
                 (list (whole (mix r R)) (whole (mix g G)) (whole (mix b B)) (max 0 (min 1 (mix a A))))])])])))

(define table-size 512)
(define (radial-picture g m x y w h scale)
  (match-define (radial back cx cy r fx0 fy0 stops spread) g)
  (match-define (vector a b c d e f) (matrix-times back m))
  (define table (make-bytes (* 4 table-size)))
  (for ([i (in-range table-size)])
    (match-define (list red green blue alpha) (color-between stops (/ i (sub1 table-size))))
    (for ([v (in-list (list red green blue (inexact->exact (round (* 255 alpha)))))] [k (in-naturals)]) (bytes-set! table (+ (* 4 i) k) v)))
  ;; a focus on the circle or outside it is moved in
  (define off (sqrt (+ (* (- fx0 cx) (- fx0 cx)) (* (- fy0 cy) (- fy0 cy)))))
  (define in (if (> off (* 0.99 r)) (/ (* 0.99 r) off) 1.0))
  (define-values (ox oy) (values (* in (- fx0 cx)) (* in (- fy0 cy))))
  (define inner (- (+ (* ox ox) (* oy oy)) (* r r)))
  (define-values (to-w to-h) (values (pixels-wide w scale) (pixels-wide h scale)))
  (define to (make-bytes (* 4 to-w to-h)))
  (define units (real->double-flonum scale))
  (for* ([row (in-range to-h)] [column (in-range to-w)])
    (define-values (ux uy) (values (+ x (/ (+ column 0.5) units)) (+ y (/ (+ row 0.5) units))))
    (define-values (dx dy) (values (- (+ (* a ux) (* c uy) e) cx ox) (- (+ (* b ux) (* d uy) f) cy oy)))
    (define far (+ (* dx dx) (* dy dy)))
    (define toward (+ (* dx ox) (* dy oy)))
    (define t (if (< far 1e-18) 0.0 (/ far (+ (- toward) (sqrt (max 0.0 (- (* toward toward) (* far inner))))))))
    (define place
      (case spread
        [(repeat) (- t (floor t))]
        [(reflect) (let ([v (- t (* 2 (floor (/ t 2))))]) (if (> v 1) (- 2 v) v))]
        [else (max 0.0 (min 1.0 t))]))
    (define from (* 4 (max 0 (min (sub1 table-size) (inexact->exact (round (* place (sub1 table-size))))))))
    (bytes-copy! to (* 4 (+ column (* row to-w))) table from (+ from 4)))
  (pixels->picture to-w to-h to #:scale scale))
