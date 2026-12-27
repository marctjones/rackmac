#lang racket/base
;; What Rally's drawing calls cannot do yet (rally #491), done to pixels, which are made for the size that is drawn: a picture that shows only where another does,
;; a picture that is turned or slanted, and a gradient that is not round. Each gives a picture whose top left is at a whole unit.
(require racket/contract/base racket/fixnum racket/flonum racket/match racket/unsafe/ops
         (only-in "../rally/rally/draw.rkt" picture-pixels picture-scale picture? pixels->picture)
         "../rackmac-svg/main.rkt")
(provide
 (contract-out
  ;; by-light?: whether how light the cover is counts too. They have the same size.
  [covered-picture (-> picture? picture? boolean? picture?)]
  ;; m: from the picture's units to those of the result, which is w by h units, so many pixels to each, and has x, y at its top left.
  [turned-picture (-> picture? matrix/c real? real? exact-positive-integer? exact-positive-integer? real? picture?)]
  ;; Between two colours, by how light each pixel is: the first for black.
  [toned-picture (-> picture? string? string? picture?)]
  ;; more: what is added to each colour's part, from 0 to 1, after it was moved so many times as far from the middle.
  [leveled-picture (-> picture? real? real? picture?)]
  ;; Without what has that colour, or nearly.
  [cleared-picture (-> picture? string? picture?)]
  ;; Each pixel as a square of n by n, for what is to be seen in squares when it is large.
  [enlarged-picture (-> picture? exact-positive-integer? picture?)]
  ;; m: from the result's units to the drawing's.
  [radial-picture (-> radial? matrix/c real? real? exact-positive-integer? exact-positive-integer? real? picture?)]
  [color-between (->* ((listof (cons/c real? rgba/c)) real?) (any/c) rgba/c)]))      ; the places may be any that rise

(define (covered-picture p cover by-light?)
  (define-values (w h from) (picture-pixels p))
  (define-values (_w _h over) (picture-pixels cover))
  (define to (bytes-copy from))
  (define size (bytes-length to))
  (let loop ([i 0])
    (when (unsafe-fx< i size)
      (define-syntax-rule (light k) (unsafe-bytes-ref over (unsafe-fx+ i k)))
      (define a (light 3))
      (define shows
        (cond [(eq? a 0) 0]
              [by-light? (unsafe-fxquotient (unsafe-fx* a (unsafe-fxrshift (unsafe-fx+ (unsafe-fx* 54 (light 0)) (unsafe-fx+ (unsafe-fx* 183 (light 1)) (unsafe-fx* 19 (light 2)))) 8)) 255)]
              [else a]))
      (unless (eq? shows 255)
        (unsafe-bytes-set! to (unsafe-fx+ i 3) (unsafe-fxquotient (unsafe-fx+ (unsafe-fx* shows (unsafe-bytes-ref from (unsafe-fx+ i 3))) 127) 255)))
      (loop (unsafe-fx+ i 4))))
  (pixels->picture w h to #:scale (picture-scale p)))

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
    (define its (fl (picture-scale p)))
    (define units (fl scale))
    ;; from the middle of a pixel of the result to a place among the picture's
    (define-values (ax bx cy dy) (values (fl/ (fl* its a) units) (fl/ (fl* its b) units) (fl/ (fl* its c) units) (fl/ (fl* its d) units)))
    (define-values (x0 y0) (values (fl- (fl* its (fl+ (fl+ (fl* a (fl x)) (fl* c (fl y))) e)) 0.5) (fl- (fl* its (fl+ (fl+ (fl* b (fl x)) (fl* d (fl y))) f)) 0.5)))
    (define-values (most-x most-y) (values (->fl wide) (->fl high)))
    (define sums (make-flvector 4))
    (define-syntax-rule (add! px py part)
      (when (and (unsafe-fx>= px 0) (unsafe-fx>= py 0) (unsafe-fx< px wide) (unsafe-fx< py high))
        (define i (unsafe-fx* 4 (unsafe-fx+ px (unsafe-fx* py wide))))
        (define opacity (unsafe-bytes-ref from (unsafe-fx+ i 3)))
        (unless (eq? opacity 0)
          (define alpha (fl* part (->fl opacity)))
          (define-syntax-rule (one k v) (flvector-set! sums k (fl+ (flvector-ref sums k) v)))
          (one 3 alpha)
          (one 0 (fl* alpha (->fl (unsafe-bytes-ref from i))))
          (one 1 (fl* alpha (->fl (unsafe-bytes-ref from (unsafe-fx+ i 1)))))
          (one 2 (fl* alpha (->fl (unsafe-bytes-ref from (unsafe-fx+ i 2))))))))
    ;; the columns in which a line of the result meets the picture along one of its sides: from + step times column, from -1 to most
    (define (columns from step most)
      (cond [(fl< (flabs step) 1e-9) (if (fl< -1.0 from most) (values 0.0 (->fl to-w)) (values 1.0 0.0))]
            [else (define-values (p q) (values (fl/ (fl- -1.0 from) step) (fl/ (fl- most from) step))) (values (flmin p q) (flmax p q))]))
    (for ([row (in-range to-h)])
      (define middle (fl+ (->fl row) 0.5))
      (define-values (row-x row-y) (values (fl+ x0 (fl* cy middle)) (fl+ y0 (fl* dy middle))))
      (define-values (p0 p1) (columns row-x ax most-x))
      (define-values (q0 q1) (columns row-y bx most-y))
      (define-values (low high*) (values (flmax 0.0 (fl- (flmax p0 q0) 2.0)) (flmin (->fl to-w) (fl+ (flmin p1 q1) 2.0))))
      (when (fl< low high*)
        (for ([column (in-range (fl->fx (flfloor low)) (fl->fx (flfloor high*)))])
          (flvector-set! sums 0 0.0) (flvector-set! sums 1 0.0) (flvector-set! sums 2 0.0) (flvector-set! sums 3 0.0)
          (for ([look (in-list looks)])
            (define-values (u v) (values (fl+ (->fl column) (car look)) (fl+ (->fl row) (cdr look))))
            (define-values (sx sy) (values (fl+ (fl+ x0 (fl* ax u)) (fl* cy v)) (fl+ (fl+ y0 (fl* bx u)) (fl* dy v))))
            (when (and (fl< -1.0 sx most-x) (fl< -1.0 sy most-y))
              (define-values (fx* fy*) (values (flfloor sx) (flfloor sy)))
              (define-values (right down) (values (fl- sx fx*) (fl- sy fy*)))
              (define-values (px py) (values (fl->fx fx*) (fl->fx fy*)))
              (add! px py (fl* (fl- 1.0 right) (fl- 1.0 down)))
              (add! (unsafe-fx+ px 1) py (fl* right (fl- 1.0 down)))
              (add! px (unsafe-fx+ py 1) (fl* (fl- 1.0 right) down))
              (add! (unsafe-fx+ px 1) (unsafe-fx+ py 1) (fl* right down))))
          (define alpha (flvector-ref sums 3))
          (when (fl> alpha 0.0)
            (define i (fx* 4 (fx+ column (fx* row to-w))))
            (for ([k (in-range 3)]) (bytes-set! to (fx+ i k) (fxmin 255 (fl->fx (flround (fl/ (flvector-ref sums k) alpha))))))
            (bytes-set! to (fx+ i 3) (fxmin 255 (fl->fx (flround (fl/ alpha n))))))))))
  (pixels->picture to-w to-h to #:scale scale))

;; after?: where two stops have this place, the color that goes on from it, and not the one that leads to it.
(define (color-between stops t [after? #t])
  (let find ([stops stops] [before #f])
    (match stops
      ['() (cdr before)]
      [(cons (cons at color) more)
       (cond [(or (> t at) (and after? (= t at))) (find more (car stops))]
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
  (define-values (ox oy) (values (fl (* in (- fx0 cx))) (fl (* in (- fy0 cy)))))
  (define inner (fl- (fl+ (fl* ox ox) (fl* oy oy)) (fl (* r r))))
  (define-values (to-w to-h) (values (pixels-wide w scale) (pixels-wide h scale)))
  (define to (make-bytes (* 4 to-w to-h)))
  (define units (fl scale))
  (define-values (left top from-x from-y) (values (fl x) (fl y) (fl+ (fl cx) ox) (fl+ (fl cy) oy)))
  (define most (->fl (sub1 table-size)))
  (define kind (case spread [(repeat) 1] [(reflect) 2] [else 0]))
  (for ([row (in-range to-h)])
    (define uy (fl+ top (fl/ (fl+ (->fl row) 0.5) units)))
    (define-values (row-x row-y) (values (fl- (fl+ (fl* c uy) e) from-x) (fl- (fl+ (fl* d uy) f) from-y)))
    (define start (fx* row to-w))
    (let loop ([column 0])
      (when (unsafe-fx< column to-w)
        (define ux (fl+ left (fl/ (fl+ (->fl column) 0.5) units)))
        (define-values (dx dy) (values (fl+ (fl* a ux) row-x) (fl+ (fl* b ux) row-y)))
        (define far (fl+ (fl* dx dx) (fl* dy dy)))
        (define toward (fl+ (fl* dx ox) (fl* dy oy)))
        (define t (if (fl< far 1e-18) 0.0 (fl/ far (fl- (flsqrt (flmax 0.0 (fl- (fl* toward toward) (fl* far inner)))) toward))))
        (define place
          (cond [(eq? kind 0) (flmin 1.0 t)]
                [(eq? kind 1) (fl- t (flfloor t))]
                [else (let ([v (fl- t (fl* 2.0 (flfloor (fl/ t 2.0))))]) (if (fl> v 1.0) (fl- 2.0 v) v))]))
        (define from (unsafe-fx* 4 (fl->fx (flround (fl* most (flmax 0.0 (flmin 1.0 place)))))))
        (define i (unsafe-fx* 4 (unsafe-fx+ start column)))
        (let-syntax ([copy (syntax-rules () [(_ k ...) (begin (unsafe-bytes-set! to (unsafe-fx+ i k) (unsafe-bytes-ref table (unsafe-fx+ from k))) ...)])]) (copy 0 1 2 3))
        (loop (unsafe-fx+ column 1)))))
  (pixels->picture to-w to-h to #:scale scale))
(define (fl v) (real->double-flonum v))
