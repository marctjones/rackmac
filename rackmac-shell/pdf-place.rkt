#lang racket/base
;; Where the pages of a PDF file stand, one below another, at each size: numbers alone. All is in the window's units but where it says points.
(require racket/contract/base racket/math)
(define count/c exact-nonnegative-integer?)
(define sizes/c (vectorof (cons/c real? real?)))      ; of each page in points
(provide
 (contract-out
  [units-a-point real?]
  [smallest-zoom real?] [largest-zoom real?]
  ;; tops: where each page begins, and then where the last ends. zoom: 1 for the size on paper.
  [struct pages-placed ([sizes sizes/c] [zoom real?] [tops vector?] [width real?] [height real?])]
  [place-pages (-> sizes/c real? pages-placed?)]
  [page-width (-> pages-placed? count/c real?)]
  [page-height (-> pages-placed? count/c real?)]
  ;; The page at this height, the nearest where there is none.
  [page-at (-> pages-placed? real? count/c)]
  ;; The first and the last page of which something shows between two heights.
  [pages-between (-> pages-placed? real? real? (values count/c count/c))]
  ;; The zoom at which a page fits: its width, or all of it.
  [fitting-zoom (-> (cons/c real? real?) (or/c 'width 'page) real? real? real?)]
  ;; The next larger or smaller one of those that the commands go through.
  [next-zoom (-> real? (or/c 'in 'out) real?)]
  ;; After another zoom: the offset at which what was at this one, down the middle of a view so high, is there again.
  [offset-after (-> pages-placed? pages-placed? real? real? real?)]
  [tile-side count/c]
  ;; The tiles of a page of w by h pixels that show between these pixels: (list x y w h) of each, from the top.
  [tiles-between (-> count/c count/c real? real? real? real? (listof (list/c count/c count/c count/c count/c)))]))

(define units-a-point 4/3)
(define-values (gap margin) (values 12 12))
(define-values (smallest-zoom largest-zoom) (values 1/10 16))
(struct pages-placed (sizes zoom tops width height))

(define (place-pages sizes zoom)
  (define by (* zoom units-a-point))
  (define n (vector-length sizes))
  (define tops (make-vector (add1 n) margin))
  (define widest
    (for/fold ([widest 0]) ([s (in-vector sizes)] [i (in-naturals)])
      (vector-set! tops (add1 i) (+ (vector-ref tops i) (exact-round (* by (cdr s))) gap))
      (max widest (exact-round (* by (car s))))))
  (pages-placed sizes zoom tops (+ widest (* 2 margin)) (+ (vector-ref tops n) (- margin gap))))
(define (page-width p i) (max 1 (exact-round (* (pages-placed-zoom p) units-a-point (car (vector-ref (pages-placed-sizes p) i))))))
(define (page-height p i) (max 1 (exact-round (* (pages-placed-zoom p) units-a-point (cdr (vector-ref (pages-placed-sizes p) i))))))

(define (page-at p y)
  (define tops (pages-placed-tops p))
  (let loop ([low 0] [high (max 0 (- (vector-length tops) 2))])
    (cond [(= low high) low]
          [else (define middle (quotient (+ low high 1) 2))
                (if (<= (vector-ref tops middle) y) (loop middle high) (loop low (sub1 middle)))])))
(define (pages-between p from to) (values (page-at p from) (page-at p to)))

(define (held zoom) (max smallest-zoom (min largest-zoom zoom)))
(define (fitting-zoom size what w h)
  (define (by room its) (/ (max 1 (- room (* 2 margin))) (* units-a-point its)))
  (held (if (eq? what 'width) (by w (car size)) (min (by w (car size)) (by h (cdr size))))))
(define steps '(1/10 1/4 1/3 1/2 2/3 3/4 1 5/4 3/2 2 3 4 6 8 12 16))
(define (next-zoom zoom way)
  ;; one that is almost there is there
  (if (eq? way 'in)
      (or (for/first ([s (in-list steps)] #:when (> s (* zoom 1.01))) s) largest-zoom)
      (or (for/first ([s (in-list (reverse steps))] #:when (< s (* zoom 0.99))) s) smallest-zoom)))

(define (offset-after old new offset view-height)
  (define middle (+ offset (/ view-height 2)))
  (define i (page-at old middle))
  (define far (/ (- middle (vector-ref (pages-placed-tops old) i)) (page-height old i)))
  (max 0 (- (+ (vector-ref (pages-placed-tops new) i) (* far (page-height new i))) (/ view-height 2))))

(define tile-side 512)
(define (tiles-between w h left top right bottom)
  (define (from v) (* tile-side (max 0 (exact-floor (/ v tile-side)))))
  (for*/list ([_ (in-range (if (and (< left w) (< top h)) 1 0))]
              [y (in-range (from top) (min h (exact-ceiling (max 0 bottom))) tile-side)] [x (in-range (from left) (min w (exact-ceiling (max 0 right))) tile-side)])
    (list x y (min tile-side (- w x)) (min tile-side (- h y)))))
