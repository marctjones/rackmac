#lang racket/base
;; Outlines on a slide: lists of steps, (move x y), (line x y), (curve x1 y1 x2 y2 x y) and (close). A line round a shape becomes an outline of its
;; own, to be filled with the nonzero rule, so that whatever draws needs to know only how to fill. Pure.
(require racket/contract/base racket/list racket/math)
(define point/c (cons/c real? real?))
(provide
 (contract-out
  ;; Its parts as corners, curves too: (cons closed? points). A curve becomes so many pieces, or as many as its length needs to look round.
  [flatten-steps (->* (list?) (exact-positive-integer?) (listof (cons/c boolean? (listof point/c))))]
  ;; The line along an outline. dashes: lengths in widths of the line, drawn and left out in turn, or '() for all of it. head?, tail?: an arrow
  ;; at the start of its first part, and at the end of its last one.
  [line-steps (->* (list? (>/c 0)) (#:dashes (listof (>/c 0)) #:head? any/c #:tail? any/c) list?)]))

(define (flatten-steps steps [asked #f])
  (define (done points closed? out) (if (or (null? points) (null? (cdr points))) out (cons (cons closed? (reverse points)) out)))
  (define-values (points out)
    (for/fold ([points '()] [out '()]) ([s (in-list steps)])
      (case (car s)
        [(move) (values (list (cons (second s) (third s))) (done points #f out))]
        [(line) (values (cons (cons (second s) (third s)) points) out)]
        [(curve)
         (define-values (x0 y0) (values (car (car points)) (cdr (car points))))
         (define-values (x1 y1 x2 y2 x y) (apply values (cdr s)))
         (define long (+ (distance (cons x0 y0) (cons x1 y1)) (distance (cons x1 y1) (cons x2 y2)) (distance (cons x2 y2) (cons x y))))
         (define pieces (or asked (max 12 (min 96 (exact-ceiling (* 2 (sqrt long)))))))
         (values (for/fold ([points points]) ([i (in-range 1 (add1 pieces))])
                   (define t (/ i pieces))
                   (define u (- 1 t))
                   (define-values (a b c d) (values (* u u u) (* 3 u u t) (* 3 u t t) (* t t t)))
                   (cons (cons (+ (* a x0) (* b x1) (* c x2) (* d x)) (+ (* a y0) (* b y1) (* c y2) (* d y))) points))
                 out)]
        [else (values '() (done points #t out))])))
  (reverse (done points #f out)))

(define (distance a b) (sqrt (+ (sqr (- (car b) (car a))) (sqr (- (cdr b) (cdr a))))))
(define (between a b part) (cons (+ (car a) (* part (- (car b) (car a)))) (+ (cdr a) (* part (- (cdr b) (cdr a))))))

(define (line-steps steps width #:dashes [dashes '()] #:head? [head? #f] #:tail? [tail? #f])
  (define parts (for*/list ([p (in-list (flatten-steps steps))] [points (in-value (apart (cdr p)))] #:when (pair? (cdr points))) (cons (car p) points)))
  (define half (/ width 2))
  (define arrow (* width (if (< width 2) 5 3)))     ; how long one is
  (define (tip points)                              ; at the end of these: its outline, and the points up to it
    (define-values (end before) (values (last points) (list-ref points (- (length points) 2))))
    (define far (distance before end))
    (define-values (ux uy) (values (/ (- (car end) (car before)) far) (/ (- (cdr end) (cdr before)) far)))
    (define-values (bx by) (values (- (car end) (* arrow ux)) (- (cdr end) (* arrow uy))))
    (define-values (nx ny) (values (* arrow 1/2 (- uy)) (* arrow 1/2 ux)))
    (values (list (list 'move (car end) (cdr end)) (list 'line (+ bx nx) (+ by ny)) (list 'line (- bx nx) (- by ny)) '(close))
            (append (drop-right points 1) (list (if (> far arrow) (cons (+ bx (* ux half)) (+ by (* uy half))) (between before end 1/2))))))
  (cond
    [(null? parts) '()]
    [else
     (define-values (tail-tip with-tail)
       (if (and tail? (not (car (last parts)))) (let-values ([(t points) (tip (cdr (last parts)))]) (values t (append (drop-right parts 1) (list (cons #f points))))) (values '() parts)))
     (define-values (head-tip both)
       (if (and head? (not (car (first with-tail))))
           (let-values ([(t points) (tip (reverse (cdr (first with-tail))))]) (values t (cons (cons #f (reverse points)) (rest with-tail))))
           (values '() with-tail)))
     (append (append* (for/list ([p (in-list both)])
                        (define points (if (car p) (append (cdr p) (list (cadr p))) (cdr p)))
                        (if (null? dashes)
                            (along points half (car p))
                            (append* (for/list ([d (in-list (dashed points (map (lambda (d) (* d width)) dashes)))]) (along d half #f))))))
             head-tip tail-tip)]))

;; Without a point that is where the one before it is.
(define (apart points)
  (reverse (for/fold ([out (list (car points))]) ([p (in-list (cdr points))]) (if (< (distance (car out) p) 1e-6) out (cons p out)))))

;; A box along each piece, and where two meet, the corner. All of them go round the same way, so that they add up and never cancel.
(define (along points half closed?)
  (define segments (for/list ([a (in-list points)] [b (in-list (cdr points))] #:unless (< (distance a b) 1e-6)) (cons a b)))
  (define (normal s)
    (define far (distance (car s) (cdr s)))
    (cons (* half (/ (- (cddr s) (cdar s)) far)) (* half (/ (- (cadr s) (caar s)) far) -1)))
  (define boxes
    (for/list ([s (in-list segments)])
      (define-values (a b n) (values (car s) (cdr s) (normal s)))
      (define-values (nx ny) (values (car n) (cdr n)))
      (list (list 'move (+ (car a) nx) (+ (cdr a) ny)) (list 'line (+ (car b) nx) (+ (cdr b) ny))
            (list 'line (- (car b) nx) (- (cdr b) ny)) (list 'line (- (car a) nx) (- (cdr a) ny)) '(close))))
  (define corners
    (if (or (null? segments) (null? (cdr segments)))
        '()
        (for/list ([s (in-list segments)] [next (in-list (append (cdr segments) (if closed? (list (car segments)) '())))]) (corner (cdr s) (normal s) (normal next) half))))
  (append* (append boxes corners)))

;; Mitred, or cut off where it would be too long.
(define (corner at n m half)
  (define turn (- (* (car n) (cdr m)) (* (cdr n) (car m))))
  (define sum (cons (+ (car n) (car m)) (+ (cdr n) (cdr m))))
  (define size2 (+ (sqr (car sum)) (sqr (cdr sum))))
  (cond
    [(< (abs turn) (* 1e-6 half half)) '()]
    [else
     (define side (if (positive? turn) 1 -1))       ; the corner is on the outer side of the bend
     (define (at-side v k) (list (+ (car at) (* side k (car v))) (+ (cdr at) (* side k (cdr v)))))
     (define middle (let ([k (/ (* 2 half half) size2)]) (and (< k 2) (at-side sum k))))
     (define points (append (list (list (car at) (cdr at)) (at-side n 1)) (if middle (list middle) '()) (list (at-side m 1))))
     (define ordered (if (positive? side) points (reverse points)))
     (append (list (cons 'move (car ordered))) (for/list ([p (in-list (cdr ordered))]) (cons 'line p)) '((close)))]))

(define most-dashes 4000)
;; The pieces that are drawn, each a list of points.
(define (dashed points lengths)
  (define all (list->vector lengths))
  (define n (vector-length all))
  (let walk ([at (car points)] [rest (cdr points)] [i 0] [left (vector-ref all 0)] [now (list (car points))] [out '()])
    (define (with now) (if (and (even? i) (pair? (cdr now))) (cons (reverse now) out) out))
    (cond
      [(or (null? rest) (> i most-dashes)) (reverse (with now))]
      [else
       (define far (distance at (car rest)))
       (cond
         [(<= far left) (walk (car rest) (cdr rest) i (- left far) (cons (car rest) now) out)]
         [else
          (define p (between at (car rest) (/ left far)))
          (define next (add1 i))
          (walk p rest next (vector-ref all (modulo next n)) (list p) (with (cons p now)))])])))
