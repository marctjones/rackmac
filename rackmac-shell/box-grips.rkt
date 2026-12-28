#lang racket/base
;; The frame round what is chosen on a slide or in a drawing: where it is taken hold of, and its box after a drag. Pure. A box is its left, its top, its width and
;; its height, in whatever the part that asks measures in: the parts `slides` and `pictures` have these names by rackmac/slides and rackmac/pictures.
(require racket/contract/base racket/list racket/match)
(define box/c (list/c real? real? real? real?))
;; The sides that go along; none when the box moves as it is.
(define sides/c (listof (or/c 'left 'right 'top 'bottom)))
(provide
 sides/c
 (contract-out
  [frame-grips (-> box/c real? (listof (list/c sides/c real? real?)))]       ; the places to take hold of; near: closer together than this, some are left out
  [grip-under (-> box/c real? real? (>=/c 0) (or/c #f sides/c))]              ; the one at a point; reach: how near is near enough
  [box-dragged (->* (box/c sides/c real? real?) (#:ratio? any/c) box/c)]      ; by so much; ratio?: a corner keeps the box's form
  [box-around? (-> box/c real? real? real? boolean?)]))                       ; whether a point is in it, or so near

(define (frame-grips b near)
  (match-define (list x y w h) b)
  (define-values (wide? high?) (values (>= w near) (>= h near)))
  (define across (if (positive? w) '((left . 0) (#f . 1/2) (right . 1)) '((#f . 1/2))))
  (define down (if (positive? h) '((top . 0) (#f . 1/2) (bottom . 1)) '((#f . 1/2))))
  (for*/list ([a (in-list across)] [d (in-list down)]
              [sides (in-value (filter values (list (car a) (car d))))]
              #:unless (null? sides)
              ;; the ones in the middle of a side need room between the corners
              #:unless (and (not (car a)) (not wide?) (> w 0))
              #:unless (and (not (car d)) (not high?) (> h 0)))
    (list sides (+ x (* (cdr a) w)) (+ y (* (cdr d) h)))))
(define (grip-under b x y reach)
  (define (far g) (max (abs (- x (second g))) (abs (- y (third g)))))
  (define near (filter (lambda (g) (<= (far g) reach)) (frame-grips b (* 4 reach))))
  (and (pair? near) (first (argmin far near))))
(define (box-around? b px py reach)
  (match-define (list x y w h) b)
  (and (<= (- x reach) px (+ x w reach)) (<= (- y reach) py (+ y h reach))))

(define least 4)       ; that a side is made
(define (box-dragged b sides dx dy #:ratio? [ratio? #f])
  (match-define (list x y w h) b)
  (cond
    [(null? sides) (list (+ x dx) (+ y dy) w h)]
    [else
     (define (length-of before after by long)
       (cond [(memq before sides) (max least (- long by))] [(memq after sides) (max least (+ long by))] [else long]))
     (define-values (free-w free-h) (values (length-of 'left 'right dx w) (length-of 'top 'bottom dy h)))
     (define-values (new-w new-h)
       (if (and ratio? (= (length sides) 2) (positive? w) (positive? h))
           ;; as the side that was dragged further says
           (let* ([a (/ free-w w)] [c (/ free-h h)] [by (max (/ least (min w h)) (if (> (abs (- a 1)) (abs (- c 1))) a c))]) (values (* by w) (* by h)))
           (values free-w free-h)))
     (list (if (memq 'left sides) (- (+ x w) new-w) x) (if (memq 'top sides) (- (+ y h) new-h) y) new-w new-h)]))
