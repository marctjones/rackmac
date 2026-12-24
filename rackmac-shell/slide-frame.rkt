#lang racket/base
;; The frame round what is chosen on a slide: where it is taken hold of, and its box after a drag. Pure; all lengths are points of the slide.
(require racket/contract/base racket/list (only-in "../rackmac-slides/main.rkt" rect rect-h rect-w rect-x rect-y rect?))
;; The sides that go along; none when the box moves as it is.
(define sides/c (listof (or/c 'left 'right 'top 'bottom)))
(provide
 sides/c
 (contract-out
  [frame-grips (-> rect? real? (listof (list/c sides/c real? real?)))]       ; the places to take hold of; near: closer together than this, some are left out
  [grip-under (-> rect? real? real? (>=/c 0) (or/c #f sides/c))]              ; the one at a point; reach: how near is near enough
  [box-dragged (->* (rect? sides/c real? real?) (#:ratio? any/c) rect?)]      ; by so much; ratio?: a corner keeps the box's form
  [box-around? (-> rect? real? real? real? boolean?)]))                       ; whether a point is in it, or so near

(define (frame-grips b near)
  (define-values (wide? high?) (values (>= (rect-w b) near) (>= (rect-h b) near)))
  (define across (if (positive? (rect-w b)) '((left . 0) (#f . 1/2) (right . 1)) '((#f . 1/2))))
  (define down (if (positive? (rect-h b)) '((top . 0) (#f . 1/2) (bottom . 1)) '((#f . 1/2))))
  (for*/list ([a (in-list across)] [d (in-list down)]
              [sides (in-value (filter values (list (car a) (car d))))]
              #:unless (null? sides)
              ;; the ones in the middle of a side need room between the corners
              #:unless (and (not (car a)) (not wide?) (> (rect-w b) 0))
              #:unless (and (not (car d)) (not high?) (> (rect-h b) 0)))
    (list sides (+ (rect-x b) (* (cdr a) (rect-w b))) (+ (rect-y b) (* (cdr d) (rect-h b))))))
(define (grip-under b x y reach)
  (define (far g) (max (abs (- x (second g))) (abs (- y (third g)))))
  (define near (filter (lambda (g) (<= (far g) reach)) (frame-grips b (* 4 reach))))
  (and (pair? near) (first (argmin far near))))
(define (box-around? b x y reach)
  (and (<= (- (rect-x b) reach) x (+ (rect-x b) (rect-w b) reach)) (<= (- (rect-y b) reach) y (+ (rect-y b) (rect-h b) reach))))

(define least 4)       ; that a side is made
(define (box-dragged b sides dx dy #:ratio? [ratio? #f])
  (define-values (x y w h) (values (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
  (cond
    [(null? sides) (rect (+ x dx) (+ y dy) w h)]
    [else
     (define (length-of before after by long)
       (cond [(memq before sides) (max least (- long by))] [(memq after sides) (max least (+ long by))] [else long]))
     (define-values (free-w free-h) (values (length-of 'left 'right dx w) (length-of 'top 'bottom dy h)))
     (define-values (new-w new-h)
       (if (and ratio? (= (length sides) 2) (positive? w) (positive? h))
           ;; as the side that was dragged further says
           (let* ([a (/ free-w w)] [c (/ free-h h)] [by (max (/ least (min w h)) (if (> (abs (- a 1)) (abs (- c 1))) a c))]) (values (* by w) (* by h)))
           (values free-w free-h)))
     (rect (if (memq 'left sides) (- (+ x w) new-w) x) (if (memq 'top sides) (- (+ y h) new-h) y) new-w new-h)]))
