#lang racket/base
;; Where things on a slide are when they, or a group round them, are turned and mirrored. In points, clockwise. Pure.
(require racket/contract/base racket/list racket/math)
(define length/c (>=/c 0))
(provide
 (contract-out
  ;; Where something is: its box before it is turned, and how it is turned and mirrored.
  [struct place ([x real?] [y real?] [w real?] [h real?] [degrees real?] [flip-h? any/c] [flip-v? any/c])]
  ;; What a group does to the places in it, which are in a box of its own with this corner and size: they are scaled into its place, then mirrored and turned with it.
  [in-group (-> place? real? real? real? real? (-> place? place?))]
  ;; Where the words of a shape are, as (list x y w h) from the top left of its box, and how far they are turned round the middle of that; #f when they stand level.
  ;; Given: the shape's width and height, the room in it before anything is turned, how far that goes round with the shape, how far the words are turned with it, and
  ;; how far they are turned in it.
  [turned-room (-> length/c length/c (list/c real? real? real? real?) real? real? (or/c 0 90 180 270) (values (list/c real? real? real? real?) (or/c #f real?)))]))

(struct place (x y w h degrees flip-h? flip-v?))
(define (in-group its cx cy cw ch)
  (define-values (sx sy) (values (if (positive? cw) (/ (place-w its) cw) 1.0) (if (positive? ch) (/ (place-h its) ch) 1.0)))
  (define-values (mx my) (values (+ (place-x its) (/ (place-w its) 2)) (+ (place-y its) (/ (place-h its) 2))))
  (define a (degrees->radians (place-degrees its)))
  (lambda (p)
    (define-values (w h) (values (* sx (place-w p)) (* sy (place-h p))))
    (define dx (- (+ (place-x its) (* sx (- (place-x p) cx)) (/ w 2)) mx))
    (define dy (- (+ (place-y its) (* sy (- (place-y p) cy)) (/ h 2)) my))
    (define-values (fx fy) (values (if (place-flip-h? its) (- dx) dx) (if (place-flip-v? its) (- dy) dy)))
    (define-values (px py) (values (+ mx (- (* (cos a) fx) (* (sin a) fy))) (+ my (* (sin a) fx) (* (cos a) fy))))
    (define mirrored? (not (eq? (place-flip-h? its) (place-flip-v? its))))
    (define d (+ (place-degrees its) (if mirrored? (- (place-degrees p)) (place-degrees p))))
    (place (- px (/ w 2)) (- py (/ h 2)) w h (- d (* 360 (floor (/ d 360))))
           (not (eq? (place-flip-h? its) (place-flip-h? p))) (not (eq? (place-flip-v? its) (place-flip-v? p))))))

(define (turned-room w h room around of-shape of-words)
  (define-values (rw rh) (values (third room) (fourth room)))
  (define-values (dx dy a) (values (- (+ (first room) (/ rw 2)) (/ w 2)) (- (+ (second room) (/ rh 2)) (/ h 2)) (degrees->radians around)))
  (define-values (cx cy) (values (+ (/ w 2) (- (* (cos a) dx) (* (sin a) dy))) (+ (/ h 2) (* (sin a) dx) (* (cos a) dy))))
  (define-values (wide high) (if (memv of-words '(0 180)) (values rw rh) (values rh rw)))
  (define turn (let ([t (+ of-shape of-words)]) (- t (* 360 (floor (/ t 360))))))
  (values (list (- cx (/ wide 2)) (- cy (/ high 2)) wide high) (and (< 0.5 turn 359.5) turn)))
