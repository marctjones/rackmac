#lang racket/base
;; What was done to a picture since its file was read: cropped, turned and resized. Pure, and small: Undo keeps one for each step, and the pixels are made anew
;; from the file's (picture-made.rkt), so nothing gets worse from one change to the next.
(require racket/contract/base racket/match)
(define count/c exact-positive-integer?)
(define rect/c (list/c exact-nonnegative-integer? exact-nonnegative-integer? count/c count/c))
(provide
 (contract-out
  ;; crop: what is left of the file's picture, in its own pixels, as x, y, width and height; #f for all. turns: then so many quarter turns to the right. size:
  ;; then the width and height it is made; #f for those it has.
  [struct picture-change ([crop (or/c #f rect/c)] [turns (integer-in 0 3)] [size (or/c #f (list/c count/c count/c))])]
  [no-change picture-change?]
  ;; wide, high: of the file's picture.
  [changed-size (-> picture-change? count/c count/c (values count/c count/c))]
  [turned (-> picture-change? exact-integer? picture-change?)]
  [cropped (-> picture-change? count/c count/c rect/c picture-change?)]     ; the rectangle is one of the picture as it is now
  [resized (-> picture-change? count/c count/c count/c picture-change?)]))  ; to a width; the height follows

(struct picture-change (crop turns size) #:transparent)
(define no-change (picture-change #f 0 #f))

(define (sideways? c) (odd? (picture-change-turns c)))
;; The size without the resizing.
(define (natural-size c wide high)
  (match-define (list _ _ w h) (or (picture-change-crop c) (list 0 0 wide high)))
  (if (sideways? c) (values h w) (values w h)))
(define (changed-size c wide high)
  (if (picture-change-size c) (apply values (picture-change-size c)) (natural-size c wide high)))

(define (turned c quarters)
  (match-define (picture-change crop turns size) c)
  (picture-change crop (modulo (+ turns quarters) 4) (if (and size (odd? quarters)) (reverse size) size)))

(define (resized c wide high width)
  (define-values (w h) (natural-size c wide high))
  (define height (max 1 (rounded (/ (* width h) w))))
  (struct-copy picture-change c [size (if (and (= width w) (= height h)) #f (list width height))]))

(define (cropped c wide high rect)
  (define-values (now-wide now-high) (changed-size c wide high))
  (match-define (list from-x from-y from-w from-h) (or (picture-change-crop c) (list 0 0 wide high)))
  (match-define (list x y w h) (within rect now-wide now-high))
  (define-values (left top right bottom)
    (for/fold ([left x] [top y] [right (+ x w)] [bottom (+ y h)] [across now-wide] [down now-high] #:result (values left top right bottom))
              ([_ (in-range (picture-change-turns c))])
      (values top (- across right) bottom (- across left) down across)))      ; a quarter turn back
  (define-values (before-wide before-high) (if (sideways? c) (values now-high now-wide) (values now-wide now-high)))
  ;; from pixels of the resized picture to the file's
  (define-values (crop-x crop-w) (stretch from-x from-w (/ left before-wide) (/ right before-wide)))
  (define-values (crop-y crop-h) (stretch from-y from-h (/ top before-high) (/ bottom before-high)))
  (define crop (list crop-x crop-y crop-w crop-h))
  (define smaller (struct-copy picture-change c [crop (if (equal? crop (list 0 0 wide high)) #f crop)] [size #f]))
  (define-values (natural-w natural-h) (natural-size smaller wide high))
  (if (or (not (picture-change-size c)) (and (= natural-w w) (= natural-h h))) smaller (struct-copy picture-change smaller [size (list w h)])))

(define (rounded v) (inexact->exact (round v)))
;; The rectangle, or as much of it as the picture has: at least a pixel.
(define (within rect wide high)
  (match-define (list x y w h) rect)
  (define-values (left top) (values (min x (sub1 wide)) (min y (sub1 high))))
  (list left top (min w (- wide left)) (min h (- high top))))
;; The part of `length` pixels after `start` that lies between two shares of them, in whole pixels and at least one.
(define (stretch start length from to)
  (define first (min (sub1 length) (rounded (* length from))))
  (values (+ start first) (max 1 (- (rounded (* length to)) first))))
