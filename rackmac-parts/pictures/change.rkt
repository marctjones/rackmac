#lang rackmac/part
;; Turning, cropping and resizing a picture: from one picture-change (rackmac/pictures) to the next. Pure. c: what was done to it before; wide, high: of the file's picture.
(require racket/match rackmac/pictures)
(provide changed-size turned cropped resized)

(define (with-size c size) (picture-change (picture-change-crop c) (picture-change-turns c) size))
(define (sideways? c) (odd? (picture-change-turns c)))
;; The size without the resizing.
(define (natural-size c wide high)
  (match-define (list _ _ w h) (or (picture-change-crop c) (list 0 0 wide high)))
  (if (sideways? c) (values h w) (values w h)))
(define (changed-size c wide high)
  (if (picture-change-size c) (apply values (picture-change-size c)) (natural-size c wide high)))

(define (turned c quarters)
  (define-values (crop turns size) (values (picture-change-crop c) (picture-change-turns c) (picture-change-size c)))
  (picture-change crop (modulo (+ turns quarters) 4) (if (and size (odd? quarters)) (reverse size) size)))

;; To a width; the height follows.
(define (resized c wide high width)
  (define-values (w h) (natural-size c wide high))
  (define height (max 1 (rounded (/ (* width h) w))))
  (with-size c (if (and (= width w) (= height h)) #f (list width height))))

;; The rectangle is one of the picture as it is now.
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
  (define smaller (picture-change (if (equal? crop (list 0 0 wide high)) #f crop) (picture-change-turns c) #f))
  (define-values (natural-w natural-h) (natural-size smaller wide high))
  (if (or (not (picture-change-size c)) (and (= natural-w w) (= natural-h h))) smaller (with-size smaller (list w h))))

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
