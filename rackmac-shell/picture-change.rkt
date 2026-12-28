#lang racket/base
;; What was done to a picture since its file was read: cropped, turned and resized. How one leads to the next is the pictures part's.
;; Pure, and small: Undo keeps one for each step, and the pixels are made anew
;; from the file's (picture-made.rkt), so nothing gets worse from one change to the next.
(require racket/contract/base)
(define count/c exact-positive-integer?)
(define rect/c (list/c exact-nonnegative-integer? exact-nonnegative-integer? count/c count/c))
(provide
 (contract-out
  ;; crop: what is left of the file's picture, in its own pixels, as x, y, width and height; #f for all. turns: then so many quarter turns to the right. size:
  ;; then the width and height it is made; #f for those it has.
  [struct picture-change ([crop (or/c #f rect/c)] [turns (integer-in 0 3)] [size (or/c #f (list/c count/c count/c))])]
  [no-change picture-change?]))

(struct picture-change (crop turns size) #:transparent)
(define no-change (picture-change #f 0 #f))
