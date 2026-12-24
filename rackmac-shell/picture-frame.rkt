#lang racket/base
;; The frame round what a crop keeps: where it is taken hold of, and where it is after a drag. Pure. A frame is x, y, width and height in whole pixels of
;; the picture.
(require racket/contract/base racket/match)
(define count/c exact-positive-integer?)
(define frame/c (list/c exact-nonnegative-integer? exact-nonnegative-integer? count/c count/c))
;; all: the frame moves as it is; else the sides that move.
(define grip/c (or/c 'all (non-empty-listof (or/c 'left 'right 'top 'bottom))))
(provide
 frame/c
 (contract-out
  [grip-at (-> frame/c real? real? (>=/c 0) (or/c #f grip/c))]         ; at a point of the picture; reach: how near a side is near enough
  [frame-dragged (-> frame/c grip/c real? real? count/c count/c frame/c)]))   ; by so much; the picture's width and height

(define (grip-at frame px py reach)
  (match-define (list x y w h) frame)
  (define (near a b before after)      ; the nearer of two sides, when one is near
    (define-values (to-a to-b) (values (abs a) (abs b)))
    (cond [(> (min to-a to-b) reach) '()] [(<= to-b to-a) (list after)] [else (list before)]))
  (define (between? v from length) (<= (- from reach) v (+ from length reach)))
  (and (between? px x w) (between? py y h)
       (let ([sides (append (near (- px x) (- px x w) 'left 'right) (near (- py y) (- py y h) 'top 'bottom))])
         (if (null? sides) 'all sides))))

(define (frame-dragged frame grip dx dy wide high)
  (match-define (list x y w h) frame)
  (define (sided before after start length by extent)      ; -> start and length
    (define end (+ start length))
    (cond [(eq? grip 'all) (values (held (+ start by) 0 (- extent length)) length)]
          [(memq before grip) (let ([to (held (+ start by) 0 (sub1 end))]) (values to (- end to)))]
          [(memq after grip) (values start (- (held (+ end by) (add1 start) extent) start))]
          [else (values start length)]))
  (define-values (new-x new-w) (sided 'left 'right x w dx wide))
  (define-values (new-y new-h) (sided 'top 'bottom y h dy high))
  (list new-x new-y new-w new-h))
(define (held v least most) (inexact->exact (round (max least (min most v)))))
