#lang racket/base
;; What is dragged in a drawing goes to the edges and the middles of what stands near its way. Pure. Boxes are (list left top right bottom).
(require racket/contract/base racket/list racket/match)
(define box4/c (list/c real? real? real? real?))
(define side/c (or/c 'left 'right 'top 'bottom))
(provide
 (contract-out
  ;; box: where it is dragged to; sides: those that are dragged, or none when all of it moves; reach: how near is near enough. -> how much further it goes across and down, and
  ;; the lines to show for that, each (list x1 y1 x2 y2) from the one to the other.
  [snapped (-> box4/c (listof side/c) (listof box4/c) (>=/c 0) (values real? real? (listof box4/c)))]))

(define (snapped box sides others reach)
  (match-define (list l t r b) box)
  (define (lines-of from to before after) (cond [(null? sides) (list from (/ (+ from to) 2) to)] [(memq before sides) (list from)] [(memq after sides) (list to)] [else '()]))
  ;; the nearest: (cons how-far there), or #f
  (define (nearest own from to)
    (for*/fold ([best #f]) ([o (in-list others)] [there (in-list (list (from o) (/ (+ (from o) (to o)) 2) (to o)))] [here (in-list own)])
      (define by (- there here))
      (if (and (<= (abs by) reach) (or (not best) (< (abs by) (abs (car best))))) (cons by there) best)))
  (define across (nearest (lines-of l r 'left 'right) first third))
  (define down (nearest (lines-of t b 'top 'bottom) second fourth))
  (define-values (dx dy) (values (if across (car across) 0) (if down (car down) 0)))
  (define (there? o from to at) (ormap (lambda (v) (< (abs (- v at)) 1e-6)) (list (from o) (/ (+ (from o) (to o)) 2) (to o))))
  (define (reached at from to other-from other-to by)      ; how far the line goes: past the thing and all that stand at it
    (define at-it (cons box (filter (lambda (o) (there? o from to at)) others)))
    (values (min (+ by (other-from box)) (apply min (map other-from at-it))) (max (+ by (other-to box)) (apply max (map other-to at-it)))))
  (values dx dy
          (append (if across (let-values ([(a z) (reached (cdr across) first third second fourth dy)]) (list (list (cdr across) a (cdr across) z))) '())
                  (if down (let-values ([(a z) (reached (cdr down) second fourth first third dx)]) (list (list a (cdr down) z (cdr down)))) '()))))
