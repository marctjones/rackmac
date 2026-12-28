#lang racket/base
;; The box of a shape that grows with its words, as a text box of PowerPoint's does, once they are others. PowerPoint fits it only while a person types there,
;; so the file has to have the size that the words take.
(require racket/contract/base racket/math
         "../rackmac-pptx/file.rkt" (only-in "../rackmac-pptx/main.rkt" movable-box movable-degrees paragraph-look-align presentation-frame presentation-movable) (only-in "../rackmac-pptx/objects.rkt" with-slide-box)
         "../rackmac-slides/main.rkt" (only-in "slide-paint.rkt" shape-words-extent))
(provide
 (contract-out
  ;; p, with the box of the shape at that place as its words need it, if they took another room before. The side stays that they are lined up at.
  [with-grown-box (-> presentation? presentation? string? (listof exact-nonnegative-integer?) presentation?)]))

(define (with-grown-box before p slide place)
  (define now (presentation-frame p slide place))
  (define its (and now (grows? now) (shape-words-extent now)))
  (cond
    [(not its) p]
    [else
     (define was (let ([f (presentation-frame before slide place)]) (and f (shape-words-extent f))))
     (define wraps? (hash-ref (frame-attrs now) 'wrap? #t))
     (if (or (not was) (not (= (cdr was) (cdr its))) (and (not wraps?) (not (= (car was) (car its)))) (> (cdr its) (* 1.02 (room-high now)))) (fitted p now slide place) p)]))

(define (grows? f)
  (define attrs (frame-attrs f))
  (and (eq? (vector-ref (hash-ref attrs 'fit (vector 1.0 0.0 #f)) 2) 'grows) (not (hash-ref attrs 'columns #f))))
(define (room-wide f) (list-ref (hash-ref (frame-attrs f) 'text-box) 2))
(define (room-high f) (list-ref (hash-ref (frame-attrs f) 'text-box) 3))

;; How its first paragraph is lined up.
(define (align-of f)
  (define looks (hash-ref (frame-attrs f) 'looks '()))
  (if (pair? looks) (paragraph-look-align (car looks)) 'left))

;; Of an oval and some others the words have only a part, so what they lack is less each time.
(define most-steps 6)
(define (fitted p f slide place)
  (let step ([p p] [f f] [left most-steps])
    (define its (shape-words-extent f))
    (define m (presentation-movable p slide place))
    (define more-high (- (cdr its) (room-high f)))
    (define more-wide (if (hash-ref (frame-attrs f) 'wrap? #t) 0 (- (car its) (room-wide f))))
    (cond
      [(or (not m) (zero? left) (and (< (abs more-high) 1/4) (< (abs more-wide) 1/4))) p]
      [else
       (define next (with-slide-box p slide m (grown-box (movable-box m) (movable-degrees m) (frame-attrs f) (align-of f) more-wide more-high)))
       (step next (presentation-frame next slide place) (sub1 left))])))

;; The box that is so much wider and higher as the words stand, which may be turned, in the shape or with it.
(define (grown-box b degrees attrs align more-wide more-high)
  (define turn (or (hash-ref attrs 'text-turn #f) 0))
  (define on-side? (odd? (exact-round (/ (- turn degrees) 90))))
  (define-values (w h) (if on-side? (values (+ (rect-w b) more-high) (+ (rect-h b) more-wide)) (values (+ (rect-w b) more-wide) (+ (rect-h b) more-high))))
  ;; how far its middle goes, as the words stand and then on the slide
  (define across (* more-wide (case align [(center) 0] [(right) -1/2] [else 1/2])))
  (define down (* more-high (case (hash-ref attrs 'anchor 'top) [(middle) 0] [(bottom) -1/2] [else 1/2])))
  (define-values (c s) (let ([a (degrees->radians turn)]) (values (cos a) (sin a))))
  (rect (+ (rect-x b) (/ (- (rect-w b) w) 2) (- (* c across) (* s down)))
        (+ (rect-y b) (/ (- (rect-h b) h) 2) (+ (* s across) (* c down)))
        (max 0 w) (max 0 h)))
