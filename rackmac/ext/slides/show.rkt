#lang racket/base
;; Where a slide show is (rackmac#740): the deck, the slide and its build step, as an immutable value
;; that the viewer, present mode and the presenter view all read from one signal. Moving through
;; the show and placing things on screen are pure functions of it, so they are tested without a
;; window.
;;
;;   next   the next build step, else the next slide's first      prev  the reverse: a slide's last step
;;   goto   a slide by index, at its first step (the sorter)       first / last
;;   with-deck   the deck again after an edit: the same slide (by id) where it still is
(require racket/contract/base racket/list racket/math
         "../../../rackmac-flow/main.rkt"
         "../../../rackmac-slides/main.rkt")

(provide
 (struct-out show)
 (contract-out
  [make-show (->* (deck?) ((listof flow-loss?)) show?)]
  [show-slide (-> show? (or/c #f slide?))]
  [show-count (-> show? exact-nonnegative-integer?)]
  [show-next (-> show? show?)]
  [show-prev (-> show? show?)]
  [show-goto (-> show? exact-integer? show?)]
  [show-first (-> show? show?)]
  [show-last (-> show? show?)]
  [show-with-deck (->* (show? deck?) ((listof flow-loss?)) show?)]
  [show-next-slide (-> show? (or/c #f slide?))]
  [fit-scale (-> deck? real? real? real?)]
  [fit-rect (-> deck? real? real? real? real? (values real? real? real?))]
  [sorter-width real?]
  [sorter-rects (-> deck? real? (listof (list/c real? real? real? real?)))]
  [sorter-hit (-> deck? real? real? real? (or/c #f exact-nonnegative-integer?))]))

;; deck: what is shown. losses: what the deck cannot show of its source. index: the slide, or 0 for an
;; empty deck. step: its build step.
(struct show (deck losses index step) #:transparent)

(define (make-show d [losses '()]) (show d losses 0 0))
(define (show-count s) (length (deck-slides (show-deck s))))
(define (show-slide s)
  (define ss (deck-slides (show-deck s)))
  (and (< (show-index s) (length ss)) (list-ref ss (show-index s))))
(define (show-next-slide s)
  (define ss (deck-slides (show-deck s)))
  (and (< (add1 (show-index s)) (length ss)) (list-ref ss (add1 (show-index s)))))

(define (steps-at s i) (slide-steps (list-ref (deck-slides (show-deck s)) i)))

(define (show-next s)
  (define cur (show-slide s))
  (cond
    [(not cur) s]
    [(< (show-step s) (slide-steps cur)) (struct-copy show s [step (add1 (show-step s))])]
    [(< (add1 (show-index s)) (show-count s)) (struct-copy show s [index (add1 (show-index s))] [step 0])]
    [else s]))

(define (show-prev s)
  (cond
    [(> (show-step s) 0) (struct-copy show s [step (sub1 (show-step s))])]
    [(> (show-index s) 0)
     (define i (sub1 (show-index s)))
     (struct-copy show s [index i] [step (steps-at s i)])]
    [else s]))

(define (show-goto s i)
  (define n (show-count s))
  (if (zero? n) s (struct-copy show s [index (max 0 (min (sub1 n) i))] [step 0])))
(define (show-first s) (show-goto s 0))
(define (show-last s)
  (define n (show-count s))
  (if (zero? n) s (struct-copy show s [index (sub1 n)] [step (steps-at s (sub1 n))])))

;; After an edit: the slide that was shown, found by its id, else the same index (clamped); the step
;; is kept when the slide still has it.
(define (show-with-deck s d [losses (show-losses s)])
  (define cur (show-slide s))
  (define ss (deck-slides d))
  (define i (or (and cur (deck-slide-index d (slide-id cur)))
                (max 0 (min (show-index s) (sub1 (length ss))))))
  (define step (if (< i (length ss)) (min (show-step s) (slide-steps (list-ref ss i))) 0))
  (show d losses i step))

;; ---- placing slides on screen -------------------------------------------------------------------

;; The scale at which the deck's page fits in w x h.
(define (fit-scale d w h) (max 0.01 (min (/ w (deck-width d)) (/ h (deck-height d)))))

;; The page fitted and centred in the rectangle x y w h: its left, top and scale.
(define (fit-rect d x y w h)
  (define k (fit-scale d w h))
  (values (+ x (/ (- w (* k (deck-width d))) 2)) (+ y (/ (- h (* k (deck-height d))) 2)) k))

;; The sorter: a column of thumbnails down the window's left side.
(define sorter-width 200)
(define thumb-pad 12)
(define (thumb-scale d) (/ (- sorter-width (* 2 thumb-pad)) (deck-width d)))
(define (thumb-height d) (* (thumb-scale d) (deck-height d)))

;; Each thumbnail's x y w h, scrolled up by scroll.
(define (sorter-rects d scroll)
  (define th (thumb-height d))
  (for/list ([i (in-range (length (deck-slides d)))])
    (list thumb-pad (- (+ thumb-pad (* i (+ th thumb-pad))) scroll) (- sorter-width (* 2 thumb-pad)) th)))

;; Which thumbnail is at x y, or #f.
(define (sorter-hit d scroll x y)
  (for/first ([r (in-list (sorter-rects d scroll))] [i (in-naturals)]
              #:when (and (<= (car r) x (+ (car r) (caddr r))) (<= (cadr r) y (+ (cadr r) (cadddr r)))))
    i))

(module+ test
  (require rackunit)
  (define (p id s #:step [step #f]) (para id (if step (hasheq 'step step) (hasheq)) 'body (list (run s no-marks))))
  (define (sl id . steps)
    (slide id 'content (list (frame 1 'body #f (make-flow-doc (for/list ([k steps] [i (in-naturals 1)]) (p i "x" #:step k))) (hasheq)))
           empty-flow-doc (hasheq)))
  (define d (make-deck (list (sl 1 0 1 2) (sl 2 0) (sl 3 0 1))))
  (define s (make-show d))
  (define (at s) (list (show-index s) (show-step s)))
  ;; forward through every build, then back
  (define fwd (for/fold ([acc (list s)]) ([_ (in-range 6)]) (cons (show-next (car acc)) acc)))
  (check-equal? (map at (reverse fwd)) '((0 0) (0 1) (0 2) (1 0) (2 0) (2 1) (2 1)))
  (check-equal? (at (show-prev (show-goto s 1))) '(0 2))
  (check-equal? (at (show-prev s)) '(0 0))
  (check-equal? (at (show-last s)) '(2 1))
  (check-equal? (at (show-goto s 99)) '(2 0))
  ;; after a reorder the same slide stays shown
  (define moved (make-deck (list (sl 2 0) (sl 3 0 1) (sl 1 0 1 2))))
  (check-equal? (at (show-with-deck (struct-copy show s [step 2]) moved)) '(2 2))
  ;; after the shown slide is deleted, the index is kept, clamped
  (check-equal? (at (show-with-deck (show-goto s 2) (make-deck (list (sl 1 0))))) '(0 0))
  (check-equal? (slide-id (show-next-slide s)) 2)
  ;; geometry
  (define-values (x y k) (fit-rect d 0 0 1920 1200))
  (check-true (andmap = (list x y k) (list 0 60 2)))
  (check-equal? (sorter-hit d 0 50 50) 0)
  (check-equal? (sorter-hit d 0 5 5) #f)
  (define r1 (cadr (sorter-rects d 0)))
  (check-equal? (sorter-hit d 0 (+ (car r1) 1) (+ (cadr r1) 1)) 1))
