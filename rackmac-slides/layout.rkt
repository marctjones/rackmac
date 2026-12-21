#lang racket/base
;; Where a slide's frames go (rackmac#740): a frame with a box keeps it; the layout places the others.
;; Pure arithmetic in points, so the viewer, the sorter's thumbnails, present mode and PDF export all
;; put a frame in the same place.
;;
;; Title frames go in the title band; body frames share the area under it (side by side in
;; two-content, one under another otherwise). A slide with no title frame gets no band.
(require racket/list racket/match racket/contract/base "model.rkt")

(provide
 (contract-out
  [slide-margin (-> deck? real?)]
  [place-frames (-> deck? slide? (listof (cons/c frame? rect?)))]))

(define (slide-margin d) (* 0.06 (deck-width d)))

(define (place-frames d s)
  (define w (deck-width d))
  (define h (deck-height d))
  (define m (slide-margin d))
  (define inner-w (- w (* 2 m)))
  (define frames (slide-frames s))
  (define (of kind) (filter (lambda (f) (and (eq? (frame-kind f) kind) (not (frame-box f)))) frames))
  (define titles (of 'title))
  (define subtitles (of 'subtitle))
  (define bodies (append (of 'body) (of 'image)))
  (define placed (make-hasheq))
  (define (put! f r) (hash-set! placed f r))
  (match (slide-layout s)
    [(or 'title 'section)
     ;; centred: the title just above the middle, the subtitle and any body under it
     (define th (* 0.22 h))
     (for ([f (in-list titles)]) (put! f (rect m (- (* 0.5 h) th) inner-w th)))
     (define below (append subtitles bodies))
     (define each (if (null? below) 0 (/ (- (* 0.45 h) m) (length below))))
     (for ([f (in-list below)] [i (in-naturals)])
       (put! f (rect m (+ (* 0.5 h) (* i each)) inner-w each)))]
    [layout
     (define band (if (null? titles) 0 (* 0.2 h)))
     (for ([f (in-list titles)]) (put! f (rect m m inner-w (- band (* 0.25 m)))))
     (define top (+ m band))
     (define avail-h (- h top m))
     (define all-bodies (append subtitles bodies))
     (cond
       [(and (eq? layout 'two-content) (>= (length all-bodies) 2))
        (define gap m)
        (define n (length all-bodies))
        (define col-w (/ (- inner-w (* gap (sub1 n))) n))
        (for ([f (in-list all-bodies)] [i (in-naturals)])
          (put! f (rect (+ m (* i (+ col-w gap))) top col-w avail-h)))]
       [else
        (define n (max 1 (length all-bodies)))
        (define each (/ avail-h n))
        (for ([f (in-list all-bodies)] [i (in-naturals)])
          (put! f (rect m (+ top (* i each)) inner-w each)))])])
  (for/list ([f (in-list frames)] #:when (or (frame-box f) (hash-ref placed f #f)))
    (cons f (or (frame-box f) (hash-ref placed f)))))

(module+ test
  (require rackunit "../rackmac-flow/main.rkt")
  (define (tf id kind) (frame id kind #f empty-flow-doc (hasheq)))
  (define d (make-deck '()))
  (define two (slide 1 'two-content (list (tf 1 'title) (tf 2 'body) (tf 3 'body)) empty-flow-doc (hasheq)))
  (define placed (place-frames d two))
  (check-equal? (length placed) 3)
  (define r2 (cdr (second placed))) (define r3 (cdr (third placed)))
  (check-true (< (+ (rect-x r2) (rect-w r2)) (rect-x r3)) "columns side by side, not overlapping")
  (for ([p (in-list placed)])
    (define r (cdr p))
    (check-true (and (>= (rect-x r) 0) (<= (+ (rect-x r) (rect-w r)) (deck-width d))
                     (>= (rect-y r) 0) (<= (+ (rect-y r) (rect-h r)) (deck-height d)))
                "inside the page"))
  (define fixed (frame 9 'body (rect 1 2 3 4) empty-flow-doc (hasheq)))
  (check-equal? (cdr (car (place-frames d (slide 2 'blank (list fixed) empty-flow-doc (hasheq))))) (rect 1 2 3 4)))
