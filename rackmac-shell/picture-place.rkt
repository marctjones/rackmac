#lang racket/base
;; Where a picture is in its pane. Pure. A zoom is how many logical pixels one of the picture's takes. The place is the point of the picture that
;; is in the middle of the pane; each of its two numbers goes by itself.
(require racket/contract/base racket/list)
(define zoom/c (and/c real? positive?))
(define length/c (>=/c 0))
(provide
 largest-zoom
 (contract-out
  [fit-zoom (->* (zoom/c zoom/c length/c length/c) (boolean?) zoom/c)]     ; picture's width and height, pane's: all of it shows, and larger than it is only if grows?
  [held-zoom (-> real? zoom/c zoom/c)]                            ; within what is allowed, given the one that fits
  [next-zoom (-> zoom/c boolean? zoom/c)]                         ; the step above, or below
  [start-of (-> real? zoom/c zoom/c length/c real?)]              ; where the picture begins in the pane: middle, extent, zoom, room
  [held-middle (-> real? zoom/c zoom/c length/c real?)]           ; the middle nearest to this one that leaves no needless gap
  ;; The middle after zooming from one to another, so that what is at a point of the pane stays there.
  [middle-about (-> real? zoom/c zoom/c zoom/c length/c real? real?)]
  [level-for (-> zoom/c exact-positive-integer? exact-nonnegative-integer?)]))   ; which of so many halvings has enough pixels

(define largest-zoom 32)
(define smallest-zoom 1/20)
(define steps '(1/20 1/10 1/4 1/3 1/2 2/3 3/4 1 5/4 3/2 2 3 4 6 8 12 16 24 32))

(define (fit-zoom wide high w h [grows? #f]) (if (or (zero? w) (zero? h)) 1 (min (if grows? largest-zoom 1) (/ w wide) (/ h high))))
(define (held-zoom z fit) (max (min smallest-zoom fit) (min largest-zoom z)))
(define near 1.001)      ; a zoom that is all but on a step is on it
(define (next-zoom z up?)
  (if up?
      (or (findf (lambda (s) (> s (* z near))) steps) (last steps))
      (or (findf (lambda (s) (< (* s near) z)) (reverse steps)) (first steps))))

(define (held-middle middle extent zoom room)
  (define half (/ room 2 zoom))
  (if (<= extent (* 2 half)) (/ extent 2) (max half (min (- extent half) middle))))
(define (start-of middle extent zoom room) (- (/ room 2) (* zoom (held-middle middle extent zoom room))))
(define (middle-about middle extent zoom new room at)
  (define point (/ (- at (start-of middle extent zoom room)) zoom))
  (held-middle (+ point (/ (- (/ room 2) at) new)) extent new room))

(define (level-for zoom count)
  (let halve ([level 0] [size 1/2]) (if (and (< (add1 level) count) (>= size zoom)) (halve (add1 level) (/ size 2)) level)))
