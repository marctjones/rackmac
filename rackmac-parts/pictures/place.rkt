#lang rackmac/part
;; Where a picture is in its pane. Pure. A zoom is how many logical pixels one of the picture's takes. The place is the point of the picture that
;; is in the middle of the pane; each of its two numbers goes by itself. extent: how long the picture is that way, room: how long the pane is.
(require racket/list)
(provide largest-zoom fit-zoom held-zoom next-zoom start-of held-middle middle-about)

(define largest-zoom 32)
(define smallest-zoom 1/20)
(define steps '(1/20 1/10 1/4 1/3 1/2 2/3 3/4 1 5/4 3/2 2 3 4 6 8 12 16 24 32))

;; Of the picture's width and height and the pane's: the zoom at which all of it shows, and larger than it is only if grows?.
(define (fit-zoom wide high w h [grows? #f]) (if (or (zero? w) (zero? h)) 1 (min (if grows? largest-zoom 1) (/ w wide) (/ h high))))
;; Within what is allowed, given the one that fits.
(define (held-zoom z fit) (max (min smallest-zoom fit) (min largest-zoom z)))
(define near 1.001)      ; a zoom that is all but on a step is on it
;; The step above, or below.
(define (next-zoom z up?)
  (if up?
      (or (findf (lambda (s) (> s (* z near))) steps) (last steps))
      (or (findf (lambda (s) (< (* s near) z)) (reverse steps)) (first steps))))

;; The middle nearest to this one that leaves no needless gap.
(define (held-middle middle extent zoom room)
  (define half (/ room 2 zoom))
  (if (<= extent (* 2 half)) (/ extent 2) (max half (min (- extent half) middle))))
;; Where the picture begins in the pane.
(define (start-of middle extent zoom room) (- (/ room 2) (* zoom (held-middle middle extent zoom room))))
;; The middle after zooming from one to another, so that what is at a point of the pane stays there.
(define (middle-about middle extent zoom new room at)
  (define point (/ (- at (start-of middle extent zoom room)) zoom))
  (held-middle (+ point (/ (- (/ room 2) at) new)) extent new room))
