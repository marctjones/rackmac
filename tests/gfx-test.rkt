#lang racket/base
;; The drawing layer (rackmac/ui/gfx.rkt; docs/TEXT-ENGINE-DESIGN.md §6): surfaces from a dc<%>, a
;; bitmap and for measuring; fills, strokes and paths land where they say; clipping and translation
;; are undone after their thunk, even on an escape; text measures the same on every surface, and
;; text-index-at inverts text-x-at.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/draw "ui-harness.rkt" "../rally/gfx.rkt")

(define font (make-font #:size 13 #:family 'swiss))
(define red (make-color 200 0 0))

(define (on-image w h draw)
  (define img (make-image w h #:opaque? #t))
  (define g (image-gfx img))
  (fill-rect! g "white" 0 0 w h)
  (draw g)
  img)

(test-case "->gfx: a surface stays itself, a dc<%> becomes one, anything else is refused"
  (define g (image-gfx (make-image 4 4)))
  (check-eq? (->gfx g) g)
  (check-true (gfx? (->gfx (new bitmap-dc% [bitmap (make-bitmap 2 2)]))))
  (check-exn exn:fail:contract? (lambda () (->gfx 42))))

(test-case "fill-rect! fills exactly its rectangle when aligned"
  (define img (on-image 20 20 (lambda (g) (gfx-set-smoothing! g 'aligned) (fill-rect! g red 5 5 10 10))))
  (check-equal? (bitmap-pixel-hex img 5 5) "#C80000")
  (check-equal? (bitmap-pixel-hex img 14 14) "#C80000")
  (check-equal? (bitmap-pixel-hex img 4 5) "#FFFFFF")
  (check-equal? (bitmap-pixel-hex img 15 15) "#FFFFFF"))

(test-case "a path fills by the winding rule, offset by (dx, dy)"
  (define p (make-path))
  (path-move-to! p 0 0) (path-line-to! p 8 0) (path-line-to! p 8 8) (path-line-to! p 0 8) (path-close! p)
  (define img (on-image 20 20 (lambda (g) (gfx-set-smoothing! g 'aligned) (fill-path! g red p 10 10))))
  (check-equal? (bitmap-pixel-hex img 12 12) "#C80000")
  (check-equal? (bitmap-pixel-hex img 5 5) "#FFFFFF"))

(test-case "clipping and translation hold inside the thunk and are undone after it, even on an escape"
  (define img
    (on-image 30 30
              (lambda (g)
                (gfx-set-smoothing! g 'aligned)
                (call-with-clip g 0 0 10 10 (lambda () (fill-rect! g red 0 0 30 30)))
                (fill-rect! g "blue" 20 20 5 5)
                (call-with-translation g 10 0 (lambda () (fill-rect! g "green" 0 20 5 5)))
                (let/ec k (call-with-translation g 100 100 (lambda () (k #f))))
                (let/ec k (call-with-clip g 0 0 1 1 (lambda () (k #f))))
                (fill-rect! g "black" 0 25 5 5))))
  (check-equal? (bitmap-pixel-hex img 5 5) "#C80000" "inside the clip")
  (check-equal? (bitmap-pixel-hex img 15 5) "#FFFFFF" "outside the clip")
  (check-equal? (bitmap-pixel-hex img 22 22) "#0000FF" "the clip was lifted")
  (check-equal? (bitmap-pixel-hex img 12 22) "#00FF00" "translated by 10")
  (check-equal? (bitmap-pixel-hex img 2 27) "#000000" "the origin and clip came back after an escape"))

(test-case "text measures the same on the measuring surface and on an image at 2x"
  (define s "The quick brown fox, ﬁne and kerned: AVATAR")
  (define-values (w1 h1 d1 a1) (text-extent (measure-gfx) s font))
  (define-values (w2 h2 d2 a2) (text-extent (image-gfx (make-image 10 10 #:scale 2.0)) s font))
  (check-= w1 w2 0.001)
  (check-= h1 h2 0.001)
  (check-equal? (gfx-backing-scale (image-gfx (make-image 10 10 #:scale 2.0))) 2.0))

(test-case "text-index-at inverts text-x-at at every boundary, and rounds to the nearest"
  (define g (measure-gfx))
  (define s "Engagement letter — draft 3")
  (for ([i (in-range (add1 (string-length s)))])
    (check-equal? (text-index-at g s font (text-x-at g s font i)) i))
  (check-equal? (text-index-at g s font -5) 0)
  (check-equal? (text-index-at g s font 1e6) (string-length s))
  (define x1 (text-x-at g s font 1)) (define x2 (text-x-at g s font 2))
  (check-equal? (text-index-at g s font (+ x1 (* 0.4 (- x2 x1)))) 1)
  (check-equal? (text-index-at g s font (+ x1 (* 0.6 (- x2 x1)))) 2))

(test-case "draw-text! puts ink inside its extent in the color it names"
  (define-values (w h d a) (text-extent (measure-gfx) "MMMM" font))
  (define img (on-image 80 30 (lambda (g) (draw-text! g "MMMM" 2 2 font red))))
  (check-not-false (hash-ref (bitmap-colors img) "#C80000" #f) "solid ink in the named color")
  (check-equal? (bitmap-pixel-hex img (+ 2 w 4) 10) "#FFFFFF" "nothing past the extent"))

(test-case "draw-image! draws an image whole, or only a part of it at the point given"
  (define src (on-image 10 10 (lambda (g) (gfx-set-smoothing! g 'aligned) (fill-rect! g red 0 5 10 5))))
  (define whole (on-image 20 20 (lambda (g) (draw-image! g src 2 2))))
  (check-equal? (bitmap-pixel-hex whole 2 2) "#FFFFFF")
  (check-equal? (bitmap-pixel-hex whole 2 7) "#C80000")
  ;; the lower half only (the red), drawn with its top left at (0, 0)
  (define part (on-image 20 20 (lambda (g) (draw-image! g src 0 0 #:part (list 0 5 10 5)))))
  (check-equal? (bitmap-pixel-hex part 0 0) "#C80000")
  (check-equal? (bitmap-pixel-hex part 9 4) "#C80000")
  (check-equal? (bitmap-pixel-hex part 0 5) "#FFFFFF")
  (check-equal? (bitmap-pixel-hex part 10 0) "#FFFFFF"))
