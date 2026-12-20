#lang racket/base
;; Highlight-all for the find bar (RM-109, E6.M1.S1): every match gets a
;; background wash while the query is non-empty; the active match (the buffer's current
;; selection) gets a stronger one; both clear when told to, and painting is never an edit.
;; find-bar-test itself lives in window-test.rkt (the real find bar, wired to a hidden window);
;; this file covers find-highlight.rkt directly: its state and its pure drawing.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base
         "../rackmac/ext/find/find-highlight.rkt" "../rackmac/ui/tokens.rkt"
         "ui-harness.rkt")

;; ---- state: set / get / clear -----------------------------------------------------------

;; A stand-in for an engine document: what find-highlight.rkt needs of one (text-engine/document.rkt).
(define marked%
  (class object%
    (define marks '())
    (define/public (set-kind-marks! k rs) (when (eq? k 'match) (set! marks rs)))
    (define/public (kind-mark-ranges k) (if (eq? k 'match) marks '()))
    (super-new)))

(test-case "a fresh object has no highlights; one with no marks takes none"
  (define b (new marked%))
  (check-equal? (find-highlight-ranges b) '())
  (set-find-highlights! (new object%) (list (cons 0 3)))
  (check-equal? (find-highlight-ranges (new object%)) '())
  (check-equal? (find-highlight-ranges b) '()))

(test-case "set-find-highlights! replaces the ranges; clear-find-highlights! empties them"
  (define b (new marked%))
  (set-find-highlights! b (list (cons 0 3) (cons 4 7)))
  (check-equal? (find-highlight-ranges b) (list (cons 0 3) (cons 4 7)))
  (set-find-highlights! b (list (cons 10 12)))
  (check-equal? (find-highlight-ranges b) (list (cons 10 12)) "a later call replaces, not appends")
  (clear-find-highlights! b)
  (check-equal? (find-highlight-ranges b) '()))

(test-case "highlights are tracked per object; clearing one leaves another alone"
  (define a (new marked%)) (define b (new marked%))
  (set-find-highlights! a (list (cons 0 1)))
  (set-find-highlights! b (list (cons 2 3)))
  (clear-find-highlights! a)
  (check-equal? (find-highlight-ranges a) '())
  (check-equal? (find-highlight-ranges b) (list (cons 2 3))))

;; ---- pure drawing: paint-match-wash! ------------------------------------------------------

(test-case "paint-match-wash! is a pure drawing on any dc: fills exactly its rectangles"
  (define bm (render-bitmap 40 20 (lambda (dc) (paint-match-wash! dc (list (list 2 2 10 10)) (token 'match)))
                            #:background (token 'surface)))
  (check-equal? (bitmap-pixel-hex bm 5 5) (token-hex 'match) "inside the rectangle")
  (check-equal? (bitmap-pixel-hex bm 20 15) (token-hex 'surface) "outside it, untouched"))

(test-case "paint-match-wash! draws every rectangle given, each in the requested color"
  (define bm (render-bitmap 40 20
                            (lambda (dc)
                              (paint-match-wash! dc (list (list 0 0 5 5)) (token 'match))
                              (paint-match-wash! dc (list (list 10 10 20 20)) (token 'match-current)))
                            #:background (token 'surface)))
  (check-equal? (bitmap-pixel-hex bm 2 2) (token-hex 'match))
  (check-equal? (bitmap-pixel-hex bm 15 15) (token-hex 'match-current)))

;; docs/UI-DESIGN.md 1.2: "the current find match also gets a thicker outline" -- nothing may be
;; conveyed by color alone, so the active match needs a shape cue too, not just match-current.
(test-case "paint-match-outline! strokes a border without filling the inside"
  (define bm (render-bitmap 40 20 (lambda (dc) (paint-match-outline! dc (list (list 5 5 25 15)) (token 'match-current)))
                            #:background (token 'surface)))
  (check-equal? (bitmap-pixel-hex bm 5 10) (token-hex 'match-current) "the border")
  (check-equal? (bitmap-pixel-hex bm 15 10) (token-hex 'surface) "the inside is left unfilled"))

;; The washes on a real document: the engine paints them as marks, tests/text-engine-find-marks-test.rkt.
