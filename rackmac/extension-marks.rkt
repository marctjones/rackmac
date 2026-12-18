#lang racket/base
;; Extensions' decoration sets (docs/TEXT-ENGINE-DESIGN.md §8 Phase 3, plan item 6; #544) live in the
;; engine's state (text-engine/ext-marks.rkt), mapped and drawn by its view. What remains here is
;; what buffer-api.rkt and the tests still require: `map-position` (the rule a position follows
;; through an edit), `paint-underline!` (a pure drawing helper) and the old editor's mark
;; functions, now stubs that name the missing path (buffer-api.rkt's cut removes their callers).
;;
;; A style is the immutable hasheq ext-marks.rkt describes: 'kind 'extension and any of 'background (a
;; theme token), 'underline ('line or 'wavy) and 'color (the underline's token, 'accent by default).
(require racket/class)
(provide map-position
         text%-set-marks! text%-clear-marks! text%-mark-ranges text%-mark-names text%-mark-style
         paint-underline!)

;; Where a position goes when the text from s to old-end is replaced by new-len characters
;; (buffer.rkt's 'text-edited reports each insertion and each deletion this way). Pure. Markers
;; (buffer-api.rkt) and these marks map with it.
(define (map-position pos side s old-end new-len)
  (cond
    [(< pos s) pos]
    [(> pos old-end) (+ pos new-len (- s old-end))]
    [(and (= pos s) (or (eq? side 'before) (< s old-end))) s]   ; at the start: stays (a deletion keeps it too)
    [(= pos old-end) (+ s new-len)]                              ; at the end: after the new text
    [else s]))                                                  ; inside what was deleted

;; The old editor's marks are gone: no tab holds its text outside the engine. A set on one says so.
(define (no-text%-marks who) (error who "no decoration sets outside the text engine"))
(define (text%-set-marks! b name ranges style) (no-text%-marks 'set-buffer-decorations!))
(define (text%-clear-marks! b name) (void))
(define (text%-mark-ranges b name) '())
(define (text%-mark-style b name) #f)
(define (text%-mark-names b) '())

;; Pure: a straight or wavy line under each rect (its bottom, less the line spacing), in color,
;; restoring the dc's pen and smoothing. Testable on a bitmap-dc%.
(define (paint-underline! dc rects color kind [spacing 0])
  (define old-pen (send dc get-pen))
  (define old-smoothing (send dc get-smoothing))
  (send dc set-pen color 1 'solid)
  (send dc set-smoothing 'unsmoothed)
  (for ([r (in-list rects)])
    (define x0 (car r)) (define x1 (caddr r)) (define y (+ (- (cadddr r) spacing) 1))
    (when (> x1 x0)
      (if (eq? kind 'wavy)
          (let ([pts (for/list ([x (in-range x0 (+ x1 0.01) 2)] [i (in-naturals)])
                       (cons (min x x1) (if (even? i) y (- y 2))))])
            (when (>= (length pts) 2) (send dc draw-lines pts)))
          (send dc draw-line x0 y x1 y))))
  (send dc set-smoothing old-smoothing)
  (send dc set-pen old-pen))
