#lang racket/base
;; Highlight-all for the find bar (RM-109): while the Find bar is open with a match, every
;; occurrence gets a light background wash (`match`); the one the caret is on (the active
;; match, which also carries the ordinary text selection) gets the stronger `match-current`
;; wash plus a thicker outline, so it is never distinguished by color alone
;; (docs/UI-DESIGN.md section 1.2). A document in the text engine gets its matches as `mark`
;; decorations in its state (set-find-highlights!), which its view draws; this module keeps the
;; setter and the pure drawing helpers the view uses.
(require racket/class racket/gui/base
         ;; Find's matches in the engine: the field, its provider and the 'match mark kind register there
         (only-in "text-engine/find-marks.rkt"))
(provide set-find-highlights! clear-find-highlights! find-highlight-ranges
         paint-match-wash! paint-match-outline!)

;; The current match's outline, in dc pixels (docs/UI-DESIGN.md 1.2: "the current find match
;; also gets a thicker outline" -- the wash color difference alone must not be the only cue).
(define outline-width 2)

;; For a document of the engine (one with set-kind-marks!, text-engine/document.rkt), the ranges
;; are the state's 'match marks (find-marks.rkt's field), mapped through every edit since they were set.
;; A document without one (a .docx) shows none.
(define (find-highlight-ranges b)
  (if (engine-marks? b) (send b kind-mark-ranges 'match) '()))
(define (engine-marks? b) (object-method-arity-includes? b 'set-kind-marks! 2))

;; `ranges` replaces whatever was highlighted for `b`. Called every time the find bar
;; recomputes its matches, so an empty query or a query with no matches clears the wash on its
;; own -- callers never need a separate "clear" case for those (find-bar.rkt: recompute-matches!).
;; The document puts them in its state as `mark` decorations, which its view draws and maps through
;; each edit (docs/TEXT-ENGINE-DESIGN.md §8, Phase 3, step 3).
(define (set-find-highlights! b ranges)
  (when (engine-marks? b) (send b set-kind-marks! 'match (or ranges '()))))

(define (clear-find-highlights! b) (set-find-highlights! b '()))

;; Pure: fills one rectangle per `rects` (each a (list x0 y0 x1 y1) in dc coordinates) with
;; `color`, restoring the dc's pen and brush so it never leaks into the caller's own drawing.
;; Testable directly on a bitmap-dc% (docs/DEVELOPMENT.md: painted widgets are pure functions
;; of their inputs).
(define (paint-match-wash! dc rects color)
  (define old-pen (send dc get-pen))
  (define old-brush (send dc get-brush))
  (send dc set-pen "black" 1 'transparent)
  (send dc set-brush color 'solid)
  (for ([r (in-list rects)])
    (define x0 (car r)) (define y0 (cadr r)) (define x1 (caddr r)) (define y1 (cadddr r))
    (when (and (> x1 x0) (> y1 y0)) (send dc draw-rectangle x0 y0 (- x1 x0) (- y1 y0))))
  (send dc set-brush old-brush)
  (send dc set-pen old-pen))

;; Pure: strokes an unfilled, `width`-px outline around each rect in `color`, so it can be
;; layered over an already-filled wash (the current match: docs/UI-DESIGN.md 1.2). Same
;; restore discipline as paint-match-wash!, and just as testable on a bitmap-dc%.
(define (paint-match-outline! dc rects color [width outline-width])
  (define old-pen (send dc get-pen))
  (define old-brush (send dc get-brush))
  (send dc set-pen color width 'solid)
  (send dc set-brush "black" 'transparent)
  (for ([r (in-list rects)])
    (define x0 (car r)) (define y0 (cadr r)) (define x1 (caddr r)) (define y1 (cadddr r))
    (when (and (> x1 x0) (> y1 y0)) (send dc draw-rectangle x0 y0 (- x1 x0) (- y1 y0))))
  (send dc set-brush old-brush)
  (send dc set-pen old-pen))
