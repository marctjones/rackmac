#lang racket/base
;; Extensions' decoration sets on text% tabs (docs/TEXT-ENGINE-DESIGN.md §8 Phase 3, plan item 6; #544):
;; what text-engine/ext-marks.rkt is for a tab in the new engine, kept here for a tab whose text is its
;; own text%, so rackmac/api's set-buffer-decorations! works the same on both and an extension never
;; asks which engine a tab uses (buffer-api.rkt chooses).
;;
;; A tab's sets are kept by name, each a style and its ranges, and mapped through each insertion and
;; deletion text% reports on 'text-edited by the rules a `mark` decoration follows in the engine
;; (§4.3): the start maps 'after and the end 'before, so text typed at either edge is outside the
;; range and text typed inside it is inside; a range whose text is all deleted is dropped. Drawn as
;; find-highlight.rkt draws Find's wash: listeners on buffer.rkt's paint hooks, so no style, character
;; or undo step is ever added. A wash goes under the text ('paint-document-background), an underline
;; over it ('paint-document), as spell.rkt draws its wavy line.
;;
;; A style is the immutable hasheq ext-marks.rkt describes: 'kind 'extension and any of 'background (a
;; theme token), 'underline ('line or 'wavy) and 'color (the underline's token, 'accent by default).
(require racket/class racket/list
         "hook.rkt" (only-in "ui/tokens.rkt" token) (only-in "find-highlight.rkt" paint-match-wash!))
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

;; tab -> (mutable hasheq name -> mset). ranges: sorted (cons from to), none empty.
(struct mset (style [ranges #:mutable]))
(define tabs (make-weak-hasheq))
(define (sets-of b) (hash-ref tabs b #f))

(define (clean ranges len)
  (sort (for*/list ([r (in-list ranges)]
                    [from (in-value (max 0 (min (car r) len)))]
                    [to (in-value (max 0 (min (cdr r) len)))]
                    #:when (< from to))
          (cons from to))
        (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))))

(define (repaint! b)
  (when (object-method-arity-includes? b 'invalidate-bitmap-cache 4)
    (send b invalidate-bitmap-cache 0.0 0.0 'end 'end)))

;; Replaces set `name` on text% b with ranges (positions in b's text, clamped to it; an empty range
;; makes no mark) drawn in style.
(define (text%-set-marks! b name ranges style)
  (define t (or (sets-of b) (let ([t (make-hasheq)]) (hash-set! tabs b t) t)))
  (hash-set! t name (mset style (clean ranges (send b last-position))))
  (repaint! b))
(define (text%-clear-marks! b name)
  (define t (sets-of b))
  (when (and t (hash-ref t name #f))
    (hash-remove! t name)
    (repaint! b)))
(define (text%-mark-ranges b name)
  (define t (sets-of b))
  (define m (and t (hash-ref t name #f)))
  (if m (mset-ranges m) '()))
(define (text%-mark-style b name)
  (define t (sets-of b))
  (define m (and t (hash-ref t name #f)))
  (and m (mset-style m)))
(define (text%-mark-names b)
  (define t (sets-of b))
  (if t (sort (hash-keys t) symbol<?) '()))

(add-hook! 'text-edited
           (lambda (b s old-end new-len)
             (define t (sets-of b))
             (when t
               (for ([m (in-hash-values t)])
                 (set-mset-ranges!
                  m
                  (for*/list ([r (in-list (mset-ranges m))]
                              [from (in-value (map-position (car r) 'after s old-end new-len))]
                              [to (in-value (map-position (cdr r) 'before s old-end new-len))]
                              #:when (< from to))
                    (cons from to)))))))

;; ---- drawing ------------------------------------------------------------------------------------

;; The dc rectangles (each (list x0 y0 x1 y1)) of from..to on b, one per line it spans (soft-wrapped
;; rows included), offset by dx/dy. y0 is the line's top, y1 its bottom above the line spacing.
(define (range-rects b from to dx dy)
  (define first-line (send b position-line from))
  (define last-line (send b position-line to))
  (define xb (box 0.0)) (define yb (box 0.0)) (define tb (box 0.0)) (define x2 (box 0.0))
  (for*/list ([l (in-range first-line (add1 last-line))]
              [s (in-value (max from (send b line-start-position l)))]
              [e (in-value (min to (send b line-end-position l)))]
              #:when (< s e))
    (send b position-location s xb yb #f)
    (send b position-location s #f tb #t)
    (send b position-location e x2 #f #f)
    (list (+ dx (unbox xb)) (+ dy (unbox tb)) (+ dx (unbox x2)) (+ dy (unbox yb)))))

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

;; The sets' ranges that meet the lines shown, with their style.
(define (visible b top bottom)
  (define t (sets-of b))
  (cond
    [(not t) '()]
    [else
     (define from (send b line-start-position (send b find-line top)))
     (define to (send b line-end-position (send b find-line bottom)))
     (for*/list ([m (in-hash-values t)]
                 [rs (in-value (filter (lambda (r) (and (<= (car r) to) (>= (cdr r) from))) (mset-ranges m)))]
                 #:when (pair? rs))
       (cons (mset-style m) rs))]))

(define (style-token style key [default #f])
  (define v (and (hash? style) (hash-ref style key default)))
  (and (symbol? v) v))

(add-hook! 'paint-document-background
           (lambda (b dc left top right bottom dx dy)
             (for ([s+rs (in-list (visible b top bottom))])
               (define bg (style-token (car s+rs) 'background))
               (when bg
                 (paint-match-wash! dc (append* (for/list ([r (in-list (cdr s+rs))]) (range-rects b (car r) (cdr r) dx dy)))
                                    (token bg))))))

(add-hook! 'paint-document
           (lambda (b dc left top right bottom dx dy)
             (for ([s+rs (in-list (visible b top bottom))])
               (define kind (and (hash? (car s+rs)) (hash-ref (car s+rs) 'underline #f)))
               (when (memq kind '(line wavy))
                 (paint-underline! dc (append* (for/list ([r (in-list (cdr s+rs))]) (range-rects b (car r) (cdr r) dx dy)))
                                   (token (or (style-token (car s+rs) 'color) 'accent)) kind
                                   (send b get-line-spacing))))))
