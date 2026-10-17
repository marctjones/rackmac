#lang racket/base
;; One strikethrough painter for every kind of document, and the style deltas for sub- and
;; superscript (DESIGN.md §1, Shared foundations item 7). style-delta% has no strikethrough, so
;; the line is painted through the struck text after the text is drawn (buffer%'s
;; 'paint-document hook), as spelling underlines are. Each kind of document feeds it ranges: a
;; source is a procedure (document from to) -> a list of (start . end) that meet [from, to) --
;; Markdown's ~~strike~~ runs (md-strike.rkt) and cancelled tasks (md-checkbox.rkt), Docling's
;; struck runs. A range may wrap: each line it covers gets its own segment, a little above the
;; middle of the line's text, so it crosses lowercase letters.
(require racket/class racket/gui/base "hook.rkt" "owner.rkt"
         (rename-in "ui/tokens.rkt" [token color-token]))
(provide add-strike-source! strike-segments paint-strikes! script-delta)

;; (cons source color-key), in the order added.
(define sources '())

;; `color`: the token the line is drawn in ('text for struck text, 'text-disabled for a
;; cancelled task, whose text is already quieter).
(define (add-strike-source! source #:color [color 'text])
  (define entry (cons source color))
  (set! sources (append sources (list entry)))
  (register-undo! 'strike-source (lambda () (set! sources (remq entry sources)))))

;; The segments a range [start, end) is drawn as: one (x0 x1 y) per line it covers, in editor
;; coordinates. Nothing for an empty range.
(define (strike-segments b start end)
  (define spacing (send b get-line-spacing))
  (let loop ([s start] [acc '()])
    (cond
      [(>= s end) (reverse acc)]
      [else
       (define line (send b position-line s))
       (define le (min end (send b line-end-position line)))
       (define x0 (box 0.0)) (define y0 (box 0.0)) (define x1 (box 0.0)) (define y1 (box 0.0))
       (send b position-location s x0 y0 #t)
       ;; at a wrapped line's end, ask for the end of this line, not the start of the next
       (send b position-location le x1 y1 #f (= le (send b line-end-position line)))
       (define y (+ (unbox y0) (* 0.58 (- (unbox y1) (unbox y0) spacing))))
       (define acc* (if (> le s) (cons (list (unbox x0) (unbox x1) y) acc) acc))
       (define next (send b line-start-position (add1 line)))
       (if (or (= le end) (<= next s)) (reverse acc*) (loop next acc*))])))

(define (paint-strikes! b dc left top right bottom dx dy)
  (unless (null? sources)
    (define from (send b line-start-position (send b find-line top)))
    (define to (send b line-end-position (send b find-line bottom)))
    (define old-pen (send dc get-pen))
    (for ([entry (in-list sources)])
      (define ranges ((car entry) b from to))
      (unless (null? ranges)
        (send dc set-pen (color-token (cdr entry)) 1 'solid)
        (for ([r (in-list ranges)] #:when (and (< (car r) to) (> (cdr r) from)))
          (for ([seg (in-list (strike-segments b (max (car r) from) (min (cdr r) to)))])
            (send dc draw-line (+ dx (car seg)) (+ dy (caddr seg)) (+ dx (cadr seg)) (+ dy (caddr seg)))))))
    (send dc set-pen old-pen)))

(add-hook! 'paint-document paint-strikes!)

;; Sub- and superscript: three-quarter size, set against the top or bottom of the line
;; (style-delta% alignment). An approximation of a baseline shift, which text% cannot do.
(define (script-delta kind)
  (define d (make-object style-delta%))
  (send d set-size-mult 0.75)
  (send d set-alignment-on (case kind [(super) 'top] [(sub) 'bottom] [else 'base]))
  d)
