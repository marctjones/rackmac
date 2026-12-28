#lang rackmac/part
;; A diagram in a note (rackmac #749): a block of code that is called mermaid and is a simple flowchart shows as a drawing of boxes and arrows. One that
;; has anything that rackmac/markdown does not read stays the code it is, so nobody takes half a diagram for all of it.
(require rackmac/elements rackmac/in-text rackmac/markdown)
(provide diagram-in-text-type)

;; The drawing of what is shown now: measured once for each flowchart.
(define (its-drawing el)
  (define f (property el 'flowchart))
  (define kept (hash-ref (element-data el) 'drawing #f))
  (cond [(and kept (eq? (car kept) f)) (cdr kept)]
        [else (define d (diagram-drawing f))
              (hash-set! (element-data el) 'drawing (cons f d))
              d]))

(define (paint el g w h)
  (fill-rect! g "#ffffff" 0 0 w h)
  (stroke-rounded-rect! g "#d0d0d0" 1 0.5 0.5 (max 0 (- w 1)) (max 0 (- h 1)) 3)
  (draw-diagram! g (its-drawing el) w))

(define-element diagram-in-text
  #:properties (append look-properties (properties [flowchart #f measure paint accessibility #:contract (lambda (v) (or (not v) (flowchart? v)))]))
  #:intrinsic (lambda (el) (let ([d (its-drawing el)]) (size (drawing-w d) (drawing-h d))))
  #:layout (lambda (el c)
             (define d (its-drawing el))
             (define scale (diagram-scale d (constraints-max-w c)))
             (size (* scale (drawing-w d)) (* scale (drawing-h d))))
  #:paint paint
  #:hit (lambda (_el _x _y) #t)
  #:on-event caret-after-click
  #:semantics (lambda (el) (picture-semantics (flowchart-words (property el 'flowchart)))))
