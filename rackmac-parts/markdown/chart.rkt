#lang rackmac/part
;; A chart in a note (rackmac #750), in place of the block of code that asks for it. rackmac/markdown reads what it asks for, and says why where there is none.
(require rackmac/elements rackmac/in-text rackmac/markdown)
(provide chart-in-text-type)

(define-values (natural-width natural-height) (chart-extent))

;; On white, in a dark window too, as the charts of the other kinds of document are.
(define (paint el g w h)
  (define c (property el 'chart))
  (cond
    [(chart? c)
     (with-handlers ([exn:fail? (lambda (e) (log-warning "a chart was not drawn: ~a" (exn-message e)))])
       (draw-chart! g c w h))
     (stroke-rounded-rect! g "#d0d0d0" 1 0.5 0.5 (max 0 (- w 1)) (max 0 (- h 1)) 3)]
    [else
     (define words (font #:size 12))
     (fill-rect! g "#ffffff" 0 0 w h)
     (stroke-rounded-rect! g "#808080" 1 0.5 0.5 (max 0 (- w 1)) (max 0 (- h 1)) 3)
     (draw-label! g (fit-text c (max 0 (- w 20)) words) 10 9 words "#404040")]))

(define-element chart-in-text
  #:properties (append look-properties (properties [chart "" measure paint accessibility #:contract (lambda (v) (or (chart? v) (string? v)))]))
  #:intrinsic (lambda (el) (size natural-width (if (chart? (property el 'chart)) natural-height 36)))
  #:layout (lambda (el c)
             (define wide (min natural-width (constraints-max-w c)))
             (size wide (if (chart? (property el 'chart)) (max 160 (* natural-height (/ wide natural-width))) 36)))
  #:paint paint
  #:hit (lambda (_el _x _y) #t)
  #:on-event caret-after-click
  #:semantics (lambda (el) (picture-semantics (let ([c (property el 'chart)]) (if (chart? c) (chart-words c) c)))))
