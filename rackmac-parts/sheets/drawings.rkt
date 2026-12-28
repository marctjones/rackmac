#lang rackmac/part
;; The charts and pictures that lie beside a sheet's table. A chart is drawn on white, as in Excel. A picture is decoded once it shows, away from the window's thread.
(require rackmac/drawings rackmac/elements rackmac/sheets)
(provide chart-picture sheet-picture)

(define pixels-a-point 4/3)

;; On white where the chart does not say, as in Excel, in a dark window too.
(define (chart-picture p #:height height)
  (define c (placed-chart-chart p))
  (define (draw g w h _look)
    ;; what cannot be drawn is left out, and the rest of the window stays
    (with-handlers ([exn:fail? (lambda (e) (log-warning "a chart was not drawn: ~a" (exn-message e)))])
      (unless (string? c) (paint-chart! g c 0 0 w h #:unit pixels-a-point #:ground "#ffffff"))))
  (if height
      (canvas draw #:height (min height (placed-chart-height p)) #:name (chart-words c))
      (canvas draw #:grow 1 #:name (chart-words c))))

;; In its own shape and no larger than in the file, on white as in the word processor. Decoded once it shows, away from the window's thread.
(define (sheet-picture p #:height most)
  (define pictures (make-slide-pictures (hash 'it (placed-picture-picture p))))
  (define-values (wide high) (values (placed-picture-width p) (placed-picture-height p)))
  (define-values (left top right bottom) (apply values (or (placed-picture-crop p) '(0 0 0 0))))
  (define-values (part-wide part-high) (values (- 1 left right) (- 1 top bottom)))      ; what is left of it
  (define (draw g w h look)
    (define k (min 1 (/ w wide) (/ h high)))
    (define-values (its-w its-h) (values (* k wide) (* k high)))
    (when (positive? k)
      (define-values (picture done?) (slide-picture! pictures 'it (* (/ its-w part-wide) (gfx-backing-scale g))))
      (cond [picture (fill-rect! g "#ffffff" 0 0 its-w its-h) (define-values (pw ph) (picture-size picture))
                     (draw-image! g picture 0 0 #:part (list (* left pw) (* top ph) (* part-wide pw) (* part-high ph)) #:size (cons its-w its-h))]
            [done? (draw-text! g w h "This picture cannot be shown." look)])))
  (define words (placed-picture-words p))
  (define el (canvas draw #:height (min most high) #:name (if (string=? words "") "Picture" words)))
  (while-attached! el
    (lambda ()
      (slide-pictures-wanted! pictures el '(it))
      (slide-pictures-listen! pictures el (lambda () (invalidate! el '(paint))))))
  el)
