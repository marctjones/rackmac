#lang racket/base
;; The toolbar's button (rackmac/ui/controls/toolbar-button.rkt, #542, docs/TEXT-ENGINE-DESIGN.md §8
;; "The chrome", step 3): its states drawn light and dark at 1x and 2x, its size, and that it takes no focus.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class  racket/list
         "ui-harness.rkt" "../rackmac/ui/tokens.rkt" "../rackmac/ui/controls/main.rkt")

(define (paint glyph st #:scale [scale 1.0])
  (render-bitmap toolbar-button-width toolbar-button-height
                 (lambda (dc) (draw-toolbar-button dc toolbar-button-width toolbar-button-height glyph st))
                 #:scale scale #:background (token 'surface)))
(define (same? a b) (equal? (bitmap-colors a) (bitmap-colors b)))
(define idle plain-state)

(test-case "an icon and a letter tile each read, in every appearance and at 1x and 2x"
  (for* ([app appearances] [scale scales] [glyph '("save" "B")])
    (with-appearance app
      (lambda ()
        (define bm (paint glyph idle #:scale scale))
        (check-true (>= (ink-contrast bm (token-hex 'surface)) 4.5) (format "~a reads (~a, ~ax)" glyph app scale))))))

(test-case "hover, pressed and disabled each look different; idle has no bezel"
  (for ([glyph '("save" "B")])
    (define i (paint glyph idle))
    (check-false (same? (paint glyph (cstate #t #f #f #t)) i) "hover")
    (check-false (same? (paint glyph (cstate #t #t #f #t)) (paint glyph (cstate #t #f #f #t))) "pressed")
    (check-false (same? (paint glyph (cstate #f #f #f #f)) i) "disabled"))
  ;; focus does not change it: the button takes none
  (check-true (same? (paint "save" (cstate #f #f #t #t)) (paint "save" idle))))

(test-case "30 x 28, takes no focus, is never in the Tab order, and presses on a click"
  (define fr #f)
  (define seen '())
  (define b (new toolbar-button-control% [parent fr] [glyph "save"] [label "Save"]
                 [callback (lambda (c e) (set! seen (cons (send e get-event-type) seen)))]))
  (send fr reflow-container)
  (check-equal? (list (send b min-width) (send b min-height)) (list toolbar-button-width toolbar-button-height))
  (check-equal? (list toolbar-button-width toolbar-button-height) '(30 28))
  (check-false (send b focusable?))
  (check-equal? (focus-order fr) '())
  (send b on-event (new fake-mouse-event% [event-type 'left-down] [x 10] [y 10] [left-down #t]))
  (send b on-event (new fake-mouse-event% [event-type 'left-up] [x 10] [y 10]))
  (check-equal? seen '(button))
  (check-equal? (send b get-label) "Save"))
