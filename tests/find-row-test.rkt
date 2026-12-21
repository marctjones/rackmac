#lang racket/base
;; The chrome, step 2 (docs/TEXT-ENGINE-DESIGN.md §8): the icon button and the bar label of
;; Rackmac's own racket/gui controls (ui/controls/). The find bar and the file-change banner moved to
;; Rally (#783, #791): tests/find-session-test.rkt, tests/change-banner-test.rkt and
;; tests/rally-app-find-test.rkt.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/list racket/string racket/file
         "ui-harness.rkt" "../rackmac/ui/tokens.rkt"
         "../rackmac/ui/controls/main.rkt")

(define (key code #:cmd [cmd #f] #:shift [shift #f])
  (new key-event% [key-code code] [meta-down cmd] [shift-down shift]))

;; ---- the two new controls -----------------------------------------------------------------------

(define painters
  (list (list "icon button" 34 28 (lambda (g w h st) (draw-icon-button g w h "arrow-down" st)))))
(define (paint p st #:scale [scale 1.0])
  (render-bitmap (second p) (third p) (lambda (dc) ((fourth p) dc (second p) (third p) st))
                 #:scale scale #:background (token 'surface)))
(define (same-pixels? a b) (equal? (bitmap-colors a) (bitmap-colors b)))

(test-case "the icon button draws light and dark, 1x and 2x, with states and focus"
  (define p (car painters))
  (for* ([app appearances] [scale scales])
    (with-appearance app
      (lambda ()
        (define bm (paint p plain-state #:scale scale))
        (write-tour-png! (format "control-icon-button-~a-~ax" app scale) bm)
        (check-true (>= (ink-contrast bm (token-hex 'surface)) 4.5) (format "the icon reads (~a, ~ax)" app scale))
        (define ring (paint p (cstate #f #f #t #t)))
        (check-not-false (hash-ref (bitmap-colors ring) (token-hex 'accent) #f) "focus in the accent"))))
  (check-false (same-pixels? (paint p (cstate #t #f #f #t)) (paint p plain-state)) "hover")
  (check-false (same-pixels? (paint p (cstate #t #t #f #t)) (paint p plain-state)) "pressed")
  (check-false (same-pixels? (paint p (cstate #f #f #f #f)) (paint p plain-state)) "disabled"))

(test-case "the icon button presses on a click and Space, and refuses an unknown icon"
  (define fr (new frame% [label "i"] [width 100] [height 60]))
  (define seen '())
  (define b (new icon-button-control% [parent fr] [icon "x"] [label "Close"]
                 [callback (lambda (c e) (set! seen (cons (send e get-event-type) seen)))]))
  (send fr reflow-container)
  (send b on-event (new mouse-event% [event-type 'left-down] [x 10] [y 10] [left-down #t]))
  (send b on-event (new mouse-event% [event-type 'left-up] [x 10] [y 10]))
  (send b on-char (key #\space))
  (check-equal? seen '(button button))
  (check-equal? (send b get-label) "Close")
  (check-exn exn:fail? (lambda () (new icon-button-control% [parent fr] [icon "no-such-icon"]))))

(test-case "the bar label: its role changes its color, and long text is shortened, not cut"
  (define (paint-label s role w)
    (render-bitmap w 20 (lambda (dc) (draw-label dc w 20 s plain-state #:role role)) #:background (token 'surface)))
  (check-false (same-pixels? (paint-label "No matches" 'error 120) (paint-label "No matches" 'accent 120)))
  (check-not-false (hash-ref (bitmap-colors (paint-label "No matches" 'error 120)) (token-hex 'error) #f))
  (define fr (new frame% [label "l"]))
  (define l (new bar-label-control% [parent fr] [label "x"] [min-width 50]))
  (send l set-label (make-string 200 #\m))
  (check-equal? (send l min-width) 50)
  (check-false (send l focusable?)))
