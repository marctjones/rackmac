#lang racket/base
;; The toolbar's button (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome", step 3): a borderless icon whose
;; bezel shows only under the pointer, as AppKit's toolbar bezel does, and which takes no keyboard focus
;; (as on macOS without Full Keyboard Access; whether Tab should reach it is the owner's, §8 *Not
;; verified*). The icon is one of icons.rkt's line icons, or, for a command with none, a letter tile
;; (a rounded outline round one bold letter, as icons.rkt's `letter-tile-bitmap` draws it).
;;
;; Drawn through a pure function of a surface, a size and a state, like every control, so tests render
;; any state at 1x and 2x, light and dark. 30 x 28, as the native toolbar button it replaces was.
(require racket/class racket/draw racket/gui/base "../../../rally/gfx.rkt" "../icons.rkt"
         "../../../rally/look.rkt" "../../../rally/host/gui/control.rkt")
(provide toolbar-button-control% draw-toolbar-button toolbar-button-width toolbar-button-height)

(define toolbar-button-width 30)
(define toolbar-button-height 28)
(define glyph-size 16)

(define tile-font
  (make-font #:size 9 #:size-in-pixels? #t #:weight 'bold
             #:face (send control-font get-face) #:family (send control-font get-family)))

;; `glyph`: an icons.rkt name (a string in icon-name?), else the letter of a tile.
(define (draw-toolbar-button g0 w h glyph st)
  (define g (->gfx g0))
  (define on? (cstate-enabled? st))
  (define pressed? (and on? (cstate-pressed? st)))
  (define hover? (and on? (cstate-hover? st)))
  (define bw (- w 2)) (define bh (- h 2))
  (cond [pressed? (draw-box! g 1 1 bw bh #:fill 'stroke #:line #f #:radius radius-md)]
        [hover? (draw-box! g 1 1 bw bh #:fill 'line-highlight #:line #f #:radius radius-md)])
  (define x (floor (/ (- w glyph-size) 2)))
  (define y (floor (/ (- h glyph-size) 2)))
  (cond
    [(icon-name? glyph)
     (gfx-set-smoothing! g 'smoothed)
     (fill-path! g (text-ink st) (icon-path glyph glyph-size) x y)
     (gfx-set-smoothing! g 'aligned)]
    [else
     (gfx-set-smoothing! g 'smoothed)
     (stroke-rounded-rect! g (text-ink st) 1 (+ x 1.5) (+ y 1.5) 13 13 radius-sm)
     (gfx-set-smoothing! g 'aligned)
     (define-values (tw th) (text-size g glyph tile-font))
     (draw-text! g glyph (+ x (floor (/ (- glyph-size tw) 2))) (+ y (floor (/ (- glyph-size th) 2)))
                 tile-font (text-ink st))]))

(define toolbar-button-control%
  (class control%
    (init glyph [(text label) ""])
    (define g glyph) (define s text)
    (super-new [takes-focus? #f] [min-width toolbar-button-width] [min-height toolbar-button-height])
    (inherit refresh fire!)
    (define/override (get-label) s)
    (define/override (set-label new) (set! s new))
    (define/public (get-glyph) g)
    (define/public (set-glyph! new) (set! g new) (refresh))
    (define/override (press!) (fire! 'button))
    (define/override (draw-control gf w h st) (draw-toolbar-button gf w h g st))))
