#lang racket/base
;; The look every control shares (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome"): the font, the
;; metrics, the state a control is drawn in, and the parts several controls draw (the box, the
;; focus ring, text that fits). Pure: every function draws on a gfx surface (or a dc<%>) it is
;; handed, through rackmac/ui/gfx.rkt only, so tests render any state to a bitmap.
;;
;; The design system's rules (docs/UI-DESIGN.md §1.0, ui/layout.rkt): square by default, radius-sm
;; on inputs, radius-md on buttons, 1 px rules, no shadows, one accent (moss), and keyboard focus a
;; 2 px accent ring -- a change of shape, not only of color. Colors are read from ui/tokens.rkt when
;; a control is drawn, so light and dark follow the app's appearance with no restyling step.
;;
;; Two racket/draw facts from Phase 2 shape the drawing:
;; - text that a clip cuts is drawn differently from text drawn whole, so no control draws text
;;   under a clip: text that is too wide is shortened with "…" (`fit-text`), and the text field
;;   and the list scroll by whole characters and whole rows, drawing only what fits;
;; - at text sizes like 15 px the ink runs a few pixels below the font's extent, so every box
;;   leaves at least `text-pad-y` below its text.
(require racket/class racket/draw "../gfx.rkt" "../tokens.rkt" "../layout.rkt"
         (only-in "../../theme.rkt" ui-font))
(provide (struct-out cstate) plain-state
         control-font control-bold-font
         focus-margin box-height text-pad-y box-pad-x
         text-size text-height fit-text
         draw-box! draw-focus-ring! ground!
         ink text-ink)

;; The state a control is drawn in. focused?: it has the keyboard focus (the ring shows).
(struct cstate (hover? pressed? focused? enabled?) #:transparent)
(define plain-state (cstate #f #f #f #t))

;; IBM Plex Sans at the control font's size when installed, else the control font (theme.rkt).
(define control-font (ui-font))
(define control-bold-font
  (make-font #:face (send control-font get-face) #:family (send control-font get-family)
             #:size (send control-font get-size) #:size-in-pixels? (send control-font get-size-in-pixels)
             #:weight 'bold))

;; Room around a control's box for its focus ring: the ring is `focus-width` (2 px) wide, one
;; pixel outside the box, so a control's canvas is its box plus this much on every side.
(define focus-margin (+ focus-width 1))
(define box-height 22)              ; a push button's, a field's and a pop-up's box: macOS's regular size
(define text-pad-y 3)               ; the least space below text inside a box (the ink runs below the extent)
(define box-pad-x 8)                ; text's inset inside a field or a pop-up

;; s's width and height in `font`, as two values.
(define (text-size g s [font control-font])
  (define-values (w h d a) (text-extent (->gfx g) s font))
  (values w h))
(define (text-height [font control-font])
  (define-values (w h) (text-size (measure-gfx) "Xg" font))
  h)

;; s, or the longest prefix of it with "…" that fits in w, never drawn under a clip.
(define (fit-text g0 s w [font control-font])
  (define g (->gfx g0))
  (cond
    [(<= (text-width g s font) w) s]
    [(<= w 0) ""]
    [else
     ;; the longest n with (prefix n)+"…" inside w, by bisection
     (let loop ([lo 0] [hi (string-length s)])
       (if (>= lo hi)
           (if (zero? lo) "…" (string-append (substring s 0 lo) "…"))
           (let ([mid (quotient (+ lo hi 1) 2)])
             (if (<= (text-width g (string-append (substring s 0 mid) "…") font) w)
                 (loop mid hi)
                 (loop lo (sub1 mid))))))]))

;; A role's color now (light or dark, as the app is).
(define (ink role) (token role))
;; The text color for a control in state st: `role` when enabled, else the disabled ink.
(define (text-ink st [role 'text]) (if (cstate-enabled? st) (ink role) (ink 'text-disabled)))

;; Fills the whole surface with `role` (a test's ground; a control on a window draws none and
;; lets the window's own ground show through its transparent canvas).
(define (ground! g w h role) (fill-rect! (->gfx g) (ink role) 0 0 w h))

;; A box with a 1 px outline: fill `fill` (a role or #f), outline `line` (a role), corners `radius`.
;; The outline sits on half pixels so it is one device row crisp at 1x.
(define (draw-box! g0 x y w0 h0 #:fill [fill 'surface] #:line [line 'stroke] #:radius [radius radius-sm])
  (define g (->gfx g0))
  (define w (max 0 w0)) (define h (max 0 h0))
  (gfx-set-smoothing! g 'smoothed)
  (when fill (fill-rounded-rect! g (ink fill) x y w h radius))
  (when line (stroke-rounded-rect! g (ink line) 1 (+ x 0.5) (+ y 0.5) (max 0 (- w 1)) (max 0 (- h 1)) radius))
  (gfx-set-smoothing! g 'aligned))

;; The keyboard focus ring around the box (x y w h): 2 px of accent, one pixel outside it.
(define (draw-focus-ring! g0 x y w h #:radius [radius radius-sm])
  (define g (->gfx g0))
  (define off (+ 1 (/ focus-width 2)))
  (gfx-set-smoothing! g 'smoothed)
  (stroke-rounded-rect! g (ink 'accent) focus-width (- x off) (- y off) (+ w (* 2 off)) (+ h (* 2 off))
                        (+ radius off))
  (gfx-set-smoothing! g 'aligned))
