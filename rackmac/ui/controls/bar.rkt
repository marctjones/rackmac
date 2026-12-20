#lang racket/base
;; Two controls the rows beside the document need (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome",
;; step 2): the find row and the banners above the document.
;;
;;   icon-button-control%   a push button showing one of icons.rkt's line icons (the find row's
;;                          Previous, Next and Close), replacing a button% made with a bitmap label
;;   bar-label-control%     a label whose width is set by the row, not by its text: it may stretch,
;;                          it shortens its text with "…" when there is less room, and its color
;;                          role can change after it is made (the find row's count turns red for
;;                          "No matches"). A banner's sentence is one: label-control% makes its
;;                          canvas as wide as its text, which made the window wider (docx-banner.rkt).
;;
;; As in simple.rkt, each draws through a pure function of a surface, a size and a state, so tests
;; render any state at 1x and 2x, light and dark.
(require racket/class racket/gui/base
         "../../../rally/gfx.rkt" "../icons.rkt" "../../../rally/look.rkt" "../../../rally/host/gui/control.rkt" "../../../rally/host/gui/simple.rkt")
(provide icon-button-control% bar-label-control%
         draw-icon-button icon-button-size icon-size)

;; ---- icon button --------------------------------------------------------------------------------

(define icon-size 16)
(define icon-box-width 28)
(define (icon-button-size)
  (values (+ icon-box-width (* 2 focus-margin)) (+ box-height (* 2 focus-margin))))

;; The button's box as a push button's (draw-button's colors), with icon `name` centered in it.
(define (draw-icon-button g0 w h name st)
  (define g (->gfx g0))
  (define bx focus-margin) (define bw (- w (* 2 focus-margin)))
  (define by (floor (/ (- h box-height) 2)))
  (define on? (cstate-enabled? st))
  (define pressed? (and on? (cstate-pressed? st)))
  (define hover? (and on? (cstate-hover? st)))
  (define-values (fill line)
    (cond [(not on?) (values 'line-highlight 'stroke)]
          [pressed? (values 'stroke 'text-2)]
          [hover? (values 'line-highlight 'text-2)]
          [else (values 'surface 'stroke)]))
  (draw-box! g bx by bw box-height #:fill fill #:line line #:radius radius-md)
  (gfx-set-smoothing! g 'smoothed)
  (fill-path! g (text-ink st) (icon-path name icon-size)
              (floor (+ bx (/ (- bw icon-size) 2))) (floor (+ by (/ (- box-height icon-size) 2))))
  (gfx-set-smoothing! g 'aligned)
  (when (and on? (cstate-focused? st)) (draw-focus-ring! g bx by bw box-height #:radius radius-md)))

;; icon: an icons.rkt name. label: what the button does, for get-label (and tests); not drawn.
(define icon-button-control%
  (class control%
    (init icon [(text label) ""])
    (define name icon) (define s text)
    (unless (icon-name? name) (raise-argument-error 'icon-button-control% "a known icon name" name))
    (define-values (w0 h0) (icon-button-size))
    (super-new [min-width w0] [min-height h0])
    (inherit refresh fire!)
    (define/override (get-label) s)
    (define/override (set-label new) (set! s new))
    (define/public (get-icon) name)
    (define/public (set-icon! new) (set! name new) (refresh))
    (define/override (press!) (fire! 'button))
    (define/override (draw-control g w h st) (draw-icon-button g w h name st))))

;; ---- bar label ----------------------------------------------------------------------------------

;; min-width: the label's width when it does not stretch, and its least width when it does.
;; role: a tokens.rkt text role ('text, 'text-2, 'accent, 'error...), changed by set-role!.
(define bar-label-control%
  (class control%
    (init [(text label) ""] [font control-font] [role 'text] [min-width 40] [stretchable-width #f])
    (define s text) (define f font) (define r role)
    (define-values (w0 h0) (label-size "Xg" f))
    (super-new [takes-focus? #f] [min-width min-width] [min-height h0] [stretchable-width stretchable-width])
    (inherit refresh)
    (define/override (get-label) s)
    ;; Unlike label-control%'s: the width stays the row's.
    (define/override (set-label new) (unless (equal? new s) (set! s new) (refresh)))
    (define/public (get-role) r)
    (define/public (set-role! new) (unless (eq? new r) (set! r new) (refresh)))
    (define/override (draw-control g w h st) (draw-label g w h s st #:font f #:role r))))
