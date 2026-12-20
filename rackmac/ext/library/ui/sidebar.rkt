#lang racket/base
;; The Library sidebar's widgets (#273 lib-sidebar; docs/UI-DESIGN.md S2.1, decision #331 option
;; (a)): the dark `bench`, the same in both appearances, with every surface painted by us --
;; a native list-box% or text-field% would draw the OS's light table or white box on it.
;;
;;   filter-row%       the painted "Find a note ⇧⌘O" row (opens Quick Open; no text field)
;;   section-header%   "Recent" / "Folders" in the ui-small font, a bench-rule above
;;   rule-column%      the 1 px bench-rule edge next to the tabs
;;
;; The painted list itself (bench-list% and its rows, fonts and measuring helpers) is core,
;; ui/bench-list.rkt. Nothing here knows about the Library itself: rackmac/library/sidebar.rkt
;; places these and says what they do. Drawing is split into plain functions over a surface of
;; the drawing layer (ui/gfx.rkt), so tests render to a bitmap-dc% without showing a window.
(require racket/class racket/gui/base
         "../../../ui/tokens.rkt" "../../../ui/icons.rkt" "../../../ui/layout.rkt" "../../../theme.rkt" "../../../command.rkt" "../../../ui/bench-list.rkt"
         (except-in "../../../../canopy/gfx.rkt" text-width))
(provide filter-row% section-header% rule-column%
         draw-filter-row draw-section-header)

;; ---- painted rows -------------------------------------------------------------------------

;; The filter row: a 1 px bench-rule box (a field look, without a native field), "Find a
;; note" on the left, the Quick Open shortcut on the right; focused, a 2 px accent marker at
;; the left edge and the label in bench-heading.
(define (draw-filter-row g0 w h #:focused? [focused? #f] #:shortcut [shortcut (command-shortcut 'quick-open)])
  (define g (->gfx g0))
  (gfx-set-smoothing! g 'aligned)
  (fill-rect! g (token 'bench) 0 0 w h)
  ;; the field's box: a 1 px bench-rule outline with the brand's radius-sm corners (inputs are
  ;; rounded on both platforms: macOS fields, Windows 11's 4 px TextBox), nothing pill-shaped
  (gfx-set-smoothing! g 'smoothed)
  (stroke-rounded-rect! g (token 'bench-rule) 1 8.5 6.5 (max 0 (- w 17)) (max 0 (- h 13)) radius-sm)
  (gfx-set-smoothing! g 'aligned)
  (when focused?
    (fill-rect! g (token 'accent) 0 0 2 h))
  ;; the Workbench search glyph inside the box, as a search field carries one on both
  ;; platforms; it takes the label's color, like an icon beside text in the design system
  (define ink (if focused? (token 'bench-heading) (token 'bench-text)))
  (define glyph 14)
  (gfx-set-smoothing! g 'smoothed)
  (fill-path! g ink (icon-path "search" glyph) 16 (/ (- h glyph) 2))
  (gfx-set-smoothing! g 'aligned)
  (define-values (lw lh) (text-size g "Find a note" row-font))
  (draw-text! g "Find a note" (+ 16 glyph 6) (/ (- h lh) 2) row-font ink)
  (when shortcut
    (define-values (sw sh) (text-size g shortcut header-font))
    (draw-text! g shortcut (max 16 (- w 16 sw)) (/ (- h sh) 2) header-font (token 'bench-text))))

;; A section label in the ui-small font (not uppercase mono: bench-quiet fails contrast), with
;; a bench-rule line above every section but the first.
(define (draw-section-header g0 w h label #:rule? [rule? #t] #:collapsed? [collapsed? #f])
  (define g (->gfx g0))
  (gfx-set-smoothing! g 'aligned)
  (fill-rect! g (token 'bench) 0 0 w h)
  (when rule?
    (stroke-line! g (token 'bench-rule) 1 0 0 w 0))
  (define text (if collapsed? (string-append label " (hidden)") label))
  (define-values (tw th) (text-size g text header-font))
  (draw-text! g text list-inset (- h th 4) header-font (token 'bench-text)))

(define filter-row%
  (class canvas%
    (init-field [on-activate void])
    (super-new [min-height filter-row-height] [stretchable-height #f])
    (inherit get-client-size refresh has-focus?)
    (define/override (on-paint)
      (define-values (w h) (get-client-size))
      (draw-filter-row (canvas-gfx this) w h #:focused? (has-focus?)))
    (define/override (on-focus on?) (refresh))
    (define/override (on-event e) (when (send e button-up? 'left) (on-activate)))
    (define/override (on-char e)
      (when (memq (send e get-key-code) '(#\return #\newline numpad-enter #\space)) (on-activate)))))

(define section-header%
  (class canvas%
    (init-field label [rule? #t] [on-toggle void])
    (field [collapsed? #f])
    (super-new [style '(no-focus)] [min-height section-header-height] [stretchable-height #f])
    (inherit get-client-size refresh)
    (define/public (set-collapsed! on?) (set! collapsed? on?) (refresh))
    (define/override (on-paint)
      (define-values (w h) (get-client-size))
      (draw-section-header (canvas-gfx this) w h label #:rule? rule? #:collapsed? collapsed?))
    (define/override (on-event e) (when (send e button-up? 'left) (on-toggle)))))

(define rule-column%
  (class canvas%
    (super-new [style '(no-focus)] [min-width 1] [stretchable-width #f])
    (inherit get-client-size)
    (define/override (on-paint)
      (define-values (w h) (get-client-size))
      (fill-rect! (canvas-gfx this) (token 'bench-rule) 0 0 (max 1 w) h))))
