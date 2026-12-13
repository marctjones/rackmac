#lang racket/base
;; The list and the tabs (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome"), replacing racket/gui's
;; list-box% (one column, one selection) and tab-panel%'s row of tabs, as controls on control.rkt.
;;
;; The list: rows on the painted lists' metrics (ui/layout.rkt: list-row-pad, list-pad, list-inset),
;; the selection a `selection` fill with the accent marker at its left as in the Library, hover a
;; `line-highlight` fill, keyboard focus a 2 px accent ring just inside its edge. It scrolls by whole
;; rows, so no row is cut by the edge and no text is drawn under a clip (look.rkt says why); a thin
;; bar at the right says where the view is when the rows overflow. Callback events: 'list-box when
;; the selection changes by click or key, 'list-box-dclick on Return or a double click.
;;
;; The tabs: one row of labels, the selected one in `text` over a 2 px accent bar, the others in
;; `text-2`, on a 1 px rule; Left and Right move between them. Callback event: 'tab-panel. It is the
;; row only: what each tab shows is the caller's (frame.rkt's document tabs keep their own panel).
(require racket/class racket/gui/base racket/list racket/math
         "../gfx.rkt" "../layout.rkt" "look.rkt" "control.rkt")
(provide list-control% draw-list list-row-height list-visible-rows
         tabs-control% draw-tabs tabs-layout)

;; ---- the list -----------------------------------------------------------------------------------

(define (list-row-height) (+ (exact-ceiling (text-height)) (* 2 (list-row-pad))))
(define bar-room 6)                 ; the scroll bar's lane at the right

;; How many whole rows fit in a list h high (inside its 1 px border and list-pad).
(define (list-visible-rows h) (max 1 (quotient (- h 2 (* 2 list-pad)) (list-row-height))))

;; items: strings. top: the first row shown. selection, hover: row indexes or #f.
(define (draw-list g0 w h items top selection hover st #:empty [empty #f])
  (define g (->gfx g0))
  (gfx-set-smoothing! g 'aligned)
  (define on? (cstate-enabled? st))
  (draw-box! g 0 0 w h #:fill 'surface #:line 'stroke #:radius 0)
  (define rh (list-row-height))
  (define n (length items))
  (define shown (list-visible-rows h))
  (define overflow? (> n shown))
  (define text-w (- w (* 2 list-inset) (if overflow? bar-room 0)))
  (for ([s (in-list (drop items (min top n)))] [i (in-naturals top)] #:break (>= (- i top) shown))
    (define y (+ 1 list-pad (* (- i top) rh)))
    (cond
      [(eqv? i selection)
       (fill-rect! g (ink (if on? 'selection 'line-highlight)) 1 y (- w 2) rh)
       (when on? (fill-rect! g (ink 'accent) 1 y list-marker rh))]
      [(and on? (eqv? i hover)) (fill-rect! g (ink 'line-highlight) 1 y (- w 2) rh)])
    (define t (fit-text g s text-w))
    (define-values (tw th) (text-size g t))
    (draw-text! g t list-inset (floor (+ y (/ (- rh th) 2))) control-font (text-ink st)))
  (when (and empty (zero? n))
    (define-values (tw th) (text-size g empty))
    (draw-text! g (fit-text g empty (- w (* 2 list-inset))) list-inset (+ 1 list-pad (/ (- rh th) 2))
                control-font (ink 'text-2)))
  (when overflow?
    (define track-y (+ 1 list-pad)) (define track-h (- h 2 (* 2 list-pad)))
    (define bar-h (max 12 (* track-h (/ shown n))))
    (define bar-y (+ track-y (* (- track-h bar-h) (/ top (max 1 (- n shown))))))
    (draw-box! g (- w 1 bar-room -1) bar-y 3 bar-h #:fill 'stroke #:line #f #:radius 1.5))
  (when (and on? (cstate-focused? st))
    (define inset (/ focus-width 2))
    (stroke-rect! g (ink 'accent) focus-width inset inset (- w focus-width) (- h focus-width))))

(define dclick-ms 500)

(define list-control%
  (class control%
    (init [choices '()] [selection #f] [min-width 120] [min-height 80] [empty #f]
          [stretchable-width #t] [stretchable-height #t])
    (define items choices)
    (define sel selection)
    (define empty-text empty)
    (define top 0)
    (define hover-row #f)
    (define last-click #f)              ; (cons row ms) of the last click, for a double click
    (super-new [min-width min-width] [min-height min-height]
               [stretchable-width stretchable-width] [stretchable-height stretchable-height])
    (inherit refresh fire! get-height has-focus? focus)

    (define/public (get-selection) sel)
    ;; As list-box%'s: no callback; the row is scrolled into view.
    (define/public (set-selection i) (set! sel i) (reveal!) (refresh))
    (define/public (get-number) (length items))
    (define/public (get-string i) (list-ref items i))
    (define/public (get-string-selection) (and sel (list-ref items sel)))
    (define/public (get-top-row) top)
    (define/public (set choices)
      (set! items choices)
      (set! sel (and sel (< sel (length items)) sel))
      (set! top (min top (max-top)))
      (refresh))
    (define/public (append s) (set! items (append* items (list (list s)))) (refresh))
    (define/public (clear) (set! sel #f) (set '()))

    (define (shown) (list-visible-rows (get-height)))
    (define (max-top) (max 0 (- (length items) (shown))))
    (define (reveal!)
      (when sel
        (cond [(< sel top) (set! top sel)]
              [(>= sel (+ top (shown))) (set! top (- sel (shown) -1))]))
      (set! top (max 0 (min top (max-top)))))
    (define (row-at y)
      (define i (+ top (quotient (- y 1 list-pad) (list-row-height))))
      (and (>= y (+ 1 list-pad)) (< -1 i (length items)) (< (- i top) (shown)) i))

    (define (choose! i)
      (unless (eqv? i sel) (set! sel i) (reveal!) (refresh) (fire! 'list-box)))

    (define/override (hit? x y) (and (row-at y) #t))
    (define/override (handle-mouse e)
      (case (send e get-event-type)
        [(motion enter)
         (define r (row-at (send e get-y)))
         (unless (eqv? r hover-row) (set! hover-row r) (refresh))
         #f]
        [(leave) (set! hover-row #f) (refresh) #f]
        [(left-down)
         (unless (has-focus?) (focus))
         (define r (row-at (send e get-y)))
         (define t (current-inexact-milliseconds))
         (when r
           (choose! r)
           (when (and last-click (eqv? (car last-click) r) (< (- t (cdr last-click)) dclick-ms))
             (fire! 'list-box-dclick)))
         (set! last-click (and r (cons r t)))
         #t]
        [else #f]))

    (define/override (handle-key e)
      (define n (length items))
      (define (go i) (when (positive? n) (choose! (max 0 (min (sub1 n) i)))) #t)
      (case (send e get-key-code)
        [(up) (go (if sel (sub1 sel) 0))]
        [(down) (go (if sel (add1 sel) 0))]
        [(home) (go 0)]
        [(end) (go (sub1 n))]
        [(prior) (go (- (or sel 0) (shown)))]
        [(next) (go (+ (or sel 0) (shown)))]
        [(wheel-up) (set! top (max 0 (sub1 top))) (refresh) #t]
        [(wheel-down) (set! top (min (max-top) (add1 top))) (refresh) #t]
        [(#\return #\newline numpad-enter) (if sel (begin (fire! 'list-box-dclick) #t) #f)]
        [else #f]))

    (define/override (on-size w h) (reveal!) (refresh))
    (define/override (draw-control g w h st) (draw-list g w h items top sel hover-row st #:empty empty-text))))

;; ---- the tabs -----------------------------------------------------------------------------------

(define tab-pad-x 12)
(define tabs-height 30)

;; Each tab's (list x w), from the left, after a focus-margin.
(define (tabs-layout labels)
  (define g (measure-gfx))
  (for/fold ([x focus-margin] [acc '()] #:result (reverse acc)) ([s (in-list labels)])
    (define w (+ (* 2 tab-pad-x) (exact-ceiling (let-values ([(w h) (text-size g s)]) w))))
    (values (+ x w) (cons (list x w) acc))))

(define (draw-tabs g0 w h labels selection hover st)
  (define g (->gfx g0))
  (gfx-set-smoothing! g 'aligned)
  (define on? (cstate-enabled? st))
  (fill-rect! g (ink 'stroke) 0 (- h 1) w 1)
  (for ([s (in-list labels)] [r (in-list (tabs-layout labels))] [i (in-naturals)])
    (define x (car r)) (define tw (cadr r))
    (define-values (lw lh) (text-size g s))
    (define role (cond [(not on?) 'text-disabled] [(eqv? i selection) 'text] [(eqv? i hover) 'text] [else 'text-2]))
    (draw-text! g s (+ x tab-pad-x) (floor (/ (- h 1 lh) 2)) control-font (ink role))
    (when (eqv? i selection)
      (fill-rect! g (ink (if on? 'accent 'text-disabled)) x (- h 3) tw 2))
    (when (and on? (eqv? i selection) (cstate-focused? st))
      (draw-focus-ring! g (+ x 1) focus-margin (- tw 2) (- h 3 (* 2 focus-margin)) #:radius radius-sm))))

(define tabs-control%
  (class control%
    (init [choices '()] [selection 0])
    (define labels choices)
    (define sel (if (null? labels) #f selection))
    (define hover-tab #f)
    (super-new [min-height tabs-height] [stretchable-width #t]
               [min-width (max 1 (+ focus-margin (for/sum ([r (tabs-layout labels)]) (cadr r))))])
    (inherit refresh fire! min-width)

    (define/public (get-selection) sel)
    (define/public (set-selection i) (set! sel i) (refresh))
    (define/public (get-number) (length labels))
    (define/public (get-item-label i) (list-ref labels i))
    (define/public (set choices)
      (set! labels choices)
      (set! sel (cond [(null? labels) #f] [(and sel (< sel (length labels))) sel] [else 0]))
      (min-width (max 1 (+ focus-margin (for/sum ([r (tabs-layout labels)]) (cadr r)))))
      (refresh))
    (define/public (append s) (set (append* labels (list (list s)))))

    (define (tab-at x)
      (for/first ([r (in-list (tabs-layout labels))] [i (in-naturals)]
                  #:when (and (>= x (car r)) (< x (+ (car r) (cadr r)))))
        i))
    (define (choose! i) (unless (eqv? i sel) (set! sel i) (refresh) (fire! 'tab-panel)))

    (define/override (hit? x y) (and (tab-at x) #t))
    (define/override (handle-mouse e)
      (case (send e get-event-type)
        [(motion enter) (define t (tab-at (send e get-x)))
                        (unless (eqv? t hover-tab) (set! hover-tab t) (refresh)) #f]
        [(leave) (set! hover-tab #f) (refresh) #f]
        [(left-down) (define t (tab-at (send e get-x))) (when t (choose! t)) #f]
        [else #f]))
    (define/override (handle-key e)
      (define n (length labels))
      (case (send e get-key-code)
        [(left) (when (and sel (> sel 0)) (choose! (sub1 sel))) #t]
        [(right) (when (and sel (< sel (sub1 n))) (choose! (add1 sel))) #t]
        [(home) (when (positive? n) (choose! 0)) #t]
        [(end) (when (positive? n) (choose! (sub1 n))) #t]
        [else #f]))
    (define/override (draw-control g w h st) (draw-tabs g w h labels sel hover-tab st))))
