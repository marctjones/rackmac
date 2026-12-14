#lang racket/base
;; The table: rows of cells under an optional header, a tree's rows indented by depth
;; (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome", step 5). It replaces the native list-box% with
;; columns that panel-view.rkt drew a panel's rows with. It is list-control% (list.rkt) with what a
;; panel's rows need besides: an indent per row, and Select All (every row drawn selected, as Copy
;; then copies them all). It draws on list.rkt's metrics and column layout, so a panel's rows and
;; the pickers' rows look the same.
;;
;; Callback events, as list-control%'s: 'list-box when the selection changes by click or key,
;; 'list-box-dclick on Return or a double click. set-selection and select-all! are quiet.
(require racket/class racket/gui/base racket/list racket/math
         "../gfx.rkt" "../layout.rkt" "look.rkt" "control.rkt" "list.rkt")
(provide table-control% draw-table)

(define bar-room 6)                 ; list.rkt's scroll bar lane
(define dclick-ms 500)

;; entries: a list of (cons depth cells), cells a list of strings. top: the first row shown.
;; selection: an index or #f; all?: every row drawn selected. columns: header labels or #f.
(define (draw-table g0 w h entries top selection all? hover st
                    #:empty [empty #f] #:columns [columns #f] #:fixed [fixed '()] #:ncols [ncols0 #f])
  (define g (->gfx g0))
  (gfx-set-smoothing! g 'aligned)
  (define on? (cstate-enabled? st))
  (draw-box! g 0 0 w h #:fill 'surface #:line 'stroke #:radius 0)
  (define rh (list-row-height))
  (define n (length entries))
  (define header-h (if columns rh 0))
  (define shown (list-visible-rows h #:header? (and columns #t)))
  (define ncols (or ncols0 (if columns (length columns) (for/fold ([m 1]) ([e (in-list entries)]) (max m (length (cdr e)))))))
  (define cols (column-layout w ncols fixed #t))
  (define rows-top (+ 1 header-h list-pad))
  (when columns
    (for ([s (in-list columns)] [c (in-list cols)])
      (define t (fit-text g s (cadr c) control-bold-font))
      (define-values (tw th) (text-size g t control-bold-font))
      (draw-text! g t (car c) (floor (+ 1 (/ (- rh th) 2))) control-bold-font (ink (if on? 'text-2 'text-disabled))))
    (fill-rect! g (ink 'stroke) 1 rh (- w 2) 1))
  (for ([e (in-list (drop entries (min top n)))] [i (in-naturals top)] #:break (>= (- i top) shown))
    (define y (+ rows-top (* (- i top) rh)))
    (cond
      [(or all? (eqv? i selection))
       (fill-rect! g (ink (if on? 'selection 'line-highlight)) 1 y (- w 2) rh)
       (when on? (fill-rect! g (ink 'accent) 1 y list-marker rh))]
      [(and on? (eqv? i hover)) (fill-rect! g (ink 'line-highlight) 1 y (- w 2) rh)])
    (define cells (cdr e))
    (for ([c (in-list cols)] [k (in-naturals)])
      (define indent (if (= k 0) (* list-indent (car e)) 0))
      (define s (if (< k (length cells)) (list-ref cells k) ""))
      (define t (fit-text g s (max 0 (- (cadr c) indent))))
      (define-values (tw th) (text-size g t))
      (draw-text! g t (+ (car c) indent) (floor (+ y (/ (- rh th) 2))) control-font (text-ink st))))
  (when (and empty (zero? n))
    (define-values (tw th) (text-size g empty))
    (draw-text! g (fit-text g empty (- w (* 2 list-inset))) list-inset (+ rows-top (/ (- rh th) 2))
                control-font (ink 'text-2)))
  (when (> n shown)
    (define track-y rows-top) (define track-h (- h 1 rows-top list-pad))
    (define bar-h (max 12 (* track-h (/ shown n))))
    (define bar-y (+ track-y (* (- track-h bar-h) (/ top (max 1 (- n shown))))))
    (draw-box! g (- w 1 bar-room -1) bar-y 3 bar-h #:fill 'stroke #:line #f #:radius 1.5))
  (when (and on? (cstate-focused? st))
    (define inset (/ focus-width 2))
    (stroke-rect! g (ink 'accent) focus-width inset inset (- w focus-width) (- h focus-width))))

(define table-control%
  (class control%
    ;; columns: header labels (a header row is drawn) or #f. ncols: how many cells a row shows
    ;; (default: the header's count). fixed: widths of the columns after the first.
    (init [columns #f] [ncols #f] [fixed '()] [empty #f] [min-width 120] [min-height 80]
          [stretchable-width #t] [stretchable-height #t])
    (define column-labels columns)
    (define ncols* (or ncols (and columns (length columns)) 1))
    (define fixed-widths fixed)
    (define empty-text empty)
    (define entries '())            ; (cons depth cells), in display order
    (define sel #f)
    (define all? #f)
    (define top 0)
    (define hover-row #f)
    (define last-click #f)          ; (cons row ms)
    (super-new [min-width min-width] [min-height min-height]
               [stretchable-width stretchable-width] [stretchable-height stretchable-height])
    (inherit refresh fire! get-height has-focus? focus)

    (define/public (get-selection) sel)
    (define/public (all-selected?) all?)
    ;; Quiet, as list-box%'s: no callback; the row is scrolled into view.
    (define/public (set-selection i) (set! all? #f) (set! sel i) (reveal!) (refresh))
    (define/public (select-all!) (unless (null? entries) (set! all? #t) (refresh)))
    (define/public (get-number) (length entries))
    (define/public (get-cells i) (cdr (list-ref entries i)))
    (define/public (get-depth i) (car (list-ref entries i)))
    (define/public (get-top-row) top)
    (define/public (get-empty) empty-text)
    (define/public (set-empty! s) (set! empty-text s) (refresh))
    ;; New rows; the selection is the caller's to set again (it knows the rows' keys).
    (define/public (set-entries! es)
      (set! entries es)
      (set! sel #f) (set! all? #f) (set! hover-row #f)
      (set! top (min top (max-top)))
      (refresh))
    (define/public (row-at-y y) (row-at y))

    (define (shown) (list-visible-rows (get-height) #:header? (and column-labels #t)))
    (define (max-top) (max 0 (- (length entries) (shown))))
    (define (rows-top) (+ 1 (if column-labels (list-row-height) 0) list-pad))
    (define (reveal!)
      (when sel
        (cond [(< sel top) (set! top sel)]
              [(>= sel (+ top (shown))) (set! top (- sel (shown) -1))]))
      (set! top (max 0 (min top (max-top)))))
    (define (row-at y)
      (define i (+ top (quotient (- y (rows-top)) (list-row-height))))
      (and (>= y (rows-top)) (< -1 i (length entries)) (< (- i top) (shown)) i))

    (define (choose! i)
      (unless (and (eqv? i sel) (not all?))
        (set! all? #f) (set! sel i) (reveal!) (refresh) (fire! 'list-box)))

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
         (set! last-click (and r (not (and last-click (eqv? (car last-click) r) (< (- t (cdr last-click)) dclick-ms)))
                               (cons r t)))
         #t]
        [else #f]))

    (define/override (handle-key e)
      (define n (length entries))
      (define (go i) (when (positive? n) (choose! (max 0 (min (sub1 n) i)))) #t)
      (cond
        [(or (send e get-meta-down) (send e get-control-down)) #f]
        [else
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
           [else #f])]))

    (define/override (on-size w h) (reveal!) (refresh))
    (define/override (draw-control g w h st)
      (draw-table g w h entries top sel all? hover-row st
                  #:empty empty-text #:columns column-labels #:fixed fixed-widths #:ncols ncols*))))
