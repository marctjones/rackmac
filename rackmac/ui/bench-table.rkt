#lang racket/base
;; The painted table for the bench (docs/TEXT-FIRST-SURFACES-DESIGN.md §6): how a panel
;; description's rows are drawn where a native list-box% would draw the OS's light table on the
;; dark Library sidebar (its painted list is rackmac/ui/bench-list.rkt). One renderer for the three row views: a
;; list is one column without a header, a table and a tree have headed columns, and a tree's
;; children are indented under their parent.
;;
;; Split like the sidebar's lists, so tests paint to a bitmap-dc% and Track 4's ui/grid.rkt can
;; share the cell painter without the canvas. Everything draws through the drawing layer
;; (ui/gfx.rkt); the drawing functions take a gfx surface or a dc<%>:
;;
;;   fit-column-widths  natural widths -> widths that fill the table (pure, no surface)
;;   draw-table-cell    one cell's text, truncated with "…", in a box (pure, over any surface)
;;   draw-bench-table   the header and the visible rows (pure, over any surface)
;;   table-row-at       which row a y position is on (pure)
;;   bench-table%       a thin canvas% over them, with the same methods as panel-view.rkt's
;;                      panel-list%, and a list-projection<%> for Copy, Select All and Find
;;
;; Only the rows inside the viewport are measured for truncation and painted, so a list of
;; hundreds of comments or tracked changes builds nothing per row but its cells' strings.
(require racket/class racket/gui/base racket/list racket/string racket/math
         "tokens.rkt" "layout.rkt" "bench-list.rkt" "../panel.rkt" "../projection.rkt"
         (except-in "../../canopy/gfx.rkt" text-width))
(provide fit-column-widths draw-table-cell draw-bench-table table-row-at
         table-row-height table-cell-pad
         bench-table%)

;; ---- metrics ------------------------------------------------------------------------------

(define table-cell-pad 8)              ; space-2, left and right of a cell's text

;; One row's height: a line of row-font text with the painted lists' padding above and below.
(define (table-row-height g)
  (+ (line-height g) (* 2 (list-row-pad))))

;; naturals: each column's natural width (its widest text plus padding). Returns the widths
;; drawn, summing to w: when the columns fit, each gets its natural width and the last takes
;; what is left; when they do not, every column shrinks in proportion, none below 24 px.
(define (fit-column-widths naturals w)
  (define total (apply + naturals))
  (cond
    [(null? naturals) '()]
    [(<= total w) (append (drop-right naturals 1) (list (+ (last naturals) (- w total))))]
    [else (for/list ([n (in-list naturals)]) (max 24 (exact-floor (* n (/ w total)))))]))

;; ---- the cell painter (shareable) ---------------------------------------------------------

(define (extent-width g s font)
  (define-values (w h d a) (text-extent g s font))
  w)

;; The longest prefix of s that fits in room px with "…" (s itself when it fits), by bisection.
(define (fit-text g s room font)
  (cond
    [(<= (extent-width g s font) room) s]
    [else
     (define (cut n) (string-append (string-trim (substring s 0 n) #:left? #f) "…"))
     (let loop ([lo 0] [hi (string-length s)])
       (if (<= (- hi lo) 1)
           (cut lo)
           (let ([mid (quotient (+ lo hi) 2)])
             (if (<= (extent-width g (cut mid) font) room) (loop mid hi) (loop lo mid)))))]))

;; Draws s in the box (x y w h): one line, vertically centered, `pad` px in from each side,
;; truncated with "…" to fit, left or right aligned. indent: extra px before the text (a tree's
;; depth).
(define (draw-table-cell g0 s x y w h #:font [font row-font] #:ink [ink (token 'bench-text)]
                         #:align [align 'left] #:pad [pad table-cell-pad] #:indent [indent 0])
  (define g (->gfx g0))
  (define room (- w (* 2 pad) indent))
  (when (> room 4)
    (define t (fit-text g s room font))
    (define-values (tw th td ta) (text-extent g t font))
    (define tx (if (eq? align 'right) (- (+ x w) pad tw) (+ x pad indent)))
    (draw-text! g t tx (+ y (/ (- h th) 2)) font ink)))

;; ---- the table (pure) ---------------------------------------------------------------------

(define (fill! g color x y w h) (fill-rect! g color x y w h))

(define (header-height g headers) (if headers (table-row-height g) 0))

;; The index of the row at y (canvas coordinates), or #f above the first or below the last.
(define (table-row-at y scroll header-h row-h n)
  (define cy (- (+ y scroll) header-h list-pad))
  (and (>= y header-h) (>= cy 0)
       (let ([i (exact-floor (/ cy row-h))]) (and (< i n) i))))

;; Paints the table on g (a gfx surface or dc<%>), w by h. headers: column titles, or #f for no header row (a list).
;; entries: a vector of (cons depth cells). widths: from fit-column-widths. selected: an index
;; or #f; all?: every row selected (Select All). scroll: px the rows are scrolled up. empty: the
;; line shown when there are no rows.
(define (draw-bench-table g0 w h #:headers headers #:entries entries #:widths widths
                          #:selected [selected #f] #:all? [all? #f] #:focused? [focused? #f]
                          #:hover [hover #f] #:scroll [scroll 0] #:empty [empty ""])
  (define g (->gfx g0))
  (gfx-set-smoothing! g 'aligned)
  (fill! g (token 'bench) 0 0 w h)
  (define rh (table-row-height g))
  (define hh (header-height g headers))
  (define n (vector-length entries))
  (define xs (let loop ([ws widths] [x 0]) (if (null? ws) '() (cons x (loop (cdr ws) (+ x (car ws)))))))
  (cond
    [(zero? n)
     (draw-table-cell g empty 0 (+ hh list-pad) w rh #:pad list-inset)]
    [else
     (define first-row (max 0 (exact-floor (/ (- scroll list-pad) rh))))
     (for ([i (in-range first-row n)])
       (define y (+ hh list-pad (* i rh) (- scroll)))
       #:break (>= y h)
       (define sel? (or all? (eqv? i selected)))
       (when sel?
         ;; as the sidebar's lists: a bench-hover fill, the 2 px accent marker, and with the
         ;; keyboard in the table the focus ring (on the selected row only, not on Select All)
         (fill! g (token 'bench-hover) 0 y w rh)
         (fill! g (token 'accent) 0 y list-marker rh)
         (when (and focused? (eqv? i selected)) (focus-ring! g list-marker y (- w list-marker) rh)))
       (when (and (eqv? i hover) (not sel?))
         (fill! g (token 'bench-hover) 0 y w rh))
       (define e (vector-ref entries i))
       (define ink (if sel? (token 'bench-heading) (token 'bench-text)))
       (for ([c (in-list (cdr e))] [x (in-list xs)] [cw (in-list widths)] [k (in-naturals)])
         (draw-table-cell g c x y cw rh #:ink ink #:indent (if (= k 0) (* list-indent (car e)) 0))))])
  ;; the header last, so rows scrolled under it are covered
  (when headers
    (fill! g (token 'bench) 0 0 w hh)
    (for ([t (in-list headers)] [x (in-list xs)] [cw (in-list widths)])
      (draw-table-cell g t x 0 cw hh #:font header-font #:ink (token 'bench-heading)))
    (fill! g (token 'bench-rule) 0 (- hh 1) w 1))
  ;; a thin bench-rule thumb while the rows overflow, as the sidebar's lists draw
  (define total (+ (* n rh) (* 2 list-pad)))
  (define room (- h hh))
  (when (and (> total room) (> room 0))
    (define th (max 16 (* room (/ room total))))
    (define ty (+ hh (* (/ scroll (- total room)) (- room th))))
    (fill! g (token 'bench-rule) (- w 4) ty 3 th)))

;; ---- the canvas ---------------------------------------------------------------------------
;; The same methods panel-view.rkt's panel-list% has (reload!, selected-row, select-key!,
;; row-count, rows, set-filter!), so a panel-view% can draw its rows with either.
(define bench-table%
  (class* canvas% (list-projection<%>)
    (init-field view title [on-change void] [on-default void])
    (super-new [style '(no-autoclear)])
    (inherit get-client-size refresh focus has-focus? set-canvas-background)
    (set-canvas-background (token 'bench))

    (define headers (and (memq (view-kind view) '(table tree)) (view-columns view)))
    (define ncols (length (view-columns view)))
    (define keep? (let ([fs (view-filter-list view)]) (if (pair? fs) (cdr (car fs)) (lambda (r) #t))))
    (define/public (set-filter! pred) (set! keep? pred))

    (define rows-v (vector))       ; the rows shown, in display order
    (define entries (vector))      ; (cons depth cells), parallel to rows-v
    (define naturals #f)           ; each column's natural width, measured once per reload
    (define selected #f)           ; an index, or #f
    (define all? #f)
    (define hover #f)
    (define scroll 0)
    (define last-down #f)          ; (cons index milliseconds) of the last left click

    (define (cells-of r)
      (define cs (row-cells r))
      (for/list ([k (in-range ncols)]) (if (< k (length cs)) (list-ref cs k) "")))

    ;; Asks the view for its rows and shows them, keeping the selection on the same key.
    (define/public (reload!)
      (define kept (and selected (row-key (vector-ref rows-v selected))))
      (define flat (flatten-rows (filter keep? ((view-rows view)))))
      (set! rows-v (for/vector #:length (length flat) ([d+r (in-list flat)]) (cdr d+r)))
      (set! entries (for/vector #:length (length flat) ([d+r (in-list flat)]) (cons (car d+r) (cells-of (cdr d+r)))))
      (set! naturals #f)
      (set! all? #f)
      (set! hover #f)
      (set! selected (and kept (for/first ([r (in-vector rows-v)] [i (in-naturals)]
                                           #:when (equal? (row-key r) kept)) i)))
      (clamp-scroll!)
      (refresh))

    (define/public (selected-row) (and selected (vector-ref rows-v selected)))
    (define/public (row-count) (vector-length rows-v))
    (define/public (rows) (vector->list rows-v))

    (define/public (select-key! key)
      (define i (and key (for/first ([r (in-vector rows-v)] [i (in-naturals)] #:when (equal? (row-key r) key)) i)))
      (set! all? #f)
      (set! selected i)
      (when i (scroll-into-view! i))
      (refresh)
      (and i #t))

    ;; ---- geometry ----
    (define (row-h) (table-row-height (canvas-gfx this)))
    (define (head-h) (header-height (canvas-gfx this) headers))
    (define/public (column-widths [w #f])
      (define-values (cw ch) (get-client-size))
      (unless naturals
        (define g (canvas-gfx this))
        (define pad (* 2 table-cell-pad))
        (set! naturals
              (for/list ([k (in-range ncols)])
                (define head (if headers (+ pad (extent-width g (list-ref headers k) header-font)) 0))
                (exact-ceiling
                 (for/fold ([m head]) ([e (in-vector entries)])
                   (max m (+ pad (* (if (= k 0) list-indent 0) (car e))
                             (extent-width g (list-ref (cdr e) k) row-font))))))))
      (fit-column-widths naturals (or w cw)))
    (define (content-height) (+ (* (vector-length entries) (row-h)) (* 2 list-pad)))
    (define (max-scroll)
      (define-values (cw ch) (get-client-size))
      (max 0 (- (content-height) (- ch (head-h)))))
    (define (clamp-scroll!) (set! scroll (max 0 (min scroll (max-scroll)))))
    (define/public (scroll-by! dy) (set! scroll (+ scroll dy)) (clamp-scroll!) (refresh))
    (define/public (get-scroll) scroll)
    (define (scroll-into-view! i)
      (define-values (cw ch) (get-client-size))
      (define room (- ch (head-h)))
      (when (> room 1)
        (define top (+ list-pad (* i (row-h))))
        (cond [(< top scroll) (set! scroll top)]
              [(> (+ top (row-h)) (+ scroll room)) (set! scroll (- (+ top (row-h)) room))])
        (clamp-scroll!)))

    ;; ---- painting ----
    (define/public (paint-to-dc dc w h #:focused? [focused? (has-focus?)])
      (draw-bench-table dc w h #:headers headers #:entries entries #:widths (column-widths w)
                        #:selected selected #:all? all? #:focused? focused? #:hover hover
                        #:scroll scroll #:empty (view-empty view)))
    (define/override (on-paint)
      (define-values (w h) (get-client-size))
      (paint-to-dc (canvas-gfx this) w h))
    (define/override (on-focus on?) (when on? (note-projection-focus! this)) (refresh))
    (define/override (on-size w h) (clamp-scroll!) (refresh))
    (define/public (refresh-colors!) (set-canvas-background (token 'bench)) (refresh))

    ;; ---- selection ----
    (define (set-selected! i)
      (set! all? #f)
      (unless (eqv? i selected)
        (set! selected i)
        (when i (scroll-into-view! i))
        (refresh)
        (on-change)))

    ;; What a left click on row i does (tests: a hidden canvas gets no real mouse).
    (define/public (click-row! i) (set-selected! i))

    (define/override (on-event e)
      (define i (table-row-at (send e get-y) scroll (head-h) (row-h) (vector-length entries)))
      (cond
        [(send e button-down? 'left)
         (focus)
         (when i
           (define t (send e get-time-stamp))
           (define double? (and last-down (eqv? (car last-down) i) (< (- t (cdr last-down)) double-click-ms)))
           (set! last-down (if double? #f (cons i t)))
           (set-selected! i)
           (when double? (on-default)))]
        [(memq (send e get-event-type) '(motion enter))
         (unless (eqv? i hover) (set! hover i) (refresh))]
        [(eq? (send e get-event-type) 'leave) (set! hover #f) (refresh)]
        [else (void)]))

    (define (move-to! i)
      (define n (vector-length entries))
      (when (> n 0) (set-selected! (max 0 (min (sub1 n) i)))))
    (define (page)
      (define-values (cw ch) (get-client-size))
      (max 1 (exact-floor (/ (- ch (head-h)) (row-h)))))

    (define/override (on-char e)
      (define n (vector-length entries))
      (case (send e get-key-code)
        [(down) (move-to! (if selected (add1 selected) 0))]
        [(up) (move-to! (if selected (sub1 selected) (sub1 n)))]
        [(home) (move-to! 0)]
        [(end) (move-to! (sub1 n))]
        [(next) (move-to! (+ (or selected 0) (page)))]
        [(prior) (move-to! (- (or selected 0) (page)))]
        [(wheel-up) (scroll-by! (- wheel-step))]
        [(wheel-down) (scroll-by! wheel-step)]
        [(#\return #\newline numpad-enter) (when selected (on-default))]
        [else (void)]))

    ;; ---- text-projection<%> and list-projection<%> ----
    (define (line i) (row-line (vector-ref rows-v i) (car (vector-ref entries i))))
    (define/public (projection-title) title)
    (define/public (projection-text)
      (string-join (for/list ([i (in-range (vector-length entries))]) (line i)) "\n"))
    (define/public (projection-selected-text)
      (cond [all? (projection-text)]
            [selected (line selected)]
            [else #f]))
    (define/public (projection-select-all!)
      (when (> (vector-length entries) 0) (set! all? #t) (refresh) (on-change)))
    (define/public (projection-find! query [dir 'forward])
      (define n (vector-length entries))
      (define q (string-foldcase query))
      (define start (or selected (if (eq? dir 'forward) -1 n)))
      (define hit
        (and (> n 0) (not (string=? q ""))
             (for/first ([k (in-range 1 (add1 n))]
                         #:when (string-contains?
                                 (string-foldcase (line (modulo ((if (eq? dir 'forward) + -) start k) n))) q))
               (modulo ((if (eq? dir 'forward) + -) start k) n))))
      (when hit (set! all? #f) (set! selected #f) (set-selected! hit))
      (and hit #t))))
