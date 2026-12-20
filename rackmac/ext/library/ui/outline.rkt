#lang racket/base
;; The Outline: the current document's Markdown headings, painted on the bench like Recent and
;; Folders (rackmac/ui/sidebar.rkt; docs/UI-DESIGN.md §2.1, §2.5) but its own list. Headings are
;; a flat sequence indented by level (H1..H6), never foldable, so bench-list%'s folder/chevron
;; machinery (open/close, on-opened/on-closed) does not fit; this is the same painted-row and
;; keyboard-navigable-canvas shape without it. It shares its look and its pure row-measuring
;; helpers (row-font, truncate-to, wrap-to, the accent selection marker) with ui/sidebar.rkt.
;;
;;   outline-row          one row: level (0 for the empty state), label, opaque `data`,
;;                        selectable? and wrap? (the empty state wraps; headings truncate)
;;   layout-outline-rows  the rows and where they go, indented by level (pure)
;;   draw-outline-rows    paints them through the drawing layer (ui/gfx.rkt; pure, and it takes a
;;                        dc<%> too, so tests render it to a bitmap-dc%)
;;   outline-list%        the painted, keyboard-navigable list
;;
;; Nothing here knows about documents or Markdown: rackmac/library/outline.rkt (#298) fills the
;; rows from the current document's headings (rackmac/headings.rkt) and says what activating a
;; row does (move the caret there).
(require racket/class racket/gui/base racket/list racket/string
         "../../../ui/tokens.rkt" "../../../ui/layout.rkt"
         (only-in "../../../ui/bench-list.rkt" row-font row-text-color marker-width text-width line-height
                  truncate-to wrap-to double-click-ms wheel-step focus-ring! find-next-row)
         "../../../projection.rkt" (except-in "../../../../canopy/gfx.rkt" text-width))
(provide (struct-out outline-row) heading-row empty-outline-row
         outline-list% layout-outline-rows draw-outline-rows (struct-out outline-slot))

;; ---- rows (plain data: the whole list is rebuilt on every refresh, nothing is filled lazily) --

(struct outline-row (level label data selectable? wrap?) #:transparent)

(define (heading-row level label data) (outline-row level label data #t #f))
(define (empty-outline-row text) (outline-row 0 text #f #f #t))

;; ---- layout (pure) --------------------------------------------------------------------------
;; row: the outline-row. depth: level - 1 (0 for the empty state). rect: (list x y w h) in
;; content coordinates (before scrolling), the full width of the list. text-x: where the label
;; starts. lines: the label as drawn (truncated with "…", or wrapped for the empty state).
(struct outline-slot (row depth rect text-x lines) #:transparent)

;; The metrics are layout.rkt's, the same ones Recent and Folders use.
(define (row-pad) (list-row-pad))

(define (depth-of r) (max 0 (sub1 (outline-row-level r))))
(define (text-left depth) (+ list-inset (* depth list-indent)))

;; Every row's slot, in paint order, and the height of the whole list.
(define (layout-outline-rows rows w g0)
  (define g (->gfx g0))
  (define lh (line-height g))
  (define slots '())
  (define y list-pad)
  (for ([r (in-list rows)])
    (define depth (depth-of r))
    (define tx (text-left depth))
    (define room (max 16 (- w tx 8)))
    (define lines (if (outline-row-wrap? r)
                      (wrap-to g (outline-row-label r) room)
                      (list (truncate-to g (outline-row-label r) room))))
    (define h (+ (* (max 1 (length lines)) lh) (* 2 (row-pad))))
    (set! slots (cons (outline-slot r depth (list 0 y w h) tx lines) slots))
    (set! y (+ y h)))
  (values (reverse slots) (+ y list-pad)))

;; ---- drawing (pure) -------------------------------------------------------------------------

;; selected: a row (or #f). focused?: the list has the keyboard. scroll: how far the content is
;; scrolled up, in pixels. layout: (cons slots total) already computed for this width, or #f.
(define (draw-outline-rows g0 w h rows #:selected [selected #f] #:focused? [focused? #f]
                           #:scroll [scroll 0] #:layout [layout #f])
  (define g (->gfx g0))
  (gfx-set-smoothing! g 'aligned)
  (fill-rect! g (token 'bench) 0 0 w h)
  (define-values (slots total)
    (if layout (values (car layout) (cdr layout)) (layout-outline-rows rows w g)))
  (define lh (line-height g))
  (for ([s (in-list slots)])
    (define r (outline-slot-row s))
    (define-values (x y0 rw rh) (apply values (outline-slot-rect s)))
    (define y (- y0 scroll))
    (when (and (< y h) (> (+ y rh) 0))
      (define sel? (eq? r selected))
      (when sel?
        ;; the same selection brand as the bench: a sunk fill, the 2 px accent marker at the
        ;; sidebar's edge, and (with the keyboard in the list) the 2 px accent focus ring
        (fill-rect! g (token 'bench-hover) 0 y w rh)
        (fill-rect! g (token 'accent) 0 y marker-width rh)
        (when focused? (focus-ring! g marker-width y (- w marker-width) rh)))
      (define ink (if sel? (token 'bench-heading) (row-text-color)))
      (for ([line (in-list (outline-slot-lines s))] [i (in-naturals)])
        (draw-text! g line (outline-slot-text-x s) (+ y (row-pad) (* i lh)) row-font ink))))
  ;; a thin bench-rule thumb while the rows overflow (no native scrollbar: its gutter is light)
  (when (> total h 0)
    (define th (max 16 (* h (/ h total))))
    (define ty (* (/ scroll (- total h)) (- h th)))
    (fill-rect! g (token 'bench-rule) (- w 4) ty 3 th)))

;; ---- the list ---------------------------------------------------------------------------------
;; on-activate: (row how) with how 'click, 'double or 'key -- a left click on a row, a second
;; click on it within the double-click interval, and Return (`activate-selected!`). Arrow keys
;; only move the selection, never activate. on-selected: (row-or-#f) hears every change of
;; selection, quiet ones included.
(define outline-list%
  (class* canvas% (list-projection<%>)
    (init-field [on-activate void] [on-selected void])
    (super-new [style '(no-autoclear)])
    (inherit get-client-size refresh has-focus? focus min-height set-canvas-background)
    (set-canvas-background (token 'bench))

    (define rows '())
    (define selected #f)
    (define all-selected? #f)       ; Select All on a one-row selection: Copy takes every row
    (define scroll 0)
    (define last-down #f)          ; (cons row milliseconds) of the last left click on a row

    ;; ---- rows ----
    ;; The layout is cached per width; rebuilding the whole outline on every keystroke's restyle
    ;; only re-measures labels when the width actually changed.
    (define cache #f)               ; (list width slots total), or #f when stale
    (define (layout-for w)
      (unless (and cache (equal? (car cache) w))
        (define-values (slots total) (layout-outline-rows rows w (canvas-gfx this)))
        (set! cache (list w slots total)))
      (values (cadr cache) (caddr cache)))
    (define/public (all-rows) rows)
    (define/public (get-selected) selected)

    (define/public (set-rows! new-rows)
      (set! rows new-rows)
      (set! cache #f)
      (unless (memq selected rows) (set! selected #f))
      (refresh))

    (define/public (current-slots [w #f])
      (define-values (cw ch) (get-client-size))
      (define-values (slots total) (layout-for (or w cw)))
      slots)
    (define/public (content-height)
      (define-values (cw ch) (get-client-size))
      (define-values (slots total) (layout-for cw))
      total)

    ;; Makes the list exactly as tall as its rows, from the same layout that paints them.
    (define/public (fit-height!)
      (min-height (max 1 (inexact->exact (ceiling (content-height))))))

    ;; ---- selection ----
    (define (set-selected! r)
      (set! all-selected? #f)
      (unless (eq? r selected)
        (set! selected r)
        (scroll-into-view! r)
        (on-selected r)
        (refresh)))

    ;; Selects without activating (programmatic: following the caret).
    (define/public (select-quietly! r) (set-selected! r))

    ;; What a left click on row `r` does, for tests (a hidden list has no real mouse).
    (define/public (click-row! r)
      (when (outline-row-selectable? r) (set-selected! r) (on-activate r 'click)))

    (define/public (activate-selected!) (when selected (on-activate selected 'key)))
    (define/public (refresh-colors!) (set-canvas-background (token 'bench)) (refresh))

    ;; ---- list-projection<%> (rackmac/projection.rkt): the headings as text, indented by level.
    (define (row-line r) (string-append (make-string (* 2 (max 0 (sub1 (outline-row-level r)))) #\space)
                                        (outline-row-label r)))
    (define (heading-rows) (filter outline-row-selectable? rows))
    (define/public (projection-title) "Outline")
    (define/public (projection-text) (string-join (map row-line (heading-rows)) "\n"))
    (define/public (projection-selected-text)
      (cond [all-selected? (projection-text)]
            [(and selected (outline-row-selectable? selected)) (row-line selected)]
            [else #f]))
    (define/public (projection-select-all!) (set! all-selected? #t) (refresh))
    (define/public (projection-find! query [dir 'forward])
      (define hit (find-next-row (heading-rows) selected query dir outline-row-label))
      (when hit (set! all-selected? #f) (set-selected! hit))
      (and hit #t))


    ;; ---- scrolling ----
    (define (max-scroll)
      (define-values (cw ch) (get-client-size))
      (max 0 (- (content-height) ch)))
    (define (clamp-scroll!) (set! scroll (max 0 (min scroll (max-scroll)))))
    (define/public (scroll-by! dy) (set! scroll (+ scroll dy)) (clamp-scroll!) (refresh))
    (define/public (get-scroll) scroll)
    (define (scroll-into-view! r)
      (define-values (cw ch) (get-client-size))
      (define s (and r (> ch 1) (findf (lambda (s) (eq? (outline-slot-row s) r)) (current-slots))))
      (when s
        (define-values (x y w h) (apply values (outline-slot-rect s)))
        (cond
          [(< (- y list-pad) scroll) (set! scroll (- y list-pad))]
          [(> (+ y h list-pad) (+ scroll ch)) (set! scroll (- (+ y h list-pad) ch))])
        (clamp-scroll!)))

    ;; ---- painting ----
    (define/public (paint-to-dc dc w h #:focused? [focused? (has-focus?)])
      (define-values (slots total) (layout-for w))
      (draw-outline-rows dc w h rows #:selected selected #:focused? focused?
                         #:scroll scroll #:layout (cons slots total)))
    (define/override (on-paint)
      (define-values (w h) (get-client-size))
      (clamp-scroll!)
      (paint-to-dc (canvas-gfx this) w h))
    (define/override (on-focus on?) (when on? (note-projection-focus! this)) (refresh))
    (define/override (on-size w h) (set! cache #f) (clamp-scroll!) (refresh))

    ;; ---- mouse ----
    (define (slot-at y)
      (define cy (+ y scroll))
      (findf (lambda (s) (let-values ([(x sy w h) (apply values (outline-slot-rect s))])
                           (and (>= cy sy) (< cy (+ sy h)))))
             (current-slots)))

    (define/override (on-event e)
      (define s (slot-at (send e get-y)))
      (define r (and s (outline-slot-row s)))
      (cond
        [(send e button-down? 'left)
         (focus)
         (when (and r (outline-row-selectable? r))
           (define t (send e get-time-stamp))
           (define double? (and last-down (eq? (car last-down) r) (< (- t (cdr last-down)) double-click-ms)))
           (set! last-down (if double? #f (cons r t)))
           (set-selected! r)
           (on-activate r (if double? 'double 'click)))]
        [else (void)]))

    ;; ---- keyboard ----
    ;; Up/Down move among the rows you can select; Home/End jump to the first/last; Return
    ;; activates (jumps), like Recent and Folders (rackmac/ui/sidebar.rkt).
    (define (selectable-rows) (filter outline-row-selectable? rows))
    (define (move! delta)
      (define rs (selectable-rows))
      (unless (null? rs)
        (define i (index-of rs selected eq?))
        (set-selected! (cond
                         [(not i) (if (> delta 0) (car rs) (last rs))]
                         [else (list-ref rs (max 0 (min (sub1 (length rs)) (+ i delta))))]))))

    (define/override (on-char e)
      (define code (send e get-key-code))
      (case code
        [(down) (move! 1)]
        [(up) (move! -1)]
        [(home) (let ([rs (selectable-rows)]) (when (pair? rs) (set-selected! (car rs))))]
        [(end) (let ([rs (selectable-rows)]) (when (pair? rs) (set-selected! (last rs))))]
        [(wheel-up) (scroll-by! (- wheel-step))]
        [(wheel-down) (scroll-by! wheel-step)]
        [(#\return #\newline numpad-enter) (activate-selected!)]
        [else (void)]))))
