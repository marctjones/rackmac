#lang racket/base
;; A Docling table drawn as a grid (docling-view.rkt, docs/DOCLING-MODE-DESIGN.md): one cell per
;; table cell at its grid offsets, merged cells spanning their rows and columns, column headers
;; shaded and bold and row headers bold (Word's Table Grid with a header row, §11.2), text wrapped
;; inside its cell in the document's own font (a line break in a cell starts a new line), and
;; columns as wide as their text needs, narrowed in proportion when the table is wider than the
;; page; a column with no text at all (a converted HTML table's spacer) only as wide as its padding.
;;
;; The grid always fits the room it is given (the engine's row, less the paragraph's indent): when
;; even the columns' longest words do not fit, the columns shrink further and long words break.
;;
;; In the engine (F5) a table is a replaced unit of the page (docling-kinds.rkt): its text
;; is the cells, tab-separated, a row per line (rows joined by U+2028 in the page, so the block is one
;; line), so Find, Copy, Word Count and spell checking see the words, and the caret steps over it whole.
;; This module lays the grid out and draws it on a ui/gfx.rkt surface.
(require racket/class racket/draw racket/list racket/string racket/math
         "model/model.rkt" "../../../canopy/gfx.rkt" "../../ui/tokens.rkt")
(provide table-plain-text table-layout table-box draw-table! table-column-widths
         (struct-out tlay))

;; The table's text: each cell in its first row and column, tabs between columns, a newline
;; between rows. Never empty (a snip has at least one position).
(define (table-plain-text rows cols cells)
  (define s
    (string-join
     (for/list ([r (in-range rows)])
       (string-join
        (for/list ([c (in-range cols)])
          (define x (findf (lambda (x) (and (= (cell-row x) r) (= (cell-col x) c))) cells))
          (if x (string-replace (string-replace (cell-text x) "\t" " ") "\n" " ") ""))
        "\t"))
     "\n"))
  (if (string=? s "") " " s))

;; ---- layout ---------------------------------------------------------------------------------

(define pad 6)                         ; inside each cell, every side
(define min-col 28)                    ; px: no column narrower than this

;; widths, heights: per column and row (text only); lines: cell -> wrapped lines; lh: a line's height;
;; w, h: the whole grid's size, borders included.
(struct tlay (widths heights lines lh w h))

(define (bold-of f)
  (make-font #:size (send f get-size) #:face (send f get-face) #:family (send f get-family)
             #:style (send f get-style) #:weight 'bold #:size-in-pixels? (send f get-size-in-pixels)))

(define cache (make-weak-hash))
;; The grid of `cells` in `font` for `avail` px of room, computed once per (cells, font, room).
(define (table-layout rows cols cells font avail)
  (hash-ref! (hash-ref! cache cells make-hash) (list rows cols font avail)
             (lambda () (compute rows cols cells font (bold-of font) (max (* 4 min-col) (- avail 2))))))

(define (table-box rows cols cells font avail)
  (define l (table-layout rows cols cells font avail))
  (values (tlay-w l) (tlay-h l)))

;; Each column's drawn width, padding included.
(define (table-column-widths rows cols cells font avail)
  (for/list ([w (in-vector (tlay-widths (table-layout rows cols cells font avail)))]) (+ (* 2 pad) w)))

(define (compute rows cols cells font bold avail)
  (define g (measure-gfx))
  (define (tw f s) (text-width g s f))
  (define (font-of x) (if (or (cell-column-header x) (cell-row-header x)) bold font))
  (define-values (lw lh ld la) (text-extent g "Xg" font))
  ;; A word wider than the cell is broken into pieces that fit (at least one character each).
  (define (pieces f word width)
    (if (<= (tw f word) width)
        (list word)
        (let loop ([k 1])
          (cond
            [(>= k (string-length word)) (list word)]
            [(> (tw f (substring word 0 (add1 k))) width) (cons (substring word 0 k) (pieces f (substring word k) width))]
            [else (loop (add1 k))]))))
  (define (wrap-line f s width)
    (define words (append* (for/list ([w (in-list (string-split s))]) (pieces f w width))))
    (cond
      [(null? words) '("")]
      [else
       (let loop ([ws (cdr words)] [line (car words)] [acc '()])
         (cond
           [(null? ws) (reverse (cons line acc))]
           [else
            (define candidate (string-append line " " (car ws)))
            (if (<= (tw f candidate) width) (loop (cdr ws) candidate acc) (loop (cdr ws) (car ws) (cons line acc)))]))]))
  (define (wrap f s width) (append* (for/list ([line (in-list (string-split s "\n" #:trim? #f))]) (wrap-line f line width))))
  (define single (filter (lambda (x) (= (cell-end-col x) (add1 (cell-col x)))) cells))
  ;; a column no cell with text covers
  (define (empty-col? c)
    (not (for/or ([x (in-list cells)])
           (and (<= (cell-col x) c) (< c (cell-end-col x)) (not (string=? (string-trim (cell-text x)) ""))))))
  (define (floor-of c) (if (empty-col? c) 0 min-col))
  (define natural
    (for/vector ([c (in-range cols)])
      (for/fold ([w (floor-of c)]) ([x (in-list single)] #:when (= (cell-col x) c))
        (for/fold ([w w]) ([line (in-list (string-split (cell-text x) "\n"))]) (max w (tw (font-of x) line))))))
  (define minimum
    (for/vector ([c (in-range cols)])
      (for/fold ([w (floor-of c)]) ([x (in-list single)] #:when (= (cell-col x) c))
        (for/fold ([w w]) ([word (in-list (string-split (cell-text x)))]) (max w (min (tw (font-of x) word) (/ avail 3)))))))
  ;; the whole grid, borders and padding included, stays 2px inside the room
  (define inner (max (* cols 8) (- avail 3 (* cols (+ 1 (* 2 pad))))))
  (define sum-nat (for/sum ([w natural]) w))
  (define sum-min (for/sum ([w minimum]) w))
  (define widths
    (cond
      [(<= sum-nat inner) natural]
      [(>= sum-min inner) (for/vector ([b minimum]) (if (zero? b) 0 (max 8 (* b (/ inner sum-min)))))]
      [else
       (define extra (- inner sum-min))
       (define want (for/sum ([a natural] [b minimum]) (- a b)))
       (for/vector ([a natural] [b minimum]) (+ b (if (zero? want) 0 (* extra (/ (- a b) want)))))]))
  (define (span-width x)
    (+ (for/sum ([c (in-range (cell-col x) (min cols (cell-end-col x)))]) (vector-ref widths c))
       (* 2 pad (sub1 (- (min cols (cell-end-col x)) (cell-col x))))
       (sub1 (- (min cols (cell-end-col x)) (cell-col x)))))
  (define lines (for/hash ([x (in-list cells)]) (values x (wrap (font-of x) (cell-text x) (span-width x)))))
  (define heights (make-vector rows lh))
  (for ([x (in-list cells)] #:when (= (cell-end-row x) (add1 (cell-row x))))
    (when (< (cell-row x) rows)
      (vector-set! heights (cell-row x) (max (vector-ref heights (cell-row x)) (* lh (length (hash-ref lines x)))))))
  ;; a merged cell taller than its rows grows the last of them
  (for ([x (in-list cells)] #:when (> (cell-end-row x) (add1 (cell-row x))))
    (define r0 (cell-row x))
    (define r1 (min rows (cell-end-row x)))
    (when (< r0 r1)
      (define have (+ (for/sum ([r (in-range r0 r1)]) (vector-ref heights r)) (* 2 pad (sub1 (- r1 r0))) (sub1 (- r1 r0))))
      (define need (* lh (length (hash-ref lines x))))
      (when (> need have) (vector-set! heights (sub1 r1) (+ (vector-ref heights (sub1 r1)) (- need have))))))
  (tlay widths heights lines lh
        (exact-ceiling (+ 1 (col-x widths cols)))
        (exact-ceiling (+ 1 (row-y heights rows) 4))))

(define (col-x widths c) (for/sum ([k (in-range c)]) (+ 1 (* 2 pad) (vector-ref widths k))))
(define (row-y heights r) (for/sum ([k (in-range r)]) (+ 1 (* 2 pad) (vector-ref heights k))))

;; ---- drawing ------------------------------------------------------------------------------------

;; The grid at (x, y) on g, as laid out for `avail`, its text in `ink`: column headers shaded and bold,
;; row headers bold, empty grid positions outlined.
(define (draw-table! g x y rows cols cells font avail ink)
  (define l (table-layout rows cols cells font avail))
  (define widths (tlay-widths l))
  (define heights (tlay-heights l))
  (define lh (tlay-lh l))
  (define bold (bold-of font))
  (define stroke (token 'stroke))
  (define (rect-of r0 c0 r1 c1)
    (values (+ x (col-x widths c0)) (+ y (row-y heights r0))
            (- (col-x widths c1) (col-x widths c0)) (- (row-y heights r1) (row-y heights r0))))
  (define covered (make-hash))
  (for ([c (in-list cells)])
    (for* ([r (in-range (cell-row c) (min rows (cell-end-row c)))]
           [k (in-range (cell-col c) (min cols (cell-end-col c)))])
      (hash-set! covered (cons r k) #t)))
  (for* ([r (in-range rows)] [c (in-range cols)] #:unless (hash-ref covered (cons r c) #f))
    (define-values (cx cy cw ch) (rect-of r c (add1 r) (add1 c)))
    (stroke-rect! g stroke 1 (+ cx 0.5) (+ cy 0.5) cw ch))
  (for ([c (in-list cells)] #:when (and (< (cell-row c) rows) (< (cell-col c) cols)))
    (define-values (cx cy cw ch) (rect-of (cell-row c) (cell-col c) (min rows (cell-end-row c)) (min cols (cell-end-col c))))
    (when (cell-column-header c) (fill-rect! g (token 'line-highlight) cx cy (add1 cw) (add1 ch)))
    (stroke-rect! g stroke 1 (+ cx 0.5) (+ cy 0.5) cw ch)
    (define f (if (or (cell-column-header c) (cell-row-header c)) bold font))
    (for ([line (in-list (hash-ref (tlay-lines l) c))] [k (in-naturals)])
      (draw-text! g line (+ cx 1 pad) (+ cy 1 pad (* k lh)) f ink))))
