#lang racket/base
;; A Docling table drawn as a grid (docling-view.rkt, docs/DOCLING-MODE-DESIGN.md): one cell per
;; table cell at its grid offsets, merged cells spanning their rows and columns, column headers
;; shaded and bold and row headers bold (Word's Table Grid with a header row, §11.2), text wrapped
;; inside its cell in the document's own font (a line break in a cell starts a new line), and
;; columns as wide as their text needs, narrowed in proportion when the table is wider than the
;; page; a column with no text at all (a converted HTML table's spacer) only as wide as its padding.
;;
;; The grid always fits the line it is on: text% breaks a snip that overflows its line at a
;; word break in the snip's text, which would turn the table back into plain text. So when even
;; the columns' longest words do not fit, the columns shrink further and long words break. The
;; line is the editor's maximum width less the paragraph's left margin (`indent`, which the view
;; sets): text% measures a line from the editor's padding, not from the margin, so the x a snip
;; is given while lines are being broken is not where it will be drawn.
;;
;; The snip stands for the table's text (doc-text.rkt `source-snip<%>`): its text is the cells,
;; tab-separated, a line per row, so Find, Copy, Word Count and spell checking see the words.
;; Its grapheme count is 1, so the caret steps over it whole, like a checkbox.
(require racket/class racket/gui/base racket/list racket/string
         "doc-text.rkt" "docling/model.rkt"
         (rename-in "ui/tokens.rkt" [token color-token]))
(provide table-snip% table-plain-text)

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

(define table-snip-class
  (let ([c (make-object snip-class%)])
    (send c set-classname "rackmac:docling-table")
    (send c set-version 1)
    c))

(define pad 6)                         ; inside each cell, every side
(define min-col 28)                    ; px: no column narrower than this
(define fallback-width 640)            ; when the editor has no maximum width

(define table-snip%
  (class* snip% (source-snip<%>)
    (init-field rows cols cells [indent 0])
    ;; Its paragraph's left margin changed (Show Structure adds or removes the gutter).
    (define/public (set-indent! i) (set! indent i) (set! cache-key #f))
    (define text (table-plain-text rows cols cells))
    (super-new)
    (send this set-snipclass table-snip-class)
    (send this set-char-and-grapheme-count (string-length text) 1)

    ;; ---- text ---------------------------------------------------------------------------
    (define n (string-length text))
    (define/override (get-text offset num [flattened? #f])
      (substring text (min n (max 0 offset)) (min n (max 0 (+ offset (max 0 num))))))
    (define/override (grapheme-position i [end? #f]) (if (<= i 0) 0 n))
    (define/override (position-grapheme i) (if (< i n) 0 1))
    (define/override (copy)
      (define c (new table-snip% [rows rows] [cols cols] [cells cells] [indent indent]))
      (send c set-style (send this get-style))
      c)
    (define/override (split pos first second)
      (set-box! first (make-object string-snip% (substring text 0 pos)))
      (set-box! second (make-object string-snip% (substring text pos))))

    ;; ---- layout -------------------------------------------------------------------------
    ;; Cached per available width and font: #(widths heights wrapped-lines line-height).
    (define cache-key #f)
    (define cache #f)

    (define (fonts)
      (define f (send (send this get-style) get-font))
      (values f (make-font #:size (send f get-size) #:face (send f get-face) #:family (send f get-family)
                           #:style (send f get-style) #:weight 'bold #:size-in-pixels? (send f get-size-in-pixels))))

    (define (available-width)
      (define admin (send this get-admin))
      (define ed (and admin (send admin get-editor)))
      (define mw (and ed (send ed get-max-width)))
      (max (* 4 min-col) (- (if (real? mw) mw fallback-width) indent 2)))

    (define (layout dc avail)
      (define-values (font bold) (fonts))
      (define key (list avail (send font get-size)))
      (unless (equal? key cache-key)
        (set! cache-key key)
        (set! cache (compute dc font bold avail)))
      cache)

    (define (text-width dc font s)
      (define-values (w h d a) (send dc get-text-extent s font))
      w)

    ;; A word wider than the cell is broken into pieces that fit (at least one character each).
    (define (pieces dc font word width)
      (if (<= (text-width dc font word) width)
          (list word)
          (let loop ([k 1])
            (cond
              [(>= k (string-length word)) (list word)]
              [(> (text-width dc font (substring word 0 (add1 k))) width)
               (cons (substring word 0 k) (pieces dc font (substring word k) width))]
              [else (loop (add1 k))]))))
    (define (wrap dc font s width)
      (append* (for/list ([line (in-list (string-split s "\n" #:trim? #f))]) (wrap-line dc font line width))))
    (define (wrap-line dc font s width)
      (define words (append* (for/list ([w (in-list (string-split s))]) (pieces dc font w width))))
      (cond
        [(null? words) '("")]
        [else
         (let loop ([ws (cdr words)] [line (car words)] [acc '()])
           (cond
             [(null? ws) (reverse (cons line acc))]
             [else
              (define candidate (string-append line " " (car ws)))
              (if (<= (text-width dc font candidate) width)
                  (loop (cdr ws) candidate acc)
                  (loop (cdr ws) (car ws) (cons line acc)))]))]))

    (define (compute dc font bold avail)
      (define (font-of x) (if (or (cell-column-header x) (cell-row-header x)) bold font))
      (define-values (lw lh ld la) (send dc get-text-extent "Xg" font))
      (define single (filter (lambda (x) (= (cell-end-col x) (add1 (cell-col x)))) cells))
      ;; a column no cell with text covers
      (define (empty-col? c)
        (not (for/or ([x (in-list cells)])
               (and (<= (cell-col x) c) (< c (cell-end-col x)) (not (string=? (string-trim (cell-text x)) ""))))))
      (define (floor-of c) (if (empty-col? c) 0 min-col))
      (define natural
        (for/vector ([c (in-range cols)])
          (for/fold ([w (floor-of c)]) ([x (in-list single)] #:when (= (cell-col x) c))
            (for/fold ([w w]) ([line (in-list (string-split (cell-text x) "\n"))])
              (max w (text-width dc (font-of x) line))))))
      (define minimum
        (for/vector ([c (in-range cols)])
          (for/fold ([w (floor-of c)]) ([x (in-list single)] #:when (= (cell-col x) c))
            (for/fold ([w w]) ([word (in-list (string-split (cell-text x)))])
              (max w (min (text-width dc (font-of x) word) (/ avail 3)))))))
      ;; the whole grid, borders and padding included, stays 2px inside the line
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
           (for/vector ([a natural] [b minimum])
             (+ b (if (zero? want) 0 (* extra (/ (- a b) want)))))]))
      (define (span-width x)
        (+ (for/sum ([c (in-range (cell-col x) (min cols (cell-end-col x)))]) (vector-ref widths c))
           (* 2 pad (sub1 (- (min cols (cell-end-col x)) (cell-col x))))
           (sub1 (- (min cols (cell-end-col x)) (cell-col x)))))
      (define lines (for/hash ([x (in-list cells)]) (values x (wrap dc (font-of x) (cell-text x) (span-width x)))))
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
          (when (> need have)
            (vector-set! heights (sub1 r1) (+ (vector-ref heights (sub1 r1)) (- need have))))))
      (vector widths heights lines lh))

    (define (col-x widths c) (for/sum ([k (in-range c)]) (+ 1 (* 2 pad) (vector-ref widths k))))
    ;; Each column's drawn width, padding included, as laid out on `dc` (for tests and measuring).
    (define/public (column-widths dc)
      (for/list ([w (in-vector (vector-ref (layout dc (available-width)) 0))]) (+ (* 2 pad) w)))
    (define (row-y heights r) (for/sum ([k (in-range r)]) (+ 1 (* 2 pad) (vector-ref heights k))))

    (define/override (get-extent dc x y [w #f] [h #f] [descent #f] [space #f] [lspace #f] [rspace #f])
      (define l (layout dc (available-width)))
      (when w (set-box! w (+ 1 (col-x (vector-ref l 0) cols))))
      (when h (set-box! h (+ 1 (row-y (vector-ref l 1) rows) 4)))
      (when descent (set-box! descent 4))
      (when space (set-box! space 0))
      (when lspace (set-box! lspace 0))
      (when rspace (set-box! rspace 0)))

    ;; ---- drawing ------------------------------------------------------------------------
    (define/override (draw dc x y left top right bottom dx dy draw-caret)
      (define l (layout dc (available-width)))
      (define widths (vector-ref l 0))
      (define heights (vector-ref l 1))
      (define lines (vector-ref l 2))
      (define lh (vector-ref l 3))
      (define-values (font bold) (fonts))
      (define old-pen (send dc get-pen))
      (define old-brush (send dc get-brush))
      (define old-font (send dc get-font))
      (define old-fg (send dc get-text-foreground))
      (define fg (send (send this get-style) get-foreground))
      (define (rect-of r0 c0 r1 c1)
        (values (+ x (col-x widths c0)) (+ y (row-y heights r0))
                (- (col-x widths c1) (col-x widths c0)) (- (row-y heights r1) (row-y heights r0))))
      (define covered (make-hash))
      (for ([x (in-list cells)])
        (for* ([r (in-range (cell-row x) (min rows (cell-end-row x)))]
               [c (in-range (cell-col x) (min cols (cell-end-col x)))])
          (hash-set! covered (cons r c) #t)))
      (send dc set-pen (color-token 'stroke) 1 'solid)
      ;; empty grid positions first, then the cells
      (send dc set-brush "white" 'transparent)
      (for* ([r (in-range rows)] [c (in-range cols)] #:unless (hash-ref covered (cons r c) #f))
        (define-values (cx cy cw ch) (rect-of r c (add1 r) (add1 c)))
        (send dc draw-rectangle cx cy (add1 cw) (add1 ch)))
      (for ([x (in-list cells)] #:when (and (< (cell-row x) rows) (< (cell-col x) cols)))
        (define-values (cx cy cw ch) (rect-of (cell-row x) (cell-col x)
                                              (min rows (cell-end-row x)) (min cols (cell-end-col x))))
        (if (cell-column-header x)
            (send dc set-brush (color-token 'line-highlight) 'solid)
            (send dc set-brush "white" 'transparent))
        (send dc draw-rectangle cx cy (add1 cw) (add1 ch))
        (send dc set-font (if (or (cell-column-header x) (cell-row-header x)) bold font))
        (send dc set-text-foreground fg)
        (for ([line (in-list (hash-ref lines x))] [k (in-naturals)])
          (send dc draw-text line (+ cx 1 pad) (+ cy 1 pad (* k lh)))))
      (send dc set-pen old-pen)
      (send dc set-brush old-brush)
      (send dc set-font old-font)
      (send dc set-text-foreground old-fg))))
