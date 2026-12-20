#lang racket/base
;; Markdown pipe tables on the table model (docs/TABULAR-MODE-DESIGN.md §3.5 and §6). Pure (no GUI, no
;; dependency on rackmac-markdown): it works on lists of cell strings, as rackmac/md-table-model.rkt reads them
;; from the parsed document, and on the text of a table.
;;
;; The model's cell text is what the cell says: `\|` is read as `|` and `<br>` as a line break. Each cell also
;; keeps `(source . text)` in its `extra`, the cell as written (inline Markdown, escapes and all), and is
;; written back as that source for as long as its text is unchanged. So an operation that does not touch a cell
;; cannot change what the cell looks like, and one that does goes through the escaping rule below.
;;
;; Writing is canonical (every column padded to its widest cell, `render-table`, which md-table-model.rkt
;; used to hold and re-exports), except for a table read from text and not changed since: that is written as
;; the text it was read from, so opening and saving a note never reflows a table nobody touched.
(require racket/list racket/string "../../table/model.rkt")
(provide render-table
         markdown-table markdown-table-parts read-markdown-table write-markdown-table
         decode-markdown-cell encode-markdown-cell)

;; ---- cell text ---------------------------------------------------------------------------------

(define br-rx #px"(?i:<br\\s*/?>)")

;; What a cell written as `src` says.
(define (decode-markdown-cell src)
  (define s (if (regexp-match? #rx"\\\\[|]" src) (regexp-replace* #rx"\\\\([|])" src "\\1") src))
  (if (regexp-match? br-rx s) (regexp-replace* br-rx s "\n") s))

;; How a text that has no source of its own is written in a pipe table.
(define (encode-markdown-cell text)
  (define s (if (for/or ([c (in-string text)]) (char=? c #\|)) (string-replace text "|" "\\|") text))
  (if (for/or ([c (in-string s)]) (or (char=? c #\newline) (char=? c #\return)))
      (string-replace (string-replace (string-replace s "\r\n" "<br>") "\n" "<br>") "\r" "<br>")
      s))

;; The cell as written and the text it decoded to. Its own struct, so a cell that came from another format
;; (a CSV token, a Docling object) is never mistaken for Markdown source.
(struct mdsrc (src text))

(define (source-cell src)
  (define text (decode-markdown-cell src))
  (make-cell text #:extra (mdsrc src text)))

(define (cell->source c)
  (define x (cell-extra c))
  (if (and (mdsrc? x) (equal? (mdsrc-text x) (cell-text c)))
      (mdsrc-src x)
      (encode-markdown-cell (cell-text c))))

;; ---- the model ---------------------------------------------------------------------------------

;; header: a list of cell strings as written; rows: lists of the same; aligns: 'left, 'right, 'center or #f
;; for each column. The header is the table's one header row. Every row is as wide as the header.
(define (markdown-table header rows aligns #:meta [meta (hasheq)])
  (make-table #:rows (for/list ([r (in-list (cons header rows))])
                       (for/vector ([s (in-list r)]) (source-cell s)))
              #:columns (length header) #:header-rows 1 #:meta meta
              #:column-props (for/list ([a (in-list aligns)]) (hasheq 'align a))))

;; (values header rows aligns): the table as lists of cell strings, each as written while its text is unchanged.
(define (markdown-table-parts t)
  (define (row i) (for/list ([c (in-range (table-ncols t))]) (cell->source (table-cell t i c))))
  (values (if (> (table-nrows t) 0) (row 0) '())
          (for/list ([i (in-range 1 (table-nrows t))]) (row i))
          (for/list ([c (in-vector (table-columns t))]) (column-align c))))

;; ---- reading a table from text -------------------------------------------------------------------

;; The cells of one line of a pipe table, as written (trimmed of surrounding blanks): a leading and a trailing
;; pipe are optional, `\|` does not split.
(define (split-line line)
  (define s (string-trim line #px"[ \t]+"))
  (define n (string-length s))
  (define start (if (and (> n 0) (char=? (string-ref s 0) #\|)) 1 0))
  (define cells
    (let loop ([i start] [from start] [acc '()])
      (cond
        [(>= i n) (reverse (cons (substring s from n) acc))]
        [(char=? (string-ref s i) #\\) (loop (min n (+ i 2)) from acc)]
        [(char=? (string-ref s i) #\|) (loop (add1 i) (add1 i) (cons (substring s from i) acc))]
        [else (loop (add1 i) from acc)])))
  ;; a trailing pipe leaves one empty piece at the end
  (define trimmed (if (and (pair? cells) (> n 0) (> (length cells) 1) (string=? (last cells) "")
                           (char=? (string-ref s (sub1 n)) #\|))
                      (drop-right cells 1)
                      cells))
  (map (lambda (c) (string-trim c #px"[ \t]+")) trimmed))

(define delimiter-rx #px"^[ \t]*\\|?[ \t]*:?-+:?[ \t]*(?:\\|[ \t]*:?-+:?[ \t]*)*\\|?[ \t]*$")
(define (alignment-of cell)
  (define l (and (> (string-length cell) 0) (char=? (string-ref cell 0) #\:)))
  (define r (and (> (string-length cell) 0) (char=? (string-ref cell (sub1 (string-length cell))) #\:)))
  (cond [(and l r) 'center] [l 'left] [r 'right] [else #f]))

(define (fit cells n)
  (cond [(= (length cells) n) cells]
        [(< (length cells) n) (append cells (make-list (- n (length cells)) ""))]
        [else (take cells n)]))

;; The pipe table that is `text` (its lines, up to a blank line), or #f when it is not one: the delimiter
;; row must follow the header and have as many cells. Rows are cut or padded to the header's width, as GFM
;; does. The table remembers `text` and what it read, to write it back as it was while it is unchanged.
(define (read-markdown-table text)
  (define lines (let ([ls (regexp-split #rx"\r\n|\n|\r" text)])
                  (let loop ([ls ls] [acc '()])
                    (if (or (null? ls) (regexp-match? #px"^\\s*$" (car ls)))
                        (reverse acc)
                        (loop (cdr ls) (cons (car ls) acc))))))
  (and (>= (length lines) 2)
       (regexp-match? delimiter-rx (cadr lines))
       (let* ([header (split-line (car lines))]
              [delims (split-line (cadr lines))])
         (and (pair? header) (= (length header) (length delims))
              (let* ([n (length header)]
                     [rows (for/list ([l (in-list (cddr lines))]) (fit (split-line l) n))]
                     [aligns (map alignment-of delims)]
                     [t (markdown-table header rows aligns)])
                (define key (content-key t))
                (make-markdown-source t text key))))))

(define (content-key t)
  (list (for/list ([c (in-vector (table-columns t))]) (column-align c)) (table-texts t)))

;; The same table with its source remembered (a table's meta is set at construction).
(define (make-markdown-source t text key)
  (define-values (header rows aligns) (markdown-table-parts t))
  (markdown-table header rows aligns #:meta (hasheq 'markdown-source text 'markdown-key key)))

;; ---- writing -----------------------------------------------------------------------------------

;; Pads `s` to `width` under alignment `a`: (values left-spaces right-spaces).
(define (pad-cell s width a)
  (define extra (max 0 (- width (string-length s))))
  (case a
    [(right) (values (make-string extra #\space) "")]
    [(center) (let ([l (quotient extra 2)]) (values (make-string l #\space) (make-string (- extra l) #\space)))]
    [else (values "" (make-string extra #\space))]))

;; A delimiter cell of `w` characters (at least 3, so there's room for a leading and/or trailing
;; `:` and at least one `-`) matching alignment `a`.
(define (delim-cell-text w a)
  (case a
    [(left) (string-append ":" (make-string (sub1 w) #\-))]
    [(right) (string-append (make-string (sub1 w) #\-) ":")]
    [(center) (string-append ":" (make-string (max 1 (- w 2)) #\-) ":")]
    [else (make-string w #\-)]))

;; One rendered row "| c1 | c2 | ... |" whose first character sits at absolute position `pos0` in
;; the text `render-table` is building. Returns the row's own text and, for each cell, the
;; (start . end) span of its real content (never the alignment padding), as absolute positions
;; in that same text -- what every command in md-tables.rkt selects after an edit.
(define (render-row cells widths aligns pos0)
  (for/fold ([text "|"] [pos (add1 pos0)] [spans '()] #:result (values text (reverse spans)))
            ([c (in-list cells)] [w (in-list widths)] [a (in-list aligns)])
    (define-values (lp rp) (pad-cell c w a))
    (define seg (string-append " " lp c rp " |"))
    (define s0 (+ pos 1 (string-length lp)))
    (define s1 (+ s0 (string-length c)))
    (values (string-append text seg) (+ pos (string-length seg)) (cons (cons s0 s1) spans))))

;; Renders `header`/`rows` (each a list of ncols raw cell-text strings) under `aligns` into
;; canonical, column-aligned GFM table text: every column padded to its widest cell (at least 3
;; characters). Returns the text, the header's per-cell content spans, and each row's. Idempotent
;; -- re-rendering the header/rows read back out of its own output reproduces the same text byte
;; for byte -- which is #343's round-trip: aligning an already-aligned table is a no-op.
(define (render-table header rows aligns)
  (define ncols (length aligns))
  (define widths
    (for/list ([i (in-range ncols)])
      (apply max 3 (for/list ([r (in-list (cons header rows))]) (string-length (list-ref r i))))))
  (define delim-cells (for/list ([w (in-list widths)] [a (in-list aligns)]) (delim-cell-text w a)))
  (define-values (header-text header-spans) (render-row header widths aligns 0))
  (define delim-pos (add1 (string-length header-text)))
  (define-values (delim-text delim-spans) (render-row delim-cells widths aligns delim-pos))
  (define-values (rows-text row-spans final-pos)
    (for/fold ([txt ""] [spans '()] [pos (+ delim-pos (string-length delim-text))])
              ([r (in-list rows)])
      (define-values (line-text line-spans) (render-row r widths aligns (add1 pos)))
      (values (string-append txt "\n" line-text) (cons line-spans spans) (+ pos 1 (string-length line-text)))))
  (values (string-append header-text "\n" delim-text rows-text) header-spans (reverse row-spans)))

;; The table as pipe-table text: the text it was read from while nothing has changed, else canonical.
(define (write-markdown-table t)
  (define src (table-meta-ref t 'markdown-source))
  (cond
    [(and src (equal? (content-key t) (table-meta-ref t 'markdown-key))) src]
    [else
     (define-values (header rows aligns) (markdown-table-parts t))
     (define-values (text hs rs) (render-table header rows aligns))
     text]))
