#lang racket/base
;; A pipe table as a grid of cells, and the edits that make it another grid. A cell's words are its content as GFM reads it, so with | for \|, and
;; still with its marks, such as **.
;;
;; What was typed stays as it is but for what changed (Marc's decision for tables in notes): of a cell that is another only its own characters change,
;; and a row that is new or gone leaves the other lines alone. A line without a pipe at both ends is written again when a cell of it changes, as | a | b |:
;; without its first word, a | b would be a row of one cell. When the number of columns changes every line is written again.
;;
;; The lines of a table in a list or a quote have blanks or > before them. table-source takes those away and knows the way back, so that everything
;; else here has a table that stands alone.
(require racket/contract/base racket/list racket/match racket/string "ast.rkt" "inlines.rkt" (only-in "blocks.rkt" parse-blocks) (only-in "../rally/rally/text.rkt" normalize-edits))

(define place/c (or/c #f (list/c exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer?)))
(define grid/c (non-empty-listof (non-empty-listof string?)))
(define alignment/c (or/c 'left 'center 'right #f))
(provide
 (contract-out
  [table-grid (-> table? grid/c)]              ; the head first
  ;; The edits in the document's text, which can be parsed again to that grid, but for blanks at the ends of a cell and line breaks, which a cell cannot
  ;; have. Every row has the same number of cells. alignments: those of the new grid; without them they stay, and a new last column has none.
  [table-grid-edits (->* (document? table? grid/c) (#:alignments (or/c #f (listof alignment/c))) (listof edit?))]
  [new-table (->* (grid/c) ((listof alignment/c) #:line-break string?) string?)]      ; its lines, without a break after the last
  [cell-words-inlines (-> string? exact-nonnegative-integer? (listof inline?))]
  [same-cell? (-> string? string? boolean?)]   ; whether two are written alike
  ;; A table by itself, made from its lines as they stand in a note, from where the head starts to the end of the last row. #f: they are no table.
  [lines->table-source (-> string? (or/c #f table-source?))]
  [table-source? (-> any/c boolean?)]
  [table-source-text (-> table-source? string?)]                  ; the lines it was made from
  [table-source-table (-> table-source? table?)]                  ; its places are those of its own text: these two say where they are in the lines, and back
  [table-source-out (-> table-source? exact-nonnegative-integer? exact-nonnegative-integer?)]
  [table-source-in (-> table-source? exact-nonnegative-integer? exact-nonnegative-integer?)]
  [table-source-between (-> table-source? string?)]              ; what a new line of it starts with
  ;; As table-grid-edits, in the lines. A new line starts as the one below the head does.
  [table-source-edits (->* (table-source? grid/c) (#:alignments (or/c #f (listof alignment/c))) (listof edit?))]
  [blocks-in (-> (listof block?) (listof block?))]                ; these and those in their lists and quotes, in the order they stand
  ;; A place in a cell's words is one in the text, and the other way round: (list row column place), or #f outside every cell.
  [table-place->position (-> table? exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer?)]
  [table-position->place (-> table? exact-nonnegative-integer? place/c)]
  [table-positions->places (-> table? (listof exact-nonnegative-integer?) (listof place/c))]))          ; that of each, for many at once

(define (cell-rows t) (cons (table-head t) (table-rows t)))
(define (table-grid t) (for/list ([row (in-list (cell-rows t))]) (map content row)))
(define (content c) (inline-cell-content (table-cell-inlines c)))

;; ---- places -----------------------------------------------------------------------------------------

(define (table-place->position t row column place)
  (define c (list-ref (list-ref (cell-rows t) row) column))
  (define in (or (for/last ([g (in-list (table-cell-segments c))] #:when (<= (segment-content-start g) place)) g)
                 #f))
  (if in (+ (segment-source-start in) (min (- place (segment-content-start in)) (segment-source-length in))) (block-start c)))
(define (table-position->place t position)
  (for*/first ([(row r) (in-indexed (cell-rows t))] [(c n) (in-indexed row)] #:when (<= (block-start c) position (block-end c)))
    (list r n (place-in-cell c position))))
(define (place-in-cell c position)
  (define in (for/last ([g (in-list (table-cell-segments c))] #:when (<= (segment-source-start g) position)) g))
  (if in (+ (segment-content-start in) (min (- position (segment-source-start in)) (segment-content-length in))) 0))
(define (table-positions->places t positions)
  (define cells (for*/vector ([(row r) (in-indexed (cell-rows t))] [(c n) (in-indexed row)]) (vector c r n)))
  ;; the last cell that starts at the place or before it
  (define (cell-at position)
    (let find ([low 0] [high (vector-length cells)])
      (cond [(= low high) (and (> low 0) (vector-ref cells (sub1 low)))]
            [else (define mid (quotient (+ low high) 2))
                  (if (<= (block-start (vector-ref (vector-ref cells mid) 0)) position) (find (add1 mid) high) (find low mid))])))
  (for/list ([position (in-list positions)])
    (match (cell-at position)
      [(vector c r n) #:when (<= position (block-end c)) (list r n (place-in-cell c position))]
      [_ #f])))

;; ---- writing ----------------------------------------------------------------------------------------

(define (same-cell? a b) (string=? (written a) (written b)))
;; A cell's words as they stand between two pipes. A | that has a \ before it already is one that was typed as in a file.
(define (written words)
  (define line (string-trim (regexp-replace* #px"[\r\n]+" words " ")))
  (regexp-replace* #rx"\\\\.|[|]" line (lambda (found) (if (string=? found "|") "\\|" found))))
(define (row-line cells [more #f])
  (string-append "|" (string-append* (for/list ([c (in-list cells)]) (let ([w (written c)]) (if (string=? w "") "  |" (string-append " " w " |")))))
                 (if more (string-append more "|") "")))
(define (delimiter-line alignments)
  (string-append "|" (string-append* (for/list ([a (in-list alignments)]) (case a [(left) " :-- |"] [(center) " :-: |"] [(right) " --: |"] [else " --- |"])))))
(define (new-table grid [alignments (map (lambda (_) #f) (first grid))] #:line-break [break "\n"])
  (string-join (list* (row-line (first grid)) (delimiter-line alignments) (map row-line (rest grid))) break))

(define (table-grid-edits doc t grid #:alignments [alignments #f])
  (define text (document-text doc))
  (define lines (lines-of text (block-start t) (block-end t)))       ; (cons from to) each: the head, the line under it, the rows
  (define break (if (regexp-match? #rx"^\r\n" text (cdr (first lines))) "\r\n" "\n"))
  (define old (table-grid t))
  (define columns (length (table-alignments t)))
  (define pipes (map token-start (filter (lambda (k) (eq? (token-role k) 'table-pipe)) (block-tokens t))))
  (define (edit-row cells old-cells new-cells line)
    (define at (filter (lambda (p) (<= (car line) p (cdr line))) pipes))
    (define whole? (and (pair? at) (= (first at) (past-blanks text (car line) (cdr line))) (= (add1 (last at)) (before-blanks text (car line) (cdr line)))
                        (> (length at) columns)))        ; a pipe at both ends, and no cell that is not there
    (define changed (filter values (for/list ([c (in-list cells)] [a (in-list old-cells)] [b (in-list new-cells)]) (and (not (same-cell? a b)) (cons c b)))))
    (cond
      [(null? changed) '()]
      [whole? (for/list ([change (in-list changed)]) (edit-cell text (car change) (written (cdr change))))]
      [else
       (define first-pipe? (and (pair? at) (= (first at) (past-blanks text (car line) (cdr line)))))
       (define between (if first-pipe? (rest at) at))
       ;; what is after the last column shows nowhere, and is not lost either
       (define more (and (>= (length between) columns)
                         (let ([from (add1 (list-ref between (sub1 columns)))] [to (before-blanks text (car line) (cdr line))])
                           (and (< from to) (string-trim (substring text from to) "|" #:left? #f)))))
       (list (edit (past-blanks text (car line) (cdr line)) (cdr line) (row-line new-cells more)))]))
  (define edits
    (cond
      [(= (length (first grid)) columns)
       (define all-cells (cell-rows t))
       (define rows (rest lines))              ; without the head; the line under it is first, so that a row is put after something
       (define-values (before after) (common (rest old) (rest grid)))
       (define gone (drop-right (drop (rest old) before) after))
       (define come (drop-right (drop (rest grid) before) after))
       (define kept (min (length gone) (length come)))
       (append
        (edit-row (first all-cells) (first old) (first grid) (first lines))
        (if (and alignments (not (equal? alignments (table-alignments t))))
            (list (edit (past-blanks text (car (first rows)) (cdr (first rows))) (cdr (first rows)) (delimiter-line alignments)))
            '())
        (for/list ([i (in-range before (+ before kept))])
          (edit-row (list-ref all-cells (add1 i)) (list-ref old (add1 i)) (list-ref grid (add1 i)) (list-ref rows (add1 i))))
        (for/list ([i (in-range (+ before kept) (+ before (length gone)))])
          (edit (cdr (list-ref rows i)) (cdr (list-ref rows (add1 i))) ""))
        (let ([new (drop come kept)] [at (cdr (list-ref rows (+ before kept)))])
          (if (null? new) '() (edit at at (string-append* (map (lambda (r) (string-append break (row-line r))) new))))))]
      [else
       (define its (or alignments (for/list ([_ (in-list (first grid))] [i (in-naturals)]) (and (< i columns) (list-ref (table-alignments t) i)))))
       (list (narrowed text (edit (car (first lines)) (cdr (last lines)) (new-table grid its #:line-break break))))]))
  (normalize-edits text (sort (flatten edits) < #:key edit-start)))

;; Without what is the same at both ends, so that what stands for the table in a view of it stays there.
(define (narrowed text e)
  (match-define (edit from to new) e)
  (define most (min (- to from) (string-length new)))
  (define front (or (for/first ([i (in-range most)] #:unless (char=? (string-ref text (+ from i)) (string-ref new i))) i) most))
  (define back (or (for/first ([i (in-range (- most front))] #:unless (char=? (string-ref text (- to i 1)) (string-ref new (- (string-length new) i 1)))) i) (- most front)))
  (edit (+ from front) (- to back) (substring new front (- (string-length new) back))))

;; Only what is another between what is the same at both ends, so that typing is an insertion.
(define (edit-cell text c new)
  (define-values (from to) (values (block-start c) (block-end c)))
  (define old (substring text from to))
  (define (blank-at? i) (memv (string-ref text i) '(#\space #\tab)))
  (cond
    [(and (= from to) (blank-at? (- from 1)) (blank-at? (- from 2))) (edit (sub1 from) (sub1 from) new)]      ; one of the two blanks stays on each side
    [(= from to) (edit from from (string-append (if (blank-at? (sub1 from)) "" " ") new (if (blank-at? from) "" " ")))]
    [else
     (define end? (and (regexp-match? #rx"\\\\$" new) (not (blank-at? to))))     ; a \ right before the pipe would make it one of the cell's
     (define most (min (string-length old) (string-length new)))
     (define start (or (for/first ([i (in-range most)] #:unless (char=? (string-ref old i) (string-ref new i))) i) most))
     (define back (or (for/first ([i (in-range (- most start))]
                                  #:unless (char=? (string-ref old (- (string-length old) i 1)) (string-ref new (- (string-length new) i 1)))) i)
                      (- most start)))
     (if end?
         (edit from to (string-append new " "))
         (edit (+ from start) (- to back) (substring new start (- (string-length new) back))))]))

;; How many rows are the same at the start, and at the end of what is left.
(define (common a b)
  (define (same? x y) (andmap same-cell? x y))
  (define (run a b) (for/fold ([n 0]) ([x (in-list a)] [y (in-list b)]) #:break (not (same? x y)) (add1 n)))
  (cond [(= (length a) (length b)) (values 0 0)]       ; then each is the one that stands where it was
        [else (define before (run a b))
              (values before (run (reverse (drop a before)) (reverse (drop b before))))]))

;; ---- in a list or a quote ---------------------------------------------------------------------------

;; lines: a vector, for each line where it starts and ends in doc's text, and where its start is in `text`. between: what a new line starts with.
(struct table-source (text doc table lines between))
(struct line-at (own end there))
(define (lines->table-source text)
  (define-values (kept lines between _own _there)
    (for/fold ([kept '()] [lines '()] [between ""] [own 0] [there 0] #:result (values (reverse kept) (reverse lines) between own there))
              ([line (in-list (regexp-match* #rx"[^\n]*\n|[^\n]+$" text))] [i (in-naturals)])
      ;; a row that starts with > would be no row of this table
      (define before (if (zero? i) "" (first (regexp-match #px"^[ \t>]*" line))))
      (define its (substring line (string-length before)))
      (values (cons its kept) (cons (line-at own (+ own (string-length its)) (+ there (string-length before))) lines) (if (= i 1) before between)
              (+ own (string-length its)) (+ there (string-length line)))))
  (define doc (parse-blocks (string-append* kept) #:extensions all-extensions))
  (define blocks (document-children doc))
  (and (= (length blocks) 1) (table? (first blocks)) (table-source text doc (first blocks) (list->vector lines) between)))
(define (table-source-out s place)
  (define its (last-line-before s line-at-own place))
  (+ (line-at-there its) (- place (line-at-own its))))
(define (table-source-in s place)
  (define its (last-line-before s line-at-there place))
  (min (+ (line-at-own its) (- place (line-at-there its))) (line-at-end its)))       ; one in what was taken away is at the start of its line
;; The last line that starts at the place or before it; the first one starts at 0 in both.
(define (last-line-before s start place)
  (define lines (table-source-lines s))
  (let find ([low 0] [high (vector-length lines)])       ; the one at low does, and none from high on
    (define mid (quotient (+ low high) 2))
    (cond [(= mid low) (vector-ref lines low)]
          [(<= (start (vector-ref lines mid)) place) (find mid high)]
          [else (find low mid)])))
(define (table-source-edits s grid #:alignments [alignments #f])
  (define (with-between new) (string-replace new "\n" (string-append "\n" (table-source-between s))))
  (for/list ([e (in-list (table-grid-edits (table-source-doc s) (table-source-table s) grid #:alignments alignments))])
    (edit (table-source-out s (edit-start e)) (table-source-out s (edit-end e)) (with-between (edit-text e)))))

(define (blocks-in blocks)
  (append* (for/list ([b (in-list blocks)])
             (cons b (cond [(block-quote? b) (blocks-in (block-quote-children b))]
                           [(list-block? b) (blocks-in (list-block-children b))]
                           [(list-item? b) (blocks-in (list-item-children b))]
                           [else '()])))))

(define (lines-of text from to)
  (let loop ([start from])
    (define end (or (for/first ([i (in-range start to)] #:when (memv (string-ref text i) '(#\newline #\return))) i) to))
    (define next (cond [(>= end to) to] [(regexp-match? #rx"^\r\n" text end) (+ end 2)] [else (add1 end)]))
    (cons (cons start end) (if (< next to) (loop next) '()))))
(define (past-blanks text from to) (or (for/first ([i (in-range from to)] #:unless (memv (string-ref text i) '(#\space #\tab))) i) to))
(define (before-blanks text from to) (or (for/first ([i (in-range to from -1)] #:unless (memv (string-ref text (sub1 i)) '(#\space #\tab))) i) from))

;; ---- what is in a cell ------------------------------------------------------------------------------

;; The inlines of a cell's words, with their places in a text where the words start at a place.
(define (cell-words-inlines words at)
  (relocate-inlines (parse-inlines words (hash) (inline-options all-extensions 'table-cell '() '())) (list (segment 0 (string-length words) at (string-length words)))))
