#lang racket/base
;; A sheet as it is shown: what a CSV text and a sheet of a workbook both become. Immutable, and sparse: only rows and cells that
;; have something are there, so a cell in the last corner costs one cell.
;;
;; Rows and columns count from 0 and leave out the hidden ones; row-number and column-number say which of the file they are.
(require racket/contract/base racket/dict racket/list racket/string "formula.rkt" "number-format.rkt")
(define index/c exact-nonnegative-integer?)
(define kind/c (or/c 'text 'number 'ymd 'dmy 'mdy))      ; the last three: days, by what comes first
(define color/c (or/c #f string?))        ; "#rrggbb"
(define border-kinds '(thin medium dashed dotted thick double hair mediumDashed dashDot mediumDashDot dashDotDot mediumDashDotDot slantDashDot))
(define border-kind/c (apply or/c border-kinds))
(provide
 ;; Without contracts, as Rally's grid has its own: there are millions of cells, and their fields are read for each one that is drawn. A contract's
 ;; struct would also wrap each, which an authentic one refuses. What the fields are is said below, at the structs.
 (struct-out rulebook) (struct-out cell) (struct-out line) (except-out (struct-out sheet) whole-sheet) (struct-out placed-chart) (struct-out placed-picture)
 make-sheet     ; the only way to make one: what it does not say is as in an empty sheet, so that a new field breaks none of them
 (contract-out
  [struct look ([format number-format?] [bold? boolean?] [italic? boolean?] [underline? boolean?] [strike? boolean?] [size (or/c #f real?)]
                [color color/c] [fill color/c] [align (or/c #f 'start 'center 'end)] [vertical (or/c 'top 'center 'bottom)] [wrap? boolean?]
                [borders (listof border?)] [font (or/c #f (cons/c string? (>/c 0)))])]
  [struct border ([side (or/c 'left 'right 'top 'bottom)] [color color/c] [kind border-kind/c])]
  [border-kinds (listof symbol?)]                                             ; as Excel's files name them, in the order of the numbers that its old files have, from 1
  [plain-look look?]
  [struct merge ([top index/c] [left index/c] [bottom index/c] [right index/c])]
  [make-merges (-> (listof merge?) merges?)]
  [no-merges merges?]
  [merges? (-> any/c boolean?)]
  [merges-in (-> merges? index/c index/c index/c index/c (listof merge?))]     ; those that touch top left bottom right
  [width->pixels (-> real? real?)]                                            ; of a column's width as Excel's files say it, in characters
  [pixels->width (-> real? inexact-real?)]
  [height->pixels (-> real? real?)]                                           ; of a row's, in points
  [cell-at (-> sheet? index/c index/c (or/c #f cell?))]
  [for-cells (-> sheet? index/c index/c index/c index/c (-> index/c cell? any) void?)]      ; those that are in top left bottom right, each with its row, in order
  [look-of (-> sheet? (or/c #f cell?) look?)]
  [look-at (-> sheet? index/c index/c (or/c #f cell?) look?)]                 ; of a place, whose cell it is given: the row's or the column's when there is none
  [borders-at (-> sheet? index/c index/c look? (listof border?))]             ; of a place, whose look it is given: merged cells have at the first of them those round all
  [cell-shown (-> sheet? (or/c #f cell?) (values string? color/c))]           ; the text, and the colour that its number format gives
  [cell-text (-> sheet? index/c index/c string?)]
  [cell-fitted (-> sheet? cell? (-> string? any/c) (or/c #f string?))]        ; the text of a number where not every text fits: General leaves out decimals. #f when nothing fits
  [cell-content (-> sheet? index/c index/c string?)]                          ; what is behind the text: a formula, or the value itself
  [cell-align (-> sheet? (or/c #f cell?) (or/c 'start 'center 'end))]
  [row-number (-> sheet? index/c index/c)]
  [column-number (-> sheet? index/c index/c)]
  [visible-index (-> vector? index/c index/c)]                                ; where a row or column of the file shows, given the hidden ones
  [without-rows (-> sheet? (listof index/c) sheet?)]                          ; the sheet with these rows hidden too, which are numbers of the file, in order
  [with-hidden (-> sheet? (listof index/c) (listof index/c) sheet?)]          ; a file's sheet without these rows and columns, which keeps the one with all of them as its whole
  [with-hidden-sheets (-> (listof sheet?) exact-nonnegative-integer? (listof sheet?))]     ; says that the file has so many more
  [with-kinds (-> sheet? (hash/c index/c kind/c #:immutable #t #:flat? #t) sheet?)]
  [without-columns (-> sheet? (listof index/c) sheet?)]
  [with-cells (-> sheet? (hash/c index/c (hash/c index/c (or/c #f cell?) #:immutable #t #:flat? #t) #:immutable #t #:flat? #t) sheet?)]     ; row -> column -> its cell now, or #f for none
  [range-text (-> sheet? index/c index/c index/c index/c string?)]            ; tabs between cells, a line break after each row but the last
  [range-html (-> sheet? index/c index/c index/c index/c string?)]            ; the same as a table, for programs that take one
  ;; The next cell after a place, or before it, whose text has these words: (cons row column); #f when there is none; or, when it has looked at
  ;; so many cells, (vector row column), the place to go on from. A place's column may be just outside the sheet.
  [search (->* (sheet? string? #:from (cons/c index/c exact-integer?)) (#:case? boolean? #:whole? boolean? #:column (or/c #f index/c) #:back? boolean? #:cells exact-positive-integer?)
               (or/c #f (cons/c index/c index/c) (vector/c index/c index/c)))]))

;; value: a string, a number, or a symbol for what is neither: 'TRUE, 'FALSE or an error such as '|#N/A|. #f for a cell that has only a look. style: the index of its look
;; in the sheet's looks. formula: without the =.
(struct cell (column value style formula) #:authentic)
(struct line (row cells) #:authentic)     ; cells in the order of their columns
;; size: a factor of the sheet's usual size, or #f. align: #f when the value decides. borders: of the sides that have one; a border's color is #f for that of ordinary text. font: the name that the file says, and
;; the size in points; #f where it says none.
(struct look (format bold? italic? underline? strike? size color fill align vertical wrap? borders font) #:transparent)
(struct border (side color kind) #:transparent)
(define plain-look (look general-format #f #f #f #f #f #f #f #f 'bottom #f '() #f))
(struct merge (top left bottom right) #:transparent)
;; lines: in order. rows, columns: up to the last that has something. widths, heights: in pixels, of those that have their own. hidden-rows,
;; hidden-columns: numbers in the file, in order. row-looks, column-looks: the style of whole ones, for places without a cell. most-rows, most-columns:
;; how far the sheet can be shown empty. notes: what of the file is not shown here, for the person.
;; charts: placed-charts, from the top. comments: those of comments.rkt. filters: the file's own, as in file-filter.rkt. tables: its Excel tables, as in calculate.rkt; both count as the file does. whole: the sheet with its hidden rows and columns
;; too, when it is one of a workbook that shows, or of another file that has some; or #f. kinds: column -> the kind that a person gave it, for those that have one: of the texts in it, for comparing them.
(struct sheet (name lines rows columns looks widths heights width height row-looks column-looks most-rows most-columns frozen-rows frozen-columns
               hidden-rows hidden-columns merges date1904? notes charts pictures kinds comments filters tables whole rules rulebook grid-lines?)
  #:authentic #:constructor-name whole-sheet)
;; grid-lines?: whether the file has lines shown between the cells.
;; rules: what the file allows in its cells, as in allowed.rkt. rulebook: the same as it can be asked, of a sheet of a workbook that shows; or #f.
;; Each is a procedure of a row and a column of the file. lists?: whether there is a list to choose from. choices: (list what-shows what-is-typed-for-it) for each of
;; its values. prompt: what the file says at the cell, or #f. broken: #f when what is in the cell is allowed, or the words of the answer.
(struct rulebook (lists? choices prompt broken))
;; Nothing is hidden yet: without-rows and without-columns do that.
(define (make-sheet name lines rows columns looks
                    #:widths [widths (hasheqv)] #:heights [heights (hasheqv)] #:width [width 100] #:height [height 24]
                    #:row-looks [row-looks (hasheqv)] #:column-looks [column-looks (hasheqv)] #:most-rows [most-rows rows] #:most-columns [most-columns columns]
                    #:frozen-rows [frozen-rows 0] #:frozen-columns [frozen-columns 0] #:merges [merges no-merges] #:date1904? [date1904? #f]
                    #:notes [notes '()] #:charts [charts '()] #:pictures [pictures '()] #:filters [filters '()] #:tables [tables '()] #:rules [rules '()]
                    #:grid-lines? [grid-lines? #t])
  (whole-sheet name lines rows columns looks widths heights width height row-looks column-looks most-rows most-columns frozen-rows frozen-columns
         (vector) (vector) merges date1904? notes charts pictures (hasheqv) '() filters tables #f rules #f grid-lines?))

;; chart: as in chart.rkt, or a string that says why it is not shown. row, column: the cell that it begins in. width, height: in pixels.
;; id: which of the things on its sheet it is, for taking it away; #f where that cannot be done.
(struct placed-chart (chart row column width height id) #:transparent)
;; picture: the bytes of its file, or a string that says why it is not shown. words: what it shows, for who cannot see it, or "". crop: what is cut off at the left, the top, the right
;; and the bottom, as parts of the whole, or #f; width and height are of what is left. The rest as for a chart.
(struct placed-picture (picture words row column width height crop) #:transparent)

;; ---- sizes -------------------------------------------------------------------------------------------

;; Excel's measures are for Calibri at 11 points. Rackmac's font is wider and its lines are higher. A width's characters come with a margin that is the same for
;; every width: without it five digits are cut where Excel shows them, and what is left reads as another number. Under one character it shrinks to nothing.
(define-values (character-pixels margin-pixels narrowest) (values 8 8 4))
(define (width->pixels w)
  (max narrowest (min 2000 (inexact->exact (round (if (< w 1) (* w (+ character-pixels margin-pixels)) (+ (* w character-pixels) margin-pixels)))))))
(define (pixels->width p)
  (define one (+ character-pixels margin-pixels))
  (exact->inexact (if (< p one) (/ p one) (/ (- p margin-pixels) character-pixels))))
(define (height->pixels h) (max 10 (min 1000 (round (* 8/5 h)))))

;; ---- merged ranges -----------------------------------------------------------------------------------

;; By blocks of rows, as a view asks for those of the rows in view. The very tall ones are in a list, or they would be in thousands of blocks.
(struct merges (blocks tall))
(define block 64)
(define tallest 32)     ; blocks
(define (make-merges all)
  (define-values (blocks tall)
    (for/fold ([blocks (hasheqv)] [tall '()]) ([m (in-list all)])
      (define-values (first last) (values (quotient (merge-top m) block) (quotient (merge-bottom m) block)))
      (if (> (- last first) tallest)
          (values blocks (cons m tall))
          (values (for/fold ([blocks blocks]) ([b (in-inclusive-range first last)]) (hash-update blocks b (lambda (ms) (cons m ms)) '())) tall))))
  (merges blocks tall))
(define no-merges (merges (hasheqv) '()))
(define (merges-in its top left bottom right)
  (define (touches? m) (and (<= (merge-top m) bottom) (<= top (merge-bottom m)) (<= (merge-left m) right) (<= left (merge-right m))))
  (define-values (first last) (values (quotient top block) (quotient bottom block)))
  (define blocks (merges-blocks its))
  (append (filter touches? (merges-tall its))
          (if (> (- last first) (hash-count blocks))
              (for*/list ([(b ms) (in-hash blocks)] #:when (<= first b last) [m (in-list ms)] #:when (and (touches? m) (here? m b first))) m)
              (for*/list ([b (in-inclusive-range first last)] [m (in-list (hash-ref blocks b '()))] #:when (and (touches? m) (here? m b first))) m))))
;; One that is in several blocks counts in the first of them that is asked about.
(define (here? m b first) (= b (max first (quotient (merge-top m) block))))

;; ---- finding a cell ---------------------------------------------------------------------------------

;; The place in v, ordered by key, of the first whose key is at least k.
(define (place-of v k key)
  (let find ([low 0] [high (vector-length v)])
    (if (= low high)
        low
        (let ([middle (quotient (+ low high) 2)])
          (if (< (key (vector-ref v middle)) k) (find (add1 middle) high) (find low middle))))))
(define (found-in v k key)
  (define n (vector-length v))
  (define (at i) (and (< i n) (let ([x (vector-ref v i)]) (and (= (key x) k) x))))
  (or (at k) (at (place-of v k key))))     ; where nothing is left out, it is at its own index
(define (cell-at s r c)
  (define l (found-in (sheet-lines s) r line-row))
  (and l (found-in (line-cells l) c cell-column)))

(define (for-cells s top left bottom right proc)
  (define lines (sheet-lines s))
  (for ([i (in-range (place-of lines top line-row) (vector-length lines))])
    (define l (vector-ref lines i))
    #:break (> (line-row l) bottom)
    (define cells (line-cells l))
    (for ([j (in-range (place-of cells left cell-column) (vector-length cells))])
      (define c (vector-ref cells j))
      #:break (> (cell-column c) right)
      (proc (line-row l) c))))

(define (look-of s c)
  (define looks (sheet-looks s))
  (define i (if c (cell-style c) 0))
  (if (< i (vector-length looks)) (vector-ref looks i) plain-look))

(define (look-at s r c found)
  (if found
      (look-of s found)
      (let ([looks (sheet-looks s)] [i (hash-ref (sheet-row-looks s) r (lambda () (hash-ref (sheet-column-looks s) c 0)))])
        (if (< i (vector-length looks)) (vector-ref looks i) plain-look))))

;; A file keeps the line at the right of merged cells with the last of them, and the line below with the lowest.
(define (borders-at s r c l)
  (define m (and (not (eq? (sheet-merges s) no-merges))
                 (for/first ([m (in-list (merges-in (sheet-merges s) r c r c))] #:when (and (= (merge-top m) r) (= (merge-left m) c))) m)))
  (cond
    [m
     (define (line side row column)
       (for/first ([its (in-list (list (look-at s row column (cell-at s row column)) l))] #:when (side-of its side)) (side-of its side)))
     (filter values (list (side-of l 'left) (line 'right r (merge-right m)) (side-of l 'top) (line 'bottom (merge-bottom m) c)))]
    [else (look-borders l)]))
(define (side-of l side) (findf (lambda (b) (eq? (border-side b) side)) (look-borders l)))

;; The number in the file of what shows at i, and back. Each hidden one before it moves it by one.
(define (file-number hidden i)
  (define n (vector-length hidden))
  (let find ([low 0] [high n])      ; how many of the hidden come before it
    (if (= low high)
        (+ i low)
        (let ([middle (quotient (+ low high) 2)])
          (if (<= (- (vector-ref hidden middle) middle) i) (find (add1 middle) high) (find low middle))))))
(define (row-number s r) (file-number (sheet-hidden-rows s) r))
(define (column-number s c) (file-number (sheet-hidden-columns s) c))
(define (visible-index hidden number) (- number (place-of hidden number values)))

;; ---- another sheet from one ---------------------------------------------------------------------------

(define (without-rows s rows)
  (define away (list->vector (sort (remove-duplicates (append (vector->list (sheet-hidden-rows s)) rows)) <)))
  (define gone (for/hasheqv ([r (in-vector away)]) (values r #t)))
  (define (gone? r) (hash-ref gone (row-number s r) #f))
  (define (now r) (visible-index away (row-number s r)))
  (define (by-row h) (for/hasheqv ([(r v) (in-hash h)] #:unless (gone? r)) (values (now r) v)))
  (define merges
    (if (eq? (sheet-merges s) no-merges)
        no-merges
        (make-merges (for*/list ([m (in-list (merges-in (sheet-merges s) 0 0 (sheet-most-rows s) (sheet-most-columns s)))]
                                 [top (in-value (now (merge-top m)))] [bottom (in-value (sub1 (now (add1 (merge-bottom m)))))]
                                 #:when (and (<= top bottom) (or (< top bottom) (< (merge-left m) (merge-right m)))))
                       (merge top (merge-left m) bottom (merge-right m))))))
  (struct-copy sheet s
               [lines (for/vector ([l (in-vector (sheet-lines s))] #:unless (gone? (line-row l))) (line (now (line-row l)) (line-cells l)))]
               [rows (now (sheet-rows s))] [heights (by-row (sheet-heights s))] [row-looks (by-row (sheet-row-looks s))]
               [most-rows (now (sheet-most-rows s))]
               [frozen-rows (now (sheet-frozen-rows s))] [hidden-rows away] [merges merges]
               [charts (for/list ([c (in-list (sheet-charts s))]) (struct-copy placed-chart c [row (now (placed-chart-row c))]))]
               [pictures (for/list ([p (in-list (sheet-pictures s))]) (struct-copy placed-picture p [row (now (placed-picture-row p))]))]))

(define (with-hidden s rows columns)
  (if (and (null? rows) (null? columns)) s (struct-copy sheet (without-columns (without-rows s rows) columns) [whole s])))
(define (with-hidden-sheets sheets n)
  (define words (if (= n 1) "The file has a hidden sheet, which is not shown." (format "The file has ~a hidden sheets, which are not shown." n)))
  (if (or (zero? n) (null? sheets)) sheets (cons (struct-copy sheet (car sheets) [notes (append (sheet-notes (car sheets)) (list words))]) (cdr sheets))))
(define (with-kinds s kinds) (struct-copy sheet s [kinds kinds]))
(define (without-columns s columns)
  (define away (list->vector (sort (remove-duplicates (append (vector->list (sheet-hidden-columns s)) columns)) <)))
  (define gone (for/hasheqv ([c (in-vector away)]) (values c #t)))
  (define (gone? c) (hash-ref gone (column-number s c) #f))
  (define (now c) (visible-index away (column-number s c)))
  (define (by-column h) (for/hasheqv ([(c v) (in-hash h)] #:unless (gone? c)) (values (now c) v)))
  (define merges
    (if (eq? (sheet-merges s) no-merges)
        no-merges
        (make-merges (for*/list ([m (in-list (merges-in (sheet-merges s) 0 0 (sheet-most-rows s) (sheet-most-columns s)))]
                                 [left (in-value (now (merge-left m)))] [right (in-value (sub1 (now (add1 (merge-right m)))))]
                                 #:when (and (<= left right) (or (< left right) (< (merge-top m) (merge-bottom m)))))
                       (merge (merge-top m) left (merge-bottom m) right)))))
  (struct-copy sheet s
               [lines (for*/vector ([l (in-vector (sheet-lines s))]
                                    [cells (in-value (for/vector ([c (in-vector (line-cells l))] #:unless (gone? (cell-column c)))
                                                       (cell (now (cell-column c)) (cell-value c) (cell-style c) (cell-formula c))))]
                                    #:when (positive? (vector-length cells)))
                        (line (line-row l) cells))]
               [columns (now (sheet-columns s))] [widths (by-column (sheet-widths s))] [column-looks (by-column (sheet-column-looks s))] [kinds (by-column (sheet-kinds s))]
               [most-columns (now (sheet-most-columns s))]
               [frozen-columns (now (sheet-frozen-columns s))] [hidden-columns away] [merges merges]
               [charts (for/list ([c (in-list (sheet-charts s))]) (struct-copy placed-chart c [column (now (placed-chart-column c))]))]
               [pictures (for/list ([p (in-list (sheet-pictures s))]) (struct-copy placed-picture p [column (now (placed-picture-column p))]))]))

(define (with-cells s changed)
  ;; two lists in order, the second one's in place of the first one's with the same number
  (define (merged old key new)
    (let next ([i 0] [new new] [out '()])
      (cond
        [(= i (vector-length old)) (append (reverse out) (filter values (map cdr new)))]
        [(or (null? new) (< (key (vector-ref old i)) (caar new))) (next (add1 i) new (cons (vector-ref old i) out))]
        [else (next (if (= (key (vector-ref old i)) (caar new)) (add1 i) i) (cdr new) (if (cdar new) (cons (cdar new) out) out))])))
  (define (in-order h) (sort (hash->list h) < #:key car))
  (define lines
    (for/list ([(r its) (in-dict (in-order changed))])
      (define l (found-in (sheet-lines s) r line-row))
      (define cells (list->vector (merged (if l (line-cells l) (vector)) cell-column (in-order its))))
      (cons r (and (positive? (vector-length cells)) (line r cells)))))
  (define all (list->vector (merged (sheet-lines s) line-row lines)))
  (define last-row (if (zero? (vector-length all)) 0 (add1 (line-row (vector-ref all (sub1 (vector-length all)))))))
  (struct-copy sheet s [lines all] [rows (max (sheet-rows s) last-row)]
               [columns (for*/fold ([n (sheet-columns s)]) ([l (in-list lines)] #:when (cdr l) [cells (in-value (line-cells (cdr l)))])
                          (max n (add1 (cell-column (vector-ref cells (sub1 (vector-length cells)))))))]))

;; ---- what a cell says -------------------------------------------------------------------------------

(define (cell-shown s c)
  (define v (and c (cell-value c)))
  (cond [(not v) (values "" #f)]
        [(symbol? v) (values (symbol->string v) #f)]
        [(string? v) (format-text (look-format (look-of s c)) v)]
        [else (format-number (look-format (look-of s c)) v #:date1904? (sheet-date1904? s))]))
(define (cell-text s r c)
  (define-values (text _color) (cell-shown s (cell-at s r c)))
  text)
(define most-digits 10)       ; that General shows
(define (cell-fitted s c fits?)
  (define-values (text _color) (cell-shown s c))
  (cond [(fits? text) text]
        [(and (real? (cell-value c)) (eq? (look-format (look-of s c)) general-format))
         (for*/first ([digits (in-range (sub1 most-digits) 0 -1)] [shorter (in-value (general-text (cell-value c) digits))] #:when (fits? shorter)) shorter)]
        [else #f]))
(define (cell-content s r c)
  (define found (cell-at s r c))
  (define v (and found (cell-value found)))
  (cond [(and found (cell-formula found)) => (lambda (f) (string-append "=" (formula->string f)))]
        [(and (real? v) (date-format? (look-format (look-of s found))))
         (define-values (text _color) (format-number date-and-time-format v #:date1904? (sheet-date1904? s)))
         text]
        ;; as it is typed: 12% and not 0.12
        [(and (real? v) (percent-format? (look-format (look-of s found)))) (string-append (general-text (* 100 (if (exact? v) v (string->number (number->string v) 10 'read 'decimal-as-exact))) 15) "%")]
        [(real? v) (general-text v 15)]
        [(string? v) v]
        [else (cell-text s r c)]))
(define (cell-align s c)
  (define v (and c (cell-value c)))
  (or (and c (eq? (hash-ref (sheet-kinds s) (cell-column c) #f) 'text) 'start)
      (and c (look-align (look-of s c)))
      (cond [(real? v) 'end] [(symbol? v) 'center] [else 'start])))

;; ---- copying ----------------------------------------------------------------------------------------

;; As spreadsheets put cells on the clipboard: one with a tab, a line break or a quote in it stands in quotes.
(define (clipboard-text t) (if (regexp-match? #rx"[\t\n\r\"]" t) (string-append "\"" (string-replace t "\"" "\"\"") "\"") t))
(define (range-text s top left bottom right)
  (define last-row (min bottom (max top (sub1 (sheet-rows s)))))
  (define last-column (min right (max left (sub1 (sheet-columns s)))))
  (define alone? (and (= top last-row) (= left last-column)))
  (define out (open-output-string))
  (for ([r (in-inclusive-range top last-row)])
    (unless (= r top) (newline out))
    (define l (found-in (sheet-lines s) r line-row))
    (define cells (if l (line-cells l) (vector)))
    (define reached
      (for/fold ([at left]) ([i (in-range (place-of cells left cell-column) (vector-length cells))])
        (define c (vector-ref cells i))
        #:break (> (cell-column c) last-column)
        (define-values (text _color) (cell-shown s c))
        (write-string (make-string (- (cell-column c) at) #\tab) out)
        (write-string (if alone? text (clipboard-text text)) out)
        (cell-column c)))
    (write-string (make-string (- last-column reached) #\tab) out))
  (get-output-string out))

(define (range-html s top left bottom right)
  (define out (open-output-string))
  (define (escaped t)
    (regexp-replaces t '([#rx"&" "\\&amp;"] [#rx"<" "\\&lt;"] [#rx">" "\\&gt;"] [#rx"\r\n|\r|\n" "<br>"])))
  (write-string "<table>" out)
  (for ([r (in-inclusive-range top (min bottom (max top (sub1 (sheet-rows s)))))])
    (write-string "<tr>" out)
    (for ([c (in-inclusive-range left (min right (max left (sub1 (sheet-columns s)))))])
      (define found (cell-at s r c))
      (define-values (text _color) (cell-shown s found))
      (define bold? (look-bold? (look-of s found)))
      (define tag (if (eq? (cell-align s found) 'end) "<td align=\"right\">" "<td>"))
      (write-string (string-append tag (if bold? "<b>" "") (escaped text) (if bold? "</b>" "") "</td>") out))
    (write-string "</tr>" out))
  (write-string "</table>" out)
  (get-output-string out))

;; ---- finding words ----------------------------------------------------------------------------------

(define (search s words #:from from #:case? [case? #f] #:whole? [whole? #f] #:column [only #f] #:back? [back? #f] #:cells [budget 20000])
  (define sought (if case? words (string-foldcase words)))
  (define (has? c)
    (and (or (not only) (= only (cell-column c)))
         (let-values ([(text _color) (cell-shown s c)])
           ((if whole? string=? string-contains?) (if case? text (string-foldcase text)) sought))))
  (define lines (sheet-lines s))
  (define-values (row column) (values (car from) (cdr from)))
  (define step (if back? -1 1))
  ;; the first cell to look at in the line at i
  (define (start-in i)
    (define l (vector-ref lines i))
    (define cells (line-cells l))
    (cond [(not (= (line-row l) row)) (if back? (sub1 (vector-length cells)) 0)]
          [back? (sub1 (place-of cells (max 0 column) cell-column))]
          [else (place-of cells (max 0 (add1 column)) cell-column)]))
  (define first-line
    (let ([i (place-of lines row line-row)])
      (if (and back? (or (= i (vector-length lines)) (> (line-row (vector-ref lines i)) row))) (sub1 i) i)))
  (let next-line ([i first-line] [left budget])
    (and (< -1 i (vector-length lines))
         (let* ([l (vector-ref lines i)] [cells (line-cells l)])
           (let next-cell ([j (start-in i)] [left left])
             (cond
               [(not (< -1 j (vector-length cells))) (next-line (+ i step) left)]
               [else
                (define c (vector-ref cells j))
                (cond [(has? c) (cons (line-row l) (cell-column c))]
                      [(zero? left) (vector (line-row l) (cell-column c))]
                      [else (next-cell (+ j step) (sub1 left))])]))))))
