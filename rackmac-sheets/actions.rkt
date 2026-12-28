#lang racket/base
;; The actions of a person on a sheet as it shows, as changes of the file (changes.rkt): places here are those that show, and the changes have the file's.
;; With rows hidden, as by a filter, an action is on those that show.
(require racket/contract/base racket/list racket/string "calculate.rkt" "changes.rkt" "file-filter.rkt" "formula.rkt" "kinds.rkt" "number-format.rkt" (only-in "references.rkt" formula-shifted) "sheet.rkt")
(define index/c exact-nonnegative-integer?)
(define maybe/c (or/c #f change/c))      ; #f: there is nothing to do
(provide
 (contract-out
  [struct area ([top index/c] [left index/c] [bottom index/c] [right index/c])]
  [typed (-> sheet? area? string? maybe/c)]                         ; the same in each cell
  [cleared (-> sheet? area? maybe/c)]
  [with-look (-> sheet? area? looks/c change/c)]                    ; a workbook's
  ;; The filter of the file for the column of a cell: what it would be about, and each key of the column, with what it says, how many cells have it and whether they
  ;; show. Those that another column's filter leaves out are not among them. #f for nothing to filter, or a sheet that is no workbook's.
  [struct filter-choices ([filter file-filter?] [column index/c] [heading string?] [keys (listof (list/c key/c string? index/c boolean?))])]
  [choices-at (-> sheet? index/c index/c (or/c #f filter-choices?))]
  [filter-chosen (-> filter-choices? (listof key/c) change/c)]       ; with these keys only
  [filters-cleared (-> sheet? (or/c #f change/c))]                   ; #f when none is set
  [filter-counts (-> sheet? (or/c #f (cons/c index/c index/c)))]     ; how many rows show, of how many that the file's filters are about; #f without one
  [cells-to-merge (-> sheet? area? change/c)]
  [cells-to-unmerge (-> sheet? area? change/c)]
  [rows-to-hide (-> sheet? area? change/c)]
  [columns-to-hide (-> sheet? area? change/c)]
  [rows-inserted (-> sheet? area? boolean? change/c)]               ; as many as are selected, below or above
  [rows-deleted (-> sheet? area? maybe/c)]
  [columns-inserted (-> sheet? area? boolean? change/c)]            ; to the right or to the left
  [columns-deleted (-> sheet? area? maybe/c)]
  [columns-put (-> sheet? index/c index/c index/c maybe/c)]         ; the first and the last, before another
  [filled (-> sheet? area? (or/c 'down 'right) maybe/c)]            ; from the first row or column of the area, or from the one before it when it has only one
  [table-around (-> sheet? index/c index/c area?)]                  ; the cells that hang together round a place, up to an empty row and an empty column
  [table-at (-> sheet? index/c index/c area?)]                      ; the same, but all of a CSV file, which is one table
  [rows-to-order (-> sheet? area? (cons/c index/c index/c) (values area? boolean?))]    ; what a sort is about, given what is selected and the chosen cell; whether headings were left out
  [has-headings? (-> sheet? area? boolean?)]                        ; whether its first row looks like the names of its columns
  [sorted (-> sheet? area? (non-empty-listof (cons/c index/c boolean?)) maybe/c)]      ; by these columns, #t from the largest
  ;; A chart of what is selected, or of the whole table round a single cell: its numbers, with the headings as names and the first other column along the
  ;; axis. #f when there are none. A pie takes the chosen column.
  [charted (-> sheet? area? (cons/c index/c index/c) (or/c 'column 'bar 'line 'pie) maybe/c)]
  [summed (-> sheet? area? (cons/c index/c index/c) maybe/c)]       ; =SUM in the chosen empty cell, of the numbers above it or else to its left; or below the selected ones. #f when there is no place
  ;; Of the numbers in the selected cells their count, sum and average, as they are shown; and how many cells have something. #f for one cell.
  [totals (-> sheet? area? (or/c #f (list/c index/c index/c string? string?)))]
  [repeated-rows (-> sheet? area? (listof index/c))]                ; those with the same as one above them, as the file counts
  [rows-gone (-> (non-empty-listof index/c) change/c)]
  [pasted (-> sheet? area? (listof (listof string?)) maybe/c)]
  [clipboard-cells (-> string? (listof (listof string?)))]          ; of a text with tabs, as spreadsheets copy
  [replaced (->* (sheet? area? string? string?) (#:case? boolean? #:whole? boolean?) (values maybe/c index/c))]      ; and in how many cells
  [column-split (-> sheet? index/c string? (or/c #f string?) maybe/c)]                 ; what follows each separator into new columns; the words of the first row
  [columns-merged (-> sheet? area? string? maybe/c)]
  [struct condition ([column index/c] [test test/c] [words string?])]                   ; column: the file's
  [filtered (-> sheet? index/c (listof condition?) sheet?)]          ; the sheet with only the rows that meet all, from this row of the file on
  [rows-without (-> sheet? area? (listof condition?) (listof index/c))]))               ; the file's rows of the area that do not meet all
(define test/c (or/c 'contains 'contains-not 'is 'is-not 'more 'less 'empty 'not-empty))

(struct area (top left bottom right) #:transparent)
(struct condition (column test words) #:transparent)

(define (cells-change cells) (and (pair? cells) (list 'cells cells)))
;; A cell that a merged one covers shows nothing, so nothing is put there.
(define (covering s a)
  (define all (merges-in (sheet-merges s) (area-top a) (area-left a) (area-bottom a) (area-right a)))
  (lambda (r c) (for/or ([m (in-list all)])
                  (and (<= (merge-top m) r (merge-bottom m)) (<= (merge-left m) c (merge-right m)) (not (and (= r (merge-top m)) (= c (merge-left m))))))))
;; Every cell of the area that is there, with its row and column.
(define (cells-in s a)
  (for*/list ([l (in-list (lines-in s a))] [c (in-vector (line-cells l))] #:when (<= (area-left a) (cell-column c) (area-right a))) (list (line-row l) (cell-column c) c)))
(define (lines-in s a) (for/list ([l (in-vector (sheet-lines s))] #:when (<= (area-top a) (line-row l) (area-bottom a))) l))
(define (within s a) (struct-copy area a [bottom (min (area-bottom a) (max (area-top a) (sub1 (sheet-rows s))))] [right (min (area-right a) (max (area-left a) (sub1 (sheet-columns s))))]))

;; ---- cells ------------------------------------------------------------------------------------------

(define (typed s a text)
  (define covered? (covering s a))
  (define one? (and (= (area-top a) (area-bottom a)) (= (area-left a) (area-right a))))
  (define its (if one? a (within s a)))
  (cells-change
   (for*/list ([r (in-inclusive-range (area-top its) (area-bottom its))] [c (in-inclusive-range (area-left its) (area-right its))]
               #:unless (or (covered? r c) (string=? text (cell-content s r c))))
     (list (row-number s r) (column-number s c) text))))
(define (cleared s a)
  (cells-change (for/list ([found (in-list (cells-in s a))] #:when (or (cell-value (third found)) (cell-formula (third found))))
                  (list (row-number s (first found)) (column-number s (second found)) ""))))

;; Of whole rows and columns, what the sheet has.
(define (with-look s a its)
  (define all (within s a))
  (define (numbers proc from to) (ranges-of (for/list ([i (in-inclusive-range from to)]) (proc s i))))
  (list 'look
        (for*/list ([r (in-list (numbers row-number (area-top all) (area-bottom all)))] [c (in-list (numbers column-number (area-left all) (area-right all)))])
          (list (car r) (car c) (cdr r) (cdr c)))
        its))

(struct filter-choices (filter column heading keys) #:transparent)
(define (choices-at s row column)
  (define all (sheet-whole s))
  (define-values (r c) (values (row-number s row) (column-number s column)))
  (define (reaches? f a z) (and (<= (file-filter-left f) c (file-filter-right f)) (<= a (file-filter-bottom f)) (<= (file-filter-top f) z)))
  (define here (table-at s row column))
  (define-values (top bottom) (values (row-number s (area-top here)) (row-number s (area-bottom here))))
  (define of-table (for/first ([f (in-list (sheet-filters s))] #:when (and (file-filter-table f) (reaches? f r r))) f))
  (define own (for/first ([f (in-list (sheet-filters s))] #:when (and (not (file-filter-table f)) (reaches? f top bottom))) f))
  (define f
    (cond [of-table of-table]
          [own (struct-copy file-filter own [bottom (max bottom (file-filter-bottom own))])]      ; rows that came after it
          [else (file-filter #f top (column-number s (area-left here)) bottom (column-number s (area-right here)) (hasheqv))]))
  (cond
    [(or (not all) (= (file-filter-top f) (file-filter-bottom f))) #f]
    [else
     (define others (struct-copy file-filter f [columns (hash-remove (file-filter-columns f) c)]))
     (define away (for/hasheqv ([r (in-list (filter-hides all others))]) (values r #t)))
     (define its (hash-ref (file-filter-columns f) c #f))
     (define on? (if (pair? its) (passes? its) (lambda (_) #t)))
     (filter-choices f c (cell-text all (file-filter-top f) c)
                     (for/list ([k (in-list (column-keys all (add1 (file-filter-top f)) (file-filter-bottom f) c #:but (lambda (r) (hash-ref away r #f))))])
                       (list (car k) (key->string (car k)) (cdr k) (and (on? (car k)) #t))))]))
(define (filter->change f columns) (list 'filter (file-filter-table f) (file-filter-top f) (file-filter-left f) (file-filter-bottom f) (file-filter-right f) columns))
(define (filter-chosen choices keys)
  (define f (filter-choices-filter choices))
  (define others (for/list ([(c its) (in-hash (hash-remove (file-filter-columns f) (filter-choices-column choices)))] #:when (list? its)) (cons c its)))
  (define all? (= (length keys) (length (filter-choices-keys choices))))
  (filter->change f (sort (if all? others (cons (cons (filter-choices-column choices) keys) others)) < #:key car)))
(define (filters-cleared s)
  (define active (filter filter-active? (sheet-filters s)))
  (and (pair? active) (cons 'all (for/list ([f (in-list active)]) (filter->change f '())))))
(define (filter-counts s)
  (define active (filter filter-active? (sheet-filters s)))
  (define-values (hidden all)
    (for/fold ([hidden 0] [all 0]) ([f (in-list active)])
      (values (+ hidden (for/sum ([r (in-vector (sheet-hidden-rows s))]) (if (< (file-filter-top f) r (add1 (file-filter-bottom f))) 1 0))) (+ all (- (file-filter-bottom f) (file-filter-top f))))))
  (and (pair? active) (cons (max 0 (- all hidden)) all)))

(define (ranges-in s proc from to) (ranges-of (for/list ([i (in-inclusive-range from to)]) (proc s i))))
;; Also past the last cell that has something. The merged cells that a selection cuts, and the hidden ones in it, are the workbook's to look at.
(define (corners s a) (list (row-number s (area-top a)) (column-number s (area-left a)) (row-number s (area-bottom a)) (column-number s (area-right a))))
(define (cells-to-merge s a) (list 'merge (corners s a)))
(define (cells-to-unmerge s a) (list 'unmerge (corners s a)))
(define (rows-to-hide s a) (list 'hide-rows (ranges-in s row-number (area-top a) (area-bottom a))))
(define (columns-to-hide s a) (list 'hide-columns (ranges-in s column-number (area-left a) (area-right a))))

(define (filled s a way)
  (define its (within s a))
  (define-values (top left bottom right) (values (area-top its) (area-left its) (area-bottom its) (area-right its)))
  (define covered? (covering s its))
  (define down? (eq? way 'down))
  (define alone? (if down? (= top bottom) (= left right)))
  (define-values (first-row first-column) (values (if (and down? alone?) (sub1 top) top) (if (and (not down?) alone?) (sub1 left) left)))
  (define copies
    (if (or (negative? first-row) (negative? first-column))
        '()
        (for*/list ([r (in-inclusive-range (if down? (add1 first-row) top) bottom)] [c (in-inclusive-range (if down? left (add1 first-column)) right)]
                    #:unless (covered? r c))
          (append (list (row-number s r) (column-number s c)) (if down? (list (row-number s first-row) (column-number s c)) (list (row-number s r) (column-number s first-column)))))))
  (and (pair? copies) (list 'copies copies)))

(define most-pasted 1000000)
(define (pasted s a rows)
  (define-values (high wide) (values (length rows) (if (null? rows) 0 (apply max (map length rows)))))
  (cond
    [(or (zero? high) (zero? wide)) #f]
    [else
     ;; into a selection that is a multiple of it, as often as it fits
     (define-values (selected-high selected-wide) (values (add1 (- (area-bottom a) (area-top a))) (add1 (- (area-right a) (area-left a)))))
     (define times? (and (zero? (remainder selected-high high)) (zero? (remainder selected-wide wide)) (<= (* selected-high selected-wide) most-pasted)))
     (define-values (rows-down columns-across) (if times? (values selected-high selected-wide) (values high wide)))
     (define its (for/vector ([r (in-list rows)]) (list->vector r)))
     (define covered? (covering s (area (area-top a) (area-left a) (+ (area-top a) rows-down -1) (+ (area-left a) columns-across -1))))
     (cells-change
      (for*/list ([i (in-range rows-down)] [row (in-value (vector-ref its (remainder i high)))] [j (in-range columns-across)] [k (in-value (remainder j wide))]
                  #:when (< k (vector-length row)) #:unless (covered? (+ (area-top a) i) (+ (area-left a) j)))
        (list (row-number s (+ (area-top a) i)) (column-number s (+ (area-left a) j)) (vector-ref row k))))]))

(define (clipboard-cells text)
  (define s (regexp-replace #rx"(?:\r\n|\r|\n)$" text ""))
  (define n (string-length s))
  (define (plain-end i) (let to ([i i]) (if (or (= i n) (memv (string-ref s i) '(#\tab #\return #\newline))) i (to (add1 i)))))
  ;; a field in quotes, when the quotes are its first and its last character
  (define (in-quotes i) (and (< i n) (char=? (string-ref s i) #\") (let ([m (regexp-match-positions #px"^\"((?:[^\"]|\"\")*)\"(?=[\t\r\n]|$)" s i)]) (and m (cons (cdar m) (cadr m))))))
  (let next ([i 0] [row '()] [rows '()])
    (define found (in-quotes i))
    (define end (if found (car found) (plain-end i)))
    (define field (if found (string-replace (substring s (cadr found) (cddr found)) "\"\"" "\"") (substring s i end)))
    (define now (cons field row))
    (cond [(= end n) (reverse (cons (reverse now) rows))]
          [(char=? (string-ref s end) #\tab) (next (add1 end) now rows)]
          [else (next (+ end (if (and (char=? (string-ref s end) #\return) (< (add1 end) n) (char=? (string-ref s (add1 end)) #\newline)) 2 1)) '() (cons (reverse now) rows))])))

(define (replaced s a words new #:case? [case? #f] #:whole? [whole? #f])
  (define sought (pregexp (string-append (if case? "" "(?i:") (if whole? "^" "") (regexp-quote words) (if whole? "$" "") (if case? "" ")"))))
  (define changed
    (if (string=? words "")
        '()
        (for*/list ([found (in-list (cells-in s a))] #:unless (cell-formula (third found))
                    [text (in-value (cell-content s (first found) (second found)))] #:when (regexp-match? sought text))
          (list (row-number s (first found)) (column-number s (second found)) (regexp-replace* sought text (lambda (_ . _more) new))))))
  (values (cells-change changed) (length changed)))

;; ---- rows and columns -------------------------------------------------------------------------------

(define most-inserted 10000)
(define (rows-inserted s a below?)
  (define count (min most-inserted (add1 (- (area-bottom a) (area-top a)))))
  (list 'insert-rows (if below? (add1 (row-number s (area-bottom a))) (row-number s (area-top a))) count))
(define (columns-inserted s a right?)
  (define count (min most-inserted (add1 (- (area-right a) (area-left a)))))
  (list 'insert-columns (if right? (add1 (column-number s (area-right a))) (column-number s (area-left a))) count))
(define (rows-gone rows) (list 'delete-rows (ranges-of rows)))
(define (rows-deleted s a)
  (define last-one (min (area-bottom a) (sub1 (sheet-rows s))))
  (and (<= (area-top a) last-one) (rows-gone (for/list ([r (in-inclusive-range (area-top a) last-one)]) (row-number s r)))))
(define (columns-deleted s a)
  (define last-one (min (area-right a) (sub1 (sheet-columns s))))
  (and (<= (area-left a) last-one) (list 'delete-columns (column-number s (area-left a)) (column-number s last-one))))
(define (columns-put s first last before)
  (and (not (<= first before (add1 last))) (list 'move-columns (column-number s first) (column-number s last) (column-number s before))))

;; ---- a table in the sheet ---------------------------------------------------------------------------

(define (filled? c) (or (cell-value c) (cell-formula c)))
(define (table-around s row column)
  (define (row-has? r left right) (and (<= 0 r) (< r (sheet-rows s)) (pair? (filter (lambda (f) (filled? (third f))) (cells-in-row s r left right)))))
  (define (column-has? c top bottom) (and (<= 0 c) (< c (sheet-columns s)) (for/or ([r (in-inclusive-range top bottom)]) (let ([found (cell-at s r c)]) (and found (filled? found) #t)))))
  (let grow ([a (area row column row column)])
    (define-values (left right) (values (max 0 (sub1 (area-left a))) (add1 (area-right a))))
    (define top (let up ([r (area-top a)]) (if (row-has? (sub1 r) left right) (up (sub1 r)) r)))
    (define bottom (let down ([r (area-bottom a)]) (if (row-has? (add1 r) left right) (down (add1 r)) r)))
    (define-values (high low) (values (max 0 (sub1 top)) (add1 bottom)))
    (define to-left (let go ([c (area-left a)]) (if (column-has? (sub1 c) high low) (go (sub1 c)) c)))
    (define to-right (let go ([c (area-right a)]) (if (column-has? (add1 c) high low) (go (add1 c)) c)))
    (define now (area top to-left bottom to-right))
    (if (equal? now a) a (grow now))))
(define (cells-in-row s r left right) (for*/list ([c (in-inclusive-range left (min right (sheet-columns s)))] [found (in-value (cell-at s r c))] #:when found) (list r c found)))

(define (table-at s row column)
  (if (= (sheet-most-rows s) (sheet-rows s))
      (area 0 0 (max 0 (sub1 (sheet-rows s))) (max 0 (sub1 (sheet-columns s))))
      (or (excel-table-at s row column) (below-filter-headings s (table-around s row column) row column))))
(define (visible-row s r) (visible-index (sheet-hidden-rows s) r))
(define (visible-column s c) (visible-index (sheet-hidden-columns s) c))
(define (excel-table-at s row column)
  (define-values (r c) (values (row-number s row) (column-number s column)))
  (for/first ([t (in-list (sheet-tables s))] #:when (and (<= (table-top t) r (table-bottom t)) (<= (table-left t) c (table-right t))))
    (area (visible-row s (table-top t)) (visible-column s (table-left t)) (sub1 (visible-row s (add1 (table-bottom t)))) (sub1 (visible-column s (add1 (table-right t)))))))
;; A title may stand right above the headings of a filter, and is not of the table.
(define (below-filter-headings s a row column)
  (define-values (r c) (values (row-number s row) (column-number s column)))
  (define f (for/first ([f (in-list (sheet-filters s))] #:when (and (not (file-filter-table f)) (<= (file-filter-top f) r) (<= (file-filter-left f) c (file-filter-right f)))) f))
  (define top (and f (visible-row s (file-filter-top f))))
  (if (and top (<= (area-top a) top (area-bottom a))) (struct-copy area a [top top]) a))
;; Whether the file itself says that this row has headings, for an Excel table or a filter, or 'none for an Excel table without them.
(define (said-headings? s a)
  (define r (row-number s (area-top a)))
  (define-values (left right) (values (column-number s (area-left a)) (column-number s (area-right a))))
  (or (for/or ([t (in-list (sheet-tables s))]) (and (= r (table-top t)) (<= (table-left t) left) (<= right (table-right t)) (if (table-headings? t) #t 'none)))
      (for/or ([f (in-list (sheet-filters s))]) (and (= r (file-filter-top f)) (<= left (file-filter-right f)) (<= (file-filter-left f) right)))))

;; Whether the last row adds up the ones above it: a formula there uses two or more rows above it and none from its own down, and is not just the one above
;; it filled down, as a running total is.
(define (totals-last? s a)
  (define r (area-bottom a))
  (define (formula-at row column) (let ([c (cell-at s row column)]) (and c (cell-formula c) (formula->string (cell-formula c)))))
  (define-values (first-row its-row) (values (row-number s (area-top a)) (row-number s r)))
  (define (sums-up? f)
    (define used (for/list ([m (in-list (regexp-match* #px"(?<![!A-Za-z0-9_.$'])[$]?[A-Z]{1,3}[$]?([0-9]{1,7})(?![A-Za-z0-9_.(!])" f #:match-select cadr))]) (sub1 (string->number m))))
    (and (pair? used) (null? (filter (lambda (n) (not (< -1 n its-row))) used)) (pair? (cdr (remove-duplicates used))) (for/or ([n (in-list used)]) (>= n first-row))))
  (and (> r (add1 (area-top a)))
       (for/or ([c (in-inclusive-range (area-left a) (area-right a))])
         (define f (formula-at r c))
         (define above (and f (formula-at (sub1 r) c)))
         (and f (sums-up? f) (not (and above (string=? f (formula-shifted above (- its-row (row-number s (sub1 r))) 0))))))))
(define (without-totals s a)
  (define said? (let ([r (row-number s (area-bottom a))] [c (column-number s (area-left a))])
                  (for/or ([t (in-list (sheet-tables s))]) (and (table-totals? t) (= r (table-bottom t)) (<= (table-left t) c (table-right t))))))
  (if (and (< (area-top a) (area-bottom a)) (or said? (totals-last? s a))) (struct-copy area a [bottom (sub1 (area-bottom a))]) a))

;; Several selected rows are sorted as they are; else the whole table, whose headings stay, and so does a last row with totals.
(define (rows-to-order s a active)
  (define all (table-at s (car active) (cdr active)))
  (cond
    [(and (< (area-top a) (area-bottom a)) (not (and (<= (area-top a) (area-top all)) (>= (area-bottom a) (area-bottom all)))))
     (values (area (area-top a) (area-left all) (min (area-bottom a) (max (area-top a) (area-bottom all))) (area-right all)) #f)]
    [(has-headings? s all) (values (without-totals s (struct-copy area all [top (add1 (area-top all))])) #t)]
    [else (values (without-totals s all) #f)]))

(define (text-of s r c) (cell-text s r c))
;; Whether the first row names the columns. One with nothing in it needs no name, as when it was just put in.
(define (has-headings? s a) (and (< (area-top a) (area-bottom a)) (case (said-headings? s a) [(#t) #t] [(none) #f] [else (looks-like-headings? s a)])))
(define (looks-like-headings? s a)
  (define (filled? c) (and c (cell-value c) #t))
  (define-values (named unnamed)
    (partition (lambda (c) (filled? (cell-at s (area-top a) c))) (range (area-left a) (add1 (min (area-right a) (max (area-left a) (sub1 (sheet-columns s))))))))
  (define names (for/list ([c (in-list named)]) (cell-value (cell-at s (area-top a) c))))
  (and (< (area-top a) (area-bottom a))
       (pair? names)
       (for/and ([n (in-list names)]) (and (string? n) (not (written-number n))))
       (not (check-duplicates names))
       (or (null? unnamed) (not (for*/or ([l (in-list (lines-in s a))] [c (in-list unnamed)]) (filled? (cell-in l c)))))))

;; What a cell counts as when it is compared: (cons 0 number), (cons 1 text), (cons 2 yes or no) or #f for an empty one. order: how the texts of its
;; column are written as days, 'text or 'number when they are none, or #f when nothing is known.
(define (key-of c order)
  (define v (and c (cell-value c)))
  (cond [(not v) #f]
        [(real? v) (cons 0 v)]
        [(symbol? v) (cons 2 (symbol->string v))]
        [(string=? (string-trim v) "") #f]
        [else (key-of-text v order)]))
(define (key-of-text t order)
  (define n (and (not (eq? order 'text)) (or (and (memq order '(ymd dmy mdy)) (written-day t order)) (written-number t))))
  (if n (cons 0 n) (cons 1 (string-foldcase t))))
(define (order-of s a column) (hash-ref (sheet-kinds s) column (lambda () (worked-out-order s a column))))
(define (worked-out-order s a column)
  (day-order (for*/list ([l (in-list (lines-in s a))] [c (in-value (cell-in l column))] #:when (and c (string? (cell-value c)) (not (string=? (string-trim (cell-value c)) ""))))
               (cell-value c))))
(define (cell-in l column) (for/first ([c (in-vector (line-cells l))] #:when (= (cell-column c) column)) c))
(define (before? a b)
  (cond [(not (= (car a) (car b))) (< (car a) (car b))]
        [(real? (cdr a)) (< (cdr a) (cdr b))]
        [else (string<? (cdr a) (cdr b))]))

(define (sorted s a keys)
  (define rows (for/list ([r (in-inclusive-range (area-top a) (min (area-bottom a) (sub1 (sheet-rows s))))]) r))
  ;; the last column first, since a sort leaves what is equal in its order; an empty cell comes last either way
  (define in-order
    (for/fold ([rows rows]) ([k (in-list (reverse keys))])
      (define order (order-of s a (car k)))
      (define key (for/hasheqv ([r (in-list rows)]) (values r (key-of (cell-at s r (car k)) order))))
      (define-values (filled empty) (partition (lambda (r) (hash-ref key r)) rows))
      (append (sort filled (lambda (x y) (let ([a (hash-ref key x)] [b (hash-ref key y)]) (if (cdr k) (before? b a) (before? a b))))) empty)))
  (and (not (equal? rows in-order))
       (let* ([first-row (row-number s (car rows))]
              [now (for/hasheqv ([place (in-list rows)] [r (in-list in-order)]) (values (row-number s place) (row-number s r)))])
         (list 'order-rows first-row (for/vector ([r (in-inclusive-range first-row (row-number s (last rows)))]) (hash-ref now r r))
               (column-number s (area-left a)) (column-number s (area-right a))))))

(define (repeated-rows s a)
  (define seen (make-hash))
  (for*/list ([l (in-list (lines-in s a))]
              [its (in-value (for/list ([c (in-vector (line-cells l))] #:when (and (<= (area-left a) (cell-column c) (area-right a)) (cell-value c))) (cons (cell-column c) (cell-value c))))]
              #:when (pair? its)
              #:when (begin0 (hash-ref seen its #f) (hash-set! seen its #t)))
    (row-number s (line-row l))))

(define (amount? s c) (and c (real? (cell-value c)) (not (date-format? (look-format (look-of s c))))))
(define (summed s a active)
  (define-values (r c) (values (car active) (cdr active)))
  (define (number-at? r c) (and (>= r 0) (>= c 0) (amount? s (cell-at s r c))))
  (define (empty-at? r c) (let ([found (cell-at s r c)]) (not (and found (or (cell-value found) (cell-formula found))))))
  (define (first-from r c dr dc) (let back ([r r] [c c]) (if (number-at? (- r dr) (- c dc)) (back (- r dr) (- c dc)) (cons r c))))
  (define (place r c) (format "~a~a" (column->letters (column-number s c)) (add1 (row-number s r))))
  ;; an empty cell without a look gets that of the number beside it
  (define (sum-at r c from to)
    (define looks? (let ([found (cell-at s r c)]) (and found (positive? (cell-style found)))))
    (define-values (row column) (values (row-number s r) (column-number s c)))
    (append (if looks? '() (list (list 'copies (list (list row column (row-number s (car to)) (column-number s (cdr to)))))))
            (list (list 'cells (list (list row column (format "=SUM(~a:~a)" (place (car from) (cdr from)) (place (car to) (cdr to)))))))))
  (define one? (and (= (area-top a) (area-bottom a)) (= (area-left a) (area-right a))))
  (define all
    (cond
      [(and one? (not (empty-at? r c))) '()]
      [one?      ; above, else at the left, with empty cells between them or none
       (or (for/or ([way (in-list '((1 0) (0 1)))])
             (define-values (dr dc) (apply values way))
             (define end (let past ([r (- r dr)] [c (- c dc)]) (if (and (>= r 0) (>= c 0) (empty-at? r c)) (past (- r dr) (- c dc)) (cons r c))))
             (and (number-at? (car end) (cdr end)) (sum-at r c (first-from (car end) (cdr end) dr dc) end)))
           '())]
      [else
       (define its (within s a))
       (define-values (top bottom) (values (area-top its) (area-bottom its)))
       (append*
        (for/list ([c (in-inclusive-range (area-left its) (area-right its))])
          (define numbers (for/list ([r (in-inclusive-range top bottom)] #:when (number-at? r c)) r))
          (define end (and (pair? numbers) (if (empty-at? bottom c) bottom (add1 bottom))))      ; an empty last row is meant for them
          (if (and end (empty-at? end c)) (sum-at end c (cons (first numbers) c) (cons (last numbers) c)) '())))]))
  (and (pair? all) (cons 'all all)))

(define (totals s a)
  (cond
    [(and (= (area-top a) (area-bottom a)) (= (area-left a) (area-right a))) #f]
    [else
     (define-values (filled numbers sum its-format)
       (for*/fold ([filled 0] [numbers 0] [sum 0] [its-format #f]) ([l (in-vector (sheet-lines s))] #:when (<= (area-top a) (line-row l) (area-bottom a))
                                                                     [c (in-vector (line-cells l))] #:when (and (<= (area-left a) (cell-column c) (area-right a)) (cell-value c)))
         (if (amount? s c) (values (add1 filled) (add1 numbers) (+ sum (cell-value c)) (or its-format (look-format (look-of s c)))) (values (add1 filled) numbers sum its-format))))
     (define (shown v) (let-values ([(words _color) (format-number its-format v)]) (string-trim words)))
     (if (zero? numbers) (list filled 0 "" "") (list filled numbers (shown sum) (shown (/ sum numbers))))]))

(define most-drawn 50)      ; columns of numbers
(define (charted s a active kind)
  (define one? (and (= (area-top a) (area-bottom a)) (= (area-left a) (area-right a))))
  (define all (within s (if one? (table-at s (car active) (cdr active)) a)))
  (define (value r c) (let ([found (cell-at s r c)]) (and found (cell-value found))))
  (define (number? r c) (let ([found (cell-at s r c)]) (and found (real? (cell-value found)) (not (date-format? (look-format (look-of s found)))))))
  (define columns (range (area-left all) (add1 (area-right all))))
  (define (count-in c from ok?) (for/sum ([r (in-inclusive-range from (area-bottom all))]) (if (ok? r c) 1 0)))
  (define headings?
    (and (< (area-top all) (area-bottom all))
         (for/or ([c (in-list columns)]) (and (string? (value (area-top all) c)) (positive? (count-in c (add1 (area-top all)) number?))))))
  (define first-row (if headings? (add1 (area-top all)) (area-top all)))
  (define numbers (filter (lambda (c) (> (count-in c first-row number?) (count-in c first-row (lambda (r c) (string? (value r c)))))) columns))
  ;; years are no amounts when something stands beside them
  (define (years? c)
    (for/and ([r (in-inclusive-range first-row (area-bottom all))]) (let ([v (value r c)]) (or (not v) (and (real? v) (integer? v) (<= 1900 v 2100))))))
  (define words
    (or (for/first ([c (in-list columns)] #:when (and (not (memv c numbers)) (positive? (count-in c first-row value)))) c)
        (and (pair? numbers) (pair? (cdr numbers)) (years? (car numbers)) (car numbers))))
  (define drawn (remv words numbers))
  ;; the last row is no part of it when it adds up the ones above
  (define (sum? c) (let ([found (cell-at s (area-bottom all) c)]) (or (not found) (and (cell-formula found) (regexp-match? #px"^(?i:sum|subtotal)[(]" (formula->string (cell-formula found)))))))
  (define last-row
    (if (and one? (pair? drawn) (< (add1 first-row) (area-bottom all)) (andmap sum? drawn) (ormap (lambda (c) (value (area-bottom all) c)) drawn))
        (sub1 (area-bottom all))
        (area-bottom all)))
  (define its (cond [(and (eq? kind 'pie) (memv (cdr active) drawn)) (list (cdr active))] [(> (length drawn) most-drawn) (take drawn most-drawn)] [else drawn]))
  (and (pair? its)
       (list 'add-chart kind (and headings? (row-number s (area-top all))) (cons (row-number s first-row) (row-number s last-row))
             (and words (column-number s words)) (map (lambda (c) (column-number s c)) its))))

;; ---- columns made of others -------------------------------------------------------------------------

(define (column-split s column separator name)
  (define pieces
    (for*/list ([l (in-vector (sheet-lines s))] [c (in-value (cell-in l column))] #:when (and c (string? (cell-value c)) (not (cell-formula c)))
                [parts (in-value (map string-trim (string-split (cell-value c) separator #:trim? #f)))] #:when (> (length parts) 1))
      (cons (row-number s (line-row l)) parts)))
  (define more (sub1 (for/fold ([n 1]) ([p (in-list pieces)]) (max n (length (cdr p))))))
  (define at (column-number s column))
  (and (positive? more)
       (list 'all
             (list 'insert-columns (add1 at) more)
             (list 'cells
                   (append (if (and name (not (assv (row-number s 0) pieces))) (for/list ([i (in-range more)]) (list (row-number s 0) (+ at i 1) (format "~a ~a" name (+ i 2)))) '())
                           (for*/list ([p (in-list pieces)] [(part i) (in-indexed (cdr p))]) (list (car p) (+ at i) part)))))))

(define (columns-merged s a joiner)
  (define-values (left right) (values (area-left a) (min (area-right a) (sub1 (sheet-columns s)))))
  (and (< left right)
       (list 'all
             (list 'cells
                   (for/list ([l (in-vector (sheet-lines s))])
                     (define texts (for*/list ([c (in-inclusive-range left right)] [t (in-value (text-of s (line-row l) c))] #:unless (string=? t "")) t))
                     (list (row-number s (line-row l)) (column-number s left) (string-join texts joiner))))
             (list 'delete-columns (column-number s (add1 left)) (column-number s right)))))

;; ---- which rows -------------------------------------------------------------------------------------

(define (rows-without s a conditions)
  (define tests
    (for/list ([k (in-list conditions)])
      (define column (visible-index (sheet-hidden-columns s) (condition-column k)))
      (cons column (meets k (order-of s a column)))))
  (for*/list ([r (in-inclusive-range (area-top a) (min (area-bottom a) (sub1 (sheet-rows s))))]
              #:unless (for/and ([t (in-list tests)]) ((cdr t) r (car t) s)))
    (row-number s r)))
(define (filtered s first conditions)
  (define top (visible-index (sheet-hidden-rows s) first))
  (if (or (null? conditions) (>= top (sheet-rows s))) s (without-rows s (rows-without s (area top 0 (sub1 (sheet-rows s)) 0) conditions))))
(define ((meets k order) r c s)
  (define-values (test words) (values (condition-test k) (string-trim (condition-words k))))
  (define text (string-trim (text-of s r c)))
  (define (same?)
    (or (string-ci=? text words)
        (let ([mine (key-of (cell-at s r c) order)] [other (key-of-words)]) (and mine other (= 0 (car mine) (car other)) (= (cdr mine) (cdr other))))))
  (define (key-of-words) (and (not (string=? words "")) (key-of-text words order)))
  (define (compared ok?)
    (define-values (mine other) (values (key-of (cell-at s r c) order) (key-of-words)))
    (or (not other) (and mine (= (car mine) (car other)) (ok? mine other))))
  (define (has?) (string-contains? (string-foldcase text) (string-foldcase words)))
  (case test
    [(empty) (string=? text "")]
    [(not-empty) (not (string=? text ""))]
    [(contains) (has?)]
    [(contains-not) (or (string=? words "") (not (has?)))]
    [(is) (or (string=? words "") (same?))]
    [(is-not) (or (string=? words "") (not (same?)))]
    [(more) (compared (lambda (a b) (before? b a)))]
    [else (compared before?)]))
