#lang racket/base
;; The generic table model (docs/TABULAR-MODE-DESIGN.md §2.2-2.4 and §2.6): one table of text cells that
;; CSV and TSV documents, Markdown pipe tables and Docling tables all share. Formats are serializers of
;; it, not owners. Pure (no GUI), and nothing here parses or writes a file format: a reader hands the
;; table its rows and the procedure that turns a row's source slice into cells.
;;
;; A table is mutable and is changed only through rackmac/table/ops.rkt, which applies an operation in
;; place and returns its inverse (the `table-...!` procedures at the end are ops.rkt's, not for hosts).
;; Everything else here reads, or makes the values the operations are built from.
;;
;;   rows      a growable vector of immutable `row`s. A row has a session-only id, its provenance (a slice
;;             of a shared `source` text and its own line terminator, or none), its cells in the order of
;;             the source (parsed on first use and cached, or given directly), the values of columns that
;;             did not exist in the source (`extras`, by column id) and `edited?`. Changing a cell makes a
;;             new row struct, so undo puts the old struct back: provenance and all.
;;   columns   a vector in display order. A column's `src` says which of a row's source cells it shows, or
;;             #f for a column added since the source was read (its values are the rows' extras). That is
;;             the column map: column operations never touch a row.
;;   cells     text (always a string), flags (Docling's column-header, row-header and row-section) and
;;             `extra`, a value the format that read the cell keeps for writing it back, and that the
;;             model carries untouched when the text is edited (the delimited reader keeps (token . text)).
;;   merges    positional rectangles over the grid; the covered slots hold no meaningful cell.
;;   version   changes with every edit, undo and redo included, and never goes back (Shared foundations
;;             item 4's edit-version). The log says what each change touched, so a view repaints that only.
;;
;; Ids (row and column) are fixnums, never reused, and never written to any file.
(require racket/list racket/vector)
(provide
 ;; cells
 (struct-out cell) make-cell empty-cell cell-column-header? cell-row-header? cell-row-section? cell-with-text
 ;; sources and rows
 (struct-out source) (struct-out lazy-row) (struct-out row)
 row-cells row-verbatim? no-extras
 ;; columns and merges
 (struct-out column) column-with (struct-out merge) normalize-merges merge-problems
 ;; the table
 make-table table? table-nrows table-ncols table-header-rows table-columns table-merges table-meta-ref
 table-meta table-source-width table-version table-row table-column table-cell table-cell-text
 table-row-texts table-texts table-columns-pristine? table-merge-at table-copy table-problems
 table-snapshot table-equal?
 table-row-position table-column-position
 ;; anchors on a cell
 (struct-out cell-ref) (struct-out cell-pos) make-cell-ref resolve-cell-ref resolve-cell-locator
 ;; the change log
 (struct-out change) table-change-log table-changes-since change-extent
 ;; for rackmac/table/ops.rkt
 table-new-row! table-new-column! row-with-cell
 table-insert-rows! table-delete-rows! table-put-rows! table-permute-rows!
 table-set-columns! table-set-header-rows! table-set-merges! table-set-meta!
 table-fresh-version! table-log-change!)

;; ---- cells --------------------------------------------------------------------------------------

(struct cell (text flags extra) #:transparent)
(define column-header-bit 0)
(define row-header-bit 1)
(define row-section-bit 2)
(define empty-cell (cell "" 0 #f))

(define (make-cell text #:column-header? [ch #f] #:row-header? [rh #f] #:row-section? [rs #f] #:extra [extra #f])
  (cell text (+ (if ch 1 0) (if rh 2 0) (if rs 4 0)) extra))
(define (cell-column-header? c) (bitwise-bit-set? (cell-flags c) column-header-bit))
(define (cell-row-header? c) (bitwise-bit-set? (cell-flags c) row-header-bit))
(define (cell-row-section? c) (bitwise-bit-set? (cell-flags c) row-section-bit))
;; The same cell with other text: flags and `extra` stay, as an edit of a Docling or delimited cell must.
(define (cell-with-text c text)
  (if (equal? (cell-text c) text) c (cell text (cell-flags c) (cell-extra c))))

;; ---- sources and rows ---------------------------------------------------------------------------

;; The text a reader read, the procedure that turns one row's slice of it into a vector of cells,
;; (parse text start end) -> (vectorof cell), and a tag naming the format and dialect the text is in (any
;; value; a writer compares it with the one it writes, because a slice is verbatim only in its own dialect).
;; Opaque, so two sources are equal only when they are the same.
(struct source (text parse tag))
;; What a reader gives make-table for a row it has not parsed: the slice of `src` from start to end, not
;; counting the row's line terminator, and that terminator (a string), or #f for none.
(struct lazy-row (src start end term))

;; src is a `source` or #f. cache is #f until the row's cells are first needed. extras: column id -> cell,
;; the values of columns the source did not have. edited?: a cell of this row has been changed.
(struct row (id src start end term [cache #:mutable] extras edited?))

(define no-extras (hasheqv))

;; The row's cells in the order of its source, parsed on first use. Shorter than the table is wide when
;; the row is ragged; a column asks for a cell past the end gets an empty one (table-cell).
(define (row-cells r)
  (or (row-cache r)
      (let* ([s (row-src r)]
             [v ((source-parse s) (source-text s) (row-start r) (row-end r))])
        (set-row-cache! r v)
        v)))

;; True when the row can be written as its slice of the source: it has one and no cell was changed. A
;; writer must also check table-columns-pristine?.
(define (row-verbatim? r) (and (row-src r) (not (row-edited? r)) #t))

;; ---- columns and merges -------------------------------------------------------------------------

;; src: the index of the source cell this column shows, or #f for a column of extras. type, align,
;; choices and date-format are what a view or serializer needs to know (design §5.9); values are text.
(struct column (id src type align choices date-format) #:transparent)

(define unset (string->uninterned-symbol "unset"))
(define (column-with c #:type [type unset] #:align [align unset] #:choices [choices unset]
                     #:date-format [df unset])
  (column (column-id c) (column-src c)
          (if (eq? type unset) (column-type c) type)
          (if (eq? align unset) (column-align c) align)
          (if (eq? choices unset) (column-choices c) choices)
          (if (eq? df unset) (column-date-format c) df)))

;; A merged cell: the rectangle from (row, col), row-span rows by col-span columns. The cell that holds its
;; text, flags and extra is the one at (row, col).
(struct merge (row col row-span col-span) #:transparent)

(define (normalize-merges ms)
  (sort ms (lambda (a b) (or (< (merge-row a) (merge-row b))
                             (and (= (merge-row a) (merge-row b)) (< (merge-col a) (merge-col b)))))))

;; What is wrong with a list of merges over a grid, as sentences; '() when it is sound: inside the grid,
;; covering more than one slot, and no two overlapping.
(define (merge-problems ms nrows ncols)
  (append
   (for/list ([m (in-list ms)]
              #:unless (and (>= (merge-row m) 0) (>= (merge-col m) 0)
                            (>= (merge-row-span m) 1) (>= (merge-col-span m) 1)
                            (> (* (merge-row-span m) (merge-col-span m)) 1)
                            (<= (+ (merge-row m) (merge-row-span m)) nrows)
                            (<= (+ (merge-col m) (merge-col-span m)) ncols)))
     (format "merge ~a is not inside a ~a x ~a grid or covers one slot" m nrows ncols))
   (for*/list ([(a i) (in-indexed ms)] [b (in-list (list-tail ms (add1 i)))]
               #:when (and (< (merge-row a) (+ (merge-row b) (merge-row-span b)))
                           (< (merge-row b) (+ (merge-row a) (merge-row-span a)))
                           (< (merge-col a) (+ (merge-col b) (merge-col-span b)))
                           (< (merge-col b) (+ (merge-col a) (merge-col-span a)))))
     (format "merges ~a and ~a overlap" a b))))

;; ---- the change log -----------------------------------------------------------------------------

;; One applied operation, an undo or redo included. from and to are table versions. rows and cols are
;; (lo . hi) position ranges (hi exclusive) as the table is after the change, or #f when none was touched.
;; structure?: rows or columns were added, removed or reordered, or the layout changed (merges, header
;; rows): repaint everything.
(struct change (from to kind rows cols structure?) #:transparent)

;; ---- the table ----------------------------------------------------------------------------------

(struct table ([rows #:mutable] [nrows #:mutable] [columns #:mutable] [header-rows #:mutable]
               [merges #:mutable] [meta #:mutable] source-width
               [version #:mutable] [next-version #:mutable] row-ids column-ids
               [log #:mutable] [log-length #:mutable] [row-index #:mutable]))

(define max-log 8192)

;; rows: a list or vector of (vectorof cell) (a row given directly) or `lazy-row`s. columns: how many; they
;; show source cells 0..columns-1 in order. column-props: a list of hasheq (keys type align choices
;; date-format), one per column from the left. header-rows: how many leading rows are the header.
;; source-width: how many columns the source had (see table-columns-pristine?). meta: a hasheq of whatever
;; the format keeps with the table (a caption, the dialect, line endings).
(define (make-table #:rows [inits '()] #:columns [ncols 0] #:column-props [props '()] #:header-rows [h 0]
                    #:merges [merges '()] #:meta [meta (hasheq)] #:source-width [sw #f])
  (define v (if (vector? inits) inits (list->vector inits)))
  (define n (vector-length v))
  (define rows (make-vector (max 16 n) #f))
  (for ([init (in-vector v)] [i (in-naturals)])
    (vector-set! rows i
                 (if (lazy-row? init)
                     (row i (lazy-row-src init) (lazy-row-start init) (lazy-row-end init) (lazy-row-term init)
                          #f no-extras #f)
                     (row i #f 0 0 #f init no-extras #f))))
  (define columns
    (for/vector #:length ncols ([i (in-range ncols)])
      (define c (column i i 'text #f #f #f))
      (define p (and (< i (length props)) (list-ref props i)))
      (if p
          (column-with c #:type (hash-ref p 'type 'text) #:align (hash-ref p 'align #f)
                       #:choices (hash-ref p 'choices #f) #:date-format (hash-ref p 'date-format #f))
          c)))
  (define t (table rows n columns h (normalize-merges merges) meta sw 0 1 (box n) (box ncols)
                   (list (change #f 0 'open #f #f #t)) 1 #f))
  (define problems (table-problems t))
  (unless (null? problems) (raise-arguments-error 'make-table (car problems)))
  t)

(define (table-meta-ref t key [default #f]) (hash-ref (table-meta t) key default))
(define (table-ncols t) (vector-length (table-columns t)))

(define (table-row t i)
  (unless (and (exact-nonnegative-integer? i) (< i (table-nrows t)))
    (raise-range-error 'table-row "row" "" i t 0 (sub1 (table-nrows t))))
  (vector-ref (table-rows t) i))

(define (table-column t i)
  (unless (and (exact-nonnegative-integer? i) (< i (table-ncols t)))
    (raise-range-error 'table-column "column" "" i t 0 (sub1 (table-ncols t))))
  (vector-ref (table-columns t) i))

;; The cell at row r, display column c. A slot the row has no cell for is the empty cell.
(define (table-cell t r c)
  (define col (table-column t c))
  (define rw (table-row t r))
  (define s (column-src col))
  (if s
      (let ([cells (row-cells rw)]) (if (< s (vector-length cells)) (vector-ref cells s) empty-cell))
      (hash-ref (row-extras rw) (column-id col) empty-cell)))

(define (table-cell-text t r c) (cell-text (table-cell t r c)))
(define (table-row-texts t r) (for/list ([c (in-range (table-ncols t))]) (table-cell-text t r c)))
(define (table-texts t) (for/list ([r (in-range (table-nrows t))]) (table-row-texts t r)))

;; True when the columns are the source's, untouched: the first source-width source cells, in order, none
;; added. Only then can an untouched row be written as its slice.
(define (table-columns-pristine? t)
  (define cols (table-columns t))
  (and (table-source-width t)
       (= (vector-length cols) (table-source-width t))
       (for/and ([c (in-vector cols)] [i (in-naturals)]) (eqv? (column-src c) i))))

;; The merge that covers slot (r, c), or #f.
(define (table-merge-at t r c)
  (for/first ([m (in-list (table-merges t))]
              #:when (and (<= (merge-row m) r) (< r (+ (merge-row m) (merge-row-span m)))
                          (<= (merge-col m) c) (< c (+ (merge-col m) (merge-col-span m)))))
    m))

;; A second table that shares the rows (immutable) but changes on its own: for Docling's tables, which are
;; edited on a copy and put back by replacing the snip. The two share their id counters, so a row or column
;; made on either has an id the other will never give out, and an operation built on a copy fits the original.
(define (table-copy t)
  (table (vector-copy (table-rows t)) (table-nrows t) (table-columns t) (table-header-rows t)
         (table-merges t) (table-meta t) (table-source-width t)
         (table-version t) (table-next-version t) (table-row-ids t) (table-column-ids t)
         (table-log t) (table-log-length t) #f))

;; What is wrong with the table, as sentences; '() when it is sound. A test of every operation.
(define (table-problems t)
  (define n (table-nrows t))
  (define ids (for/list ([i (in-range n)]) (let ([r (vector-ref (table-rows t) i)]) (and r (row-id r)))))
  (append
   (if (<= 0 (table-header-rows t) n) '() (list (format "header-rows ~a is not within 0..~a" (table-header-rows t) n)))
   (if (<= n (vector-length (table-rows t))) '() (list "nrows exceeds the vector"))
   (if (andmap values ids) '() (list "a row slot below nrows is empty"))
   (if (= (length ids) (length (remove-duplicates ids))) '() (list "two rows share an id"))
   (let ([cids (for/list ([c (in-vector (table-columns t))]) (column-id c))])
     (if (= (length cids) (length (remove-duplicates cids))) '() (list "two columns share an id")))
   (merge-problems (table-merges t) n (table-ncols t))))

;; The table as plain data, with every row's cells parsed: what two tables are compared by. Nothing of the
;; version, the log or the id counters; those are not content.
(define (table-snapshot t)
  (list (table-header-rows t)
        (for/list ([c (in-vector (table-columns t))])
          (list (column-id c) (column-src c) (column-type c) (column-align c) (column-choices c)
                (column-date-format c)))
        (table-merges t)
        (sort (hash->list (table-meta t)) symbol<? #:key car)
        (for/list ([i (in-range (table-nrows t))])
          (define r (vector-ref (table-rows t) i))
          (list (row-id r) (row-src r) (row-start r) (row-end r) (row-term r) (row-edited? r)
                (vector->list (row-cells r))
                (sort (hash->list (row-extras r)) < #:key car)))))

(define (table-equal? a b) (equal? (table-snapshot a) (table-snapshot b)))

;; ---- ids and positions --------------------------------------------------------------------------

;; Where the row with this id is now, or #f if it is gone. The index is built on first use after the rows
;; were added, removed or reordered.
(define (table-row-position t id)
  (define idx
    (or (table-row-index t)
        (let ([h (make-hasheqv)])
          (for ([i (in-range (table-nrows t))]) (hash-set! h (row-id (vector-ref (table-rows t) i)) i))
          (set-table-row-index! t h)
          h)))
  (hash-ref idx id #f))

(define (table-column-position t id)
  (for/first ([c (in-vector (table-columns t))] [i (in-naturals)] #:when (eqv? (column-id c) id)) i))

;; ---- anchors on a cell (design §2.6) -------------------------------------------------------------

;; locator: ((row-id . column-id) . offset), Track 0's form for a document a model owns, the offset inside
;; the cell's text. text: the cell's text when the reference was made. A locator names a cell by ids, so a
;; sort or an edit elsewhere does not move it; the text decides whether it is still the same suggestion.
(struct cell-ref (locator text) #:transparent)
;; Where a reference points now.
(struct cell-pos (row col offset) #:transparent)

(define (make-cell-ref t r c [offset 0])
  (define txt (table-cell-text t r c))
  (unless (<= 0 offset (string-length txt)) (raise-range-error 'make-cell-ref "offset" "" offset txt 0 (string-length txt)))
  (cell-ref (cons (cons (row-id (table-row t r)) (column-id (table-column t c))) offset) txt))

;; A `cell-pos`, or why the locator no longer points anywhere: 'row-deleted or 'column-deleted.
(define (resolve-cell-locator t loc)
  (define r (table-row-position t (car (car loc))))
  (define c (table-column-position t (cdr (car loc))))
  (cond [(not r) 'row-deleted]
        [(not c) 'column-deleted]
        [else (cell-pos r c (cdr loc))]))

;; A `cell-pos`, or the reason the reference is stale: 'row-deleted, 'column-deleted, or 'text-changed
;; (the cell is there but no longer holds the text the reference was made on).
(define (resolve-cell-ref t ref)
  (define p (resolve-cell-locator t (cell-ref-locator ref)))
  (cond [(symbol? p) p]
        [(not (equal? (table-cell-text t (cell-pos-row p) (cell-pos-col p)) (cell-ref-text ref))) 'text-changed]
        [else p]))

;; ---- the log ------------------------------------------------------------------------------------

;; Every change since the table was made, oldest first (the last 8,192; older ones are dropped).
(define (table-change-log t) (reverse (table-log t)))

;; The changes made after version v, oldest first: '() when the table is at v, #f when v is older than
;; the log (repaint everything).
(define (table-changes-since t v)
  (let loop ([log (table-log t)] [acc '()])
    (cond [(null? log) #f]
          [(eqv? (change-to (car log)) v) acc]
          [else (loop (cdr log) (cons (car log) acc))])))

;; What a list of changes touched together: (values rows cols structure?), the ranges as in `change`, or
;; #f for none. When structure? is true the ranges do not matter.
(define (change-extent cs)
  (define (join a b) (cond [(not a) b] [(not b) a] [else (cons (min (car a) (car b)) (max (cdr a) (cdr b)))]))
  (for/fold ([rows #f] [cols #f] [structure? #f]) ([c (in-list cs)])
    (values (join rows (change-rows c)) (join cols (change-cols c)) (or structure? (change-structure? c)))))

;; ---- for rackmac/table/ops.rkt ------------------------------------------------------------------

;; A row of no source with fresh id; cells is a vector of cells (empty: every cell missing).
(define (table-new-row! t [cells (vector)])
  (define id (unbox (table-row-ids t)))
  (set-box! (table-row-ids t) (add1 id))
  (row id #f 0 0 #f cells no-extras #t))

;; A column of extras with a fresh id.
(define (table-new-column! t)
  (define id (unbox (table-column-ids t)))
  (set-box! (table-column-ids t) (add1 id))
  (column id #f 'text #f #f #f))

;; The row with its cell under column `col` replaced: a new struct, the old one untouched.
(define (row-with-cell r col c)
  (define s (column-src col))
  (if s
      (let* ([old (row-cells r)]
             [v (make-vector (max (vector-length old) (add1 s)) empty-cell)])
        (vector-copy! v 0 old)
        (vector-set! v s c)
        (row (row-id r) (row-src r) (row-start r) (row-end r) (row-term r) v (row-extras r) #t))
      (row (row-id r) (row-src r) (row-start r) (row-end r) (row-term r) (row-cache r)
           (hash-set (row-extras r) (column-id col) c) #t)))

(define (table-insert-rows! t pos rows)
  (define k (length rows))
  (define n (table-nrows t))
  (define cap (vector-length (table-rows t)))
  (when (> (+ n k) cap)
    (define nv (make-vector (max (* 2 cap) (+ n k)) #f))
    (vector-copy! nv 0 (table-rows t) 0 n)
    (set-table-rows! t nv))
  (define v (table-rows t))
  (vector-copy! v (+ pos k) v pos n)
  (for ([r (in-list rows)] [i (in-naturals pos)]) (vector-set! v i r))
  (set-table-nrows! t (+ n k))
  (set-table-row-index! t #f))

;; Removes rows pos..pos+count-1 and returns them as a list.
(define (table-delete-rows! t pos count)
  (define n (table-nrows t))
  (define v (table-rows t))
  (define removed (for/list ([i (in-range pos (+ pos count))]) (vector-ref v i)))
  (vector-copy! v pos v (+ pos count) n)
  (for ([i (in-range (- n count) n)]) (vector-set! v i #f))
  (set-table-nrows! t (- n count))
  (set-table-row-index! t #f)
  removed)

;; Puts rows (a list of (pos . row)) in place of the rows there; they must have the same ids, so the id
;; index stays. Returns the rows they replaced as the same kind of list.
(define (table-put-rows! t entries)
  (for/list ([e (in-list entries)])
    (define old (vector-ref (table-rows t) (car e)))
    (vector-set! (table-rows t) (car e) (cdr e))
    (cons (car e) old)))

;; New row lo+i is the old row lo+(perm i), for i in 0..(length perm)-1.
(define (table-permute-rows! t lo perm)
  (define v (table-rows t))
  (define old (for/vector #:length (vector-length perm) ([i (in-range (vector-length perm))]) (vector-ref v (+ lo i))))
  (for ([i (in-range (vector-length perm))]) (vector-set! v (+ lo i) (vector-ref old (vector-ref perm i))))
  (set-table-row-index! t #f))

(define (table-set-columns! t cols) (set-table-columns! t cols))
(define (table-set-header-rows! t n) (set-table-header-rows! t n))
(define (table-set-merges! t ms) (set-table-merges! t (normalize-merges ms)))
(define (table-set-meta! t m) (set-table-meta! t m))

;; A version no table has had; the version becomes it.
(define (table-fresh-version! t)
  (define v (table-next-version t))
  (set-table-next-version! t (add1 v))
  (set-table-version! t v)
  v)

(define (table-log-change! t c)
  (set-table-log! t (cons c (table-log t)))
  (set-table-log-length! t (add1 (table-log-length t)))
  (when (> (table-log-length t) max-log)
    (set-table-log! t (take (table-log t) (quotient max-log 2)))
    (set-table-log-length! t (quotient max-log 2))))
