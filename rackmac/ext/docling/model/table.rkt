#lang racket/base
;; Docling tables on the table model (docs/TABULAR-MODE-DESIGN.md §3.4): a DoclingDocument's `tables[i]`
;; read into a `table`, and written back through rackmac/docling/json.rkt (read-only use of Track 2's
;; lossless reader and writer). Pure (no GUI).
;;
;; Reading. Each `data.table_cells` entry becomes the cell at its offsets (text, the three flags) and its
;; spans become merges; the slots a span covers hold no cell. A slot no cell covers is kept as a marked
;; empty cell (extra 'uncovered), so it is written back as no cell. Each cell's whole JSON object (every key,
;; in the order read, number lexemes and all) is kept in its `extra`, with its place in the file's cell
;; order, so an edit changes only what it must. The header rows are the leading rows every cell of which is
;; a column header. `grid` is not stored: it is the cells repeated into the slots they cover, so it is
;; derived whenever a table is written.
;;
;; Writing. A cell whose `extra` is a `dextra` is written from its object: `text`, its offsets, spans and
;; flags are set only where they differ from what the object says, so every other key keeps its place and its
;; spelling. A cell without one (a new row, a pasted cell, a table that came from CSV) takes the class's
;; field order. Cells are written in the order they were read, new ones after them in grid order, and `grid`
;; is regenerated, with a spanning cell repeated in every slot it covers. A table read and written with no
;; edit is therefore the same bytes.
;;
;; Two things about docling-core are not settled by anything on this machine (docling-core is not installed
;; here): how it fills a `grid` slot that no cell covers, and whether it writes rich table cells (a cell
;; holding a `ref` to a group of items). Both corpus tables cover every slot. Here an uncovered slot is
;; written, in `grid`, as the empty cell of the class's own field order, which is what docling-core's
;; `TableData.grid` is understood to build; and a cell with a `ref` key is listed in the meta (`'docling-rich`)
;; for a host to show read-only. tests/table-docling-test.rkt probes both against docling-core when it is
;; installed.
;;
;; Requiring this module registers the Docling format with table/formats.rkt's registry (Save As…, Export…,
;; reading a .docling.json as a table); loaded by an extension, its unload takes the format out again.
(require racket/list racket/string
         "../../../table/model.rkt" "json.rkt"
         (only-in "../../../table/formats.rkt" capabilities table-format register-table-format!))
(provide (struct-out dextra)
         docling-table-count docling-table-item docling-table-caption
         read-docling-table read-docling-item
         docling-table-data docling-table->item docling-table->jdoc
         table->docling-jdoc)

;; extra of a cell read from `table_cells`: its object, and its index in the file's cell list.
(struct dextra (obj order) #:transparent)

(define (uncovered-cell) (make-cell "" #:extra 'uncovered))

;; ---- reading -----------------------------------------------------------------------------------

(define (docling-table-count doc)
  (define ts (jref* (jdoc-value doc) "tables"))
  (if (list? ts) (length ts) 0))

(define (docling-table-item doc i)
  (define ts (jref* (jdoc-value doc) "tables"))
  (and (list? ts) (< -1 i (length ts)) (list-ref ts i)))

;; The text of the table's first caption item, or (values #f #f): (values text ref).
(define (docling-table-caption doc item)
  (define caps (jref item "captions"))
  (define ref (and (pair? caps) (jref (car caps) "$ref")))
  (define m (and (string? ref) (regexp-match #px"^#/texts/([0-9]+)$" ref)))
  (define txt (and m (jref* (jdoc-value doc) "texts" (string->number (cadr m)) "text")))
  (values (and (string? txt) txt) (and txt ref)))

(define (read-docling-table doc i)
  (define item (docling-table-item doc i))
  (and item
       (let-values ([(cap ref) (docling-table-caption doc item)])
         (read-docling-item item #:index i #:caption cap #:caption-ref ref))))

(define (num v) (let ([n (jnumber v)]) (and (exact-integer? n) n)))
(define (flag? obj key) (eq? (jref obj key #f) #t))
(define (rich? obj) (for/or ([k (in-list '("ref" "$ref" "children" "item_ref"))]) (and (assoc k (jobj-fields obj)) #t)))

;; item: the jobj of `tables[i]`. Never raises on odd data: cells with no usable offsets or that overlap one
;; already placed are kept apart (`'docling-lost`) and written back as they were.
(define (read-docling-item item #:index [index #f] #:caption [caption #f] #:caption-ref [caption-ref #f])
  (define data (or (jref item "data") (jobj '())))
  (define cells0 (let ([c (jref data "table_cells")]) (if (list? c) (filter jobj? c) '())))
  (define (offsets obj)   ; (list r0 c0 r1 c1) or #f
    (define r0 (num (jref obj "start_row_offset_idx")))
    (define c0 (num (jref obj "start_col_offset_idx")))
    (define r1 (or (num (jref obj "end_row_offset_idx")) (and r0 (+ r0 (or (num (jref obj "row_span")) 1)))))
    (define c1 (or (num (jref obj "end_col_offset_idx")) (and c0 (+ c0 (or (num (jref obj "col_span")) 1)))))
    (and r0 c0 r1 c1 (<= 0 r0) (<= 0 c0) (< r0 r1) (< c0 c1) (list r0 c0 r1 c1)))
  (define placed (for/list ([o (in-list cells0)] [i (in-naturals)]) (list i o (offsets o))))
  (define nrows (max (or (num (jref data "num_rows")) 0)
                     (for/fold ([m 0]) ([p (in-list placed)]) (if (caddr p) (max m (caddr (caddr p))) m))))
  (define ncols (max (or (num (jref data "num_cols")) 0)
                     (for/fold ([m 0]) ([p (in-list placed)]) (if (caddr p) (max m (cadddr (caddr p))) m))))
  (define grid (for/vector #:length nrows ([r (in-range nrows)])
                 (for/vector #:length ncols ([c (in-range ncols)]) (uncovered-cell))))
  (define taken (make-hash))
  (define lost '())
  (define merges '())
  (define rich '())
  (for ([p (in-list placed)])
    (define i (car p))
    (define obj (cadr p))
    (define o (caddr p))
    (define slots (and o (for*/list ([r (in-range (car o) (caddr o))] [c (in-range (cadr o) (cadddr o))]) (cons r c))))
    (cond
      [(or (not o) (ormap (lambda (s) (hash-ref taken s #f)) slots))
       (set! lost (cons obj lost))]
      [else
       (for ([s (in-list slots)]) (hash-set! taken s #t) (vector-set! (vector-ref grid (car s)) (cdr s) empty-cell))
       (define text (let ([t (jref obj "text")]) (if (string? t) t "")))
       (vector-set! (vector-ref grid (car o)) (cadr o)
                    (make-cell text #:column-header? (flag? obj "column_header") #:row-header? (flag? obj "row_header")
                               #:row-section? (flag? obj "row_section") #:extra (dextra obj i)))
       (when (> (length slots) 1)
         (set! merges (cons (merge (car o) (cadr o) (- (caddr o) (car o)) (- (cadddr o) (cadr o))) merges)))
       (when (rich? obj) (set! rich (cons (cons (car o) (cadr o)) rich)))]))
  ;; header rows: the leading rows whose every cell (a spanning one counts in each row it covers) is a column header
  (define header-rows
    (let ([row-ok (make-vector nrows 'none)])
      (for ([p (in-list placed)] #:when (and (caddr p) (not (memq (cadr p) lost))))
        (define o (caddr p))
        (for ([r (in-range (car o) (caddr o))])
          (vector-set! row-ok r (and (not (eq? (vector-ref row-ok r) #f)) (flag? (cadr p) "column_header")))))
      (let loop ([r 0]) (if (and (< r nrows) (eq? (vector-ref row-ok r) #t)) (loop (add1 r)) r))))
  (define orientation (jref data "orientation"))
  (make-table #:rows (for/list ([row (in-vector grid)]) row)
              #:columns ncols #:header-rows header-rows #:merges merges
              #:meta (hasheq 'docling-item item 'docling-index index 'orientation orientation
                             'caption caption 'caption-ref caption-ref 'docling-caption caption
                             'docling-lost (reverse lost) 'docling-rich (reverse rich))))

;; ---- writing -----------------------------------------------------------------------------------

(define (obj . kvs)
  (jobj (let loop ([l kvs]) (if (null? l) '() (cons (cons (car l) (cadr l)) (loop (cddr l)))))))

;; The class's own field order for a cell with none of its own.
(define (new-cell-obj r0 c0 r1 c1 text col-h? row-h? row-s?)
  (obj "row_span" (- r1 r0) "col_span" (- c1 c0)
       "start_row_offset_idx" r0 "end_row_offset_idx" r1
       "start_col_offset_idx" c0 "end_col_offset_idx" c1
       "text" text "column_header" col-h? "row_header" row-h? "row_section" row-s? "fillable" #f))

(define (same-value? old new)
  (cond [(string? new) (equal? old new)]
        [(boolean? new) (eq? old new)]
        [else (and (jnumber old) (equal? (jnumber old) new))]))

;; The object with `key` set to `val`, unless it already says that (so its lexeme or spelling is kept).
(define (set-if-differs o key val)
  (define old (jref o key 'absent))
  (cond [(and (not (eq? old 'absent)) (same-value? old val)) o]
        ;; a key the cell never had, at its default (a flag false, a span of one): leave it out
        [(and (eq? old 'absent) (or (eq? val #f) (and (member key '("row_span" "col_span")) (eqv? val 1)))) o]
        [else (jset o key val)]))

(define (cell-obj-for t r c r1 c1 cell)
  (define text (cell-text cell))
  (define x (cell-extra cell))
  (define header? (< r (table-header-rows t)))
  (cond
    [(dextra? x)
     (for/fold ([o (dextra-obj x)])
               ([kv (in-list (list (cons "row_span" (- r1 r)) (cons "col_span" (- c1 c))
                                   (cons "start_row_offset_idx" r) (cons "end_row_offset_idx" r1)
                                   (cons "start_col_offset_idx" c) (cons "end_col_offset_idx" c1)
                                   (cons "text" text)
                                   (cons "column_header" (cell-column-header? cell))
                                   (cons "row_header" (cell-row-header? cell))
                                   (cons "row_section" (cell-row-section? cell))))])
       (set-if-differs o (car kv) (cdr kv)))]
    [else (new-cell-obj r c r1 c1 text (or header? (cell-column-header? cell)) (cell-row-header? cell) (cell-row-section? cell))]))

;; The table's `data` as a jobj, from the original (key order, orientation, unknown keys) or from nothing.
(define (docling-table-data t)
  (define item (table-meta-ref t 'docling-item))
  (define data0 (or (and item (jref item "data")) (jobj '())))
  (define nrows (table-nrows t))
  (define ncols (table-ncols t))
  (define merges (table-merges t))
  ;; unit at each slot: (list r c r1 c1) at an origin, 'covered inside a span
  (define covered (make-hash))
  (for ([m (in-list merges)])
    (for* ([r (in-range (merge-row m) (+ (merge-row m) (merge-row-span m)))]
           [c (in-range (merge-col m) (+ (merge-col m) (merge-col-span m)))])
      (hash-set! covered (cons r c) m)))
  (define emitted '())   ; (list order r c obj)
  (define grid-obj (for/vector #:length nrows ([r (in-range nrows)]) (make-vector ncols #f)))
  (for* ([r (in-range nrows)] [c (in-range ncols)])
    (define m (hash-ref covered (cons r c) #f))
    (cond
      [(and m (not (and (= r (merge-row m)) (= c (merge-col m))))) (void)]   ; inside a span: its origin writes it
      [else
       (define r1 (if m (+ r (merge-row-span m)) (add1 r)))
       (define c1 (if m (+ c (merge-col-span m)) (add1 c)))
       (define cell (table-cell t r c))
       (define blank-uncovered?
         (and (eq? (cell-extra cell) 'uncovered) (string=? (cell-text cell) "") (zero? (cell-flags cell)) (not m)))
       (define o (if blank-uncovered?
                     (new-cell-obj r c r1 c1 "" #f #f #f)
                     (cell-obj-for t r c r1 c1 cell)))
       (unless blank-uncovered?
         (set! emitted (cons (list (let ([x (cell-extra cell)]) (if (dextra? x) (dextra-order x) +inf.0)) (+ (* r ncols) c) o)
                             emitted)))
       (for* ([rr (in-range r r1)] [cc (in-range c c1)])
         (vector-set! (vector-ref grid-obj rr) cc o))]))
  (define ordered
    (map caddr (sort emitted (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cadr a) (cadr b))))))))
  (define lost (table-meta-ref t 'docling-lost '()))
  (define orientation (table-meta-ref t 'orientation))
  (define d1
    (for/fold ([d data0]) ([kv (in-list (list (cons "table_cells" (append ordered lost))
                                              (cons "num_rows" nrows)
                                              (cons "num_cols" ncols)
                                              (cons "orientation" (or orientation (and (null? (jobj-fields data0)) "rot_0")))
                                              (cons "grid" (for/list ([row (in-vector grid-obj)]) (vector->list row)))))])
      (cond [(member (car kv) '("table_cells" "grid")) (jset d (car kv) (cdr kv))]
            [(not (cdr kv)) d]
            [else (set-if-differs d (car kv) (cdr kv))])))
  d1)

;; The `tables[i]` object for the table: the original item with `data` replaced, or a new table item.
(define (docling-table->item t #:index [index 0] #:fresh? [fresh? #f])
  (define item (and (not fresh?) (table-meta-ref t 'docling-item)))
  (define data (docling-table-data t))
  (if item
      (jset item "data" data)
      (obj "self_ref" (format "#/tables/~a" index) "parent" (obj "$ref" "#/body") "children" '()
           "content_layer" "body" "label" "table" "prov" '() "captions" '() "references" '() "footnotes" '()
           "data" data "annotations" '())))

;; The document with `tables[index]` replaced by the table (the index it was read from, unless given).
;; An edited caption is written into the text item its `captions` points to.
(define (docling-table->jdoc t doc #:index [index* #f])
  (define index (or index* (table-meta-ref t 'docling-index)))
  (define tables (jref* (jdoc-value doc) "tables"))
  (unless (and (list? tables) index (< -1 index (length tables)))
    (raise-arguments-error 'docling-table->jdoc "the document has no table at that index" "index" index))
  (define item (docling-table->item t #:index index))
  (define root1 (jset (jdoc-value doc) "tables"
                      (for/list ([x (in-list tables)] [i (in-naturals)]) (if (= i index) item x))))
  (define cap (table-meta-ref t 'caption))
  (define cap-ref (table-meta-ref t 'caption-ref))
  (define m (and (string? cap-ref) (regexp-match #px"^#/texts/([0-9]+)$" cap-ref)))
  (define root2
    (if (and m (string? cap) (not (equal? cap (table-meta-ref t 'docling-caption))))
        (let* ([k (string->number (cadr m))] [texts (jref root1 "texts")])
          (if (and (list? texts) (< k (length texts)))
              (jset root1 "texts" (for/list ([x (in-list texts)] [i (in-naturals)])
                                    (if (= i k) (jset x "text" cap) x)))
              root1))
        root1))
  (struct-copy jdoc doc [value root2]))

;; Save As Docling from a table document: a minimal DoclingDocument with the table as the body's one
;; child, and its caption (meta 'caption) as a caption text item under the table. The first #:header-rows rows are column
;; headers, as `table-header-rows` says.
(define (table->docling-jdoc t #:name [name "table"])
  (define cap (let ([c (table-meta-ref t 'caption)]) (and (string? c) (positive? (string-length c)) c)))
  (define t-item
    (let ([i (docling-table->item t #:index 0 #:fresh? #t)])   ; its refs point into the document it came from
      (if cap
          (jset (jset i "children" (list (obj "$ref" "#/texts/0"))) "captions" (list (obj "$ref" "#/texts/0")))
          i)))
  (define cap-item
    (and cap
         (obj "self_ref" "#/texts/0" "parent" (obj "$ref" "#/tables/0") "children" '() "content_layer" "body"
              "label" "caption" "prov" '() "orig" cap "text" cap)))
  (define root
    (obj "schema_name" "DoclingDocument" "version" "1.10.0" "name" name
         "furniture" (obj "self_ref" "#/furniture" "children" '() "content_layer" "furniture" "name" "_root_" "label" "unspecified")
         "body" (obj "self_ref" "#/body"
                     "children" (list (obj "$ref" "#/tables/0"))
                     "content_layer" "body" "name" "_root_" "label" "unspecified")
         "groups" '() "texts" (if cap (list cap-item) '()) "pictures" '() "tables" (list t-item)
         "key_value_items" '() "form_items" '() "pages" (obj)))
  (jdoc root 2 "," ": " #t ""))

;; ---- the Docling format, in table/formats.rkt's registry ------------------------------------------

(define docling-caps (capabilities #t 'any #t #t #f #t #t #t))

(define (docling-name t) (let ([n (table-meta-ref t 'name)]) (if (string? n) n "table")))

(define docling-format
  (table-format 'docling "Docling document" '("docling.json") docling-caps
                (lambda (text ext)
                  (with-handlers ([exn:fail:json-syntax? (lambda (e) (values #f (exn-message e)))])
                    (define doc (string->jdoc text))
                    (define t (read-docling-table doc 0))
                    (values t (and (not t) "This Docling document has no table."))))
                (lambda (t) (values (jdoc->string (table->docling-jdoc t #:name (docling-name t))) #f))
                #f))

(register-table-format! docling-format)
