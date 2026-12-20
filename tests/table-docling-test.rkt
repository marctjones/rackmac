#lang racket/base
;; table/docling.rkt (docs/TABULAR-MODE-DESIGN.md §3.4): Docling tables on the table model. The two corpus
;; tables of tests/data/docling/ come back byte for byte untouched; an edit changes only that cell's `text`
;; and its `grid` copies; new cells take the class's field order; Save As Docling writes a minimal document.
;; When docling-core is installed (tests/docling-oracle.rkt) every file written here is loaded by it too,
;; and the two open questions of §3.4 are probed against it; without it they are skipped, once, in words.
(require rackunit racket/list racket/file racket/string racket/system racket/port racket/runtime-path
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/table/model.rkt" "../rackmac/table/ops.rkt"
         "../rackmac/ext/docling/model/table.rkt" "docling-oracle.rkt"
         (only-in "../rackmac/table/formats.rkt" find-format table-format-name)
         "../rackmac/owner.rkt")

(define-runtime-path fixtures "data/docling")
(define-runtime-path docling-table-module "../rackmac/ext/docling/model/table.rkt")
(define-runtime-path formats-module "../rackmac/table/formats.rkt")
(define-runtime-path owner-module "../rackmac/owner.rkt")
(define (fixture name) (file->string (build-path fixtures name)))
(define small (fixture "tablecell.docx.json"))   ; 3 x 3, no spans
(define wide (fixture "2305.03393v1-pg9.json"))  ; 6 x 8, six spanning cells, bboxes, a caption

(unless (docling-core-available?)
  (displayln "table-docling-test: docling-core is not installed; the oracle checks and probes are skipped."))
(define (oracle-ok! text label)
  (check-equal? (validate-with-docling-core (list text)) '() label))

;; Where two JSON values differ: a list of paths ("tables" 0 "data" "grid" 1 2 "text"), leaf level.
(define (diff a b [path '()])
  (cond
    [(and (jobj? a) (jobj? b))
     (define ka (map car (jobj-fields a)))
     (define kb (map car (jobj-fields b)))
     (if (equal? ka kb)
         (append* (for/list ([k ka]) (diff (jref a k) (jref b k) (append path (list k)))))
         (list (append path (list 'keys))))]
    [(and (list? a) (list? b))
     (if (= (length a) (length b))
         (append* (for/list ([x a] [y b] [i (in-naturals)]) (diff x y (append path (list i)))))
         (list (append path (list 'length))))]
    [(and (jnum? a) (jnum? b)) (if (equal? (jnum-text a) (jnum-text b)) '() (list path))]
    [else (if (equal? a b) '() (list path))]))

(define (write-table t doc) (jdoc->string (docling-table->jdoc t doc)))
(define (reread text) (read-docling-table (string->jdoc text) 0))

;; ---- reading --------------------------------------------------------------------------------------

;; ---- the format registry --------------------------------------------------------------------------

(test-case "Docling's format joins table/formats.rkt's registry when this module is required"
  (check-equal? (table-format-name (find-format 'docling)) "Docling document"))

;; As an extension loads it: a fresh instance of this module and of the registry, owner.rkt shared (it holds
;; `current-extension`), the extension current. Its unload takes the format out; the built-ins stay.
(test-case "loaded by an extension, Docling's format leaves when the extension unloads"
  (define here (current-namespace))
  (define ns (make-base-namespace))
  (namespace-attach-module here owner-module ns)
  (define e (make-extension 'docling-probe))
  (define (keys)
    (parameterize ([current-namespace ns])
      (map (dynamic-require formats-module 'table-format-key) ((dynamic-require formats-module 'registered-formats)))))
  (parameterize ([current-namespace ns] [current-extension e]) (dynamic-require docling-table-module #f))
  (check-equal? (keys) '(csv tsv semicolon markdown docling))
  (unload-extension! e)
  (check-equal? (keys) '(csv tsv semicolon markdown))
  (check-equal? (table-format-name (find-format 'docling)) "Docling document"))

(test-case "the 3 x 3 table: texts, a header row, no merges, the original cell objects kept"
  (define t (read-docling-table (string->jdoc small) 0))
  (check-equal? (table-texts t) '(("Tab1" "Tab2" "Tab3") ("A" "B" "C") ("D" "E" "F")))
  (check-equal? (table-header-rows t) 1)
  (check-equal? (table-merges t) '())
  (check-true (cell-column-header? (table-cell t 0 1)))
  (check-false (cell-column-header? (table-cell t 1 1)))
  (check-true (dextra? (cell-extra (table-cell t 2 2))))
  (check-equal? (dextra-order (cell-extra (table-cell t 2 2))) 8))

(test-case "the 6 x 8 table: spans become merges, covered slots are empty, bboxes stay in the cell objects"
  (define t (read-docling-table (string->jdoc wide) 0))
  (check-equal? (list (table-nrows t) (table-ncols t)) '(6 8))
  (check-equal? (length (table-merges t)) 6)
  (check-not-false (member (merge 0 3 1 3) (table-merges t)))   ; "TEDs" over three columns
  (check-not-false (member (merge 0 0 2 1) (table-merges t)))   ; "# enc-layers" over two rows
  (check-equal? (table-header-rows t) 2)
  (check-equal? (table-cell-text t 0 0) "# enc-layers")
  (check-equal? (table-cell-text t 1 0) "")          ; covered by the span above it
  (check-equal? (table-cell-text t 0 4) "")
  (check-equal? (table-cell-text t 2 3) "0.965 0.969")
  (check-equal? (jref (jref (dextra-obj (cell-extra (table-cell t 0 0))) "bbox") "coord_origin") "TOPLEFT")
  (check-true (string-prefix? (table-meta-ref t 'caption) "Table 1. HPO performed"))
  (check-equal? (table-meta-ref t 'caption-ref) "#/texts/5")
  (check-equal? (table-meta-ref t 'orientation) "rot_0"))

;; ---- untouched: byte for byte --------------------------------------------------------------------

(test-case "both corpus tables are written back byte for byte, untouched"
  (for ([text (list small wide)])
    (define doc (string->jdoc text))
    (define t (read-docling-table doc 0))
    (check-equal? (write-table t doc) text)
    (oracle-ok! (write-table t doc) "untouched")))

(test-case "a table read twice and written is the same, and reading does not alter the document"
  (define doc (string->jdoc wide))
  (define t1 (read-docling-table doc 0))
  (define t2 (read-docling-table doc 0))
  (check-true (table-equal? t1 t2))
  (check-equal? (jdoc->string doc) wide))

;; ---- edits -----------------------------------------------------------------------------------------

(define (edit! t . entries) (apply-op! t (op:set-cells t entries)) t)

(test-case "after a cell edit only that cell's text and its grid copy change"
  (define doc (string->jdoc small))
  (define t (edit! (read-docling-table doc 0) '(1 1 "Bee")))
  (define out (write-table t doc))
  (define changed (diff (jdoc-value doc) (jdoc-value (string->jdoc out))))
  (check-equal? (sort (map (lambda (p) (apply string-append (map (lambda (x) (format "/~a" x)) p))) changed) string<?)
                (sort (list "/tables/0/data/table_cells/4/text" "/tables/0/data/grid/1/1/text") string<?))
  (check-true (string-contains? out "\"text\": \"Bee\""))
  (oracle-ok! out "one cell edited"))

(test-case "editing a spanning cell changes its text in every grid slot it covers, and nothing else"
  (define doc (string->jdoc wide))
  (define t (edit! (read-docling-table doc 0) '(0 3 "TEDs (score)")))
  (define out (write-table t doc))
  (define changed (map (lambda (p) (apply string-append (map (lambda (x) (format "/~a" x)) p)))
                       (diff (jdoc-value doc) (jdoc-value (string->jdoc out)))))
  (define idx (for/first ([c (jref* (jdoc-value doc) "tables" 0 "data" "table_cells")] [i (in-naturals)]
                          #:when (equal? (jref c "text") "TEDs")) i))
  (check-equal? (sort changed string<?)
                (sort (list (format "/tables/0/data/table_cells/~a/text" idx)
                            "/tables/0/data/grid/0/3/text" "/tables/0/data/grid/0/4/text" "/tables/0/data/grid/0/5/text")
                      string<?))
  (oracle-ok! out "spanning cell edited"))

(test-case "an edited text is escaped the way the file escapes it; untouched strings keep their spelling"
  (define doc (string->jdoc small))
  (define t (edit! (read-docling-table doc 0) '(0 0 "Café \"x\"\nline")))
  (define out (write-table t doc))
  (check-true (string-contains? out "\"Caf\\u00e9 \\\"x\\\"\\nline\""))
  (check-equal? (table-cell-text (reread out) 0 0) "Café \"x\"\nline"))

(test-case "moving a row rewrites offsets and keeps the cells' other keys; the file is still sound"
  (define doc (string->jdoc small))
  (define t (read-docling-table doc 0))
  (apply-op! t (op:sort-rows t '((0 descending))))
  (define out (write-table t doc))
  (define u (reread out))
  (check-equal? (table-texts u) '(("Tab1" "Tab2" "Tab3") ("D" "E" "F") ("A" "B" "C")))
  (check-equal? (table-header-rows u) 1)
  (define cells (jref* (jdoc-value (string->jdoc out)) "tables" 0 "data" "table_cells"))
  ;; the cell list keeps the order it was read in; the moved cells have new offsets
  (check-equal? (map (lambda (c) (jref c "text")) cells) '("Tab1" "Tab2" "Tab3" "A" "B" "C" "D" "E" "F"))
  (check-equal? (jnumber (jref (list-ref cells 3) "start_row_offset_idx")) 2)   ; A is now the last row
  (check-equal? (jnumber (jref (list-ref cells 3) "end_row_offset_idx")) 3)
  (check-equal? (jnumber (jref (list-ref cells 6) "start_row_offset_idx")) 1)
  (oracle-ok! out "sorted"))

(test-case "a new row and a new column take the class's field order, header flags by the header rows"
  (define doc (string->jdoc small))
  (define t (read-docling-table doc 0))
  (apply-op! t (op:insert-rows t 3 1 #:texts '(("G" "H" "I"))))
  (apply-op! t (op:insert-columns t 3 1))
  (edit! t '(1 3 "X"))
  (define out (write-table t doc))
  (define d (jref* (jdoc-value (string->jdoc out)) "tables" 0 "data"))
  (check-equal? (list (jnumber (jref d "num_rows")) (jnumber (jref d "num_cols"))) '(4 4))
  (define cells (jref d "table_cells"))
  (define g (findf (lambda (c) (equal? (jref c "text") "G")) cells))
  (check-equal? (map car (jobj-fields g))
                '("row_span" "col_span" "start_row_offset_idx" "end_row_offset_idx" "start_col_offset_idx"
                  "end_col_offset_idx" "text" "column_header" "row_header" "row_section" "fillable"))
  (check-equal? (jref g "column_header") #f)
  (define x (findf (lambda (c) (equal? (jref c "text") "X")) cells))
  (check-equal? (jnumber (jref x "start_col_offset_idx")) 3)
  (check-equal? (length (jref d "grid")) 4)
  (check-equal? (map length (jref d "grid")) '(4 4 4 4))
  (check-equal? (table-texts (reread out)) '(("Tab1" "Tab2" "Tab3" "") ("A" "B" "C" "X") ("D" "E" "F" "") ("G" "H" "I" "")))
  (oracle-ok! out "rows and columns added"))

(test-case "a row inserted inside the header is a header row"
  (define doc (string->jdoc wide))
  (define t (read-docling-table doc 0))
  (check-equal? (table-header-rows t) 2)
  (apply-op! t (op:insert-rows t 1 1 #:texts '(("" "" "" "p" "q" "r" "" ""))))
  (define out (write-table t doc))
  (define u (reread out))
  (check-equal? (table-header-rows u) 3)
  (check-equal? (table-nrows u) 7)
  (check-equal? (table-cell-text u 1 4) "q")
  (check-true (cell-column-header? (table-cell u 1 4)))
  (oracle-ok! out "row inserted in the header"))

(test-case "deleting rows and columns around a merge shrinks it; the grid repeats what is left"
  (define doc (string->jdoc wide))
  (define t (read-docling-table doc 0))
  (apply-op! t (op:delete-columns t 4 1))   ; a column inside the three-wide "TEDs"
  (define out (write-table t doc))
  (define u (reread out))
  (check-equal? (table-ncols u) 7)
  (check-not-false (member (merge 0 3 1 2) (table-merges u)))
  (oracle-ok! out "merge shrunk"))

(test-case "the caption is a property of the table, written into the text item it points to"
  (define doc (string->jdoc wide))
  (define t (read-docling-table doc 0))
  (apply-op! t (op:set-meta t 'caption "Table 1. Edited."))
  (define out (write-table t doc))
  (check-equal? (jref* (jdoc-value (string->jdoc out)) "texts" 5 "text") "Table 1. Edited.")
  (check-equal? (table-meta-ref (reread out) 'caption) "Table 1. Edited.")
  (check-equal? (diff (jdoc-value doc) (jdoc-value (string->jdoc out))) '(("texts" 5 "text")))
  (oracle-ok! out "caption edited"))

;; ---- odd data: never raises ----------------------------------------------------------------------

(define (item-of cells #:rows [rows 2] #:cols [cols 2] #:grid [grid #f])
  (string->jdoc
   (format "{\"tables\": [{\"self_ref\": \"#/tables/0\", \"data\": {\"table_cells\": ~a, \"num_rows\": ~a, \"num_cols\": ~a, \"grid\": ~a}}]}"
           cells rows cols (or grid "[]"))))
(define (c r c0 text #:rs [rs 1] #:cs [cs 1])
  (format "{\"row_span\": ~a, \"col_span\": ~a, \"start_row_offset_idx\": ~a, \"end_row_offset_idx\": ~a, \"start_col_offset_idx\": ~a, \"end_col_offset_idx\": ~a, \"text\": ~s, \"column_header\": false, \"row_header\": false, \"row_section\": false, \"fillable\": false}"
          rs cs r (+ r rs) c0 (+ c0 cs) text))

(test-case "a slot no cell covers reads empty and is written as no cell; typing in it makes one"
  (define doc (item-of (format "[~a, ~a, ~a]" (c 0 0 "a") (c 0 1 "b") (c 1 0 "c"))))
  (define t (read-docling-table doc 0))
  (check-equal? (table-texts t) '(("a" "b") ("c" "")))
  (define out (write-table t doc))
  (define d (jref* (jdoc-value (string->jdoc out)) "tables" 0 "data"))
  (check-equal? (length (jref d "table_cells")) 3)
  (check-equal? (jref (list-ref (list-ref (jref d "grid") 1) 1) "text") "")
  (check-equal? (jnumber (jref (list-ref (list-ref (jref d "grid") 1) 1) "start_col_offset_idx")) 1)
  (edit! t '(1 1 "d"))
  (define d2 (jref* (jdoc-value (string->jdoc (write-table t doc))) "tables" 0 "data"))
  (check-equal? (map (lambda (x) (jref x "text")) (jref d2 "table_cells")) '("a" "b" "c" "d")))

(test-case "overlapping or unplaceable cells are kept as they were, not dropped, and nothing raises"
  (define doc (item-of (format "[~a, ~a, {\"text\": \"no offsets\"}]" (c 0 0 "a" #:cs 2) (c 0 1 "b")) #:rows 1 #:cols 2))
  (define t (read-docling-table doc 0))
  (check-equal? (table-texts t) '(("a" "")))
  (define out (write-table t doc))
  (define cells (jref* (jdoc-value (string->jdoc out)) "tables" 0 "data" "table_cells"))
  (check-equal? (map (lambda (x) (jref x "text")) cells) '("a" "b" "no offsets")))

(test-case "no data, no cells, a number lexeme: an empty table is made, nothing raises"
  (check-equal? (table-nrows (read-docling-item (jobj '()))) 0)
  (define doc (string->jdoc "{\"tables\": [{\"data\": {\"table_cells\": [], \"num_rows\": 0, \"num_cols\": 0}}]}"))
  (define t (read-docling-table doc 0))
  (check-equal? (list (table-nrows t) (table-ncols t)) '(0 0))
  (check-false (read-docling-table doc 1)))

(test-case "a cell that holds a ref is listed, for a host to show read-only"
  (define rich "{\"row_span\": 1, \"col_span\": 1, \"start_row_offset_idx\": 0, \"end_row_offset_idx\": 1, \"start_col_offset_idx\": 1, \"end_col_offset_idx\": 2, \"text\": \"b\", \"ref\": {\"$ref\": \"#/groups/0\"}}")
  (define doc (item-of (format "[~a, ~a]" (c 0 0 "a") rich) #:rows 1))
  (define t (read-docling-table doc 0))
  (check-equal? (table-meta-ref t 'docling-rich) '((0 . 1)))
  (define cells (jref* (jdoc-value (string->jdoc (write-table t doc))) "tables" 0 "data" "table_cells"))
  (check-equal? (jref (jref (cadr cells) "ref") "$ref") "#/groups/0")
  (check-equal? (map car (jobj-fields (cadr cells)))
                '("row_span" "col_span" "start_row_offset_idx" "end_row_offset_idx" "start_col_offset_idx"
                  "end_col_offset_idx" "text" "ref")))

;; ---- Save As Docling ----------------------------------------------------------------------------

(test-case "Save As Docling writes a minimal document that reads back as the same table"
  (define t (make-table #:rows (list (vector (make-cell "ID") (make-cell "Matter"))
                                     (vector (make-cell "1") (make-cell "Acme, \"Inc.\"")))
                        #:columns 2 #:header-rows 1 #:meta (hasheq 'caption "Table of matters")))
  (define doc (table->docling-jdoc t #:name "matters"))
  (define text (jdoc->string doc))
  (define parsed (string->jdoc text))
  (check-equal? (jref (jdoc-value parsed) "schema_name") "DoclingDocument")
  (check-equal? (jref (jdoc-value parsed) "version") "1.10.0")
  (check-equal? (jref (jdoc-value parsed) "name") "matters")
  (check-equal? (jref* (jdoc-value parsed) "body" "children") (list (jobj '(("$ref" . "#/tables/0")))))
  (check-equal? (jref* (jdoc-value parsed) "texts" 0 "label") "caption")
  (check-equal? (jref* (jdoc-value parsed) "tables" 0 "captions") (list (jobj '(("$ref" . "#/texts/0")))))
  (define u (read-docling-table parsed 0))
  (check-equal? (table-texts u) '(("ID" "Matter") ("1" "Acme, \"Inc.\"")))
  (check-equal? (table-header-rows u) 1)
  (check-true (cell-column-header? (table-cell u 0 1)))
  (check-false (cell-column-header? (table-cell u 1 1)))
  (check-equal? (table-meta-ref u 'caption) "Table of matters")
  ;; and it is a stable document: reading and writing it again changes nothing
  (check-equal? (write-table u parsed) text)
  (oracle-ok! text "minimal document"))

(test-case "Save As Docling of a table with merges and no caption"
  (define t (make-table #:rows (list (vector (make-cell "A") empty-cell) (vector (make-cell "b") (make-cell "c")))
                        #:columns 2 #:header-rows 1 #:merges (list (merge 0 0 1 2))))
  (define text (jdoc->string (table->docling-jdoc t)))
  (define u (read-docling-table (string->jdoc text) 0))
  (check-equal? (table-merges u) (list (merge 0 0 1 2)))
  (check-equal? (table-texts u) '(("A" "") ("b" "c")))
  (oracle-ok! text "merged minimal document"))

;; ---- docling-core probes (skipped when it is not installed) ---------------------------------------

(define python (or (find-executable-path "python3") (find-executable-path "python")))

;; §3.4's first open question: the `grid` slot no cell covers. The writer assumes docling-core builds it as an
;; empty cell of the class's own field order (what `new-cell-obj` writes). Remove the last cell of the 3 x 3
;; table and ask docling-core what it puts at that slot. The second question (rich cells) cannot be probed
;; without a document that has one; none exists in the corpus.
(test-case "probe: docling-core's grid slot for a position no cell covers is the empty cell the writer assumes"
  (when (docling-core-available?)
    (define doc (string->jdoc small))
    (define cells (jref* (jdoc-value doc) "tables" 0 "data" "table_cells"))
    (define data (jset (jref* (jdoc-value doc) "tables" 0 "data") "table_cells" (drop-right cells 1)))
    (define item (jset (jref* (jdoc-value doc) "tables" 0) "data" data))
    (define broken (struct-copy jdoc doc [value (jset (jdoc-value doc) "tables" (list item))]))
    (define dir (make-temporary-file "table-docling~a" 'directory))
    (define p (build-path dir "uncovered.json"))
    (display-to-file (jdoc->string broken) p)
    (define out (open-output-string))
    (parameterize ([current-output-port out] [current-error-port out])
      (system* python "-I" "-c"
               (string-append "import sys, json\n"
                              "from docling_core.types.doc import DoclingDocument\n"
                              "d = DoclingDocument.load_from_json(sys.argv[1])\n"
                              "print(json.dumps(d.tables[0].data.grid[2][2].model_dump(exclude_none=True)))\n")
               (path->string p)))
    (delete-directory/files dir)
    (define reported (string->jdoc (string-trim (get-output-string out))))
    (define mine (docling-table-data (read-docling-table broken 0)))
    (check-equal? (jdoc-value reported) (list-ref (list-ref (jref mine "grid") 2) 2)
                  "docling-core fills an uncovered grid slot differently from table/docling.rkt: change new-cell-obj's use for it")))
