#lang racket/base
;; table/formats.rkt (docs/TABULAR-MODE-DESIGN.md §3.2): the registry, the capabilities, the loss list, Save As…
;; and Export…. Saving a Docling table with merges as CSV lists exactly what is lost; Save As rebases and
;; Export does not; the slices the writer reports make the next save of untouched rows verbatim.
(require rackunit racket/list racket/file racket/string racket/runtime-path
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/table/model.rkt" "../rackmac/table/ops.rkt"
         "../rackmac/ext/tables/delimited.rkt" "../rackmac/table/formats.rkt"
         ;; the registry starts empty: each extension registers its formats when its module is required, in this order
         "../rackmac/ext/tables/delimited-formats.rkt" "../rackmac/ext/markdown/pipe-table-format.rkt" "../rackmac/ext/docling/model/table.rkt"
         "../rackmac/owner.rkt")

(define-runtime-path fixtures "data/docling")
(define-runtime-path tabular "data/tabular")
(define wide (file->string (build-path fixtures "2305.03393v1-pg9.json")))
(define small (file->string (build-path fixtures "tablecell.docx.json")))
(define (docling-table text) (read-docling-table (string->jdoc text) 0))
(define (csv-table text) (let-values ([(t p) (read-delimited text)]) t))

;; ---- the registry ---------------------------------------------------------------------------------

(test-case "the registered formats, found by key and by file name"
  ;; The four built-ins, then Docling's, which table/docling.rkt registers when it is required.
  (check-equal? (map table-format-key (registered-formats)) '(csv tsv semicolon markdown docling))
  (check-eq? (table-format-key (format-for-path "matters.CSV")) 'csv)
  (check-eq? (table-format-key (format-for-path "/a/b/matters.tsv")) 'tsv)
  (check-eq? (table-format-key (format-for-path "x.tab")) 'tsv)
  (check-eq? (table-format-key (format-for-path "notes.md")) 'markdown)
  (check-eq? (table-format-key (format-for-path "doc.docling.json")) 'docling)
  (check-false (format-for-path "doc.json"))
  (check-false (format-for-path "readme.txt"))
  (check-eq? (table-format-key (find-format 'markdown)) 'markdown)
  (check-false (find-format 'xlsx)))

(test-case "a format registered while an extension loads leaves with the extension"
  (define caps (format-capabilities 'csv))
  (define fmt (table-format 'probe "Probe" '("probe") caps
                            (lambda (text ext) (values #f "no")) (lambda (t) (values "" #f)) #f))
  (define e (make-extension 'probe-ext))
  (parameterize ([current-extension e]) (register-table-format! fmt))
  (check-eq? (find-format 'probe) fmt)
  (check-eq? (format-for-path "a.probe") fmt)
  (check-equal? (map table-format-key (registered-formats)) '(csv tsv semicolon markdown docling probe))
  (unload-extension! e)
  (check-false (find-format 'probe))
  (check-equal? (map table-format-key (registered-formats)) '(csv tsv semicolon markdown docling))
  (check-exn exn:fail:contract? (lambda () (register-table-format! 'docling))))

(test-case "capabilities are those of §3.2's table"
  (define csv (format-capabilities 'csv))
  (check-false (capabilities-merged-cells csv))
  (check-eq? (capabilities-header-rows csv) 'first)
  (check-eq? (capabilities-line-breaks csv) 'quoted)
  (define md (format-capabilities 'markdown))
  (check-eq? (capabilities-header-rows md) 'one)
  (check-true (capabilities-alignment md))
  (check-eq? (capabilities-line-breaks md) 'br)
  (define dl (format-capabilities 'docling))
  (check-true (capabilities-merged-cells dl))
  (check-eq? (capabilities-header-rows dl) 'any)
  (check-true (and (capabilities-row-headers dl) (capabilities-row-sections dl) (capabilities-caption dl)))
  (check-false (capabilities-alignment dl)))

;; ---- the loss list ---------------------------------------------------------------------------------

(test-case "saving a Docling table with merges as CSV lists exactly what is lost"
  (define t (docling-table wide))
  (define csv (find-format 'csv))
  (check-equal? (format-losses t csv)
                '("6 merged cells will be saved unmerged, with their text in the first cell."
                  "2 header rows will be saved as one header row followed by ordinary rows."
                  "The caption will not be saved."))
  (check-equal? (loss-message t csv)
                (string-append "CSV can't hold merged cells, header rows beyond the first and the caption. "
                               "6 merged cells will be saved unmerged, with their text in the first cell. "
                               "2 header rows will be saved as one header row followed by ordinary rows. "
                               "The caption will not be saved.")))

(test-case "nothing is lost where nothing is used, and a Docling table loses nothing as Docling"
  (check-false (loss-message (docling-table small) (find-format 'docling)))
  (check-false (loss-message (docling-table wide) (find-format 'docling)))
  (check-equal? (format-losses (docling-table small) (find-format 'csv)) '())   ; one header row, no merges
  (check-false (loss-message (csv-table "a,b\n1,2\n") (find-format 'markdown)))
  (check-false (loss-message (csv-table "a,b\n1,2\n") (find-format 'docling))))

(test-case "markdown wants a header row; alignment is lost in CSV; flags are counted"
  (define t (csv-table "a,b\n1,2\n"))
  (apply-op! t (op:set-header-rows t 0))
  (check-equal? (format-losses t (find-format 'markdown)) '("The first row will be saved as the header row."))
  (define u (csv-table "a,b\n1,2\n"))
  (apply-op! u (op:set-column-props u 1 #:align 'right))
  (check-equal? (format-losses u (find-format 'csv)) '("1 column will lose its alignment."))
  (check-equal? (format-losses u (find-format 'markdown)) '())
  (define h (make-table #:rows (list (vector (make-cell "H") (make-cell "x")) (vector (make-cell "r" #:row-header? #t) (make-cell "y") ))
                        #:columns 2 #:header-rows 1))
  (check-equal? (format-losses h (find-format 'csv)) '("1 row header will be saved as ordinary cells.")))

;; ---- export and save as ---------------------------------------------------------------------------

(test-case "Export writes a copy and leaves the table untouched, even a lossy one"
  (define t (docling-table wide))
  (define before (table-snapshot t))
  (define s (export-table t (find-format 'csv)))
  (check-false (saved-rebased? s))
  (check-equal? (length (saved-losses s)) 3)
  (check-true (string-prefix? (saved-text s) "# enc-layers,"))
  (check-equal? (table-snapshot t) before)
  (check-equal? (jdoc->string (string->jdoc wide)) wide))

(test-case "Save As is refused for a lossy table unless the person confirms, and the sheet shows the list"
  (define t (docling-table wide))
  (define asked '())
  (check-false (save-table-as! t (find-format 'csv)))
  (check-false (save-table-as! t (find-format 'csv) #:confirm (lambda (m) (set! asked (cons m asked)) #f)))
  (check-equal? (length asked) 1)
  (check-true (string-prefix? (car asked) "CSV can't hold merged cells"))
  (define s (save-table-as! t (find-format 'csv) #:confirm (lambda (m) #t)))
  (check-true (saved? s))
  (check-false (saved-rebased? s))
  ;; the host reads the file's text back: the merges are gone, their text is in the first cell
  (define-values (u problem) (read-format (find-format 'csv) (saved-text s) #:extension "csv"))
  (check-false problem)
  (check-equal? (table-merges u) '())
  (check-equal? (table-cell-text u 0 3) "TEDs")
  (check-equal? (table-cell-text u 0 4) ""))

(test-case "Save As a lossless table rebases it: the next save of untouched rows is verbatim"
  (define text "id, name ,\"note\"\r\n1,\"Acme, Inc.\",x\r\n2,Beta,y")
  (define t (csv-table text))
  (apply-op! t (op:set-cells t '((1 2 "z"))))
  (define s (save-table-as! t (find-format 'csv)))
  (check-true (saved-rebased? s))
  (check-equal? (saved-text s) "id, name ,\"note\"\r\n1,\"Acme, Inc.\",z\r\n2,Beta,y")
  (for ([i 3]) (check-true (row-verbatim? t (table-row t i))))
  (define-values (again slice) (write-format (find-format 'csv) t))
  (check-equal? again (saved-text s))
  (check-equal? (saved-losses s) '()))

(test-case "Save As in another delimiter: every cell fresh, then the table is that dialect"
  (define t (csv-table "a,b\n1,\"x,y\"\n"))
  (define s (save-table-as! t (find-format 'tsv)))
  (check-equal? (saved-text s) "a\tb\n1\tx,y\n")
  (check-true (saved-rebased? s))
  (check-equal? (dialect-delimiter (table-meta-ref t 'dialect)) #\tab)
  (define-values (text slice) (write-format (find-format 'tsv) t))
  (check-equal? text "a\tb\n1\tx,y\n")
  (check-true (for/and ([i 2]) (row-verbatim? t (table-row t i))))
  (check-equal? (table-texts t) '(("a" "b") ("1" "x,y"))))

(test-case "Export to Markdown and Docling from a CSV table, and what they read back as"
  (define t (csv-table "Matter,Status\nPRIV-9,Open\nPRIV-10,\"Closed | final\"\n"))
  (define md (export-table t (find-format 'markdown)))
  (check-equal? (saved-text md)
                "| Matter  | Status          |\n| ------- | --------------- |\n| PRIV-9  | Open            |\n| PRIV-10 | Closed \\| final |")
  (define-values (u p) (read-format (find-format 'markdown) (saved-text md)))
  (check-equal? (table-texts u) (table-texts t))
  (define dl (export-table t (find-format 'docling)))
  (define-values (v q) (read-format (find-format 'docling) (saved-text dl)))
  (check-false q)
  (check-equal? (table-texts v) (table-texts t))
  (check-equal? (table-header-rows v) 1))

(test-case "a Docling table saved as Docling is a self-contained document, not a copy of the original's references"
  (define s (export-table (docling-table wide) (find-format 'docling)))
  (define doc (string->jdoc (saved-text s)))
  (check-equal? (jref* (jdoc-value doc) "tables" 0 "self_ref") "#/tables/0")
  (check-equal? (jref* (jdoc-value doc) "tables" 0 "children") (list (jobj '(("$ref" . "#/texts/0")))))
  (check-equal? (length (jref* (jdoc-value doc) "texts")) 1)   ; the caption, as the table's one child
  (check-equal? (jref* (jdoc-value doc) "texts" 0 "parent") (jobj '(("$ref" . "#/tables/0"))))
  (check-equal? (jref* (jdoc-value doc) "body" "children") (list (jobj '(("$ref" . "#/tables/0")))))
  (define-values (t p) (read-format (find-format 'docling) (saved-text s)))
  (check-equal? (length (table-merges t)) 6))

(test-case "readers report what is wrong instead of raising"
  (define-values (t p) (read-format (find-format 'csv) "a,b\n\"never,closes\n" #:extension "csv"))
  (check-true (table? t))
  (check-equal? p "A quote mark on line 2 never closes, so this file is shown as text. Fix it, then choose Show as Table.")
  (define-values (t2 p2) (read-format (find-format 'docling) "{not json"))
  (check-false t2)
  (check-true (string? p2))
  (define-values (t3 p3) (read-format (find-format 'markdown) "plain"))
  (check-false t3)
  (check-true (string? p3)))

(test-case "every fixture of the tabular corpus round-trips through the registry in its own dialect"
  (for ([p (in-list (directory-list (build-path tabular "synthetic") #:build? #t))]
        #:when (regexp-match? #rx"[.](csv|tsv)$" (path->string p)))
    (define fmt (format-for-path p))
    (define-values (t problem)
      (read-format fmt (file->string p) #:extension (cadr (regexp-match #rx"[.]([a-z]+)$" (path->string p)))))
    (check-false problem)
    (define-values (out slice) (write-format fmt t))
    (check-equal? out (file->string p) (path->string p))))
