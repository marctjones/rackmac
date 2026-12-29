#lang racket/base
;; Docling documents as the person has them (rackmac-parts/wordprocessor/docling.rkt): opened by what is in them, typed in, changed by the commands and saved. After each
;; save the file is read again by itself. The samples are Docling's own (tests/data/docling).
(require "isolated.rkt" "support.rkt" "merged-grid.rkt" rackunit racket/file racket/list racket/runtime-path racket/string
         (only-in "../../rally/rally/documents.rkt" document-save!) (only-in "../../rally/rally/editor.rkt" selection-single)
         "../../rackmac-docling/json.rkt" (only-in "../../rackmac-docling/main.rkt" docling->text) (only-in "../../rackmac-docling/tests/sound.rkt" faults)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-properties property-set->list) "../files.rkt" "../workspace.rkt")
(define-runtime-path samples "../../tests/data/docling")
(define (sample name) (file->bytes (build-path samples name)))
(start-shell!)

(define (record-of view) (view-record (current-workspace) view))
(define (kind-in-view view) (document-record-kind (record-of view)))
(define (opened name bytes) (or (open-file! (put! name bytes)) (error 'opened "~a was not opened: ~a ~a" name asked (messages))))
(define (save! view) (document-save! (file-of view)))
(define (place view words)
  (define m (regexp-match-positions (regexp-quote words) (text-in view)))
  (unless m (error 'place "~s is not in ~s" words (text-in view)))
  (values (caar m) (cdar m)))
(define (command-on! view words name . arguments)
  (define-values (from to) (place view words))
  (update-view! view #:selection (selection-single from to))
  (check-equal? (apply run! view name arguments) 'done (format "~a: ~a" name (messages))))
(define (type-after! view words s) (define-values (_from to) (place view words)) (type! view s to))
(define (derived view key) (until key (lambda () (hash-ref (document-record-derived (record-of view)) key #f))))
;; Saves, and holds the file against the screen. -> the file's bytes
(define (saved view name)
  (save! view)
  (check-false (unsaved? view) (format "~a ~a" name (messages)))
  (define bytes (file->bytes (file name)))
  (check-equal? (car (docling->text bytes)) (text-in view))
  (check-equal? (faults bytes) '())
  bytes)
(define (texts bytes) (jref (jdoc-value (bytes->jdoc bytes)) "texts"))
(define (text-with bytes words) (findf (lambda (t) (equal? (jstring (jref t "text")) words)) (texts bytes)))

(test-case "every sample opens as a Docling document, looks like one, and keeps its bytes"
  (for ([p (in-list (directory-list samples))] #:when (regexp-match? #rx"[.]json$" (path->string p)))
    (define name (path->string p))
    (define view (opened name (sample name)))
    (check-equal? (kind-in-view view) 'docling name)
    (for ([key (in-list '(docling-look docling-labels wordprocessor-pictures wordprocessor-headings wordprocessor-notes))]) (check-not-false (derived view key) name))
    (check-false (unsaved? view))
    (save! view)
    (check-equal? (file->bytes (file name)) (sample name)))
  (close-all!))

(test-case "another .json opens as text, and so does one that only says that it is Docling's"
  (define (kind-of name content) (define view (opened name content)) (begin0 (kind-in-view view) (close-all!)))
  (check-equal? (kind-of "a.json" "{\"a\": 1}\n") 'code)
  (check-equal? (kind-of "b.json" "{\"schema_name\": \"DoclingDocument\", ") 'code)
  (check-equal? (kind-of "c.json" "{\"inside\": {\"schema_name\": \"DoclingDocument\"}}") 'code)
  (check-equal? (kind-of "d.txt" (sample "hyperlink_02.html.json")) 'text)
  (check-equal? (kind-of "E.JSON" (sample "hyperlink_02.html.json")) 'docling))

(test-case "Show as Text shows the JSON, and Show as Page the document"
  (define view (opened "shown.json" (sample "hyperlink_02.html.json")))
  (check-equal? (source-or-page (current-workspace) view) 'page)
  (check-equal? (run! view 'show-as-text) 'done)
  (until "the text" (lambda () (eq? (kind-in-view view) 'code)))
  (check-regexp-match #rx"\"schema_name\"" (text-in view))
  (check-equal? (source-or-page (current-workspace) view) 'source)
  (check-equal? (run! view 'show-as-page) 'done)
  (until "the page" (lambda () (eq? (kind-in-view view) 'docling)))
  (close-all!))

(test-case "typing, a new paragraph, bold, a heading, a list and a link are saved"
  (define view (opened "work.json" (sample "text_document_01.odt.json")))
  (type-after! view "of the printing" " and binding")
  (define one (saved view "work.json"))
  (check-equal? (length (texts one)) (length (texts (sample "text_document_01.odt.json"))))
  (type-after! view "Heading level 2: A" "\n")
  (type-after! view "Heading level 2: A\n" "A new paragraph")
  (define two (saved view "work.json"))
  (check-equal? (jref (text-with two "A new paragraph") "label") "text")
  (check-equal? (jref (text-with two "Heading level 2: A") "label") "section_header")
  (command-on! view "new" 'wordprocessor-bold)
  (check-true (jref (jref (text-with (saved view "work.json") "new") "formatting") "bold"))
  (command-on! view "new" 'wordprocessor-bold)
  (command-on! view "A new paragraph" 'docling-heading-3)
  (check-not-false (regexp-match? #rx#"\"level\": 3" (saved view "work.json")))
  (command-on! view "A new paragraph" 'docling-bullets)
  (void (saved view "work.json"))
  (command-on! view "A new paragraph" 'docling-numbering)
  (void (saved view "work.json"))
  (command-on! view "A new paragraph" 'docling-text)
  (void (saved view "work.json"))
  (command-on! view "paragraph" 'wordprocessor-link "https://example.com/")
  (define linked (saved view "work.json"))
  (check-true (regexp-match? #rx#"\"hyperlink\": \"https://example.com/\"" linked))
  (define count-underlined (lambda (bytes) (length (regexp-match* #rx#"\"underline\": true" bytes))))
  (check-equal? (count-underlined linked) (count-underlined (sample "text_document_01.odt.json")) "a link is not underlined in the file")
  (type-after! view "numbered list 2" "\nnumbered list new")
  (check-equal? (jref (text-with (saved view "work.json") "numbered list new") "label") "list_item")
  (close-all!))

(test-case "undo gives back the file as it was"
  (define bytes (sample "unit_test_formatting.docx.json"))
  (define view (opened "undo.json" bytes))
  (type-after! view "Indexation" " typed\nmore")
  (void (saved view "undo.json"))
  (for ([_ (in-range 3)]) (run! view 'undo))
  (save! view)
  (check-equal? (jdoc-value (bytes->jdoc (file->bytes (file "undo.json")))) (jdoc-value (bytes->jdoc bytes)))
  (close-all!))

(test-case "tables: words, rows, columns; and what a cell cannot have"
  (define view (opened "table.json" (sample "2305.03393v1-pg9.json")))
  (define (size) (define data (jref (first (jref (jdoc-value (bytes->jdoc (saved view "table.json"))) "tables")) "data")) (list (jinteger (jref data "num_rows")) (jinteger (jref data "num_cols"))))
  (define before (size))
  (type-after! view "1.97 3.77" " and\nmore")
  (check-equal? (size) before)
  ;; what Rackmac does not show is there still: where each item stood on its page, and the pages
  (define (unseen bytes) (define root (jdoc-value (bytes->jdoc bytes))) (list (jref root "pages") (jref root "pictures") (for*/list ([key (in-list '("texts" "tables"))] [item (in-list (jref root key))]) (jref item "prov"))))
  (check-equal? (unseen (file->bytes (file "table.json"))) (unseen (sample "2305.03393v1-pg9.json")))
  (command-on! view "1.97 3.77" 'wordprocessor-row-below)
  (check-equal? (size) (list (add1 (first before)) (second before)))
  (command-on! view "1.97 3.77" 'wordprocessor-delete-row)
  (check-equal? (size) before)
  (define-values (from to) (place view "2.73 5.39"))
  (update-view! view #:selection (selection-single from to))
  (check-exn #rx"cannot be changed here" (lambda () (run! view 'docling-heading-1)))
  (check-exn exn:fail? (lambda () (run! view 'wordprocessor-bold)))
  (check-equal? (size) before)
  (close-all!))

(test-case "Enter in a caption makes a line in it, and below the last line begins a paragraph"
  (define view (opened "below.json" (sample "code_and_formula.json")))
  (type! view "The end" (string-length (text-in view)))
  (define bytes (saved view "below.json"))
  (check-equal? (jref (text-with bytes "The end") "label") "text")
  (close-all!)
  (define captioned (opened "caption.json" (sample "2305.03393v1-pg9.json")))
  (define count (length (texts (sample "2305.03393v1-pg9.json"))))
  (type-after! captioned "Table 1." "\n")
  (check-equal? (length (texts (saved captioned "caption.json"))) count)
  (close-all!))

(test-case "nothing is typed beside a picture, which the file could not hold"
  (define view (opened "locked.json" (sample "picture_classification.json")))
  (define all (text-in view))
  (define places (for/list ([p (in-list (property-set->list (document-properties (document-record-value (record-of view)))))] #:when (eq? (third p) 'word-object)) (first p)))
  (check-pred pair? places)
  (for ([at (in-list places)])
    (check-exn #rx"cannot be changed here" (lambda () (run! view 'edit-text (list (list at at "x"))))))
  (check-equal? (text-in view) all)
  (close-all!))

;; A cell with two paragraphs in it can only be read, and is what it was when the table round it changes.
(define two-in-a-cell #<<JSON
{"schema_name": "DoclingDocument", "version": "1.10.0", "name": "t",
 "furniture": {"self_ref": "#/furniture", "children": [], "content_layer": "furniture", "name": "_root_", "label": "unspecified"},
 "body": {"self_ref": "#/body", "children": [{"$ref": "#/tables/0"}], "content_layer": "body", "name": "_root_", "label": "unspecified"},
 "groups": [{"self_ref": "#/groups/0", "parent": {"$ref": "#/tables/0"}, "children": [{"$ref": "#/texts/0"}, {"$ref": "#/texts/1"}], "content_layer": "body", "name": "cell", "label": "unspecified"}],
 "texts": [{"self_ref": "#/texts/0", "parent": {"$ref": "#/groups/0"}, "children": [], "content_layer": "body", "label": "text", "prov": [], "orig": "one", "text": "one"},
           {"self_ref": "#/texts/1", "parent": {"$ref": "#/groups/0"}, "children": [], "content_layer": "body", "label": "text", "prov": [], "orig": "two", "text": "two"}],
 "pictures": [],
 "tables": [{"self_ref": "#/tables/0", "parent": {"$ref": "#/body"}, "children": [{"$ref": "#/groups/0"}], "content_layer": "body", "label": "table", "prov": [], "captions": [], "references": [], "footnotes": [],
   "data": {"table_cells": [
     {"row_span": 1, "col_span": 1, "start_row_offset_idx": 0, "end_row_offset_idx": 1, "start_col_offset_idx": 0, "end_col_offset_idx": 1, "text": "plain", "column_header": false, "row_header": false, "row_section": false},
     {"row_span": 1, "col_span": 1, "start_row_offset_idx": 0, "end_row_offset_idx": 1, "start_col_offset_idx": 1, "end_col_offset_idx": 2, "text": "one two", "column_header": false, "row_header": false, "row_section": false, "ref": {"$ref": "#/groups/0"}}],
    "num_rows": 1, "num_cols": 2}}],
 "key_value_items": [], "form_items": [], "pages": {}}
JSON
  )
(test-case "a row and a column beside a cell that can only be read"
  (define view (opened "rich.json" two-in-a-cell))
  (define (cells bytes) (jref (jref (first (jref (jdoc-value (bytes->jdoc bytes)) "tables")) "data") "table_cells"))
  (command-on! view "plain" 'wordprocessor-row-below)
  (check-equal? (length (cells (saved view "rich.json"))) 4)
  (command-on! view "plain" 'wordprocessor-column-right)
  (define its (cells (saved view "rich.json")))
  (check-equal? (length its) 6)
  (check-equal? (for/list ([c (in-list its)] #:when (jref c "ref")) (list (jstring (jref c "text")) (jinteger (jref c "start_col_offset_idx")))) '(("one two" 2)))
  (command-on! view "plain" 'wordprocessor-delete-row)
  (check-equal? (length (cells (saved view "rich.json"))) 3)
  (check-false (text-with (file->bytes (file "rich.json")) "two") "what only that cell had goes with it")
  (close-all!))

(test-case "rows and columns through merged cells"
  (define grid '((A A B C) (D E E C) (F E E C) (N G H I) (J K L M)))
  (define (places letter) (for*/list ([(row r) (in-parallel grid (in-naturals))] [(v c) (in-parallel row (in-naturals))] #:when (eq? v letter)) (list r c)))
  (define table-cells
    (for/list ([letter (in-list (letters-of grid))])
      (define its (places letter))
      (define-values (from to) (values (first its) (last its)))
      (format "{\"row_span\": ~a, \"col_span\": ~a, \"start_row_offset_idx\": ~a, \"end_row_offset_idx\": ~a, \"start_col_offset_idx\": ~a, \"end_col_offset_idx\": ~a, \"text\": \"~a\", \"column_header\": false, \"row_header\": false, \"row_section\": false}"
              (- (add1 (first to)) (first from)) (- (add1 (second to)) (second from)) (first from) (add1 (first to)) (second from) (add1 (second to)) letter)))
  (define merged
    (string->bytes/utf-8
     (string-append "{\"schema_name\": \"DoclingDocument\", \"version\": \"1.10.0\", \"name\": \"t\", \"furniture\": {\"self_ref\": \"#/furniture\", \"children\": [], \"content_layer\": \"furniture\", \"name\": \"_root_\", \"label\": \"unspecified\"},"
                    "\"body\": {\"self_ref\": \"#/body\", \"children\": [{\"$ref\": \"#/tables/0\"}], \"content_layer\": \"body\", \"name\": \"_root_\", \"label\": \"unspecified\"}, \"groups\": [], \"texts\": [], \"pictures\": [],"
                    "\"tables\": [{\"self_ref\": \"#/tables/0\", \"parent\": {\"$ref\": \"#/body\"}, \"children\": [], \"content_layer\": \"body\", \"label\": \"table\", \"prov\": [], \"captions\": [], \"references\": [], \"footnotes\": [],"
                    "\"data\": {\"table_cells\": [" (string-join table-cells ", ") "], \"num_rows\": 5, \"num_cols\": 4}}], \"key_value_items\": [], \"form_items\": [], \"pages\": {}}")))
  (define (document-of view) (document-record-value (record-of view)))
  (for* ([command (in-list line-commands)] [letter (in-list (letters-of grid))])
    (with-check-info (['command command] ['letter letter])
      (define view (opened "merged.json" merged))
      (check-equal? (grid-of (document-of view)) grid)
      (define at (letter-place (text-in view) letter))
      (update-view! view #:selection (selection-single at at))
      (check-equal? (run! view command) 'done)
      (define expected (grid-after grid command letter))
      (check-equal? (grid-of (document-of view)) expected)
      (define again (opened "again.json" (saved view "merged.json")))
      (check-equal? (grid-of (document-of again)) expected "in the file")
      (close-all!))))
