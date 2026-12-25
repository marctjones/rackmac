#lang rackmac/part
;; CSV and Excel files (docs/SHEETS.md) as tables. A CSV file is a text: what is changed in the table is an edit of that text, and Show as Text shows it as one.
;; An Excel file is a workbook, and a change to it is the workbook of after.
(require racket/string rackmac/documents rackmac/old-office rackmac/sheets rackmac/shell rackmac/text "commands.rkt" "table.rkt" "to-read.rkt")
(provide start)

(define (start _grants)
  (register! 'document-kind 'csv
             (make-text-kind 'csv #:files '("*.csv" "*.tsv" "*.tab") #:examples '("Name,Price\nTea,3.50\n")
                             #:doc "Rows of values with commas, semicolons or tabs between them."
                             #:decode (lambda (bytes) (make-document (string->rope (bytes->text bytes))))
                             #:encode (lambda (document file) (text->bytes (rope->string (document-text document)) file))))
  (register! 'derived 'csv-sheet (derived (lambda (document) (read-csv-sheet (document-text document))) 150)
             #:scope (in-kind 'csv) #:doc "The table of a CSV file.")
  (register! 'document-view 'csv (lambda (p) (table-view p (lambda (document) (let ([s (csv-sheet-now (document-text document))]) (and s (list s)))) 'csv-sheet #:adds? #t)) #:scope (in-kind 'csv) #:doc "Shows a CSV file as a table.")

  (add-sheet-commands! (in-kind 'csv) change-csv! #:kinds? #t)
  (register! 'command 'csv-to-excel
             (make-command 'csv-to-excel csv-to-excel! #:title "Make an &Excel File" #:repeatable? #f
                           #:help "Opens a new Excel file with this table: numbers and dates as such, and codes such as 007 as they are written. The CSV file stays as it is.")
             #:scope (in-kind 'csv))
  (register! 'menu-item 'csv-to-excel (menu-item 'csv-to-excel 'sheet-table 40 40) #:scope (in-kind 'csv))

  (register! 'document-kind 'excel
             (make-document-kind 'excel #:files '("*.xlsx" "*.xlsm") #:doc "An Excel workbook: sheets of cells."
                                 #:keeps-file? #t #:round-trip 'lossy
                                 #:empty (empty-workbook)
                                 #:present (lambda (w) (string-join (workbook-names w) "\n"))
                                 #:apply (lambda (after before) (values after before))
                                 #:decode bytes->workbook
                                 #:encode (lambda (w _file) (workbook->bytes w))))
  (register! 'derived 'excel-sheets (derived (lambda (value) (read-workbook-sheets (kind-value-data value))) 0)
             #:scope (in-kind 'excel) #:doc "The sheets of an Excel file.")
  (register! 'document-view 'excel (lambda (p) (table-view p (lambda (value) (workbook-sheets-now (kind-value-data value))) 'excel-sheets)) #:scope (in-kind 'excel) #:doc "Shows an Excel file as tables.")

  (add-sheet-commands! (in-kind 'excel) change-excel!)
  (add-workbook-commands! (in-kind 'excel) change-excel!)
  (add-save-as-csv! (in-kind 'excel) (lambda (value) (workbook-sheets-now (kind-value-data value))))
  (add-sheets-to-read!))

;; By the kinds that the person gave the columns, which the table that shows has.
(define (csv-to-excel! ctx)
  (define chosen (selection-in (context-subject ctx)))
  (define name (regexp-replace #rx"[.][^.]*$" (copy-name ctx "") ""))
  (open-excel! ctx (csv->excel (document-text (context-value ctx)) (and chosen (selection-sheet chosen)) name)))

(define (change-excel! ctx name change label)
  (define d (context-document ctx))
  (define s (call-service 'documents 'read d))
  (define after (change-workbook (kind-value-data (snapshot-value s)) name change))
  (when (string? after) (error after))
  (unless (call-service 'documents 'commit-one d (snapshot-version s) (kind-change 'excel after) (hasheq 'label label))
    (error "The table cannot be changed here.")))

(define (change-csv! ctx _name change label)
  (define d (context-document ctx))
  (define s (call-service 'documents 'read d))
  (define text (document-text (snapshot-value s)))
  (define edits (csv-change text change))
  (unless (null? edits)
    (define made (call-service 'documents 'commit-one d (snapshot-version s) (text-change (snapshot-value s) edits) (hasheq 'label label)))
    (unless made (error "The table cannot be changed here."))
    (csv-changed! text (document-text (snapshot-value (call-service 'documents 'read d))) change)))
