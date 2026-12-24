#lang rackmac/part
;; CSV and Excel files (docs/SHEETS.md), shown as tables. For now they are read: in the table nothing can be changed. A CSV file is a text, and Show as
;; Text shows it as one, which can be edited.
(require racket/string rackmac/sheets rackmac/shell rackmac/text "table.rkt")
(provide start)

(define (start _grants)
  (register! 'document-kind 'csv
             (make-text-kind 'csv #:files '("*.csv" "*.tsv" "*.tab") #:examples '("Name,Price\nTea,3.50\n")
                             #:doc "Rows of values with commas, semicolons or tabs between them."
                             #:decode (lambda (bytes) (make-document (string->rope (bytes->text bytes))))
                             #:encode (lambda (document file) (text->bytes (rope->string (document-text document)) file))))
  (register! 'derived 'csv-sheet (derived (lambda (document) (read-csv-sheet (rope->string (document-text document)))) 150)
             #:scope (in-kind 'csv) #:doc "The table of a CSV file.")
  (register! 'document-view 'csv (lambda (p) (table-view p 'csv-sheet)) #:scope (in-kind 'csv) #:doc "Shows a CSV file as a table.")

  (register! 'document-kind 'excel
             (make-document-kind 'excel #:files '("*.xlsx" "*.xlsm") #:doc "An Excel workbook: sheets of cells."
                                 #:keeps-file? #t #:read-only? #t #:round-trip 'lossy
                                 #:empty (empty-workbook)
                                 #:present (lambda (w) (string-join (workbook-names w) "\n"))
                                 #:apply (lambda (_change _w) (error "Changes to an Excel file cannot be saved yet."))
                                 #:decode bytes->workbook
                                 #:encode (lambda (w _file) (workbook->bytes w))))
  (register! 'change-filter 'excel-read-only (lambda (_change _value) #f) #:scope (in-kind 'excel)
             #:doc "Refuses every change, since none could be saved yet.")
  (register! 'derived 'excel-sheets (derived (lambda (value) (read-workbook-sheets (kind-value-data value))) 0)
             #:scope (in-kind 'excel) #:doc "The sheets of an Excel file.")
  (register! 'document-view 'excel (lambda (p) (table-view p 'excel-sheets)) #:scope (in-kind 'excel) #:doc "Shows an Excel file as tables."))
