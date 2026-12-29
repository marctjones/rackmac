#lang rackmac/part
;; CSV and .xlsx files (docs/SHEETS.md) as tables. A CSV file is a text: what is changed in the table is an edit of that text, and Show as Text shows it as one.
;; A .xlsx file is a workbook, and a change to it is the workbook of after.
(require racket/list racket/string rackmac/documents rackmac/old-office rackmac/sheets rackmac/shell rackmac/text "chosen.rkt" "commands.rkt" "table.rkt" "to-read.rkt")
(provide start)

(define (start _grants)
  (register! 'kind-words 'csv (kind-words "CSV" #f #f 0))
  (register! 'document-kind 'csv
             (make-text-kind 'csv #:files '("*.csv" "*.tsv" "*.tab") #:examples '("Name,Price\nTea,3.50\n")
                             #:doc "Rows of values with commas, semicolons or tabs between them."
                             #:decode (lambda (bytes) (make-document (string->rope (bytes->text bytes))))
                             #:encode (lambda (document file) (text->bytes (rope->string (document-text document)) file))))
  (register! 'derived 'csv-sheet (derived (lambda (document) (read-csv-sheet (document-text document))) 150)
             #:scope (in-kind 'csv) #:doc "The table of a CSV file.")
  (register! 'document-view 'csv (lambda (p) (table-view p (lambda (document) (let ([s (csv-sheet-now (document-text document))]) (and s (list s)))) 'csv-sheet #:adds? #t)) #:scope (in-kind 'csv) #:doc "Shows a CSV file as a table.")

  (add-sheet-commands! (in-kind 'csv) change-csv! #:kinds? #t)
  (add-search! (in-kind 'csv) 'csv (lambda (document) (let ([s (csv-sheet-now (document-text document))]) (and s (list s)))))
  (register! 'command 'csv-to-xlsx
             (make-command 'csv-to-xlsx csv-to-xlsx! #:title "Make a .&xlsx File" #:repeatable? #f
                           #:help "Opens a new .xlsx file with this table: numbers and dates as such, and codes such as 007 as they are written. The CSV file stays as it is.")
             #:scope (in-kind 'csv))
  (register! 'menu-item 'csv-to-xlsx (menu-item 'csv-to-xlsx 'sheet-table 40 40) #:scope (in-kind 'csv))

  (register! 'kind-words 'xlsx (kind-words ".xlsx" #f "New .&xlsx File" 30))
  (register! 'document-kind 'xlsx
             (make-document-kind 'xlsx #:files '("*.xlsx" "*.xlsm") #:doc "A .xlsx workbook: sheets of cells."
                                 #:keeps-file? #t #:round-trip 'lossy
                                 #:empty (empty-workbook)
                                 #:present (lambda (w) (string-join (workbook-names w) "\n"))
                                 ;; a change is the workbook of before and the one of after
                                 #:apply (lambda (change _now) (values (cdr change) (cons (cdr change) (car change))))
                                 #:rebase (lambda (change over) (let ([now (workbook-moved (car change) (cdr change) (cdr over))]) (and now (cons (cdr over) now))))
                                 #:compose (lambda (change then) (cons (car change) (cdr then)))
                                 #:decode bytes->workbook
                                 #:encode (lambda (w _file) (workbook->bytes w))))
  (register! 'reason-to-read 'xlsx (lambda (value) (workbook-held (kind-value-data value))))
  (register! 'author-restriction 'xlsx (lambda (value) (workbook-restriction (kind-value-data value))))
  (register! 'derived 'xlsx-sheets (derived (lambda (value) (read-workbook-sheets (kind-value-data value))) 0)
             #:scope (in-kind 'xlsx) #:doc "The sheets of a .xlsx file.")
  (register! 'document-view 'xlsx (lambda (p) (table-view p (lambda (value) (workbook-sheets-now (kind-value-data value))) 'xlsx-sheets)) #:scope (in-kind 'xlsx) #:doc "Shows a .xlsx file as tables.")

  (add-sheet-commands! (in-kind 'xlsx) change-xlsx!)
  (add-workbook-commands! (in-kind 'xlsx) change-xlsx!)
  (add-save-as-csv! (in-kind 'xlsx) (lambda (value) (workbook-sheets-now (kind-value-data value))))
  (add-search! (in-kind 'xlsx) 'xlsx (lambda (value) (workbook-sheets-now (kind-value-data value))))
  (add-words! (in-kind 'xlsx) 'xlsx (lambda (value) (read-workbook-sheets (kind-value-data value))))
  ;; For the assistant, which knows a cell by its name. note: what goes with the change, so that it is known as the assistant's.
  (register! 'command 'change-cells-by-name
             (make-command 'change-cells-by-name
                           (lambda (ctx sheet cells note)
                             (define made (cells-by-name (read-workbook-sheets (kind-value-data (context-value ctx))) sheet cells))
                             (when (string? made) (error made))
                             (change-xlsx! ctx (first made) (second made) #f note))
                           #:title "Change Cells by Name" #:help "Changes the content of cells such as B3." #:repeatable? #f
                           #:arguments (list (make-argument 'sheet value-type) (make-argument 'cells value-type) (make-argument 'note value-type)))
             #:scope (in-kind 'xlsx))
  (add-sheets-to-read!))

;; By the kinds that the person gave the columns, which the table that shows has.
(define (csv-to-xlsx! ctx)
  (define chosen (selection-in ctx))
  (define name (regexp-replace #rx"[.][^.]*$" (copy-name ctx "") ""))
  (open-xlsx! ctx (csv->xlsx (document-text (context-value ctx)) (and chosen (selection-sheet chosen)) name)))

(define (change-xlsx! ctx name change label [note (hasheq 'label label)])
  (define d (context-document ctx))
  (define s (call-service 'documents 'read d))
  (define before (kind-value-data (snapshot-value s)))
  (define after (change-workbook before name change))
  (when (string? after) (error after))
  (unless (call-service 'documents 'commit-one d (snapshot-version s) (kind-change 'xlsx (cons before after)) note)
    (error "The table cannot be changed here.")))

(define (change-csv! ctx _name change label)
  (define d (context-document ctx))
  (define s (call-service 'documents 'read d))
  (define text (document-text (snapshot-value s)))
  ;; which only matters for a table of one column: it has nothing between columns yet
  (define edits (csv-change text change #:tabs? (regexp-match? #rx"(?i:[.](?:tsv|tab))$" (file-name-of ctx))))
  (unless (null? edits)
    (define made (call-service 'documents 'commit-one d (snapshot-version s) (text-change (snapshot-value s) edits) (hasheq 'label label)))
    (unless made (error "The table cannot be changed here."))
    (csv-changed! text (document-text (snapshot-value (call-service 'documents 'read d))) change)))
