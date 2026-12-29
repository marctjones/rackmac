#lang rackmac/part
;; Spreadsheets of other programs, to read: the same table as a .xlsx file, with what of its commands changes nothing.
(require rackmac/documents rackmac/sheets rackmac/shell rackmac/to-read "commands.rkt" "table.rkt")
(provide add-sheets-to-read!)

(define (add-sheets-to-read!)
  (for ([f (in-list sheets-to-read)])
    (define name (format-to-read-name f))
    (define here (in-kind name))
    (define read (format-to-read-read f))
    (define now (format-to-read-now f))
    (register! 'document-kind name
               (make-document-kind name #:files (format-to-read-files f) #:doc (format-to-read-doc f) #:read-only? #t #:keeps-file? #t
                                   #:empty (format-to-read-empty f)
                                   #:present (lambda (_bytes) "A spreadsheet, to read.")
                                   #:apply (lambda (after before) (values after before))
                                   #:decode (lambda (bytes) (or ((format-to-read-why-not f) bytes) (bytes->immutable-bytes bytes)))
                                   #:encode (lambda (bytes _file) bytes)))
    (register! 'derived name (derived (lambda (value) (read (kind-value-data value))) 0) #:scope here #:doc "The sheets of the file.")
    (register! 'document-view name (lambda (p) (table-view p (lambda (value) (now (kind-value-data value))) name #:to-read? #t)) #:scope here #:doc "Shows the file as tables.")
    (add-reading-commands! here)
    (define (sheets-of value) (now (kind-value-data value)))
    (add-save-as-csv! here sheets-of)
    (add-search! here name sheets-of)
    (add-words! here name (lambda (value) (read (kind-value-data value))))
    (register! 'command 'edit-sheet-copy
               (make-command 'edit-sheet-copy
                             (lambda (ctx)
                               (define value (context-value ctx))
                               (open-xlsx! ctx (sheets->xlsx (kind-value-data value) (or (sheets-of value) (error "The file is still being read.")))))
                             #:title "Edit a &Copy" #:repeatable? #f #:help "Opens a copy as a .xlsx file, which can be changed, and says what does not come along. This file stays as it is.")
               #:scope here)
    (register! 'menu-item 'edit-sheet-copy (menu-item 'edit-sheet-copy 'edit 1 1) #:scope here)
    (register! 'menu-item 'edit-sheet-copy-here (menu-item 'edit-sheet-copy 'context 1 1) #:scope here)))
