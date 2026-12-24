#lang rackmac/part
;; Spreadsheets of other programs, to read: the same table as an Excel file, with what of its commands changes nothing.
(require rackmac/documents rackmac/shell rackmac/to-read "commands.rkt" "table.rkt")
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
    (add-reading-commands! here)))
