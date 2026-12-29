#lang rackmac/part
;; Presentations of other programs, to read: the same pane as a .pptx file, and the slide show.
(require rackmac/documents rackmac/shell rackmac/to-read "show.rkt" "shown.rkt")
(provide add-slides-to-read!)

(define (add-slides-to-read!)
  (for ([f (in-list slides-to-read)])
    (define name (format-to-read-name f))
    (define here (in-kind name))
    (define read (format-to-read-read f))
    (register! 'document-kind name
               (make-document-kind name #:files (format-to-read-files f) #:doc (format-to-read-doc f) #:read-only? #t #:keeps-file? #t
                                   #:empty (format-to-read-empty f)
                                   #:present (lambda (_bytes) "Slides, to read.")
                                   #:apply (lambda (after before) (values after before))
                                   #:decode (lambda (bytes) (or ((format-to-read-why-not f) bytes) (bytes->immutable-bytes bytes)))
                                   #:encode (lambda (bytes _file) bytes)))
    (register! 'derived name (derived (lambda (value) (read->shown (read (kind-value-data value)))) 0) #:scope here #:doc "The slides of the file.")
    (register! 'document-view name (lambda (p) (slides-in-pane p name #:to-read? #t)) #:scope here #:doc "Shows the file as slides.")
    (register! 'paper-slides name (lambda (record) (shown-slides-as-read (hash-ref (document-record-derived record) name #f))) #:scope here #:doc "The slides of the file.")
    (add-show-commands! here)
    (add-search! here name name))
  ;; private keys have Keynote's ending too
  (register! 'text-instead 'apple-keynote 'text))
