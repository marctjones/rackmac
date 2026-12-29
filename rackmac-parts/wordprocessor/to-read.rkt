#lang rackmac/part
;; Text documents of other programs, to read: they look as a .docx document does, and nothing in them can be changed.
(require racket/list rackmac/editor rackmac/shell rackmac/text rackmac/to-read "look.rkt")
(provide add-texts-to-read!)

(define (add-texts-to-read!)
  (for ([f (in-list texts-to-read)])
    (define name (format-to-read-name f))
    (define here (in-kind name))
    (define (decode bytes)
      (define read (or ((format-to-read-why-not f) bytes) ((format-to-read-read f) bytes)))
      (if (string? read) read (make-document (string->rope (car read)) (cdr read))))
    (register! 'document-kind name
               (make-text-kind name #:files (format-to-read-files f) #:doc (format-to-read-doc f) #:read-only? #t
                               #:empty (lambda () (decode ((format-to-read-empty f)))) #:decode decode
                               #:encode (lambda (_document file) (or file ((format-to-read-empty f))))))
    (define (its what record) (hash-ref (document-record-derived record) what #f))
    (define (computed! what compute help) (register! 'derived what (derived compute 40) #:scope here #:doc help))
    (computed! 'wordprocessor-look wordprocessor-look "How the document looks: fonts, sizes, colours.")
    (computed! 'wordprocessor-breaks break-marks "The page breaks and section breaks of the document.")
    (computed! 'wordprocessor-labels labels "The numbers and bullets of the document.")
    (computed! 'wordprocessor-pictures wordprocessor-pictures "The pictures of the document.")
    (register! 'text-decorations name (lambda (record) (filter values (for/list ([what (in-list '(wordprocessor-look wordprocessor-breaks wordprocessor-labels wordprocessor-pictures))]) (its what record)))) #:scope here)
    (computed! 'wordprocessor-comment-marks comment-marks "Marks the words that have a comment.")
    (register! 'selection-decorations name (lambda (record _selection) (filter values (list (its 'wordprocessor-comment-marks record)))) #:scope here)
    (computed! 'wordprocessor-headings headings "The headings of the document.")
    (register! 'text-outline name (lambda (record) (map (lambda (h) (apply outline-entry h)) (or (its 'wordprocessor-headings record) '()))) #:scope here)
    (computed! 'wordprocessor-notes notes "The comments, notes and tracked changes of the document.")
    (register! 'text-notes name (lambda (record) (map (lambda (n) (apply margin-note n)) (or (its 'wordprocessor-notes record) '()))) #:scope here)
    (register! 'paper-notes name (lambda (record) (notes-for-paper (document-record-value record))) #:scope here)
    (register! 'text-links name link-in #:scope here)))

;; Of 'word-label, which is on the break that ends an item's first line.
(define (labels document)
  (define text (document-text document))
  (decoration-set
   (for*/list ([p (in-list (property-set->list (document-properties document)))] #:when (eq? (third p) 'word-label) [at (in-range (first p) (second p))])
     (line-decoration (rope-line->offset text (rope-offset->line text at)) #:prefix (string-append (fourth p) " ")))))

(define (link-in record place)
  (define document (document-record-value record))
  (define p (link-of document place))
  (and p (document-link (first p) (second p) (fourth p) (rope-ref-string (document-text document) (first p) (second p)))))
