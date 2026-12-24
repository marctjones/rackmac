#lang rackmac/part
;; Web pages and RTF files (docs/PAGES.md), to read: each a formatted text, so Find, Copy, the outline and links work in it as in any other. Show as Text
;; gives what is written in a web page, to be edited.
(require racket/list racket/string rackmac/pages rackmac/shell rackmac/text)
(provide start)

(define (start _grants)
  (add-kind! 'web-page '("*.html" "*.htm" "*.xhtml") "A web page: its words, headings, lists, tables and links. Nothing in it runs." empty-page read-web-page)
  (add-kind! 'rtf '("*.rtf") "An RTF document: its words, headings, lists, tables and links." empty-rtf read-rtf)
  (register! 'text-source 'web-page 'text))

(define (add-kind! name files help empty read)
  (define here (in-kind name))
  (register! 'document-kind name
             (make-text-kind name #:files files #:read-only? #t #:doc help #:empty empty #:decode read
                             ;; it cannot be changed, so what it came from is what it is
                             #:encode (lambda (document _file) (page-file document))))
  (register! 'text-links name link-in #:scope here)
  (register! 'derived name (derived headings 40) #:scope here #:doc "The headings of the page.")
  (register! 'text-outline name (lambda (record) (map (lambda (h) (apply outline-entry h)) (or (hash-ref (document-record-derived record) name #f) '()))) #:scope here))

(define (link-in record place)
  (define document (document-record-value record))
  (for/first ([p (in-list (property-set-in (document-properties document) place (add1 place)))] #:when (eq? (third p) 'link))
    (document-link (first p) (second p) (fourth p) (rope-ref-string (document-text document) (first p) (second p)))))

;; (list level title place) for each, in order.
(define (headings document)
  (for*/list ([p (in-list (property-set->list (document-properties document)))]
              #:when (eq? (third p) 'heading)
              [title (in-value (string-trim (rope-ref-string (document-text document) (first p) (second p))))]
              #:unless (string=? title ""))
    (list (fourth p) title (first p))))
