#lang racket/base
;; Builds small .docx packages in memory for tests: the minimum Word needs ([Content_Types].xml,
;; the package relationship, word/document.xml), plus optional numbering and comments parts.
;; `body` is the inner XML of w:body; `w:` is bound to the WordprocessingML namespace.
(require racket/list racket/string (prefix-in xml: xml) "../package.rkt")
(provide docx-bytes make-package doc-xml wml-namespaces file-faults)

;; What a strict reader would refuse a .docx for, although this library reads it: a prefix that nothing declares, the same attribute twice, and an id of a
;; relationship that its part does not have. It reads with nothing of the library's own.
(define (file-faults bytes)
  (define pk (read-package bytes))
  (define (tree name) (xml:document-element (parameterize ([xml:collapse-whitespace #f]) (xml:read-xml (open-input-bytes (regexp-replace #rx#"^\357\273\277" (package-ref pk name) #""))))))
  (define (prefix-of name) (cond [(regexp-match #rx"^([^:]+):" (symbol->string name)) => second] [else #f]))
  (define (ids name)
    (define rels (regexp-replace #rx"([^/]*)$" name "_rels/\\1.rels"))
    (if (package-ref pk rels)
        (for*/list ([e (in-list (xml:element-content (tree rels)))] #:when (xml:element? e) [a (in-list (xml:element-attributes e))] #:when (eq? (xml:attribute-name a) 'Id)) (xml:attribute-value a))
        '()))
  (append*
   (for/list ([name (in-list (package-names pk))] #:when (regexp-match? #rx"[.](xml|rels)$" name))
     (define its-ids (ids name))
     (define faults '())
     (define (fault! . what) (set! faults (cons (cons name what) faults)))
     (let loop ([e (tree name)] [known '(("xml" . "") ("xmlns" . ""))])
       (define attributes (map (lambda (a) (cons (xml:attribute-name a) (xml:attribute-value a))) (xml:element-attributes e)))
       (define here (append (for*/list ([a (in-list attributes)] [m (in-value (regexp-match #rx"^xmlns:(.*)$" (symbol->string (car a))))] #:when m) (cons (second m) (cdr a))) known))
       (define (use! prefix) (when (and prefix (not (assoc prefix here))) (fault! 'undeclared prefix)))
       (use! (prefix-of (xml:element-name e)))
       (when (check-duplicates (map car attributes)) (fault! 'twice (check-duplicates (map car attributes))))
       (for ([a (in-list attributes)])
         (define prefix (prefix-of (car a)))
         (use! prefix)
         (when (regexp-match? #rx":(Ignorable|MustUnderstand)$" (symbol->string (car a))) (for-each use! (string-split (cdr a))))
         (when (and prefix (equal? (cond [(assoc prefix here) => cdr] [else #f]) "http://schemas.openxmlformats.org/officeDocument/2006/relationships") (not (member (cdr a) its-ids)))
           (fault! 'no-relationship (cdr a))))
       (for ([k (in-list (xml:element-content e))] #:when (xml:element? k)) (loop k here)))
     (remove-duplicates (reverse faults)))))

(define wml-namespaces
  (string-append
   "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" "
   "xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\" "
   "xmlns:w14=\"http://schemas.microsoft.com/office/word/2010/wordml\""))

(define (doc-xml body #:root-attrs [root-attrs wml-namespaces] #:prefix [prefix "w"])
  (string-append "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n"
                 "<" prefix ":document " root-attrs "><" prefix ":body>" body "</" prefix ":body></" prefix ":document>"))

(define part-types
  '(("word/numbering.xml" "numbering" "application/vnd.openxmlformats-officedocument.wordprocessingml.numbering+xml")
    ("word/styles.xml" "styles" "application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml")
    ("word/comments.xml" "comments" "application/vnd.openxmlformats-officedocument.wordprocessingml.comments+xml")
    ("word/commentsExtended.xml" "commentsExtended" "application/vnd.openxmlformats-officedocument.wordprocessingml.commentsExtended+xml")
    ("word/header1.xml" "header" "application/vnd.openxmlformats-officedocument.wordprocessingml.header+xml")
    ("word/footnotes.xml" "footnotes" "application/vnd.openxmlformats-officedocument.wordprocessingml.footnotes+xml")
    ("word/endnotes.xml" "endnotes" "application/vnd.openxmlformats-officedocument.wordprocessingml.endnotes+xml")
    ("word/settings.xml" "settings" "application/vnd.openxmlformats-officedocument.wordprocessingml.settings+xml")
    ("word/theme/theme1.xml" "theme" "application/vnd.openxmlformats-officedocument.theme+xml")))

(define (content-types names)
  (string-append
   "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n"
   "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">"
   "<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>"
   "<Default Extension=\"xml\" ContentType=\"application/xml\"/>"
   "<Override PartName=\"/word/document.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml\"/>"
   (string-append* (for/list ([t (in-list part-types)] #:when (member (car t) names))
                     (format "<Override PartName=\"/~a\" ContentType=\"~a\"/>" (car t) (caddr t))))
   "</Types>"))

(define package-rels
  (string-append
   "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n"
   "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">"
   "<Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" Target=\"word/document.xml\"/>"
   "</Relationships>"))

(define (document-rels names)
  (string-append
   "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n"
   "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">"
   (string-append* (for/list ([t (in-list part-types)] [i (in-naturals 10)] #:when (member (car t) names))
                     (format "<Relationship Id=\"rId~a\" Type=\"~a/~a\" Target=\"~a\"/>" i
                             (if (equal? (cadr t) "commentsExtended")
                                 "http://schemas.microsoft.com/office/2011/relationships"
                                 "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
                             (cadr t) (substring (car t) 5))))
   "</Relationships>"))

;; extra: (listof (cons part-name xml-string)); numbering, styles and comments parts get their
;; relationships and content types.
(define (make-package document-xml #:parts [extra '()])
  (define names (map car extra))
  (pkg (append (list (part "[Content_Types].xml" (string->bytes/utf-8 (content-types names)))
                     (part "_rels/.rels" (string->bytes/utf-8 package-rels))
                     (part "word/document.xml" (string->bytes/utf-8 document-xml)))
               (if (null? extra) '() (list (part "word/_rels/document.xml.rels" (string->bytes/utf-8 (document-rels names)))))
               (for/list ([e (in-list extra)]) (part (car e) (string->bytes/utf-8 (cdr e)))))))

(define (docx-bytes body #:parts [extra '()])
  (package->bytes (make-package (doc-xml body) #:parts extra)))
