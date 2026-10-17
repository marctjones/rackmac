#lang racket/base
;; Builds small .docx packages in memory for tests: the minimum Word needs ([Content_Types].xml,
;; the package relationship, word/document.xml), plus optional numbering and comments parts.
;; `body` is the inner XML of w:body; `w:` is bound to the WordprocessingML namespace.
(require racket/string "../package.rkt")
(provide docx-bytes make-package doc-xml wml-namespaces)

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
