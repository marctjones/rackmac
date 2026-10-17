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

(define content-types
  (string-append
   "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n"
   "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">"
   "<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>"
   "<Default Extension=\"xml\" ContentType=\"application/xml\"/>"
   "<Override PartName=\"/word/document.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml\"/>"
   "</Types>"))

(define package-rels
  (string-append
   "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n"
   "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">"
   "<Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" Target=\"word/document.xml\"/>"
   "</Relationships>"))

(define (make-package document-xml #:parts [extra '()])
  (pkg (append (list (part "[Content_Types].xml" (string->bytes/utf-8 content-types))
                     (part "_rels/.rels" (string->bytes/utf-8 package-rels))
                     (part "word/document.xml" (string->bytes/utf-8 document-xml)))
               (for/list ([e (in-list extra)]) (part (car e) (string->bytes/utf-8 (cdr e)))))))

(define (docx-bytes body . args)
  (package->bytes (make-package (doc-xml body))))
