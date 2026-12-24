#lang racket/base
;; A new .docx from lines of text: the least that Word opens. Word's own defaults say how it looks.
(require racket/contract/base racket/list racket/string "package.rkt" "xml.rkt")
(provide (contract-out [plain-docx-bytes (-> string? bytes?)]))

(define declaration "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n")
(define relationships "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define content-types
  (string-append declaration
                 "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">"
                 "<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>"
                 "<Default Extension=\"xml\" ContentType=\"application/xml\"/>"
                 "<Override PartName=\"/word/document.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml\"/>"
                 "</Types>"))
(define package-relationships
  (string-append declaration
                 "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">"
                 "<Relationship Id=\"rId1\" Type=\"" relationships "/officeDocument\" Target=\"word/document.xml\"/>"
                 "</Relationships>"))

;; Every "\n" ends a paragraph, and what follows the last one is a paragraph when it has anything in it.
(define (plain-docx-bytes text)
  (define lines (string-split text "\n" #:trim? #f))
  (define paragraphs (if (and (pair? lines) (pair? (rest lines)) (string=? (last lines) "")) (drop-right lines 1) lines))
  (define body
    (append (for/list ([line (in-list paragraphs)])
              (x 'w:p '() (if (string=? line "") '() (list (x 'w:r '() (list (x 'w:t '((xml:space . "preserve")) (list line))))))))
            (list (x 'w:sectPr '() '()))))
  (define root (x 'w:document '((xmlns:w . "http://schemas.openxmlformats.org/wordprocessingml/2006/main")) (list (x 'w:body '() body))))
  (define empty (bytes->xdoc (string->bytes/utf-8 (string-append declaration "<w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"/>"))))
  (package->bytes
   (pkg (list (part "[Content_Types].xml" (string->bytes/utf-8 content-types))
              (part "_rels/.rels" (string->bytes/utf-8 package-relationships))
              (part "word/document.xml" (xdoc->bytes (struct-copy xdoc empty [root root])))))))
