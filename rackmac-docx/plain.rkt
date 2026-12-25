#lang racket/base
;; A new .docx from lines of text: the least that Word opens, and the look that a new document has in Word.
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
                 "<Override PartName=\"/word/styles.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml\"/>"
                 "</Types>"))
(define document-relationships
  (string-append declaration
                 "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">"
                 "<Relationship Id=\"rId1\" Type=\"" relationships "/styles\" Target=\"styles.xml\"/>"
                 "</Relationships>"))
;; Calibri of 11 points, 8 points after a paragraph. The headings come when they are used (looks.rkt).
(define styles
  (string-append declaration
                 "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">"
                 "<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii=\"Calibri\" w:hAnsi=\"Calibri\" w:eastAsia=\"Calibri\" w:cs=\"Calibri\"/>"
                 "<w:sz w:val=\"22\"/><w:szCs w:val=\"22\"/></w:rPr></w:rPrDefault>"
                 "<w:pPrDefault><w:pPr><w:spacing w:after=\"160\" w:line=\"259\" w:lineRule=\"auto\"/></w:pPr></w:pPrDefault></w:docDefaults>"
                 "<w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"><w:name w:val=\"Normal\"/><w:qFormat/></w:style>"
                 "</w:styles>"))
(define package-relationships
  (string-append declaration
                 "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">"
                 "<Relationship Id=\"rId1\" Type=\"" relationships "/officeDocument\" Target=\"word/document.xml\"/>"
                 "</Relationships>"))

;; Every "\n" ends a paragraph, and what follows the last one is a paragraph when it has anything in it. There is always one.
(define (plain-docx-bytes text)
  (define lines (if (string=? text "") (list "") (string-split text "\n" #:trim? #f)))
  (define paragraphs (if (and (pair? lines) (pair? (rest lines)) (string=? (last lines) "")) (drop-right lines 1) lines))
  (define body
    (append (for/list ([line (in-list paragraphs)])
              (x 'w:p '() (if (string=? line "") '() (list (x 'w:r '() (list (x 'w:t '((xml:space . "preserve")) (list line))))))))
            (list (x 'w:sectPr '()                      ; Letter, an inch at each side
                     (list (x 'w:pgSz '((w:w . "12240") (w:h . "15840")) '())
                           (x 'w:pgMar '((w:top . "1440") (w:right . "1440") (w:bottom . "1440") (w:left . "1440") (w:header . "720") (w:footer . "720") (w:gutter . "0")) '()))))))
  (define root (x 'w:document '((xmlns:w . "http://schemas.openxmlformats.org/wordprocessingml/2006/main")) (list (x 'w:body '() body))))
  (define empty (bytes->xdoc (string->bytes/utf-8 (string-append declaration "<w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"/>"))))
  (package->bytes
   (pkg (list (part "[Content_Types].xml" (string->bytes/utf-8 content-types))
              (part "_rels/.rels" (string->bytes/utf-8 package-relationships))
              (part "word/_rels/document.xml.rels" (string->bytes/utf-8 document-relationships))
              (part "word/styles.xml" (string->bytes/utf-8 styles))
              (part "word/document.xml" (xdoc->bytes (struct-copy xdoc empty [root root])))))))
