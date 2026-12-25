#lang racket/base
;; Files made to do harm are refused with words for the person, and without the room or the time they ask for (#861).
(require racket/string rackunit "../model.rkt" "../package.rkt" "build.rkt")

(define refused #rx"^This file cannot be opened: ")
(define (check-refused what bytes) (check-exn refused (lambda () (open-docx bytes)) what))

(test-case "a part that unpacks to more than any document holds"
  (check-refused "zip bomb" (package->bytes (package-set (make-package (doc-xml "<w:p/>")) "word/media/a.bin" (make-bytes (* 257 1024 1024) 0)))))

(test-case "two parts of one name"
  (define its (make-package (doc-xml "<w:p/>")))
  (check-refused "duplicate" (package->bytes (pkg (append (pkg-parts its) (list (part "word/DOCUMENT.xml" #"<x/>")))))))

(test-case "elements nested without end"
  (check-refused "depth" (docx-bytes (string-append (string-append* (for/list ([_ (in-range 5000)]) "<w:sdt>"))
                                                    (string-append* (for/list ([_ (in-range 5000)]) "</w:sdt>"))))))

(test-case "a document type, which could declare entities that expand"
  (check-refused "doctype"
                 (package->bytes (make-package (string-append "<?xml version=\"1.0\"?><!DOCTYPE a [<!ENTITY b \"c\">]>" (substring (doc-xml "<w:p/>") 57))))))

(define plain (docx-bytes "<w:p><w:r><w:t>Hello</w:t></w:r></w:p>"))
(define (with-main text) (package->bytes (package-set (read-package plain) "word/document.xml" text)))

(test-case "parts that are damaged"
  (check-refused "a tag that is not closed" (with-main #"<w:document><w:body>"))
  (check-refused "no element" (with-main #"nothing"))
  (check-refused "an empty part" (with-main #""))
  (check-refused "a character that Unicode does not have" (with-main (string->bytes/utf-8 (doc-xml "<w:p><w:r><w:t>&#xD800;</w:t></w:r></w:p>"))))
  (check-refused "a part of another format" (with-main #"<a:theme xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\"/>"))
  (define at (caar (regexp-match-positions #rx#"word/document.xml" plain)))
  (check-refused "packed data that is overwritten" (bytes-append (subbytes plain 0 (+ at 17)) (make-bytes 60 255) (subbytes plain (+ at 77)))))

(test-case "a name that no part can have, and a file that is cut off"
  (define more (package->bytes (package-set (read-package plain) "word/x.xml" #"<x/>")))
  (check-refused "a null character" (regexp-replace* #rx#"word/x.xml" more #"word/\0.xml"))
  (check-refused "cut off" (subbytes plain 0 (- (bytes-length plain) 40)))
  (check-refused "no zip" #"words"))

(test-case "an ordinary document is not refused"
  (check-true (docx? (open-docx (docx-bytes "<w:p><w:r><w:t>Hello</w:t></w:r></w:p>")))))
