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

(test-case "an ordinary document is not refused"
  (check-true (docx? (open-docx (docx-bytes "<w:p><w:r><w:t>Hello</w:t></w:r></w:p>")))))
