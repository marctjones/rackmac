#lang racket/base
;; What the clean-up of a document leaves in it: everything that is in use, wherever that is said.
(require rackunit racket/list "build.rkt" "../main.rkt" (only-in "../model.rkt" docx-pkg) "../package.rkt")

(define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships/")
(define (with-relationships p name . rels)
  (define all (for/list ([r (in-list rels)]) (format "<Relationship Id=\"~a\" Type=\"~a~a\" Target=\"~a\"/>" (first r) office (second r) (third r))))
  (define rels-part (rels-name name))
  (define old (or (package-ref p rels-part) #"<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"></Relationships>"))
  (package-set p rels-part (regexp-replace #rx#"</Relationships>" old (lambda (end) (bytes-append (string->bytes/utf-8 (apply string-append all)) end)))))

(test-case "pictures behind the pages and in headers, and the headers of each section, stay"
  (define (header words) (format "<w:hdr ~a><w:p><w:r><w:t>~a</w:t></w:r><w:r><w:drawing><a:blip xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\" r:embed=\"rId1\"/></w:drawing></w:r></w:p></w:hdr>" wml-namespaces words))
  (define (section id) (format "<w:sectPr><w:headerReference w:type=\"default\" r:id=\"~a\"/></w:sectPr>" id))
  (define document
    (format "<w:document ~a><w:background w:color=\"FFFFFF\"><v:background xmlns:v=\"urn:schemas-microsoft-com:vml\"><v:fill r:id=\"rIdBack\"/></v:background></w:background><w:body><w:p><w:pPr>~a</w:pPr><w:r><w:t>One</w:t></w:r></w:p><w:p><w:r><w:t>Two</w:t></w:r></w:p>~a</w:body></w:document>"
            wml-namespaces (section "rIdA") (section "rIdB")))
  (define p
    (for/fold ([p (with-relationships (with-relationships (with-relationships (make-package document #:parts (list (cons "word/headerA.xml" (header "A")) (cons "word/headerB.xml" (header "B"))))
                                                                              "word/document.xml" '("rIdBack" "image" "media/back.png") '("rIdA" "header" "headerA.xml") '("rIdB" "header" "headerB.xml"))
                                                          "word/headerA.xml" '("rId1" "image" "media/a.png"))
                                      "word/headerB.xml" '("rId1" "image" "media/b.png"))])
              ([name (in-list '("back" "a" "b" "unused"))])
      (package-set p (format "word/media/~a.png" name) (string->bytes/utf-8 name))))
  (define d (open-docx (package->bytes p)))
  (define t (docx->text d))
  (define typed (docx-with-text d (word-text (string-append "x" (word-text-string t)) (for/list ([s (in-list (word-text-settings t))]) (list* (add1 (first s)) (add1 (second s)) (cddr s))))))
  (check-equal? (remove* (package-names (docx-pkg typed)) (package-names p)) '("word/media/unused.png"))
  (check-equal? (file-faults (docx->bytes typed)) '()))
