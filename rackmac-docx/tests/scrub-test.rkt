#lang racket/base
;; A copy for somebody else: what is only for the writers goes, the rest stays, and it is said what is still in it.
(require racket/port racket/runtime-path racket/string racket/system racket/file rackunit
         "../package.rkt" "../model.rkt" "../revisions.rkt" "../comments.rkt" "../scrub.rkt" "build.rkt")

(define-runtime-path corpus-dir "corpus")

(define body
  (string-append
   "<w:p w:rsidR=\"00A1B2C3\" w:rsidRDefault=\"00A1B2C3\"><w:r w:rsidR=\"00D4E5F6\"><w:t xml:space=\"preserve\">Pay </w:t></w:r>"
   "<w:ins w:id=\"5\" w:author=\"J. Roe\" w:date=\"2026-10-01T00:00:00Z\"><w:r><w:t xml:space=\"preserve\">promptly </w:t></w:r></w:ins>"
   "<w:commentRangeStart w:id=\"0\"/><w:r><w:t>the fee</w:t></w:r><w:commentRangeEnd w:id=\"0\"/>"
   "<w:r><w:rPr><w:rStyle w:val=\"CommentReference\"/></w:rPr><w:commentReference w:id=\"0\"/></w:r>"
   "<w:r><w:rPr><w:b/></w:rPr></w:r></w:p><w:sectPr><w:headerReference w:type=\"default\" r:id=\"rId14\"/></w:sectPr>"))
(define comments (string-append "<?xml version=\"1.0\"?><w:comments " wml-namespaces ">"
                                "<w:comment w:id=\"0\" w:author=\"A. Doe\" w:initials=\"AD\"><w:p><w:r><w:t>Too vague</w:t></w:r></w:p></w:comment></w:comments>"))
(define core (string-append "<?xml version=\"1.0\"?><cp:coreProperties xmlns:cp=\"http://schemas.openxmlformats.org/package/2006/metadata/core-properties\" "
                            "xmlns:dc=\"http://purl.org/dc/elements/1.1/\"><dc:title>Settlement</dc:title><dc:creator>J. Roe</dc:creator>"
                            "<cp:lastModifiedBy>A. Doe</cp:lastModifiedBy></cp:coreProperties>"))
(define custom (string-append "<?xml version=\"1.0\"?><Properties xmlns=\"http://schemas.openxmlformats.org/officeDocument/2006/custom-properties\">"
                              "<property name=\"DocID\">NY-123456</property></Properties>"))
(define settings (string-append "<?xml version=\"1.0\"?><w:settings " wml-namespaces "><w:zoom/><w:rsids><w:rsidRoot w:val=\"00A1B2C3\"/></w:rsids></w:settings>"))
(define people (string-append "<?xml version=\"1.0\"?><w15:people xmlns:w15=\"http://schemas.microsoft.com/office/word/2012/wordml\"><w15:person w15:author=\"A. Doe\"/></w15:people>"))
(define header (string-append "<?xml version=\"1.0\"?><w:hdr " wml-namespaces "><w:p><w:ins w:id=\"9\" w:author=\"B. Poe\"><w:r><w:t>Draft</w:t></w:r></w:ins></w:p></w:hdr>"))
(define app (string-append "<?xml version=\"1.0\"?><Properties xmlns=\"http://schemas.openxmlformats.org/officeDocument/2006/extended-properties\"><Company>Roe LLP</Company><Pages>2</Pages></Properties>"))
(define types "http://schemas.openxmlformats.org/officeDocument/2006/relationships/")
(define (rel id type target [more ""]) (format "<Relationship Id=\"~a\" Type=\"~a~a\" Target=\"~a\"~a/>" id types type target more))
(define (rels . all) (string->bytes/utf-8 (string-append "<?xml version=\"1.0\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">" (string-append* all) "</Relationships>")))
(define (with p . names-and-data)
  (let loop ([p p] [l names-and-data])
    (if (null? l) p (loop (package-set p (car l) (if (string? (cadr l)) (string->bytes/utf-8 (cadr l)) (cadr l))) (cddr l)))))
(define (with-more-rels p name . all) (package-set p name (regexp-replace #rx#"</Relationships>" (package-ref p name) (lambda (_) (string->bytes/utf-8 (string-append (string-append* all) "</Relationships>"))))))
(define (fresh [body body])
  (define p
    (with (make-package (doc-xml body) #:parts (list (cons "word/comments.xml" comments) (cons "word/settings.xml" settings) (cons "word/header1.xml" header)))
          "word/people.xml" people "docProps/core.xml" core "docProps/app.xml" app "docProps/custom.xml" custom
          "word/_rels/settings.xml.rels" (rels (rel "rId1" "attachedTemplate" "file:///C:/Users/jroe/Memo.dotx" " TargetMode=\"External\""))))
  (open-docx
   (with-more-rels
    (with-more-rels p "word/_rels/document.xml.rels" "<Relationship Id=\"rIdPeople\" Type=\"http://schemas.microsoft.com/office/2011/relationships/people\" Target=\"people.xml\"/>")
    "_rels/.rels" "<Relationship Id=\"rIdCore\" Type=\"http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties\" Target=\"docProps/core.xml\"/>"
    (rel "rIdApp" "extended-properties" "docProps/app.xml") (rel "rIdCustom" "custom-properties" "docProps/custom.xml"))))
(define (part d name) (bytes->string/utf-8 (package-ref (docx-pkg d) name)))
(define (all-of d) (apply string-append (for/list ([n (in-list (package-names (docx-pkg d)))]) (string-append n (part d n)))))
(define (sent d #:changes [changes 'accept] #:comments? [comments? #f])
  (define-values (new gone left) (docx-to-send d #:changes changes #:comments? comments?))
  (values (open-docx (docx->bytes new)) gone left))

(test-case "the finished text: changes are accepted, and nothing says who wrote it"
  (define-values (d gone left) (sent (fresh)))
  (define all (all-of d))
  (for ([private '("Roe" "Doe" "Poe" "Too vague" "rsid" "jroe" "comment" "people" "w:ins")]) (check-false (regexp-match? private all) private))
  (check-equal? (document-text d) "Pay promptly the fee\n")
  (check-true (string-contains? (part d "word/document.xml") "<w:b/>") "a run that never had a comment's mark stays")
  (check-true (string-contains? (part d "word/header1.xml") "Draft"))
  (check-true (string-contains? (part d "docProps/app.xml") "<Pages>2</Pages>"))
  (check-equal? gone '("the tracked changes, which are accepted" "1 comment" "the names of A. Doe, B. Poe, J. Roe" "the author, the company and other properties" "where its template is kept"))
  (check-equal? left '("the title \u201CSettlement\u201D" "1 property that another program put in, such as DocID")))

(test-case "changes that are kept have no names, and comments only stay when they are asked for"
  (define-values (d _gone left) (sent (fresh) #:changes 'keep))
  (check-equal? (length (list-revisions (docx-body d))) 1)
  (check-equal? (docx-comments d) '())
  (check-true (string-contains? (part d "word/document.xml") "w:author=\"Author\""))
  (check-false (regexp-match? "Roe|Doe|Poe" (all-of d)))
  (check-equal? (car left) "the tracked changes, with the words that they delete")
  (define-values (e gone left-too) (sent (fresh) #:changes 'keep #:comments? #t))
  (check-equal? (map comment-author (docx-comments e)) '("Author"))
  (check-true (string-contains? (all-of e) "Too vague"))
  (check-false (regexp-match? "Roe|Doe|Poe" (all-of e)))
  (check-not-false (member "the comments" left-too))
  (check-false (member "1 comment" gone))
  (define-values (r _g _l) (sent (fresh) #:changes 'reject))
  (check-equal? (document-text r) "Pay the fee\n"))

(test-case "what may matter and stays is said"
  (define hidden (fresh "<w:p><w:r><w:rPr><w:vanish/></w:rPr><w:t>secret</w:t></w:r><w:r><w:t>seen</w:t></w:r></w:p>"))
  (define-values (_d _gone left) (sent hidden))
  (check-not-false (member "hidden text" left))
  (define shown (fresh "<w:p><w:r><w:rPr><w:vanish w:val=\"0\"/></w:rPr><w:t>seen</w:t></w:r></w:p>"))
  (define-values (_e _gone2 left2) (sent shown))
  (check-false (member "hidden text" left2)))

(test-case "data that another program keeps in the file is said, but not a list of sources"
  (define (left-with item)
    (define p (with-more-rels (docx-pkg (fresh)) "word/_rels/document.xml.rels" (rel "rIdData" "customXml" "../customXml/item1.xml")))
    (define-values (_d _gone left) (sent (open-docx (with p "customXml/item1.xml" item))))
    (member "data that other programs keep in it" left))
  (check-not-false (left-with "<p:properties xmlns:p=\"urn:p\"><Matter>12-345</Matter></p:properties>"))
  (check-false (left-with "<b:Sources xmlns:b=\"urn:b\"><b:Source>Doe</b:Source></b:Sources>")))

(test-case "a document that has nothing private stays as it is"
  (define d (open-docx (docx-bytes "<w:p><w:r><w:t>Hello</w:t></w:r></w:p>")))
  (define-values (new gone left) (docx-to-send d))
  (check-equal? (list gone left) '(() ()))
  (check-equal? (document-text new) "Hello\n"))

(define pandoc (find-executable-path "pandoc"))
(test-case "a redline of pandoc's, ready to send, reads in pandoc without its comments"
  (define-values (d _gone _left) (sent (open-docx (path->string (build-path corpus-dir "pandoc-redline.docx")))))
  (check-false (regexp-match? #rx"J[.] Roe|A[.] Doe" (all-of d)))
  (when pandoc
    (define tmp (make-temporary-file "rackmac-scrub-~a.docx"))
    (call-with-output-file tmp #:exists 'truncate (lambda (o) (write-bytes (docx->bytes d) o)))
    (define all (with-output-to-string (lambda () (system* pandoc "-f" "docx" "-t" "plain" "--track-changes=all" (path->string tmp)))))
    (delete-file tmp)
    (define flat (regexp-replace* #rx"\n" all " "))
    (check-false (regexp-match? #rx"Payment|Each Party bears its own costs" flat) "the comments' own text is gone")
    (check-regexp-match #rx"wire deadline realistic[?]" flat "the text they were anchored to stays")
    (check-regexp-match #rx"one hundred thousand" all)))
