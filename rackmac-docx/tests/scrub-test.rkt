#lang racket/base
;; Scrub before sending: each removal does what it says and nothing else.
(require racket/list racket/port racket/runtime-path racket/string racket/system racket/file rackunit
         "../xml.rkt" "../package.rkt" "../model.rkt" "../revisions.rkt" "../comments.rkt" "../scrub.rkt" "build.rkt")

(define-runtime-path corpus-dir "corpus")

(define body
  (string-append
   "<w:p w:rsidR=\"00A1B2C3\" w:rsidRDefault=\"00A1B2C3\"><w:r w:rsidR=\"00D4E5F6\"><w:t xml:space=\"preserve\">Pay </w:t></w:r>"
   "<w:ins w:id=\"5\" w:author=\"J. Roe\" w:date=\"2026-10-01T00:00:00Z\"><w:r><w:t xml:space=\"preserve\">promptly </w:t></w:r></w:ins>"
   "<w:commentRangeStart w:id=\"0\"/><w:r><w:t>the fee</w:t></w:r><w:commentRangeEnd w:id=\"0\"/>"
   "<w:r><w:rPr><w:rStyle w:val=\"CommentReference\"/></w:rPr><w:commentReference w:id=\"0\"/></w:r>"
   "<w:r><w:rPr><w:b/></w:rPr></w:r></w:p>"))
(define comments (string-append "<?xml version=\"1.0\"?><w:comments " wml-namespaces ">"
                                "<w:comment w:id=\"0\" w:author=\"A. Doe\" w:initials=\"AD\"><w:p><w:r><w:t>Too vague</w:t></w:r></w:p></w:comment></w:comments>"))
(define core (string-append "<?xml version=\"1.0\"?><cp:coreProperties xmlns:cp=\"http://schemas.openxmlformats.org/package/2006/metadata/core-properties\" "
                            "xmlns:dc=\"http://purl.org/dc/elements/1.1/\"><dc:title>Settlement</dc:title><dc:creator>J. Roe</dc:creator>"
                            "<cp:lastModifiedBy>A. Doe</cp:lastModifiedBy></cp:coreProperties>"))
(define custom (string-append "<?xml version=\"1.0\"?><Properties xmlns=\"http://schemas.openxmlformats.org/officeDocument/2006/custom-properties\">"
                              "<property name=\"DocID\">NY-123456</property></Properties>"))
(define settings (string-append "<?xml version=\"1.0\"?><w:settings " wml-namespaces "><w:zoom/><w:rsids><w:rsidRoot w:val=\"00A1B2C3\"/></w:rsids></w:settings>"))
(define (fresh) (open-docx (package-set (package-set (make-package (doc-xml body) #:parts (list (cons "word/comments.xml" comments) (cons "word/settings.xml" settings)))
                                                     "docProps/core.xml" (string->bytes/utf-8 core))
                                        "docProps/custom.xml" (string->bytes/utf-8 custom))))
(define (part pk name) (bytes->string/utf-8 (package-ref pk name)))

(test-case "the default scrub: comments, author names, properties and rsids go; the text and custom properties stay"
  (define-values (pk report) (scrub-package (fresh)))
  (define doc (part pk "word/document.xml"))
  (check-false (regexp-match? #rx"comment(RangeStart|RangeEnd|Reference)" doc))
  (check-false (regexp-match? #rx"w:rsid" doc))
  (check-false (regexp-match? #rx"J[.] Roe" doc))
  (check-true (string-contains? doc "w:author=\"Author\"") "the kept insertion's author is replaced")
  (check-true (string-contains? doc "<w:b/>") "a run that never held a comment reference is kept")
  (check-false (regexp-match? #rx"CommentReference" doc) "the comment reference's run is gone with it")
  (check-equal? (docx-comments (open-docx pk)) '())
  (check-equal? (document-text (open-docx pk)) "Pay promptly the fee\n" "the text is unchanged")
  (check-equal? (length (list-revisions (docx-body (open-docx pk)))) 1 "tracked changes are kept unless asked")
  (define props (part pk "docProps/core.xml"))
  (check-false (regexp-match? #rx"J[.] Roe|A[.] Doe" props))
  (check-true (string-contains? props "<dc:title>Settlement</dc:title>") "the title is not personal information")
  (check-true (string-contains? (part pk "docProps/custom.xml") "NY-123456") "the DMS ID is kept by default")
  (check-false (regexp-match? #rx"rsids" (part pk "word/settings.xml")))
  (check-equal? report '("Kept 1 tracked change" "Removed 1 comment" "Replaced the author names on remaining changes and comments with \"Author\""
                         "Removed the editing-session identifiers (rsids)" "Cleared the author, last-modified-by, company and manager properties")))

(test-case "accepting or rejecting the changes, and removing custom properties, on request"
  (define-values (pa ra) (scrub-package (fresh) #:revisions 'accept #:custom-properties? #t))
  (check-equal? (document-text (open-docx pa)) "Pay promptly the fee\n")
  (check-equal? (list-revisions (docx-body (open-docx pa))) '())
  (check-false (string-contains? (part pa "docProps/custom.xml") "NY-123456"))
  (check-not-false (member "Accepted 1 tracked change in the body" ra))
  (define-values (pr rr) (scrub-package (fresh) #:revisions 'reject))
  (check-equal? (document-text (open-docx pr)) "Pay the fee\n"))

(test-case "nothing asked, nothing changed"
  (define d (fresh))
  (define-values (pk report) (scrub-package d #:comments? #f #:authors? #f #:properties? #f #:rsids? #f))
  (for ([n (in-list (package-names (docx-pkg d)))])
    (check-false (canonical-difference (bytes->xdoc (package-ref (docx-pkg d) n)) (bytes->xdoc (package-ref pk n))) n))
  (check-equal? report '("Kept 1 tracked change")))

(define pandoc (find-executable-path "pandoc"))
(test-case "the corpus redline, scrubbed and accepted, reads in pandoc as the accepted text without comments"
  (define d (open-docx (path->string (build-path corpus-dir "pandoc-redline.docx"))))
  (define-values (pk report) (scrub-package d #:revisions 'accept))
  (check-false (regexp-match? #rx"J[.] Roe|A[.] Doe" (part pk "word/document.xml")))
  (when pandoc
    (define tmp (make-temporary-file "rackmac-scrub-~a.docx"))
    (call-with-output-file tmp #:exists 'truncate (lambda (o) (write-bytes (package->bytes pk) o)))
    (define all (with-output-to-string (lambda () (system* pandoc "-f" "docx" "-t" "plain" "--track-changes=all" (path->string tmp)))))
    (delete-file tmp)
    (define flat (regexp-replace* #rx"\n" all " "))
    (check-false (regexp-match? #rx"Payment|Each Party bears its own costs" flat) "the comments' own text is gone")
    (check-regexp-match #rx"wire deadline realistic[?]" flat "the text they were anchored to stays")
    (check-regexp-match #rx"one hundred thousand" all)))
