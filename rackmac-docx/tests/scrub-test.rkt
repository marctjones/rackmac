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

(test-case "all changes are answered, also in a content control that begins with a mark, and a control that was put in or taken out"
  (define (control marks inside) (string-append "<w:sdt><w:sdtPr/><w:sdtContent>" marks inside "</w:sdtContent></w:sdt>"))
  (define (pair kind id) (values (format "<w:customXml~aRangeStart w:id=\"~a\" w:author=\"Roe\"/>" kind id) (format "<w:customXml~aRangeEnd w:id=\"~a\"/>" kind id)))
  (define (paragraph kind word) (format "<w:p><w:~a w:id=\"90\" w:author=\"Roe\"><w:r><w:~a>~a</w:~a></w:r></w:~a><w:r><w:t>kept</w:t></w:r></w:p>"
                                        kind (if (equal? kind "ins") "t" "delText") word (if (equal? kind "ins") "t" "delText") kind))
  (define-values (in in-end) (pair "Ins" 1))
  (define-values (out out-end) (pair "Del" 2))
  (define d
    (fresh (string-append in (control in-end (paragraph "ins" "New")) out (control out-end (paragraph "del" "Old"))
                          "<w:p><w:hyperlink w:anchor=\"LinkSecret\"><w:bookmarkStart w:id=\"7\" w:name=\"m\"/><w:del w:id=\"91\" w:author=\"Roe\"><w:r><w:delText>link</w:delText></w:r></w:del></w:hyperlink>"
                          "<w:bookmarkEnd w:id=\"7\"/><w:del w:id=\"92\" w:author=\"Roe\"><w:bookmarkStart w:id=\"8\" w:name=\"n\"/></w:del><w:r><w:t>end</w:t></w:r><w:bookmarkEnd w:id=\"8\"/></w:p>")))
  (check-true (changes-in? d))
  (for ([answer '(accept reject)] [text '("Newkept\nkept\nend\n" "kept\nOldkept\nlinkend\n")] [controls '(1 1)] [link? '(#f #t)])
    (define new (open-docx (docx->bytes (with-all-answered d answer))))
    (define body (part new "word/document.xml"))
    (check-false (changes-in? new))
    (check-false (regexp-match? #rx"Roe|customXml" body))
    (check-equal? (string-append* (regexp-match* #rx"<w:t[^>]*>([^<]*)|</w:p>" body #:match-select (lambda (m) (or (cadr m) "\n")))) text)
    (check-equal? (length (regexp-match* #rx"<w:sdt>" body)) controls)
    (check-equal? (regexp-match? #rx"LinkSecret" body) link?)
    (check-equal? (length (regexp-match* #rx"<w:bookmark(Start|End)" body)) 4 (format "~a" answer))))

(test-case "every kind of change is answered, and what cannot be is still found"
  (define by "w:id=\"5\" w:author=\"Roe\"")
  (define (p properties [words "<w:r><w:t>x</w:t></w:r>"]) (format "<w:p>~a~a</w:p>" properties words))
  (define (table #:table [t ""] #:grid [g ""] #:row [r ""] #:cell [c ""])
    (format "<w:tbl><w:tblPr>~a</w:tblPr><w:tblGrid><w:gridCol w:w=\"100\"/><w:gridCol w:w=\"100\"/>~a</w:tblGrid><w:tr>~a<w:tc><w:tcPr>~a</w:tcPr>~a</w:tc><w:tc>~a</w:tc></w:tr></w:tbl>~a" t g r c (p "") (p "") (p "")))
  (define (was name inside) (format "<w:~aChange ~a><w:~a/></w:~aChange>" name by inside name))
  (define (numbers mark) (p (format "<w:pPr><w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"1\"/>~a</w:numPr></w:pPr>" mark)))
  (define (formula mark) (p "" (format "<m:oMath><m:r><m:t>y</m:t></m:r><w:~a ~a><m:r><m:t>x</m:t></m:r></w:~a></m:oMath>" mark by mark)))
  (define (answered body answer)
    (define d (fresh body))
    (check-true (changes-in? d) body)
    (define new (open-docx (docx->bytes (with-all-answered d answer))))
    (values (part new "word/document.xml") (changes-in? new)))
  (for* ([body (list (p (format "<w:pPr><w:jc w:val=\"center\"/>~a</w:pPr>" (was "pPr" "pPr"))) (p (format "<w:pPr><w:rPr><w:b/>~a</w:rPr></w:pPr>" (was "rPr" "rPr")))
                     (numbers (format "<w:ins ~a/>" by)) (numbers (format "<w:numberingChange ~a w:original=\"1\"/>" by)) (formula "ins") (formula "del")
                     (table #:table (was "tblPr" "tblPr")) (table #:grid "<w:tblGridChange w:id=\"5\"><w:tblGrid><w:gridCol w:w=\"90\"/></w:tblGrid></w:tblGridChange>")
                     (table #:row (format "<w:tblPrEx>~a</w:tblPrEx>" (was "tblPrEx" "tblPrEx"))) (table #:row (format "<w:trPr>~a</w:trPr>" (was "trPr" "trPr")))
                     (table #:cell (was "tcPr" "tcPr")) (table #:cell (format "<w:cellIns ~a/>" by)) (table #:cell (format "<w:cellDel ~a/>" by))
                     (string-append (p "") (format "<w:sectPr>~a</w:sectPr>" (was "sectPr" "sectPr"))))]
         [answer '(accept reject)])
    (define-values (new left?) (answered body answer))
    (check-false left? body)
    (check-false (regexp-match? #rx"Roe|Change" new) body))
  (for ([mark '("ins" "ins" "del" "del")] [answer '(accept reject accept reject)] [there? '(#t #f #f #t)])
    (define-values (new _left?) (answered (formula mark) answer))
    (check-equal? (regexp-match? #rx"<m:t>x" new) there?))
  (for ([answer '(accept reject)] [there? '(#t #f)])
    (define-values (new _left?) (answered (numbers (format "<w:ins ~a/>" by)) answer))
    (check-equal? (regexp-match? #rx"<w:numId" new) there?))
  (define-values (_new left?) (answered (table #:cell (format "<w:cellMerge ~a w:vMerge=\"cont\"/>" by)) 'accept))
  (check-true left?))

(test-case "a comment on words whose deletion is accepted goes with them"
  (define d
    (fresh (string-append "<w:p><w:r><w:t>Pay</w:t></w:r><w:commentRangeStart w:id=\"0\"/><w:del w:id=\"5\" w:author=\"Roe\"><w:r><w:delText> soon</w:delText></w:r><w:r><w:commentReference w:id=\"0\"/></w:r></w:del>"
                          "<w:commentRangeEnd w:id=\"0\"/></w:p>")))
  (check-false (regexp-match? #rx"Too vague|commentR" (all-of (open-docx (docx->bytes (with-all-answered d 'accept))))))
  (check-true (regexp-match? #rx"Too vague" (all-of (open-docx (docx->bytes (with-all-answered d 'reject)))))))

(test-case "changes that are kept have no names, and comments only stay when they are asked for"
  (define-values (d gone-of-kept left) (sent (fresh) #:changes 'keep))
  (check-equal? (length (list-revisions (docx-body d))) 1)
  (check-equal? (docx-comments d) '())
  (check-false (regexp-match? "2026-10-01" (all-of d)) "when a change was made is not told")
  (check-not-false (member "when the changes and comments were made" gone-of-kept))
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

(test-case "changes are answered wherever they are, and one that cannot be is said"
  (define (change text) (format "<w:del w:id=\"7\" w:author=\"C. Moe\"><w:r><w:delText>~a</w:delText></w:r></w:del>" text))
  (define box (string-append "<w:p><w:r><w:pict><v:shape xmlns:v=\"urn:schemas-microsoft-com:vml\"><v:textbox><w:txbxContent><w:p>" (change "boxed") "<w:r><w:t>kept</w:t></w:r></w:p></w:txbxContent></v:textbox></v:shape></w:pict></w:r></w:p>"))
  (define with-box (docx-pkg (fresh (string-append box "<w:sectPr><w:headerReference w:type=\"first\" r:id=\"rIdOdd\"/></w:sectPr>"))))
  (define odd (with (with-more-rels with-box "word/_rels/document.xml.rels" (rel "rIdOdd" "header" "top.xml"))
                    "word/top.xml" (string-append "<?xml version=\"1.0\"?><w:hdr " wml-namespaces "><w:p>" (change "overhead") "</w:p></w:hdr>")))
  (define-values (d gone _left) (sent (open-docx odd)))
  (check-false (regexp-match? "boxed|overhead|Moe" (all-of d)))
  (check-true (string-contains? (all-of d) "kept"))
  (check-equal? (car gone) "the tracked changes, which are accepted")
  ;; in content controls: in a paragraph, around paragraphs, around a row and around a cell
  (define (control inside) (format "<w:sdt><w:sdtPr/><w:sdtContent>~a</w:sdtContent></w:sdt>" inside))
  (define (cell-of inside) (format "<w:tc><w:p>~a</w:p></w:tc>" inside))
  (define kept "<w:r><w:t>kept</w:t></w:r>")
  (define-values (c gone-of-controls _left3)
    (sent (fresh (string-append "<w:p>" (control (string-append (change "first") kept)) "</w:p>" (control (string-append "<w:p>" (change "second") kept "</w:p>"))
                                "<w:tbl><w:tr>" (cell-of kept) (control (cell-of (string-append (change "third") kept))) "</w:tr>" (control (string-append "<w:tr>" (cell-of (change "fourth")) (cell-of kept) "</w:tr>")) "</w:tbl><w:p/>"))))
  (check-false (regexp-match? "first|second|third|fourth|w:del|Moe" (part c "word/document.xml")))
  (check-equal? (length (regexp-match* "kept" (part c "word/document.xml"))) 5)
  (check-equal? (length (regexp-match* "<w:sdtContent>" (part c "word/document.xml"))) 4)
  (check-equal? (car gone-of-controls) "the tracked changes, which are accepted")
  (define cell "<w:tc><w:tcPr><w:cellIns w:id=\"8\" w:author=\"C. Moe\"/></w:tcPr><w:p><w:r><w:t>new</w:t></w:r></w:p></w:tc>")
  (define-values (_e gone-too left) (sent (fresh (string-append "<w:tbl><w:tr>" cell "<w:tc><w:p/></w:tc></w:tr><w:tr><w:tc><w:p/></w:tc><w:tc><w:p/></w:tc></w:tr></w:tbl><w:p/>"))))
  (check-regexp-match "^tracked changes that Rackmac cannot accept" (car left))
  (check-false (for/or ([g (in-list gone-too)]) (regexp-match? "tracked changes" g))))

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
