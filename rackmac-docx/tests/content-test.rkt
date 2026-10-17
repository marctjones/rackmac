#lang racket/base
;; Nothing is left out silently: every kind of content Rackmac does not edit is a labelled
;; placeholder in the projection and an entry in the content report, with its status.
(require racket/list racket/runtime-path racket/string rackunit
         "../model.rkt" "../projection.rkt" "../content.rkt" "build.rkt")

(define-runtime-path corpus-dir "corpus")

(define (r text [rpr ""]) (format "<w:r>~a<w:t xml:space=\"preserve\">~a</w:t></w:r>" (if (string=? rpr "") "" (format "<w:rPr>~a</w:rPr>" rpr)) text))
(define (graphic uri inner) (format "<w:r><w:drawing><wp:inline><a:graphic><a:graphicData uri=\"~a\">~a</a:graphicData></a:graphic></wp:inline></w:drawing></w:r>" uri inner))
(define body
  (string-append
   "<w:p>" (r "Picture ")
   (graphic "http://schemas.openxmlformats.org/drawingml/2006/picture" "<pic:pic/>")
   (r " chart ") (graphic "http://schemas.openxmlformats.org/drawingml/2006/chart" "<c:chart r:id=\"rId8\"/>")
   (r " box ") (graphic "http://schemas.microsoft.com/office/word/2010/wordprocessingShape"
                        "<wps:wsp><wps:txbx><w:txbxContent><w:p><w:r><w:t>DRAFT Privileged and Confidential</w:t></w:r></w:p></w:txbxContent></wps:txbx></wps:wsp>")
   "<w:r><w:pict><v:shape><v:textbox><w:txbxContent><w:p><w:r><w:t>Old VML box</w:t></w:r></w:p></w:txbxContent></v:textbox></v:shape></w:pict></w:r>"
   "<w:r><w:object><o:OLEObject ProgID=\"Excel.Sheet.12\"/></w:object></w:r>"
   "<m:oMath><m:r><m:t>x</m:t></m:r></m:oMath>"
   "<w:sdt><w:sdtContent>" (r "Client Name") "</w:sdtContent></w:sdt>"
   "<w:r><w:fldChar w:fldCharType=\"begin\"><w:ffData><w:checkBox/></w:ffData></w:fldChar></w:r><w:r><w:instrText> FORMCHECKBOX </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r>"
   "<w:r><w:fldChar w:fldCharType=\"begin\"><w:ffData><w:textInput/></w:ffData></w:fldChar></w:r><w:r><w:instrText> FORMTEXT </w:instrText></w:r>"
   "<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>" (r "typed") "<w:r><w:fldChar w:fldCharType=\"end\"/></w:r>"
   (r "secret note" "<w:vanish/>")
   "<w:r><w:foo/></w:r>"
   "</w:p>"
   "<w:altChunk r:id=\"rId20\"/>"
   "<w:p><w:pPr><w:sectPr><w:pgSz w:w=\"15840\" w:h=\"12240\" w:orient=\"landscape\"/></w:sectPr></w:pPr>" (r "Schedule") "</w:p>"
   "<w:tbl><w:tr><w:tc><w:tcPr><w:cellIns w:id=\"9\" w:author=\"A\"/></w:tcPr><w:p>" (r "cell") "</w:p></w:tc></w:tr></w:tbl>"
   "<w:p>" (r "End") "</w:p><w:sectPr/>"))
(define header (string-append "<?xml version=\"1.0\"?><w:hdr " wml-namespaces "><w:p><w:r><w:t>CONFIDENTIAL SETTLEMENT COMMUNICATION</w:t></w:r></w:p></w:hdr>"))
(define d (open-docx (make-package (doc-xml body) #:parts (list (cons "word/header1.xml" header)))))
(define items (docx-content-report d))
(define (item what) (findf (lambda (i) (eq? (content-item-what i) what)) items))

(test-case "each kind of content has its entry, label and status"
  (for ([expect '((image "Picture" read-only) (chart "Chart" placeholder) (text-box "Text box" placeholder)
                  (embedded "Embedded object" placeholder) (equation "Equation" placeholder)
                  (content-control "Content control" read-only) (form-checkbox "Form check box" placeholder)
                  (form-field "Form field" read-only) (hidden "Hidden text" hidden) (unknown "Unsupported item" placeholder)
                  (imported "Imported content (altChunk)" not-shown) (header-footer "Headers and footers" read-only)
                  (layout "Page layout" not-shown) (revision "Changes Rackmac cannot accept or reject" read-only))])
    (define i (item (car expect)))
    (check-true (and i #t) (format "~a reported" (car expect)))
    (when i
      (check-equal? (content-item-label i) (cadr expect))
      (check-equal? (content-item-status i) (caddr expect)))))

(test-case "details tell a reader what the placeholder hides"
  (check-equal? (map cdr (content-item-examples (item 'text-box))) '("DRAFT Privileged and Confidential" "Old VML box"))
  (check-equal? (cdr (car (content-item-examples (item 'embedded)))) "Excel.Sheet.12")
  (check-equal? (cdr (car (content-item-examples (item 'unknown)))) "w:foo")
  (check-equal? (cdr (car (content-item-examples (item 'header-footer)))) "CONFIDENTIAL SETTLEMENT COMMUNICATION")
  (check-equal? (cdr (car (content-item-examples (item 'layout)))) "2 sections, 1 landscape")
  (check-regexp-match #rx"^Text box \\(2\\): shown as a placeholder; not editable here \\(DRAFT Privileged" (content-item-message (item 'text-box))))

(test-case "the banner lists what a reader does not see as text, not what is merely read-only"
  (define w (map content-item-what (report-warnings items)))
  (for ([k '(chart text-box embedded equation form-checkbox hidden unknown imported layout)]) (check-not-false (memq k w) (format "~a warned" k)))
  (for ([k '(image content-control form-field header-footer revision)]) (check-false (memq k w) (format "~a not warned" k))))

(test-case "in the projection each placeholder is one labelled character"
  (define p1 (first (projection-paragraphs (projection-blocks (docx-projection d)))))
  (define objs (for/list ([s (para-view-spans p1)] #:when (span-object s)) (list (car (span-object s)) (- (span-end s) (span-start s)) (span-kind s))))
  (check-equal? (map car objs) '(image chart text-box text-box embedded equation content-control form-checkbox unknown))
  (check-true (for/and ([o objs] #:unless (eq? (car o) 'content-control)) (and (= (cadr o) 1) (eq? (caddr o) 'object))))
  (check-true (string-contains? (para-view-text p1) "Client Name") "a content control's text shows"))

(test-case "every corpus document reports without error, and nothing in them is hidden"
  (for ([f (in-list (directory-list corpus-dir #:build? #t))] #:when (regexp-match? #rx"[.]docx$" (path->string f)))
    (check-equal? (report-warnings (docx-content-report (open-docx (path->string f)))) '() (path->string f))))
