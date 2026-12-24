#lang racket/base
;; What a table of contents may not do to a file: lose what is in its paragraphs besides it, or list other paragraphs than the field asks for.
(require rackunit racket/list "build.rkt" "../contents.rkt" "../footnotes.rkt" "../model.rkt" "../package.rkt")

(define (r words) (string-append "<w:r><w:t xml:space=\"preserve\">" words "</w:t></w:r>"))
(define (field code) (string-append "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText xml:space=\"preserve\"> " code " </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>"))
(define end "<w:r><w:fldChar w:fldCharType=\"end\"/></w:r>")
(define (made code #:ppr [ppr ""] #:more [more ""])
  (open-docx (package->bytes (make-package (doc-xml (string-append "<w:p><w:pPr>" ppr "</w:pPr>" (field code) (r "Old") more end "</w:p>"
                                                                   "<w:p><w:pPr><w:outlineLvl w:val=\"0\"/></w:pPr>" (r "New") "</w:p>"))))))
(define usual "TOC \\o \"1-3\" \\h \\z \\u")
(define (counts d) (let-values ([(_new changed left) (with-contents-updated d)]) (list changed left)))
(define (same? d) (let-values ([(new _changed _left) (with-contents-updated d)]) (equal? (docx-body new) (docx-body d))))

(test-case "one with nothing else in it is made anew and taken out"
  (define d (made usual))
  (check-equal? (counts d) '(1 0))
  (check-equal? (length (docx-body (without-contents d))) (sub1 (length (docx-body d)))))

(test-case "one that holds the end of a section, a bookmark or a tracked change is left alone"
  (for ([d (in-list (list (made usual #:ppr "<w:sectPr/>")
                          (made usual #:more "<w:bookmarkStart w:id=\"5\" w:name=\"mine\"/><w:bookmarkEnd w:id=\"5\"/>")
                          (made usual #:more (string-append "<w:ins w:id=\"6\" w:author=\"A\">" (r "x") "</w:ins>"))))])
    (check-equal? (counts d) '(0 1))
    (check-true (same? d))
    (check-exn #rx"only be taken out in Word" (lambda () (without-contents d)))))

(test-case "one that asks for other paragraphs is left alone"
  (for ([code (in-list '("TOC \\o \"1-3\" \\t \"Clause,1\"" "TOC \\b part \\o \"1-3\"" "TOC \\c \"Figure\"" "TOC"))])
    (check-equal? (counts (made code)) '(0 1))
    (check-true (same? (made code)))))

(test-case "a note with tracked changes is not changed"
  (define notes (string-append "<w:footnotes " wml-namespaces "><w:footnote w:id=\"1\"><w:p>" (r "Old ") "<w:del w:id=\"7\" w:author=\"A\"><w:r><w:delText>gone</w:delText></w:r></w:del></w:p></w:footnote></w:footnotes>"))
  (define d (open-docx (package->bytes (make-package (doc-xml (string-append "<w:p>" (r "A") "<w:r><w:footnoteReference w:id=\"1\"/></w:r></w:p>")) #:parts (list (cons "word/footnotes.xml" notes))))))
  (check-exn #rx"tracked changes" (lambda () (with-note-changed d 1 "New"))))
