#lang racket/base
;; The document model: what it interprets, what it keeps as islands, its text views, and how it
;; treats documents that bind WordprocessingML to another prefix.
(require racket/list racket/string rackunit
         "../package.rkt" "../xml.rkt" "../model.rkt" "build.rkt")

(define (open-body body) (open-docx (make-package (doc-xml body))))
(define (r text [rpr ""]) (format "<w:r>~a<w:t xml:space=\"preserve\">~a</w:t></w:r>" rpr text))
(define (dr text) (format "<w:r><w:delText xml:space=\"preserve\">~a</w:delText></w:r>" text))
(define (ins inner [who "A"]) (format "<w:ins w:id=\"9\" w:author=\"~a\" w:date=\"2026-10-01T00:00:00Z\">~a</w:ins>" who inner))
(define (del inner [who "A"]) (format "<w:del w:id=\"8\" w:author=\"~a\" w:date=\"2026-10-01T00:00:00Z\">~a</w:del>" who inner))
(define (p . inner) (string-append "<w:p>" (string-append* inner) "</w:p>"))

(test-case "paragraphs, runs, revisions, containers and islands"
  (define d (open-body (string-append
                        "<w:bookmarkStart w:id=\"0\" w:name=\"top\"/>"
                        (p "<w:pPr><w:jc w:val=\"both\"/></w:pPr>" (r "Hello ") (ins (r "big ")) (del (dr "small "))
                           "<w:hyperlink r:id=\"rId9\">" (r "world") "</w:hyperlink><w:commentRangeStart w:id=\"1\"/>")
                        "<w:sectPr/>")))
  (define body (docx-body d))
  (check-equal? (map (lambda (b) (cond [(para? b) 'para] [(x? b) (x-name b)])) body)
                '(w:bookmarkStart para w:sectPr))
  (define pa (second body))
  (check-equal? (x-name (para-ppr pa)) 'w:pPr)
  (check-equal? (map (lambda (i) (cond [(run? i) 'run] [(rev? i) (rev-kind i)] [(wrap? i) (wrap-name i)] [(x? i) (x-name i)]))
                     (para-kids pa))
                '(run ins del w:hyperlink w:commentRangeStart))
  (check-equal? (rev-author (second (para-kids pa))) "A")
  (check-equal? (para-text pa) "Hello big world")
  (check-equal? (para-text pa #:view 'original) "Hello small world")
  (check-equal? (para-text pa #:view 'all) "Hello big small world"))

(test-case "a deletion nested in someone else's insertion"
  (define pa (car (docx-body (open-body (p (r "a ") (ins (string-append (r "b ") (del (dr "c ") "B")) "A") (r "d"))))))
  (check-equal? (para-text pa) "a b d")
  (check-equal? (para-text pa #:view 'original) "a d"))

(test-case "run items: tabs, breaks, symbols, hyphens"
  (define pa (car (docx-body (open-body (p "<w:r><w:t>a</w:t><w:tab/><w:t>b</w:t><w:br/><w:t>c</w:t><w:br w:type=\"page\"/><w:noBreakHyphen/><w:sym w:font=\"Symbol\" w:char=\"F0A7\"/></w:r>")))))
  (check-equal? (para-text pa) (string-append "a\tb\nc\f" (string (integer->char #x2011)) "\u2663"))
  (define (sign font char) (para-text (car (docx-body (open-body (p (format "<w:r><w:sym w:font=\"~a\" w:char=\"~a\"/></w:r>" font char)))))))
  (check-equal? (list (sign "Wingdings 2" "F097") (sign "Wingdings" "F0E0") (sign "Wingdings" "00FC") (sign "Symbol" "F094") (sign "Other" "F041") (sign "Other" "20AC"))
                (list "\u2022" "\u2192" "\u2713" "\u25A1" "A" "\u20AC")))

(test-case "paragraph-mark revisions join paragraphs in the views that remove the mark"
  (define d (open-body (string-append
                        (p "<w:pPr><w:rPr><w:del w:id=\"3\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\"/></w:rPr></w:pPr>" (r "one"))
                        (p (r "two"))
                        (p "<w:pPr><w:rPr><w:ins w:id=\"4\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\"/></w:rPr></w:pPr>" (r "three"))
                        (p (r "four")))))
  (check-equal? (map para-mark-revision (docx-body d)) '(del #f ins #f))
  (check-equal? (document-text d) "onetwo\nthree\nfour\n")
  (check-equal? (document-text d #:view 'original) "one\ntwo\nthreefour\n"))

(test-case "tables: rows, cells, and their text"
  (define d (open-body (string-append
                        "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol/><w:gridCol/></w:tblGrid>"
                        "<w:tr><w:tc><w:tcPr/>" (p (r "A1")) "</w:tc><w:tc>" (p (r "B1")) "</w:tc></w:tr>"
                        "<w:tr><w:tc>" (p (r "A2")) "</w:tc><w:tc>" (p (r "B2")) (p (r "more")) "</w:tc></w:tr></w:tbl>"
                        (p (r "after")))))
  (define t (car (docx-body d)))
  (check-true (tbl? t))
  (check-equal? (length (filter row? (tbl-kids t))) 2)
  (check-equal? (document-text d) "A1\tB1\nA2\tB2\nmore\nafter\n")
  (check-equal? (map para-text (all-paragraphs (docx-body d))) '("A1" "B1" "A2" "B2" "more" "after")))

(test-case "w14:paraId is the stable ID when present; otherwise IDs are assigned in order"
  (define d (open-body (string-append "<w:p w14:paraId=\"1A2B3C4D\">" (r "x") "</w:p>" (p (r "y")) (p (r "z")))))
  (check-equal? (map para-id (docx-body d)) '("1A2B3C4D" "rd1" "rd2")))

(test-case "a repeated w14:paraId is not reused: IDs stay unique"
  (define d (open-body (string-append "<w:p w14:paraId=\"0000AAAA\">" (r "x") "</w:p>" "<w:p w14:paraId=\"0000AAAA\">" (r "y") "</w:p>")))
  (check-equal? (map para-id (docx-body d)) '("0000AAAA" "rd1")))

(test-case "an unedited document saves as it was read; an edited one changes only document.xml"
  (define pk (make-package (doc-xml (p (r "x")))))
  (define d (open-docx pk))
  (check-equal? (docx->package d) pk)
  (define edited (docx-with-body d (list (para "n" '() #f (list (run '() #f (list (x 'w:t '() '("new")))))))))
  (define p2 (docx->package edited))
  (check-equal? (package-names p2) (package-names pk))
  (check-equal? (package-ref p2 "_rels/.rels") (package-ref pk "_rels/.rels"))
  (check-equal? (document-text (open-docx p2)) "new\n"))

(test-case "another prefix, or the default namespace, is read as w:, and written so once it is changed"
  (define ns "xmlns:ns0=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"")
  (define src (doc-xml "<ns0:p><ns0:r><ns0:t ns0:x=\"1\">hi</ns0:t></ns0:r></ns0:p>" #:root-attrs ns #:prefix "ns0"))
  (define d (open-docx (make-package src)))
  (check-equal? (document-text d) "hi\n")
  (define (written d) (canonical (xdoc-root (bytes->xdoc (package-ref (docx->package d #:force? #t) "word/document.xml")))))
  (define (usual body) (canonical (xdoc-root (bytes->xdoc (string->bytes/utf-8 (doc-xml body #:root-attrs "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""))))))
  (check-equal? (written d) (usual "<w:p><w:r><w:t w:x=\"1\">hi</w:t></w:r></w:p>"))
  (check-equal? (package-ref (docx->package d) "word/document.xml") (string->bytes/utf-8 src))
  (define dflt (string-append "<?xml version=\"1.0\"?><document xmlns=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">"
                              "<body><p><r><t>plain</t></r></p></body></document>"))
  (define d2 (open-docx (make-package dflt)))
  (check-equal? (document-text d2) "plain\n")
  (check-equal? (written d2) (usual "<w:p><w:r><w:t>plain</w:t></w:r></w:p>")))

(test-case "Strict Office Open XML is refused with a plain message"
  (define strict (doc-xml (p (r "x")) #:root-attrs "xmlns:w=\"http://purl.oclc.org/ooxml/wordprocessingml/main\""))
  (check-exn #rx"Strict Office Open XML" (lambda () (open-docx (make-package strict)))))
