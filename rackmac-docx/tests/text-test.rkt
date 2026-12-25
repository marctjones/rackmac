#lang racket/base
;; A document as a text with properties (docs/WORD-PROCESSOR.md, section 3).
(require racket/list racket/string rackunit "../model.rkt" "../text.rkt" "build.rkt")

(define (read-body body #:parts [parts '()]) (docx->text (open-docx (make-package (doc-xml body) #:parts parts))))
(define (words t) (word-text-string t))
;; The value of a key at a place, or #f.
(define (at t place key)
  (for/first ([s (in-list (word-text-settings t))] #:when (and (equal? (third s) key) (<= (first s) place) (< place (second s)))) (fourth s)))
(define (place-of t s) (caar (regexp-match-positions (regexp-quote s) (words t))))
(define (said-of t s key) (at t (place-of t s) key))
(define (p . inside) (string-append "<w:p>" (string-append* inside) "</w:p>"))
(define (r s [properties ""]) (string-append "<w:r><w:rPr>" properties "</w:rPr><w:t xml:space=\"preserve\">" s "</w:t></w:r>"))
(define (cell-of s [properties ""]) (string-append "<w:tc><w:tcPr>" properties "</w:tcPr>" (p (r s)) "</w:tc>"))

(define (no-overlaps? t)
  (for/and ([(_ its) (in-hash (group-by-key (word-text-settings t)))])
    (for/and ([a (in-list its)] [b (in-list (cdr its))]) (<= (second a) (first b)))))
(define (group-by-key settings) (for/hash ([g (in-list (group-by third settings))]) (values (third (car g)) g)))

(test-case "every paragraph is a line, the last one too"
  (check-equal? (words (read-body (string-append (p (r "One")) (p) (p (r "Two"))))) "One\n\nTwo\n"))

(test-case "the formatting of characters"
  (define t (read-body (p (r "plain ") (r "bold" "<w:b/>") (r "red" "<w:color w:val=\"FF0000\"/><w:sz w:val=\"28\"/>"))))
  (check-false (said-of t "plain" 'bold))
  (check-true (said-of t "bold" 'bold))
  (check-equal? (said-of t "red" 'word-color) "#ff0000")
  (check-equal? (said-of t "red" 'word-size) 14))

(test-case "what is said of a paragraph is on its break"
  (define t (read-body (p "<w:pPr><w:jc w:val=\"center\"/><w:spacing w:after=\"150\"/></w:pPr>" (r "Title"))))
  (check-equal? (at t 5 'align) 'center)
  (check-equal? (at t 5 'space-after) 10)
  (check-false (at t 0 'align)))

(test-case "a line break inside a paragraph says so"
  (define t (read-body (p "<w:r><w:t>a</w:t><w:br/><w:t>b</w:t><w:br w:type=\"page\"/></w:r>")))
  (check-equal? (words t) "a\nb\f\n")
  (check-equal? (map (lambda (i) (at t i 'word-break)) '(1 3 4)) '(line page #f)))

(test-case "tracked changes keep both words, and who and when"
  (define t (read-body (p "<w:ins w:id=\"1\" w:author=\"A\" w:date=\"2026-01-01T00:00:00Z\">" (r "new") "</w:ins>"
                          "<w:del w:id=\"2\" w:author=\"B\"><w:r><w:delText>old</w:delText></w:r></w:del>")))
  (check-equal? (words t) "newold\n")
  (check-equal? (said-of t "new" 'inserted) '("A" "2026-01-01T00:00:00Z"))
  (check-equal? (said-of t "old" 'deleted) '("B" #f)))

(test-case "a table: every row has a cell for each column"
  (define t (read-body (string-append "<w:tbl><w:tblGrid><w:gridCol w:w=\"1500\"/><w:gridCol w:w=\"3000\"/></w:tblGrid>"
                                      "<w:tr>" (cell-of "wide" "<w:gridSpan w:val=\"2\"/>") "</w:tr>"
                                      "<w:tr>" (cell-of "a") (cell-of "b") "</w:tr></w:tbl>" (p))))
  (check-equal? (words t) "wide\n\n\na\nb\n\n\n\n")
  (check-equal? (for/list ([i (in-range 4 (string-length (words t)))] #:when (at t i 'ends)) (at t i 'ends))
                '(cell cell row cell cell row table))
  (check-equal? (at t 4 'column-span) 2)
  (check-equal? (for/first ([s (in-list (word-text-settings t))] #:when (eq? (third s) 'column-widths)) (fourth s)) '(100 200)))

(test-case "a link in a link leaves one range at a place"
  (define t (read-body (p "<w:hyperlink w:anchor=\"outer\">" (r "x")
                          "<w:r><w:fldChar w:fldCharType=\"begin\"/><w:instrText>HYPERLINK \"http://example.com\"</w:instrText><w:fldChar w:fldCharType=\"separate\"/></w:r>"
                          (r "inner") "<w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:hyperlink>")))
  (check-equal? (words t) "xinner\n")
  (check-equal? (said-of t "x" 'link) "#outer")
  (check-equal? (said-of t "inner" 'link) "http://example.com")
  (check-true (no-overlaps? t)))

(test-case "a form's check box says whether it is checked"
  (define (box inside) (format "<w:r><w:fldChar w:fldCharType=\"begin\"><w:ffData><w:checkBox>~a</w:checkBox></w:ffData></w:fldChar></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r>" inside))
  (define t (read-body (p (box "") (box "<w:default w:val=\"0\"/>") (box "<w:default w:val=\"1\"/>") (box "<w:default w:val=\"1\"/><w:checked w:val=\"0\"/>") (box "<w:checked/>"))))
  (check-equal? (for/list ([i 5]) (third (at t i 'word-object))) '(empty empty checked empty checked)))

(test-case "what a paragraph asks of pages is on all its breaks"
  (define t (read-body (string-append (p "<w:pPr><w:keepNext/><w:keepLines/><w:pageBreakBefore/></w:pPr>" "<w:r><w:t>a</w:t><w:br/><w:t>b</w:t></w:r>") (p "<w:pPr><w:keepNext w:val=\"0\"/></w:pPr>" (r "c")))))
  (check-equal? (for*/list ([i '(1 3 5)] [key '(keep-with-next keep-together word-page-before)]) (at t i key)) '(#t #t #t #t #t #t #f #f #f)))
