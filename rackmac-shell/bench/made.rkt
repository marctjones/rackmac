#lang racket/base
;; The files that the timings here open, made up and the same each time.
(require racket/list racket/string
         (only-in "../../rally/rally/draw.rkt" fill-rect! render-picture write-picture)
         (only-in "../../rackmac-docx/package.rkt" package->bytes) (only-in "../../rackmac-docx/tests/build.rkt" doc-xml make-package)
         (prefix-in deck: (only-in "../../rackmac-pptx/tests/build.rkt" box deck-file shape sheet))
         (only-in "../../rackmac-sheets/tests/build.rkt" workbook-of))
(provide long-document long-note large-sheet large-deck)

;; ---- a Word document of about 200 pages with a table of 500 rows ------------------------------------

(define (paragraph i)
  (define words (string-append* (for/list ([_ (in-range 2)]) " and each party agrees to keep what it learns of the other to itself, for as long as the work goes on")))
  (format "<w:p>~a<w:r><w:t xml:space=\"preserve\">~a. The </w:t></w:r><w:r><w:rPr><w:b/></w:rPr><w:t>Company</w:t></w:r><w:r><w:t xml:space=\"preserve\">~a.</w:t></w:r></w:p>"
          (if (zero? (modulo i 20)) "<w:pPr><w:pStyle w:val=\"Heading1\"/></w:pPr>" "") i words))
(define (cell words) (format "<w:tc><w:p><w:r><w:t>~a</w:t></w:r></w:p></w:tc>" words))
(define (table rows)
  (string-append "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol w:w=\"3000\"/><w:gridCol w:w=\"3000\"/><w:gridCol w:w=\"3000\"/></w:tblGrid>"
                 (string-append* (for/list ([i (in-range rows)]) (string-append "<w:tr>" (cell (format "Item ~a" i)) (cell "Paid in full") (cell (* 25 i)) "</w:tr>")))
                 "</w:tbl>"))
(define (paragraphs from to) (string-append* (map paragraph (range from to))))
(define (long-document) (package->bytes (make-package (doc-xml (string-append (paragraphs 0 1500) (table 500) (paragraphs 1500 1900) "<w:sectPr/>")))))

;; ---- the others -------------------------------------------------------------------------------------

;; A Markdown note of this many paragraphs, a heading before every tenth.
(define (long-note paragraphs)
  (string-append*
   (for/list ([i (in-range paragraphs)])
     (string-append (if (zero? (modulo i 10)) (format "## Part ~a\n\n" (quotient i 10)) "")
                    (format "~a. The **cat** sat on the [mat](mat.md) and the *cat* sat on the mat and the cat sat on the mat and the cat sat on the mat.\n\n" i)))))

;; A workbook of one sheet: words, a number, and a formula that doubles it, in each of these rows under the first.
(define (large-sheet rows)
  (define (words place s) (format "<c r=\"~a\" t=\"inlineStr\"><is><t>~a</t></is></c>" place s))
  (workbook-of
   #:styles (string-append "<fonts count=\"1\"><font><sz val=\"11\"/></font></fonts><fills count=\"2\"><fill><patternFill patternType=\"none\"/></fill><fill><patternFill patternType=\"gray125\"/></fill></fills>"
                           "<cellXfs count=\"1\"><xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\"/></cellXfs>")
   (list (list "Goods" "visible"
               (string-append "<sheetData><row r=\"1\">" (words "A1" "Name") (words "B1" "Count") (words "C1" "Double") "</row>"
                              (string-append* (for/list ([r (in-range 2 (+ rows 2))])
                                                (format "<row r=\"~a\">~a<c r=\"B~a\"><v>~a</v></c><c r=\"C~a\"><f>B~a*2</f><v>~a</v></c></row>" r (words (format "A~a" r) (format "Item ~a" r)) r r r r (* 2 r))))
                              "</sheetData>")))))

;; A deck: on each slide a title in its middle, five lines of words and a photograph's worth of picture.
(define (large-deck slides)
  (define picture (write-picture (render-picture 1600 1200 (lambda (g) (for* ([x 16] [y 12]) (fill-rect! g (if (even? (+ x y)) "#336699" "#ddeeff") (* 100 x) (* 100 y) 100 100))))))
  (define (paragraph s) (format "<a:p><a:r><a:rPr sz=\"1800\"/><a:t>~a</a:t></a:r></a:p>" s))
  (deck:deck-file
   (for/list ([i (in-range slides)])
     (deck:sheet "sld" (string-append
                        (deck:shape #:ph "type=\"title\"" #:look (deck:box 100 200 760 140) #:body (string-append "<a:bodyPr/>" (paragraph (format "Slide number ~a" (add1 i)))))
                        (deck:shape #:look (deck:box 60 350 400 170)
                                    #:body (string-append* "<a:bodyPr/>" (for/list ([n 5]) (paragraph (format "Line ~a of what slide ~a has to say" n i)))))
                        "<p:pic><p:nvPicPr><p:cNvPr id=\"5\" name=\"P\"/><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed=\"p\"/></p:blipFill><p:spPr>" (deck:box 600 360 200 150) "</p:spPr></p:pic>")))
   #:rels '(("p" "image" "../media/a.png")) #:more (list (cons "ppt/media/a.png" picture))))
