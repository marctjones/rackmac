#lang racket/base
;; Made-up documents, one of each format that Rackmac shows in a way of its own, for the tests that look at them in a real window.
(require racket/contract/base racket/file racket/string
         (only-in "../../../rackmac-docx/tests/build.rkt" docx-bytes wml-namespaces) (only-in "../../../rackmac-odf/tests/build.rkt" sample)
         (only-in "../../../rackmac-pdf/tests/sample.rkt" sample-pdf)
         (only-in "../../../rackmac-pptx/tests/build.rkt" deck-file shape sheet words)
         (only-in "../../../rackmac-sheets/tests/build.rkt" chart-parts chart-xml workbook-of))
(provide (contract-out [write-documents! (-> path-string? (listof path?))]))   ; into the folder, in the order they are to be shown

(define note
  #<<END
# Garden Open Day

We open the gate on **Saturday 12 June** at ten. Everybody is *welcome*, and entry is free.

## What is left to do

- [x] Ask the neighbours about parking
- [ ] Print 40 maps
- [ ] Borrow the long table

> Bring a hat. There is little shade before noon.

| Who   | Brings   | How many |
|-------|----------|---------:|
| Ann   | Lemonade |       12 |
| Bo    | Scones   |       30 |

Water the beds with `hose --slow`, and read [the plan](Plan.md) first.

END
  )

;; ---- a Word file ------------------------------------------------------------------------------------

(define (paragraph text #:style [style #f] #:list? [list? #f])
  (format "<w:p><w:pPr>~a~a</w:pPr>~a</w:p>" (if style (format "<w:pStyle w:val=\"~a\"/>" style) "")
          (if list? "<w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"1\"/></w:numPr>" "") text))
(define (run text [look ""]) (format "<w:r><w:rPr>~a</w:rPr><w:t xml:space=\"preserve\">~a</w:t></w:r>" look text))
(define (row . cells)
  (format "<w:tr>~a</w:tr>" (string-append* (for/list ([c (in-list cells)]) (format "<w:tc><w:tcPr><w:tcW w:w=\"3000\" w:type=\"dxa\"/></w:tcPr>~a</w:tc>" (paragraph (run c)))))))
(define styles
  (let ([style (lambda (id name look [paragraph ""])
                 (format "<w:style w:type=\"paragraph\" w:styleId=\"~a\"><w:name w:val=\"~a\"/><w:pPr>~a</w:pPr><w:rPr>~a</w:rPr></w:style>" id name paragraph look))])
    (string-append "<w:styles " wml-namespaces ">" (style "Normal" "Normal" "<w:sz w:val=\"22\"/>")
                   (style "Title" "Title" "<w:b/><w:sz w:val=\"48\"/>" "<w:spacing w:after=\"200\"/>")
                   (style "Heading1" "heading 1" "<w:b/><w:color w:val=\"1F4E79\"/><w:sz w:val=\"30\"/>" "<w:spacing w:before=\"240\" w:after=\"80\"/><w:outlineLvl w:val=\"0\"/>")
                   "</w:styles>")))
(define numbering
  (string-append "<w:numbering " wml-namespaces "><w:abstractNum w:abstractNumId=\"0\"><w:lvl w:ilvl=\"0\"><w:start w:val=\"1\"/><w:numFmt w:val=\"decimal\"/><w:lvlText w:val=\"%1.\"/>"
                 "<w:pPr><w:ind w:left=\"720\" w:hanging=\"360\"/></w:pPr></w:lvl></w:abstractNum><w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num></w:numbering>"))
(define letter
  (docx-bytes
   (string-append
    (paragraph (run "Room Hire Agreement") #:style "Title")
    (paragraph (string-append (run "This agreement is between ") (run "Willow Hall" "<w:b/>") (run " and ") (run "the Tuesday Choir" "<w:b/>") (run ", and begins on 1 March.")))
    (paragraph (run "What is agreed") #:style "Heading1")
    (paragraph (run "The choir has the large room each Tuesday from seven to nine.") #:list? #t)
    (paragraph (string-append (run "The rent is ") (run "45.00 an evening" "<w:i/>") (run ", paid at the end of each month.")) #:list? #t)
    (paragraph (run "Either side may end this with four weeks of notice.") #:list? #t)
    (paragraph (run "Dates") #:style "Heading1")
    "<w:tbl><w:tblPr><w:tblBorders><w:top w:val=\"single\" w:sz=\"4\"/><w:left w:val=\"single\" w:sz=\"4\"/><w:bottom w:val=\"single\" w:sz=\"4\"/><w:right w:val=\"single\" w:sz=\"4\"/>"
    "<w:insideH w:val=\"single\" w:sz=\"4\"/><w:insideV w:val=\"single\" w:sz=\"4\"/></w:tblBorders></w:tblPr><w:tblGrid><w:gridCol w:w=\"3000\"/><w:gridCol w:w=\"3000\"/></w:tblGrid>"
    (row "Month" "Evenings") (row "March" "5") (row "April" "4") "</w:tbl>"
    (paragraph (run "Signed for the hall and for the choir.")))
   #:parts (list (cons "word/styles.xml" styles) (cons "word/numbering.xml" numbering))))

;; In fonts of Office's, which these machines may lack: then free ones that come with Rackmac stand in (rackmac #330). The third has none anywhere.
(define in-fonts
  (docx-bytes
   (string-append*
    (for*/list ([name '("Calibri" "Cambria" "No Such Font")] [look '("" "<w:b/>")])
      (paragraph (run (format "~a: whereas the 12 parties agree, in Z\u00FCrich." name)
                      (format "<w:rFonts w:ascii=\"~a\" w:hAnsi=\"~a\"/>~a<w:sz w:val=\"32\"/>" name name look)))))))

;; ---- an Excel file ----------------------------------------------------------------------------------

(define months '(("January" 1200 940) ("February" 1350 1010) ("March" 1280 990) ("April" 1490 1075) ("May" 1620 1130)))
(define budget
  (let ([cells (lambda (n . values)
                 (format "<row r=\"~a\">~a</row>" n
                         (string-append* (for/list ([v (in-list values)] [column '("A" "B" "C")])
                                           (if (number? v)
                                               (format "<c r=\"~a~a\"><v>~a</v></c>" column n v)
                                               (format "<c r=\"~a~a\" t=\"inlineStr\"><is><t>~a</t></is></c>" column n v))))))]
        [series (lambda (i name color ref)
                  (format "<c:ser><c:idx val=\"~a\"/><c:tx><c:v>~a</c:v></c:tx><c:spPr><a:solidFill><a:srgbClr val=\"~a\"/></a:solidFill></c:spPr><c:cat><c:strLit>~a</c:strLit></c:cat><c:val><c:numLit>~a</c:numLit></c:val></c:ser>"
                          i name color
                          (string-append* (for/list ([m (in-list months)] [k (in-naturals)]) (format "<c:pt idx=\"~a\"><c:v>~a</c:v></c:pt>" k (car m))))
                          (string-append* (for/list ([m (in-list months)] [k (in-naturals)]) (format "<c:pt idx=\"~a\"><c:v>~a</c:v></c:pt>" k (list-ref m ref))))))])
    (workbook-of
     (list (list "Budget" "visible" (string-append "<sheetData>" (cells 1 "Month" "Income" "Costs")
                                                   (string-append* (for/list ([m (in-list months)] [n (in-naturals 2)]) (apply cells n m))) "</sheetData>"))
           (list "Notes" "visible" (string-append "<sheetData>" (cells 1 "The costs of May are a guess.") "</sheetData>")))
     #:more (chart-parts (chart-xml (string-append "<c:barChart><c:barDir val=\"col\"/>" (series 0 "Income" "2E75B6" 1) (series 1 "Costs" "ED7D31" 2) "</c:barChart></c:plotArea><c:legend><c:legendPos val=\"b\"/></c:legend><c:plotArea>"))))))

;; ---- a PowerPoint file ------------------------------------------------------------------------------

(define (slide title . points)
  (sheet "sld" (string-append (shape #:ph "type=\"title\"" #:body (words title))
                              (shape #:ph "type=\"body\" idx=\"1\""
                                     #:body (string-append "<a:bodyPr/>" (string-append* (for/list ([p (in-list points)]) (format "<a:p><a:r><a:t>~a</a:t></a:r></a:p>" p))))))))
(define deck
  (deck-file (list (slide "A New Path to the River" "Four hundred metres, open all year" "Built by twelve volunteers" "Ready by the end of June")
                   (slide "What It Costs" "Gravel: 1,900" "Two small bridges: 3,200" "Signs: 240")
                   (slide "How You Can Help" "Come on a Saturday" "Lend a wheelbarrow"))))

(define drawing
  #<<END
<svg xmlns="http://www.w3.org/2000/svg" width="640" height="360" viewBox="0 0 640 360">
  <rect x="40" y="140" width="150" height="80" rx="12" fill="#dbeafe" stroke="#1d4ed8" stroke-width="2"/>
  <text x="115" y="186" font-family="sans-serif" font-size="18" text-anchor="middle" fill="#1e3a8a">Order comes in</text>
  <polygon points="320,110 410,180 320,250 230,180" fill="#fef3c7" stroke="#b45309" stroke-width="2"/>
  <text x="320" y="186" font-family="sans-serif" font-size="18" text-anchor="middle" fill="#78350f">In stock?</text>
  <ellipse cx="530" cy="90" rx="80" ry="40" fill="#dcfce7" stroke="#15803d" stroke-width="2"/>
  <text x="530" y="96" font-family="sans-serif" font-size="18" text-anchor="middle" fill="#14532d">Send it</text>
  <ellipse cx="530" cy="270" rx="80" ry="40" fill="#fee2e2" stroke="#b91c1c" stroke-width="2"/>
  <text x="530" y="276" font-family="sans-serif" font-size="18" text-anchor="middle" fill="#7f1d1d">Order more</text>
  <path d="M190 180 H230 M385 160 L460 110 M385 200 L460 250" fill="none" stroke="#374151" stroke-width="2"/>
</svg>
END
  )

(define documents
  `(("Garden Open Day.md" . ,note) ("Agreement.docx" . ,letter) ("Fonts.docx" . ,in-fonts) ("Budget.xlsx" . ,budget) ("River path.pptx" . ,deck)
    ("Report.odt" . ,(sample "report.odt")) ("Orders.svg" . ,drawing) ("Leaflet.pdf" . ,(sample-pdf))))
(define (write-documents! folder)
  (make-directory* folder)
  (for/list ([d (in-list documents)])
    (define path (path->complete-path (build-path folder (car d))))
    (call-with-output-file path #:exists 'truncate (lambda (out) (write-bytes (if (string? (cdr d)) (string->bytes/utf-8 (cdr d)) (cdr d)) out)))
    path))
