#lang racket/base
;; What an OpenDocument text says, through the .docx document that is made of it (as-word.rkt): its words, and what is said of them.
(require rackunit racket/list racket/string "build.rkt" "../as-word.rkt" "../package.rkt" (only-in "../../rackmac-docx/main.rkt" docx->text open-docx word-text-settings word-text-string))

(define (odt->text bytes) (let ([t (docx->text (open-docx (odt->word bytes)))]) (cons (word-text-string t) (word-text-settings t))))

(define (doc body #:automatic [automatic ""] #:common [common ""] #:more [more '()]) (odt->text (odf 'text body #:automatic automatic #:common common #:more more)))
;; The value of a property at a place, or #f; and all its ranges.
(define (at d place key) (for/first ([s (in-list (cdr d))] #:when (and (equal? (third s) key) (<= (first s) place) (< place (second s)))) (fourth s)))
(define (ranges d key) (for/list ([s (in-list (cdr d))] #:when (equal? (third s) key)) (list (first s) (second s) (fourth s))))
(define (p s) (format "<text:p>~a</text:p>" s))

(test-case "a file that LibreOffice wrote"
  (define d (odt->text (sample "report.odt")))
  (check-true (string-prefix? (car d) "Quarterly report\nPlain, bold, italic and accents: é ü ñ € “quotes” 日本語 Ωλ.\nNumbers\nFirst point\n"))
  (check-equal? (ranges d 'heading) '((0 16 1) (75 82 2)))
  (check-equal? (at d 25 'bold) #t)
  (check-equal? (list (at d 0 'word-size) (at d 0 'word-font) (at d 0 'word-color)) '(14 "Calibri" "#365f91"))
  (check-equal? (for/list ([r (in-list (ranges d 'word-number))]) (list (first r) (second r) (third (third r)))) '((94 95 "•") (107 108 "•") (116 117 "1.") (125 126 "2.")))
  (check-equal? (length (ranges d 'column-widths)) 1)
  (check-true (string-suffix? (car d) "\n\fSecond page.\n")))

(test-case "spaces, tabs, lines and links"
  (define d (doc (p "  a  \n b<text:s text:c=\"3\"/>c<text:tab/>d<text:line-break/>e <text:a xlink:href=\"https://example.com\">here</text:a> <text:a xlink:href=\"#Part|outline\">there</text:a>")))
  (check-equal? (car d) "a b   c\td\ne here there\n")
  (check-equal? (ranges d 'link) '((12 16 "https://example.com") (17 22 "#Part")))
  (check-equal? (at d 9 'word-break) 'line))

(test-case "styles over styles, in the letters and in the paragraph"
  (define d (doc #:common "<style:style style:name=\"Base\" style:family=\"paragraph\"><style:paragraph-properties fo:margin-left=\"72pt\" fo:text-align=\"center\"/><style:text-properties fo:font-size=\"20pt\" fo:font-weight=\"bold\"/></style:style>"
                 #:automatic "<style:style style:name=\"P1\" style:family=\"paragraph\" style:parent-style-name=\"Base\"/><style:style style:name=\"T1\" style:family=\"text\"><style:text-properties fo:font-size=\"50%\" fo:font-weight=\"normal\" style:text-position=\"super 58%\"/></style:style>"
                 "<text:p text:style-name=\"P1\">big<text:span text:style-name=\"T1\">small</text:span></text:p>"))
  (check-equal? (list (at d 0 'word-size) (at d 0 'bold) (at d 3 'word-size) (at d 3 'bold) (at d 3 'word-position)) '(20 #t 10 #f super))
  (check-equal? (list (at d 8 'align) (at d 8 'indent-start)) '(center 96)))

(define numbers
  (string-append "<text:list-style style:name=\"L\"><text:list-level-style-number text:level=\"1\" style:num-format=\"1\" style:num-suffix=\".\"/>"
                 "<text:list-level-style-number text:level=\"2\" style:num-format=\"a\" style:num-suffix=\")\" text:display-levels=\"2\"/></text:list-style>"))
(define (labels d) (append* (for/list ([r (in-list (ranges d 'word-number))]) (make-list (- (second r) (first r)) (third (third r))))))
(test-case "lists: levels, items with two paragraphs, and lists that go on"
  (define (item . s) (format "<text:list-item>~a</text:list-item>" (string-append* s)))
  (define d (doc #:automatic numbers
                 (string-append "<text:list xml:id=\"one\" text:style-name=\"L\">" (item (p "a") (p "more")) (item (p "b") "<text:list>" (item (p "c")) (item (p "d")) "</text:list>") "</text:list>"
                                (p "between")
                                "<text:list text:style-name=\"L\" text:continue-list=\"one\">" (item (p "e")) "</text:list>"
                                "<text:list text:style-name=\"L\">" (item (p "f")) "</text:list>")))
  (check-equal? (car d) "a\nmore\nb\nc\nd\nbetween\ne\nf\n")
  (check-equal? (labels d) '("1." "2." "2.a)" "2.b)" "3." "1.")))

(define (cell s [more ""]) (format "<table:table-cell~a>~a</table:table-cell>" more s))
(test-case "tables: every row has a cell for each column, also where one covers others"
  (define d (doc (string-append "<table:table><table:table-column table:number-columns-repeated=\"3\"/><table:table-row>"
                                (cell (p "wide") " table:number-columns-spanned=\"2\" table:number-rows-spanned=\"2\"") "<table:covered-table-cell/>" (cell (string-append (p "x") (p "y"))) "</table:table-row>"
                                "<table:table-row><table:covered-table-cell/><table:covered-table-cell/>" (cell (string-append "<table:table><table:table-row>" (cell (p "in")) "</table:table-row></table:table>")) "</table:table-row></table:table>" (p "after"))))
  (check-equal? (car d) "wide\n\nx\ny\n\n\n\nin\n\n\nafter\n")
  (define ends (for/list ([c (in-string (car d))] [i (in-naturals)] #:when (char=? c #\newline)) (at d i 'ends)))
  (check-equal? ends '(cell cell cell-paragraph cell row cell cell cell row table #f))
  (check-equal? (list (at d 4 'column-span) (at d 4 'row-span)) '(2 2)))

(test-case "a table that says its cells cover what is not there"
  (define d (doc (string-append "<table:table><table:table-row>" (cell (p "a") " table:number-columns-spanned=\"999\" table:number-rows-spanned=\"999\"") (cell (p "b")) "</table:table-row><table:table-row>" (cell (p "c")) "</table:table-row></table:table>")))
  (check-equal? (car d) "a\n\n\n\n\n\n\n")
  (check-equal? (list (at d 1 'column-span) (at d 1 'row-span)) '(2 2)))

(test-case "tracked changes, comments and notes"
  (define info "<office:change-info><dc:creator>Ann</dc:creator><dc:date>2026-01-02T03:04:05</dc:date></office:change-info>")
  (define d (doc (string-append "<text:tracked-changes><text:changed-region xml:id=\"i\"><text:insertion>" info "</text:insertion></text:changed-region><text:changed-region xml:id=\"d\"><text:deletion>" info (p "gone") "</text:deletion></text:changed-region></text:tracked-changes>"
                                (p "a<text:change-start text:change-id=\"i\"/>new<text:change-end text:change-id=\"i\"/>b<text:change text:change-id=\"d\"/>c")
                                (p "<office:annotation office:name=\"n\"><dc:creator>Bo</dc:creator><dc:date>2026-01-02</dc:date><text:p>Why?</text:p></office:annotation>said<office:annotation-end office:name=\"n\"/> and<text:note text:note-class=\"footnote\"><text:note-citation>1</text:note-citation><text:note-body><text:p>Below</text:p></text:note-body></text:note>"))))
  (check-equal? (car d) "anewbgonec\nsaid and\uFFFC\n")
  (check-equal? (ranges d 'inserted) '((1 4 ("Ann" "2026-01-02T03:04:05"))))
  (check-equal? (ranges d 'deleted) '((5 9 ("Ann" "2026-01-02T03:04:05"))))
  (check-equal? (for/list ([s (in-list (cdr d))] #:when (pair? (third s))) (list (first s) (second s) (fourth s))) '((11 15 ("Bo" "2026-01-02" "Why?" #f #f))))
  (check-equal? (ranges d 'word-object) '((19 20 (footnote "Footnote reference" ("1" "Below"))))))

(test-case "pictures, and text in boxes after the paragraph that they are in"
  (define png #"\211PNG\r\n\32\nnot all of one")
  (define d (doc #:more (list (cons "Pictures/a.png" png))
                 (p (string-append "x<draw:frame svg:width=\"72pt\" svg:height=\"36pt\"><draw:image xlink:href=\"Pictures/a.png\"/><svg:desc>A cat</svg:desc></draw:frame>"
                                   "<draw:frame><draw:text-box>" (p "boxed") "</draw:text-box></draw:frame>y"))))
  (check-equal? (car d) "x\uFFFCy\nboxed\n")
  (check-equal? (at d 1 'word-object) (list 'image "Picture" (list "word/media/image1.png" 96 48 "A cat" png)))
  (define svg #"<svg xmlns=\"http://www.w3.org/2000/svg\"/>")
  (define (with . names)
    (at (doc #:more (list (cons "Pictures/a.png" png) (cons "Pictures/d.svg" svg))
             (p (format "x<draw:frame svg:width=\"72pt\" svg:height=\"36pt\">~a</draw:frame>" (string-append* (map (lambda (n) (format "<draw:image xlink:href=\"Pictures/~a\"/>" n)) names)))))
        1 'word-object))
  (check-equal? (last (third (with "d.svg"))) svg)
  (check-equal? (last (third (with "d.svg" "a.png"))) png "what other programs keep beside a drawing is complete"))

(test-case "files made to do harm are refused or shown, and soon"
  (define (refused? body) (check-exn exn:fail:user? (lambda () (doc body))))
  (refused? (string-append* (make-list 30000 (p "<text:s text:c=\"999999999\"/>"))))
  (refused? (string-append (string-append* (make-list 600 "<text:section>")) (string-append* (make-list 600 "</text:section>"))))
  ;; what was deleted is there once, and shown wherever the file says
  (refused? (string-append "<text:tracked-changes><text:changed-region xml:id=\"d\"><text:deletion>" (p (make-string 100000 #\x)) "</text:deletion></text:changed-region></text:tracked-changes>"
                           (p (string-append* (make-list 1000 "<text:change text:change-id=\"d\"/>")))))
  (define again "<text:change text:change-id=\"d\"/>")
  (check-equal? (car (doc (string-append "<text:tracked-changes><text:changed-region xml:id=\"d\"><text:deletion>" (p (string-append "in" again)) "</text:deletion></text:changed-region></text:tracked-changes>" (p again)))) "in\n")
  (check-equal? (car (doc "<table:table><table:table-column table:number-columns-repeated=\"1000000000\"/></table:table>")) "\n")
  (check-equal? (car (doc "")) "\n")
  (check-equal? (car (odt->text (empty-odf-bytes 'text))) "\n"))

(test-case "a file that has other prefixes for the standard's namespaces (#1002)"
  (check-equal? (odt->text (in-other-prefixes 'text (sample "report.odt"))) (odt->text (sample "report.odt"))))

(test-case "the lines and margins of a table's cells"
  (define d
    (doc #:automatic (string-append "<style:style style:name=\"Boxed\" style:family=\"table-cell\"><style:table-cell-properties fo:border=\"0.75pt solid #000000\" fo:padding=\"0.05in\"/></style:style>"
                                    "<style:style style:name=\"Under\" style:family=\"table-cell\"><style:table-cell-properties fo:border=\"0.75pt solid #000000\" fo:border-bottom=\"3pt solid #ff0000\" fo:padding=\"0.05in\"/></style:style>")
         (string-append "<table:table>"
                        (string-append* (for/list ([style (in-list '("Under" "Boxed" "Boxed" "Boxed"))] [s (in-list '("a" "b" "c" "d"))])
                                          (format "<table:table-row><table:table-cell table:style-name=\"~a\">~a</table:table-cell></table:table-row>" style (p s))))
                        "</table:table>")))
  (check-equal? (map third (ranges d 'table-lines)) '((1 1)))
  (check-equal? (map third (ranges d 'cell-margins)) '((24/5 24/5 24/5 24/5)))
  (check-equal? (map third (ranges d 'cell-bottom)) '((4 "#ff0000"))))

(test-case "how high a row is, where words stand in a cell, where the table is, and lines that are double or dashed"
  (define (d place)
    (doc #:automatic (string-append "<style:style style:name=\"T\" style:family=\"table\"><style:table-properties " place "/></style:style>"
                                    "<style:style style:name=\"R\" style:family=\"table-row\"><style:table-row-properties style:min-row-height=\"0.5in\"/></style:style>"
                                    "<style:style style:name=\"C\" style:family=\"table-cell\"><style:table-cell-properties style:vertical-align=\"middle\" fo:border-top=\"2.25pt double #000000\" fo:border-bottom=\"0.75pt dashed #ff0000\"/></style:style>")
         (string-append "<table:table table:style-name=\"T\"><table:table-row table:style-name=\"R\"><table:table-cell table:style-name=\"C\">" (p "a") "</table:table-cell><table:table-cell>" (p "b") "</table:table-cell></table:table-row></table:table>")))
  (define one (d "table:align=\"left\" fo:margin-left=\"0.25in\""))
  (check-equal? (for/list ([key (in-list '(row-height vertical-align table-indent table-align cell-top cell-bottom))]) (map third (ranges one key)))
                '((48) (center) (24) () ((3 #f double)) ((1 "#ff0000" dashed))))
  (check-equal? (map third (ranges (d "table:align=\"center\"") 'table-align)) '(center)))

(test-case "a text whose author recommends to read it only says so"
  (define (asks bytes) (for/first ([s (in-list (cdr (odt->text bytes)))] #:when (eq? (third s) 'author-restriction)) (fourth s)))
  (define (with value) (odf 'text "<text:p>One</text:p>" #:settings (format "<office:settings><config:config-item-set config:name=\"ooo:configuration-settings\"><config:config-item config:name=\"LoadReadonly\" config:type=\"boolean\">~a</config:config-item></config:config-item-set></office:settings>" value)))
  (check-equal? (asks (with "true")) '("Its author recommends opening it read-only." #t))
  (check-false (asks (with "false"))))
