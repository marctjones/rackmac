#lang racket/base
;; OpenDocument spreadsheets as sheets.
(require (only-in "../../rackmac-sheets/tests/same-sheets.rkt" check-same-in-xlsx) rackunit racket/list racket/string "build.rkt" "../data-style.rkt" "../package.rkt" "../sheets.rkt" "../words.rkt" "../../rackmac-sheets/main.rkt" (only-in "../../rackmac-docx/office-file.rkt" office-part))

(define (book body #:automatic [automatic ""] #:settings [settings #f] #:more [more '()]) (read-odf-sheets (odf 'sheets body #:automatic automatic #:settings settings #:more more)))
(define (table name . rows) (format "<table:table table:name=\"~a\">~a</table:table>" name (string-append* rows)))
(define (row . cells) (format "<table:table-row>~a</table:table-row>" (string-append* cells)))
(define (words s) (format "<table:table-cell office:value-type=\"string\"><text:p>~a</text:p></table:table-cell>" s))
(define (number v [more ""]) (format "<table:table-cell office:value-type=\"float\" office:value=\"~a\"~a/>" v more))
(define (texts s) (for/list ([r (sheet-rows s)]) (for/list ([c (sheet-columns s)]) (cell-text s r c))))

(test-case "a file that LibreOffice wrote"
  (define all (read-odf-sheets (sample "budget.ods")))
  (check-equal? (map sheet-name all) '("Budget" "Second sheet") "the hidden one is left out")
  (define s (first all))
  (check-equal? (take (texts s) 2) '(("Item" "Q1" "Q2" "Total" "Due" "Share" "Paid") ("Item 1 é日" "100.50" "200" "300.5" "2026-01-15" "10.0%" "FALSE")))
  (check-equal? (cell-content s 1 3) "=B2+C2")
  (check-equal? (cell-value (cell-at s 11 3)) '|#DIV/0!|)
  (check-equal? (look-bold? (look-of s (cell-at s 0 0))) #t)
  (check-equal? (look-fill (look-of s (cell-at s 0 0))) "#ddee88")
  (check-equal? (length (merges-in (sheet-merges s) 0 0 100 100)) 1)
  (check-equal? (list (sheet-rows (second all)) (cell-text (second all) 1999 1)) '(2000 "text 2000"))
  (define c (placed-chart-chart (first (sheet-charts s))))
  (check-pred chart? c)
  (check-equal? (map series-name (group-series (first (chart-groups c)))) '("Q1" "Q2"))
  (check-equal? (vector-ref (series-values (first (group-series (first (chart-groups c))))) 7) 804)
  (check-equal? (series-fill (first (group-series (first (chart-groups c))))) "#4f81bd"))

(test-case "pictures on a sheet"
  (define (picture file more) (format "<draw:frame svg:width=\"1in\" svg:height=\"0.5in\">~a<draw:image xlink:href=\"~a\"/><draw:image xlink:href=\"Pictures/b.png\"/></draw:frame>" more file))
  (define png (bytes-append #"\211PNG" (make-bytes 40 7)))
  (define s (first (book (table "A" (row (words "One") (format "<table:table-cell>~a</table:table-cell>" (picture "Pictures/a.png" ""))) (row (format "<table:table-cell>~a~a</table:table-cell>" (picture "Pictures/none.png" "") (picture "Pictures/a.emf" ""))))
                         #:more (list (cons "Pictures/a.png" png) (cons "Pictures/b.png" png) (cons "Pictures/a.emf" #"\1\0\0\0")))))
  (define all (sheet-pictures s))
  (check-equal? (map placed-picture-row all) '(0 1 1))
  (check-equal? (list (placed-picture-picture (first all)) (placed-picture-column (first all)) (placed-picture-width (first all)) (placed-picture-height (first all))) (list png 1 96 48))
  (check-regexp-match #rx"missing" (placed-picture-picture (second all)))
  (check-regexp-match #rx"cannot show" (placed-picture-picture (third all)))
  (check-equal? (sheet-notes s) '()))

(test-case "what is cut off a picture"
  (define png (bytes-append #"\211PNG\r\n\32\n\0\0\0\rIHDR" (bytes 0 0 0 96) (bytes 0 0 0 192) #"\b\2\0\0\0"))       ; one inch by two, as far as its head says
  (define (crop clip)
    (define s
      (first (book (table "A" (row "<table:table-cell><draw:frame draw:style-name=\"g\" svg:width=\"1in\" svg:height=\"0.5in\"><draw:image xlink:href=\"Pictures/a.png\"/></draw:frame></table:table-cell>"))
                   #:automatic (format "<style:style style:name=\"g\" style:family=\"graphic\"><style:graphic-properties ~a/></style:style>" clip) #:more (list (cons "Pictures/a.png" png)))))
    (placed-picture-crop (first (sheet-pictures s))))
  (check-equal? (crop "fo:clip=\"rect(0.5in, 0in, 0in, 0.25in)\"") '(0.25 0.25 0.0 0.0))
  (check-equal? (crop "fo:clip=\"rect(0in 0.5in 1in 0in)\"") '(0.0 0.0 0.5 0.5))
  (for ([nothing '("" "fo:clip=\"auto\"" "fo:clip=\"rect(0cm, 0cm, 0cm, 0cm)\"" "fo:clip=\"rect(-1in, 0in, 0in, 0in)\"" "fo:clip=\"rect(1in, 0in, 1in, 0in)\"")]) (check-false (crop nothing) nothing)))

(test-case "what a cell says: spaces, lines, links, and no comment"
  (define s (first (book (table "A" (row (words "a<text:s text:c=\"3\"/>b<text:tab/>c</text:p><text:p>second <text:a xlink:href=\"http://x\">line</text:a>")
                                         "<table:table-cell office:value-type=\"string\"><office:annotation><dc:creator>Someone</dc:creator><text:p>not a cell</text:p></office:annotation><text:p>Tom &amp; Ann</text:p></table:table-cell>")))))
  (check-equal? (texts s) '(("a   b\tc\nsecond line" "Tom & Ann")))
  (check-equal? (sheet-notes s) '("Comments on cells are not shown.")))

(test-case "values: dates, times, truth, and one that nobody worked out"
  (define s (first (book (table "A" (row "<table:table-cell office:value-type=\"date\" office:date-value=\"2026-01-15T12:00:00\"/>" "<table:table-cell office:value-type=\"time\" office:time-value=\"PT36H\"/>"
                                         "<table:table-cell office:value-type=\"boolean\" office:boolean-value=\"true\"/>" "<table:table-cell table:formula=\"of:=1+1\"/>"
                                         "<table:table-cell office:value-type=\"date\" office:date-value=\"1492-10-12\"/>")))))
  (check-equal? (for/list ([c 5]) (cell-value (cell-at s 0 c))) '(46037.5 1.5 TRUE ? "1492-10-12"))
  (check-true (ormap (lambda (n) (regexp-match? #rx"formulas" n)) (sheet-notes s))))

(test-case "a formula with the date of today, and what hangs on it in other sheets and below hidden rows, is worked out as the file opens"
  (define (formula f value) (number value (format " table:formula=\"of:=~a\"" f)))
  (define hidden "<style:style style:name=\"h\" style:family=\"table\"><style:table-properties table:display=\"false\"/></style:style>")
  (define all
    (book #:automatic hidden
          (string-append (table "A" "<table:table-row table:visibility=\"collapse\">"
                                "<table:table-cell office:value-type=\"date\" office:date-value=\"2009-07-06\" table:formula=\"of:=TODAY()\"/></table:table-row>"
                                (row (formula "[.A1]-40000" 0) (formula "[$Hidden.A1]+1" 1) (formula "1+1" 3) (formula "TODAY()+NOSUCH(1)" 7)))
                         (regexp-replace #rx"<table:table " (table "Hidden" (row (formula "TODAY()" 40000))) "<table:table table:style-name=\"h\" "))))
  (define s (first all))
  (define day (- (cell-value (cell-at s 0 1)) 1))
  (check-equal? (length all) 1)
  (check-true (> day 46000))
  (check-equal? (for/list ([c 4]) (cell-value (cell-at s 0 c))) (list (- day 40000) (+ day 1) 3 7)))

(test-case "what is there many times: values are written out, and the empty rest is not"
  (define s (first (time (book (table "A" "<table:table-column table:number-columns-repeated=\"16384\"/>"
                                      (row (number 7 " table:number-columns-repeated=\"3\"") "<table:table-cell table:number-columns-repeated=\"16381\"/>")
                                      "<table:table-row table:number-rows-repeated=\"2\"><table:table-cell/>" (number 8) "</table:table-row>"
                                      "<table:table-row table:number-rows-repeated=\"1048572\"><table:table-cell table:number-columns-repeated=\"16384\"/></table:table-row>"
                                      (row (number 9)))))))
  (check-equal? (take (texts s) 3) '(("7" "7" "7") ("" "8" "") ("" "8" "")))
  (check-equal? (sheet-rows s) 1048576)
  (check-equal? (vector-length (sheet-lines s)) 4))

(test-case "a cell that is said to be there a million times is cut, and the person is told"
  (define s (first (read-odf-sheets #:most-cells 1000 (odf 'sheets (table "A" "<table:table-row table:number-rows-repeated=\"1048576\">" (number 1 " table:number-columns-repeated=\"16384\"") "</table:table-row>")))))
  (check-true (<= (vector-length (sheet-lines s)) 1))
  (check-true (regexp-match? #rx"too large to be shown whole" (first (sheet-notes s)))))

(test-case "looks: a style over another, its column's, borders and a money format"
  (define automatic
    (string-append "<number:currency-style style:name=\"P0\"><number:number number:decimal-places=\"2\" number:min-integer-digits=\"1\" number:grouping=\"true\"/><number:text> </number:text><number:currency-symbol>€</number:currency-symbol></number:currency-style>"
                   "<number:currency-style style:name=\"N1\"><style:text-properties fo:color=\"#ff0000\"/><number:text>-</number:text><number:number number:decimal-places=\"2\" number:min-integer-digits=\"1\" number:grouping=\"true\"/><number:text> </number:text><number:currency-symbol>€</number:currency-symbol><style:map style:condition=\"value()&gt;=0\" style:apply-style-name=\"P0\"/></number:currency-style>"
                   "<style:style style:name=\"base\" style:family=\"table-cell\"><style:text-properties fo:font-weight=\"bold\" fo:font-size=\"20pt\" fo:font-family=\"'Times New Roman'\"/><style:table-cell-properties fo:border=\"1pt solid #112233\"/></style:style>"
                   "<style:style style:name=\"money\" style:family=\"table-cell\" style:parent-style-name=\"base\" style:data-style-name=\"N1\"><style:table-cell-properties fo:border-left=\"none\" style:vertical-align=\"middle\" fo:wrap-option=\"wrap\"/><style:paragraph-properties fo:text-align=\"center\"/></style:style>"
                   "<style:style style:name=\"w\" style:family=\"table-column\"><style:table-column-properties style:column-width=\"100pt\"/></style:style>"))
  (define s (first (book #:automatic automatic (table "A" "<table:table-column table:style-name=\"w\" table:default-cell-style-name=\"money\"/>" (row (number 1234.5)) (row (number -3))))))
  (define-values (up up-color) (cell-shown s (cell-at s 0 0)))
  (define-values (down down-color) (cell-shown s (cell-at s 1 0)))
  (check-equal? (list up up-color down down-color) '("1,234.50 €" #f "-3.00 €" "#ff0000"))
  (define l (look-of s (cell-at s 0 0)))
  (check-equal? (list (look-bold? l) (look-size l) (look-align l) (look-vertical l) (look-wrap? l) (look-borders l))
                (list #t 2.0 'center 'center #t (for/list ([side '(right top bottom)]) (border side "#112233" 'thin))))
  (check-equal? (look-font l) '("Times New Roman" . 20.0))
  (check-equal? (hash-ref (sheet-widths s) 0) 142.0))

(test-case "hidden rows and columns, merged cells and rows that stay in view"
  (define s (first (book #:settings "<office:settings><config:config-item-set config:name=\"ooo:view-settings\"><config:config-item-map-indexed config:name=\"Views\"><config:config-item-map-entry><config:config-item-map-named config:name=\"Tables\"><config:config-item-map-entry config:name=\"A\"><config:config-item config:name=\"VerticalSplitMode\">2</config:config-item><config:config-item config:name=\"VerticalSplitPosition\">1</config:config-item><config:config-item config:name=\"ShowGrid\" config:type=\"boolean\">false</config:config-item></config:config-item-map-entry></config:config-item-map-named></config:config-item-map-entry></config:config-item-map-indexed></config:config-item-set></office:settings>"
                         (table "A" "<table:table-column/><table:table-column table:visibility=\"collapse\"/><table:table-column/>"
                                (row (words "a") (words "hidden") (words "c"))
                                "<table:table-row table:visibility=\"collapse\">" (words "hidden") "</table:table-row>"
                                (row "<table:table-cell table:number-columns-spanned=\"3\" table:number-rows-spanned=\"2\" office:value-type=\"string\"><text:p>wide</text:p></table:table-cell><table:covered-table-cell table:number-columns-repeated=\"2\"/>")
                                (row "<table:covered-table-cell table:number-columns-repeated=\"3\"/>")))))
  (check-equal? (texts s) '(("a" "c") ("wide" "") ("" "")))
  (check-equal? (row-number s 1) 2)
  (check-equal? (merges-in (sheet-merges s) 0 0 9 9) (list (merge 1 0 2 1)))
  (check-equal? (sheet-frozen-rows s) 1)
  (check-false (sheet-grid-lines? s)))

(test-case "formulas as Excel writes them"
  (for ([p '(("of:=SUM([.B2:.B4];1.5)" . "SUM(B2:B4,1.5)") ("of:=[$'Second sheet'.$A$1]*2" . "'Second sheet'!$A$1*2") ("of:=IF([.A1]=\"a;b\";[Other.C3];\"\")" . "IF(A1=\"a;b\",Other!C3,\"\")")
             ("=1" . "1") ("of:=[.A1" . "[.A1"))])
    (check-equal? (plain-formula (car p)) (cdr p))))

(test-case "files that cannot be opened, in words for the person"
  (define (refused? rx bytes) (check-exn (lambda (e) (and (exn:fail:user? e) (regexp-match? rx (exn-message e)))) (lambda () (read-odf-sheets bytes))))
  (refused? #rx"not an OpenDocument file" #"not at all")
  (refused? #rx"is an OpenDocument text file" (empty-odf-bytes 'text))
  (refused? #rx"password" (odf 'sheets "" #:more '(("META-INF/manifest.xml" . "<manifest:manifest><manifest:file-entry><manifest:encryption-data/></manifest:file-entry></manifest:manifest>"))))
  (refused? #rx"no sheets" (odf 'sheets ""))
  (refused? #rx"damaged" (odf-bytes 'sheets '(("content.xml" . "<office:automatic-styles><"))))
  (check-equal? (map sheet-name (read-odf-sheets (empty-odf-bytes 'sheets))) '("Sheet1")))

(test-case "styles in a circle, and one that nobody wrote"
  (define circle "<style:style style:name=\"a\" style:family=\"table-cell\" style:parent-style-name=\"b\"/><style:style style:name=\"b\" style:family=\"table-cell\" style:parent-style-name=\"a\"><style:text-properties fo:font-weight=\"bold\"/></style:style>")
  (define s (first (book #:automatic circle (table "A" (row (number 1 " table:style-name=\"a\"") (number 2 " table:style-name=\"none\""))))))
  (check-equal? (look-bold? (look-of s (cell-at s 0 0))) #t)
  (check-equal? (cell-text s 0 1) "2"))

(test-case "a copy as a .xlsx file has the same cells, formulas and looks"
  (check-equal? (check-same-in-xlsx (read-odf-sheets (sample "budget.ods"))) "1 chart is not in it. The file has a hidden sheet, which is not shown."))

(test-case "a file that has other prefixes for the standard's namespaces (#1002)"
  (define (read bytes) (format "~s" (read-odf-sheets bytes)))
  (check-equal? (read (in-other-prefixes 'sheets (sample "budget.ods"))) (read (sample "budget.ods"))))
