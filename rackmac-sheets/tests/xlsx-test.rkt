#lang racket/base
;; Workbooks, made here part by part. No file of anybody's is read.
(require racket/list racket/string rackunit "../main.rkt" "../formula.rkt" "build.rkt" (only-in "../sheet.rkt" pixels->width width->pixels) (only-in "../../rackmac-docx/office-file.rkt" office-part office-part-names open-office-file) "../../rackmac-docx/tests/other-prefixes.rkt")

(define (sheet-with content #:styles [styles ""] #:texts [texts ""] #:about [about ""] #:most-cells [most 1000])
  (first (read-sheets (open-workbook (workbook-of (list (list "One" "visible" content)) #:styles styles #:texts texts #:about about)) #:most-cells most)))

(test-case "values of every type"
  (define s (sheet-with #:texts "<si><t>Tea</t></si><si><r><t>two </t></r><r><t>parts</t></r><rPh><t>aloud</t></rPh></si>"
                        (string-append "<sheetData><row r=\"1\"><c r=\"A1\" t=\"s\"><v>0</v></c><c r=\"B1\" t=\"s\"><v>1</v></c><c r=\"C1\"><v>2.5</v></c>"
                                       "<c r=\"D1\" t=\"b\"><v>1</v></c><c r=\"E1\" t=\"e\"><v>#N/A</v></c><c r=\"F1\" t=\"inlineStr\"><is><t>in &amp; out</t></is></c></row>"
                                       "<row r=\"3\"><c r=\"B3\" t=\"str\"><f>A1&amp;\"!\"</f><v>Tea!</v></c></row></sheetData>")))
  (check-equal? (for/list ([c (in-range 6)]) (cell-text s 0 c)) '("Tea" "two parts" "2.5" "TRUE" "#N/A" "in & out"))
  (check-equal? (cell-text s 2 1) "Tea!")
  (check-equal? (cell-content s 2 1) "=A1&\"!\"")
  (check-equal? (list (sheet-rows s) (sheet-columns s)) '(3 6)))

(test-case "values written over several lines, and a number format of no letters"
  (define s (sheet-with #:texts "<si><t>Tea</t></si>"
                        #:styles "<numFmts><numFmt numFmtId=\"0\" formatCode=\"\"/></numFmts><fonts><font/></fonts><fills><fill/></fills><borders><border/></borders><cellXfs><xf numFmtId=\"0\"/></cellXfs>"
                        (string-append "<sheetData><row r=\"1\"><c r=\"A1\" t=\"s\"><v>\n 0\n</v></c><c r=\"B1\"><v>\n 2.5 </v></c><c r=\"C1\" t=\"b\"><v> 1 </v></c><c r=\"D1\"><v>\n</v></c>"
                                       "<c r=\"E1\" t=\"str\"><f>\" a\"</f><v> a</v></c></row></sheetData>")))
  (check-equal? (for/list ([c (in-range 5)]) (cell-text s 0 c)) '("Tea" "2.5" "TRUE" "" " a")))

(test-case "a workbook whose folders have a backslash and whose names and prefixes are its own"
  (define plain (workbook-of (list (list "One" "visible" "<sheetData><row><c><v>7</v></c></row></sheetData>"))))
  (define p (open-office-file plain #:not-one "" #:locked ""))
  (define (as-others-write name)
    (define b (office-part p name 100000))
    (cons (string-downcase (string-replace name "/" "\\"))
          (if (regexp-match? #rx"workbook.xml$" name) (regexp-replaces b '([#rx#"xmlns:r=" #"xmlns:q="] [#rx#"r:id=" #"q:id="])) b)))
  (define its (zip (map as-others-write (office-part-names p))))
  (define (seven bytes) (cell-text (first (read-sheets (open-workbook bytes))) 0 0))
  (check-equal? (seven its) "7")
  (define changed (workbook-bytes (workbook-changed (open-workbook its) "One" '(cells ((1 0 "8"))))))
  (define now (first (read-sheets (open-workbook changed))))
  (check-equal? (list (cell-text now 0 0) (cell-text now 1 0)) '("7" "8"))
  (define names (office-part-names (open-office-file changed #:not-one "" #:locked "")))
  (check-equal? (sort names string<?) (sort (map string-downcase (office-part-names p)) string<?) "each part once, and with a / between its folders"))

(test-case "cells and rows that do not say where they are"
  (define s (sheet-with "<sheetData><row><c><v>1</v></c><c><v>2</v></c></row><row><c><v>3</v></c></row></sheetData>"))
  (check-equal? (list (cell-text s 0 0) (cell-text s 0 1) (cell-text s 1 0)) '("1" "2" "3")))

(test-case "a formula that several cells share"
  (define s (sheet-with (string-append "<sheetData><row r=\"1\"><c r=\"B1\"><f t=\"shared\" ref=\"B1:B2\" si=\"0\">A1*$C$1</f><v>1</v></c></row>"
                                       "<row r=\"2\"><c r=\"B2\"><f t=\"shared\" si=\"0\"/><v>2</v></c></row></sheetData>")))
  (check-equal? (cell-content s 1 1) "=A2*$C$1")
  (check-equal? (formula->string (moved "SUM(A1:B2)&\"A1\"&LOG10(C3)" 1 1)) "SUM(B2:C3)&\"A1\"&LOG10(D4)"))

(test-case "a formula with the date of today, and what hangs on it, is worked out as the file opens; the rest stays as the file has it"
  (define s (sheet-with (string-append "<sheetData><row r=\"1\"><c r=\"A1\"><f>TODAY()</f><v>40000</v></c><c r=\"B1\"><f>A1-40000</f><v>0</v></c><c r=\"C1\"><f>TODAY()+NOSUCH(1)</f><v>7</v></c>"
                                       "<c r=\"D1\"><f>1+1</f><v>3</v></c><c r=\"E1\"><f>INT(NOW())-today()</f><v>9</v></c></row></sheetData>")))
  (define days (cell-value (cell-at s 0 0)))
  (check-true (> days 46000))
  (check-equal? (for/list ([c (in-range 1 5)]) (cell-value (cell-at s 0 c))) (list (- days 40000) 7 3 0)))

(test-case "looks"
  (define s (sheet-with #:styles (string-append "<fonts><font><sz val=\"11\"/></font><font><b/><sz val=\"22\"/><color rgb=\"FFFF0000\"/><name val=\"Cambria\"/></font></fonts>"
                                                "<fills><fill/><fill/><fill><patternFill patternType=\"solid\"><fgColor rgb=\"FF00FF00\"/></patternFill></fill></fills>"
                                                "<borders><border/></borders>"
                                                "<cellXfs><xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\"/><xf numFmtId=\"4\" fontId=\"1\" fillId=\"2\" applyAlignment=\"1\">"
                                                "<alignment horizontal=\"center\" wrapText=\"1\"/></xf></cellXfs>")
                        "<sheetData><row r=\"1\"><c r=\"A1\" s=\"1\"><v>1200</v></c></row></sheetData>"))
  (define l (look-of s (cell-at s 0 0)))
  (check-equal? (cell-text s 0 0) "1,200.00")
  (check-true (look-bold? l))
  (check-true (look-wrap? l))
  (check-equal? (list (string-downcase (look-color l)) (string-downcase (look-fill l)) (look-align l)) '("#ff0000" "#00ff00" center))
  (check-equal? (look-size l) 2)
  (check-equal? (look-font l) '("Cambria" . 22))
  (check-false (look-font (look-at s 3 3 #f)) "the file does not name it"))

(test-case "borders: their kind and colour, and round merged cells those of the last ones"
  (define s (sheet-with #:styles (string-append "<fonts><font/></fonts><fills><fill/></fills><borders><border/>"
                                                "<border><left style=\"thin\"><color indexed=\"64\"/></left><right/><top style=\"none\"/><bottom style=\"double\"><color rgb=\"FFFF0000\"/></bottom></border>"
                                                "<border><right style=\"mediumDashed\"/><top style=\"no such\"/></border></borders>"
                                                "<cellXfs><xf/><xf borderId=\"1\"/><xf borderId=\"2\"/></cellXfs>")
                        "<sheetData><row r=\"1\"><c r=\"A1\" s=\"1\"><v>1</v></c><c r=\"B1\" s=\"2\"/></row><row r=\"3\"><c r=\"A3\" s=\"1\"/><c r=\"B3\" s=\"2\"/></row></sheetData><mergeCells><mergeCell ref=\"A3:B3\"/></mergeCells>"))
  (define (at r c) (borders-at s r c (look-at s r c (cell-at s r c))))
  (check-equal? (at 0 0) (list (border 'left #f 'thin) (border 'bottom "#ff0000" 'double)))
  (check-equal? (at 0 1) (list (border 'right #f 'mediumDashed)))
  (check-equal? (at 2 0) (list (border 'left #f 'thin) (border 'right #f 'mediumDashed) (border 'bottom "#ff0000" 'double)))
  (define-values (again _words) (new-workbook (list s)))
  (define back (first (read-sheets (open-workbook again))))
  (check-equal? (look-borders (look-of back (cell-at back 0 0))) (at 0 0)))

(test-case "a theme's colour made lighter or darker keeps its hue"
  (define (fill-with color)
    (define s (sheet-with #:styles (string-append "<fonts><font/></fonts><fills><fill/><fill/><fill><patternFill patternType=\"solid\"><fgColor " color "/></patternFill></fill></fills>"
                                                  "<borders><border/></borders><cellXfs><xf numFmtId=\"0\" fontId=\"0\" fillId=\"2\"/></cellXfs>")
                          "<sheetData><row r=\"1\"><c r=\"A1\" s=\"0\"><v>1</v></c></row></sheetData>"))
    (look-fill (look-of s (cell-at s 0 0))))
  ;; what Excel shows for the 2007 theme's tan, 50% darker, and its dark blue, 40% lighter, is 948A54 and 538DD5
  (define (near? a b) (for/and ([i '(1 3 5)]) (<= (abs (- (string->number (substring a i (+ i 2)) 16) (string->number (substring b i (+ i 2)) 16))) 2)))
  (check-true (near? (fill-with "rgb=\"FFEEECE1\" tint=\"-0.499984740745262\"") "#948a54"))
  (check-true (near? (fill-with "rgb=\"FF1F497D\" tint=\"0.39997558519241921\"") "#538dd5"))
  (check-equal? (fill-with "rgb=\"FFFFFFFF\" tint=\"-0.25\"") "#bfbfbf")
  (check-equal? (fill-with "rgb=\"FF000000\" tint=\"0.5\"") "#808080"))

(test-case "hidden rows and columns are left out, and the rest keep their names"
  (define s (sheet-with (string-append "<cols><col min=\"2\" max=\"2\" width=\"9\" hidden=\"1\"/></cols><sheetData>"
                                       "<row r=\"1\"><c r=\"A1\"><v>1</v></c><c r=\"B1\"><v>2</v></c><c r=\"C1\"><v>3</v></c></row>"
                                       "<row r=\"2\" hidden=\"1\"><c r=\"A2\"><v>4</v></c></row><row r=\"3\"><c r=\"A3\"><v>5</v></c></row></sheetData>")))
  (check-equal? (list (cell-text s 0 1) (cell-text s 1 0)) '("3" "5"))
  (check-equal? (list (column-number s 1) (row-number s 1)) '(2 2)))

(test-case "merged cells where the rows below the last are hidden, as a whole and one by one"
  (define s (sheet-with (string-append "<sheetFormatPr defaultRowHeight=\"15\" zeroHeight=\"1\"/><cols><col min=\"4\" max=\"16384\" width=\"9\" hidden=\"1\"/></cols>"
                                       "<sheetData><row r=\"1\"><c r=\"A1\"><v>1</v></c></row><row r=\"3\"><c r=\"B3\"><v>2</v></c></row>"
                                       (apply string-append (for/list ([r (in-range 4 9)]) (format "<row r=\"~a\" hidden=\"1\"/>" r))) "</sheetData>"
                                       "<mergeCells><mergeCell ref=\"B3:C3\"/></mergeCells>")))
  (check-equal? (merges-in (sheet-merges s) 0 0 9 9) (list (merge 2 1 2 2)))
  (check-equal? (list (sheet-most-rows s) (sheet-most-columns s)) '(3 3)))

(test-case "a column's width in pixels, and back"
  (check-equal? (map width->pixels '(0.02 0.5 1 6 20)) '(4 8 16 56 168))
  (for ([w (in-list '(0.5 1 2.25 6.125 20 60.5))]) (check-= (pixels->width (width->pixels w)) w 1/16)))

(test-case "merged cells, frozen rows and widths"
  (define s (sheet-with (string-append "<sheetViews><sheetView><pane ySplit=\"1\" state=\"frozen\"/></sheetView></sheetViews><cols><col min=\"1\" max=\"1\" width=\"20\"/></cols>"
                                       "<sheetData><row r=\"1\" ht=\"30\"><c r=\"A1\"><v>1</v></c></row><row r=\"2\"><c r=\"A2\"><v>2</v></c></row></sheetData>"
                                       "<mergeCells><mergeCell ref=\"A1:C1\"/><mergeCell ref=\"B1:B4\"/></mergeCells>")))
  (check-equal? (merges-in (sheet-merges s) 0 0 9 9) (list (merge 0 0 0 2)))      ; the second overlaps the first
  (check-equal? (sheet-frozen-rows s) 1)
  (check-equal? (hash-ref (sheet-widths s) 0) 168)
  (check-true (sheet-grid-lines? s))
  (define bare (sheet-with "<sheetViews><sheetView showGridLines=\"0\" workbookViewId=\"0\"/></sheetViews><sheetData/>"))
  (check-false (sheet-grid-lines? bare))
  (define-values (again _words) (new-workbook (list bare)))
  (check-false (sheet-grid-lines? (first (read-sheets (open-workbook again)))) "a new workbook hides them too")
  (check-true (hash-has-key? (sheet-heights s) 0)))

(test-case "sheets in the workbook's order, without the hidden ones"
  (define empty-one "<sheetData/>")
  (define w (open-workbook (workbook-of `(("B" "visible" ,empty-one) ("Secret" "hidden" ,empty-one) ("A" "visible" ,empty-one)))))
  (check-equal? (workbook-names w) '("B" "A"))
  (check-equal? (map sheet-name (read-sheets w)) '("B" "A")))

(test-case "limits"
  (define rows (string-append* (for/list ([r (in-range 1 11)]) (format "<row r=\"~a\"><c r=\"A~a\"><v>1</v></c></row>" r r))))
  (define s (sheet-with #:most-cells 4 (format "<dimension ref=\"A1:XFD1048576\"/><sheetData>~a</sheetData>" rows)))
  (check-equal? (sheet-rows s) 4)
  (check-regexp-match #rx"too large" (first (sheet-notes s)))
  (check-equal? (sheet-rows (sheet-with "<sheetData><row r=\"9999999\"><c r=\"A9999999\"><v>1</v></c></row></sheetData>")) 0))

(test-case "files that are refused"
  (check-exn exn:fail:user? (lambda () (open-workbook #"not a zip")))
  (check-exn #rx"password" (lambda () (open-workbook #"\320\317\21\340\241\261\32\341 and more")))
  (check-exn exn:fail:user? (lambda () (open-workbook (zip '(("a.txt" . "nothing"))))))
  (check-exn #rx"same name" (lambda () (open-workbook (zip '(("xl/workbook.xml" . "<workbook/>") ("XL/Workbook.xml" . "<workbook/>")))))))

(test-case "an empty workbook"
  (check-equal? (workbook-names (open-workbook (empty-workbook-bytes))) '("Sheet1")))

(test-case "a workbook with other prefixes, or of the standard's Strict edition, shows the same and can be changed (#1002)"
  (define plain (workbook-of (list (list "One" "visible" "<sheetData><row r=\"1\"><c r=\"A1\" t=\"s\"><v>0</v></c><c r=\"B1\"><f>1+1</f><v>2</v></c></row></sheetData>") (list "Two" "visible" "<sheetData/>"))
                             #:texts "<si><t>Tea</t></si>"))
  (define (rewritten how)
    (define p (open-office-file plain #:not-one "" #:locked ""))
    (zip (for/list ([n (in-list (office-part-names p))]) (cons n (if (regexp-match? #rx"^xl/.*[.](xml|rels)$" n) (how (office-part p n 100000)) (office-part p n 100000))))))
  (define (what bytes) (for/list ([s (in-list (read-sheets (open-workbook bytes)))]) (list (sheet-name s) (cell-text s 0 0) (cell-text s 0 1))))
  (check-equal? (what plain) '(("One" "Tea" "2") ("Two" "" "")))
  (for ([how (in-list (list with-other-prefixes strict))])
    (define its (rewritten how))
    (check-false (equal? its plain))
    (check-equal? (what its) (what plain))
    (check-equal? (what (workbook-bytes (workbook-changed (open-workbook its) "Two" '(cells ((0 0 "8")))))) '(("One" "Tea" "2") ("Two" "8" "")))))
(test-case "a line that ends as in Windows has one line break"
  (define s (sheet-with #:texts "<si><t>Tea\r\nfor two</t></si>" "<row r=\"1\"><c r=\"A1\" t=\"s\"><v>0</v></c></row>"))
  (check-equal? (cell-value (cell-at s 0 0)) "Tea\nfor two"))

(test-case "a formula whose value is written as an empty one is worked out, as openpyxl writes them (#1076)"
  (define s (sheet-with (string-append "<sheetData><row r=\"2\"><c r=\"A2\" t=\"n\"><v>2</v></c><c r=\"B2\" t=\"n\"><v>2.5</v></c><c r=\"C2\"><f>A2*B2</f><v></v></c><c r=\"D2\"><f>C2+1</f><v/></c>"
                                       "<c r=\"E2\" t=\"str\"><f>IF(A2=2,\"\",\"no\")</f><v></v></c><c r=\"F2\"><f>NOSUCH(1)</f><v></v></c></row></sheetData>")))
  (define (value column) (let ([c (cell-at s 1 column)]) (and c (cell-value c))))
  (check-equal? (value 2) 5)
  (check-equal? (value 3) 6)
  (check-false (value 4) "a text that is empty stays so")
  (check-eq? (value 5) '?))
