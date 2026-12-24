#lang racket/base
;; Workbooks, made here part by part. No file of anybody's is read.
(require racket/list racket/string file/zip rackunit "../main.rkt" "../formula.rkt")

(define main "http://schemas.openxmlformats.org/spreadsheetml/2006/main")
(define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define (zip parts)
  (define out (open-output-bytes))
  (zip->output (for/list ([p (in-list parts)])
                 (define b (if (bytes? (cdr p)) (cdr p) (string->bytes/utf-8 (cdr p))))
                 (make-zip-entry 'file (car p) (open-input-bytes b) (bytes-length b) (hash) 6))
               out)
  (get-output-bytes out))
(define (relations . all)
  (format "<Relationships>~a</Relationships>"
          (string-append* (for/list ([r (in-list all)]) (format "<Relationship Id=\"~a\" Type=\"~a/~a\" Target=\"~a\"/>" (first r) office (second r) (third r))))))
;; sheets: lists of a name, a state and what is in the worksheet. more: what is said of the workbook beside them.
(define (workbook-of sheets #:styles [styles ""] #:texts [texts ""] #:about [about ""])
  (define ids (for/list ([i (in-range (length sheets))]) (format "s~a" i)))
  (zip (append
        (list (cons "_rels/.rels" (relations '("r" "officeDocument" "xl/workbook.xml")))
              (cons "xl/workbook.xml"
                    (format "<workbook xmlns=\"~a\" xmlns:r=\"~a\">~a<sheets>~a</sheets></workbook>" main office about
                            (string-append* (for/list ([s (in-list sheets)] [id (in-list ids)] [n (in-naturals 1)])
                                              (format "<sheet name=\"~a\" sheetId=\"~a\" state=\"~a\" r:id=\"~a\"/>" (first s) n (second s) id)))))
              (cons "xl/_rels/workbook.xml.rels"
                    (apply relations '("t" "sharedStrings" "sharedStrings.xml") '("y" "styles" "styles.xml")
                           (for/list ([id (in-list ids)]) (list id "worksheet" (format "worksheets/~a.xml" id)))))
              (cons "xl/sharedStrings.xml" (format "<sst xmlns=\"~a\">~a</sst>" main texts))
              (cons "xl/styles.xml" (format "<styleSheet xmlns=\"~a\">~a</styleSheet>" main styles)))
        (for/list ([s (in-list sheets)] [id (in-list ids)])
          (cons (format "xl/worksheets/~a.xml" id) (format "<worksheet xmlns=\"~a\">~a</worksheet>" main (third s)))))))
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

(test-case "cells and rows that do not say where they are"
  (define s (sheet-with "<sheetData><row><c><v>1</v></c><c><v>2</v></c></row><row><c><v>3</v></c></row></sheetData>"))
  (check-equal? (list (cell-text s 0 0) (cell-text s 0 1) (cell-text s 1 0)) '("1" "2" "3")))

(test-case "a formula that several cells share"
  (define s (sheet-with (string-append "<sheetData><row r=\"1\"><c r=\"B1\"><f t=\"shared\" ref=\"B1:B2\" si=\"0\">A1*$C$1</f><v>1</v></c></row>"
                                       "<row r=\"2\"><c r=\"B2\"><f t=\"shared\" si=\"0\"/><v>2</v></c></row></sheetData>")))
  (check-equal? (cell-content s 1 1) "=A2*$C$1")
  (check-equal? (formula->string (moved "SUM(A1:B2)&\"A1\"&LOG10(C3)" 1 1)) "SUM(B2:C3)&\"A1\"&LOG10(D4)"))

(test-case "looks"
  (define s (sheet-with #:styles (string-append "<fonts><font><sz val=\"11\"/></font><font><b/><sz val=\"22\"/><color rgb=\"FFFF0000\"/></font></fonts>"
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
  (check-equal? (look-size l) 2))

(test-case "hidden rows and columns are left out, and the rest keep their names"
  (define s (sheet-with (string-append "<cols><col min=\"2\" max=\"2\" width=\"9\" hidden=\"1\"/></cols><sheetData>"
                                       "<row r=\"1\"><c r=\"A1\"><v>1</v></c><c r=\"B1\"><v>2</v></c><c r=\"C1\"><v>3</v></c></row>"
                                       "<row r=\"2\" hidden=\"1\"><c r=\"A2\"><v>4</v></c></row><row r=\"3\"><c r=\"A3\"><v>5</v></c></row></sheetData>")))
  (check-equal? (list (cell-text s 0 1) (cell-text s 1 0)) '("3" "5"))
  (check-equal? (list (column-number s 1) (row-number s 1)) '(2 2)))

(test-case "merged cells, frozen rows and widths"
  (define s (sheet-with (string-append "<sheetViews><sheetView><pane ySplit=\"1\" state=\"frozen\"/></sheetView></sheetViews><cols><col min=\"1\" max=\"1\" width=\"20\"/></cols>"
                                       "<sheetData><row r=\"1\" ht=\"30\"><c r=\"A1\"><v>1</v></c></row><row r=\"2\"><c r=\"A2\"><v>2</v></c></row></sheetData>"
                                       "<mergeCells><mergeCell ref=\"A1:C1\"/><mergeCell ref=\"B1:B4\"/></mergeCells>")))
  (check-equal? (merges-in (sheet-merges s) 0 0 9 9) (list (merge 0 0 0 2)))      ; the second overlaps the first
  (check-equal? (sheet-frozen-rows s) 1)
  (check-equal? (hash-ref (sheet-widths s) 0) 160)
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
