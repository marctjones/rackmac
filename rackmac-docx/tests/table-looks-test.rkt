#lang racket/base
;; How a table looks: its lines, margins and fills by what the cell, the table and its style say, as the breaks of the text say it.
(require racket/list racket/string rackunit "../model.rkt" "../text.rkt" "build.rkt")

(define (read-table body #:styles [styles ""])
  (docx->text (open-docx (make-package (doc-xml (string-append body "<w:p/>"))
                                       #:parts (if (string=? styles "") '() (list (styles-part styles)))))))
(define (styles-part s) (cons "word/styles.xml" (format "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">~a</w:styles>" s)))
(define (table properties . rows) (string-append "<w:tbl><w:tblPr>" properties "</w:tblPr><w:tblGrid><w:gridCol w:w=\"1500\"/><w:gridCol w:w=\"1500\"/></w:tblGrid>" (string-append* rows) "</w:tbl>"))
(define (row . cells) (string-append "<w:tr>" (string-append* cells) "</w:tr>"))
(define (cell s [properties ""]) (string-append "<w:tc><w:tcPr>" properties "</w:tcPr><w:p><w:r><w:t>" s "</w:t></w:r></w:p></w:tc>"))
(define (line side [size 6] [color "auto"] [kind "single"]) (format "<w:~a w:val=\"~a\" w:sz=\"~a\" w:color=\"~a\"/>" side kind size color))
(define all-round (string-append* (map line '("top" "left" "bottom" "right" "insideH" "insideV"))))

(define (at t place key)
  (for/first ([s (in-list (word-text-settings t))] #:when (and (eq? (third s) key) (<= (first s) place) (< place (second s)))) (fourth s)))
;; Of the cell with these words, or of the first break that ends this
(define (of-cell t words key) (at t (sub1 (cdar (regexp-match-positions (string-append (regexp-quote words) "\n") (word-text-string t)))) key))
(define (of-break t what key) (let ([s (findf (lambda (s) (and (eq? (third s) 'ends) (eq? (fourth s) what))) (word-text-settings t))]) (at t (first s) key)))
(define (cell-lines t words) (for/list ([key (in-list '(cell-top cell-end cell-bottom cell-start))]) (of-cell t words key)))

(test-case "a table that says nothing has no lines, and Word's margins"
  (define t (read-table (table "" (row (cell "a") (cell "b")))))
  (check-equal? (of-break t 'table 'table-lines) '(none none))
  (check-equal? (of-break t 'table 'cell-margins) '(0 23/3 0 23/3))
  (check-equal? (cell-lines t "a") '(#f #f #f #f)))

(test-case "the lines and margins of a table, and of its style below them"
  (define t (read-table (table (string-append "<w:tblStyle w:val=\"Grid\"/><w:tblBorders>" (line "insideV" 12 "FF0000") "</w:tblBorders><w:tblCellMar><w:left w:w=\"30\" w:type=\"dxa\"/></w:tblCellMar>")
                               (row (cell "a") (cell "b")) (row (cell "c") (cell "d")) (row (cell "e") (cell "f")))
                        #:styles (string-append "<w:style w:type=\"table\" w:styleId=\"Base\"><w:tblPr><w:tblCellMar><w:top w:w=\"15\" w:type=\"dxa\"/><w:right w:w=\"150\" w:type=\"dxa\"/></w:tblCellMar></w:tblPr></w:style>"
                                                "<w:style w:type=\"table\" w:styleId=\"Grid\"><w:basedOn w:val=\"Base\"/><w:tblPr><w:tblBorders>" all-round "</w:tblBorders></w:tblPr></w:style>")))
  (check-equal? (of-break t 'table 'table-lines) '(1 1))
  (check-equal? (of-break t 'table 'cell-margins) '(1 10 0 2))
  (check-equal? (cell-lines t "a") '(#f (2 "#ff0000") #f #f))
  (check-equal? (cell-lines t "d") '(#f #f #f #f) "it is said by the first of the two cells"))

(test-case "what a cell says goes before its table, and the wider of two cells before the other"
  (define t (read-table (table (string-append "<w:tblBorders>" all-round "</w:tblBorders>")
                               (row (cell "a" (string-append "<w:tcBorders>" (line "bottom" 0 "auto" "nil") (line "right" 18) "</w:tcBorders>"))
                                    (cell "b" (string-append "<w:tcBorders>" (line "left" 6) (line "top" 6 "auto" "nil") "</w:tcBorders>")))
                               (row (cell "c") (cell "d")) (row (cell "e") (cell "f")))))
  (check-equal? (cell-lines t "a") '(#f 3 none #f))
  (check-equal? (cell-lines t "b") '(none #f #f 3))
  (check-equal? (cell-lines t "c") '(#f #f #f #f) "the line above it is of the cell there")
  (check-equal? (cell-lines t "f") '(#f #f #f #f)))

(test-case "nearly black is the view's own colour"
  (define t (read-table (table (string-append "<w:tblBorders>" (line "top" 6 "000000") (line "insideH" 6 "1F1F1F") "</w:tblBorders>") (row (cell "a")) (row (cell "b")))))
  (check-equal? (cell-lines t "a") '(1 #f 1 #f)))

(test-case "a merged cell and a row that is shorter"
  (define t (read-table (table (string-append "<w:tblBorders>" all-round "</w:tblBorders>")
                               (row (cell "wide" "<w:gridSpan w:val=\"2\"/><w:tcBorders><w:bottom w:val=\"nil\"/></w:tcBorders>"))
                               (row (cell "a") (cell "b" "<w:tcBorders><w:top w:val=\"single\" w:sz=\"24\"/></w:tcBorders>"))
                               (string-append "<w:tr><w:trPr><w:gridBefore w:val=\"1\"/></w:trPr>" (cell "short") "</w:tr>"))))
  (check-false (of-cell t "wide" 'cell-bottom) "not the same all along")
  (check-equal? (of-cell t "a" 'cell-top) 'none)
  (check-equal? (of-cell t "b" 'cell-top) 4)
  (define gap (findf (lambda (s) (eq? (third s) 'word-no-cell)) (word-text-settings t)))
  (check-equal? (at t (first gap) 'cell-start) 'none)
  (check-equal? (at t (first gap) 'cell-bottom) 'none)
  (check-false (at t (first gap) 'cell-end) "the line of the cell beside it"))

(define banded
  (string-append "<w:style w:type=\"table\" w:styleId=\"Bands\"><w:rPr><w:sz w:val=\"20\"/></w:rPr><w:tblPr><w:tblStyleRowBandSize w:val=\"1\"/><w:tblBorders>" (line "top") (line "bottom") "</w:tblBorders></w:tblPr>"
                 "<w:tblStylePr w:type=\"firstRow\"><w:rPr><w:b/><w:color w:val=\"FFFFFF\"/></w:rPr><w:tcPr><w:tcBorders>" (line "bottom" 12) (line "insideV" 6 "auto" "nil") "</w:tcBorders><w:shd w:val=\"clear\" w:fill=\"4472C4\"/></w:tcPr></w:tblStylePr>"
                 "<w:tblStylePr w:type=\"firstCol\"><w:rPr><w:b/></w:rPr></w:tblStylePr>"
                 "<w:tblStylePr w:type=\"band1Horz\"><w:tcPr><w:shd w:val=\"clear\" w:fill=\"D9E2F3\"/></w:tcPr></w:tblStylePr></w:style>"))
(define (bands look) (read-table (table (string-append "<w:tblStyle w:val=\"Bands\"/>" look) (row (cell "a") (cell "b")) (row (cell "c") (cell "d")) (row (cell "e") (cell "f" "<w:shd w:val=\"clear\" w:fill=\"FF0000\"/>")) (row (cell "g") (cell "h" "<w:shd w:val=\"clear\" w:fill=\"auto\"/>")))
                                 #:styles banded))
(define (of-words t words key) (at t (caar (regexp-match-positions (string-append words "\n") (word-text-string t))) key))
(test-case "the parts of a table that its style tells apart, as the table asks for them"
  (define t (bands "<w:tblLook w:val=\"04A0\" w:firstRow=\"1\" w:lastRow=\"0\" w:firstColumn=\"1\" w:lastColumn=\"0\" w:noHBand=\"0\" w:noVBand=\"1\"/>"))
  (check-equal? (map (lambda (s) (of-cell t s 'fill)) '("a" "b" "c" "e" "f" "g" "h")) '("#4472c4" "#4472c4" "#d9e2f3" #f "#ff0000" "#d9e2f3" #f))
  (check-equal? (map (lambda (s) (of-words t s 'bold)) '("a" "b" "c" "d")) '(#t #t #t #f))
  (check-equal? (map (lambda (s) (of-words t s 'word-color)) '("b" "d")) '("#ffffff" #f))
  (check-equal? (of-words t "b" 'word-size) 10)
  (check-equal? (of-cell t "a" 'cell-bottom) 2)
  (check-equal? (of-cell t "c" 'cell-top) #f))
(test-case "the same by the number that older files have, and without any"
  (define t (bands "<w:tblLook w:val=\"0200\"/>"))
  (check-equal? (map (lambda (s) (of-cell t s 'fill)) '("a" "c" "f")) '(#f #f "#ff0000"))
  (check-equal? (map (lambda (s) (of-cell (bands "") s 'fill)) '("a" "c" "e")) '("#d9e2f3" #f "#d9e2f3")))

(test-case "the rows that stand again on each page"
  (define t (read-table (table "" (string-append "<w:tr><w:trPr><w:tblHeader/></w:trPr>" (cell "a") "</w:tr>") (string-append "<w:tr><w:trPr><w:tblHeader w:val=\"0\"/></w:trPr>" (cell "b") "</w:tr>"))))
  (check-equal? (for/list ([s (in-list (word-text-settings t))] #:when (and (eq? (third s) 'ends) (eq? (fourth s) 'row))) (at t (first s) 'heading-row)) '(#t #f)))

(test-case "a table of one cell says the lines that its next row will have"
  (define t (read-table (table (string-append "<w:tblBorders>" (line "top" 12) (line "left" 12) (line "bottom" 12) (line "right" 12) (line "insideH" 6) "</w:tblBorders>") (row (cell "a" "<w:gridSpan w:val=\"2\"/>")))))
  (check-equal? (second (of-break t 'table 'table-lines)) 1))

(test-case "lines that are double, dashed or dotted"
  (define t (read-table (table (string-append "<w:tblBorders>" all-round "</w:tblBorders>")
                               (row (cell "a" (string-append "<w:tcBorders>" (line "top" 6 "auto" "double") (line "bottom" 12 "FF0000" "dashSmallGap") (line "right" 6 "auto" "dotted") "</w:tcBorders>")) (cell "b")) (row (cell "c") (cell "d")))))
  (check-equal? (cell-lines t "a") '((3 #f double) (1 #f dotted) (2 "#ff0000" dashed) #f)))

(test-case "how high rows are, and where words stand in a cell, as it or the style says"
  (define (high s) (string-append "<w:tr><w:trPr><w:trHeight " s "/></w:trPr>"))
  (define t
    (read-table (table "<w:tblStyle w:val=\"Low\"/><w:tblLook w:firstRow=\"1\"/>"
                       (string-append (high "w:val=\"600\"") (cell "a") (cell "b" "<w:vAlign w:val=\"center\"/>") "</w:tr>")
                       (string-append (high "w:val=\"300\" w:hRule=\"exact\"") (cell "c") (cell "d" "<w:tcMar><w:left w:w=\"300\" w:type=\"dxa\"/></w:tcMar>") "</w:tr>")
                       (row (cell "e") (cell "f")))
                #:styles "<w:style w:type=\"table\" w:styleId=\"Low\"><w:tblStylePr w:type=\"firstRow\"><w:tcPr><w:vAlign w:val=\"bottom\"/></w:tcPr></w:tblStylePr></w:style>"))
  (check-equal? (for/list ([s (in-list (word-text-settings t))] #:when (eq? (third s) 'row-height)) (fourth s)) '(40 (exactly 20)))
  (check-equal? (map (lambda (s) (of-cell t s 'vertical-align)) '("a" "b" "c")) '(bottom center #f))
  (check-equal? (of-break t 'table 'cell-margins) '(0 23/3 0 23/3))
  (check-equal? (map (lambda (s) (of-cell t s 'cell-margins)) '("c" "d")) '(#f (0 23/3 0 20))))

(test-case "where a table is: by its edge since Word 2013, and before that by its words"
  (define (place properties #:mode [mode #f])
    (define settings
      (if mode
          (list (cons "word/settings.xml" (format "<w:settings xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"><w:compat><w:compatSetting w:name=\"compatibilityMode\" w:val=\"~a\"/></w:compat></w:settings>" mode)))
          '()))
    (define t (docx->text (open-docx (make-package (doc-xml (string-append (table properties (row (cell "a") (cell "b"))) "<w:p/>")) #:parts settings))))
    (list (of-break t 'table 'table-indent) (of-break t 'table 'table-align)))
  (define in "<w:tblInd w:w=\"300\" w:type=\"dxa\"/>")
  (check-equal? (place "" #:mode 15) '(#f #f))
  (check-equal? (place in #:mode 15) '(20 #f))
  (check-equal? (place in #:mode 14) '(37/3 #f))
  (check-equal? (place "") '(-23/3 #f) "out by the margin of its cells (#1071)")
  (check-equal? (place "<w:jc w:val=\"center\"/>") '(#f center))
  (check-equal? (place "<w:jc w:val=\"right\"/>") '(#f end)))
