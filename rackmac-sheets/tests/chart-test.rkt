#lang racket/base
;; Charts in workbooks, and the arithmetic of their axes. The charts are written here as the standard says, not by Excel.
(require racket/list racket/string rackunit "../main.rkt" "../chart-scale.rkt" "build.rkt")

(define (cache kind . all)
  (string-append* (for/list ([v (in-list all)] [i (in-naturals)] #:when v) (format "<c:pt idx=\"~a\"><c:v>~a</c:v></c:pt>" i v))))
(define (words . all) (format "<c:strRef><c:f>x</c:f><c:strCache><c:ptCount val=\"9999999\"/>~a</c:strCache></c:strRef>" (apply cache 'str all)))
(define (numbers #:format [format-code "General"] . all)
  (format "<c:numRef><c:f>x</c:f><c:numCache><c:formatCode>~a</c:formatCode>~a</c:numCache></c:numRef>" format-code (apply cache 'num all)))
(define (ser i name cat val [more ""]) (format "<c:ser><c:idx val=\"~a\"/><c:order val=\"~a\"/><c:tx>~a</c:tx>~a<c:cat>~a</c:cat><c:val>~a</c:val></c:ser>" i i (words name) more cat val))
(define axes
  (string-append "<c:catAx><c:axId val=\"1\"/><c:scaling><c:orientation val=\"minMax\"/></c:scaling><c:delete val=\"0\"/><c:axPos val=\"b\"/></c:catAx>"
                 "<c:valAx><c:axId val=\"2\"/><c:scaling><c:max val=\"50\"/><c:min val=\"0\"/></c:scaling><c:delete val=\"0\"/><c:axPos val=\"l\"/><c:majorGridlines/>"
                 "<c:title><c:tx><c:rich><a:p><a:r><a:t>Thousands</a:t></a:r></a:p></c:rich></c:tx></c:title><c:numFmt formatCode=\"0.0\" sourceLinked=\"0\"/><c:majorUnit val=\"10\"/></c:valAx>"))
(define ids "<c:axId val=\"1\"/><c:axId val=\"2\"/>")
(define quarters (words "Q1" "Q2" "Q3"))
(define (red spPr) (format "<c:spPr>~a</c:spPr>" spPr))
(define solid "<a:solidFill><a:srgbClr val=\"FF0000\"/></a:solidFill>")

(define cells "<sheetData><row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>North</t></is></c><c r=\"B1\"><v>7</v></c></row><row r=\"2\"><c r=\"A2\" t=\"inlineStr\"><is><t>South</t></is></c><c r=\"B2\"><v>9</v></c></row></sheetData>")
(define (sheet-of . charts) (first (read-sheets (open-workbook (workbook-of (list (list "My data" "visible" cells)) #:more (apply chart-parts charts))))))
(define (chart-of xml) (placed-chart-chart (first (sheet-charts (sheet-of xml)))))
(define (only c) (first (group-series (first (chart-groups c)))))

(test-case "columns: names, values, axes, colours and place"
  (define s
    (sheet-of (chart-xml #:more "<c:title><c:tx><c:rich><a:p><a:r><a:t>Sales</a:t></a:r><a:r><a:t> 2026</a:t></a:r></a:p></c:rich></c:tx></c:title>"
                         (format "<c:barChart><c:barDir val=\"col\"/><c:grouping val=\"clustered\"/>~a~a<c:gapWidth val=\"50\"/>~a</c:barChart>~a"
                                 (ser 0 "Tea" quarters (numbers #:format "#,##0" 10 #f 30) (red solid)) (ser 1 "Cups" quarters (numbers 5 6 7)) ids axes))))
  (define placed (first (sheet-charts s)))
  (check-equal? (list (placed-chart-row placed) (placed-chart-column placed)) '(1 2))
  (check-equal? (sheet-notes s) '())
  (define c (placed-chart-chart placed))
  (check-equal? (chart-title c) "Sales 2026")
  (check-equal? (chart-categories c) '#("Q1" "Q2" "Q3"))
  (define g (first (chart-groups c)))
  (check-equal? (list (group-kind g) (group-sideways? g) (group-stacked g) (group-gap g)) '(bar #f #f 1/2))
  (check-equal? (map series-name (group-series g)) '("Tea" "Cups"))
  (check-equal? (map series-values (group-series g)) '(#(10 #f 30) #(5 6 7)))
  (check-equal? (map series-fill (group-series g)) '("#ff0000" "#ed7d31"))
  (define up (group-up g))
  (check-equal? (list (axis-title up) (axis-low up) (axis-high up) (axis-step up)) '("Thousands" 0 50 10))
  (check-true (and (axis-grid up) (not (axis-grid (group-across g)))))
  (check-regexp-match #rx"^Sales 2026, column chart. Tea: Q1 10, Q3 30. Cups" (chart-words c)))

(test-case "lines on a second axis over bars that lie on each other"
  (define c
    (chart-of (chart-xml (format (string-append "<c:barChart><c:barDir val=\"col\"/><c:grouping val=\"stacked\"/>~a~a</c:barChart><c:lineChart><c:grouping val=\"standard\"/>~a<c:marker val=\"1\"/>"
                                                "<c:axId val=\"3\"/><c:axId val=\"4\"/></c:lineChart>~a<c:catAx><c:axId val=\"3\"/><c:delete val=\"1\"/><c:axPos val=\"b\"/></c:catAx>"
                                                "<c:valAx><c:axId val=\"4\"/><c:axPos val=\"r\"/></c:valAx>")
                                 (ser 0 "A" quarters (numbers 1 2 3)) ids (ser 1 "B" quarters (numbers 100 200 300) "<c:marker><c:symbol val=\"none\"/></c:marker><c:smooth val=\"1\"/>") axes))))
  (check-equal? (map group-kind (chart-groups c)) '(bar line))
  (check-equal? (map group-stacked (chart-groups c)) '(sum #f))
  (check-equal? (map group-second? (chart-groups c)) '(#f #t))
  (define line (first (group-series (second (chart-groups c)))))
  (check-equal? (list (series-mark? line) (series-smooth? line)) '(#f #t)))

(test-case "a pie has a colour for each slice, and says parts"
  (define c (chart-of (chart-xml (format "<c:pieChart><c:varyColors val=\"1\"/>~a<c:firstSliceAng val=\"90\"/></c:pieChart>"
                                         (ser 0 "Share" (words "Rent" "Food") (numbers 3 1)
                                              (format "<c:dPt><c:idx val=\"1\"/>~a</c:dPt><c:dLbls><c:showVal val=\"0\"/><c:showPercent val=\"1\"/></c:dLbls>" (red solid)))))))
  (check-equal? (series-parts (only c)) (hasheqv 0 "#4472c4" 1 "#ff0000"))
  (check-equal? (series-said (only c)) '(percent))
  (check-equal? (group-turn (first (chart-groups c))) 90))

(test-case "scattered points have two values each"
  (define c (chart-of (chart-xml (format "<c:scatterChart><c:scatterStyle val=\"lineMarker\"/><c:ser><c:idx val=\"0\"/>~a<c:xVal>~a</c:xVal><c:yVal>~a</c:yVal></c:ser></c:scatterChart>"
                                         (red "<a:ln><a:noFill/></a:ln>") (numbers 1.5 2.5) (numbers 10 20)))))
  (check-equal? (list (series-xs (only c)) (series-values (only c)) (series-line (only c)) (series-mark? (only c))) '(#(1.5 2.5) #(10 20) #f #t)))

(test-case "a chart without values of its own has those of its cells"
  (define (at reference) (format "<c:numRef><c:f>~a</c:f></c:numRef>" reference))
  (define c (chart-of (chart-xml (format "<c:barChart><c:ser><c:idx val=\"0\"/><c:cat>~a</c:cat><c:val>~a</c:val></c:ser></c:barChart>" (at "'My data'!$A$1:$A$2") (at "'My data'!$B$1:$B$2")))))
  (check-equal? (chart-categories c) '#("North" "South"))
  (check-equal? (series-values (only c)) '#(7 9))
  (check-equal? (chart-of (chart-xml (format "<c:barChart><c:ser><c:idx val=\"0\"/><c:val>~a</c:val></c:ser></c:barChart>" (at "[1]Other!$B$1:$B$2"))))
                (chart-of (chart-xml "<c:barChart><c:ser><c:idx val=\"0\"/></c:ser></c:barChart>")) "another workbook is not looked for"))

(test-case "what is not shown says so, and the other charts stay"
  (define s (sheet-of (chart-xml "<c:radarChart/>") (chart-xml (format "<c:lineChart>~a</c:lineChart>" (ser 0 "A" quarters (numbers 1 2 3)))) "<c:chartSpace><c:chart" (chart-xml "<c:barChart/>")))
  (define all (map placed-chart-chart (sheet-charts s)))
  (check-equal? (map string? all) '(#t #f #t #t))
  (check-regexp-match #rx"radar" (first all))
  (check-regexp-match #rx"damaged" (third all))
  (check-regexp-match #rx"no data" (fourth all)))

(test-case "a sheet that is a chart, a name of its own, and kinds that are not drawn together"
  (define (named-ser more) (format "<c:ser><c:tx><c:v>Own name</c:v></c:tx>~a</c:ser>" more))
  (define one (chart-xml (format "<c:lineChart>~a</c:lineChart>" (named-ser (format "<c:val>~a</c:val>" (numbers 1 2))))))
  (define s (first (read-sheets (open-workbook (workbook-of (list (list "Chart1" "visible" "<drawing r:id=\"d\"/>")) #:more (chart-parts one))))))
  (check-equal? (sheet-notes s) '())
  (check-equal? (series-name (only (placed-chart-chart (first (sheet-charts s))))) "Own name")
  (define (scattered) (format "<c:scatterChart><c:ser><c:yVal>~a</c:yVal></c:ser></c:scatterChart>" (numbers 1 2)))
  (check-regexp-match #rx"together" (chart-of (chart-xml (string-append "<c:barChart>" (named-ser "") "</c:barChart>" (scattered))))))

(test-case "wild numbers and places do no harm"
  (define c (chart-of (chart-xml (format "<c:lineChart><c:ser><c:idx val=\"-7\"/><c:val><c:numRef><c:numCache><c:pt idx=\"99999999999\"><c:v>1</c:v></c:pt><c:pt idx=\"0\"><c:v>1e999</c:v></c:pt><c:pt idx=\"1\"><c:v>4</c:v></c:pt></c:numCache></c:numRef></c:val></c:ser></c:lineChart>"))))
  (check-equal? (series-values (only c)) '#(#f 4)))

(test-case "an axis goes by whole steps"
  (define (ticks . arguments) (scale-ticks (apply make-scale arguments)))
  (check-equal? (ticks 3 47 5) '(0 10 20 30 40 50))
  (check-equal? (ticks 0 50 5) '(0 10 20 30 40 50 60))
  (check-equal? (ticks -5 12 4) '(-5 0 5 10 15))
  (check-equal? (ticks 0.1 0.3 3) '(0 1/10 2/10 3/10 4/10))
  (check-true (> (first (ticks 1000 1010 5)) 900))
  (check-equal? (first (scale-ticks (make-scale 1000 1010 5 #:zero? #t))) 0)
  (check-equal? (ticks 0 0 5) '(0 1/5 2/5 3/5 4/5 1))
  (check-equal? (scale-ticks (make-scale 0 1000000 5 #:low 0 #:high 100 #:step 1/1000000)) '(0 20 40 60 80 100))
  (check-equal? (scale-ticks (make-scale 2 900 5 #:log 10)) '(1 10 100 1000))
  (check-equal? (scale-part (make-scale 0 100 5 #:low 0 #:high 100) 25) 1/4)
  (check-equal? (scale-part (make-scale 0 100 5 #:low 0 #:high 100 #:backwards? #t) 25) 3/4))

(test-case "values stand on each other"
  (check-equal? (stack-values '(#(1 -2) #(3 -4 5)) 'sum) (list (vector '(0 . 1) '(0 . -2) #f) (vector '(1 . 4) '(-2 . -6) '(0 . 5))))
  (check-equal? (stack-values '(#(1) #(3)) 'percent) (list (vector '(0 . 1/4)) (vector '(1/4 . 1))))
  (check-equal? (stack-values '(#(1 #f)) #f) (list (vector '(0 . 1) #f))))
