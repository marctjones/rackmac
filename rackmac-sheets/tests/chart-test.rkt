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

(test-case "the marks at a line's points have a shape, a size and a line of their own"
  (define (of marker) (series-marker (only (chart-of (chart-xml (format "<c:lineChart>~a</c:lineChart>" (ser 0 "Tea" quarters (numbers 1 2 3) (string-append solid-line marker))))))))
  (define solid-line (red "<a:ln w=\"28575\"><a:solidFill><a:srgbClr val=\"0000CC\"/></a:solidFill></a:ln>"))
  (define own (of (string-append "<c:marker><c:symbol val=\"square\"/><c:size val=\"6\"/>" (red "<a:solidFill><a:srgbClr val=\"FFFFFF\"/></a:solidFill><a:ln w=\"12700\"><a:solidFill><a:srgbClr val=\"0000CC\"/></a:solidFill></a:ln>") "</c:marker>")))
  (check-equal? (list (marker-shape own) (marker-size own) (vector-ref (marker-edge own) 0) (vector-ref (marker-edge own) 1)) '(square 6 1.0 "#0000cc"))
  (check-equal? (list (marker-shape (of "")) (marker-edge (of ""))) '(diamond #f))
  (check-equal? (vector-ref (marker-edge (of (string-append "<c:marker>" (red "<a:ln><a:solidFill><a:srgbClr val=\"0000CC\"/></a:solidFill></a:ln>") "</c:marker>"))) 0) 0.75 "an edge that does not say how wide it is"))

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
  (check-equal? (ticks 0 50 5) '(0 20 40 60))
  (check-equal? (ticks 0 50 6) '(0 10 20 30 40 50 60))
  (check-equal? (ticks -5 12 5) '(-10 -5 0 5 10 15))
  (check-equal? (ticks 36 59.4 7) '(0 10 20 30 40 50 60 70))      ; 59.4 is too near to 60
  (check-equal? (ticks 1000 1010 5) '(1000 1005 1010 1015))
  (check-equal? (scale-ticks (make-scale 1000 1010 5 #:under? #t)) '(995 1000 1005 1010 1015))
  (check-equal? (ticks 0.1 0.3 4) '(0 1/10 2/10 3/10 4/10))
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

;; As PowerPoint and Excel write them: the places, sizes and colours that somebody chose.
(test-case "the file says where the plot, the legend and the title are, and how their words look"
  (define (at x y [more ""]) (format "<c:layout><c:manualLayout>~a<c:xMode val=\"edge\"/><c:yMode val=\"edge\"/><c:x val=\"~a\"/><c:y val=\"~a\"/>~a</c:manualLayout></c:layout>" more x y "~a"))
  (define (size w h) (format "<c:w val=\"~a\"/><c:h val=\"~a\"/>" w h))
  (define (text attributes [turn ""]) (format "<c:txPr><a:bodyPr ~a/><a:p><a:pPr><a:defRPr ~a/></a:pPr></a:p></c:txPr>" turn attributes))
  (define xml
    (chart-xml #:more (string-append "<c:title><c:tx><c:rich><a:p><a:pPr><a:defRPr/></a:pPr><a:r><a:rPr sz=\"1400\"/><a:t>Sales</a:t></a:r></a:p></c:rich></c:tx>" (format (at 0.1 0.2) "") "</c:title>")
               (string-append (format "<c:barChart>~a~a</c:barChart>" (ser 0 "Tea" quarters (numbers 1 2 3) (format "<c:spPr>~a<a:ln w=\"12700\">~a</a:ln></c:spPr>" solid solid)) ids)
                              "<c:catAx><c:axId val=\"1\"/><c:axPos val=\"b\"/><c:tickLblSkip val=\"1\"/>" (text "sz=\"800\" b=\"1\"" "rot=\"-2700000\"") "</c:catAx><c:valAx><c:axId val=\"2\"/><c:axPos val=\"l\"/></c:valAx>"
                              "</c:plotArea><c:legend><c:legendPos val=\"r\"/>" (format (at 0.3 0.02) (size 0.4 0.1)) (text "sz=\"1200\"") "<c:legendEntry><c:idx val=\"2\"/><c:delete val=\"1\"/></c:legendEntry><c:legendEntry><c:idx val=\"0\"/></c:legendEntry></c:legend><c:plotArea>")))
  (define c (chart-of (string-replace xml "<c:plotArea><c:layout/>" (string-append "<c:plotArea>" (format (at 0.05 0.1 "<c:layoutTarget val=\"inner\"/>") (size 0.9 0.7))) #:all? #f)))
  (check-equal? (chart-places c) (places '(0.1 0.2) '(0.3 0.02 0.4 0.1) '(0.05 0.1 0.9 0.7) #t))
  (check-equal? (list (lettering-size (chart-title-look c)) (lettering-bold? (chart-title-look c))) '(14 #t))
  (check-equal? (list (lettering-size (chart-legend-look c)) (lettering-bold? (chart-legend-look c))) '(12 #f))
  (check-equal? (chart-unlisted c) '(2))
  (define across (group-across (first (chart-groups c))))
  (check-equal? (list (axis-turn across) (axis-every across) (lettering-size (axis-look across)) (lettering-bold? (axis-look across))) '(-45 1 8 #t))
  (check-equal? (vector-ref (series-line (only c)) 0) 1.0))

(test-case "areas, and where their points stand along the axis"
  (define (area grouping crossing)
    (first (chart-groups (chart-of (chart-xml (format "<c:areaChart><c:grouping val=\"~a\"/>~a~a~a</c:areaChart>~a" grouping (ser 0 "Tall" quarters (numbers 9 8 7)) (ser 1 "Low" quarters (numbers 1 2 3)) ids
                                                      (string-replace axes "<c:majorUnit" (string-append crossing "<c:majorUnit"))))))))
  (define plain (area "standard" "<c:crossBetween val=\"midCat\"/>"))
  (check-equal? (list (group-kind plain) (group-stacked plain) (group-to-ends? plain) (map series-name (group-series plain))) '(area #f #t ("Tall" "Low")))
  (check-equal? (group-stacked (area "stacked" "")) 'sum)
  (check-equal? (group-stacked (area "percentStacked" "")) 'percent)
  (check-false (group-to-ends? (area "standard" "<c:crossBetween val=\"between\"/>"))))

(test-case "slices that stand apart, and what their labels say, how and where"
  (define c
    (chart-of (chart-xml (format "<c:pieChart>~a</c:pieChart>"
                                 (ser 0 "Share" (words "Rent" "Food") (numbers 3 1)
                                      (string-append "<c:explosion val=\"25\"/><c:dPt><c:idx val=\"1\"/><c:explosion val=\"50\"/></c:dPt><c:dLbls><c:dLbl><c:idx val=\"1\"/><c:layout><c:manualLayout><c:xMode val=\"edge\"/><c:yMode val=\"edge\"/>"
                                                     "<c:x val=\"0.7\"/><c:y val=\"0.2\"/></c:manualLayout></c:layout></c:dLbl><c:numFmt formatCode=\"0.0%\" sourceLinked=\"0\"/><c:showCatName val=\"1\"/><c:showPercent val=\"1\"/><c:separator>\n</c:separator></c:dLbls>"))))))
  (check-equal? (series-apart (only c)) (hasheqv 0 1/4 1 1/2))
  (define how (series-said-how (only c)))
  (check-equal? (saying-between how) "\n")
  (check-equal? (saying-places how) (hasheqv 1 '(0.7 . 0.2)))
  (define-values (said _color) (format-number (saying-percent how) 0.25))
  (check-equal? said "25.0%"))

(test-case "where the words of bars are, and what is behind the plot"
  (define (with place) (chart-of (string-replace (chart-xml (format "<c:barChart>~a~a</c:barChart>~a" (ser 0 "Tea" quarters (numbers 1 2 3) (format "<c:dLbls><c:dLblPos val=\"~a\"/><c:showVal val=\"1\"/></c:dLbls>" place)) ids axes))
                                                 "</c:plotArea>" (string-append (red solid) "</c:plotArea>"))))
  (check-equal? (map (lambda (place) (saying-side (series-said-how (only (with place))))) '("inEnd" "ctr" "inBase" "outEnd")) '(end middle base #f))
  (check-equal? (chart-wall (with "ctr")) "#ff0000"))

(test-case "the lines of a chart: round it, along its axes and across, and the look of an axis' name"
  (define (line ink) (format "<c:spPr><a:ln w=\"12700\">~a</a:ln></c:spPr>" ink))
  (define (with-lines more end)
    (chart-of (string-replace (chart-xml (format (string-append "<c:barChart>~a~a</c:barChart><c:catAx><c:axId val=\"1\"/><c:axPos val=\"b\"/>~a</c:catAx><c:valAx><c:axId val=\"2\"/><c:axPos val=\"l\"/><c:majorGridlines/>"
                                                                "<c:title><c:tx><c:rich><a:bodyPr rot=\"0\"/><a:p><a:pPr><a:defRPr sz=\"900\" b=\"0\">~a</a:defRPr></a:pPr><a:r><a:t>Up</a:t></a:r></a:p></c:rich></c:tx></c:title></c:valAx>")
                                                 (ser 0 "Tea" quarters (numbers 1 2 3)) ids more solid))
                              "</c:chartSpace>" (string-append end "</c:chartSpace>"))))
  (define c (with-lines (line "<a:noFill/>") (line solid)))
  (define g (first (chart-groups c)))
  (check-equal? (vector-ref (chart-edge c) 1) "#ff0000")
  (check-false (axis-line (group-across g)))
  (check-equal? (list (axis-line (group-up g)) (axis-grid (group-up g))) '("#868686" "#868686"))
  (check-equal? (lettering-ink (axis-title-look (group-up g))) "#ff0000")
  (check-false (axis-title-turned? (group-up g)))
  (check-equal? (vector-ref (chart-edge (with-lines "" "<c:spPr><a:ln><a:solidFill><a:srgbClr val=\"FF0000\"/></a:solidFill></a:ln></c:spPr>")) 0) 0.75 "a line that says no width")
  (check-false (chart-edge (with-lines "" "")))
  (check-false (chart-edge (with-lines "" (line "<a:noFill/>")))))

(test-case "several series under an empty title have the words that Office writes"
  (define (titled more) (chart-title (chart-of (chart-xml #:more (string-append "<c:title/>" more) (format "<c:barChart>~a~a~a</c:barChart>~a" (ser 0 "Tea" quarters (numbers 1)) (ser 1 "Cups" quarters (numbers 1)) ids axes)))))
  (check-equal? (titled "<c:autoTitleDeleted val=\"0\"/>") "Chart Title")
  (check-false (titled "<c:autoTitleDeleted val=\"1\"/>")))

(test-case "an axis has no more steps than it was asked for"
  (for* ([most '(5 4.4 17 100 0.3 1234)] [lines '(3 5 8 10)])
    (check-true (<= (sub1 (length (scale-ticks (make-scale 0 most lines #:zero? #t)))) lines) (format "~a ~a" most lines)))
  (check-equal? (scale-ticks (make-scale 0 5 10 #:zero? #t)) '(0 1 2 3 4 5 6)))

(test-case "a title that was emptied is none, and one without words has the name of the only series"
  (define (titled title) (chart-title (chart-of (chart-xml #:more title (format "<c:barChart>~a~a</c:barChart>~a" (ser 0 "Tea" quarters (numbers 1 2 3)) ids axes)))))
  (check-equal? (titled "<c:title/>") "Tea")
  (check-false (titled "<c:title><c:tx><c:rich><a:p><a:endParaRPr/></a:p></c:rich></c:tx></c:title>"))
  (check-false (titled "")))

(test-case "a chart's style, and colours that it brought from another document"
  (define plain (chart-xml (format "<c:barChart>~a~a~a</c:barChart>~a" (ser 0 "A" quarters (numbers 1)) (ser 1 "B" quarters (numbers 1)) ids axes)))
  (define (fills xml . more)
    (define c (placed-chart-chart (first (sheet-charts (first (read-sheets (open-workbook (workbook-of (list (list "My data" "visible" cells)) #:more (append more (chart-parts xml))))))))))
    (map series-fill (group-series (first (chart-groups c)))))
  (define (styled n) (string-replace plain "<c:chart>" (format "<c:style val=\"~a\"/><c:chart>" n)))
  (define usual (fills plain))
  (check-equal? (fills (styled 2)) usual)
  (check-equal? (fills (styled 18)) usual)
  ;; from darker to lighter, of the second accent
  (define faded (fills (styled 12)))
  (define (light color) (for/sum ([i '(1 3 5)]) (string->number (substring color i (+ i 2)) 16)))
  (check-true (< (light (first faded)) (light (second usual)) (light (second faded))))
  (check-equal? (fills plain (cons "xl/charts/_rels/chart0.xml.rels" (relations '("t" "themeOverride" "../theme/themeOverride1.xml")))
                       (cons "xl/theme/themeOverride1.xml" "<a:themeOverride xmlns:a=\"a\"><a:clrScheme><a:accent1><a:srgbClr val=\"010203\"/></a:accent1></a:clrScheme></a:themeOverride>"))
                (list "#010203" (second usual))))

(test-case "words along an axis: side by side, on lines, turned, or some of them"
  ;; every letter is 1 wide, and a line 2 high
  (define (plan step most #:asked [asked #f] #:every [every #f] . words)
    (define p (plan-labels (list->vector words) step 2 most string-length #:asked asked #:every every))
    (list (label-plan-turn p) (label-plan-each p) (label-plan-high p)))
  (check-equal? (wrapped "one two three" 7 string-length) '("one two" "three"))
  (check-equal? (wrapped "incomprehensible is" 5 string-length) '("incomprehensible" "is"))
  (check-equal? (wrapped "" 5 string-length) '())
  (define (rounded p) (list (first p) (second p) (/ (round (* 100 (third p))) 100)))
  (check-equal? (plan 8 20 "North" "South") '(0 1 2))
  (check-equal? (plan 8 20 "North" "New South Wales") '(0 1 6))
  (check-equal? (rounded (plan 8 20 "North" "Netherlands")) '(-45 1 9.19))         ; a word that has no room
  (check-equal? (plan 2 20 "North" "Netherlands") '(-90 1 11))                     ; none for a slant either
  (check-equal? (plan 8 5 "North" "Netherlands") '(-45 1 5.0))
  (check-equal? (plan 8 3 "North" "New South Wales") '(-45 1 3.0))                   ; too many lines
  (check-equal? (rounded (plan 8 20 #:asked -45 "North" "South")) '(-45 1 4.95))
  (check-equal? (rounded (plan 8 20 #:asked 30 "North" "South")) '(30 1 4.23))
  (check-equal? (plan 8 20 #:asked -90 "North" "South") '(-90 1 5))
  (check-equal? (plan 8 20 #:asked 90 "North" "South") '(90 1 5))
  (check-equal? (plan 1 20 "a" "b" "c" "dd") '(-90 2 1))                           ; no room for a line
  (check-equal? (second (plan 2 20 #:asked -45 "a" "b" "c" "dd")) 2 "lines that slant are farther apart along the axis")
  (check-equal? (second (plan 6 20 #:asked -5 "North" "South")) 2 "and those that hardly slant stand after each other")
  (check-equal? (plan 4 20 #:asked 0 "North" "South") '(0 2 2))                    ; level, as the file wants
  (check-equal? (plan 4 20 #:every 3 "North" "South" "East" "West") '(0 3 2))
  (define slanted (plan-labels (vector "Netherlands") 8 2 5 string-length #:asked -45))
  (check-= (label-plan-room slanted 2) (- (* 5 (sqrt 2)) 2) 0.001 "as long as fits in what it may take")
  (check-= (label-plan-aside slanted 10) (* 10 (sqrt 1/2)) 0.001)
  (check-equal? (label-plan-room (plan-labels (vector "Netherlands") 2 2 5 string-length) 2) 5))
