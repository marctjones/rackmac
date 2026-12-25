#lang racket/base
;; The parts of a new chart in an Excel file (DrawingML, ECMA-376 part 1, 21.2 and 20.5): the chart itself, and its place on the sheet. Pure: bytes in, bytes out.
;;
;; Each series and each slice says its colour. Without one it has the theme's, and a file need not have a theme: LibreOffice then draws nothing.
(require racket/contract/base racket/list racket/string "formula.rkt" "scan.rkt")
(define index/c exact-nonnegative-integer?)
(provide
 relationships-type
 (contract-out
  ;; What a chart takes from its sheet. range: its cells, as Sheet1!$B$2:$B$7. values: what they hold now, kept in the chart for programs that do not read
  ;; the cells. code: the number format of the values, or #f when they are words.
  [struct source ([range string?] [values (listof (or/c #f real? string?))] [code (or/c #f string?)])]
  ;; categories: the words along the axis, or #f. all: (cons name values) for each series; a name is a source or #f. A pie has the first alone.
  [chart-part (-> (or/c 'column 'bar 'line 'pie) (or/c #f source?) (non-empty-listof (cons/c (or/c #f source?) source?)) bytes?)]
  [range-name (-> string? index/c index/c index/c index/c string?)]      ; a sheet's name, and the first row and column and the last
  [empty-drawing bytes?]
  ;; A drawing with one more chart, whose corner is at a row and a column. id: that of the drawing's relationship to the chart.
  [drawing-with-chart (-> bytes? bytes? index/c index/c (or/c #f bytes?))]
  [drawing-end (-> bytes? index/c)]                                       ; the first row below all that is on it
  [drawing-without (-> bytes? index/c (or/c #f bytes?))]                  ; without the so many-th of what is anchored on it
  [tail-with-drawing (-> bytes? bytes? bytes? bytes?)]                    ; what follows the rows of a worksheet, the prefix of its elements, and the relationship's id
  ;; A chart whose kept values are those of the cells now. values-at: a list for a range, or #f.
  [chart-with-values (-> bytes? (-> string? (or/c #f list?)) bytes?)]))

(struct source (range values code))
(define relationships-type "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define drawing-space "http://schemas.openxmlformats.org/drawingml/2006/main")
(define chart-space "http://schemas.openxmlformats.org/drawingml/2006/chart")
(define sheet-drawing-space "http://schemas.openxmlformats.org/drawingml/2006/spreadsheetDrawing")
(define start "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n")

(define (escaped s) (for/fold ([s s]) ([p (in-list '(("&" . "&amp;") ("<" . "&lt;") (">" . "&gt;")))]) (string-replace s (car p) (cdr p))))
(define (range-name sheet top left bottom right)
  (define (place r c) (format "$~a$~a" (column->letters c) (add1 r)))
  (string-append "'" (string-replace sheet "'" "''") "'!" (place top left) (if (and (= top bottom) (= left right)) "" (string-append ":" (place bottom right)))))

;; ---- the chart --------------------------------------------------------------------------------------

;; Office's accents, and then the same darker
(define colors '("4472C4" "ED7D31" "A5A5A5" "FFC000" "5B9BD5" "70AD47" "264478" "9E480E" "636363" "997300" "255E91" "43682B"))
(define (color i) (list-ref colors (modulo i (length colors))))
(define (filled i) (format "<a:solidFill><a:srgbClr val=\"~a\"/></a:solidFill>" (color i)))

(define (points all) 
  (string-append (format "<c:ptCount val=\"~a\"/>" (length all))
                 (string-append* (for/list ([v (in-list all)] [i (in-naturals)] #:when v)
                                   (format "<c:pt idx=\"~a\"><c:v>~a</c:v></c:pt>" i (if (real? v) (number->xml v) (escaped v)))))))
(define (number->xml v) (number->string (if (integer? v) (inexact->exact v) (exact->inexact v))))
(define (reference s)
  (define code (source-code s))
  (define kind (if code "num" "str"))
  (format "<c:~aRef><c:f>~a</c:f><c:~aCache>~a~a</c:~aCache></c:~aRef>" kind (escaped (source-range s)) kind
          (if code (format "<c:formatCode>~a</c:formatCode>" (escaped code)) "") (points (if code (map (lambda (v) (and (real? v) v)) (source-values s)) (source-values s))) kind kind))

(define (chart-part kind categories all)
  (define pie? (eq? kind 'pie))
  (define shown (if pie? (take all 1) all))
  (define (series-of s i)
    (string-append
     (format "<c:ser><c:idx val=\"~a\"/><c:order val=\"~a\"/>" i i)
     (if (car s) (format "<c:tx>~a</c:tx>" (reference (car s))) "")
     (case kind
       [(line) (format "<c:spPr><a:ln w=\"28575\" cap=\"rnd\">~a<a:round/></a:ln></c:spPr><c:marker><c:symbol val=\"none\"/></c:marker>" (filled i))]
       [(pie) (string-append* (for/list ([_ (in-list (source-values (cdr s)))] [k (in-naturals)])
                                (format "<c:dPt><c:idx val=\"~a\"/><c:bubble3D val=\"0\"/><c:spPr>~a</c:spPr></c:dPt>" k (filled k))))]
       [else (format "<c:spPr>~a</c:spPr><c:invertIfNegative val=\"0\"/>" (filled i))])
     (if pie? "<c:dLbls><c:showLegendKey val=\"0\"/><c:showVal val=\"0\"/><c:showCatName val=\"0\"/><c:showSerName val=\"0\"/><c:showPercent val=\"1\"/><c:showBubbleSize val=\"0\"/><c:showLeaderLines val=\"0\"/></c:dLbls>" "")
     (if categories (format "<c:cat>~a</c:cat>" (reference categories)) "")
     (format "<c:val>~a</c:val>" (reference (cdr s)))
     (if (eq? kind 'line) "<c:smooth val=\"0\"/>" "")
     "</c:ser>"))
  (define its (string-append* (for/list ([s (in-list shown)] [i (in-naturals)]) (series-of s i))))
  (define ids "<c:axId val=\"111111111\"/><c:axId val=\"222222222\"/>")
  (define bar? (eq? kind 'bar))
  ;; the first category of lying bars stands at the top, as in the table
  (define axes
    (format (string-append "<c:catAx><c:axId val=\"111111111\"/><c:scaling><c:orientation val=\"~a\"/></c:scaling><c:delete val=\"0\"/><c:axPos val=\"~a\"/>"
                           "<c:numFmt formatCode=\"General\" sourceLinked=\"1\"/><c:majorTickMark val=\"none\"/><c:minorTickMark val=\"none\"/><c:tickLblPos val=\"low\"/>"
                           "<c:crossAx val=\"222222222\"/><c:crosses val=\"autoZero\"/><c:auto val=\"1\"/><c:lblAlgn val=\"ctr\"/><c:lblOffset val=\"100\"/><c:noMultiLvlLbl val=\"0\"/></c:catAx>"
                           "<c:valAx><c:axId val=\"222222222\"/><c:scaling><c:orientation val=\"minMax\"/></c:scaling><c:delete val=\"0\"/><c:axPos val=\"~a\"/>"
                           "<c:majorGridlines><c:spPr><a:ln w=\"9525\"><a:solidFill><a:srgbClr val=\"D9D9D9\"/></a:solidFill></a:ln></c:spPr></c:majorGridlines>"
                           "<c:numFmt formatCode=\"General\" sourceLinked=\"1\"/><c:majorTickMark val=\"none\"/><c:minorTickMark val=\"none\"/><c:tickLblPos val=\"nextTo\"/>"
                           "<c:crossAx val=\"111111111\"/><c:crosses val=\"~a\"/><c:crossBetween val=\"between\"/></c:valAx>")
            (if bar? "maxMin" "minMax") (if bar? "l" "b") (if bar? "b" "l") (if bar? "max" "autoZero")))
  (define titled? (and (null? (cdr shown)) (car (first shown)) #t))      ; one without words of its own has the name of the only series
  (string->bytes/utf-8
   (string-append
    start "<c:chartSpace xmlns:c=\"" chart-space "\" xmlns:a=\"" drawing-space "\" xmlns:r=\"" relationships-type "\"><c:roundedCorners val=\"0\"/><c:chart>"
    (if titled? "<c:title><c:overlay val=\"0\"/></c:title><c:autoTitleDeleted val=\"0\"/>" "<c:autoTitleDeleted val=\"1\"/>")
    "<c:plotArea><c:layout/>"
    (case kind
      [(line) (string-append "<c:lineChart><c:grouping val=\"standard\"/><c:varyColors val=\"0\"/>" its "<c:marker val=\"1\"/>" ids "</c:lineChart>" axes)]
      [(pie) (string-append "<c:pieChart><c:varyColors val=\"1\"/>" its "<c:firstSliceAng val=\"0\"/></c:pieChart>")]
      [else (string-append "<c:barChart><c:barDir val=\"" (if bar? "bar" "col") "\"/><c:grouping val=\"clustered\"/><c:varyColors val=\"0\"/>" its "<c:gapWidth val=\"100\"/>" ids "</c:barChart>" axes)])
    "</c:plotArea>"
    (if (or pie? (pair? (cdr shown))) "<c:legend><c:legendPos val=\"r\"/><c:overlay val=\"0\"/></c:legend>" "")
    "<c:plotVisOnly val=\"1\"/><c:dispBlanksAs val=\"gap\"/></c:chart></c:chartSpace>")))

;; ---- its place on the sheet -------------------------------------------------------------------------

(define-values (columns-wide rows-high) (values 7 16))
(define empty-drawing (string->bytes/utf-8 (string-append start "<xdr:wsDr xmlns:xdr=\"" sheet-drawing-space "\" xmlns:a=\"" drawing-space "\"></xdr:wsDr>")))
(define (numbers-in rx bs) (map (lambda (n) (string->number (bytes->string/latin-1 n))) (regexp-match* rx bs #:match-select cadr)))
(define (drawing-end bs) (apply max 0 (map add1 (numbers-in #px#"<(?:[^:<> /]+:)?to>.*?<(?:[^:<> /]+:)?row>\\s*([0-9]{1,7})\\s*<" bs))))
(define (drawing-with-chart bs id row column)
  (define end (regexp-match-positions #px#"</(?:[^:<> /]+:)?wsDr\\s*>\\s*$" bs))
  (define number (add1 (apply max 1 (numbers-in #px#"cNvPr\\s[^>]*?\\bid=[\"']([0-9]{1,9})[\"']" bs))))
  (define (corner name r c) (format "<xdr:~a><xdr:col>~a</xdr:col><xdr:colOff>0</xdr:colOff><xdr:row>~a</xdr:row><xdr:rowOff>0</xdr:rowOff></xdr:~a>" name c r name))
  (and end
       (bytes-append
        (subbytes bs 0 (caar end))
        (string->bytes/utf-8
         (string-append
          "<xdr:twoCellAnchor xmlns:xdr=\"" sheet-drawing-space "\" xmlns:a=\"" drawing-space "\">" (corner "from" row column) (corner "to" (+ row rows-high) (+ column columns-wide))
          (format "<xdr:graphicFrame macro=\"\"><xdr:nvGraphicFramePr><xdr:cNvPr id=\"~a\" name=\"Chart ~a\"/><xdr:cNvGraphicFramePr/></xdr:nvGraphicFramePr>" number (sub1 number))
          "<xdr:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"0\" cy=\"0\"/></xdr:xfrm><a:graphic><a:graphicData uri=\"" chart-space "\"><c:chart xmlns:c=\"" chart-space "\" xmlns:r=\"" relationships-type
          "\" r:id=\"" (bytes->string/utf-8 id) "\"/></a:graphicData></a:graphic></xdr:graphicFrame><xdr:clientData/></xdr:twoCellAnchor>"))
        (subbytes bs (caar end)))))

(define (tag-start bs i) (if (= (bytes-ref bs i) 60) i (tag-start bs (sub1 i))))
;; Calls found with the name, the start and the end of each element at this depth, 0 being the outermost, until it gives something else than #f.
(define (at-depth bs depth found)
  (define now 0)
  (define from 0)
  (let/ec return
    (scan-xml bs
              (lambda (_name i _to) (when (= now depth) (set! from (tag-start bs i))) (set! now (add1 now)))
              (lambda (name after)
                (set! now (sub1 now))
                (when (= now depth) (let ([its (found name from after)]) (when its (return its)))))
              #f)
    #f))
(define (drawing-without bs n)
  (define count -1)
  (at-depth bs 1 (lambda (_name from to)
                   (set! count (add1 count))
                   (and (= count n) (bytes-append (subbytes bs 0 from) (subbytes bs to))))))

;; What stands after the drawing in a worksheet, by the standard's order.
(define after-drawing '(#"legacyDrawing" #"legacyDrawingHF" #"drawingHF" #"picture" #"oleObjects" #"controls" #"AlternateContent" #"webPublishItems" #"tableParts" #"extLst"))
(define (tail-with-drawing tail prefix id)
  (define opened (bytes-append #"<" prefix #"w><" prefix #"sheetData>"))      ; the tail begins with the end of the rows
  (define whole (bytes-append opened tail))
  (define at
    (- (or (at-depth whole 1 (lambda (name from _to) (and (member name after-drawing) from)))
           (caar (regexp-match-positions #px#"</[^<>]*>\\s*$" whole)))
       (bytes-length opened)))
  (bytes-append (subbytes tail 0 at) #"<" prefix #"drawing xmlns:r=\"" (string->bytes/utf-8 relationships-type) #"\" r:id=\"" id #"\"/>" (subbytes tail at)))

;; ---- the values that it keeps -----------------------------------------------------------------------

(define kept #px#"(?s:(<((?:[^:<> /]+:)?)f>([^<]*)</\\2f>\\s*<\\2(num|str)Cache>)(\\s*<\\2formatCode>[^<]*</\\2formatCode>)?(.*?)(</\\2\\4Cache>))")
(define (plain t) (for/fold ([t t]) ([p (in-list '(("&lt;" . "<") ("&gt;" . ">") ("&quot;" . "\"") ("&apos;" . "'") ("&amp;" . "&")))]) (string-replace t (car p) (cdr p))))
;; Words in several levels are of several columns. When one of them is in no cell any more they go, and Excel makes them again; so do those of the charts that
;; came with Office 2016, which name their cells in ways that are not read here.
(define levels #px#"(?s:(<((?:[^:<> /]+:)?)f>([^<]*)</\\2f>\\s*)<\\2multiLvlStrCache(?:\\s[^>]*)?>.*?</\\2multiLvlStrCache>)")
(define newer-levels #px#"(?s:(<(cx:)f(?:\\s[^>]*)?>[^<]*</cx:f>\\s*)(?:<cx:lvl(?:\\s[^>]*)?(?:(?<=/)>|>.*?</cx:lvl>)\\s*)+)")
(define (columns-of range)
  (define m (regexp-match #px"^(.*!)[$]?([A-Z]{1,3})([$]?[0-9]+):[$]?([A-Z]{1,3})([$]?[0-9]+)$" range))
  (if m
      (for/list ([c (in-inclusive-range (letters->column (list-ref m 2)) (letters->column (list-ref m 4)))]) (format "~a~a~a:~a~a" (cadr m) (column->letters c) (list-ref m 3) (column->letters c) (list-ref m 5)))
      (list range)))
(define (without-old-levels bs values-at)
  (define (words-now range)
    (for*/hash ([column (in-list (columns-of range))] [v (in-list (or (values-at column) '()))] #:when v) (values (if (real? v) (number->xml v) v) #t)))
  (regexp-replace* newer-levels
                   (regexp-replace* levels bs
                                    (lambda (all before _prefix range)
                                      (define now (words-now (plain (bytes->string/utf-8 range #\?))))
                                      (define its (regexp-match* #px#"<(?:[^:<> /]+:)?v>([^<]*)<" all #:match-select cadr))
                                      (if (andmap (lambda (v) (hash-has-key? now (plain (bytes->string/utf-8 v #\?)))) its) all before)))
                   #"\\1"))
(define (chart-with-values bs values-at)
  (regexp-replace* kept (without-old-levels bs values-at)
                   (lambda (all before prefix range kind code _points end)
                     (define where (plain (bytes->string/utf-8 range #\?)))
                     (define now (or (values-at where) (and (string-contains? where "#REF!") '())))      ; its cells are gone
                     (define its (and now (if (equal? kind #"num") (map (lambda (v) (and (real? v) v)) now) (map (lambda (v) (if (real? v) (number->xml v) v)) now))))
                     (if its
                         (bytes-append before (or code #"") (regexp-replace* #rx#"(</?)c:" (string->bytes/utf-8 (points its)) (bytes-append #"\\1" prefix)) end)
                         all))))
