#lang racket/base
;; Workbooks for tests, made part by part. No file of anybody's is read.
(require racket/list racket/string file/zip)
(provide main zip relations workbook-of chart-xml chart-parts picture-parts)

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
;; sheets: lists of a name, a state and what is in the worksheet. One that begins with a drawing is a sheet that is a chart. about: what is said of the workbook beside them. more: other parts.
(define (workbook-of sheets #:styles [styles ""] #:texts [texts ""] #:about [about ""] #:more [more '()])
  (define ids (for/list ([i (in-range (length sheets))]) (format "s~a" i)))
  (zip (append
        (list (cons "[Content_Types].xml" "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"xml\" ContentType=\"application/xml\"/></Types>")
              (cons "_rels/.rels" (relations '("r" "officeDocument" "xl/workbook.xml")))
              (cons "xl/workbook.xml"
                    (format "<workbook xmlns=\"~a\" xmlns:r=\"~a\">~a<sheets>~a</sheets></workbook>" main office about
                            (string-append* (for/list ([s (in-list sheets)] [id (in-list ids)] [n (in-naturals 1)])
                                              (format "<sheet name=\"~a\" sheetId=\"~a\" state=\"~a\" r:id=\"~a\"/>" (first s) n (second s) id)))))
              (cons "xl/_rels/workbook.xml.rels"
                    (apply relations '("t" "sharedStrings" "sharedStrings.xml") '("y" "styles" "styles.xml")
                           (for/list ([id (in-list ids)] [s (in-list sheets)]) (list id (if (regexp-match? #rx"^<drawing" (third s)) "chartsheet" "worksheet") (format "worksheets/~a.xml" id)))))
              (cons "xl/sharedStrings.xml" (format "<sst xmlns=\"~a\">~a</sst>" main texts))
              (cons "xl/styles.xml" (format "<styleSheet xmlns=\"~a\">~a</styleSheet>" main styles)))
        more
        (for/list ([s (in-list sheets)] [id (in-list ids)])
          (cons (format "xl/worksheets/~a.xml" id) (format "<worksheet xmlns=\"~a\">~a</worksheet>" main (third s)))))))

;; A chart's part, by what is in its plot area; more: what is in the chart beside it.
(define (chart-xml area #:more [more ""] #:look [look ""])
  (format "<c:chartSpace xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\" xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\"><c:chart>~a<c:plotArea><c:layout/>~a</c:plotArea><c:plotVisOnly val=\"1\"/></c:chart>~a</c:chartSpace>"
          more area look))
;; The parts that put charts on the first sheet, the first at C2, each four columns wide and below the last. A string of its own is what a frame has in place of a chart.
(define (chart-parts . charts)
  (define names (for/list ([i (in-range (length charts))]) (format "chart~a" i)))
  (append
   (list (cons "xl/worksheets/_rels/s0.xml.rels" (relations '("d" "drawing" "../drawings/drawing1.xml")))
         (cons "xl/drawings/_rels/drawing1.xml.rels" (apply relations (for/list ([n (in-list names)]) (list n "chart" (format "../charts/~a.xml" n)))))
         (cons "xl/drawings/drawing1.xml"
               (format "<xdr:wsDr xmlns:xdr=\"x\" xmlns:a=\"a\">~a</xdr:wsDr>"
                       (string-append*
                        (for/list ([n (in-list names)] [i (in-naturals)])
                          (format (string-append "<xdr:twoCellAnchor><xdr:from><xdr:col>2</xdr:col><xdr:colOff>0</xdr:colOff><xdr:row>~a</xdr:row><xdr:rowOff>0</xdr:rowOff></xdr:from>"
                                                 "<xdr:to><xdr:col>6</xdr:col><xdr:colOff>0</xdr:colOff><xdr:row>~a</xdr:row><xdr:rowOff>0</xdr:rowOff></xdr:to>"
                                                 "<xdr:graphicFrame><a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/chart\">"
                                                 "<c:chart xmlns:c=\"c\" xmlns:r=\"r\" r:id=\"~a\"/></a:graphicData></a:graphic></xdr:graphicFrame></xdr:twoCellAnchor>")
                                  (+ 1 (* 20 i)) (+ 16 (* 20 i)) n))))))
   (for/list ([n (in-list names)] [c (in-list charts)]) (cons (format "xl/charts/~a.xml" n) c))))
;; Pictures on the first sheet: lists of a file's name, its bytes, the row that it begins in and what it is said to show. Each is in column B, 40 by 20 points.
;; A fifth thing in a list is what comes after the picture's name in its element, such as what is cut off.
(define (picture-parts . pictures)
  (define (id i) (format "p~a" i))
  (append
   (list (cons "xl/worksheets/_rels/s0.xml.rels" (relations '("d" "drawing" "../drawings/drawing1.xml")))
         (cons "xl/drawings/_rels/drawing1.xml.rels" (apply relations (for/list ([p (in-list pictures)] [i (in-naturals)]) (list (id i) "image" (string-append "../media/" (first p))))))
         (cons "xl/drawings/drawing1.xml"
               (format "<xdr:wsDr xmlns:xdr=\"x\" xmlns:a=\"a\" xmlns:r=\"~a\">~a</xdr:wsDr>" office
                       (string-append*
                        (for/list ([p (in-list pictures)] [i (in-naturals)])
                          (format (string-append "<xdr:oneCellAnchor><xdr:from><xdr:col>1</xdr:col><xdr:colOff>0</xdr:colOff><xdr:row>~a</xdr:row><xdr:rowOff>0</xdr:rowOff></xdr:from><xdr:ext cx=\"9\" cy=\"9\"/>"
                                                 "<xdr:pic><xdr:nvPicPr><xdr:cNvPr id=\"~a\" name=\"P\" descr=\"~a\"/><xdr:cNvPicPr/></xdr:nvPicPr><xdr:blipFill><a:blip r:embed=\"~a\"/>~a</xdr:blipFill>"
                                                 "<xdr:spPr><a:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"508000\" cy=\"254000\"/></a:xfrm></xdr:spPr></xdr:pic></xdr:oneCellAnchor>")
                                  (third p) (add1 i) (fourth p) (id i) (if (= (length p) 5) (fifth p) "")))))))
   (for/list ([p (in-list pictures)] #:when (second p)) (cons (string-append "xl/media/" (first p)) (second p)))))
