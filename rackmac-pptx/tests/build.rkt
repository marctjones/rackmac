#lang racket/base
;; Makes .pptx files part by part, for the tests.
(require racket/list racket/string file/zip)
(provide (all-defined-out))

(define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define spaces
  (string-append "xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\" xmlns:p=\"http://schemas.openxmlformats.org/presentationml/2006/main\" "
                 "xmlns:r=\"" office "\" xmlns:mc=\"http://schemas.openxmlformats.org/markup-compatibility/2006\""))
(define (zipped parts)
  (define out (open-output-bytes))
  (zip->output (for/list ([p (in-list parts)])
                 (define content (if (bytes? (cdr p)) (cdr p) (string->bytes/utf-8 (cdr p))))
                 (make-zip-entry 'file (car p) content (bytes-length content) (hash) 6))
               out)
  (get-output-bytes out))
;; each (list id type target), and #t after it for one outside the file
(define (relations . all)
  (format "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">~a</Relationships>"
          (string-append* (for/list ([r (in-list all)])
                            (format "<Relationship Id=\"~a\" Type=\"~a/~a\" Target=\"~a\"~a/>" (first r) office (second r) (third r)
                                    (if (= (length r) 4) " TargetMode=\"External\"" ""))))))
(define (sheet kind shapes #:background [background ""] #:more [more ""])
  (format "<p:~a ~a><p:cSld>~a<p:spTree><p:nvGrpSpPr/><p:grpSpPr/>~a</p:spTree></p:cSld>~a</p:~a>" kind spaces background shapes more kind))
(define (box x y w h [turn ""]) (format "<a:xfrm~a><a:off x=\"~a\" y=\"~a\"/><a:ext cx=\"~a\" cy=\"~a\"/></a:xfrm>" turn (* 12700 x) (* 12700 y) (* 12700 w) (* 12700 h)))
(define (shape #:ph [ph #f] #:look [look ""] #:style [style ""] #:body [body #f] #:name [name "Shape"])
  (format "<p:sp><p:nvSpPr><p:cNvPr id=\"2\" name=\"~a\"/><p:cNvSpPr/><p:nvPr>~a</p:nvPr></p:nvSpPr><p:spPr>~a</p:spPr>~a~a</p:sp>" name
          (if ph (format "<p:ph ~a/>" ph) "") look style (if body (format "<p:txBody>~a</p:txBody>" body) "")))
(define (words s) (format "<a:bodyPr/><a:p><a:r><a:t>~a</a:t></a:r></a:p>" s))
(define (solid color) (format "<a:solidFill><a:srgbClr val=\"~a\"/></a:solidFill>" color))
(define (rect-form name [adjust ""]) (format "<a:prstGeom prst=\"~a\"><a:avLst>~a</a:avLst></a:prstGeom>" name adjust))

(define theme
  (format (string-append "<a:theme ~a><a:themeElements><a:clrScheme><a:dk1><a:sysClr val=\"windowText\" lastClr=\"000000\"/></a:dk1><a:lt1><a:srgbClr val=\"FFFFFF\"/></a:lt1>"
                         "<a:accent1><a:srgbClr val=\"336699\"/></a:accent1><a:hlink><a:srgbClr val=\"0000EE\"/></a:hlink></a:clrScheme>"
                         "<a:fontScheme><a:majorFont><a:latin typeface=\"Georgia\"/></a:majorFont><a:minorFont><a:latin typeface=\"Verdana\"/></a:minorFont></a:fontScheme>"
                         "<a:fmtScheme><a:fillStyleLst><a:solidFill><a:schemeClr val=\"phClr\"/></a:solidFill></a:fillStyleLst>"
                         "<a:lnStyleLst><a:ln w=\"12700\"><a:solidFill><a:schemeClr val=\"phClr\"/></a:solidFill></a:ln></a:lnStyleLst>"
                         "<a:bgFillStyleLst><a:solidFill><a:schemeClr val=\"phClr\"/></a:solidFill></a:bgFillStyleLst></a:fmtScheme></a:themeElements></a:theme>")
          spaces))
(define master
  (sheet "sldMaster"
         (string-append (shape #:ph "type=\"title\"" #:look (box 40 20 880 80) #:body "<a:bodyPr anchor=\"ctr\"/><a:p/>")
                        (shape #:ph "type=\"body\" idx=\"1\"" #:look (box 40 120 880 380) #:body "<a:bodyPr/><a:p/>")
                        (shape #:look (string-append (box 0 530 960 10) (rect-form "rect") (solid "112233")) #:name "Stripe"))
         #:background "<p:bg><p:bgRef idx=\"1001\"><a:schemeClr val=\"bg1\"/></p:bgRef></p:bg>"
         #:more (string-append "<p:clrMap bg1=\"lt1\" tx1=\"dk1\" accent1=\"accent1\" hlink=\"hlink\"/><p:txStyles>"
                               "<p:titleStyle><a:lvl1pPr algn=\"ctr\"><a:defRPr sz=\"4400\"><a:solidFill><a:schemeClr val=\"tx1\"/></a:solidFill><a:latin typeface=\"+mj-lt\"/></a:defRPr></a:lvl1pPr></p:titleStyle>"
                               "<p:bodyStyle><a:lvl1pPr marL=\"228600\" indent=\"-228600\"><a:buChar char=\"&#8226;\"/><a:defRPr sz=\"2800\"/></a:lvl1pPr>"
                               "<a:lvl2pPr marL=\"685800\" indent=\"-228600\"><a:buAutoNum type=\"arabicPeriod\"/><a:defRPr sz=\"2400\"/></a:lvl2pPr></p:bodyStyle></p:txStyles>")))
(define layout
  (sheet "sldLayout" (string-append (shape #:ph "type=\"title\"") (shape #:ph "idx=\"7\"" #:look (box 40 140 400 300) #:body "<a:bodyPr/><a:lstStyle><a:lvl1pPr><a:defRPr sz=\"2000\"/></a:lvl1pPr></a:lstStyle><a:p/>"))))

;; A deck with these slides; more: other parts; layout: another one. rels: relations that every slide has beside its layout's.
(define (deck-file slides #:more [more '()] #:rels [rels '()] #:layout [its-layout layout])
  (zipped
   (append
    (list (cons "[Content_Types].xml" "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"/>")
          (cons "_rels/.rels" (relations '("rId1" "officeDocument" "ppt/presentation.xml")))
          (cons "ppt/presentation.xml"
                (format "<p:presentation ~a><p:sldIdLst>~a</p:sldIdLst><p:sldSz cx=\"12192000\" cy=\"6858000\"/></p:presentation>" spaces
                        (string-append* (for/list ([_ (in-list slides)] [i (in-naturals 1)]) (format "<p:sldId id=\"~a\" r:id=\"s~a\"/>" (+ 255 i) i)))))
          (cons "ppt/_rels/presentation.xml.rels" (apply relations '("m" "slideMaster" "slideMasters/slideMaster1.xml") (for/list ([_ (in-list slides)] [i (in-naturals 1)]) (list (format "s~a" i) "slide" (format "slides/slide~a.xml" i)))))
          (cons "ppt/theme/theme1.xml" theme)
          (cons "ppt/slideMasters/slideMaster1.xml" master)
          (cons "ppt/slideMasters/_rels/slideMaster1.xml.rels" (relations '("rId1" "theme" "../theme/theme1.xml") '("rId2" "slideLayout" "../slideLayouts/slideLayout1.xml")))
          (cons "ppt/slideLayouts/slideLayout1.xml" its-layout)
          (cons "ppt/slideLayouts/_rels/slideLayout1.xml.rels" (relations '("rId1" "slideMaster" "../slideMasters/slideMaster1.xml"))))
    (append* (for/list ([s (in-list slides)] [i (in-naturals 1)])
               (list (cons (format "ppt/slides/slide~a.xml" i) s)
                     (cons (format "ppt/slides/_rels/slide~a.xml.rels" i) (apply relations '("rId1" "slideLayout" "../slideLayouts/slideLayout1.xml") rels)))))
    more)))

;; A chart's part: two red columns, of 1 and 4.
(define bar-chart
  (string-append "<c:chartSpace xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\" xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\"><c:chart><c:plotArea><c:layout/>"
                 "<c:barChart><c:barDir val=\"col\"/><c:grouping val=\"clustered\"/><c:ser><c:idx val=\"0\"/><c:order val=\"0\"/>"
                 "<c:tx><c:strRef><c:f>x</c:f><c:strCache><c:ptCount val=\"1\"/><c:pt idx=\"0\"><c:v>Sales</c:v></c:pt></c:strCache></c:strRef></c:tx><c:spPr><a:solidFill><a:srgbClr val=\"FF0000\"/></a:solidFill></c:spPr>"
                 "<c:val><c:numRef><c:f>y</c:f><c:numCache><c:formatCode>General</c:formatCode><c:ptCount val=\"2\"/><c:pt idx=\"0\"><c:v>1</c:v></c:pt><c:pt idx=\"1\"><c:v>4</c:v></c:pt></c:numCache></c:numRef></c:val></c:ser>"
                 "<c:gapWidth val=\"20\"/><c:axId val=\"1\"/><c:axId val=\"2\"/></c:barChart><c:catAx><c:axId val=\"1\"/><c:crossAx val=\"2\"/></c:catAx><c:valAx><c:axId val=\"2\"/><c:crossAx val=\"1\"/></c:valAx>"
                 "</c:plotArea><c:plotVisOnly val=\"1\"/></c:chart></c:chartSpace>"))
