#lang racket/base
;; The PowerPoint reader on decks that are made here, part by part, and on files that mean harm.
(require rackunit racket/list racket/string (only-in "../../rackmac-sheets/chart.rkt" chart?) "build.rkt" "../main.rkt" "../../rackmac-docx/signs.rkt" "../../rackmac-flow/main.rkt" "../../rackmac-slides/main.rkt")

(test-case "bullets in the fonts of signs"
  (define (sign s font) (call-with-values (lambda () (plain-bullet s font)) (lambda (text font) text)))
  (check-equal? (sign "n" "Monotype Sorts") "\u25A0")
  (check-equal? (sign "\uF076" "Zapf Dingbats") "\u2756")
  (check-equal? (sign "\uF0FC" "Wingdings") "\u2713")
  (check-equal? (sign "n" "Webdings") "\u2022")
  (check-equal? (sign "\u2022" "Arial") "\u2022"))

(define (read-file bytes) (read-presentation (open-presentation bytes)))
(define (read-shapes . shapes) (read-file (deck-file (list (sheet "sld" (string-append* shapes))))))
(define (first-slide v) (first (deck-slides (slides-view-deck v))))
(define (frames v) (slide-frames (first-slide v)))
(define (its f key) (hash-ref (frame-attrs f) key #f))
(define (paragraph f [i 0]) (list-ref (flow-doc-blocks (frame-content f)) i))
(define (mark f key [i 0]) (hash-ref (inline-marks (first (text-block-content (paragraph f i)))) key #f))
(define (losses v) (map flow-loss-what (slides-view-losses v)))
(define (near? a b) (< (abs (- a b)) 0.01))
(define (check-box f x y w h)
  (define r (frame-box f))
  (check-true (and (near? (rect-x r) x) (near? (rect-y r) y) (near? (rect-w r) w) (near? (rect-h r) h)) (format "~a" r)))

;; ---- what is read -----------------------------------------------------------------------------------

(test-case "a placeholder has its place and its look from the layout and the master"
  (define v (read-shapes (shape #:ph "type=\"title\"" #:body (words "Plan"))
                         (shape #:ph "idx=\"7\"" #:body "<a:bodyPr/><a:p><a:r><a:t>One</a:t></a:r></a:p><a:p><a:pPr lvl=\"1\"/><a:r><a:rPr b=\"1\"/><a:t>Two</a:t></a:r></a:p>")))
  (define-values (title body) (apply values (frames v)))
  (check-equal? (map frame-kind (frames v)) '(title body))
  (check-box title 40 20 880 80)
  (check-box body 40 140 400 300)
  (check-equal? (its title 'anchor) 'middle)
  (check-equal? (hash-ref (node-attrs (paragraph title)) 'align) 'center)
  (check-equal? (mark title 'size) 44.0)
  (check-equal? (mark title 'font) "Georgia")
  (check-equal? (mark body 'size) 20.0 "the layout's size is over the master's")
  (check-equal? (mark body 'size 1) 24.0)
  (check-true (mark body 'bold 1))
  (check-equal? (vector-ref (hash-ref (node-attrs (paragraph body)) 'bullet) 0) "\u2022")
  (check-equal? (vector-ref (hash-ref (node-attrs (paragraph body 1)) 'bullet) 0) "1.")
  (check-equal? (slide-title (first-slide v)) "Plan")
  (check-equal? (slide-text (first-slide v)) "Plan\nOne\nTwo")
  (check-equal? (losses v) '()))

(test-case "the background and the shapes of the master are under a slide, and no text of it"
  (define s (first-slide (read-shapes)))
  (check-equal? (hash-ref (slide-attrs s) 'background) "#ffffff")
  (check-equal? (length (hash-ref (slide-attrs s) 'under)) 1)
  (check-equal? (its (first (hash-ref (slide-attrs s) 'under)) 'fill) "#112233")
  (check-equal? (slide-text s) ""))

(test-case "colours are worked out"
  (define (fill-of color)
    (its (first (frames (read-shapes (shape #:look (string-append (box 0 0 10 10) (rect-form "rect") "<a:solidFill>" color "</a:solidFill>"))))) 'fill))
  (check-equal? (fill-of "<a:schemeClr val=\"accent1\"/>") "#336699")
  (check-equal? (fill-of "<a:srgbClr val=\"FF0000\"><a:alpha val=\"50000\"/></a:srgbClr>") "#80ff0000")
  (check-equal? (fill-of "<a:srgbClr val=\"808080\"><a:lumMod val=\"50000\"/></a:srgbClr>") "#404040")
  (check-equal? (fill-of "<a:srgbClr val=\"000000\"><a:lumMod val=\"50000\"/><a:lumOff val=\"50000\"/></a:srgbClr>") "#808080")
  (check-equal? (fill-of "<a:srgbClr val=\"0000FF\"><a:tint val=\"100000\"/></a:srgbClr>") "#0000ff")
  (check-equal? (fill-of "<a:srgbClr val=\"808080\"><a:shade val=\"50000\"/></a:srgbClr>") "#5c5c5c" "half as much light")
  (check-equal? (fill-of "<a:srgbClr val=\"808080\"><a:gamma/><a:shade val=\"50000\"/><a:invGamma/></a:srgbClr>") "#404040" "half the numbers"))

(test-case "a gradient, a line with dashes and an arrow, and a shape's style"
  (define v (read-shapes
             (shape #:look (string-append (box 0 0 10 10) (rect-form "rect") "<a:gradFill><a:gsLst><a:gs pos=\"100000\"><a:srgbClr val=\"FFFFFF\"/></a:gs><a:gs pos=\"0\"><a:srgbClr val=\"000000\"/></a:gs></a:gsLst><a:lin ang=\"5400000\"/></a:gradFill>"))
             (shape #:look (string-append (box 0 0 10 0) (rect-form "line") "<a:ln w=\"25400\">" (solid "FF0000") "<a:prstDash val=\"dash\"/><a:tailEnd type=\"triangle\"/></a:ln>"))
             (shape #:look (string-append (box 0 0 10 10) (rect-form "ellipse")) #:body (words "x")
                    #:style "<p:style><a:lnRef idx=\"1\"><a:srgbClr val=\"00FF00\"/></a:lnRef><a:fillRef idx=\"1\"><a:schemeClr val=\"accent1\"/></a:fillRef><a:fontRef idx=\"minor\"><a:schemeClr val=\"lt1\"/></a:fontRef></p:style>")))
  (define-values (gradient line styled) (apply values (frames v)))
  (check-equal? (its gradient 'fill) '(linear 90.0 ((0.0 . "#000000") (1.0 . "#ffffff"))))
  (check-equal? (its line 'line) (vector 2.0 "#ff0000" 'dash #f #t))
  (check-false (its line 'fill))
  (check-equal? (its styled 'fill) "#336699")
  (check-equal? (vector-ref (its styled 'line) 1) "#00ff00")
  (check-equal? (mark styled 'color) "#ffffff"))

(test-case "a group scales, turns and mirrors what is in it"
  (define (in-group xfrm)
    (first (frames (read-shapes (format "<p:grpSp><p:nvGrpSpPr/><p:grpSpPr>~a</p:grpSpPr>~a</p:grpSp>" xfrm
                                        (shape #:look (string-append (box 0 0 10 10) (rect-form "rect") (solid "FF0000"))))))))
  (define (group turn) (format "<a:xfrm~a><a:off x=\"~a\" y=\"0\"/><a:ext cx=\"~a\" cy=\"~a\"/><a:chOff x=\"0\" y=\"0\"/><a:chExt cx=\"~a\" cy=\"~a\"/></a:xfrm>" turn (* 12700 100) (* 12700 200) (* 12700 200) (* 12700 100) (* 12700 100)))
  (check-box (in-group (group "")) 100 0 20 20)
  (check-box (in-group (group " flipH=\"1\"")) 280 0 20 20)
  (check-box (in-group (group " rot=\"10800000\"")) 280 180 20 20))

(define (near-all? as bs) (andmap near? as bs))

(test-case "the words of a turned shape are turned with it, round the middle of their room"
  (define v (read-shapes (shape #:look (string-append (box 100 100 200 40 " rot=\"5400000\"") (rect-form "rect")) #:body (words "Side"))
                         (shape #:look (string-append (box 0 0 200 40) (rect-form "rect")) #:body "<a:bodyPr vert=\"vert270\"/><a:p><a:r><a:t>Up</a:t></a:r></a:p>")
                         (shape #:look (string-append (box 0 0 200 40) (rect-form "rect")) #:body (words "Level"))))
  (define-values (side up level) (apply values (frames v)))
  (check-equal? (losses v) '())
  (check-equal? (its side 'turn) '(90.0 #f #f))
  (check-equal? (its side 'text-turn) 90.0)
  (check-true (near-all? (its side 'text-box) '(7.2 3.6 185.6 32.8)) "as wide as the shape is before it is turned")
  (check-equal? (its up 'text-turn) 270)
  (check-true (near-all? (its up 'text-box) '(83.6 -72.8 32.8 185.6)) "as wide as the shape is high")
  (check-false (its level 'text-turn))
  (check-false (its level 'turn)))

(define (with-picture shapes #:more [more '()] #:rels [rels '()])
  (read-file (deck-file (list (sheet "sld" shapes)) #:rels (cons '("p" "image" "../media/a.png") rels) #:more (cons (cons "ppt/media/a.png" small-png) more))))
;; what says its size: 4 by 2 pixels, 96 to an inch
(define small-png (bytes-append #"\211PNG\r\n\32\n\0\0\0\rIHDR\0\0\0\4\0\0\0\2\b\2\0\0\0\0\0\0\0" #"\0\0\0\0IEND\0\0\0\0"))
(define (picture-fill inside) (format "<a:blipFill><a:blip r:embed=\"p\">~a</a:blip>~a</a:blipFill>" (car inside) (cdr inside)))

(test-case "a picture that fills a shape: repeated, faded, in two colours, and with room beside it"
  (define (how inside) (fourth (its (first (frames (with-picture (shape #:look (string-append (box 0 0 100 100) (rect-form "ellipse") (picture-fill inside)))))) 'fill)))
  (define tiled (hash-ref (how '("" . "<a:tile tx=\"12700\" ty=\"0\" sx=\"200000\" sy=\"100000\" algn=\"ctr\"/>")) 'tile))
  (check-true (near-all? (take tiled 4) '(1.0 0.0 6.0 1.5)))
  (check-equal? (fifth tiled) "ctr")
  (check-equal? (how '("<a:alphaModFix amt=\"40000\"/>" . "<a:stretch><a:fillRect/></a:stretch>")) (hasheq 'opacity 0.4))
  (check-equal? (hash-ref (how (cons (string-append "<a:duotone><a:srgbClr val=\"000000\"/><a:srgbClr val=\"FF0000\"/></a:duotone>") "")) 'colors) '("#000000" "#ff0000"))
  (define light (hash-ref (how '("<a:lum bright=\"70000\" contrast=\"-70000\"/>" . "")) 'levels))
  (check-true (near-all? (list (car light) (cdr light)) '(0.35 0.3)))
  (define (change alpha) (format "<a:clrChange><a:clrFrom><a:srgbClr val=\"FFFFFF\"/></a:clrFrom><a:clrTo><a:srgbClr val=\"FFFFFF\"><a:alpha val=\"~a\"/></a:srgbClr></a:clrTo></a:clrChange>" alpha))
  (check-equal? (how (cons (change 0) "")) (hasheq 'clear "#ffffff"))
  (check-equal? (how (cons (change 100000) "")) (hasheq))
  (check-equal? (how '("" . "<a:stretch><a:fillRect t=\"25000\" b=\"-10000\"/></a:stretch>")) (hasheq 'into '(0.0 0.25 0.0 -0.1)))
  (check-true (near-all? (hash-ref (how '("" . "<a:srcRect l=\"-50000\" r=\"-50000\"/><a:stretch><a:fillRect/></a:stretch>")) 'into) '(0.25 0.0 0.25 0.0)) "less than nothing is cut off"))

(test-case "a gradient is mirrored and turned with its shape, unless the file says otherwise"
  (define (way turn [attributes ""])
    (second (its (first (frames (read-shapes (shape #:look (string-append (box 0 0 10 10 turn) (rect-form "rect") "<a:gradFill" attributes "><a:gsLst><a:gs pos=\"0\"><a:srgbClr val=\"000000\"/></a:gs>"
                                                                          "<a:gs pos=\"100000\"><a:srgbClr val=\"FFFFFF\"/></a:gs></a:gsLst><a:lin ang=\"2700000\"/></a:gradFill>"))))) 'fill)))
  (check-equal? (map way '("" " flipH=\"1\"" " flipV=\"1\"" " rot=\"5400000\"" " rot=\"5400000\" flipH=\"1\"")) '(45.0 135.0 315.0 135.0 225.0))
  (check-equal? (way " flipV=\"1\"" " rotWithShape=\"0\"") 45.0))

(test-case "a shape filled with what the slide has there, whatever its style says"
  (define e (string-replace (shape #:look (string-append (box 0 0 9 9) (rect-form "rect") (solid "FF0000"))) "<p:sp>" "<p:sp useBgFill=\"1\">"))
  (check-equal? (its (first (frames (read-shapes e))) 'fill) '(ground)))

(test-case "a shape's own style goes before what its layout says"
  (define style "<p:style><a:lnRef idx=\"0\"/><a:fillRef idx=\"1\"><a:srgbClr val=\"00FF00\"/></a:fillRef></p:style>")
  (check-equal? (its (first (frames (read-shapes (shape #:look (string-append (box 0 0 9 9) (rect-form "rect")) #:style style)))) 'fill) "#00ff00")
  (check-equal? (its (first (frames (read-shapes (shape #:look (string-append (box 0 0 9 9) (rect-form "rect") (solid "0000FF")) #:style style)))) 'fill) "#0000ff"))

(define diagram-frame
  (string-append "<p:graphicFrame><p:nvGraphicFramePr/><p:xfrm><a:off x=\"1270000\" y=\"0\"/><a:ext cx=\"2540000\" cy=\"1270000\"/></p:xfrm><a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/diagram\">"
                 "<dgm:relIds xmlns:dgm=\"http://schemas.openxmlformats.org/drawingml/2006/diagram\" r:dm=\"d\"/></a:graphicData></a:graphic></p:graphicFrame>"))
(define (diagram drawing)
  (define (point id text) (format "<dgm:pt modelId=\"~a\"><dgm:t><a:bodyPr/><a:p><a:r><a:rPr><a:solidFill><a:srgbClr val=\"FFFFFF\"/></a:solidFill></a:rPr><a:t>~a</a:t></a:r></a:p></dgm:t></dgm:pt>" id text))
  (define (under from to at) (format "<dgm:cxn modelId=\"c~a\" srcId=\"~a\" destId=\"~a\" srcOrd=\"~a\" destOrd=\"0\"/>" to from to at))
  (with-picture diagram-frame
    #:rels '(("d" "diagramData" "../diagrams/data1.xml") ("w" "diagramDrawing" "../diagrams/drawing1.xml"))
    #:more (list (cons "ppt/diagrams/data1.xml"
                       (string-append "<dgm:dataModel xmlns:dgm=\"http://schemas.openxmlformats.org/drawingml/2006/diagram\" " spaces "><dgm:ptLst><dgm:pt modelId=\"0\" type=\"doc\"/>" (point 1 "Second") (point 2 "First") (point 3 "Below")
                                      "</dgm:ptLst><dgm:cxnLst>" (under 0 1 1) (under 0 2 0) (under 2 3 0) (under 3 2 0)
                                      "</dgm:cxnLst><dgm:extLst><a:ext uri=\"x\"><dsp:dataModelExt xmlns:dsp=\"http://schemas.microsoft.com/office/drawing/2008/diagram\" relId=\"w\"/></a:ext></dgm:extLst></dgm:dataModel>"))
                 (cons "ppt/diagrams/drawing1.xml"
                       (string-append "<dsp:drawing xmlns:dsp=\"http://schemas.microsoft.com/office/drawing/2008/diagram\" " spaces "><dsp:spTree><dsp:nvGrpSpPr/><dsp:grpSpPr/>" drawing "</dsp:spTree></dsp:drawing>")))))

(test-case "a diagram without a drawing is a list of its words, deeper ones further in"
  (define v (diagram ""))
  (check-equal? (losses v) '(diagram))
  (check-equal? (slide-text (first-slide v)) "First\nBelow\nSecond")
  (define list-of-words (first (frames v)))
  (check-box list-of-words 100 0 200 100)
  (check-true (< (hash-ref (node-attrs (paragraph list-of-words 0)) 'margin) (hash-ref (node-attrs (paragraph list-of-words 1)) 'margin)))
  (check-equal? (mark list-of-words 'color) "#000000" "not white, which was meant for a coloured shape"))

(test-case "the words of a shape in a diagram are where its drawing says"
  (define v
    (diagram (string-append "<dsp:sp modelId=\"a\"><dsp:nvSpPr><dsp:cNvPr id=\"0\" name=\"\"/><dsp:cNvSpPr/></dsp:nvSpPr><dsp:spPr>" (box 10 10 100 50 " rot=\"10800000\"") (rect-form "rect") (solid "FF0000") "</dsp:spPr>"
                            "<dsp:txBody><a:bodyPr lIns=\"0\" tIns=\"0\" rIns=\"0\" bIns=\"0\"/><a:p><a:r><a:t>Here</a:t></a:r></a:p></dsp:txBody><dsp:txXfrm>"
                            "<a:off x=\"254000\" y=\"254000\"/><a:ext cx=\"508000\" cy=\"127000\"/></dsp:txXfrm></dsp:sp>")))
  (check-equal? (losses v) '())
  (define f (first (frames v)))
  (check-box f 110 10 100 50)
  (check-true (near-all? (its f 'text-box) '(10.0 10.0 40.0 10.0)))
  (check-false (its f 'text-turn) "the shape stands on its head and the words do not"))

(test-case "tables: spans, the usual style without its description, and what a cell says itself"
  (define (tc s #:is [is ""] #:look [look ""]) (format "<a:tc ~a><a:txBody>~a</a:txBody><a:tcPr>~a</a:tcPr></a:tc>" is (words s) look))
  (define v
    (read-shapes
     (format (string-append "<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id=\"4\" name=\"T\"/><p:nvPr/></p:nvGraphicFramePr><p:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"2540000\" cy=\"1270000\"/></p:xfrm>"
                            "<a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/table\"><a:tbl><a:tblPr firstRow=\"1\" bandRow=\"1\"><a:tableStyleId>{5C22544A-7EE6-4342-B048-85BDC9FD1C3A}</a:tableStyleId></a:tblPr>"
                            "<a:tblGrid><a:gridCol w=\"1270000\"/><a:gridCol w=\"1270000\"/></a:tblGrid><a:tr h=\"508000\">~a~a</a:tr><a:tr h=\"508000\">~a~a</a:tr></a:tbl></a:graphicData></a:graphic></p:graphicFrame>")
             (tc "Wide" #:is "gridSpan=\"2\"") (tc "" #:is "hMerge=\"1\"") (tc "a") (tc "b" #:look (solid "ABCDEF")))))
  (define t (paragraph (first (frames v))))
  (check-equal? (hash-ref (node-attrs t) 'widths) '(100.0 100.0))
  (define cells (map row-cells (table-rows t)))
  (check-equal? (map length cells) '(1 2))
  (check-equal? (cell-colspan (first (first cells))) 2)
  (check-equal? (hash-ref (cell-attrs (first (first cells))) 'fill) "#336699")
  (check-equal? (hash-ref (cell-attrs (second (second cells))) 'fill) "#abcdef")
  (define header (first (text-block-content (first (cell-children (first (first cells)))))))
  (check-equal? (hash-ref (inline-marks header) 'color) "#ffffff")
  (check-true (hash-ref (inline-marks header) 'bold))
  (check-equal? (slide-text (first-slide v)) "Wide\na\nb"))

(define png #"\211PNG\r\n\32\nnot really")
(define (picture id [crop ""])
  (format "<p:pic><p:nvPicPr><p:cNvPr id=\"5\" name=\"P\" descr=\"A cat\"/><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed=\"~a\"/>~a</p:blipFill><p:spPr>~a</p:spPr></p:pic>" id crop (box 10 10 50 50)))
(test-case "pictures, and what is no picture that can be shown"
  (define v
    (read-file (deck-file (list (sheet "sld" (string-append (picture "p1" "<a:srcRect l=\"25000\"/>") (picture "p2") (picture "p3"))))
                          #:rels '(("p1" "image" "../media/a.png") ("p2" "image" "../media/b.emf") ("p3" "image" "http://example.com/x.png" #t))
                          #:more (list (cons "ppt/media/a.png" png) (cons "ppt/media/b.emf" #"\1\0\0\0")))))
  (define all (frames v))
  (check-equal? (map frame-kind all) '(image shape shape))
  (check-equal? (its (first all) 'crop) '(0.25 0.0 0.0 0.0))
  (check-equal? (its (first all) 'alt) "A cat")
  (check-equal? (its (second all) 'instead) "A cat")
  (check-equal? (hash-ref (deck-meta (slides-view-deck v)) 'pictures) (hash "ppt/media/a.png" png))
  (check-equal? (losses v) '(picture picture)))

(test-case "the picture of another program's object is in a drawing beside the slide"
  (define (object id)
    (format (string-append "<p:graphicFrame><p:nvGraphicFramePr/><p:xfrm><a:off x=\"127000\" y=\"0\"/><a:ext cx=\"127000\" cy=\"127000\"/></p:xfrm><a:graphic>"
                           "<a:graphicData uri=\"http://schemas.openxmlformats.org/presentationml/2006/ole\"><p:oleObj spid=\"~a\" name=\"Chart\"/></a:graphicData></a:graphic></p:graphicFrame>") id))
  (define drawing
    (string-append "<xml xmlns:v=\"urn:schemas-microsoft-com:vml\" xmlns:o=\"urn:schemas-microsoft-com:office:office\"><v:group>"
                   "<v:shape id=\"_x0000_s7\"><v:imagedata o:relid=\"rId1\"/></v:shape></v:group></xml>"))
  (define v
    (read-file (deck-file (list (sheet "sld" (string-append (object "_x0000_s7") (object "_x0000_s8"))))
                          #:rels '(("v" "vmlDrawing" "../drawings/d.vml"))
                          #:more (list (cons "ppt/drawings/d.vml" drawing) (cons "ppt/media/a.png" png)
                                       (cons "ppt/drawings/_rels/d.vml.rels" "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/image\" Target=\"../media/a.png\"/></Relationships>")))))
  (define all (frames v))
  (check-equal? (map frame-kind all) '(image shape))
  (check-equal? (frame-content (first all)) "ppt/media/a.png")
  (check-true (pair? (its (first all) 'outline)))
  (check-equal? (its (second all) 'instead) "Object"))

(test-case "a chart is said to be left out, and an older program's version is taken where there is one"
  (define (graphic uri inside) (format "<p:graphicFrame><p:nvGraphicFramePr/><p:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"127000\" cy=\"127000\"/></p:xfrm><a:graphic><a:graphicData uri=\"~a\">~a</a:graphicData></a:graphic></p:graphicFrame>" uri inside))
  (define v (read-shapes (graphic "http://schemas.openxmlformats.org/drawingml/2006/chart" "")
                         (format "<mc:AlternateContent><mc:Choice Requires=\"x\">~a</mc:Choice><mc:Fallback>~a</mc:Fallback></mc:AlternateContent>"
                                 (shape #:look (box 0 0 9 9) #:body (words "new")) (shape #:look (box 0 0 9 9) #:body (words "old")))))
  (check-equal? (losses v) '(chart))
  (check-equal? (slide-text (first-slide v)) "old"))

(test-case "a chart is read, and one that is no use says so in its place"
  (define frame
    (string-append "<p:graphicFrame><p:nvGraphicFramePr/><p:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"127000\" cy=\"127000\"/></p:xfrm><a:graphic>"
                   "<a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/chart\">"
                   "<c:chart xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\" r:id=\"c\"/></a:graphicData></a:graphic></p:graphicFrame>"))
  (define (with-chart xml) (read-file (deck-file (list (sheet "sld" frame)) #:rels '(("c" "chart" "../charts/chart1.xml")) #:more (list (cons "ppt/charts/chart1.xml" xml)))))
  (define (its v key) (hash-ref (frame-attrs (first (slide-frames (first-slide v)))) key #f))
  (define good (with-chart bar-chart))
  (check-pred chart? (its good 'chart))
  (check-regexp-match #rx"Sales" (its good 'alt))
  (check-equal? (losses good) '())
  (define bad (with-chart "<c:chartSpace xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\"/>"))
  (check-false (its bad 'chart))
  (check-pred string? (its bad 'instead))
  (check-equal? (losses bad) '(chart)))

(test-case "notes, links, numbers of slides and breaks"
  (define v
    (read-file
     (deck-file
      (list (sheet "sld" (shape #:look (box 0 0 99 99)
                                #:body (string-append "<a:bodyPr/><a:p><a:r><a:rPr><a:hlinkClick r:id=\"w\"/></a:rPr><a:t>site</a:t></a:r><a:br/><a:fld type=\"slidenum\"><a:t>9</a:t></a:fld></a:p>"))))
      #:rels '(("w" "hyperlink" "https://example.com/" #t) ("n" "notesSlide" "../notesSlides/n1.xml"))
      #:more (list (cons "ppt/notesSlides/n1.xml" (sheet "notes" (string-append (shape #:ph "type=\"sldImg\"") (shape #:ph "type=\"body\" idx=\"1\"" #:body (words "Say hello")))))))))
  (define f (first (frames v)))
  (check-equal? (mark f 'link) "https://example.com/")
  (check-equal? (mark f 'color) "#0000ee")
  (check-equal? (flow-text (frame-content f)) "site\n1")
  (check-equal? (flow-text (slide-notes (first-slide v))) "Say hello"))

(test-case "a shape that the file draws itself, with formulas"
  (define v
    (read-shapes (shape #:look (string-append (box 0 0 100 50) "<a:custGeom><a:avLst/><a:gdLst><a:gd name=\"half\" fmla=\"*/ w 1 2\"/></a:gdLst><a:pathLst><a:path>"
                                              "<a:moveTo><a:pt x=\"0\" y=\"0\"/></a:moveTo><a:lnTo><a:pt x=\"half\" y=\"b\"/></a:lnTo><a:arcTo wR=\"wd2\" hR=\"hd2\" stAng=\"cd4\" swAng=\"-5400000\"/><a:close/></a:path></a:pathLst></a:custGeom>" (solid "00FF00")))))
  (define steps (its (first (frames v)) 'outline))
  (check-equal? (map car steps) '(move line curve close))
  (check-true (and (near? (second (second steps)) 50) (near? (third (second steps)) 50)))
  (check-true (and (near? (sixth (third steps)) 100) (near? (seventh (third steps)) 25))))

(test-case "the lens and the empty presentation"
  (define p (open-presentation (deck-file (list (sheet "sld" "")))))
  (check-equal? (presentation-count p) 1)
  (check-true (slides-view? (slides-lens-get pptx-slides-lens p)))
  (check-equal? (deck-slides (slides-view-deck (read-file (empty-presentation-bytes)))) '()))

;; ---- files that are wrong, or mean harm -------------------------------------------------------------

(test-case "what is no .pptx file is refused in words"
  (check-exn #rx"not a [.]pptx file" (lambda () (open-presentation #"hello")))
  (check-exn #rx"not a [.]pptx file" (lambda () (open-presentation (zipped (list (cons "a.txt" "x"))))))
  (check-exn #rx"password" (lambda () (open-presentation (bytes-append #"\320\317\21\340\241\261\32\341" (make-bytes 100)))))
  (check-exn #rx"same name" (lambda () (open-presentation (zipped (list (cons "a" "x") (cons "A" "y")))))))

(test-case "a damaged slide leaves the others"
  (define v (read-file (deck-file (list "<p:sld" (sheet "sld" (shape #:look (box 0 0 9 9) #:body (words "fine")))))))
  (check-equal? (map slide-text (deck-slides (slides-view-deck v))) '("" "fine"))
  (check-equal? (map flow-loss-node (slides-view-losses v)) '(1)))

(test-case "a slide that declares entities is refused, and one nested too deeply"
  (define bomb (string-append "<!DOCTYPE a [<!ENTITY b \"bbbb\">]>" (sheet "sld" "&b;")))
  (check-equal? (losses (read-file (deck-file (list bomb)))) '(slide))
  (define deep (sheet "sld" (string-append (string-append* (make-list 600 "<p:grpSp>")) (string-append* (make-list 600 "</p:grpSp>")))))
  (check-equal? (losses (read-file (deck-file (list deep)))) '(slide)))

(test-case "numbers that make no sense do no harm"
  (define v
    (read-shapes (shape #:look (string-append "<a:xfrm rot=\"99999999999\"><a:off x=\"-999999999999999\" y=\"1e99\"/><a:ext cx=\"999999999999999\" cy=\"-5\"/></a:xfrm>" (rect-form "star5" "<a:gd name=\"adj\" fmla=\"val -999999\"/>") (solid "zzz"))
                        #:body "<a:bodyPr lIns=\"abc\"/><a:p><a:pPr lvl=\"77\" marL=\"-9\"/><a:r><a:rPr sz=\"-100\"/><a:t>x</a:t></a:r></a:p>")
                 (shape #:look (string-append (box 0 0 0 0) (rect-form "wedgeRectCallout") (solid "FF0000")))
                 (shape #:look (string-append (box 0 0 0 0) (rect-form "noSuchShape") (solid "FF0000")))))
  (check-equal? (length (frames v)) 3)
  (check-equal? (losses v) '(shape))
  (check-true (<= 0 (first (its (first (frames v)) 'turn)) 360)))

(test-case "every shape that has a name here has an outline that can be drawn"
  (define names
    '("rect" "roundRect" "flowChartTerminator" "round1Rect" "round2SameRect" "round2DiagRect" "snip1Rect" "snip2SameRect" "snip2DiagRect" "octagon" "plaque" "foldedCorner" "ellipse" "triangle"
      "flowChartMerge" "rtTriangle" "diamond" "parallelogram" "trapezoid" "flowChartManualOperation" "flowChartManualInput" "hexagon" "pentagon" "heptagon" "decagon" "dodecagon" "star4" "star5"
      "star6" "star8" "star32" "irregularSeal1" "homePlate" "flowChartOffpageConnector" "chevron" "rightArrow" "leftArrow" "leftRightArrow" "downArrow" "upArrow" "upDownArrow" "plus" "mathPlus"
      "mathMinus" "corner" "halfFrame" "frame" "bevel" "donut" "pie" "pieWedge" "chord" "arc" "blockArc" "teardrop" "can" "flowChartDelay" "flowChartDocument" "heart" "cloud" "wedgeRectCallout"
      "wedgeRoundRectCallout" "wedgeEllipseCallout" "leftBracket" "rightBracket" "leftBrace" "rightBrace" "bracketPair" "bracePair" "line" "lineInv" "bentConnector2" "bentConnector3"
      "bentConnector4" "bentConnector5" "curvedConnector2" "curvedConnector3" "cube" "rightArrowCallout" "leftArrowCallout" "downArrowCallout" "upArrowCallout" "leftUpArrow" "bentUpArrow"
      "bentArrow" "curvedDownArrow" "curvedUpArrow" "curvedRightArrow" "curvedLeftArrow" "sun" "moon" "smileyFace" "lightningBolt" "mathEqual" "snipRoundRect" "flowChartPunchedCard"
      "flowChartPunchedTape" "flowChartMagneticTape" "flowChartOr" "flowChartSummingJunction" "flowChartMultidocument" "verticalScroll" "horizontalScroll" "borderCallout1" "borderCallout2"
      "borderCallout3"))
  (define v (apply read-shapes (for/list ([n (in-list names)]) (shape #:look (string-append (box 0 0 120 60) (rect-form n) (solid "FF0000") "<a:ln w=\"12700\">" (solid "0000FF") "</a:ln>")))))
  (check-equal? (losses v) '())
  (for ([f (in-list (frames v))] [n (in-list names)])
    (define steps (its f 'outline))
    (check-equal? (car (first steps)) 'move n)
    (check-true (for*/and ([s (in-list steps)] [x (in-list (cdr s))]) (rational? x)) n)))
