#lang racket/base
;; Moving things on a slide and making them another size, putting another picture there, and typing in a table's cells. The files are made here.
(require rackunit racket/list racket/string
         "../main.rkt" "../edit.rkt" "../file.rkt" "../objects.rkt" "../../rackmac-docx/office-file.rkt" "../../rackmac-docx/xml.rkt" "../../rackmac-slides/main.rkt" "../../rackmac-flow/main.rkt"
         "build.rkt" "deck.rkt")

(define (group . inside)
  (string-append "<p:grpSp><p:nvGrpSpPr><p:cNvPr id=\"20\" name=\"G\"/></p:nvGrpSpPr><p:grpSpPr><a:xfrm><a:off x=\"1270000\" y=\"1270000\"/><a:ext cx=\"2540000\" cy=\"1270000\"/><a:chOff x=\"0\" y=\"0\"/>"
                 "<a:chExt cx=\"1270000\" cy=\"635000\"/></a:xfrm></p:grpSpPr>" (string-append* inside) "</p:grpSp>"))
(define (pic at #:attrs [attrs ""] #:locks [locks "<a:picLocks noChangeAspect=\"1\"/>"])
  (string-append "<p:pic><p:nvPicPr><p:cNvPr id=\"7\" name=\"P\" descr=\"An old tree\"/><p:cNvPicPr>" locks "</p:cNvPicPr><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed=\"p\" cstate=\"print\"><a:extLst/></a:blip>"
                 "<a:srcRect l=\"50000\"/><a:stretch><a:fillRect/></a:stretch></p:blipFill><p:spPr>" at "<a:prstGeom prst=\"rect\"/></p:spPr></p:pic>"))
(define line "<p:cxnSp><p:nvCxnSpPr><p:cNvPr id=\"8\" name=\"L\"/><p:cNvCxnSpPr><a:stCxn id=\"2\" idx=\"1\"/></p:cNvCxnSpPr><p:nvPr/></p:nvCxnSpPr><p:spPr><a:xfrm flipV=\"1\"><a:off x=\"0\" y=\"6350000\"/><a:ext cx=\"1270000\" cy=\"0\"/></a:xfrm></p:spPr></p:cxnSp>")
(define (cell s [attrs ""]) (format "<a:tc~a><a:txBody><a:bodyPr/><a:lstStyle/><a:p><a:r><a:t>~a</a:t></a:r></a:p></a:txBody><a:tcPr/></a:tc>" attrs s))
(define grid
  (string-append "<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id=\"9\" name=\"T\"/><p:cNvGraphicFramePr/><p:nvPr/></p:nvGraphicFramePr><p:xfrm><a:off x=\"1270000\" y=\"2540000\"/><a:ext cx=\"2540000\" cy=\"1270000\"/></p:xfrm><a:graphic>"
                 "<a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/table\"><a:tbl><a:tblPr/><a:tblGrid><a:gridCol w=\"1270000\"/><a:gridCol w=\"1270000\"/></a:tblGrid>"
                 "<a:tr h=\"635000\">" (cell "North" " gridSpan=\"2\"") (cell "" " hMerge=\"1\"") "</a:tr><a:tr h=\"635000\">" (cell "7") (cell "") "</a:tr></a:tbl></a:graphicData></a:graphic></p:graphicFrame>"))
(define kept-out "<mc:AlternateContent><mc:Choice Requires=\"x\"/><mc:Fallback>~a</mc:Fallback></mc:AlternateContent>")
(define p
  (presentation-with (open-presentation deck-bytes)
                     (hash (slide-name 3) (string->bytes/utf-8 (sld (title "Third")                                                   ; 2
                                                                    (shape #:look (string-append (box 100 100 200 100) (rect-form "rect")) #:body (words "Box"))     ; 3
                                                                    (pic (box 300 100 200 200))                                             ; 4
                                                                    line grid                                                               ; 5, 6
                                                                    (group (shape #:look (box 0 0 50 50) #:body (words "In")) (pic (box 50 0 50 50)))        ; 7
                                                                    (shape #:look (box 0 0 100 100 " rot=\"5400000\"") #:name "Turned")            ; 8
                                                                    (format kept-out (shape #:look (box 5 5 5 5)))                               ; 9
                                                                    (string-replace (shape #:look (box 5 5 5 5)) "<p:cNvSpPr/>" "<p:cNvSpPr><a:spLocks noMove=\"1\"/></p:cNvSpPr>"))))))      ; 10
(check-whole p "the file of these tests")

(define (slide-of q) (findf (lambda (s) (equal? (hash-ref (slide-attrs s) 'part) (slide-name 3))) (deck-slides (deck-of q))))
(define (movables q) (hash-ref (slide-attrs (slide-of q)) 'movables))
(define (thing q i) (findf (lambda (m) (equal? (movable-place m) (list i))) (movables q)))
(define (at q i) (list-ref (x-elements (first-named (first-named (tree q (slide-name 3)) "cSld") "spTree")) i))
(define (moved q i b) (saved (with-slide-box q (slide-name 3) (thing q i) b)))
(define (box-of q i) (movable-box (thing q i)))
(define (frame-at q place) (findf (lambda (f) (equal? (hash-ref (frame-attrs f) 'place #f) place)) (slide-frames (slide-of q))))

(test-case "what can be moved: what stands on the slide itself, but nothing that is locked or there twice"
  (check-equal? (map movable-place (movables p)) '((2) (3) (4) (5) (6) (7) (8)))
  (check-equal? (map movable-resize? (movables p)) '(#t #t #t #t #t #t #f))
  (check-equal? (map movable-ratio? (movables p)) '(#f #f #t #f #f #f #f))
  (check-equal? (box-of p 3) (rect 100.0 100.0 200.0 100.0))
  (check-equal? (box-of p 2) (rect 40.0 20.0 880.0 80.0) "a placeholder's is its layout's"))

(test-case "a shape is moved and made larger, and nothing else is touched"
  (define q (moved p 3 (rect 110.5 90 200.0 100.0)))
  (check-equal? (box-of q 3) (rect 110.5 90.0 200.0 100.0))
  (check-equal? (x-attr (first-named (first-named (first-named (at q 3) "spPr") "xfrm") "off") 'x) "1403350")
  (check-equal? (remove (at p 3) (map (lambda (i) (at p i)) (range 11))) (remove (at q 3) (map (lambda (i) (at q i)) (range 11))))
  (check-whole q "moved")
  (check-equal? (box-of (moved q 3 (rect 1/3 0 10 20)) 3) (rect (/ 4233 12700.0) 0 10.0 20.0) "in whole units")
  (check-equal? (with-slide-box p (slide-name 3) (thing p 3) (box-of p 3)) p "to where it is")
  (check-exn #rx"changed since" (lambda () (with-slide-box q (slide-name 3) (thing p 3) (rect 0 0 10 10)))))

(test-case "a placeholder gets a box of its own, a turned shape stays turned, a line leaves its shapes"
  (define q (moved p 2 (rect 0 0 500 60)))
  (check-equal? (box-of q 2) (rect 0 0 500.0 60.0))
  (check-whole q "a title moved")
  (define turned (moved p 8 (rect 10 0.0 100.0 100.0)))
  (check-equal? (movable-degrees (thing turned 8)) 90.0)
  (define l (moved p 5 (rect 0.0 400 100.0 0.0)))
  (check-true (movable-flip-v? (thing l 5)))
  (check-equal? (all-in (at l 5) "stCxn") '())
  (check-whole l "a line moved"))

(test-case "a group takes along what is in it"
  (define q (moved p 7 (rect 0 0 100 50)))
  (check-equal? (frame-box (frame-at p '(7 2))) (rect 100.0 100.0 100.0 100.0))
  (check-equal? (frame-box (frame-at q '(7 2))) (rect 0.0 0.0 50.0 50.0))
  (check-whole q "a group"))

(test-case "a table's columns and rows grow with it"
  (define q (moved p 6 (rect 100.0 200.0 400 150)))
  (check-equal? (map (lambda (e) (x-attr e 'w)) (all-in (at q 6) "gridCol")) '("2540000" "2540000"))
  (check-equal? (map (lambda (e) (x-attr e 'h)) (all-in (at q 6) "tr")) '("952500" "952500"))
  (check-whole q "a table"))

;; ---- cells --------------------------------------------------------------------------------------------

(define (cells q) (append-map row-cells (table-rows (first (flow-doc-blocks (frame-content (frame-at q '(6))))))))
(define (cell-says q key) (map (lambda (c) (hash-ref (cell-attrs c) key)) (cells q)))
(test-case "words are typed in a table's cells"
  (check-equal? (cell-says p 'words) '("North" "7" ""))
  (define places (cell-says p 'place))
  (define q (saved (with-slide-words p (slide-name 3) (second places) "7" "8\nmore")))
  (check-equal? (cell-says q 'words) '("North" "8\nmore" ""))
  (check-whole q "a cell")
  (define r (saved (with-slide-words q (slide-name 3) (third places) "" "New")))
  (check-equal? (cell-says r 'words) '("North" "8\nmore" "New"))
  (check-whole r "an empty cell")
  (check-exn #rx"changed since" (lambda () (with-slide-words p (slide-name 3) (second places) "9" "x")))
  (check-exn #rx"changed since" (lambda () (with-slide-words p (slide-name 3) '(6) "" "x")) "a table is no cell"))

;; ---- pictures -----------------------------------------------------------------------------------------

(define png (bytes-append #"\211PNG\r\n\32\n" #"rest"))
(define (replaced q place [bytes png]) (saved (with-slide-picture q (slide-name 3) place bytes '(400 . 200) (frame-box (frame-at q place)))))
(test-case "another picture comes in its place, as large as fits, and nothing of the old one stays on the slide"
  (check-true (hash-ref (frame-attrs (frame-at p '(4))) 'picture?))
  (define q (replaced p '(4)))
  (check-equal? (box-of q 4) (rect 300.0 150.0 200.0 100.0))
  (define blip (first (all-in (at q 4) "blip")))
  (check-equal? (map car (x-attrs blip)) '(r:embed))
  (check-equal? (all-in (at q 4) "srcRect") '())
  (check-false (x-attr (first (all-in (at q 4) "cNvPr")) 'descr))
  (check-equal? (bytes-of q "ppt/media/image2.png") png)
  (check-equal? (bytes-of q "ppt/media/image1.png") #"picture" "the other one on this slide, and slide 2, show it")
  (check-whole q "a picture")
  (define both (replaced q '(7 3)))
  (check-equal? (x-attr (first (all-in (at both 7) "ext")) 'cx) "2540000" "the group stays")
  (check-equal? (frame-box (frame-at both '(7 3))) (rect 200.0 125.0 100.0 50.0))
  (check-whole both "both"))
(test-case "the old picture leaves the file when nothing shows it any longer"
  (define alone (without-slide (replaced (replaced p '(4)) '(7 3)) (slide-name 2)))
  (check-false (bytes-of alone "ppt/media/image1.png"))
  (define again (replaced alone '(4) (bytes-append #"\377\330\377" #"photo")))
  (check-false (member "ppt/media/image2.png" (names again)))
  (check-whole again "a photo")
  (define changed (with-slide-picture p (slide-name 3) '(4) png '(400 . 200) (frame-box (frame-at p '(4)))))
  (define-values (undone _) (presentation-apply (presentation-difference changed p) changed))
  (check-true (equal? undone p) "taken back"))
(test-case "the old picture is nowhere in the file, nor what was said of it"
  (define one (presentation-with p (hash "ppt/slides/_rels/slide3.xml.rels" (string->bytes/utf-8 (relations '("rId1" "slideLayout" "../slideLayouts/slideLayout1.xml") '("p" "image" "../media/image9.png")))
                                         "ppt/media/image9.png" #"SECRETPICTURE")))
  (check-true (says? one "SECRETPICTURE"))
  (define q (replaced (replaced one '(4)) '(7 3)))
  (check-false (says? q "SECRETPICTURE"))
  (check-false (says? q "An old tree")))
(test-case "what is no picture is refused"
  (check-exn #rx"Only PNG" (lambda () (replaced p '(4) #"<svg/>")))
  (check-exn #rx"changed since" (lambda () (with-slide-picture p (slide-name 3) '(3) png '(1 . 1) (rect 0 0 1 1)))))
