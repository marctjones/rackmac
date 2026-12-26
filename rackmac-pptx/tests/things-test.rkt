#lang racket/base
;; Putting things on a slide, taking them from it, and which of them lies on top. The files are made here.
(require rackunit racket/list racket/match
         "../main.rkt" "../edit.rkt" "../file.rkt" "../things.rkt" "../../rackmac-docx/office-file.rkt" "../../rackmac-docx/xml.rkt" "../../rackmac-slides/main.rkt" "../../rackmac-flow/main.rkt"
         "build.rkt" "deck.rkt")

(define (nth-slide q n) (list-ref (deck-slides (deck-of q)) (sub1 n)))
(define (things q n) (hash-ref (slide-attrs (nth-slide q n)) 'things))
(define (tree-now q n) (first-named (first-named (tree q (slide-name n)) "cSld") "spTree"))
(define (drawn q n) (cddr (x-elements (tree-now q n))))
(define (names-of q n) (map (lambda (e) (x-attr (first (all-in e "cNvPr")) 'name)) (drawn q n)))
(define (frame-of q n) (last (slide-frames (nth-slide q n))))
(define (at f) (map (lambda (get) (/ (round (* 10 (get (frame-box f)))) 10)) (list rect-x rect-y rect-w rect-h)))
(define png #"\211PNG\r\n\32\nnew one")

;; ---- a new one ----------------------------------------------------------------------------------------

(test-case "a text box, shapes, a line, a table and a picture are put on a slide, on top of what is there"
  (for ([thing (list 'text-box 'line '(shape . "rect") '(shape . "ellipse") '(table 3 2) (list 'picture png '(400 . 200)))]
        [kind '("sp" "cxnSp" "sp" "sp" "graphicFrame" "pic")]
        [box '((320.0 255.5 320.0 29.1) (360.0 270.0 240.0 0.0) (399.0 216.0 162.0 108.0) (399.0 216.0 162.0 108.0) (96.0 240.8 768.0 58.4) (330.0 195.0 300.0 150.0))])
    (define q (saved (with-slide-thing p (slide-name 1) thing)))
    (check-whole q (format "with ~a" kind))
    (check-equal? (length (things q 1)) (add1 (length (things p 1))))
    (check-equal? (drop-right (drawn q 1) 1) (drawn p 1) "all others are as they were")
    (check-equal? (local-name (last (drawn q 1))) kind)
    (check-equal? (at (frame-of q 1)) box)
    (check-false (member (cdr (last (things q 1))) (map cdr (things p 1))) "an id of its own")
    (check-equal? (map (lambda (n) (bytes-of q (slide-name n))) '(2 3)) (map (lambda (n) (bytes-of p (slide-name n))) '(2 3)))
    (check-true (pair? (filter (lambda (m) (equal? (movable-place m) (list (car (last (things q 1)))))) (hash-ref (slide-attrs (nth-slide q 1)) 'movables))) "it can be moved")))

(test-case "words are typed in what is new"
  (for ([thing '(text-box (shape . "roundRect"))])
    (define q (with-slide-thing p (slide-name 1) thing))
    (define place (list (car (last (things q 1)))))
    (define typed (saved (with-slide-words q (slide-name 1) place "" "One\nTwo")))
    (check-equal? (hash-ref (frame-attrs (frame-of typed 1)) 'words) "One\nTwo")
    (check-whole typed "typed"))
  (define q (saved (with-slide-thing p (slide-name 1) '(table 2 3))))
  (define rows (table-rows (first (flow-doc-blocks (frame-content (frame-of q 1))))))
  (check-equal? (map (lambda (r) (length (row-cells r))) rows) '(2 2 2))
  (define place (hash-ref (cell-attrs (second (row-cells (third rows)))) 'place))
  (check-true (says? (saved (with-slide-words q (slide-name 1) place "" "Last cell")) "Last cell")))

(test-case "a second one does not hide the first, and a picture that is too large is made to fit"
  (define q (with-slide-thing (with-slide-thing p (slide-name 1) 'text-box) (slide-name 1) 'text-box))
  (define boxes (map at (take-right (slide-frames (nth-slide q 1)) 2)))
  (check-equal? (map - (take (second boxes) 2) (take (first boxes) 2)) '(14.0 14.0))
  (check-equal? (at (frame-of (with-slide-thing p (slide-name 1) (list 'picture png '(4000 . 1000))) 1)) '(96.0 174.0 768.0 192.0))
  (check-exn #rx"Only PNG" (lambda () (with-slide-thing p (slide-name 1) (list 'picture #"no" '(1 . 1)))))
  (check-exn #rx"changed since" (lambda () (with-slide-thing p "ppt/slides/slide77.xml" 'text-box))))

;; ---- taking one out -----------------------------------------------------------------------------------

(define timing
  (let ()
    (define (effect id) (format "<p:par><p:cTn id=\"~a\" presetID=\"1\"><p:stCondLst><p:cond delay=\"0\"/></p:stCondLst><p:childTnLst><p:set><p:cBhvr><p:cTn id=\"5~a\" dur=\"1\"/><p:tgtEl><p:spTgt spid=\"~a\"/></p:tgtEl></p:cBhvr></p:set></p:childTnLst></p:cTn></p:par>" id id id))
    (define (click id . inside) (format "<p:par><p:cTn id=\"~a\"><p:stCondLst><p:cond delay=\"indefinite\"/></p:stCondLst><p:childTnLst>~a</p:childTnLst></p:cTn></p:par>" id (apply string-append inside)))
    (lambda (ids)
      (string-append "<p:timing><p:tnLst><p:par><p:cTn id=\"1\" nodeType=\"tmRoot\"><p:childTnLst><p:seq><p:cTn id=\"2\" nodeType=\"mainSeq\"><p:childTnLst>"
                     (apply string-append (for/list ([id ids]) (click (+ 100 id) (effect id))))
                     "</p:childTnLst></p:cTn><p:prevCondLst><p:cond evt=\"onPrev\"><p:tgtEl><p:sldTgt/></p:tgtEl></p:cond></p:prevCondLst></p:seq></p:childTnLst></p:cTn></p:par></p:tnLst><p:bldLst>"
                     (apply string-append (for/list ([id ids]) (format "<p:bldP spid=\"~a\" grpId=\"0\"/>" id))) "</p:bldLst></p:timing>"))))
(define (picture id relation) (format "<p:pic><p:nvPicPr><p:cNvPr id=\"~a\" name=\"P~a\"/><p:cNvPicPr/><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed=\"~a\"/><a:stretch><a:fillRect/></a:stretch></p:blipFill><p:spPr>~a<a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom></p:spPr></p:pic>" id id relation (box 0 0 1270000 1270000)))
(define (graphic id uri inside) (format "<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id=\"~a\" name=\"G~a\"/><p:cNvGraphicFramePr/><p:nvPr/></p:nvGraphicFramePr><p:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"1270000\" cy=\"1270000\"/></p:xfrm><a:graphic><a:graphicData uri=\"~a\">~a</a:graphicData></a:graphic></p:graphicFrame>" id id uri inside))
(define tied "<p:cxnSp><p:nvCxnSpPr><p:cNvPr id=\"34\" name=\"L\"/><p:cNvCxnSpPr><a:stCxn id=\"30\" idx=\"1\"/><a:endCxn id=\"31\" idx=\"1\"/></p:cNvCxnSpPr><p:nvPr/></p:nvCxnSpPr><p:spPr><a:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"1270000\" cy=\"0\"/></a:xfrm></p:spPr></p:cxnSp>")
;; Slide 3 with a picture, a chart, a diagram, a picture that slide 2 has too, a line tied to the first two, and effects of 30 and 31.
(define full
  (let ([slide (sld (picture 30 "q") (graphic 31 "http://schemas.openxmlformats.org/drawingml/2006/chart" "<c:chart xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\" r:id=\"c\"/>")
                    (graphic 32 "http://schemas.openxmlformats.org/drawingml/2006/diagram" "<dgm:relIds xmlns:dgm=\"http://schemas.openxmlformats.org/drawingml/2006/diagram\" r:dm=\"d1\" r:lo=\"d2\"/>")
                    (picture 33 "p") tied)])
    (presentation-with
     p
     (hash (slide-name 3) (string->bytes/utf-8 (regexp-replace #rx"</p:sld>$" slide (string-append (timing '(30 31)) "</p:sld>")))
           "ppt/slides/_rels/slide3.xml.rels"
           (string->bytes/utf-8 (relations '("rId1" "slideLayout" "../slideLayouts/slideLayout1.xml") '("q" "image" "../media/image7.png") '("p" "image" "../media/image1.png") '("c" "chart" "../charts/chart7.xml")
                                           '("d1" "diagramData" "../diagrams/data1.xml") '("d2" "diagramLayout" "../diagrams/layout1.xml") '("d3" "diagramDrawing" "../diagrams/drawing1.xml")))
           "ppt/media/image7.png" #"SECRETPICTURE"
           "ppt/charts/chart7.xml" #"<c:chartSpace xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\"><c:v>SECRETNUMBER</c:v></c:chartSpace>"
           "ppt/charts/_rels/chart7.xml.rels" (string->bytes/utf-8 (relations '("rId1" "package" "../embeddings/book7.xlsx")))
           "ppt/embeddings/book7.xlsx" #"SECRETBOOK"
           "ppt/diagrams/data1.xml" #"<dgm:dataModel xmlns:dgm=\"d\" xmlns:a=\"a\"><t>SECRETDATA</t><dgm:extLst><a:ext uri=\"u\"><dsp:dataModelExt xmlns:dsp=\"s\" relId=\"d3\"/></a:ext></dgm:extLst></dgm:dataModel>"
           "ppt/diagrams/layout1.xml" #"<l>SECRETLAYOUT</l>" "ppt/diagrams/drawing1.xml" #"<d>SECRETDRAWING</d>"))))
(define secrets '("SECRETPICTURE" "SECRETNUMBER" "SECRETBOOK" "SECRETDATA" "SECRETLAYOUT" "SECRETDRAWING"))
(define (left q) (filter (lambda (s) (says? (saved q) s)) secrets))
(define (without q id) (without-slide-thing q (slide-name 3) (findf (lambda (t) (equal? (cdr t) id)) (things q 3))))

(test-case "what is taken out is nowhere in the file, and nothing else goes"
  (check-equal? (left full) secrets)
  (check-equal? (left (without full "30")) (remove* '("SECRETPICTURE") secrets))
  (check-equal? (left (without full "31")) (remove* '("SECRETNUMBER" "SECRETBOOK") secrets))
  (check-equal? (left (without full "32")) (take secrets 3))
  (check-true (says? (saved (without full "33")) "picture") "another slide has it too")
  (check-equal? (names-of (without full "30") 3) '("G31" "G32" "P33" "L"))
  (check-equal? (left (for/fold ([q full]) ([id '("30" "31" "32" "33" "34")]) (without q id))) '()))

(test-case "the effects of what is taken out go with it, and a line is no longer tied to it"
  (define (effects q) (map (lambda (e) (x-attr e 'spid)) (append (all-in (tree q (slide-name 3)) "spTgt") (all-in (tree q (slide-name 3)) "bldP"))))
  (check-equal? (effects full) '("30" "31" "30" "31"))
  (define one (without full "30"))
  (check-equal? (effects one) '("31" "31"))
  (check-equal? (length (all-in (tree one (slide-name 3)) "set")) 1)
  (check-equal? (map (lambda (e) (x-attr e 'id)) (filter (lambda (e) (member (local-name (first (append (x-elements e) (list e)))) '("stCondLst"))) (all-in (first-named (tree one (slide-name 3)) "timing") "cTn"))) '("131" "31"))
  (check-equal? (length (all-in (tree one (slide-name 3)) "stCxn")) 0)
  (check-equal? (length (all-in (tree one (slide-name 3)) "endCxn")) 1)
  (check-false (first-named (tree (without one "31") (slide-name 3)) "timing") "none is left")
  (check-equal? (all-in (tree (without full "33") (slide-name 3)) "timing") (all-in (tree full (slide-name 3)) "timing")))

;; ---- which is on top ----------------------------------------------------------------------------------

(test-case "one is brought to the front, sent to the back, and one step either way"
  (define (order id to) (map cdr (things (saved (with-slide-thing-order full (slide-name 3) (findf (lambda (t) (equal? (cdr t) id)) (things full 3)) to)) 3)))
  (check-equal? (map cdr (things full 3)) '("30" "31" "32" "33" "34"))
  (check-equal? (order "31" 'front) '("30" "32" "33" "34" "31"))
  (check-equal? (order "32" 'back) '("32" "30" "31" "33" "34"))
  (check-equal? (order "31" 'forward) '("30" "32" "31" "33" "34"))
  (check-equal? (order "31" 'backward) '("31" "30" "32" "33" "34"))
  (check-equal? (order "34" 'forward) '("30" "31" "32" "33" "34"))
  (check-equal? (order "30" 'backward) '("30" "31" "32" "33" "34")))

(test-case "it is found by its id when others have moved, and refused when it is gone"
  (match-define (list a b _ ...) (things full 3))
  (define q (with-slide-thing-order full (slide-name 3) a 'front))
  (check-equal? (map cdr (things (without-slide-thing q (slide-name 3) b) 3)) '("32" "33" "34" "30"))
  (check-exn #rx"changed since" (lambda () (without-slide-thing (without-slide-thing full (slide-name 3) a) (slide-name 3) a))))

(test-case "taking the changes back gives the file itself"
  (for ([change (list (lambda (q) (with-slide-thing q (slide-name 3) (list 'picture png '(4 . 2)))) (lambda (q) (without q "31")) (lambda (q) (with-slide-thing-order q (slide-name 3) (first (things q 3)) 'front)))])
    (define-values (_done back) (presentation-apply (presentation-difference full (change full)) full))
    (define-values (again _) (presentation-apply back (change full)))
    (check-equal? again full)))

(test-case "a change that changes nothing gives the same presentation: no step for Undo, and the small picture stays"
  (define (placed q which to) (with-slide-thing-order q (slide-name 1) (which (things q 1)) to))
  (define two (with-slide-thing (with-slide-thing p (slide-name 1) 'text-box) (slide-name 1) 'line))
  (check-false (eq? (placed two last 'back) two))
  (check-eq? (placed two last 'front) two)
  (check-eq? (placed two last 'forward) two)
  (check-eq? (placed two first 'back) two))
