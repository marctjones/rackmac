#lang racket/base
;; What stands on a slide put on another one, on the same, and on one of another presentation. The files are made here.
(require rackunit racket/list
         "../main.rkt" "../file.rkt" "../paste.rkt" "../things.rkt" (only-in "../change.rkt" relationships [type-of kind-of]) "../../rackmac-docx/office-file.rkt" "../../rackmac-docx/xml.rkt" "../../rackmac-slides/main.rkt"
         "build.rkt" "deck.rkt")

(define (slide-of q n) (list-ref (deck-slides (deck-of q)) (sub1 n)))
(define (things q n) (hash-ref (slide-attrs (slide-of q n)) 'things))
(define (frames q n) (slide-frames (slide-of q n)))
(define (element q n) (last (x-elements (slide-tree (presentation-office q) (slide-name n)))))
(define (relations-of q n kind) (filter (lambda (r) (string=? (kind-of r) kind)) (relationships (presentation-office q) (slide-name n))))
(define (at f) (list (rect-x (frame-box f)) (rect-y (frame-box f)) (rect-w (frame-box f)) (rect-h (frame-box f))))
(define (copy q n from m thing)
  (define r (saved (with-slide-copy q (slide-name n) from (slide-name m) thing)))
  (check-whole r (format "~s of slide ~a" thing m))
  (check-equal? (length (things r n)) (add1 (length (things q n))))
  (check-false (member (cdr (last (things r n))) (map cdr (things q n))) "an id of its own")
  (check-false (check-duplicates (remove-duplicates (filter values (map cdr (things r n))))) "no id twice")
  r)

;; Slide 3 with these, and its relations beside the layout's.
(define (with-third shapes rels [more (hash)] #:spaces [spaces* ""])
  (presentation-with p (hash-set* more (slide-name 3) (string->bytes/utf-8 (regexp-replace #rx"<p:sld " (sld shapes) (format "<p:sld ~a " spaces*)))
                                  "ppt/slides/_rels/slide3.xml.rels" (string->bytes/utf-8 (apply relations '("rId1" "slideLayout" "../slideLayouts/slideLayout1.xml") rels)))))
(define (picture id relation) (format "<p:pic><p:nvPicPr><p:cNvPr id=\"~a\" name=\"P\"/><p:cNvPicPr/><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed=\"~a\"/><a:stretch><a:fillRect/></a:stretch></p:blipFill><p:spPr>~a~a</p:spPr></p:pic>"
                                      id relation (box 10 20 100 50) (rect-form "rect")))
(define (sp id inside #:body [body (words "Hello")] #:more [more ""])
  (format "<p:sp><p:nvSpPr><p:cNvPr id=\"~a\" name=\"S\">~a</p:cNvPr><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr>~a</p:spPr><p:txBody>~a</p:txBody></p:sp>" id more inside body))

(test-case "a shape on another slide is where it was, and a second one is a little beside"
  (define q (with-third (sp 8 (string-append (box 10 20 100 50) (rect-form "rect") (solid "FF0000"))) '()))
  (define r (copy q 1 q 3 (last (things q 3))))
  (check-equal? (at (last (frames r 1))) '(10.0 20.0 100.0 50.0))
  (check-equal? (hash-ref (frame-attrs (last (frames r 1))) 'words) "Hello")
  (check-equal? (hash-ref (frame-attrs (last (frames r 1))) 'fill) "#ff0000")
  (define twice (copy r 1 q 3 (last (things q 3))))
  (check-equal? (at (last (frames twice 1))) '(24.0 34.0 100.0 50.0))
  (check-equal? (at (last (frames (copy q 3 q 3 (last (things q 3))) 3))) '(24.0 34.0 100.0 50.0)))

(define with-picture (with-third (picture 9 "q") '(("q" "image" "../media/image7.png")) (hash "ppt/media/image7.png" #"SECRETPICTURE")))
(define (media q) (filter (lambda (n) (regexp-match? #rx"SECRETPICTURE" (bytes-of q n))) (names q)))
(test-case "a picture is in the file once for both slides, and comes back when it was cut"
  (define thing (last (things with-picture 3)))
  (check-equal? (media (copy with-picture 1 with-picture 3 thing)) '("ppt/media/image7.png"))
  (define cut (without-slide-thing with-picture (slide-name 3) thing))
  (check-equal? (media cut) '())
  (define r (copy cut 1 with-picture 3 thing))
  (check-equal? (length (media r)) 1)
  (check-equal? (length (relations-of r 1 "image")) (add1 (length (relations-of cut 1 "image")))))

(test-case "from another presentation the picture comes along"
  (define other (open-presentation deck-bytes))
  (define r (copy other 2 with-picture 3 (last (things with-picture 3))))
  (check-equal? (length (media r)) 1)
  (define its (first (all-in (element r 2) "blip")))
  (define leads (findf (lambda (l) (equal? (x-attr l 'Id) (x-attr its 'r:embed))) (relations-of r 2 "image")))
  (check-equal? (list (resolve-target (slide-name 2) (x-attr leads 'Target))) (media r)))

(test-case "links come along, but for one to a slide of the other presentation"
  (define body "<a:bodyPr/><a:p><a:r><a:rPr><a:hlinkClick r:id=\"w\"/></a:rPr><a:t>web</a:t></a:r><a:r><a:rPr><a:hlinkClick r:id=\"s\" action=\"ppaction://hlinksldjump\"/></a:rPr><a:t>slide</a:t></a:r><a:r><a:rPr><a:hlinkClick r:id=\"\" action=\"ppaction://hlinkshowjump?jump=nextslide\"/></a:rPr><a:t>next</a:t></a:r></a:p>")
  (define q (with-third (sp 8 (box 0 0 100 50) #:body body) '(("w" "hyperlink" "https://example.org/x" #t) ("s" "slide" "slide2.xml"))))
  (define same (copy q 1 q 3 (last (things q 3))))
  (check-equal? (length (all-in (element same 1) "hlinkClick")) 3)
  (check-equal? (map (lambda (r) (list (x-attr r 'Target) (x-attr r 'TargetMode))) (relations-of same 1 "hyperlink")) '(("https://example.org/x" "External")))
  (define r (copy (open-presentation deck-bytes) 1 q 3 (last (things q 3))))
  (check-equal? (map (lambda (e) (x-attr e 'action)) (all-in (element r 1) "hlinkClick")) '(#f "ppaction://hlinkshowjump?jump=nextslide")))

(test-case "a title is a text box of its own in the copy, and looks as it did"
  (define q (with-third (shape #:ph "type=\"title\"" #:body (words "Big")) '()))
  (define was (first (frames q 3)))
  (define r (copy q 2 q 3 (last (things q 3))))
  (define now (last (frames r 2)))
  (check-equal? (all-in (element r 2) "ph") '())
  (check-equal? (at now) (at was))
  (define (looks q n place) (map (lambda (l) (list (paragraph-look-align l) (paragraph-look-bullet l) (map (lambda (s) (list (hash-ref (third s) 'size) (hash-ref (third s) 'color) (hash-ref (third s) 'font #f))) (paragraph-look-stretches l))))
                                 (presentation-looks q (slide-name n) place)))
  (check-equal? (looks r 2 (list (car (last (things r 2))))) (looks q 3 (list (car (last (things q 3)))))))

(test-case "a group, a line that was tied, and prefixes that the other slide does not have"
  (define group (format "<p:grpSp><p:nvGrpSpPr><p:cNvPr id=\"20\" name=\"G\"/><p:cNvGrpSpPr/><p:nvPr/></p:nvGrpSpPr><p:grpSpPr>~a</p:grpSpPr>~a~a</p:grpSp>" (box 0 0 100 100) (sp 21 (box 0 0 50 50) #:more "<a:extLst><a:ext uri=\"u\"><z:mine z:v=\"1\"/><y:creationId/></a:ext></a:extLst>")
                        "<p:cxnSp><p:nvCxnSpPr><p:cNvPr id=\"22\" name=\"L\"/><p:cNvCxnSpPr><a:stCxn id=\"21\" idx=\"1\"/><a:endCxn id=\"77\" idx=\"1\"/></p:cNvCxnSpPr><p:nvPr/></p:nvCxnSpPr><p:spPr/></p:cxnSp>"))
  (define q (with-third group '() #:spaces "xmlns:z=\"urn:z\" xmlns:y=\"urn:y\""))
  (define its (element (copy q 1 q 3 (last (things q 3))) 1))
  (define ids (ids-in its))
  (check-equal? (length (remove-duplicates ids)) 3)
  (check-equal? (map (lambda (e) (x-attr e 'id)) (all-in its "stCxn")) (list (second ids)))
  (check-equal? (all-in its "endCxn") '())
  (check-equal? (all-in its "creationId") '())
  (check-equal? (x-attr its 'xmlns:z) "urn:z")
  (check-false (x-attr its 'xmlns:a) "the slide has it"))

(define (graphic uri inside) (format "<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id=\"30\" name=\"G\"/><p:cNvGraphicFramePr/><p:nvPr/></p:nvGraphicFramePr><p:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"900000\" cy=\"900000\"/></p:xfrm><a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/~a\">~a</a:graphicData></a:graphic></p:graphicFrame>" uri inside))
(test-case "a chart has numbers of its own in the copy, also one that was cut or of another presentation, and what cannot be copied is told"
  (define q (with-third (graphic "chart" "<c:chart xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\" r:id=\"c\"/>") '(("c" "chart" "../charts/chart7.xml"))
              (hash "ppt/charts/chart7.xml" #"<c:chartSpace xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\"><c:v>SECRETNUMBER</c:v></c:chartSpace>"
                    "ppt/charts/_rels/chart7.xml.rels" (string->bytes/utf-8 (relations '("rId1" "package" "../embeddings/book7.xlsx")))
                    "ppt/embeddings/book7.xlsx" #"SECRETBOOK")))
  (define r (copy q 1 q 3 (last (things q 3))))
  (check-equal? (length (filter (lambda (n) (regexp-match? #rx"SECRET" (bytes-of r n))) (names r))) 4)
  ;; the copy leads to its own numbers
  (define chart (findf (lambda (r) (string=? (kind-of r) "chart")) (relationships (presentation-office r) (slide-name 1))))
  (define its-chart (resolve-target (slide-name 1) (x-attr chart 'Target)))
  (define its-book (first (relationships (presentation-office r) its-chart)))
  (check-false (equal? its-chart "ppt/charts/chart7.xml"))
  (check-equal? (bytes-of r (resolve-target its-chart (x-attr its-book 'Target))) #"SECRETBOOK")
  (check-false (equal? (resolve-target its-chart (x-attr its-book 'Target)) "ppt/embeddings/book7.xlsx"))
  (define (secret-parts q) (sort (for/list ([n (in-list (names q))] #:when (regexp-match? #rx"SECRET" (bytes-of q n))) (bytes-of q n)) bytes<?))
  (define cut (without-slide-thing q (slide-name 3) (last (things q 3))))
  (check-equal? (secret-parts cut) '())
  (check-equal? (secret-parts (copy cut 1 q 3 (last (things q 3)))) (secret-parts q) "one that was cut")
  (check-equal? (secret-parts (copy (open-presentation deck-bytes) 1 q 3 (last (things q 3)))) (secret-parts q) "from another presentation")
  (define d (with-third (graphic "diagram" "<dgm:relIds xmlns:dgm=\"d\" r:dm=\"d1\"/>") '(("d1" "diagramData" "../diagrams/data1.xml")) (hash "ppt/diagrams/data1.xml" #"<d/>")))
  (check-false (slide-copy-possible? d (slide-name 3) (last (things d 3))))
  (check-true (slide-copy-possible? q (slide-name 3) (last (things q 3))))
  (check-exn #rx"diagram" (lambda () (copy d 1 d 3 (last (things d 3)))))
  (check-exn #rx"changed since" (lambda () (with-slide-copy p (slide-name 1) p (slide-name 1) '(90 . "77")))))
