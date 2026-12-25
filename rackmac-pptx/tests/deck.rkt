#lang racket/base
;; A file with everything that a slide may lead to, for the tests of changes, and the check that the package of a changed file holds together as the standard
;; asks.
(require rackunit racket/list racket/string
         "../main.rkt" "../edit.rkt" "../file.rkt" "../../rackmac-docx/office-file.rkt" "../../rackmac-docx/xml.rkt" "../../rackmac-slides/main.rkt"
         "build.rkt")
(provide (all-defined-out))

(define (type-of name) (string-append "application/vnd.openxmlformats-officedocument." name "+xml"))
(define (types . overrides)
  (format "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/><Default Extension=\"png\" ContentType=\"image/png\"/><Default Extension=\"xlsx\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.sheet\"/>~a</Types>"
          (string-append* (for/list ([o (in-list overrides)]) (format "<Override PartName=\"/~a\" ContentType=\"~a\"/>" (car o) (type-of (cdr o)))))))
(define (title s) (shape #:ph "type=\"title\"" #:body (words s)))
(define two-looks
  (string-append "<a:bodyPr/><a:p><a:pPr lvl=\"1\"/><a:r><a:rPr b=\"1\"/><a:t>Bold</a:t></a:r><a:r><a:rPr i=\"1\"/><a:t> and thin</a:t></a:r></a:p>"
                 "<a:p><a:r><a:rPr cap=\"all\"/><a:t>second </a:t></a:r><a:fld id=\"{1}\" type=\"slidenum\"><a:rPr/><a:t>9</a:t></a:fld><a:endParaRPr sz=\"900\"/></a:p>"))
(define (sld . shapes) (sheet "sld" (string-append* shapes)))
(define chart-frame "<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id=\"9\" name=\"C\"/></p:nvGraphicFramePr><p:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"900000\" cy=\"900000\"/></p:xfrm><a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/chart\"><c:chart xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\" r:id=\"c\"/></a:graphicData></a:graphic></p:graphicFrame>")
(define link "<p:sp><p:nvSpPr><p:cNvPr id=\"4\" name=\"Go\"><a:hlinkClick r:id=\"j\" action=\"ppaction://hlinksldjump\"/></p:cNvPr><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr/></p:sp>")
(define (part name) (string-append "ppt/" name))
;; The layout of a deck's first slide, with what a new slide does not take from it: its words, its line, and a footer that the slide before lacks.
(define opening-layout
  (string-replace
   (string-replace (sheet "sldLayout" (string-append (shape #:ph "type=\"ctrTitle\"" #:body (words "Click here") #:name "Title 1") (shape #:ph "type=\"subTitle\" idx=\"1\"" #:body (words "And here") #:name "Subtitle 2")
                                                     (shape #:look (box 0 0 10 10) #:name "Line") (shape #:ph "type=\"pic\" idx=\"13\"" #:look (box 0 0 100 100) #:name "Picture 3")
                                                     (shape #:ph "type=\"ftr\" sz=\"quarter\" idx=\"11\"") (shape #:ph "type=\"sldNum\" sz=\"quarter\" idx=\"12\"")))
                   "<p:sldLayout " "<p:sldLayout type=\"title\" ")
   "<p:cSld>" "<p:cSld name=\"Opening\">"))
(define deck-bytes
  (zipped
   (list (cons "[Content_Types].xml"
               (apply types (append (list '("ppt/presentation.xml" . "presentationml.presentation.main") '("ppt/slideMasters/slideMaster1.xml" . "presentationml.slideMaster")
                                          '("ppt/slideLayouts/slideLayout1.xml" . "presentationml.slideLayout") '("ppt/theme/theme1.xml" . "theme") '("ppt/slideLayouts/slideLayout2.xml" . "presentationml.slideLayout")
                                          '("ppt/notesSlides/notesSlide1.xml" . "presentationml.notesSlide") '("ppt/notesMasters/notesMaster1.xml" . "presentationml.notesMaster")
                                          '("ppt/theme/theme2.xml" . "theme") '("ppt/charts/chart1.xml" . "drawingml.chart") '("docProps/app.xml" . "extended-properties"))
                                    (for/list ([i '(1 2 3)]) (cons (format "ppt/slides/slide~a.xml" i) "presentationml.slide")))))
         (cons "_rels/.rels" (relations '("rId1" "officeDocument" "ppt/presentation.xml") '("rId2" "extended-properties" "docProps/app.xml") '("rId3" "thumbnail" "docProps/thumbnail.png")))
         (cons "docProps/app.xml" "<Properties xmlns=\"http://schemas.openxmlformats.org/officeDocument/2006/extended-properties\"><Slides>3</Slides><TitlesOfParts>Secret plan</TitlesOfParts><Application>X</Application></Properties>")
         (cons "docProps/thumbnail.png" #"png")
         (cons "ppt/presentation.xml"
               (format (string-append "<p:presentation ~a><p:sldMasterIdLst><p:sldMasterId id=\"2147483648\" r:id=\"rId9\"/></p:sldMasterIdLst><p:notesMasterIdLst><p:notesMasterId r:id=\"rId8\"/></p:notesMasterIdLst>"
                                      "<p:sldIdLst><p:sldId id=\"256\" r:id=\"rId1\"/><p:sldId id=\"300\" r:id=\"rId2\"/><p:sldId id=\"258\" r:id=\"rId3\"/></p:sldIdLst><p:sldSz cx=\"12192000\" cy=\"6858000\"/><p:notesSz cx=\"1\" cy=\"1\"/>"
                                      "<p:custShowLst><p:custShow name=\"A\" id=\"0\"><p:sldLst><p:sld r:id=\"rId2\"/><p:sld r:id=\"rId3\"/></p:sldLst></p:custShow></p:custShowLst>"
                                      "<p:extLst><p:ext uri=\"{521415D9-36F7-43E2-AB2F-B90AF26B5E84}\"><p14:sectionLst xmlns:p14=\"http://schemas.microsoft.com/office/powerpoint/2010/main\"><p14:section name=\"One\" id=\"{1}\"><p14:sldIdLst><p14:sldId id=\"256\"/></p14:sldIdLst></p14:section>"
                                      "<p14:section name=\"Two\" id=\"{2}\"><p14:sldIdLst><p14:sldId id=\"300\"/><p14:sldId id=\"258\"/></p14:sldIdLst></p14:section></p14:sectionLst></p:ext></p:extLst></p:presentation>") spaces))
         (cons "ppt/_rels/presentation.xml.rels"
               (relations '("rId1" "slide" "slides/slide1.xml") '("rId2" "slide" "slides/slide2.xml") '("rId3" "slide" "slides/slide3.xml") '("rId8" "notesMaster" "notesMasters/notesMaster1.xml") '("rId9" "slideMaster" "slideMasters/slideMaster1.xml")))
         (cons "ppt/theme/theme1.xml" theme) (cons "ppt/theme/theme2.xml" theme)
         (cons "ppt/slideMasters/slideMaster1.xml" master)
         (cons "ppt/slideMasters/_rels/slideMaster1.xml.rels" (relations '("rId1" "theme" "../theme/theme1.xml") '("rId2" "slideLayout" "../slideLayouts/slideLayout2.xml") '("rId3" "slideLayout" "../slideLayouts/slideLayout1.xml")))
         (cons "ppt/slideLayouts/slideLayout1.xml" layout)
         (cons "ppt/slideLayouts/_rels/slideLayout1.xml.rels" (relations '("rId1" "slideMaster" "../slideMasters/slideMaster1.xml")))
         (cons "ppt/slideLayouts/slideLayout2.xml" opening-layout)
         (cons "ppt/slideLayouts/_rels/slideLayout2.xml.rels" (relations '("rId1" "slideMaster" "../slideMasters/slideMaster1.xml") '("rId2" "hyperlink" "http://example.org" #t)))
         (cons "ppt/notesMasters/notesMaster1.xml" (sheet "notesMaster" ""))
         (cons "ppt/notesMasters/_rels/notesMaster1.xml.rels" (relations '("rId1" "theme" "../theme/theme2.xml")))
         (cons "ppt/slides/slide1.xml" (sld (title "First") (shape #:ph "idx=\"7\"" #:body two-looks) link))
         (cons "ppt/slides/_rels/slide1.xml.rels" (relations '("rId1" "slideLayout" "../slideLayouts/slideLayout1.xml") '("j" "slide" "slide2.xml")))
         (cons "ppt/slides/slide2.xml" (sld (title "Secret plan") chart-frame))
         (cons "ppt/slides/_rels/slide2.xml.rels" (relations '("rId1" "slideLayout" "../slideLayouts/slideLayout1.xml") '("c" "chart" "../charts/chart1.xml") '("n" "notesSlide" "../notesSlides/notesSlide1.xml") '("p" "image" "../media/image1.png")))
         (cons "ppt/slides/slide3.xml" (sld (title "Third") (shape #:ph "idx=\"7\"")))
         (cons "ppt/slides/_rels/slide3.xml.rels" (relations '("rId1" "slideLayout" "../slideLayouts/slideLayout1.xml") '("p" "image" "../media/image1.png")))
         (cons "ppt/charts/chart1.xml" "<c:chartSpace xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\"/>")
         (cons "ppt/charts/_rels/chart1.xml.rels" (relations '("rId1" "package" "../embeddings/book1.xlsx")))
         (cons "ppt/embeddings/book1.xlsx" #"numbers")
         (cons "ppt/media/image1.png" #"picture")
         (cons "ppt/notesSlides/notesSlide1.xml" (sheet "notes" (shape #:ph "type=\"body\" idx=\"1\"" #:body (words "Whisper"))))
         (cons "ppt/notesSlides/_rels/notesSlide1.xml.rels" (relations '("rId1" "notesMaster" "../notesMasters/notesMaster1.xml") '("rId2" "slide" "../slides/slide2.xml"))))))

(define p (open-presentation deck-bytes))
(define (slide-name n) (part (format "slides/slide~a.xml" n)))
(define (names q) (sort (office-part-names (presentation-office q)) string<?))
(define (bytes-of q name) (office-part (presentation-office q) name 10000000))
(define (tree q name) (office-tree (presentation-office q) name))
(define (deck-of q) (slides-view-deck (read-presentation q)))
(define (titles q) (map slide-title (deck-slides (deck-of q))))
(define (all-in e name) (append (if (string=? (local-name e) name) (list e) '()) (append-map (lambda (k) (all-in k name)) (x-elements e))))
(define (saved q) (open-presentation (presentation-bytes q)))
(define (says? q word) (for/or ([name (in-list (names q))]) (regexp-match? (regexp-quote word) (bytes-of q name))))

;; What the standard says comes before what, in the elements that a change makes or adds to, and that lengths are whole numbers. PowerPoint asks to repair a file
;; that is otherwise.
(define fills '("noFill" "solidFill" "gradFill" "blipFill" "pattFill" "grpFill"))
(define orders
  (let ([look `("ln" ,@fills "effectLst" "effectDag" "highlight" "uLnTx" "uLn" "uFillTx" "uFill" "latin" "ea" "cs" "sym" "hlinkClick" "hlinkMouseOver" "rtl" "extLst")]
        [paragraph '("lnSpc" "spcBef" "spcAft" "buClrTx" "buClr" "buSzTx" "buSzPct" "buSzPts" "buFontTx" "buFont" "buNone" "buAutoNum" "buChar" "buBlip" "tabLst" "defRPr" "extLst")])
    (hash "rPr" look "endParaRPr" look "defRPr" look "pPr" paragraph
          "p" '("pPr" "r" "endParaRPr") "r" '("rPr" "t") "br" '("rPr") "fld" '("rPr" "pPr" "t")
          "txBody" '("bodyPr" "lstStyle" "p") "tc" '("txBody" "tcPr" "extLst") "sp" '("nvSpPr" "spPr" "style" "txBody" "extLst") "pic" '("nvPicPr" "blipFill" "spPr" "style" "extLst")
          "ln" `(,@fills "prstDash" "custDash" "round" "bevel" "miter" "headEnd" "tailEnd" "extLst") "tcPr" `("lnL" "lnR" "lnT" "lnB" "lnTlToBr" "lnBlToTr" "cell3D" ,@fills "headers" "extLst")
          "spPr" `("xfrm" "custGeom" "prstGeom" ,@fills "ln" "effectLst") "grpSpPr" `("xfrm" ,@fills "effectLst") "graphicFrame" '("nvGraphicFramePr" "xfrm" "graphic" "extLst")
          "xfrm" '("off" "ext" "chOff" "chExt") "blipFill" '("blip" "srcRect" "tile" "stretch"))))
(define (check-element e where)
  (define name (local-name e))
  (define order (hash-ref orders name #f))
  (when order
    (define places (for/list ([k (in-list (x-elements e))]) (index-of order (let ([n (local-name k)]) (if (and (string=? name "p") (member n '("br" "fld" "m"))) "r" n)))))
    (check-false (memv #f places) (format "~a: something in ~a that does not go there: ~a" where name (map local-name (x-elements e))))
    (when (andmap values places) (check-equal? places (sort places <) (format "~a: the order in ~a: ~a" where name (map local-name (x-elements e))))))
  (define lengths (hash-ref (hash "off" '(x y) "ext" '(cx cy) "chOff" '(x y) "chExt" '(cx cy) "gridCol" '(w) "tr" '(h) "pPr" '(marL indent lvl) "rPr" '(sz) "endParaRPr" '(sz)) name '()))
  (for ([key (in-list lengths)])
    (define v (x-attr e key))
    (when v (check-regexp-match #rx"^-?[0-9]+$" v (format "~a: ~a of ~a" where key name)))))

;; ---- that the package holds together ------------------------------------------------------------------

(define (check-whole q what)
  (define f (presentation-office q))
  (define all (names q))
  (define keys (map part-key all))
  (define type-root (tree q "[Content_Types].xml"))
  (define overrides (map (lambda (o) (part-key (x-attr o 'PartName))) (named type-root "Override")))
  (define defaults (map (lambda (o) (x-attr o 'Extension)) (named type-root "Default")))
  (check-false (check-duplicates overrides) (format "~a: one type for each part" what))
  (for ([o (in-list overrides)]) (check-true (and (member o keys) #t) (format "~a: a type for ~a, which is not there" what o)))
  (for ([name (in-list all)] #:unless (string=? name "[Content_Types].xml"))
    (check-true (or (and (member (part-key name) overrides) #t) (and (member (last (string-split name ".")) defaults) #t)) (format "~a: ~a has no type" what name))
    (when (regexp-match? #rx"^ppt/(slides|notesSlides|theme|notesMasters)/[^/]*xml$" name) (check-true (and (member (part-key name) overrides) #t) (format "~a: ~a has only a type for any XML" what name)))
    (define relations (named (tree q (relations-name name)) "Relationship"))
    (check-false (check-duplicates (map (lambda (r) (x-attr r 'Id)) relations)) (format "~a: ids in ~a" what name))
    (for ([r (in-list relations)] #:unless (equal? (x-attr r 'TargetMode) "External"))
      (check-true (and (member (part-key (resolve-target name (x-attr r 'Target))) keys) #t) (format "~a: ~a leads to ~a, which is not there" what name (x-attr r 'Target))))
    (when (and (regexp-match? #rx"[.]xml$" name) (not (string=? name "docProps/app.xml")))
      (define ids (map (lambda (r) (x-attr r 'Id)) relations))
      (let walk ([e (tree q name)])
        (for ([a (in-list (x-attrs e))] #:when (memq (car a) '(r:id r:embed)) #:unless (string=? (cdr a) "")) (check-true (and (member (cdr a) ids) #t) (format "~a: ~a in ~a names nothing" what (cdr a) name)))
        (check-element e (format "~a: ~a" what name))
        (for-each walk (x-elements e)))))
  (for ([name (in-list all)] #:when (regexp-match? #rx"_rels/" name) #:unless (string=? name "_rels/.rels"))
    (check-true (and (member (part-key (regexp-replace #rx"_rels/(.*)[.]rels$" name "\\1")) keys) #t) (format "~a: ~a is of no part" what name)))
  ;; the slides, their numbers and the sections
  (define root (tree q "ppt/presentation.xml"))
  (define ids (map (lambda (e) (x-attr e 'id)) (named (first-named root "sldIdLst") "sldId")))
  (check-false (check-duplicates ids) (format "~a: numbers of slides" what))
  (for ([id (in-list ids)]) (check-true (<= 256 (string->number id) 2147483647)))
  (define sections (all-in root "section"))
  (unless (null? sections) (check-equal? (map (lambda (e) (x-attr e 'id)) (append-map (lambda (s) (named (first-named s "sldIdLst") "sldId")) sections)) ids (format "~a: the sections list the slides in order" what)))
  ;; a slide and its notes lead to each other
  (for ([slide (in-list (presentation-slides q))])
    (define notes (relation-target (office-relations f slide) "notesSlide"))
    (when notes (check-equal? (relation-target (office-relations f notes) "slide") slide (format "~a: whose notes" what)))))
