#lang racket/base
;; Changing PowerPoint files: what is changed, what stays, and that the package of a changed file holds together as the standard asks. The files are made here.
(require rackunit racket/list racket/string
         "../main.rkt" "../edit.rkt" "../file.rkt" "../../rackmac-docx/office-file.rkt" "../../rackmac-docx/xml.rkt" "../../rackmac-flow/main.rkt" "../../rackmac-slides/main.rkt"
         "build.rkt")

;; ---- a file with everything a slide may lead to -------------------------------------------------------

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
(define deck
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

(define p (open-presentation deck))
(define (slide-name n) (part (format "slides/slide~a.xml" n)))
(define (names q) (sort (office-part-names (presentation-office q)) string<?))
(define (bytes-of q name) (office-part (presentation-office q) name 10000000))
(define (tree q name) (office-tree (presentation-office q) name))
(define (deck-of q) (slides-view-deck (read-presentation q)))
(define (titles q) (map slide-title (deck-slides (deck-of q))))
(define (all-in e name) (append (if (string=? (local-name e) name) (list e) '()) (append-map (lambda (k) (all-in k name)) (x-elements e))))
(define (saved q) (open-presentation (presentation-bytes q)))
(define (says? q word) (for/or ([name (in-list (names q))]) (regexp-match? (regexp-quote word) (bytes-of q name))))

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
        (for ([a (in-list (x-attrs e))] #:when (memq (car a) '(r:id r:embed))) (check-true (and (member (cdr a) ids) #t) (format "~a: ~a in ~a names nothing" what (cdr a) name)))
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

(check-whole p "the file of these tests")

;; ---- words --------------------------------------------------------------------------------------------

(define text-place '(3))         ; after nvGrpSpPr, grpSpPr and the title
(define old-text "Bold and thin\nsecond 9")
(define (with-text new #:from [q p] #:old [old old-text]) (with-slide-words q (slide-name 1) text-place old new))
(define (body-of q) (first-named (list-ref (x-elements (first-named (first-named (tree q (slide-name 1)) "cSld") "spTree")) 3) "txBody"))
(define (runs q) (for/list ([e (in-list (named (body-of q) "p"))]) (for/list ([r (in-list (x-elements e))] #:when (member (local-name r) '("r" "fld"))) (cons (map car (x-attrs (or (first-named r "rPr") (x 'none '() '())))) (x-text r)))))
(define (words-now q) (for/first ([f (in-list (slide-frames (first (deck-slides (deck-of q)))))] #:when (equal? (hash-ref (frame-attrs f) 'place #f) text-place)) (hash-ref (frame-attrs f) 'words)))

(test-case "what the reader says can be changed is what the file has, not what it shows"
  (check-equal? (words-now p) old-text)
  (check-equal? (map (lambda (s) (hash-ref (slide-attrs s) 'part)) (deck-slides (deck-of p))) (map slide-name '(1 2 3)))
  (check-equal? (hash-ref (slide-attrs (second (deck-slides (deck-of p)))) 'notes-words) "Whisper"))

(test-case "typing in a piece keeps its look and all the others"
  (define q (with-text "Bolder and thin\nsecond 9"))
  (check-equal? (runs q) '((((b) . "Bold") ((b) . "er") ((i) . " and thin")) (((cap) . "second ") (() . "9"))))
  (check-equal? (words-now (saved q)) "Bolder and thin\nsecond 9")
  (check-equal? (second (named (body-of q) "p")) (second (named (body-of p) "p")) "the other paragraph is as it was")
  (check-whole (saved q) "typed"))

(test-case "Return makes a paragraph like the one it is in, and taking the newline out joins them"
  (define q (with-text "Bold and\n thin\nsecond 9"))
  (check-equal? (length (named (body-of q) "p")) 3)
  (check-equal? (map (lambda (e) (let ([s (first-named e "pPr")]) (and s (x-attr s 'lvl)))) (named (body-of q) "p")) '("1" "1" #f))
  (define joined (with-text "Bold and thinsecond 9"))
  (check-equal? (runs joined) '((((b) . "Bold") ((i) . " and thin") ((cap) . "second ") (() . "9")))))

(test-case "the first line taken out whole leaves the second its look"
  (define q (with-text "second 9"))
  (check-equal? (runs q) '((((cap) . "second ") (() . "9"))))
  (check-false (first-named (first (named (body-of q) "p")) "pPr")))

(test-case "everything can be taken out, and words put in again have the look that was there"
  (define q (with-text ""))
  (check-equal? (words-now q) "")
  (check-equal? (map cdr (first (runs (with-text "New" #:from q #:old "")))) '("New")))

(test-case "a placeholder that nobody filled in can be filled"
  (define q (with-slide-words p (slide-name 3) text-place "" "Now <there> & \"here\"\u0001"))
  (define f (last (slide-frames (third (deck-slides (deck-of (saved q)))))))
  (check-equal? (flow-text (frame-content f)) "Now <there> & \"here\"")
  (check-whole (saved q) "filled in"))

(test-case "what PowerPoint fills in goes as a whole, and a slide that has changed since is not written over"
  (check-equal? (words-now (with-text "Bold and thin\nsecond ")) "Bold and thin\nsecond ")
  (define f2 (with-slide-words (open-presentation (deck-file (list (sld (shape #:body "<a:bodyPr/><a:p><a:fld id=\"{1}\" type=\"datetime1\"><a:t>1 May</a:t></a:fld></a:p>"))))) (slide-name 1) '(2) "1 May" "Today, 1 May"))
  (check-true (presentation? f2) "before it is fine")
  (check-exn #rx"fills in itself" (lambda () (with-slide-words (open-presentation (deck-file (list (sld (shape #:body "<a:bodyPr/><a:p><a:fld id=\"{1}\" type=\"datetime1\"><a:t>1 May</a:t></a:fld></a:p>"))))) (slide-name 1) '(2) "1 May" "1 June")))
  (check-exn #rx"changed since" (lambda () (with-text "x" #:old "something else")))
  (check-exn #rx"changed since" (lambda () (with-slide-words p "ppt/slides/slide77.xml" text-place "" "x"))))

;; ---- notes --------------------------------------------------------------------------------------------

(define (notes-of q i) (flow-text (slide-notes (list-ref (deck-slides (deck-of q)) i))))
(test-case "notes are changed, and added to a slide without any"
  (check-equal? (notes-of (saved (with-slide-notes p (slide-name 2) "Whisper" "Shout\nloud")) 1) "Shout\nloud")
  (define q (saved (with-slide-notes p (slide-name 1) "" "Hello")))
  (check-equal? (notes-of q 0) "Hello")
  (check-equal? (notes-of q 1) "Whisper")
  (check-whole q "new notes"))
(test-case "a file that never had notes gets a master for them"
  (define bare (deck-file (list (sld (title "One")))))
  (define q (saved (with-slide-notes (open-presentation bare) (slide-name 1) "" "Hello")))
  (check-equal? (notes-of q 0) "Hello")
  (define root (tree q "ppt/presentation.xml"))
  (check-equal? (map local-name (take (x-elements root) 2)) '("notesMasterIdLst" "sldIdLst"))
  (define master (relation-target (office-relations (presentation-office q) "ppt/presentation.xml") "notesMaster"))
  (check-not-false (tree q master))
  (check-not-equal? (relation-target (office-relations (presentation-office q) master) "theme") "ppt/theme/theme1.xml" "a theme of its own"))

;; ---- which slides, and in which order -------------------------------------------------------------------

(test-case "a slide is moved, in the sections too"
  (define q (saved (with-slide-moved p (slide-name 3) 0)))
  (check-equal? (titles q) '("Third" "First" "Secret plan"))
  (check-whole q "moved up")
  (define r (with-slide-moved p (slide-name 1) 99))
  (check-equal? (titles r) '("Secret plan" "Third" "First"))
  (check-whole r "moved down")
  (check-equal? (with-slide-moved p (slide-name 2) 1) p "to where it is"))

(test-case "a copy has notes and a chart of its own, and the same pictures"
  (define q (saved (with-slide-copied p (slide-name 2))))
  (check-equal? (titles q) '("First" "Secret plan" "Secret plan" "Third"))
  (check-equal? (third (presentation-slides q)) (slide-name 4))
  (check-equal? (notes-of q 2) "Whisper")
  (check-whole q "copied")
  (check-equal? (remove* (names p) (names q))
                (sort (list "ppt/charts/chart2.xml" "ppt/charts/_rels/chart2.xml.rels" "ppt/embeddings/book2.xlsx" "ppt/notesSlides/notesSlide2.xml" "ppt/notesSlides/_rels/notesSlide2.xml.rels"
                            "ppt/slides/slide4.xml" "ppt/slides/_rels/slide4.xml.rels") string<?))
  (define changed (with-slide-notes q (slide-name 4) "Whisper" "Other"))
  (check-equal? (list (notes-of changed 1) (notes-of changed 2)) '("Whisper" "Other")))

(define opening "ppt/slideLayouts/slideLayout2.xml")
(define (shapes-of q name) (named (first-named (first-named (tree q name) "cSld") "spTree") "sp"))
(define (holder e) (first-named (first-named (first-named e "nvSpPr") "nvPr") "ph"))
(test-case "a slide is made from a layout: its placeholders, empty, and nothing else of it"
  (check-equal? (map file-layout-name (presentation-layouts p)) '("Opening" "Layout"))
  (define q (saved (with-slide-added p opening (slide-name 1))))
  (check-equal? (titles q) '("First" "" "Secret plan" "Third"))
  (check-equal? (second (presentation-slides q)) (slide-name 4))
  (check-equal? (map (lambda (e) (x-attrs (holder e))) (shapes-of q (slide-name 4))) '(((type . "ctrTitle")) ((type . "subTitle") (idx . "1")) ((type . "pic") (idx . "13"))))
  (check-equal? (map (lambda (e) (map local-name (x-elements e))) (shapes-of q (slide-name 4))) '(("nvSpPr" "spPr" "txBody") ("nvSpPr" "spPr" "txBody") ("nvSpPr" "spPr")))
  (check-equal? (map local-name (x-elements (tree q (slide-name 4)))) '("cSld" "clrMapOvr"))
  (check-equal? (relation-target (office-relations (presentation-office q) (slide-name 4)) "slideLayout") opening)
  (check-whole q "with a new slide")
  (check-equal? (titles (with-slide-words q (slide-name 4) '(2) "" "Hello")) '("First" "Hello" "Secret plan" "Third"))
  (check-equal? (last (presentation-slides (with-slide-added p opening #f))) (slide-name 4)))
(test-case "a new slide has a number and a footer where the slide before has them"
  (define number "<a:bodyPr/><a:p><a:fld id=\"{1}\" type=\"slidenum\"><a:rPr><a:hlinkClick r:id=\"rId9\"/></a:rPr><a:t>1</a:t></a:fld></a:p>")
  (define from (presentation-with p (hash (slide-name 1) (string->bytes/utf-8 (sld (title "First") (shape #:ph "type=\"sldNum\" idx=\"99\"" #:body number)))
                                           "ppt/slides/_rels/slide1.xml.rels" (string->bytes/utf-8 (relations '("rId1" "slideLayout" "../slideLayouts/slideLayout1.xml") '("rId9" "hyperlink" "http://example.org" #t))))))
  (define q (saved (with-slide-added from opening (slide-name 1))))
  (define its (last (shapes-of q (slide-name 4))))
  (check-equal? (x-attrs (holder its)) '((type . "sldNum") (sz . "quarter") (idx . "12")))
  (check-equal? (length (all-in its "fld")) 1)
  (check-equal? (length (shapes-of q (slide-name 4))) 4 "and no footer")
  (check-false (check-duplicates (map (lambda (e) (x-attr e 'id)) (all-in (tree q (slide-name 4)) "cNvPr"))))
  (check-whole q "with a number"))
(test-case "which layout a new slide has"
  (check-equal? (file-layout-name (layout-after p (slide-name 1))) "Layout" "that of the slide before")
  (define none (for/fold ([q p]) ([n '(1 2 3)]) (without-slide q (slide-name n))))
  (check-equal? (file-layout-name (layout-after none #f)) "Opening")
  (define bare (presentation-with none (hash "ppt/presentation.xml" (string->bytes/utf-8 (format "<p:presentation ~a><p:sldMasterIdLst><p:sldMasterId id=\"2147483648\" r:id=\"rId9\"/></p:sldMasterIdLst><p:sldSz cx=\"12192000\" cy=\"6858000\"/></p:presentation>" spaces)))))
  (define q (saved (with-slide-added bare opening #f)))
  (check-equal? (map local-name (x-elements (tree q "ppt/presentation.xml"))) '("sldMasterIdLst" "sldIdLst" "sldSz"))
  (check-equal? (presentation-count q) 1)
  (check-equal? (presentation-layouts (open-presentation (empty-presentation-bytes))) '())
  (check-exn #rx"changed since" (lambda () (with-slide-added p "ppt/slideLayouts/slideLayout9.xml" #f))))

(test-case "a deleted slide leaves nothing of itself in the file"
  (define q (saved (without-slide p (slide-name 2))))
  (check-equal? (titles q) '("First" "Third"))
  (check-whole q "deleted")
  (check-false (says? q "Secret"))
  (check-false (says? q "Whisper"))
  (check-false (says? q "numbers") "the chart's workbook")
  (check-true (says? q "picture") "another slide has it too")
  (check-false (says? q "hlinksldjump") "the link to it")
  (check-true (says? q "<Application>X"))
  (define none (for/fold ([q p]) ([n '(1 2 3)]) (without-slide q (slide-name n))))
  (check-equal? (presentation-count (saved none)) 0)
  (check-whole (saved none) "without slides"))

;; ---- Undo, and what is not touched ------------------------------------------------------------------------

(test-case "what was not changed is as it was, and taking the change back gives the file itself"
  (define q (with-text "Other"))
  (for ([name (in-list (names p))] #:unless (member name (list (slide-name 1) "docProps/app.xml"))) (check-equal? (bytes-of (saved q) name) (bytes-of p name) name))
  (check-equal? (presentation-bytes p) deck)
  (define-values (done back) (presentation-apply (presentation-difference p q) p))
  (check-equal? done q)
  (define-values (undone again) (presentation-apply back done))
  (check-equal? undone p)
  (check-equal? (presentation-bytes undone) deck)
  (define-values (redone _back) (presentation-apply again undone))
  (check-equal? redone q)
  (check-equal? (presentation-bytes q) (presentation-bytes redone)))
(test-case "a deleted slide comes back with all it had"
  (define-values (gone back) (presentation-apply (presentation-difference p (without-slide p (slide-name 2))) p))
  (define-values (again _) (presentation-apply back gone))
  (check-equal? again p))
