#lang racket/base
;; Changing .pptx files: what is changed, what stays, and that the package of a changed file holds together as the standard asks. The files are made here.
(require rackunit racket/list racket/string
         "../main.rkt" "../edit.rkt" "../file.rkt" "../../rackmac-docx/office-file.rkt" "../../rackmac-docx/xml.rkt" "../../rackmac-flow/main.rkt" "../../rackmac-slides/main.rkt"
         "../../rackmac-docx/tests/other-prefixes.rkt" "../../rackmac-docx/tests/signed.rkt" (only-in "../change.rkt" with-relationship) "build.rkt" "deck.rkt")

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

;; Four paragraphs, each with a look of its own, in a shape, a table's cell and the notes: which of the looks each has afterwards.
(define mixed
  (string-append "<a:bodyPr/>" (string-append* (for/list ([w '("one" "two" "three" "four")] [look '("algn=\"ctr\"" "lvl=\"1\"" "lvl=\"2\"" "algn=\"r\"")]
                                                         [bullet '("<a:buNone/>" "<a:buChar char=\"*\"/>" "<a:buAutoNum type=\"arabicPeriod\"/>" "")])
                                                (format "<a:p><a:pPr ~a>~a</a:pPr><a:r><a:t>~a</a:t></a:r></a:p>" look bullet w)))))
(define mixed-words "one\ntwo\nthree\nfour")
(define mixed-looks '((((algn . "ctr")) "buNone") (((lvl . "1")) "buChar") (((lvl . "2")) "buAutoNum") (((algn . "r")))))
(define mixed-slide
  (presentation-with p (hash (slide-name 3) (string->bytes/utf-8 (sld (shape #:body mixed) (string-append "<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id=\"8\" name=\"T\"/><p:cNvGraphicFramePr/><p:nvPr/></p:nvGraphicFramePr><p:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"1270000\" cy=\"1270000\"/></p:xfrm><a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/table\"><a:tbl><a:tblGrid><a:gridCol w=\"1270000\"/></a:tblGrid><a:tr h=\"1270000\"><a:tc><a:txBody>" mixed "</a:txBody><a:tcPr/></a:tc></a:tr></a:tbl></a:graphicData></a:graphic></p:graphicFrame>")))
                             "ppt/notesSlides/notesSlide1.xml" (string->bytes/utf-8 (sheet "notes" (shape #:ph "type=\"body\" idx=\"1\"" #:body mixed))))))
(define (looks-after new part change)
  (define q (saved (change new)))
  (check-whole q new)
  (for/list ([e (all-in (tree q part) "p")] #:when (string=? (local-name e) "p"))
    (define s (first-named e "pPr"))
    (cons (string-append* (map x-text (all-in e "t")))
          (index-of mixed-looks (cons (x-attrs s) (map local-name (x-elements s)))))))
(test-case "every line keeps the look of its paragraph, and a new one looks like the line above it"
  (for* ([where (list (list (slide-name 3) (lambda (new) (with-slide-words mixed-slide (slide-name 3) '(2) mixed-words new)) take)
                      (list (slide-name 3) (lambda (new) (with-slide-words mixed-slide (slide-name 3) '(3 2 0 0 1 0) mixed-words new)) (lambda (l n) (take-right l n)))
                      (list "ppt/notesSlides/notesSlide1.xml" (lambda (new) (with-slide-notes mixed-slide (slide-name 2) mixed-words new)) take))]
         [c '(("one\ntwo\nnew\nthree\nfour" 0 1 1 2 3)             ; Return at the end of a line
              ("one\ntwo\n\nthree\nfour" 0 1 1 2 3)
              ("one more\ntwo\nnew\nthree\nfour" 0 1 1 2 3)         ; and a change above it at the same time
              ("one\ntwo\nnew\nother\nfour" 0 1 2 2 3)                   ; two in the place of one
              ("one\nt\nwo\nthree\nfour" 0 1 1 2 3)                 ; split in the middle
              ("one\ntwo\nth\nree\nfour" 0 1 2 2 3)
              ("new\none\ntwo\nthree\nfour" 0 0 1 2 3)              ; before the first, and after the last
              ("one\ntwo\nthree\nfour\nnew" 0 1 2 3 3)
              ("one\ntwothree\nfour" 0 1 3)                          ; joined with the next
              ("onetwo\nthree\nfour" 0 2 3)
              ("one\nthree\nfour" 0 2 3)                             ; a line taken out, two, the first, the last
              ("one\nfour" 0 3)
              ("two\nthree\nfour" 1 2 3)
              ("one\ntwo\nthree" 0 1 2)
              ("ones\ntwos\nthrees\nfours" 0 1 2 3)                  ; all of them typed in
              ("one\nthree\nfour\nnew" 0 2 3 3))])
    (define own (length (cdr c)))
    (define all (looks-after (car c) (first where) (second where)))
    (check-equal? ((third where) all own) (map cons (string-split (car c) "\n" #:trim? #f) (cdr c)) (car c))))
(test-case "a line break stays in its paragraph when another line is changed"
  (define broken (presentation-with p (hash (slide-name 3) (string->bytes/utf-8 (sld (shape #:ph "idx=\"7\"" #:body "<a:bodyPr/><a:p><a:pPr lvl=\"1\"/><a:r><a:t>a</a:t></a:r><a:br/><a:r><a:t>b</a:t></a:r></a:p><a:p><a:r><a:t>c</a:t></a:r></a:p>"))))))
  (define (after new) (for/list ([e (all-in (tree (with-slide-words broken (slide-name 3) '(2) "a\nb\nc" new) (slide-name 3)) "p")]) (map local-name (x-elements e))))
  (check-equal? (after "a\nb\nnew\nc") '(("pPr" "r" "br" "r") ("pPr" "r") ("r")))
  (check-equal? (after "ax\nb\ncx") '(("pPr" "r" "r" "br" "r") ("r" "r")))
  (for ([new '("a\nnew\nb\nc" "a\nc" "ab\nc" "\n" "c\nb\na" "a\nb\nc\n\n")])
    (define q (with-slide-words broken (slide-name 3) '(2) "a\nb\nc" new))
    (check-equal? (hash-ref (frame-attrs (first (slide-frames (third (deck-slides (deck-of q)))))) 'words) new)))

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

(define (of-type type) (string-append "http://schemas.openxmlformats.org/officeDocument/2006/relationships/" type))
(define (with-comments xml #:more [more (hash)])
  (define-values (relations _id) (with-relationship (presentation-office p) (slide-name 2) (of-type "comments") "ppt/comments/comment1.xml"))
  (presentation-with p (for/fold ([all more]) ([(name b) (in-hash (hash (relations-name (slide-name 2)) relations "ppt/comments/comment1.xml" (string->bytes/utf-8 xml)))]) (hash-set all name b))))
(define (comments-of q n)
  (define f (presentation-office q))
  (tree q (relation-target (office-relations f (list-ref (presentation-slides q) n)) "comments")))
(test-case "a copy has the comments too, each with a number of its own, and an answer goes with its question"
  (define-values (relations _id) (with-relationship (presentation-office p) "ppt/presentation.xml" (of-type "commentAuthors") "ppt/commentAuthors.xml"))
  (define ns "xmlns:p=\"http://schemas.openxmlformats.org/presentationml/2006/main\"")
  (define q
    (with-slide-copied
     (with-comments (format "<p:cmLst ~a xmlns:p15=\"http://schemas.microsoft.com/office/powerpoint/2012/main\"><p:cm authorId=\"0\" idx=\"3\"><p:text>Why?</p:text></p:cm><p:cm authorId=\"1\" idx=\"3\"><p:text>So</p:text><p:extLst><p:ext uri=\"{C}\"><p15:threadingInfo><p15:parentCm authorId=\"0\" idx=\"3\"/></p15:threadingInfo></p:ext></p:extLst></p:cm></p:cmLst>" ns)
                    #:more (hash (relations-name "ppt/presentation.xml") relations
                                 "ppt/commentAuthors.xml" (string->bytes/utf-8 (format "<p:cmAuthorLst ~a><p:cmAuthor id=\"0\" name=\"Ann\" initials=\"A\" lastIdx=\"7\" clrIdx=\"0\"/><p:cmAuthor id=\"1\" name=\"Bo\" initials=\"B\" lastIdx=\"3\" clrIdx=\"1\"/></p:cmAuthorLst>" ns))))
     (slide-name 2)))
  (define (numbers e) (map (lambda (e) (list (x-attr e 'authorId) (x-attr e 'idx))) (append (all-in e "cm") (all-in e "parentCm"))))
  (check-equal? (numbers (comments-of (saved q) 1)) '(("0" "3") ("1" "3") ("0" "3")))
  (check-equal? (numbers (comments-of (saved q) 2)) '(("0" "8") ("1" "4") ("0" "8")))
  (check-equal? (map (lambda (a) (x-attr a 'lastIdx)) (all-in (tree q "ppt/commentAuthors.xml") "cmAuthor")) '("8" "4"))
  (check-whole (saved q) "copied with comments"))
(test-case "comments as PowerPoint writes them today have ids of their own in the copy, and name the slide that they are on"
  (define a "{11111111-1111-4111-8111-111111111111}")
  (define b "{22222222-2222-4222-8222-222222222222}")
  (define q
    (with-slide-copied
     (with-comments (format "<p188:cmLst xmlns:p188=\"http://schemas.microsoft.com/office/powerpoint/2018/8/main\" xmlns:pc=\"http://schemas.microsoft.com/office/powerpoint/2013/main/command\"><p188:cm id=\"~a\" authorId=\"{A}\"><pc:sldMkLst><pc:docMk/><pc:sldMk cId=\"5\" sldId=\"257\"/></pc:sldMkLst><p188:replyLst><p188:reply id=\"~a\" authorId=\"{A}\"/></p188:replyLst></p188:cm></p188:cmLst>" a b))
     (slide-name 2)))
  (define (ids n) (map (lambda (e) (x-attr e 'id)) (append (all-in (comments-of (saved q) n) "cm") (all-in (comments-of (saved q) n) "reply"))))
  (define (on n) (x-attr (first (all-in (comments-of (saved q) n) "sldMk")) 'sldId))
  (check-equal? (ids 1) (list a b))
  (check-equal? (length (remove-duplicates (append (ids 1) (ids 2)))) 4)
  (for ([id (ids 2)]) (check-regexp-match #px"^[{][0-9A-F]{8}-[0-9A-F]{4}-4[0-9A-F]{3}-8[0-9A-F]{3}-[0-9A-F]{12}[}]$" id))
  (check-equal? (x-attr (first (all-in (comments-of (saved q) 2) "cm")) 'authorId) "{A}")
  (check-equal? (on 1) "257")
  (check-equal? (on 2) (x-attr (third (all-in (first-named (tree q "ppt/presentation.xml") "sldIdLst") "sldId")) 'id)))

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

(define (link-run s id) (format "<a:r><a:rPr><a:hlinkClick r:id=\"~a\"/></a:rPr><a:t>~a</a:t></a:r>" id s))
;; Slide 3 with a comment, words behind a program's tag, two links, a picture and a chart with its workbook, none of them anywhere else, and notes with a link.
(define full
  (presentation-with
   p
   (hash (slide-name 3)
         (string->bytes/utf-8
          (sld (title "Third") (shape #:body (string-append "<a:bodyPr/><a:p><a:r><a:t>See </a:t></a:r>" (link-run "here" "l") "<a:r><a:t> or </a:t></a:r>" (link-run "there" "m") "</a:p>"))
               (string-append "<p:pic><p:nvPicPr><p:cNvPr id=\"7\" name=\"P\" descr=\"SECRETALT\"/><p:cNvPicPr/><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed=\"q\"/></p:blipFill><p:spPr>" (box 0 0 50 50) "</p:spPr></p:pic>")
               chart-frame))
         "ppt/slides/_rels/slide3.xml.rels"
         (string->bytes/utf-8 (relations '("rId1" "slideLayout" "../slideLayouts/slideLayout1.xml") '("l" "hyperlink" "http://example.org/SECRETLINK" #t) '("m" "hyperlink" "http://example.org/kept" #t)
                                         '("q" "image" "../media/image7.png") '("c" "chart" "../charts/chart7.xml") '("k" "comments" "../comments/comment1.xml") '("t" "tags" "../tags/tag1.xml")
                                         '("n" "notesSlide" "../notesSlides/notesSlide7.xml")))
         "ppt/media/image7.png" #"SECRETPICTURE"
         "ppt/charts/chart7.xml" #"<c:chartSpace xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\"><c:v>SECRETNUMBER</c:v></c:chartSpace>"
         "ppt/charts/_rels/chart7.xml.rels" (string->bytes/utf-8 (relations '("rId1" "package" "../embeddings/book7.xlsx") '("rId2" "chartStyle" "style7.xml")))
         "ppt/charts/style7.xml" #"<s>SECRETSTYLE</s>"
         "ppt/embeddings/book7.xlsx" #"SECRETBOOK"
         "ppt/comments/comment1.xml" #"<p:cmLst xmlns:p=\"http://schemas.openxmlformats.org/presentationml/2006/main\"><p:text>SECRETCOMMENT</p:text></p:cmLst>"
         "ppt/tags/tag1.xml" #"<t>SECRETTAG</t>"
         "ppt/notesSlides/notesSlide7.xml" (string->bytes/utf-8 (sheet "notes" (shape #:ph "type=\"body\" idx=\"1\"" #:body (string-append "<a:bodyPr/><a:p>" (link-run "SECRETNOTE" "w") "</a:p>"))))
         "ppt/notesSlides/_rels/notesSlide7.xml.rels" (string->bytes/utf-8 (relations '("rId1" "notesMaster" "../notesMasters/notesMaster1.xml") '("rId2" "slide" "../slides/slide3.xml") '("w" "hyperlink" "http://example.org/SECRETNOTELINK" #t))))))
(define (secrets q) (for/list ([word '("SECRETALT" "SECRETLINK" "SECRETPICTURE" "SECRETNUMBER" "SECRETSTYLE" "SECRETBOOK" "SECRETCOMMENT" "SECRETTAG" "SECRETNOTE" "SECRETNOTELINK")] #:when (says? (saved q) word)) word))
(test-case "nothing that was deleted can still be read in the file"
  (check-equal? (length (secrets full)) 10)
  (check-equal? (secrets (without-slide full (slide-name 3))) '())
  (check-false (says? (saved (without-slide full (slide-name 3))) "Third"))
  (check-equal? (secrets (without-slide (with-slide-moved full (slide-name 3) 0) (slide-name 3))) '())
  (define words (with-slide-words full (slide-name 3) '(3) "See here or there" "See there"))
  (check-false (member "SECRETLINK" (secrets words)))
  (check-true (says? (saved words) "example.org/kept") "the other link stays")
  (check-equal? (remove* (secrets (with-slide-notes full (slide-name 3) "SECRETNOTE" "")) (secrets full)) '("SECRETNOTE" "SECRETNOTELINK"))
  (define copied (with-slide-copied full (slide-name 3)))
  (check-equal? (secrets (without-slide (without-slide copied (slide-name 4)) (slide-name 3))) '()))
(test-case "the small picture of the first slide does not show what was there before a change"
  (define pictured (presentation-with p (hash "docProps/thumbnail.png" #"SECRETVIEW")))
  (check-true (says? pictured "SECRETVIEW"))
  (for ([q (list (with-slide-words pictured (slide-name 1) '(2) "First" "Other") (with-slide-moved pictured (slide-name 1) 2) (without-slide pictured (slide-name 1)))])
    (check-false (says? (saved q) "SECRETVIEW"))
    (check-whole (saved q) "without the small picture")))

;; ---- Undo, and what is not touched ------------------------------------------------------------------------

(test-case "what was not changed is as it was, and taking the change back gives the file itself"
  (define q (with-text "Other"))
  (for ([name (in-list (names p))] #:unless (member name (list (slide-name 1) "docProps/app.xml" "docProps/thumbnail.png" "_rels/.rels"))) (check-equal? (bytes-of (saved q) name) (bytes-of p name) name))
  (check-equal? (presentation-bytes p) deck-bytes)
  (define-values (done back) (presentation-apply (presentation-difference p q) p))
  (check-equal? done q)
  (define-values (undone again) (presentation-apply back done))
  (check-equal? undone p)
  (check-equal? (presentation-bytes undone) deck-bytes)
  (define-values (redone _back) (presentation-apply again undone))
  (check-equal? redone q)
  (check-equal? (presentation-bytes q) (presentation-bytes redone)))
(test-case "a deleted slide comes back with all it had"
  (define-values (gone back) (presentation-apply (presentation-difference p (without-slide p (slide-name 2))) p))
  (define-values (again _) (presentation-apply back gone))
  (check-equal? again p))

;; ---- other prefixes -----------------------------------------------------------------------------------

(define (file-of q) (open-office-file (presentation-bytes q) #:not-one "" #:locked ""))
(define (rewritten how)
  (define file (file-of p))
  (saved (presentation-with p (for/hash ([n (in-list (office-part-names file))] #:when (regexp-match? #rx"^ppt/.*[.](xml|rels)$" n)) (values n (how (office-part file n 10000000)))))))
(test-case "a file that has other prefixes for the standard's namespaces shows the same, can be changed and is whole afterwards (#1002)"
  (define q (rewritten with-other-prefixes))
  (check-true (regexp-match? #rx#"zzr:id=" (office-part (file-of q) "ppt/presentation.xml" 10000000)) "the parts are as another program writes them")
  (check-equal? (length (deck-slides (deck-of q))) 3)
  (check-equal? (format "~s" (deck-of q)) (format "~s" (deck-of p)))
  (define changed (saved (with-text "Bolder and thin\nsecond 9" #:from q)))
  (check-equal? (words-now changed) "Bolder and thin\nsecond 9")
  (check-whole changed "changed, with other prefixes"))
(test-case "a file of the standard's Strict edition shows the same (#1002)"
  (define q (rewritten strict))
  (check-true (regexp-match? #rx#"purl.oclc.org/ooxml/presentationml/main" (office-part (file-of q) "ppt/presentation.xml" 10000000)))
  (check-equal? (format "~s" (deck-of q)) (format "~s" (deck-of p))))

(test-case "what the author of a presentation asks of others is said, and stays when the file is changed"
  (check-equal? (presentation-asks p) '())
  (define asking
    (open-presentation (presentation-bytes (presentation-with p (hash "ppt/presentation.xml" (regexp-replace #rx#"</[a-z]*:?presentation>" (bytes-of p "ppt/presentation.xml") #"<p:modifyVerifier cryptAlgorithmSid=\"4\" hashData=\"QQ==\" saltData=\"QQ==\" spinCount=\"1\"/>&"))))))
  (check-equal? (presentation-asks asking) '("Its author set a password for changing it."))
  (define changed (open-presentation (presentation-bytes (with-slide-words asking (slide-name 1) '(2) "First" "Other"))))
  (check-equal? (titles changed) '("Other" "Secret plan" "Third"))
  (check-equal? (presentation-asks changed) (presentation-asks asking)))

(test-case "a changed file has no signature any longer, and one without changes has the one it had"
  (define signed (open-presentation (signed-file deck-bytes)))
  (check-true (presentation-signed? signed))
  (check-false (presentation-signed? p))
  (check-regexp-match #rx"_xmlsignatures" (string-join (names signed)))
  (define q (with-slide-words signed (slide-name 1) '(2) "First" "Other"))
  (define again (open-presentation (presentation-bytes q)))
  (check-false (presentation-signed? again))
  (check-equal? (filter (lambda (n) (regexp-match? #rx"_xmlsignatures" n)) (names again)) '())
  (check-false (regexp-match? #rx#"signature" (bytes-append (bytes-of again "_rels/.rels") (bytes-of again "[Content_Types].xml"))))
  (check-equal? (titles again) '("Other" "Secret plan" "Third")))
