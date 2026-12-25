#lang racket/base
;; Bold and the like, sizes, colours, alignment and lists, in the words of a shape and of a table's cell. The files are made here.
(require rackunit racket/list
         "../main.rkt" "../edit.rkt" "../file.rkt" "../look.rkt" (only-in "../change.rkt" relationships [type-of kind-of]) "../../rackmac-docx/office-file.rkt" "../../rackmac-docx/xml.rkt"
         "build.rkt" "deck.rkt")

(define (text-box . paragraphs) (shape #:look (box 0 0 400 200) #:body (apply string-append "<a:bodyPr/>" paragraphs)))
(define (a-paragraph s [look ""]) (format "<a:p>~a<a:r><a:rPr lang=\"en-US\"/><a:t>~a</a:t></a:r></a:p>" look s))
(define (deck-with . shapes) (presentation-with (open-presentation deck-bytes) (hash (slide-name 3) (string->bytes/utf-8 (apply sld shapes)))))
(define p (deck-with (title "Third") (text-box (a-paragraph "One two") (a-paragraph "Three") "<a:p/>")))
(define words-there "One two\nThree\n")
(check-whole p "the file of these tests")

(define (looked q change [range #f] #:words [words words-there] #:place [place '(3)])
  (define r (saved (with-slide-look q (slide-name 3) place words range change)))
  (check-whole r (format "~s" change))
  r)
(define (paragraphs q [place '(3)]) (presentation-looks q (slide-name 3) place))
;; The letters from one place to another that have it.
(define (having q key [place '(3)])
  (for*/list ([l (in-list (paragraphs q place))] [s (in-list (paragraph-look-stretches l))] #:when (hash-ref (third s) key #f)) (list (first s) (second s) (hash-ref (third s) key))))
(define (at q) (list-ref (x-elements (first-named (first-named (tree q (slide-name 3)) "cSld") "spTree")) 3))
(define (runs q) (map x-text (all-in (tree q (slide-name 3)) "t")))

(test-case "bold for what is selected, for the word the caret is in, and for all"
  (define q (looked p 'bold '(4 . 7)))
  (check-equal? (having q 'bold) '((4 7 #t)))
  (check-equal? (runs q) '("Third" "One " "two" "Three"))
  (check-equal? (having (looked p 'bold '(5 . 5)) 'bold) '((4 7 #t)))
  (check-equal? (having (looked p 'bold) 'bold) '((0 7 #t) (8 13 #t)))
  (check-exn #rx"Select the words" (lambda () (looked p 'bold '(7 . 7))))
  (check-equal? (having (looked q 'bold '(4 . 7)) 'bold) '() "and back")
  (check-equal? (having (looked q 'bold '(0 . 7)) 'bold) '((0 4 #t) (4 7 #t)) "some of it is bold: now all is")
  (check-equal? (having (looked p 'bold '(2 . 10)) 'bold) '((2 7 #t) (8 10 #t)) "over two paragraphs"))

(test-case "italic and underline, together with what was there"
  (define q (looked (looked p 'italic '(0 . 3)) 'underline '(0 . 7)))
  (check-equal? (having q 'italic) '((0 3 #t)))
  (check-equal? (having q 'underline) '((0 3 #t) (3 7 #t)))
  (check-equal? (having (looked q 'underline '(0 . 7)) 'underline) '())
  (check-equal? (map (lambda (e) (x-attr e 'lang)) (all-in (at q) "rPr")) '("en-US" "en-US" "en-US")))

(test-case "sizes: one step, one number, and each letter from its own"
  (define q (looked p '(size . 40) '(0 . 3)))
  (check-equal? (having q 'size) '((0 3 40.0) (3 7 18.0) (8 13 18.0)))
  (check-equal? (having (looked q 'larger) 'size) '((0 3 44.0) (3 7 20.0) (8 13 20.0)))
  (check-equal? (having (looked q 'smaller) 'size) '((0 3 36.0) (3 7 16.0) (8 13 16.0)))
  (define (after n change) (third (first (having (looked (looked p (cons 'size n)) change) 'size))))
  (check-equal? (for/list ([n '(96 100 1 11 110)]) (after n 'larger)) '(100.0 110.0 8.0 12.0 120.0))
  (check-equal? (for/list ([n '(100 110 8 1 96)]) (after n 'smaller)) '(96.0 100.0 7.0 1.0 88.0)))

(test-case "a colour takes the place of another fill, and comes where the standard says"
  (define q
    (deck-with (title "Third")
               (text-box "<a:p><a:r><a:rPr><a:ln w=\"12700\"/><a:gradFill/><a:effectLst/><a:latin typeface=\"Arial\"/></a:rPr><a:t>One two</a:t></a:r></a:p>")))
  (define r (looked q '(color . "#c00000") #:words "One two"))
  (check-equal? (map local-name (x-elements (first (all-in (at r) "rPr")))) '("ln" "solidFill" "effectLst" "latin"))
  (check-equal? (having r 'color) '((0 7 "#c00000"))))

(test-case "what is typed later has the look too: at the end of a paragraph, and in an empty one"
  (define q (looked p 'bold))
  (define typed (saved (with-slide-words q (slide-name 3) '(3) words-there "One two\nThree\nfour")))
  (check-equal? (having typed 'bold) '((0 7 #t) (8 13 #t) (14 18 #t)))
  (define empty-one (deck-with (title "Third") (shape #:look (box 0 0 10 10) #:body "<a:bodyPr/><a:p/>")))
  (define r (looked empty-one 'italic '(0 . 0) #:words ""))
  (check-equal? (having (saved (with-slide-words r (slide-name 3) '(3) "" "x")) 'italic) '((0 1 #t)))
  (check-false (hash-ref (paragraph-look-end (first (paragraphs (looked r 'italic #:words "")))) 'italic #f)))

(test-case "a look that comes from the title's style is taken back in so many words"
  (define words "<a:bodyPr/><a:lstStyle><a:lvl1pPr><a:defRPr b=\"1\"/></a:lvl1pPr></a:lstStyle><a:p><a:r><a:t>One</a:t></a:r></a:p>")
  (define q (deck-with (title "Third") (shape #:look (box 0 0 10 10) #:body words)))
  (check-equal? (having q 'bold) '((0 3 #t)))
  (check-equal? (having (looked q 'bold #:words "One") 'bold) '()))

(test-case "a field and a line break are kept whole"
  (define q (deck-with (title "Third") (text-box "<a:p><a:r><a:t>No </a:t></a:r><a:fld id=\"{1}\" type=\"slidenum\"><a:t>33</a:t></a:fld><a:br/><a:r><a:t>x</a:t></a:r></a:p>")))
  (define r (looked q 'bold '(4 . 7) #:words "No 33\nx"))
  (check-equal? (having r 'bold) '((3 5 #t) (6 7 #t)))
  (check-equal? (map local-name (x-elements (first (all-in (at r) "p")))) '("r" "fld" "br" "r")))

(test-case "paragraphs stand left, in the middle or right"
  (define q (looked p '(align . center) '(3 . 3)))
  (check-equal? (map paragraph-look-align (paragraphs q)) '(center left left))
  (check-equal? (map paragraph-look-align (paragraphs (looked q '(align . right)))) '(right right right))
  (check-equal? (map paragraph-look-align (paragraphs (looked q '(align . left) '(0 . 7)))) '(left left left)))

(test-case "a list, its levels, and out of it again"
  (define (all-of q) (map (lambda (l) (list (paragraph-look-bullet l) (paragraph-look-level l) (paragraph-look-margin l) (paragraph-look-indent l))) (paragraphs q)))
  (define q (looked p '(list . bullet) '(0 . 10)))
  (check-equal? (all-of q) '((bullet 0 27.0 -27.0) (bullet 0 27.0 -27.0) (#f 0 0.0 0.0)))
  (define in (looked q '(level . 1) '(8 . 8)))
  (check-equal? (second (all-of in)) '(bullet 1 63.0 -27.0))
  (check-equal? (all-of (looked in '(level . -1) '(8 . 8))) (all-of q))
  (check-equal? (all-of (looked q '(level . -1))) (all-of q) "no further out than that")
  (check-equal? (map first (all-of (looked in '(list . number) '(0 . 13)))) '(number number #f))
  (check-equal? (second (all-of (looked in '(list . number) '(0 . 13)))) '(number 1 63.0 -27.0))
  (check-equal? (map first (all-of (looked q '(list . bullet) '(0 . 10)))) '(#f #f #f))
  (check-equal? (map first (all-of (looked q '(list . bullet) '(8 . 14)))) '(bullet bullet bullet) "not all were in one"))

(test-case "what the paragraph says of itself stays, in the order of the standard"
  (define q (deck-with (title "Third") (text-box (a-paragraph "One" "<a:pPr><a:lnSpc><a:spcPct val=\"90000\"/></a:lnSpc><a:buClr><a:srgbClr val=\"FF0000\"/></a:buClr><a:buNone/><a:tabLst/></a:pPr>"))))
  (define r (looked q '(list . bullet) #:words "One"))
  (check-equal? (map local-name (x-elements (first (all-in (at r) "pPr")))) '("lnSpc" "buClr" "buFont" "buChar" "tabLst")))

(test-case "in a table's cell"
  (define q
    (deck-with (string-append "<p:graphicFrame><p:nvGraphicFramePr/><p:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"1270000\" cy=\"1270000\"/></p:xfrm><a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/table\"><a:tbl><a:tblPr/>"
                              "<a:tblGrid><a:gridCol w=\"1270000\"/></a:tblGrid><a:tr h=\"1270000\"><a:tc><a:txBody><a:bodyPr/><a:p><a:r><a:t>North</a:t></a:r></a:p></a:txBody><a:tcPr/></a:tc></a:tr></a:tbl></a:graphicData></a:graphic></p:graphicFrame>")))
  (define place '(2 2 0 0 2 0))
  (define r (looked q 'bold #:words "North" #:place place))
  (check-equal? (having r 'bold place) '((0 5 #t))))

(test-case "words that are others by now, or none, are refused"
  (check-exn #rx"changed since" (lambda () (looked p 'bold #:words "else")))
  (check-exn #rx"changed since" (lambda () (looked p 'bold '(0 . 99))))
  (check-exn #rx"changed since" (lambda () (looked p 'bold #:place '(9)))))

;; ---- links ---------------------------------------------------------------------------------------------

(define (linked q address [range #f] #:place [place '(3)] #:words [words words-there])
  (define r (saved (with-slide-link q (slide-name 3) place words range address)))
  (check-whole r (format "a link to ~a" address))
  r)
(define (addresses q) (for/list ([r (relationships (presentation-office q) (slide-name 3))] #:when (string=? (kind-of r) "hyperlink")) (cons (x-attr r 'Target) (x-attr r 'TargetMode))))
(test-case "words are made a link, given another address, and are ordinary again; no address stays in the file"
  (define q (linked p "https://example.org/a?b=1&c=2" '(4 . 7)))
  (check-equal? (having q 'link) '((4 7 "https://example.org/a?b=1&c=2")))
  (check-equal? (addresses q) '(("https://example.org/a?b=1&c=2" . "External")))
  (check-equal? (having (linked p "mailto:a@example.org" '(1 . 1)) 'link) '((0 3 "mailto:a@example.org")) "the word that the caret is in")
  (check-equal? (map third (having (linked p "https://all.example" #f) 'link)) '("https://all.example" "https://all.example"))
  (define other (linked q "https://other.example" '(5 . 5)))
  (check-equal? (having other 'link) '((4 7 "https://other.example")) "all of the link that the caret is in")
  (check-equal? (addresses other) '(("https://other.example" . "External")))
  (define bold (looked q 'bold '(4 . 5)))
  (check-equal? (having (linked bold "https://b.example" '(7 . 7)) 'link) '((4 5 "https://b.example") (5 7 "https://b.example")) "also when its letters look different")
  (define part (linked q #f '(4 . 5)))
  (check-equal? (having part 'link) '((5 7 "https://example.org/a?b=1&c=2")))
  (define none (linked q #f '(4 . 4)))
  (check-equal? (having none 'link) '())
  (check-equal? (addresses none) '())
  (check-false (says? none "example.org/a"))
  (check-exn #rx"changed since" (lambda () (linked p "https://a.example" #f #:words "Other")))
  (check-exn #rx"Type the words" (lambda () (linked (deck-with (title "T") (text-box "<a:p/>")) "https://a.example" #f #:words "")))
  (check-exn #rx"Type the words" (lambda () (linked (deck-with (title "T") (text-box "<a:p/><a:p/><a:p><a:r><a:t>Now</a:t></a:r></a:p>")) "https://a.example" '(0 . 2) #:words "\n\nNow"))))
