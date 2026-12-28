#lang racket/base
;; Pages, section breaks, headers, footers and signature blocks. Each result is read again from its bytes.
(require rackunit racket/list racket/string "build.rkt" "../main.rkt" (only-in "../sections.rkt" section-elements) (only-in "../model.rkt" docx-pkg) "../package.rkt" "../xml.rkt")

(define (p words [ppr ""]) (format "<w:p>~a<w:r><w:t>~a</w:t></w:r></w:p>" (if (string=? ppr "") "" (format "<w:pPr>~a</w:pPr>" ppr)) words))
(define (again d) (define bytes (docx->bytes (without-leftovers d))) (check-equal? (file-faults bytes) '()) (define new (open-docx bytes)) (check-order new) new)
(define order '(w:type w:pgSz w:pgMar w:pgNumType w:cols w:titlePg w:docGrid))
(define (check-order d)
  (for ([e (in-list (section-elements d))])
    (define names (map x-name (filter x? (x-kids e))))
    (define-values (references others) (splitf-at names (lambda (n) (memq n '(w:headerReference w:footerReference)))))
    (check-equal? others (filter (lambda (n) (memq n others)) order))
    (check-false (memq 'w:headerReference others))))
(define (text-of d) (word-text-string (docx->text d)))
(define (ends d) (for/list ([s (in-list (word-text-settings (docx->text d)))] #:when (eq? (third s) 'word-section)) (cons (first s) (fourth s))))
(define (place d words) (caar (regexp-match-positions (regexp-quote words) (text-of d))))
(define (stories d) (map (lambda (s) (for/list ([o (in-list (cdr s))]) (list (story-kind o) (story-type o) (story-here? o) (story-words o)))) (docx-stories d)))
(define track '("Ann" "2026-12-24T10:00:00Z"))

(define last-section "<w:sectPr><w:pgSz w:w=\"12240\" w:h=\"15840\" w:code=\"1\"/><w:pgMar w:top=\"1440\" w:right=\"1440\" w:bottom=\"1440\" w:left=\"1440\" w:header=\"700\" w:footer=\"700\" w:gutter=\"0\"/><w:pgNumType w:start=\"5\"/><w:cols w:space=\"720\"/><w:titlePg/></w:sectPr>")
(define plain (open-docx (docx-bytes (string-append (p "One") (p "Two words") (p "Three") last-section))))

(test-case "paper and margins, and nothing else, change"
  (define a (again (with-pages plain '(0) (lambda (g) (struct-copy page g [width 16838] [height 11906] [left 1000])))))
  (check-equal? (docx-pages a) (list (page 'next-page 16838 11906 1440 1440 1000 1440)))
  (define e (first (section-elements a)))
  (check-equal? (x-attrs (x-kid e 'w:pgSz)) '((w:w . "16838") (w:h . "11906") (w:code . "9") (w:orient . "landscape")))
  (check-equal? (x-attr (x-kid e 'w:pgMar) 'w:header) "700")
  (check-equal? (map x-name (x-kids e)) '(w:pgSz w:pgMar w:pgNumType w:cols w:titlePg))
  (check-exn #rx"no room" (lambda () (with-pages plain '(0) (lambda (g) (struct-copy page g [left 6000] [right 6000])))))
  ;; a file that says nothing of its pages
  (define bare (open-docx (docx-bytes (p "One"))))
  (check-equal? (docx-pages bare) (list (page 'next-page 12240 15840 1440 1440 1440 1440)))
  (check-equal? (docx-pages (again (with-pages bare '(0) (lambda (g) (struct-copy page g [top 720]))))) (list (page 'next-page 12240 15840 720 1440 1440 1440))))

(test-case "section breaks are put in and taken out"
  (define a (again (with-section-break plain (place plain "Two") 'next-page)))
  (check-equal? (text-of a) (text-of plain))
  (check-equal? (ends a) '((3 . next-page)))
  (define-values (one two) (apply values (section-elements a)))
  (check-equal? (x-attr (x-kid one 'w:pgNumType) 'w:start) "5")
  (check-false (x-kid two 'w:pgNumType))
  (check-false (x-kid two 'w:titlePg))
  (define wide (again (with-pages a '(1) (lambda (g) (struct-copy page g [width 15840] [height 12240])))))
  (check-equal? (map page-width (docx-pages wide)) '(12240 15840))
  (check-equal? (map page-width (docx-pages (again (without-section-break wide 0)))) '(12240))
  ;; in a paragraph, at the end of one, at the end of the document, and in front of everything
  (define b (again (with-section-break wide (+ 3 (place wide "Two")) 'continuous)))
  (check-equal? (text-of b) "One\nTwo\n words\nThree\n")
  (check-equal? (ends b) '((3 . next-page) (7 . continuous)))
  (check-equal? (map page-width (docx-pages b)) '(12240 15840 15840))
  (check-equal? (ends (again (with-section-break plain 3 'odd-page))) '((3 . odd-page)))
  (define at-end (again (with-section-break plain (sub1 (string-length (text-of plain))) 'next-page)))
  (check-equal? (text-of at-end) "One\nTwo words\nThree\n\n")
  (check-equal? (map car (ends at-end)) '(19))
  (check-equal? (text-of (again (with-section-break plain 0 'next-page))) "\nOne\nTwo words\nThree\n")
  (check-exn #rx"no section break" (lambda () (without-section-break plain 0))))

(test-case "page breaks"
  (define (breaks d) (for/list ([s (in-list (word-text-settings (docx->text d)))] #:when (eq? (third s) 'word-break)) (first s)))
  (define a (again (with-page-break plain (place plain " words") #f)))
  (check-equal? (text-of a) "One\nTwo\f\n words\nThree\n")
  (check-equal? (text-of (again (with-page-break plain (place plain "Two") #f))) "One\n\f\nTwo words\nThree\n")
  (define tracked (again (with-page-break plain (place plain " words") track)))
  (check-equal? (text-of (docx-with-body tracked (reject-all (docx-body tracked)))) (text-of plain))
  (check-equal? (text-of (docx-with-body tracked (accept-all (docx-body tracked)))) (text-of a)))

(test-case "a header is made, changed and shared"
  (define a (again (with-story plain 0 'header 'default "Acme Ltd{tab}{tab}Page {page} of {pages}{line}Draft {x}")))
  (check-equal? (stories a) '(((header default #t "Acme Ltd{tab}{tab}Page {page} of {pages}{line}Draft {x}"))))
  (define two (again (with-section-break a (place a "Two") 'next-page)))
  (check-equal? (map (lambda (l) (map third l)) (stories two)) '((#t) (#f)))
  ;; one that is shared is changed for both
  (define both (again (with-story two 1 'header 'default "Acme GmbH{tab}{tab}Page {page}{line}New{line}Draft {x}")))
  (check-equal? (map (lambda (l) (fourth (first l))) (stories both)) (make-list 2 "Acme GmbH{tab}{tab}Page {page}{line}New{line}Draft {x}"))
  (define apart (again (with-story (with-own-stories both 1) 1 'header 'default "Annex")))
  (check-equal? (map (lambda (l) (fourth (first l))) (stories apart)) '("Acme GmbH{tab}{tab}Page {page}{line}New{line}Draft {x}" "Annex"))
  (check-exn #rx"shares no" (lambda () (with-own-stories apart 1)))
  ;; a section that had the header of one that goes keeps it
  (define three (again (with-section-break apart (place apart "Three") 'next-page)))
  (check-equal? (map (lambda (l) (fourth (first l))) (stories (again (without-section-break three 0)))) '("Acme GmbH{tab}{tab}Page {page}{line}New{line}Draft {x}" "Annex")))

(test-case "footers with page numbers, and first pages"
  (define a (again (with-page-numbers plain 0)))
  (check-equal? (stories a) '(((footer default #t "Page {page} of {pages}"))))
  (check-exn #rx"already" (lambda () (with-page-numbers a 0)))
  (define b (again (with-page-numbers (with-story plain 0 'footer 'default "Confidential") 0)))
  (check-equal? (fourth (first (first (stories b)))) "Confidential{line}Page {page} of {pages}")
  (define c (again (with-story b 0 'footer 'first "Cover")))
  (check-equal? (map fourth (first (stories c))) '("Cover" "Confidential{line}Page {page} of {pages}"))
  (check-equal? (map fourth (first (stories (again (with-first-page c 0 #f))))) '("Confidential{line}Page {page} of {pages}")))

(define (with-header inner)
  (define base (make-package (doc-xml (string-append (p "One") "<w:sectPr><w:headerReference w:type=\"default\" r:id=\"rId14\"/></w:sectPr>"))
                             #:parts (list (cons "word/header1.xml" (format "<w:hdr ~a>~a</w:hdr>" wml-namespaces inner)))))
  (open-docx base))
(test-case "what else is in a header stays, and cannot be made up"
  (define picture "<w:r><w:drawing><a:blip xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\"/></w:drawing></w:r>")
  (define (field code) (format "<w:fldSimple w:instr=\" ~a \"><w:r><w:t>shown</w:t></w:r></w:fldSimple>" code))
  (define d (with-header (string-append "<w:p><w:r><w:rPr><w:b/></w:rPr><w:t>Bold </w:t></w:r>" picture (field "DATE \\@ x") "<w:r><w:t> end</w:t></w:r></w:p>")))
  (define words (fourth (first (first (stories d)))))
  (check-true (string-prefix? words "{bold}Bold {"))
  (check-true (string-contains? words "{date} end"))
  (define new (again (with-story d 0 'header 'default (string-replace (string-replace words "Bold" "Bolder") " end" " the end"))))
  (check-equal? (fourth (first (first (stories new)))) (string-replace (string-replace words "Bold" "Bolder") " end" " the end"))
  (define xml (bytes->string/utf-8 (package-ref (docx->package new) "word/header1.xml")))
  (check-true (string-contains? xml "Bolder "))
  (check-true (string-contains? xml "DATE"))
  (check-true (string-contains? xml "blip"))
  (check-exn #rx"not put in or moved" (lambda () (with-story d 0 'header 'default (string-append "x{date}" words))))
  (check-equal? (fourth (first (first (stories (again (with-story d 0 'header 'default "{bold}Bold{plain} end")))))) "{bold}Bold{plain} end")
  (check-eq? (with-story d 0 'header 'default words) d))
(test-case "a table in a header, and Word's own page numbers"
  (define (cell s) (format "<w:tc><w:tcPr><w:tcW w:w=\"100\" w:type=\"dxa\"/></w:tcPr>~a</w:tc>" (p s)))
  (define t (with-header (format "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol/><w:gridCol/></w:tblGrid><w:tr>~a~a</w:tr></w:tbl>~a" (cell "Left") (cell "Right") (p "Below"))))
  (check-equal? (fourth (first (first (stories t)))) "Left{cell}Right{cell}Below")
  (define new (again (with-story t 0 'header 'default "Left{line}more{cell}{cell}")))
  (check-equal? (fourth (first (first (stories new)))) "Left{line}more{cell}{cell}")
  (check-exn #rx"Every" (lambda () (with-story t 0 'header 'default "Left Right")))
  (define g (with-header (format "<w:sdt><w:sdtPr><w:docPartObj><w:docPartGallery w:val=\"Page Numbers\"/></w:docPartObj></w:sdtPr><w:sdtContent><w:p><w:fldSimple w:instr=\"PAGE\"><w:r><w:t>1</w:t></w:r></w:fldSimple></w:p></w:sdtContent></w:sdt>")))
  (check-equal? (fourth (first (first (stories g)))) "{page}")
  (check-equal? (fourth (first (first (stories (again (with-story g 0 'header 'default "Page {page}")))))) "Page {page}"))

(define (part-of d name) (bytes->string/utf-8 (package-ref (docx->package d) name)))
(define (stops d name) (map (lambda (m) (cons (cadr m) (string->number (caddr m)))) (regexp-match* #rx"<w:tab w:val=\"([a-z]+)\" w:pos=\"([0-9]+)\"/>" (part-of d name) #:match-select values)))
(test-case "the middle and the right of a header follow the margins"
  (define a4 (with-pages plain '(0) (lambda (g) (struct-copy page g [width 11906] [height 16838] [left 1134] [right 1134]))))
  (define memo (again (with-story a4 0 'footer 'default "Internal{tab}{tab}{page}/{pages}")))
  (check-equal? (stops memo "word/footer1.xml") '(("clear" . 4680) ("clear" . 9360) ("right" . 9638)))
  (define (tabs-in d name) (length (regexp-match* #rx"<w:tab/>" (part-of d name))))
  (check-equal? (tabs-in memo "word/footer1.xml") 1)
  (define three (again (with-story memo 0 'footer 'default "Internal{tab}Memo{tab}{page}/{pages}")))
  (check-equal? (stops three "word/footer1.xml") '(("clear" . 4680) ("center" . 4819) ("clear" . 9360) ("right" . 9638)))
  (check-equal? (tabs-in three "word/footer1.xml") 2)
  (define two-again (again (with-story three 0 'footer 'default "Internal{tab}{tab}{page}")))
  (check-equal? (list (tabs-in two-again "word/footer1.xml") (fourth (first (first (stories two-again))))) '(1 "Internal{tab}{tab}{page}"))
  (check-equal? (stops (again (with-story memo 0 'footer 'default "Internal{tab}Memo")) "word/footer1.xml") '(("clear" . 4680) ("center" . 4819) ("clear" . 9360) ("right" . 9638)))
  ;; on Letter it is as the style has it, until the page is turned; and back
  (define letter (again (with-story plain 0 'header 'default "Acme{tab}{tab}Confidential")))
  (check-equal? (stops letter "word/header1.xml") '(("clear" . 4680)))
  (define (turned d) (again (with-pages d '(0) (lambda (g) (struct-copy page g [width (page-height g)] [height (page-width g)])))))
  (check-equal? (stops (turned letter) "word/header1.xml") '(("clear" . 4680) ("clear" . 9360) ("right" . 12960)))
  (check-equal? (stops (turned (turned letter)) "word/header1.xml") '(("clear" . 4680)))
  ;; a line that gets its first tab
  (check-equal? (length (stops (again (with-story (again (with-story a4 0 'header 'default "Acme")) 0 'header 'default "Acme{tab}x")) "word/header1.xml")) 4)
  ;; one that two sections share goes with the first of them, and a copy with its own
  (define two (again (with-section-break letter (place letter "Two") 'next-page)))
  (define wide (again (with-pages two '(1) (lambda (g) (struct-copy page g [width 15840] [height 12240])))))
  (check-equal? (stops wide "word/header1.xml") '(("clear" . 4680)))
  (define own (again (with-own-stories wide 1)))
  (check-equal? (stops own "word/header1.xml") '(("clear" . 4680)))
  (check-equal? (stops own "word/header2.xml") '(("clear" . 4680) ("clear" . 9360) ("right" . 12960)))
  ;; places that somebody chose stay
  (define chosen (with-header "<w:p><w:pPr><w:tabs><w:tab w:val=\"right\" w:pos=\"5000\"/></w:tabs></w:pPr><w:r><w:t>A</w:t><w:tab/><w:t>B</w:t></w:r></w:p>"))
  (check-equal? (stops (turned chosen) "word/header1.xml") '(("right" . 5000)))
  (check-equal? (fourth (first (first (stories chosen)))) "A{tab}{tab}B")
  (check-eq? (with-story chosen 0 'header 'default "A{tab}{tab}B") chosen)
  (check-equal? (stops (again (with-story chosen 0 'header 'default "An{tab}{tab}B")) "word/header1.xml") '(("right" . 5000)))
  ;; Word's own line on Letter, with both places and two tabs, is known when the page is turned
  (define words-own (with-header "<w:p><w:pPr><w:tabs><w:tab w:val=\"center\" w:pos=\"4680\"/><w:tab w:val=\"right\" w:pos=\"9360\"/></w:tabs></w:pPr><w:r><w:t>A</w:t><w:tab/><w:t>M</w:t><w:tab/><w:t>B</w:t></w:r></w:p>"))
  (check-equal? (stops (turned words-own) "word/header1.xml") '(("center" . 6480) ("right" . 12960))))

(test-case "a left part that goes over the middle leaves the right one on the page"
  (define png (bytes-append #"\211PNG\r\n\32\n" #"not looked at"))
  (define (tabs-in d) (length (regexp-match* #rx"<w:tab/>" (part-of d "word/header1.xml"))))
  (define (logo d) (again (with-story-picture d 0 'header 'default png '(400 . 100))))
  (define sides (logo (again (with-story plain 0 'header 'default "{bold}Acme Ltd{plain}{tab}{tab}Confidential"))))
  (check-equal? (fourth (first (first (stories sides)))) "{picture}{bold}Acme Ltd{plain}{tab}{tab}Confidential")
  (check-equal? (list (tabs-in sides) (stops sides "word/header1.xml")) '(1 (("clear" . 4680))))
  ;; the logo is 4320 wide; the middle goes between what is beside it, whether the words or the logo came first
  (define words "{picture}Acme Ltd{tab}Memo{tab}Confidential")
  (for ([d (list (logo (again (with-story plain 0 'header 'default "Acme Ltd{tab}Memo{tab}Confidential")))
                 (again (with-story (logo plain) 0 'header 'default words)))])
    (check-equal? (fourth (first (first (stories d)))) words)
    (check-equal? (tabs-in d) 2)
    (define its (stops d "word/header1.xml"))
    (check-equal? (map car its) '("clear" "center"))
    (check-true (< 5200 (cdr (second its)) 8200) (format "~a" its))
    ;; in the middle again where there is room, on a wide page and without the logo
    (define turned (again (with-pages d '(0) (lambda (g) (struct-copy page g [width 15840] [height 12240])))))
    (check-equal? (cdr (assoc "center" (stops turned "word/header1.xml"))) 6480)
    (check-equal? (stops (again (with-story d 0 'header 'default "Acme Ltd{tab}Memo{tab}Confidential")) "word/header1.xml") '())))
(test-case "the number of pages is the best that is known"
  (define (shown d) (map cadr (regexp-match* #rx"separate\"/></w:r><w:r><w:t xml:space=\"preserve\">([0-9]+)<" (part-of d "word/footer1.xml") #:match-select values)))
  (define broken (again (with-page-break plain (place plain "Three") #f)))
  (check-equal? (shown (again (with-story broken 0 'footer 'default "{page} {pages} {sectionpages}"))) '("1" "2" "2"))
  (define two (again (with-section-break broken (place broken "Two") 'next-page)))
  (check-equal? (shown (again (with-story two 1 'footer 'default "{page} {pages} {sectionpages}"))) '("1" "3" "2")))

(test-case "bold in a header"
  (define words "{bold}Acme Ltd{plain}{tab}{tab}Page {bold}{page}{plain}{line}Draft")
  (define a (again (with-story plain 0 'header 'default words)))
  (check-equal? (fourth (first (first (stories a)))) words)
  (check-equal? (length (regexp-match* #rx"<w:b/>" (part-of a "word/header1.xml"))) 6)       ; the words, and the five pieces of the number
  (check-eq? (with-story a 0 'header 'default words) a)
  (define b (again (with-story a 0 'header 'default "Acme Ltd{tab}{tab}Page {page}{line}{bold}Final")))
  (check-equal? (fourth (first (first (stories b)))) "Acme Ltd{tab}{tab}Page {page}{line}{bold}Final")
  ;; what is bold by its style, and what else a letter has
  (define styled (with-header "<w:p><w:r><w:rPr><w:b/><w:color w:val=\"FF0000\"/></w:rPr><w:t>Red</w:t></w:r></w:p>"))
  (define plain-red (again (with-story styled 0 'header 'default "Red")))
  (check-true (string-contains? (part-of plain-red "word/header1.xml") "<w:rPr><w:color w:val=\"FF0000\"/></w:rPr>"))
  (check-equal? (fourth (first (first (stories (again (with-page-numbers (with-story plain 0 'footer 'default "{bold}Acme") 0)))))) "{bold}Acme{plain}{line}Page {page} of {pages}"))

(test-case "a picture in a header"
  (define png (bytes-append #"\211PNG\r\n\32\n" #"not looked at"))
  (define (images d) (filter (lambda (n) (regexp-match? #rx"media/" n)) (map part-name (pkg-parts (docx->package d)))))
  (define a (again (with-story-picture plain 0 'header 'default png '(400 . 100))))
  (check-equal? (fourth (first (first (stories a)))) "{picture}")
  (check-equal? (images a) '("word/media/image1.png"))
  (check-true (string-contains? (part-of a "word/header1.xml") "cx=\"2743200\" cy=\"685800\""))
  (define b (again (with-story a 0 'header 'default "{picture}{tab}{tab}Acme")))
  ;; another one for it, and none
  (define c (again (with-story-picture b 0 'header 'default (bytes-append png #"2") '(10 . 10))))
  (check-equal? (fourth (first (first (stories c)))) "{picture}{tab}{tab}Acme")
  (check-equal? (length (images c)) 1)
  (check-equal? (images (again (with-story c 0 'header 'default "Acme"))) '())
  ;; a copy for another section has the picture too
  (define two (again (with-own-stories (with-section-break c (place c "Two") 'next-page) 1)))
  (check-equal? (map (lambda (l) (fourth (first l))) (stories two)) (make-list 2 "{picture}{tab}{tab}Acme"))
  ;; beside a page number too
  (define numbered (again (with-story c 0 'header 'default "{picture}{tab}{tab}{page}")))
  (check-equal? (fourth (first (first (stories (again (with-story-picture numbered 0 'header 'default png '(10 . 10))))))) "{picture}{tab}{tab}{page}")
  (check-exn #rx"Only PNG" (lambda () (with-story-picture plain 0 'header 'default #"hello" '(1 . 1)))))

(test-case "page numbers that start again"
  (check-equal? (docx-page-starts plain) '(5))
  (define two (again (with-section-break plain (place plain "Two") 'next-page)))
  (check-equal? (docx-page-starts two) '(5 #f))
  (define a (again (with-page-start two 1 1)))
  (check-equal? (docx-page-starts a) '(5 1))
  (check-equal? (docx-page-starts (again (with-page-start a 0 #f))) '(#f 1)))

(test-case "signature blocks"
  (define a (again (with-signatures plain (place plain "Three") '("Acme Ltd" "Beta GmbH" "Gamma SA") #f)))
  (check-true (string-contains? (text-of a) "Two words\nAcme Ltd\nBy: ____"))
  (check-true (string-contains? (text-of a) "Gamma SA"))
  (define at-end (again (with-signatures plain (sub1 (string-length (text-of plain))) '("Acme Ltd") track)))
  (check-true (string-suffix? (text-of at-end) "\n\n"))
  (check-equal? (string-trim (text-of (docx-with-body at-end (reject-all (docx-body at-end))))) (string-trim (text-of plain)))
  (check-equal? (list-revisions (accept-all (docx-body at-end))) '()))

(test-case "a picture in the text"
  (define png (bytes-append #"\211PNG\r\n\32\n" #"not looked at"))
  (define (pictures d) (for/list ([s (in-list (word-text-settings (docx->text d)))] #:when (eq? (third s) 'word-object)) (cons (first s) (fourth s))))
  (define at (+ 4 (place plain "Two words")))
  (define a (again (with-picture plain at png '(40 . 20) "A small one" #f)))
  (check-equal? (text-of a) (string-replace (text-of plain) "Two words" "Two \uFFFCwords"))
  (define its (first (pictures a)))
  (check-equal? (car its) at)
  (check-equal? (second its) 'image)
  (check-equal? (rest (fourth its)) (list 40 20 "A small one" png))
  ;; as wide as the text at most, 6.5 inches of 96, and with a line's room as high as it
  (define (size d) (take (rest (fourth (first (pictures d)))) 2))
  (check-equal? (size (again (with-picture plain at png '(6240 . 624) "" #f))) '(624 312/5))
  (check-equal? (second (size (again (with-picture plain at png '(100 . 9000) "" #f)))) 816)
  ;; the same again is another one, and both are kept
  (check-equal? (map car (pictures (again (with-picture a 0 png '(10 . 10) "" #f)))) (list 0 (add1 at)))
  (define tracked (again (with-picture plain at png '(40 . 20) "" track)))
  (check-equal? (for/list ([s (in-list (word-text-settings (docx->text tracked)))] #:when (eq? (third s) 'inserted)) (take s 2)) (list (list at (add1 at))))
  (check-exn #rx"Only PNG" (lambda () (with-picture plain at #"hello" '(1 . 1) "" #f))))

(test-case "a picture in the text gets another size and other words"
  (define png (bytes-append #"\211PNG\r\n\32\n" #"not looked at"))
  (define (picture-of d [n 0]) (list-ref (for/list ([s (in-list (word-text-settings (docx->text d)))] #:when (eq? (third s) 'word-object)) (take (rest (third (fourth s))) 3)) n))
  (define two (again (with-picture (with-picture plain 0 png '(40 . 20) "" #f) 1 png '(40 . 20) "" #f)))
  (define wide (again (with-picture-width two 1 100)))
  (check-equal? (list (picture-of wide 0) (picture-of wide 1)) '((40 20 #f) (100 50 #f)))
  (check-equal? (length (regexp-match* #rx"cx=\"952500\" cy=\"476250\"" (part-of wide (docx-main wide)))) 2)     ; the room for it, and the picture
  (define said (again (with-picture-description wide 0 "A \"blue\" box")))
  (check-equal? (list (picture-of said 0) (picture-of said 1)) '((40 20 "A \"blue\" box") (100 50 #f)))
  (check-equal? (picture-of (again (with-picture-description said 0 "")) 0) '(40 20 #f))
  (check-equal? (text-of said) (text-of two))
  (check-exn #rx"no picture here" (lambda () (with-picture-width two 2 100)))
  ;; an ornament is none once it says something, and a size as a part of the page's goes
  (define main (docx-main two))
  (define marked
    (let* ([its (part-of two main)]
           [its (regexp-replace #rx"(<wp:docPr [^>]*)/>" its "\\1><a:extLst xmlns:a=\"urn:a\"><a:ext uri=\"u\"><adec:decorative xmlns:adec=\"urn:adec\" val=\"1\"/></a:ext></a:extLst></wp:docPr>")]
           [its (regexp-replace #rx"</wp:inline>" its "<wp14:sizeRelH xmlns:wp14=\"urn:wp14\"><wp14:pctWidth>50000</wp14:pctWidth></wp14:sizeRelH></wp:inline>")])
      (open-docx (package->bytes (package-set (docx-pkg two) main (string->bytes/utf-8 its))))))
  (define (has? d words) (string-contains? (part-of d main) words))
  (check-true (and (has? marked "decorative") (has? marked "sizeRelH")))
  (define smaller (with-picture-width marked 0 20))
  (check-equal? (picture-of smaller 0) '(20 10 #f))
  (check-true (and (has? smaller "decorative") (not (has? smaller "sizeRelH"))))
  (check-false (has? (with-picture-description marked 0 "A box") "decorative")))

(test-case "the picture in a header is made smaller and described, and what stands at the right follows"
  (define png (bytes-append #"\211PNG\r\n\32\n" #"not looked at"))
  (define d (again (with-story-picture (again (with-story plain 0 'header 'default "Acme Ltd{tab}Memo{tab}Confidential")) 0 'header 'default png '(400 . 100))))
  (define its (docx-story-picture d 0 'header 'default))
  (check-equal? (/ (first its) (second its)) 4)
  (define small (again (with-story-picture-description (again (with-story-picture-width d 0 'header 'default 40)) 0 'header 'default "Acme's mark")))
  (check-equal? (docx-story-picture small 0 'header 'default) '(40 10 "Acme's mark"))
  (check-equal? (fourth (first (first (stories small)))) "{picture}Acme Ltd{tab}Memo{tab}Confidential")
  (check-equal? (stops small "word/header1.xml") '() "the middle is in the middle again")
  (check-false (docx-story-picture plain 0 'header 'default))
  (check-exn #rx"no picture here" (lambda () (with-story-picture-width plain 0 'header 'default 40))))

;; What a header shows on a page: its words, and the ranges of a property in them
(define (words-of s) (word-text-string (story-text s)))
(define (said s . keys) (for/list ([one (in-list (word-text-settings (story-text s)))] #:when (memq (third one) keys)) one))
(test-case "a header as a text"
  (define (header-of words) (first (cdr (first (docx-stories (again (with-story plain 0 'header 'default words)))))))
  (define its (header-of "{bold}Acme{plain}{tab}Memo{tab}Page {page} of {pages}{line}Second"))
  (check-equal? (words-of its) "Acme\tMemo\tPage 1 of 1\nSecond\n")
  (check-equal? (said its 'bold 'word-field) '((0 4 bold #t) (15 16 word-field " PAGE ") (20 21 word-field " NUMPAGES ")))
  (check-equal? (map first (fourth (first (said its 'word-tabs)))) '("center" "right"))
  (check-equal? (story-distance its) 700))

(test-case "a header shows what stands in its frames and text boxes"
  (define (shown . inside)
    (define header
      (string-append "<w:hdr " wml-namespaces " xmlns:v=\"urn:schemas-microsoft-com:vml\" xmlns:mc=\"http://schemas.openxmlformats.org/markup-compatibility/2006\""
                     " xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\">" (string-append* inside) "</w:hdr>"))
    (define body (string-append (p "One") "<w:sectPr><w:headerReference w:type=\"default\" r:id=\"rId14\"/></w:sectPr>"))
    (define its (first (cdr (first (docx-stories (open-docx (make-package (doc-xml body) #:parts (list (cons "word/header1.xml" header)))))))))
    (list (story-words its) (words-of its) (map cddr (said its 'align))))
  (define (box words) (format "<w:txbxContent><w:p><w:r><w:t>~a</w:t></w:r></w:p></w:txbxContent>" words))
  (define (vml style words) (format "<w:pict><v:oval style=\"position:absolute;~a\"><v:textbox>~a</v:textbox></v:oval></w:pict>" style (box words)))
  (check-equal? (cdr (shown "<w:p><w:r>" (vml "mso-position-horizontal:center" "7") "</w:r></w:p>")) '("7\n" ((align center))))
  (check-equal? (cdr (shown "<w:p><w:r><w:t>Acme</w:t></w:r></w:p><w:p><w:r><mc:AlternateContent><mc:Choice Requires=\"wps\"><w:drawing><wp:anchor><wp:positionH relativeFrom=\"margin\"><wp:align>right</wp:align></wp:positionH>"
                            (box "8") "</wp:anchor></w:drawing></mc:Choice><mc:Fallback>" (vml "" "8") "</mc:Fallback></mc:AlternateContent></w:r></w:p>"))
                '("Acme\n8\n" ((align end))) "a shape that is written twice is shown once")
  (define framed (shown "<w:p><w:pPr><w:framePr w:hAnchor=\"margin\" w:xAlign=\"right\"/><w:jc w:val=\"left\"/></w:pPr><w:r><w:t>9</w:t></w:r></w:p>"))
  (check-equal? framed '("9" "9\n" ((align end)))))

(test-case "a header's pictures: one in the line, ones that float, and one behind the whole page"
  (define png (bytes-append #"\211PNG\r\n\32\n" #"not looked at"))
  (define (picture place wide high)
    (format "<w:r><w:drawing>~a<a:graphic xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\"><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"><a:blip r:embed=\"rId7\"/></a:graphicData></a:graphic>~a</w:drawing></w:r>"
            (string-append (if place (format "<wp:anchor><wp:positionH relativeFrom=\"margin\">~a</wp:positionH>" place) "<wp:inline>") (format "<wp:extent cx=\"~a\" cy=\"~a\"/>" (* 9525 wide) (* 9525 high)))
            (if place "</wp:anchor>" "</wp:inline>")))
  (define relations "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId7\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/image\" Target=\"media/logo.png\"/></Relationships>")
  (define (shown . inside)
    (define header
      (string-append "<w:hdr " wml-namespaces " xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\"><w:p>" (string-append* inside) "</w:p></w:hdr>"))
    (define body (string-append (p "One") "<w:sectPr><w:headerReference w:type=\"default\" r:id=\"rId14\"/></w:sectPr>"))
    (define its
      (first (cdr (first (docx-stories (open-docx (package-set (make-package (doc-xml body) #:parts (list (cons "word/header1.xml" header) (cons "word/_rels/header1.xml.rels" relations))) "word/media/logo.png" png)))))))
    (list (words-of its) (map cddr (said its 'align)) (for/list ([s (in-list (said its 'word-object))]) (list (first s) (first (fourth s)) (take (cdr (third (fourth s))) 2) (equal? (fifth (third (fourth s))) png)))
          (map (lambda (s) (map first (fourth s))) (said its 'word-tabs))))
  (define words "<w:r><w:t>Acme</w:t></w:r>")
  (check-equal? (shown (picture #f 40 10) words) '("\uFFFCAcme\n" () ((0 image (40 10) #t)) ()) "the bytes are found by the header's own references")
  (check-equal? (shown (picture "<wp:align>right</wp:align>" 40 10) words) '("Acme\t\uFFFC\n" () ((5 image (40 10) #t)) (("right"))))
  (check-equal? (shown (picture "<wp:align>center</wp:align>" 40 10)) '("\uFFFC\n" ((align center)) ((0 image (40 10) #t)) ()))
  (check-equal? (shown words (picture "<wp:posOffset>0</wp:posOffset>" 40 10)) '("\uFFFCAcme\n" () ((0 image (40 10) #t)) ()))
  (check-equal? (shown words (picture "<wp:posOffset>0</wp:posOffset>" 600 800)) '("Acme\n" () () ())))
