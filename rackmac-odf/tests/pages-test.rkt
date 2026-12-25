#lang racket/base
;; The headers, footers and pages of OpenDocument texts, and new pictures, shown and written back.
(require racket/list racket/string rackunit "../../rackmac-docx/main.rkt" (only-in "../../rackmac-docx/xml.rkt" x-attr x-name x-attrs x-elements) "../../rackmac-docx/office-file.rkt"
         "../as-word.rkt" "../from-word.rkt" "../package.rkt" "build.rkt" "editing.rkt")

(define (layout name [margins "fo:margin=\"1in\""] #:header [header ""] #:footer [footer ""])
  (format "<style:page-layout style:name=\"~a\"><style:page-layout-properties fo:page-width=\"8.5in\" fo:page-height=\"11in\" ~a/><style:header-style>~a</style:header-style><style:footer-style>~a</style:footer-style></style:page-layout>"
          name margins header footer))
(define high "<style:header-footer-properties fo:min-height=\"0.5in\" fo:margin-bottom=\"0.2in\"/>")
(define (master name inside #:layout [layout "L1"] #:next [next #f])
  (format "<style:master-page style:name=\"~a\" style:page-layout-name=\"~a\"~a>~a</style:master-page>" name layout (if next (format " style:next-style-name=\"~a\"" next) "") inside))
(define look "<style:style style:name=\"MT1\" style:family=\"text\"><style:text-properties fo:font-weight=\"bold\"/></style:style>")
(define (file automatic masters #:body [body "<text:p>Dear all</text:p>"] #:own [own ""])
  (odf 'text body #:automatic own #:common "<style:style style:name=\"Standard\" style:family=\"paragraph\"/>"
       #:masters (string-append "<office:automatic-styles>" automatic "</office:automatic-styles><office:master-styles>" masters "</office:master-styles>")))
(define (document bytes) (open-docx (odt->word bytes)))
;; odt -> odt, changed by a command
(define (commanded bytes . changes) (word->odt (docx->bytes (for/fold ([d (document bytes)]) ([c changes]) (c d)))))
(define (stories bytes) (for/list ([s (cdr (first (docx-stories (document bytes))))]) (list (story-kind s) (story-type s) (story-words s))))
(define (page-of-it bytes) (let ([p (first (docx-pages (document bytes)))]) (map (lambda (f) (f p)) (list page-width page-height page-top page-bottom page-left page-right))))
(define (styles bytes) (part-text bytes "styles.xml"))
(define (has? bytes . parts) (for ([part parts]) (check-true (string-contains? (styles bytes) part) (format "~a in ~a" part (styles bytes)))))
;; every style that the master pages name is in styles.xml
(define (check-styles bytes)
  (define s (styles bytes))
  (define masters (cadr (regexp-match #rx"<office:master-styles>(.*)</office:master-styles>" s)))
  (for ([name (map cadr (regexp-match* #rx"(?:text:style-name|style:page-layout-name)=\"([^\"]*)\"" masters #:match-select values))])
    (check-true (string-contains? s (format "style:name=\"~a\"" name)) name)))

(define both
  (file (string-append look (layout "L1" #:header high))
        (master "Standard" "<style:header><text:p>Our <text:span text:style-name=\"MT1\">firm</text:span></text:p></style:header><style:footer><text:p>Page <text:page-number text:select-page=\"current\">1</text:page-number> of <text:page-count>3</text:page-count></text:p></style:footer>")))

(test-case "what is shown"
  (check-equal? (stories both) '((header default "Our {bold}firm") (footer default "Page {page} of {pages}")))
  ;; the header stands under the margin and the text under the header
  (check-equal? (page-of-it both) '(12240 15840 2160 1680 1440 1440))
  (check-equal? (stories (file (layout "L1") (master "Standard" "<style:header style:display=\"false\"><text:p>No</text:p></style:header>"))) '())
  (check-equal? (stories (odf 'text "<text:p>a</text:p>")) '()))

(test-case "words of a header and a footer"
  (define new (commanded both (lambda (d) (with-story d 0 'header 'default "Our new {bold}firm"))))
  (check-equal? (stories new) '((header default "Our new {bold}firm") (footer default "Page {page} of {pages}")))
  (has? new "<text:p>Our new <text:span text:style-name=\"MT1\">firm</text:span></text:p>")
  (check-equal? (part-text new "content.xml") (part-text both "content.xml"))
  (check-equal? (page-of-it new) (page-of-it both))
  (check-styles new)
  (define lines (commanded both (lambda (d) (with-story d 0 'footer 'default "{bold}Page{plain} {page} of {pages}{line}Secret"))))
  (check-equal? (stories lines) '((header default "Our {bold}firm") (footer default "{bold}Page{plain} {page} of {pages}{line}Secret")))
  (check-styles lines)
  ;; with a change of the text at the same time
  (define all (word->odt (docx->bytes (let ([d (with-story (document both) 0 'header 'default "Us")]) (docx-with-text d ((typed 0 0 "x") (docx->text d)))))))
  (check-equal? (words all) "xDear all\n")
  (check-equal? (first (stories all)) '(header default "Us")))

(test-case "a header and page numbers where there were none"
  (for ([b (list (file (layout "L1") (master "Standard" "")) (odf 'text "<text:p>a</text:p>"))])
    (define new (commanded b (lambda (d) (with-page-numbers d 0)) (lambda (d) (with-story d 0 'header 'default "Left{tab}Middle{tab}Right"))))
    (check-equal? (stories new) '((header default "Left{tab}Middle{tab}Right") (footer default "Page {page} of {pages}")))
    ;; the text stays where it was
    (check-equal? (page-of-it new) (page-of-it b))
    (has? new "<text:page-number text:select-page=\"current\">" "<text:page-count>" "fo:text-align=\"center\"" "<style:tab-stops>" "style:type=\"right\"" "fo:min-height=")
    (check-styles new)))

(test-case "the first page"
  (define on (commanded both (lambda (d) (with-first-page d 0 #t))))
  (check-equal? (stories on) '((header first "") (header default "Our {bold}firm") (footer first "") (footer default "Page {page} of {pages}")))
  (has? on "<style:header-first>" "<style:footer-first>")
  (define said (commanded on (lambda (d) (with-story d 0 'header 'first "Welcome"))))
  (check-equal? (first (stories said)) '(header first "Welcome"))
  (check-equal? (stories (commanded said (lambda (d) (with-first-page d 0 #f)))) (stories both))
  ;; one that has only the header's: its footer is that of all pages until it is changed
  (define half
    (file (layout "L1") (master "Standard" "<style:header><text:p>H</text:p></style:header><style:header-first><text:p>H1</text:p></style:header-first><style:footer><text:p>F</text:p></style:footer>")))
  (check-equal? (stories half) '((header first "H1") (header default "H") (footer first "F") (footer default "F")))
  (check-equal? (stories (commanded half (lambda (d) (with-story d 0 'footer 'first "F1")))) '((header first "H1") (header default "H") (footer first "F1") (footer default "F")))
  (check-equal? (stories (commanded half (lambda (d) (with-story d 0 'footer 'default "All")))) '((header first "H1") (header default "H") (footer first "F") (footer default "All"))))

(define letter
  (file (string-append (layout "L1") (layout "L2"))
        (string-append (master "Standard" "<style:footer><text:p>Later</text:p></style:footer>") (master "First_20_Page" "<style:header><text:p>Letterhead</text:p></style:header>" #:layout "L2" #:next "Standard"))
        #:own "<style:style style:name=\"P1\" style:family=\"paragraph\" style:master-page-name=\"First_20_Page\"/>"
        #:body "<text:p text:style-name=\"P1\">Dear all</text:p>"))
(test-case "a letter whose first page is of a kind of its own"
  (check-equal? (stories letter) '((header first "Letterhead") (footer default "Later")))
  (define new (commanded letter (lambda (d) (with-story d 0 'header 'first "New head")) (lambda (d) (with-story d 0 'header 'default "Page two"))))
  (check-equal? (stories new) '((header first "New head") (header default "Page two") (footer default "Later")))
  (check-regexp-match #rx"\"First_20_Page\"[^>]*><style:header><text:p>New head" (styles new))
  (check-exn #rx"a kind of its own" (lambda () (commanded letter (lambda (d) (with-first-page d 0 #f))))))

(test-case "paper and margins"
  (define (changed bytes) (commanded bytes (lambda (d) (with-pages d '(0) (lambda (p) (struct-copy page p [width 16838] [height 11906] [top 2400] [left 720]))))))
  (define new (changed both))
  (check-equal? (page-of-it new) '(16838 11906 2400 1680 720 1440))
  (has? new "style:print-orientation=\"landscape\"" "fo:margin-top=\"72pt\"" "fo:min-height=\"48pt\"")
  (check-equal? (stories new) (stories both))
  ;; less than the header is high with the margin
  (check-equal? (third (page-of-it (commanded both (lambda (d) (with-pages d '(0) (lambda (p) (struct-copy page p [top 700]))))))) 700)
  ;; all pages of a letter, each with what it has
  (define both-kinds (changed letter))
  (check-equal? (take (page-of-it both-kinds) 2) '(16838 11906))
  (check-equal? (length (regexp-match* #rx"fo:page-width=\"841.90pt\"" (styles both-kinds))) 2)
  (check-equal? (stories both-kinds) (stories letter))
  (check-equal? (take (page-of-it (changed (odf 'text "<text:p>a</text:p>"))) 2) '(16838 11906)))

(test-case "what cannot be kept is refused"
  (define two (file (string-append (layout "L1") (layout "L2")) (string-append (master "Standard" "<style:header><text:p>H</text:p></style:header>") (master "Wide" "" #:layout "L2"))
                    #:own "<style:style style:name=\"P1\" style:family=\"paragraph\" style:master-page-name=\"Wide\"/>" #:body "<text:p>a</text:p><text:p text:style-name=\"P1\">b</text:p>"))
  (check-exn #rx"more than one kind" (lambda () (commanded two (lambda (d) (with-pages d '(0) (lambda (p) (struct-copy page p [top 2400])))))))
  (define listed (file (layout "L1") (master "Standard" "<style:header><text:list><text:list-item><text:p>H</text:p></text:list-item></text:list></style:header>")))
  (check-exn #rx"with a list" (lambda () (commanded listed (lambda (d) (with-story d 0 'header 'default "x")))))
  ;; and the text of such a file can be changed all the same
  (check-equal? (words (edited listed (typed 0 0 "x"))) "xDear all\n")
  (check-exn #rx"pages begin with" (lambda () (commanded both (lambda (d) (with-page-start d 0 5))))))

(test-case "the places of tabs"
  (define tabbed
    (odf 'text "<text:p text:style-name=\"P1\">a<text:tab/>b</text:p>"
         #:common "<style:style style:name=\"Standard\" style:family=\"paragraph\"><style:paragraph-properties><style:tab-stops><style:tab-stop style:position=\"1in\"/></style:tab-stops></style:paragraph-properties></style:style>"
         #:automatic "<style:style style:name=\"P1\" style:family=\"paragraph\" style:parent-style-name=\"Standard\"><style:paragraph-properties><style:tab-stops><style:tab-stop style:position=\"2in\" style:type=\"right\" style:leader-style=\"dotted\" style:leader-text=\".\"/></style:tab-stops></style:paragraph-properties></style:style>"))
  (check-equal? (map third (settings-of tabbed 'word-tabs)) '((("right" 2880 "dot"))))
  (define new (edited tabbed (typed 0 0 "x")))
  (check-true (string-contains? (content new) "<text:p text:style-name=\"P1\">xa")))

(test-case "new pictures"
  (define png (bytes-append #"\211PNG\r\n\32\n" #"not looked at"))
  (define (pictures bytes) (for/list ([s (settings-of bytes 'word-object)]) (cons (first s) (rest (third (third s))))))
  (define (names bytes) (filter (lambda (n) (string-prefix? n "Pictures/")) (office-part-names (open-odf bytes 'text))))
  (define new (commanded both (lambda (d) (with-picture d 5 png '(40 . 20) "A small one" #f)) (lambda (d) (with-picture d 0 png '(80 . 40) "" #f))))
  (check-equal? (words new) "\uFFFCDear \uFFFCall\n")
  (check-equal? (pictures new) (list (list 0 80 40 #f png) (list 6 40 20 "A small one" png)))
  ;; the bytes are there once, and the list of parts has them
  (check-equal? (length (names new)) 1)
  (check-equal? (office-part (open-odf new 'text) (first (names new)) 1000) png)
  (check-true (string-contains? (part-text new "META-INF/manifest.xml") (format "manifest:full-path=\"~a\" manifest:media-type=\"image/png\"" (first (names new)))))
  (check-true (string-contains? (content new) "text:anchor-type=\"as-char\" svg:width=\"60pt\" svg:height=\"30pt\""))
  (check-equal? (stories new) (stories both))
  ;; it stays as it is when the words round it change, and goes with them
  (define typed-in (edited new (typed 1 1 "x")))
  (check-equal? (words typed-in) "\uFFFCxDear \uFFFCall\n")
  (check-equal? (map rest (pictures typed-in)) (map rest (pictures new)))
  (check-equal? (length (pictures (edited new (typed 0 3 "")))) 1)
  (define tracked (commanded both (lambda (d) (with-picture d 5 png '(40 . 20) "" '("Ann" "2026-12-24T10:00:00")))))
  (check-equal? (settings-of tracked 'inserted) '((5 6 ("Ann" "2026-12-24T10:00:00"))))
  ;; a logo in the header
  (define logo (commanded both (lambda (d) (with-story-picture d 0 'header 'default png '(40 . 20)))))
  (check-equal? (first (stories logo)) '(header default "{picture}Our {bold}firm"))
  (check-equal? (length (names logo)) 1)
  (check-styles logo)
  (check-equal? (first (stories (commanded logo (lambda (d) (with-story d 0 'header 'default "{picture}Us"))))) '(header default "{picture}Us"))
  ;; and the text of a file with one can be changed
  (check-equal? (words (edited logo (typed 0 0 "x"))) "xDear all\n")
  (define linked (file (layout "L1") (master "Standard" "<style:header><text:p><text:a xlink:type=\"simple\" xlink:href=\"https://example.org\">Us</text:a> here</text:p></style:header>")))
  (has? (commanded linked (lambda (d) (with-story d 0 'header 'default "Us there"))) "xlink:href=\"https://example.org\">Us</text:a> there"))

(test-case "a picture gets another size and other words"
  (define png (bytes-append #"\211PNG\r\n\32\n" #"not looked at"))
  (define (picture-of bytes) (take (rest (third (third (first (settings-of bytes 'word-object))))) 3))
  (define new (commanded both (lambda (d) (with-picture d 5 png '(40 . 20) "" #f))))
  (define changed (commanded new (lambda (d) (with-picture-width d 5 100)) (lambda (d) (with-picture-description d 5 "Blue & white"))))
  (check-equal? (picture-of changed) '(100 50 "Blue & white"))
  (check-true (string-contains? (content changed) "svg:width=\"75pt\" svg:height=\"37.50pt\""))
  (check-true (string-contains? (content changed) "<svg:desc>Blue &amp; white</svg:desc></draw:frame>"))
  (check-equal? (words changed) (words new))
  (check-equal? (picture-of (commanded changed (lambda (d) (with-picture-description d 5 "")))) '(100 50 #f))
  ;; what LibreOffice wrote round it stays, and a size as a part of the page's goes
  (define theirs
    (odf 'text (string-append "<text:p>Dear <draw:frame draw:name=\"P\" text:anchor-type=\"as-char\" svg:width=\"72pt\" style:rel-width=\"50%\" svg:height=\"36pt\" style:rel-height=\"scale\">"
                              "<draw:image xlink:href=\"Pictures/a.png\"/><svg:title>Old</svg:title><svg:desc>Longer</svg:desc></draw:frame></text:p>")
         #:more (list (cons "Pictures/a.png" png))))
  (check-equal? (picture-of theirs) '(96 48 "Old"))
  (check-true (string-contains? (content (commanded theirs (lambda (d) (with-picture-description d 5 "New")))) "<svg:title>New</svg:title><svg:desc>Longer</svg:desc>"))
  (check-false (string-contains? (content (commanded theirs (lambda (d) (with-picture-description d 5 "")))) "Longer"))
  (check-true (string-contains? (content (commanded theirs (lambda (d) (with-picture-width d 5 48)))) "draw:name=\"P\" text:anchor-type=\"as-char\" svg:width=\"36pt\" svg:height=\"18pt\"><")))
