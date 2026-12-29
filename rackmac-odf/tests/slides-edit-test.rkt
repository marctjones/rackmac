#lang racket/base
;; What a person changes in an OpenDocument presentation. Each file that comes out is read again as a new one.
(require rackunit racket/list racket/string "build.rkt" "../package.rkt" "../slide-places.rkt" "../slides-edit.rkt" "../slides.rkt"
         "../../rackmac-docx/office-file.rkt" "../../rackmac-docx/xml.rkt" "../../rackmac-slides/main.rkt"
         (only-in "../../rackmac-pptx/main.rkt" movable-box movable-place movable-resize? paragraph-look-align paragraph-look-stretches))
(module+ sample (provide changed-sample))

(define file (sample "slides.odp"))
(define p (open-odf-slides file))
(define (again p) (open-odf-slides (odf-slides-bytes p)))
(define (deck p) (slides-view-deck (read-odf-slides (odf-slides-bytes p))))
(define (slide-of p name) (findf (lambda (s) (equal? (hash-ref (slide-attrs s) 'part) name)) (deck-slides (deck p))))
(define (frame-at p name place) (findf (lambda (f) (equal? (hash-ref (frame-attrs f) 'place #f) place)) (slide-frames (slide-of p name))))
(define (looks p name place) (hash-ref (frame-attrs (frame-at p name place)) 'looks))
(define (things p name) (hash-ref (slide-attrs (slide-of p name)) 'things))
(define (notes p name) (hash-ref (slide-attrs (slide-of p name)) 'notes-words))
(define (marks p name place key) (for*/list ([l (looks p name place)] [s (paragraph-look-stretches l)]) (list (first s) (second s) (hash-ref (third s) key #f))))
(define (box p name place) (let ([m (findf (lambda (m) (equal? (movable-place m) place)) (hash-ref (slide-attrs (slide-of p name)) 'movables))]) (and m (movable-box m))))
(define (movable p name place) (findf (lambda (m) (equal? (movable-place m) place)) (hash-ref (slide-attrs (slide-of p name)) 'movables)))
(define-check (check-box b x y w h) (unless (andmap (lambda (a b) (< (abs (- a b)) 0.05)) (list (rect-x b) (rect-y b) (rect-w b) (rect-h b)) (list x y w h)) (fail-check (format "~s" b))))
(define old "Old slides é 日本語")
(define points-words "First\nNested\nBold words")
(define (refused? thunk) (with-handlers ([exn:fail:user? exn-message]) (thunk) #f))

(test-case "without changes it is the file as it was"
  (check-equal? (odf-slides-bytes p) file)
  (check-equal? (odf-slides-names p) (list old "Points" "Table"))
  (check-equal? (odf-words p "Points" '(1)) points-words))

(test-case "words"
  (define new (with-odf-words p "Points" '(1) points-words "First\nand more\nNested\nBold letters"))
  (check-equal? (odf-words (again new) "Points" '(1)) "First\nand more\nNested\nBold letters")
  (check-equal? (map third (marks new "Points" '(1) 'bold)) (map third (marks new "Points" '(1) 'bold)))
  (check-true (last (map third (marks new "Points" '(1) 'bold))))
  (check-equal? (refused? (lambda () (with-odf-words p "Points" '(1) "other" "x"))) "The slides have changed since. Try it again.")
  (check-equal? (refused? (lambda () (with-odf-words p "gone" '(1) "other" "x"))) "The slides have changed since. Try it again.")
  ;; what was not changed is the same in the file, but for what no longer fits: the small picture of the first slide
  (define-values (a b) (values (open-odf file 'slides) (open-odf (odf-slides-bytes new) 'slides)))
  (for ([n (office-part-names a)] #:unless (or (member n '("content.xml" "META-INF/manifest.xml")) (regexp-match? #rx"^Thumbnails|/$" n))) (check-equal? (office-part b n content-most) (office-part a n content-most) n))
  (check-false (member "Thumbnails/thumbnail.png" (office-part-names b)))
  (define (pages f) (pages-in (office-tree f "content.xml" content-most)))
  (check-equal? (third (pages b)) (third (pages a))))

(test-case "a cell of a table"
  (define cell (for*/first ([f (slide-frames (slide-of p "Table"))] #:when (eq? (frame-kind f) 'table)) (append (hash-ref (frame-attrs f) 'place) '())))
  (define place (for/first ([(e place) (element-places (third (pages-in (office-tree (open-odf file 'slides) "content.xml" content-most))))] #:when (and (eq? (x-name e) 'table:table-cell) (equal? (x-text e) "1.2"))) place))
  (check-equal? (take place (length cell)) cell)
  (define new (with-odf-words p "Table" place "1.2" "other\nlines"))
  (check-equal? (odf-words (again new) "Table" place) "other\nlines")
  (check-not-false (refused? (lambda () (with-odf-words p "Table" cell "" "x"))) "a table has no words of its own"))

(test-case "notes, also where there were none"
  (check-equal? (notes (with-odf-notes p old "Notes for slide one" "Other\nnotes") old) "Other\nnotes")
  (check-equal? (notes (with-odf-notes p "Points" "" "New") "Points") "New")
  (define bare (open-odf-slides (odf 'slides "<draw:page draw:name=\"a\" draw:master-page-name=\"M\"/>")))
  (check-equal? (notes (with-odf-notes bare "a" "" "New") "a") "New")
  (check-not-false (refused? (lambda () (with-odf-notes bare "a" "x" "New")))))

(test-case "how letters look"
  (define bold (with-odf-look p "Points" '(1) points-words '(0 . 3) 'bold))
  (check-equal? (take (marks bold "Points" '(1) 'bold) 2) '((0 3 #t) (3 5 #f)))
  (check-equal? (marks (with-odf-look bold "Points" '(1) points-words '(0 . 3) 'bold) "Points" '(1) 'bold) (marks (with-odf-look p "Points" '(1) points-words '(0 . 3) '(size . 32)) "Points" '(1) 'bold) "and back")
  (check-equal? (remove-duplicates (map third (marks (with-odf-look p "Points" '(1) points-words #f '(color . "#FF0000")) "Points" '(1) 'color))) '("#ff0000"))
  (check-equal? (first (marks (with-odf-look p "Points" '(1) points-words '(1 . 1) '(size . 40)) "Points" '(1) 'size)) '(0 5 40.0) "the word that the caret is in")
  (check-equal? (map paragraph-look-align (looks (with-odf-look p "Points" '(1) points-words '(7 . 8) '(align . center)) "Points" '(1))) '(left center left))
  (define-values (before after) (values (marks p "Points" '(1) 'size) (marks (with-odf-look p "Points" '(1) points-words #f 'larger) "Points" '(1) 'size)))
  (check-true (andmap (lambda (a b) (< (third a) (third b))) before after))
  (check-regexp-match #rx"[.]pptx files only" (refused? (lambda () (with-odf-look p "Points" '(1) points-words #f '(list . bullet))))))

(test-case "where things are"
  (define m (movable p "Points" '(1)))
  (check-true (movable-resize? m))
  (define new (with-odf-box p "Points" m (rect 100 110 300 200)))
  (check-box (box new "Points" '(1)) 100 110 300 200)
  (check-not-false (refused? (lambda () (with-odf-box new "Points" m (rect 1 1 1 1)))) "it is no longer there")
  (define drawn
    (open-odf-slides (odf 'slides (string-append "<draw:page draw:name=\"a\" draw:master-page-name=\"M\"><draw:line svg:x1=\"3in\" svg:y1=\"1in\" svg:x2=\"1in\" svg:y2=\"2in\"/>"
                                                 "<draw:g><draw:rect svg:x=\"1in\" svg:y=\"1in\" svg:width=\"1in\" svg:height=\"1in\"/><draw:rect svg:x=\"3in\" svg:y=\"1in\" svg:width=\"1in\" svg:height=\"2in\"/></draw:g>"
                                                 "<draw:rect svg:width=\"2in\" svg:height=\"1in\" draw:transform=\"rotate (0.5) translate (2in 2in)\"/><draw:connector svg:x1=\"3in\" svg:y1=\"1in\" svg:x2=\"1in\" svg:y2=\"2in\"/></draw:page>"))))
  (define (moved place b) (with-odf-box drawn "a" (movable drawn "a" place) b))
  (check-box (box drawn "a" '(0)) 72 72 144 72)
  (define line (moved '(0) (rect 10 20 72 36)))
  (check-box (box line "a" '(0)) 10 20 72 36)
  (check-regexp-match #rx"svg:x1=\"2.89[0-9]*cm\"" (office-part (open-odf (odf-slides-bytes line) 'slides) "content.xml" content-most) "it still goes from right to left")
  (check-box (box drawn "a" '(1)) 72 72 216 144)
  (check-box (box (moved '(1) (rect 82 92 216 144)) "a" '(1)) 82 92 216 144)
  (define turned (box drawn "a" '(2)))
  (check-false (movable-resize? (movable drawn "a" '(2))))
  (check-box (box (moved '(2) (rect (+ 20 (rect-x turned)) (rect-y turned) (rect-w turned) (rect-h turned))) "a" '(2)) (+ 20 (rect-x turned)) (rect-y turned) (rect-w turned) (rect-h turned))
  (check-false (movable drawn "a" '(3)) "what is glued to others"))

(define dot #"GIF89a\1\0\1\0\200\0\0\377\377\377\0\0\0,\0\0\0\0\1\0\1\0\0\2\2D\1\0;")
(test-case "what is put on a slide, copied, ordered and taken off"
  (define with-box (with-odf-text-box p "Points"))
  (define place (odf-last-place with-box "Points"))
  (define typed (with-odf-words with-box "Points" place "" "Here"))
  (check-equal? (odf-words (again typed) "Points" place) "Here")
  (check-equal? (length (things typed "Points")) (add1 (length (things p "Points"))))
  (define thing (last (things typed "Points")))
  (define to-back (with-odf-thing-order typed "Points" thing 'back))
  (check-equal? (cdr (first (things to-back "Points"))) (cdr thing))
  (check-equal? (notes to-back "Points") "")
  (define copy (with-odf-copy typed old typed "Points" thing))
  (check-equal? (odf-words (again copy) old (odf-last-place copy old)) "Here")
  (define without (with-odf-copy p old typed "Points" thing))
  (check-equal? (odf-words (again without) old (odf-last-place without old)) "Here" "its style is put in too")
  (check-false (member thing (things (without-odf-thing typed "Points" thing) "Points")))
  (define picture (with-odf-picture p "Points" dot '(10 . 10)))
  (define all (office-part-names (open-odf (odf-slides-bytes picture) 'slides)))
  (check-not-false (member "Pictures/rackmac1.gif" all))
  (check-regexp-match #rx"Pictures/rackmac1.gif" (office-part (open-odf (odf-slides-bytes picture) 'slides) "META-INF/manifest.xml" content-most))
  (check-equal? (frame-kind (frame-at picture "Points" (odf-last-place picture "Points"))) 'image)
  (check-equal? (hash-count (hash-ref (deck-meta (slides-view-deck (read-slides-of picture))) 'pictures)) (add1 (hash-count (hash-ref (deck-meta (slides-view-deck (read-slides-of p))) 'pictures))))
  (define off (without-odf-thing picture "Points" (last (things picture "Points"))))
  (check-false (member "Pictures/rackmac1.gif" (office-part-names (open-odf (odf-slides-bytes off) 'slides))) "what was taken off is not in the file")
  (define later (again picture))
  (check-false (member "Pictures/rackmac1.gif" (office-part-names (open-odf (odf-slides-bytes (without-odf-thing later "Points" (last (things later "Points")))) 'slides))) "nor after it was saved")
  (check-not-false (refused? (lambda () (with-odf-picture p "Points" #"nothing" '(1 . 1))))))

(test-case "what goes takes its animation along"
  (define its
    (open-odf-slides (odf 'slides (string-append "<draw:page draw:name=\"a\" draw:master-page-name=\"M\"><draw:rect xml:id=\"i1\" draw:id=\"i1\" svg:x=\"1in\" svg:y=\"1in\" svg:width=\"1in\" svg:height=\"1in\"/><draw:rect draw:id=\"i2\"/>"
                                                 "<anim:par xmlns:anim=\"urn:oasis:names:tc:opendocument:xmlns:animation:1.0\" xmlns:smil=\"urn:oasis:names:tc:opendocument:xmlns:smil-compatible:1.0\"><anim:par><anim:set smil:targetElement=\"i1\"/></anim:par><anim:par><anim:set smil:targetElement=\"i2\"/></anim:par></anim:par></draw:page>"))))
  (define (content p) (bytes->string/utf-8 (office-part (open-odf (odf-slides-bytes p) 'slides) "content.xml" content-most)))
  (define without (content (without-odf-thing its "a" '(0 . "i1"))))
  (check-equal? (length (regexp-match* #rx"<anim:par" without)) 2)
  (check-false (regexp-match? #rx"i1" without))
  (define twice (content (with-odf-slide-copied its "a")))
  (check-equal? (length (regexp-match* #rx"targetElement=\"i1\"" twice)) 1)
  (check-equal? (length (regexp-match* #rx"\"i1-1\"" twice)) 3))

(test-case "slides: moved, copied, taken out and added"
  (check-equal? (odf-slides-names (again (with-odf-slide-moved p old 2))) (list "Points" "Table" old))
  (check-equal? (odf-slides-names (again (with-odf-slide-moved p "Table" 0))) (list "Table" old "Points"))
  (define copied (with-odf-slide-copied p "Points"))
  (check-equal? (odf-slides-names (again copied)) (list old "Points" "page4" "Table"))
  (check-equal? (odf-words copied "page4" '(1)) points-words)
  (check-equal? (odf-slides-names (again (without-odf-slide p "Points"))) (list old "Table"))
  (define added (with-odf-slide-added p old))
  (check-equal? (odf-slides-names (again added)) (list old "page4" "Points" "Table"))
  (check-equal? (for/list ([f (slide-frames (slide-of added "page4"))]) (hash-ref (frame-attrs f) 'hint #f)) '("Click to add a title" "Click to add text") "after a title one with a text")
  (define typed (with-odf-words added "page4" '(1) "" "One\nTwo"))
  (check-equal? (odf-words (again typed) "page4" '(1)) "One\nTwo")
  (check-false (hash-ref (frame-attrs (frame-at typed "page4" '(1))) 'hint #f))
  (define none (for/fold ([p p]) ([n (odf-slides-names p)]) (without-odf-slide p n)))
  (check-equal? (odf-slides-names (again none)) '())
  (check-equal? (length (odf-slides-names (again (with-odf-slide-added none #f)))) 1))

(test-case "a link to a slide that is gone is gone too"
  (define its (open-odf-slides (odf 'slides (string-append "<draw:page draw:name=\"a\" draw:master-page-name=\"M\"><draw:frame svg:width=\"1in\" svg:height=\"1in\"><draw:text-box><text:p>to <text:a xlink:href=\"#b\">there</text:a></text:p></draw:text-box></draw:frame></draw:page>"
                                                           "<draw:page draw:name=\"b\" draw:master-page-name=\"M\"/><presentation:settings><presentation:show presentation:name=\"s\" presentation:pages=\"a,b\"/></presentation:settings>"))))
  (define content (bytes->string/utf-8 (office-part (open-odf (odf-slides-bytes (without-odf-slide its "b")) 'slides) "content.xml" content-most)))
  (check-false (regexp-match? #rx"#b" content))
  (check-regexp-match #rx"to there" content)
  (check-regexp-match #rx"presentation:pages=\"a\"" content))

(test-case "a change is taken back, and done again"
  (define new (with-odf-slide-copied p "Points"))
  (define-values (after back) (odf-slides-apply (odf-slides-difference p new) p))
  (check-true (odf-slides-same? after new))
  (define-values (before forth) (odf-slides-apply back after))
  (check-true (odf-slides-same? before p))
  (check-equal? (odf-slides-bytes before) file)
  (define-values (once-more _) (odf-slides-apply forth before))
  (check-true (odf-slides-same? once-more new)))

(test-case "a file whose program uses other names for the prefixes, and one that is something else"
  (define other (open-odf-slides (in-other-prefixes 'slides file)))
  (check-equal? (odf-words (again (with-odf-words other "Points" '(1) points-words "x")) "Points" '(1)) "x")
  (check-not-false (refused? (lambda () (open-odf-slides (sample "report.odt")))))
  (check-not-false (refused? (lambda () (open-odf-slides #"nothing")))))

;; For LibreOffice: a file with some of everything.
(define (changed-sample)
  (let* ([p (with-odf-words p "Points" '(1) points-words "First\nadded line\nNested\nBold words and more")]
         [p (with-odf-look p "Points" '(1) (odf-words p "Points" '(1)) '(0 . 5) 'bold)]
         [p (with-odf-look p "Points" '(1) (odf-words p "Points" '(1)) '(6 . 11) '(color . "#FF0000"))]
         [p (with-odf-notes p "Points" "" "New notes")]
         [p (with-odf-slide-added p old)]
         [p (with-odf-words p "page4" '(0) "" "An added slide")]
         [p (with-odf-words p "page4" '(1) "" "One\nTwo")]
         [p (with-odf-text-box p "Table")]
         [p (with-odf-words p "Table" (odf-last-place p "Table") "" "In a text box")]
         [p (with-odf-picture p "Table" dot '(200 . 100))]
         [p (with-odf-slide-copied p "Points")])
    (odf-slides-bytes p)))
