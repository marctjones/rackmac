#lang racket/base
;; OpenDocument presentations as decks: what LibreOffice wrote, what is made up here, and files that mean harm.
(require rackunit racket/list racket/string "build.rkt" "../main.rkt" "../shapes.rkt" (only-in "../../rackmac-flow/main.rkt" atom? cell-attrs cell-children cell-colspan flow-doc-blocks flow-loss-detail
                                                                                             inline-marks node-attrs row-attrs row-cells run-text run? table-attrs table-rows text-block-content)
         "../../rackmac-slides/main.rkt")

(define (deck-of bytes) (slides-view-deck (read-odf-slides bytes)))
(define (losses bytes) (map flow-loss-detail (slides-view-losses (read-odf-slides bytes))))
(define (page #:more [more ""] . inside) (format "<draw:page draw:name=\"p\" draw:style-name=\"dp1\" draw:master-page-name=\"M\" ~a>~a</draw:page>" more (string-append* inside)))
(define (master . inside)
  (format "<office:automatic-styles><style:page-layout style:name=\"PM\"><style:page-layout-properties fo:page-width=\"10in\" fo:page-height=\"5in\"/></style:page-layout><style:style style:name=\"Mdp\" style:family=\"drawing-page\"><style:drawing-page-properties draw:fill=\"solid\" draw:fill-color=\"#102030\"/></style:style></office:automatic-styles><office:master-styles><style:master-page style:name=\"M\" style:page-layout-name=\"PM\" draw:style-name=\"Mdp\">~a</style:master-page></office:master-styles>"
          (string-append* inside)))
(define box "svg:x=\"1in\" svg:y=\"1in\" svg:width=\"2in\" svg:height=\"1in\"")
(define (graphic name says [more ""]) (format "<style:style style:name=\"~a\" style:family=\"graphic\"><style:graphic-properties ~a/>~a</style:style>" name says more))
(define (text-box . inside) (format "<draw:frame ~a><draw:text-box>~a</draw:text-box></draw:frame>" box (string-append* inside)))
(define (first-frame bytes) (first (slide-frames (first (deck-slides (deck-of bytes))))))
(define (attr f key) (hash-ref (frame-attrs f) key #f))
(define (blocks f) (flow-doc-blocks (frame-content f)))
(define (its b key) (hash-ref (node-attrs b) key #f))
(define (words b) (string-append* (for/list ([i (text-block-content b)]) (if (run? i) (run-text i) "\n"))))
(define (label b) (let ([v (its b 'bullet)]) (and v (vector-ref v 0))))
(define (near? a b) (if (list? a) (andmap near? a b) (if (number? a) (< (abs (- a b)) 0.01) (equal? a b))))
(define-check (check-near a b) (unless (and (= (length a) (length b)) (andmap near? a b)) (fail-check (format "~s is not ~s" a b))))
(define (box-list f) (let ([b (frame-box f)]) (list (rect-x b) (rect-y b) (rect-w b) (rect-h b))))

(test-case "what LibreOffice wrote: titles, a list, letters of other scripts, a table"
  (define d (deck-of (sample "slides.odp")))
  (check-equal? (list (deck-width d) (deck-height d)) '(720.0 540.0))
  (check-equal? (map slide-title (deck-slides d)) '("Old slides é 日本語" "Points" "Table"))
  (define points (second (slide-frames (second (deck-slides d)))))
  (check-equal? (frame-kind points) 'body)
  (check-equal? (map words (blocks points)) '("First" "Nested" "Bold words"))
  (check-equal? (map label (blocks points)) '("•" "–" "•"))
  (check-equal? (map (lambda (b) (its b 'level)) (blocks points)) '(0 1 0))
  (check-true (hash-ref (inline-marks (first (text-block-content (third (blocks points))))) 'bold #f))
  (define t (first (blocks (findf (lambda (f) (eq? (frame-kind f) 'table)) (slide-frames (third (deck-slides d)))))))
  (check-near (hash-ref (table-attrs t) 'widths) '(144.0 144.0 144.0))
  (check-equal? (for/list ([r (table-rows t)]) (for/list ([c (row-cells r)]) (words (first (cell-children c))))) '(("1.1" "1.2" "1.3") ("2.1" "2.2" "2.3")))
  (check-equal? (hash-ref (cell-attrs (first (row-cells (first (table-rows t))))) 'fill) "#4f81bd")
  (check-equal? (losses (sample "slides.odp")) '()))

(test-case "a slide has its master's size, background and shapes, and those of its fields that it asks for"
  (define (file dp)
    (odf 'slides (string-append "<presentation:footer-decl presentation:name=\"f\">Ours</presentation:footer-decl>" (page) (page #:more "presentation:use-footer-name=\"f\""))
         #:automatic (format "<style:style style:name=\"dp1\" style:family=\"drawing-page\"><style:drawing-page-properties ~a/></style:style>" dp)
         #:masters (master (format "<draw:rect ~a/>" box)
                           (format "<draw:frame ~a presentation:class=\"title\"><draw:text-box><text:p>Click here</text:p></draw:text-box></draw:frame>" box)
                           (format "<draw:frame ~a presentation:class=\"footer\"><draw:text-box><text:p><presentation:footer/></text:p></draw:text-box></draw:frame>" box)
                           (format "<draw:frame ~a presentation:class=\"page-number\"><draw:text-box><text:p><text:page-number>&lt;number&gt;</text:page-number></text:p></draw:text-box></draw:frame>" box))))
  (define (under dp) (for/list ([f (hash-ref (slide-attrs (second (deck-slides (deck-of (file dp))))) 'under)]) (map words (blocks f))))
  (define d (deck-of (file "")))
  (check-equal? (list (deck-width d) (deck-height d)) '(720.0 360.0))
  (check-equal? (hash-ref (slide-attrs (first (deck-slides d))) 'background) "#102030")
  (check-equal? (under "") '(()))
  (check-equal? (under "presentation:display-footer=\"true\" presentation:display-page-number=\"true\"") '(() ("Ours") ("2")))
  (check-equal? (under "presentation:background-objects-visible=\"false\"") '())
  (check-equal? (hash-ref (slide-attrs (first (deck-slides (deck-of (file "presentation:background-visible=\"false\""))))) 'background) "#ffffff")
  (check-true (hash-ref (slide-attrs (first (deck-slides (deck-of (file "presentation:visibility=\"hidden\""))))) 'hidden?))
  ;; letters without a colour are white on what is dark
  (define white (deck-of (odf 'slides (page (text-box "<text:p>x</text:p>")) #:masters (master))))
  (check-equal? (hash-ref (inline-marks (first (text-block-content (first (blocks (first (slide-frames (first (deck-slides white))))))))) 'color) "#ffffff"))

(test-case "the levels of an outline look as the master's styles say, and what the shape says goes over them"
  (define (outline n more) (format "<style:style style:name=\"M-outline~a\" style:family=\"presentation\" ~a><style:text-properties fo:font-size=\"~apt\" fo:color=\"#0000ff\"/></style:style>" n more (- 40 (* 4 n))))
  (define f
    (first-frame
     (odf 'slides (page (format "<draw:frame ~a presentation:class=\"outline\" presentation:style-name=\"pr1\"><draw:text-box><text:list text:style-name=\"L\"><text:list-item><text:p>One</text:p><text:list><text:list-item><text:p>Two</text:p></text:list-item></text:list></text:list-item></text:list></draw:text-box></draw:frame>" box))
          #:automatic "<style:style style:name=\"pr1\" style:family=\"presentation\" style:parent-style-name=\"M-outline1\"><style:text-properties fo:color=\"#ff0000\"/></style:style>"
          #:common (string-append (outline 1 "") (outline 2 "style:parent-style-name=\"M-outline1\"")) #:masters (master))))
  (check-equal? (for/list ([b (blocks f)]) (its b 'size)) '(36.0 32.0))
  (check-equal? (for/list ([b (blocks f)]) (hash-ref (inline-marks (first (text-block-content b))) 'color)) '("#ff0000" "#ff0000")))

(test-case "numbers go on over lists, and begin again after what is not numbered"
  (define (item s [more ""]) (format "<text:list text:style-name=\"L\"><text:list-item ~a><text:p>~a</text:p></text:list-item></text:list>" more s))
  (define f
    (first-frame (odf 'slides (page (text-box (item "a") (item "b") "<text:p>between</text:p>" (item "c") (item "d" "text:start-value=\"7\"") (item "")))
                      #:automatic "<text:list-style style:name=\"L\"><text:list-level-style-number text:level=\"1\" style:num-format=\"1\" style:num-suffix=\")\"><style:list-level-properties text:space-before=\"0.5in\" text:min-label-width=\"0.25in\"/></text:list-level-style-number></text:list-style>")))
  (check-equal? (map label (blocks f)) '("1)" "2)" #f "1)" "7)" #f))
  (check-near (let ([b (first (blocks f))]) (list (its b 'margin) (its b 'indent))) '(54.0 -18.0)))

(test-case "letters: spans, breaks, spaces, links and fields"
  (define b
    (first (blocks (first-frame (odf 'slides (page (text-box "<text:p> A  <text:span text:style-name=\"T\">big</text:span><text:s text:c=\"2\"/><text:line-break/>\n<text:a xlink:href=\"https://example.com/\">link</text:a> <text:page-number/></text:p>"))
                                     #:automatic "<style:style style:name=\"T\" style:family=\"text\"><style:text-properties fo:font-size=\"150%\" fo:text-transform=\"uppercase\" style:text-position=\"super 58%\"/></style:style>"
                                     #:common "<style:default-style style:family=\"graphic\"><style:text-properties fo:font-size=\"20pt\"/></style:default-style>")))))
  (check-equal? (words b) "A BIG  \nlink 1")
  (define big (findf (lambda (i) (and (run? i) (string=? (run-text i) "BIG"))) (text-block-content b)))
  (check-equal? (list (hash-ref (inline-marks big) 'size) (hash-ref (inline-marks big) 'script)) '(30.0 up))
  (check-equal? (count atom? (text-block-content b)) 1)
  (check-not-false (for/or ([i (text-block-content b)]) (equal? (hash-ref (inline-marks i) 'link #f) "https://example.com/"))))

(test-case "links: to other slides by their names, as a show goes, of shapes and groups, and one that leads nowhere"
  (define (named name . inside) (format "<draw:page ~a draw:style-name=\"dp1\" draw:master-page-name=\"M\">~a</draw:page>" name (string-append* inside)))
  (define (a href) (format "<text:a xlink:href=\"~a\">x</text:a>" href))
  (define (click action) (format "<office:event-listeners><presentation:event-listener script:event-name=\"dom:click\" presentation:action=~a/></office:event-listeners>" action))
  (define (rectangle action) (format "<draw:rect ~a>~a</draw:rect>" box (click action)))
  (define d
    (deck-of (odf 'slides (string-append
                           (named "draw:name=\"One\"" (text-box "<text:p>" (a "#Two &amp; more") (a "#page3") (a "#Gone") (a "https://example.org/") "</text:p>")
                                  (rectangle "\"next-page\"") (rectangle "\"show\" xlink:href=\"#Two &amp; more\"") (rectangle "\"sound\"")
                                  (format "<draw:a xlink:href=\"https://example.org/\"><draw:rect ~a/></draw:a>" box)
                                  (format "<draw:g>~a<draw:rect ~a/>~a</draw:g>" (click "\"last-page\"") box (rectangle "\"first-page\"")))
                           (named "draw:name=\"Two &amp; more\"") (named "")))))
  (define frames (slide-frames (first (deck-slides d))))
  (define pieces (append-map (lambda (i) (list (hash-ref (inline-marks i) 'link #f))) (text-block-content (first (blocks (first frames))))))
  (check-equal? pieces '((slide 2) (slide 3) #f "https://example.org/"))
  (check-equal? (map (lambda (f) (attr f 'link)) (rest frames)) '(next (slide 2) #f "https://example.org/" last first)))

(test-case "fills and lines"
  (define (filled says #:common [common ""]) (first-frame (odf 'slides (page (format "<draw:rect draw:style-name=\"g\" ~a/>" box)) #:automatic (graphic "g" says) #:common common)))
  (check-equal? (attr (filled "draw:fill=\"solid\" draw:fill-color=\"#abcdef\" draw:opacity=\"50%\"") 'fill) "#80abcdef")
  (check-equal? (attr (filled "draw:fill=\"none\" draw:stroke=\"none\"") 'line) #f)
  (check-equal? (attr (filled "draw:stroke=\"solid\" svg:stroke-width=\"2pt\" svg:stroke-color=\"#ff0000\" draw:marker-end=\"Arrow\"") 'line) (vector 2.0 "#ff0000" 'solid #f #t))
  (define (gradient more) (filled "draw:fill=\"gradient\" draw:fill-gradient-name=\"G\"" #:common (format "<draw:gradient draw:name=\"G\" draw:start-color=\"#000000\" draw:end-color=\"#ffffff\" ~a/>" more)))
  ;; from the top down, and a quarter turn against the clock from the left
  (check-equal? (attr (gradient "draw:style=\"linear\"") 'fill) '(linear 90.0 ((0.0 . "#000000") (1.0 . "#ffffff"))))
  (check-equal? (second (attr (gradient "draw:style=\"linear\" draw:angle=\"900\"") 'fill)) 0.0)
  (check-equal? (second (attr (gradient "draw:style=\"linear\" draw:angle=\"90deg\"") 'fill)) 0.0)
  (check-equal? (attr (gradient "draw:style=\"axial\"") 'fill) '(linear 90.0 ((0.0 . "#000000") (0.5 . "#ffffff") (1.0 . "#000000"))))
  (check-equal? (attr (gradient "draw:style=\"radial\"") 'fill) '(radial ((0.0 . "#ffffff") (1.0 . "#000000")))))

(define png (bytes-append #"\211PNG\r\n\32\n\0\0\0\rIHDR" (bytes 0 0 0 96) (bytes 0 0 0 192) #"\b\2\0\0\0"))       ; one inch by two, as far as its head says
(test-case "pictures: what is shown, what is cut off, and what is said of others"
  (define (picture href [says ""])
    (odf 'slides (page (format "<draw:frame draw:style-name=\"g\" ~a><draw:image xlink:href=\"~a\"/><svg:desc>A cat</svg:desc></draw:frame>" box href))
         #:automatic (graphic "g" says) #:more (list (cons "Pictures/a.png" png) (cons "Pictures/b.svm" "VCLMTF"))))
  (define f (first-frame (picture "Pictures/a.png" "fo:clip=\"rect(0.5in, 0in, 0in, 0.25in)\"")))
  (check-equal? (list (frame-kind f) (frame-content f) (attr f 'alt)) '(image "Pictures/a.png" "A cat"))
  (check-near (attr f 'crop) '(0.25 0.25 0.0 0.0))
  (check-equal? (hash-ref (hash-ref (deck-meta (deck-of (picture "Pictures/a.png"))) 'pictures) "Pictures/a.png") png)
  (check-false (attr (first-frame (picture "Pictures/a.png" "fo:clip=\"rect(0cm, 0cm, 0cm, 0cm)\"")) 'crop))
  (check-regexp-match #rx"SVM" (first (losses (picture "Pictures/b.svm"))))
  ;; a drawing, by itself and beside the picture of it that another program keeps for those that show no drawings
  (define svg "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"96\" height=\"192\"/>")
  (define (with-drawing says . names)
    (odf 'slides (page (format "<draw:frame draw:style-name=\"g\" ~a>~a</draw:frame>" box (string-append* (map (lambda (n) (format "<draw:image xlink:href=\"Pictures/~a\"/>" n)) names))))
         #:automatic (graphic "g" says) #:more (list (cons "Pictures/a.png" png) (cons "Pictures/d.svg" svg))))
  (define alone (first-frame (with-drawing "fo:clip=\"rect(0.5in, 0in, 0in, 0.25in)\"" "d.svg")))
  (check-equal? (frame-content alone) "Pictures/d.svg")
  (check-near (attr alone 'crop) '(0.25 0.25 0.0 0.0))
  (check-equal? (losses (with-drawing "" "d.svg")) '())
  (check-equal? (frame-content (first-frame (with-drawing "" "d.svg" "a.png"))) "Pictures/a.png")
  (define pattern
    (odf 'slides (page (format "<draw:rect draw:style-name=\"g\" ~a/>" box)) #:automatic (graphic "g" "draw:fill=\"bitmap\" draw:fill-image-name=\"B\" draw:fill-color=\"#729fcf\"")
         #:common "<draw:fill-image draw:name=\"B\" xlink:href=\"Pictures/c.png\"/>" #:more (list (cons "Pictures/c.png" (bytes-append (subbytes png 0 16) (bytes 0 0 0 8 0 0 0 8) #"\b\2\0\0\0")))))
  (check-equal? (attr (first-frame pattern) 'fill) (list 'picture "Pictures/c.png" #f (hasheq 'tile (list 0.0 0.0 6.0 6.0 "ctr"))) "a small one is repeated")
  (check-equal? (losses pattern) '())
  (check-equal? (losses (picture "https://example.com/a.png")) '("A picture is missing from the file.")))

(test-case "words of turned shapes, turned pictures, signs of lists, empty paragraphs"
  (define (words-of shape-turn says inside)
    (define f (first-frame (odf 'slides (page (format "<draw:custom-shape draw:style-name=\"g\" svg:width=\"2in\" svg:height=\"1in\" draw:transform=\"rotate (~a) translate (4in 1in)\"><text:p>Up</text:p><draw:enhanced-geometry ~a svg:viewBox=\"0 0 10 10\" draw:enhanced-path=\"M 0 0 L 10 0 10 10 0 10 Z N\"/></draw:custom-shape>" shape-turn inside))
                                #:automatic (format "<style:style style:name=\"g\" style:family=\"graphic\"><style:graphic-properties fo:padding=\"0in\"/><style:paragraph-properties ~a/></style:style>" says))))
    (list (attr f 'text-turn) (map (lambda (n) (/ (round (* 10 n)) 10.0)) (attr f 'text-box))))
  (check-equal? (words-of "0" "" "") '(#f (0.0 0.0 144.0 72.0)))
  (check-equal? (words-of "-1.5707963267949" "" "") '(90.0 (0.0 0.0 144.0 72.0)))
  (check-equal? (words-of "-1.5707963267949" "" "draw:text-rotate-angle=\"90\"") '(#f (36.0 -36.0 72.0 144.0)) "the shape is turned and its words are not")
  (check-equal? (words-of "0" "loext:writing-mode=\"bt-lr\"" "") '(270 (36.0 -36.0 72.0 144.0)))
  (define turned (first-frame (odf 'slides (page "<draw:frame svg:width=\"2in\" svg:height=\"1in\" draw:transform=\"rotate (-1.5707963267949)\"><draw:image xlink:href=\"Pictures/a.png\"/></draw:frame>") #:more (list (cons "Pictures/a.png" png)))))
  (check-near (list (first (attr turned 'turn))) '(90.0))
  (define listed
    (first-frame (odf 'slides (page (format "<draw:frame ~a><draw:text-box><text:list text:style-name=\"L\"><text:list-item><text:p>One</text:p></text:list-item></text:list><text:p><text:span text:style-name=\"T\"/></text:p></draw:text-box></draw:frame>" box))
                      #:automatic "<style:style style:name=\"T\" style:family=\"text\"><style:text-properties fo:font-size=\"8pt\"/></style:style><text:list-style style:name=\"L\"><text:list-level-style-bullet text:level=\"1\" text:bullet-char=\"&#xF076;\"><style:text-properties fo:font-family=\"Wingdings\"/></text:list-level-style-bullet></text:list-style>")))
  (define blocks (flow-doc-blocks (frame-content listed)))
  (check-equal? (vector-ref (hash-ref (node-attrs (first blocks)) 'bullet) 0) "\u2756")
  (check-equal? (hash-ref (node-attrs (second blocks)) 'size) 8.0 "an empty paragraph is as high as the letters that were in it"))
(test-case "a gradient that is seen through more and more"
  (define f (first-frame (odf 'slides (page (format "<draw:rect draw:style-name=\"g\" ~a/>" box)) #:automatic (graphic "g" "draw:fill=\"gradient\" draw:fill-gradient-name=\"G\" draw:opacity-name=\"O\"")
                              #:common "<draw:gradient draw:name=\"G\" draw:style=\"linear\" draw:start-color=\"#ff0000\" draw:end-color=\"#0000ff\"/><draw:opacity draw:name=\"O\" draw:style=\"linear\" draw:start=\"100%\" draw:end=\"0%\"/>")))
  (check-equal? (map cdr (third (attr f 'fill))) '("#ff0000" "#000000ff")))

(test-case "places: turned, in groups, lines and connectors"
  (define (one s) (first-frame (odf 'slides (page s))))
  (define turned (one "<draw:rect svg:width=\"2in\" svg:height=\"1in\" draw:transform=\"rotate (-1.5707963267949) translate (4in 1in)\"/>"))
  ;; the box is as before it was turned, about the same middle; the outline is turned
  (check-near (box-list turned) '(180.0 108.0 144.0 72.0))
  (check-near (map cdr (take (attr turned 'outline) 4)) '((108.0 -36.0) (108.0 108.0) (36.0 108.0) (36.0 -36.0)))
  (check-near (box-list (one (format "<draw:g><draw:g><draw:ellipse ~a/></draw:g></draw:g>" box))) '(72.0 72.0 144.0 72.0))
  (define line (one "<draw:line svg:x1=\"3in\" svg:y1=\"1in\" svg:x2=\"1in\" svg:y2=\"2in\"/>"))
  (check-near (box-list line) '(72.0 72.0 144.0 72.0))
  (check-near (map cdr (attr line 'outline)) '((144.0 0.0) (0.0 72.0)))
  (check-false (attr line 'fill))
  (define (way d) (length (attr (one (format "<draw:connector svg:x1=\"1cm\" svg:y1=\"1cm\" svg:x2=\"3cm\" svg:y2=\"2cm\" svg:d=\"~a\"/>" d)) 'outline)))
  (check-equal? (way "M1000 1000h1000v1000h1000") 4)
  (check-equal? (way "M0 0h9") 2 "a way that does not lead to its end is not taken"))

(define (custom w h path #:view [view "0 0 100 100"] #:more [more ""] . formulas)
  (define f
    (first-frame
     (odf 'slides (page (format "<draw:custom-shape svg:width=\"~apt\" svg:height=\"~apt\"><draw:enhanced-geometry svg:viewBox=\"~a\" draw:enhanced-path=\"~a\" ~a>~a</draw:enhanced-geometry></draw:custom-shape>" w h view path more
                                (string-append* (for/list ([s formulas] [i (in-naturals)]) (format "<draw:equation draw:name=\"f~a\" draw:formula=\"~a\"/>" i s))))))))
  (attr f 'outline))
(test-case "custom shapes are drawn as their formulas say"
  (check-near (map cdr (custom 200 100 "M ?f0 0 L ?f1 50 $0 100 Z N" #:more "draw:modifiers=\"25\"" "$0 *2" "min(?f0, 3+2*(4-1)) - -1")) '((100.0 0.0) (20.0 50.0) (50.0 100.0) ()))
  (check-near (map cdr (custom 200 100 "M 0 0 L 100 100 N" #:more "draw:mirror-horizontal=\"true\"")) '((200.0 0.0) (0.0 100.0)))
  (check-near (map cdr (custom 200 100 "M 0 0 L logwidth logheight N" #:view "0 0 0 0")) '((0.0 0.0) (200.0 100.0)))
  (check-near (map cdr (custom 100 100 "M ?f0 0 L ?f1 100 N" "right-10" "?f0-$0*2-width/4" #:more "draw:modifiers=\"5\"")) '((90.0 0.0) (55.0 100.0)))
  (check-near (map cdr (custom 10 10 "M ?f0 0 L ?f1 10 N" "?f1" "?f0")) '((0.0 0.0) (0.0 1.0)))
  ;; round, and back where it began
  (define round (custom 100 100 "U 50 50 50 50 0 360 Z N"))
  (check-near (cdr (first round)) '(100.0 50.0))
  (check-near (take-right (cdr (fifth round)) 2) '(100.0 50.0))
  (define quarter (custom 100 100 "M 0 100 Y 100 0 N"))
  (check-near (take (cdr (second quarter)) 2) '(0.0 44.77))
  (define-values (frames) (slide-frames (first (deck-slides (deck-of (odf 'slides (page "<draw:custom-shape svg:width=\"1in\" svg:height=\"1in\"><text:p>x</text:p><draw:enhanced-geometry svg:viewBox=\"0 0 9 9\" draw:enhanced-path=\"M 0 0 L 9 9 0 9 Z N M 0 0 L 9 0 F N\"/></draw:custom-shape>") #:common "<style:default-style style:family=\"graphic\"><style:graphic-properties draw:fill-color=\"#ff0000\"/></style:default-style>"))))))
  (check-equal? (for/list ([f frames]) (list (attr f 'fill) (length (blocks f)))) '(("#ff0000" 0) (#f 1)) "a part that is not filled, and the words over all"))

(test-case "paths"
  (check-equal? (path-steps "M10 0l-10 30h20z") '((move 10.0 0.0) (line 0.0 30.0) (line 20.0 30.0) (close)))
  (check-equal? (path-steps "m1 1 2 2V9") '((move 1.0 1.0) (line 3.0 3.0) (line 3.0 9.0)))
  (check-equal? (path-steps "M0 0c1 0 2 1 2 2s1 2 2 2") '((move 0.0 0.0) (curve 1.0 0.0 2.0 1.0 2.0 2.0) (curve 2.0 3.0 3.0 4.0 4.0 4.0)))
  (check-equal? (path-steps "M0 0 L 1") '((move 0.0 0.0)))
  (check-equal? (path-steps "nonsense 5 , z") '()))

(test-case "a table: designs, columns that a cell goes over, repeats"
  (define t
    (first (blocks (first-frame
                    (odf 'slides (page (format "<draw:frame ~a><table:table table:template-name=\"D\" table:use-first-row-styles=\"true\"><table:table-column table:number-columns-repeated=\"3\" table:style-name=\"co\"/><table:table-row table:style-name=\"ro\"><table:table-cell table:number-columns-spanned=\"2\"><text:p>wide</text:p></table:table-cell><table:covered-table-cell/><table:table-cell/></table:table-row><table:table-row><table:table-cell table:number-columns-repeated=\"9\" table:style-name=\"ce\"/></table:table-row></table:table><draw:image xlink:href=\"x.svm\"/></draw:frame>" box))
                         #:automatic "<style:style style:name=\"co\" style:family=\"table-column\"><style:table-column-properties style:column-width=\"1in\"/></style:style><style:style style:name=\"ro\" style:family=\"table-row\"><style:table-row-properties style:row-height=\"30pt\"/></style:style><style:style style:name=\"ce\" style:family=\"table-cell\"><style:paragraph-properties fo:border=\"1pt solid #00ff00\"/></style:style>"
                         #:common "<style:style style:name=\"head\" style:family=\"table-cell\"><loext:graphic-properties draw:fill=\"solid\" draw:fill-color=\"#123456\"/></style:style><table:table-template table:name=\"D\"><table:first-row table:style-name=\"head\"/></table:table-template>")))))
  (check-equal? (for/list ([r (table-rows t)]) (for/list ([c (row-cells r)]) (list (hash-ref (cell-attrs c) 'column) (cell-colspan c) (hash-ref (cell-attrs c) 'fill))))
                '(((0 2 "#123456") (2 1 "#123456")) ((0 1 #f) (1 1 #f) (2 1 #f))))
  (check-equal? (hash-ref (row-attrs (first (table-rows t))) 'height) 30.0)
  (check-equal? (vector-ref (hash-ref (cell-attrs (first (row-cells (second (table-rows t))))) 'lines) 0) (vector 1.0 "#00ff00" 'solid #f #f)))

(test-case "notes, and frames that nobody filled in"
  (define s
    (first (deck-slides (deck-of (odf 'slides (page (format "<draw:frame ~a presentation:class=\"title\" presentation:placeholder=\"true\"><draw:text-box/></draw:frame>" box)
                                                    (format "<presentation:notes><draw:page-thumbnail ~a/><draw:frame ~a presentation:class=\"notes\"><draw:text-box><text:p>Say hello</text:p><text:list><text:list-item><text:p>and wait</text:p></text:list-item></text:list></draw:text-box></draw:frame></presentation:notes>" box box)))))))
  (check-equal? (for/list ([f (slide-frames s)]) (list (frame-kind f) (attr f 'words) (attr f 'hint) (attr f 'place))) '((title "" "Click to add a title" (0))))
  (check-equal? (map words (flow-doc-blocks (slide-notes s))) '("Say hello" "and wait"))
  (check-equal? (hash-ref (slide-attrs s) 'notes-words) "Say hello\nand wait"))

(test-case "what cannot be shown is said, and the rest stays"
  (define said (losses (odf 'slides (page (format "<draw:frame ~a><draw:object xlink:href=\"./Object 1\"/></draw:frame><dr3d:scene xmlns:dr3d=\"urn:oasis:names:tc:opendocument:xmlns:dr3d:1.0\" ~a/>" box box)))))
  (check-equal? (length said) 2)
  (check-equal? (length (deck-slides (deck-of (empty-odf-bytes 'slides)))) 0)
  (check-exn exn:fail:user? (lambda () (read-odf-slides #"not at all")))
  (check-exn #rx"text" (lambda () (read-odf-slides (sample "report.odt")))))

;; ---- files that mean harm: read in a few seconds, or cut off with a word on it ------------------------

(define (many n s) (string-append* (for/list ([_ (in-range n)]) s)))
(test-case "very much of anything is cut off, and the person is told"
  (define rect (format "<draw:rect ~a/>" box))
  (check-regexp-match #rx"too much" (first (losses (odf 'slides (page (many 100001 rect))))))
  (define repeats (format "<draw:frame ~a><table:table><table:table-column table:number-columns-repeated=\"1000\"/><table:table-row table:number-rows-repeated=\"1000\"><table:table-cell table:number-columns-repeated=\"1000\"/></table:table-row></table:table></draw:frame>" box))
  (check-regexp-match #rx"too large" (first (losses (odf 'slides (page (many 100 repeats))))))
  (define empty-rows (format "<draw:frame ~a><table:table><table:table-column/><table:table-row table:number-rows-repeated=\"1000\"/></table:table></draw:frame>" box))
  (check-regexp-match #rx"too large" (first (losses (odf 'slides (page (many 300 empty-rows))))) "a table is not left out without a word")
  (define slides (deck-slides (deck-of (odf 'slides (many 300 (page)) #:masters (master (many 2000 rect))))))
  (check-true (eq? (hash-ref (slide-attrs (first slides)) 'under) (hash-ref (slide-attrs (last slides)) 'under)) "a master's shapes are made once"))
(test-case "formulas that go round or very deep, and nests without end"
  (check-equal? (length (apply custom 10 10 "M ?f0 0 L ?f1 10 N" (for/list ([i 3000]) (format "?f~a+?f~a" (add1 i) (+ i 2))))) 2)
  (check-not-exn (lambda () (custom 10 10 "M ?f0 0 L 1 1 N" (string-append (make-string 1000 #\() "1"))))
  (check-equal? (words (first (blocks (first-frame (odf 'slides (page (text-box "<text:p>" (many 100 "<text:span text:style-name=\"T\">") "x" (many 100 "</text:span>") "</text:p>"))))))) "x")
  (check-equal? (its (first (blocks (first-frame (odf 'slides (page (text-box (many 100 "<text:list><text:list-item>") "<text:p>x</text:p>" (many 100 "</text:list-item></text:list>"))))))) 'level) 9))

(test-case "a file that has other prefixes for the standard's namespaces (#1002)"
  (define (read bytes) (format "~s" (read-odf-slides bytes)))
  (check-equal? (read (in-other-prefixes 'slides (sample "slides.odp"))) (read (sample "slides.odp"))))
