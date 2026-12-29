#lang racket/base
;; Print and Export as PDF (rackmac #777, #902). Nothing reaches a printer: the window is not on the screen, and its print dialog answers what the test says.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/math racket/path racket/string
         (only-in "../../rally/rally/main.rkt" call-soon)
         (only-in "../../rally/rally/print.rkt" print-page-draw print-page-height print-page-width)
         (only-in "../../rally/rally/test.rkt" current-print-answer press!) (only-in "../../rally/rally/editor.rkt" selection-cursor selection-single)
         (only-in "../../rally/rally/draw.rkt" fill-rect! picture-pixels render-picture write-picture)
         "../../rackmac-kernel/main.rkt" "../../rackmac-docx/tests/build.rkt" "../../rackmac-odf/main.rkt" "../../rackmac-rtf/main.rkt" "../files.rkt" "../folders.rkt" (only-in "../on-paper.rkt" current-paper) (only-in "../outline.rkt" headings-in) "../printing.rkt" "../settings.rkt" "../window.rkt" "../workspace.rkt")
(define printed-so-far '())      ; (cons title pages) of each time the dialog was asked for
;; By a command, since what a command leaves for later runs with the parameters of the kernel's own thread.
(define-command (stand-in) #:title "Stand In" #:help "Answers the print dialog."
  (current-print-answer (lambda (title pages) (set! printed-so-far (cons (cons title pages) printed-so-far)) #t)))
(start-shell!)
(void (open-shell!))
(void (run! #f 'stand-in))
(define (opened name text) (open-file! (put! name text)))
(define (record view) (view-record (current-workspace) view))
(define (pages view)
  (define made #f)
  (pages-of (record view) (current-workspace) view (lambda (its) (set! made its)) raise)
  (until "the pages" (lambda () made)))
(define (as-picture page)
  (render-picture (inexact->exact (ceiling (print-page-width page))) (inexact->exact (ceiling (print-page-height page))) (print-page-draw page) #:scale 2))
;; how many of the pixels are not white, or see-through, of those that are at least so far to the right, as a part of the width
(define (inked page [from 0])
  (define-values (across _down pixels) (picture-pixels (as-picture page)))
  (for/sum ([at (in-range 0 (bytes-length pixels) 4)] [n (in-naturals)] #:when (>= (remainder n across) (* from across)))
    (if (and (positive? (bytes-ref pixels (+ at 3))) (for/or ([i 3]) (< (bytes-ref pixels (+ at i)) 200))) 1 0)))
(define (printed view)
  (set! printed-so-far '())
  (run! view 'print-document)
  (until "the dialog" (lambda () (pair? printed-so-far)))
  (first printed-so-far))

(test-case "Print gives the system's dialog the pages, under the name of the document"
  (define view (opened "Letter.md" "# Dear Ann\n\nThank you.\n"))
  (define its (printed view))
  (check-equal? (car its) "Letter")
  (check-equal? (length (cdr its)) 1)
  (check-true (< 500 (inked (second its)) 60000) "words on white paper, and no dark page"))

(test-case "a long text goes over more pages, and each has something on it"
  (define its (pages (opened "long.txt" (apply string-append (for/list ([n 200]) (format "Line ~a of the text\n" n))))))
  (check-true (> (length its) 2))
  (for ([page (in-list its)])
    (check-true (> (inked page) 300))
    (check-equal? (inked page 95/100) 0 "no scroll bar")))

(test-case "a table of a note is on the paper, with what is in its cells"
  (define (table-of words) (first (pages (opened (string-append words ".md") (format "| ~a | b |\n|---|---|\n| 1 | 2 |\n" words)))))
  (define-values (short long) (values (inked (table-of "i")) (inked (table-of "mmmmmmmmmmmmmmmm"))))
  (check-true (> short 1000) "its lines")
  (check-true (> long (+ short 500))))

(test-case "a picture is read before the page is made, and is there at 96 of its pixels to the inch"
  (put! "red.png" (write-picture (render-picture 200 100 (lambda (g) (fill-rect! g "#cc0000" 0 0 200 100)))))
  (define page (first (pages (opened "picture.md" "![a red one](red.png)\n"))))
  (check-= (inked page) (* 200 100 3/4 3/4 4) 600))

(test-case "a note that has just been opened, or typed into, is printed as it looks, and not with its marks"
  (define view (opened "Marks.md" (string-append (make-string 60 #\*) "\n")))         ; a line across the page
  (define line (inked (first (pages view))))
  (type! view "\n")
  (check-= (inked (first (pages view))) line 50))

(test-case "what a view has collapsed is on the paper all the same"
  (define view (opened "Folds.md" "# One\n\nfirst words\n\n# Two\n\nsecond words\n"))
  (until "the outline" (lambda () (= 2 (length (headings-in (current-workspace) view)))))
  (define whole (inked (first (pages view))))
  (check-equal? (run! view 'collapse-all) 'done)
  (check-equal? (length (view-state-folds (view-of (current-workspace) view))) 2)
  (check-equal? (inked (first (pages view))) whole))

(test-case "a list of other notes has its answer on the paper"
  (define notes (build-path (path-only (put! "beside.txt" "")) "Printed notes"))
  (make-directory* notes)
  (display-to-file "- [ ] Call the printer about the paper\n- [ ] Order ink\n" (build-path notes "Tasks.md"))
  (define view (opened "list.md" "```view\ntasks\n```\n"))
  (define without (inked (first (pages view))))
  (void (choosing notes (run! #f 'add-notes-folder)))
  (define with (inked (first (pages view))))
  (check-true (> with (+ without 1000)) (format "~a without the folder, ~a with it" without with)))

(test-case "the size of the text on the screen is not that of the paper"
  (define view (opened "size.txt" (apply string-append (for/list ([n 120]) "words\n"))))
  (define before (length (pages view)))
  (set-setting! 'editor.text-size 300)
  (check-equal? (length (pages view)) before)
  (set-setting! 'editor.text-size 100))

(test-case "Export as PDF writes the pages, and leaves the document as it is"
  (define view (opened "plan.py" "def f():\n    return 1\n"))
  (choosing (file "plan.pdf")
    (run! view 'export-as-pdf)
    (until "the file" (lambda () (file-exists? (file "plan.pdf")))))
  (check-regexp-match #rx#"^%PDF-" (file->bytes (file "plan.pdf")))
  (check-equal? (document-record-source (record view)) (file "plan.py")))

(test-case "no PDF takes the place of a document that is open"
  (define view (opened "kept.txt" "mine"))
  (choosing (file "kept.txt")
    (run! view 'export-as-pdf)
    (until "the message" (lambda () (ormap (lambda (m) (regexp-match? #rx"is open in Rackmac" m)) (messages)))))
  (check-equal? (file->string (file "kept.txt")) "mine"))

;; ---- word processor documents -----------------------------------------------------------------------------
(define (p s [properties ""]) (format "<w:p><w:pPr>~a</w:pPr><w:r><w:t xml:space=\"preserve\">~a</w:t></w:r></w:p>" properties s))
(define (section width height margin . more) (format "<w:sectPr>~a<w:pgSz w:w=\"~a\" w:h=\"~a\"/><w:pgMar w:top=\"~a\" w:right=\"~a\" w:bottom=\"~a\" w:left=\"~a\"/></w:sectPr>" (string-append* more) width height margin margin margin margin))
(define (docx name body #:parts [parts '()]) (open-file! (put! name (docx-bytes body #:parts parts))))
(define (sizes its) (for/list ([page (in-list its)]) (cons (round (print-page-width page)) (round (print-page-height page)))))
;; a paragraph all of whose letters are on a ground of this colour, and where that is on the paper, in points
(define (coloured colour) (format "<w:p><w:r><w:rPr><w:highlight w:val=\"~a\"/><w:sz w:val=\"40\"/></w:rPr><w:t>MMMMMM</w:t></w:r></w:p>" colour))
(define (where-coloured page ok?)
  (define-values (across _down pixels) (picture-pixels (as-picture page)))
  (define found (for/list ([at (in-range 0 (bytes-length pixels) 4)] [n (in-naturals)] #:when (ok? (bytes-ref pixels at) (bytes-ref pixels (+ at 1)) (bytes-ref pixels (+ at 2)))) (cons (/ (remainder n across) 2) (/ (quotient n across) 2))))
  (and (pair? found) (list (apply min (map car found)) (apply min (map cdr found)) (apply max (map car found)) (apply max (map cdr found)))))
(define (red? r g b) (and (> r 200) (< g 60) (< b 60)))

(test-case "a Word document is printed at the true size of its paper, margins and letters"
  (define view (docx "size.docx" (string-append (coloured "red") (section 11906 16838 1440))))
  (define its (pages view))
  (check-equal? (sizes its) '((595 . 842)))
  (define place (where-coloured (first its) red?))
  (check-= (first place) 72 1 "an inch from the left")
  (check-= (second place) 72 3 "and from the top")
  (check-= (- (fourth place) (second place)) 24 5 "a line of letters of 20 points")
  ;; whether the window has pages or not
  (check-equal? (run! view 'show-continuous) 'done)
  (check-equal? (where-coloured (first (pages view)) red?) place))

;; A letterhead: the first page has a header of its own that its margin has no room for (rally #629).
(test-case "a high header moves the text of its own page down, and of no other"
  (define (head . lines) (format "<w:hdr ~a>~a</w:hdr>" wml-namespaces (string-append* (map p lines))))
  (define its-section
    (string-append "<w:sectPr><w:headerReference w:type=\"first\" r:id=\"rId14\"/>"
                   "<w:pgSz w:w=\"11906\" w:h=\"16838\"/><w:pgMar w:top=\"1440\" w:right=\"1440\" w:bottom=\"1440\" w:left=\"1440\" w:header=\"720\" w:footer=\"720\"/><w:titlePg/></w:sectPr>"))
  (define view
    (docx "letterhead.docx" (string-append (coloured "red") "<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>" (coloured "red") its-section)
          #:parts (list (cons "word/header1.xml" (apply head (for/list ([_ 12]) "Line"))))))
  (define-values (first-page second-page) (apply values (pages view)))
  (define-values (high usual) (values (second (where-coloured first-page red?)) (second (where-coloured second-page red?))))
  (check-= usual 72 3)
  (check-true (> high 150) (format "~a" high)))

;; Before Word 2013 a table's edge is out by the margin of its cells, 115 twips where the file does not say (#1071).
(test-case "a table has its line at the side where it starts"
  (define red (string-append* (for/list ([side (in-list '("top" "left" "bottom" "right" "insideH" "insideV"))]) (format "<w:~a w:val=\"single\" w:sz=\"12\" w:color=\"FF0000\"/>" side))))
  (define cell "<w:tc><w:tcPr/><w:p><w:r><w:t>a</w:t></w:r></w:p></w:tc>")
  (define view
    (docx "lines.docx" (string-append "<w:tbl><w:tblPr><w:tblBorders>" red "</w:tblBorders></w:tblPr><w:tblGrid><w:gridCol w:w=\"1500\"/><w:gridCol w:w=\"1500\"/></w:tblGrid>"
                                      (string-append* (for/list ([_ 4]) (string-append "<w:tr>" cell cell "</w:tr>"))) "</w:tbl>" (p "") (section 11906 16838 1440))))
  (define page (first (pages view)))
  (define place (where-coloured page red?))
  (define-values (across _down pixels) (picture-pixels (as-picture page)))
  ;; how much of the table's height is red within two points of a place across
  (define (red-at x)
    (define ys
      (for*/list ([y (in-range (exact-round (* 2 (second place))) (exact-round (* 2 (fourth place))))] #:when (for/or ([i (in-range (exact-round (* 2 x)) (exact-round (* 2 (+ x 2))))])
                   (define at (* 4 (+ (* y across) i)))
                   (red? (bytes-ref pixels at) (bytes-ref pixels (+ at 1)) (bytes-ref pixels (+ at 2))))) y))
    (/ (length ys) (* 2 (- (fourth place) (second place)))))
  (check-= (first place) (- 72 23/4) 1 "before the text")
  (check-true (> (red-at (first place)) 9/10) "at the start")
  (check-true (> (red-at (- (third place) 1)) 9/10) "at the end"))

(define sheets
  (string-append (p "One") (format "<w:p><w:pPr>~a</w:pPr></w:p>" (section 11906 16838 1440)) (p "Two") (format "<w:p><w:pPr>~a</w:pPr></w:p>" (section 16838 11906 1440))
                 (p "Three") (format "<w:p><w:pPr>~a</w:pPr></w:p>" (section 12240 15840 1440 "<w:type w:val=\"oddPage\"/>"))
                 (p "Four") (section 12240 15840 1440 "<w:type w:val=\"continuous\"/>")))
(test-case "each section has its own paper, one on the same page goes on there, and an odd page is one"
  (define view (docx "sections.docx" sheets))
  (check-equal? (sizes (pages view)) '((595 . 842) (842 . 595) (612 . 792)))
  (define two (docx "odd.docx" (string-append (p "One") (format "<w:p><w:pPr>~a</w:pPr></w:p>" (section 11906 16838 1440)) (p "Three") (section 12240 15840 1440 "<w:type w:val=\"oddPage\"/>"))))
  (define its (pages two))
  (check-equal? (sizes its) '((595 . 842) (612 . 792) (612 . 792)))
  (check-equal? (inked (second its)) 0 "the back of the first sheet"))

(test-case "the numbers of pages go on from section to section, and say how many there are of all"
  (define (field code) (format "<w:fldSimple w:instr=\"~a\"><w:r><w:t>9</w:t></w:r></w:fldSimple>" code))
  (define (numbered text)
    (docx-bytes
     (string-append (p "One") (format "<w:p><w:pPr>~a</w:pPr></w:p>" (section 11906 16838 1440 "<w:headerReference w:type=\"default\" r:id=\"rId14\"/>")) (p "Two") (section 11906 16838 1440))
     #:parts (list (cons "word/header1.xml" (format "<w:hdr ~a>~a</w:hdr>" wml-namespaces text)))))
  (define (heads name text)
    (for/list ([page (in-list (pages (open-file! (put! name (numbered text)))))])
      (define-values (across _down pixels) (picture-pixels (as-picture page)))
      (subbytes pixels 0 (* 4 across 2 70))))
  (define its (heads "fields.docx" (string-append "<w:p>" (field "PAGE") "<w:r><w:t xml:space=\"preserve\"> of </w:t></w:r>" (field "NUMPAGES") "</w:p>")))
  (check-equal? (second its) (second (heads "words.docx" "<w:p><w:r><w:t>2 of 2</w:t></w:r></w:p>")))
  (check-equal? (first its) (first (heads "words1.docx" "<w:p><w:r><w:t>1 of 2</w:t></w:r></w:p>"))))

(test-case "footnotes are on the paper, and so are endnotes, after the text, of which the person is told"
  (define view (docx "notes.docx" (string-append (p "Held") (section 11906 16838 1440))))
  (define without (inked (first (pages view))))
  (define (exported view name)
    (choosing (file name) (run! view 'export-as-pdf) (until "the message" (lambda () (findf (lambda (m) (string-prefix? m (format "“~a” is written" name))) (messages))))))
  (update-view! view #:selection (selection-cursor 4))
  (check-equal? (run! view 'wordprocessor-footnote "As the court said in the case of the lost umbrella") 'done)
  (check-true (> (inked (first (pages view))) (+ without 1500)))
  (check-false (regexp-match? #rx"notes are after" (exported view "notes.pdf")))
  (define (cited name words)
    (docx name (string-append "<w:p><w:r><w:t>Held</w:t></w:r><w:r><w:endnoteReference w:id=\"2\"/></w:r></w:p>" (section 11906 16838 1440))
          #:parts (list (cons "word/endnotes.xml" (format "<w:endnotes ~a><w:endnote w:id=\"2\"><w:p><w:r><w:t>~a</w:t></w:r></w:p></w:endnote></w:endnotes>" wml-namespaces words)))))
  (define short (inked (first (pages (cited "short.docx" "As")))))
  (define at-the-end (cited "ends.docx" "As the court said in the case of the lost umbrella"))
  (check-true (> (inked (first (pages at-the-end))) (+ short 1000)))
  (check-regexp-match #rx"with one page. Its endnotes are after the text" (exported at-the-end "ends.pdf")))

(test-case "what only concerns whoever writes the text is not on the paper"
  (define (said name before after) (inked (first (pages (docx name (string-append "<w:p>" before "<w:r><w:t>Held words</w:t></w:r>" after "</w:p>" (section 11906 16838 1440))
                                                              #:parts (list (cons "word/comments.xml" (string-append "<?xml version=\"1.0\"?><w:comments " wml-namespaces "><w:comment w:id=\"3\" w:author=\"Ann\"><w:p><w:r><w:t>Why?</w:t></w:r></w:p></w:comment></w:comments>"))))))))
  (check-equal? (said "commented.docx" "<w:commentRangeStart w:id=\"3\"/>" "<w:commentRangeEnd w:id=\"3\"/><w:r><w:commentReference w:id=\"3\"/></w:r>") (said "plain.docx" "" "")))

(test-case "OpenDocument texts and .rtf files are printed too"
  (for ([name '("a.odt" "a.rtf")] [empty (list (empty-odf-bytes 'text) (empty-rtf-bytes))])
    (define view (open-file! (put! name empty)))
    (type! view "Dear Ann" 0)
    (define its (printed view))
    (check-equal? (length (cdr its)) 1 name)
    (check-true (> (inked (second its)) 100) name)))

;; ---- long documents (rackmac #1061) ------------------------------------------------------------------------
(define (in-sections n) (string-append (string-append* (for/list ([i (sub1 n)]) (format "<w:p><w:pPr>~a</w:pPr><w:r><w:t>Part ~a</w:t></w:r></w:p>" (section 11906 16838 1440) i))) (p "End") (section 11906 16838 1440)))

(test-case "the window has a turn between two sections, and what stops the work ends it there"
  (define view (docx "many.docx" (in-sections 12)))
  (define-values (turns made) (values 0 #f))
  (define (turn) (unless made (set! turns (add1 turns)) (void (call-soon turn))))
  (void (pages-of (record view) (current-workspace) view (lambda (its) (set! made its)) raise))
  (void (call-soon turn))
  (until "the pages" (lambda () made))
  (check-equal? (length made) 12)
  (check-true (>= turns 10) (format "~a turns" turns))
  (define-values (given more) (values #f 0))
  (define stop (pages-of (record view) (current-workspace) view (lambda (its) (set! given its)) raise))
  (stop)
  (void (pages view))        ; asked for after it, and there before
  (check-false given))

;; Many turns, since Rally makes a text's pages a few milliseconds at a time.
(define (turns-of name text)
  (define view (opened name text))
  (define-values (turns made) (values 0 #f))
  (define (turn) (unless made (set! turns (add1 turns)) (void (call-soon turn))))
  (void (pages-of (record view) (current-workspace) view (lambda (its) (set! made its)) raise))
  (void (call-soon turn))
  (until "the pages" (lambda () made))
  (values turns made view))
(test-case "the window has turns while the pages of one long text are made, and what stops the work ends it in the middle"
  (define-values (turns made view) (turns-of "one long.md" (string-append* (for/list ([n 400]) (format "## Part ~a\n\nIts words go on for a while, and then they end.\n\n" n)))))
  (check-true (> (length made) 20))
  (check-true (> turns 20) (format "~a turns" turns))
  (for ([page (in-list made)]) (check-true (> (inked page) 300)))
  (define-values (given n) (values #f 0))
  (define stop (pages-of (record view) (current-workspace) view (lambda (its) (set! given its)) raise))
  (define (turn) (set! n (add1 n)) (if (= n 8) (stop) (void (call-soon turn))))
  (void (call-soon turn))
  (until "the middle" (lambda () (= n 8)))
  (check-equal? (length (pages view)) (length made))
  (check-false given))

(test-case "a table far down in a long note is made for the paper too, and nothing in it is selected there"
  (define text (string-append (string-append* (for/list ([n 300]) (format "Paragraph ~a has a few words.\n\n" n))) "| Name | Sum |\n|---|---|\n| Ann | 12 |\n\nThe end\n"))
  (define view (opened "table below.md" text))
  (define last-page (inked (last (pages view))))
  (check-true (> last-page 1000))
  (define at (caar (regexp-match-positions #rx"Ann" text)))
  (update-view! view #:selection (selection-single at (+ at 3)))
  (check-equal? (inked (last (pages view))) last-page))

(test-case "what goes wrong while the pages are made is told, and the next document is made all the same"
  (define wrong (register! 'text-decorations 'wrong (lambda (_record) (list (lambda _ (if (current-paper) (error "no such look") (quote ())))))))
  (define view (opened "wrong.txt" "words\n"))
  (define said #f)
  (void (pages-of (record view) (current-workspace) view void (lambda (e) (set! said (exn-message e)))))
  (until "the failure" (lambda () said))
  (check-regexp-match #rx"no such look" said)
  (unregister! wrong)
  (check-equal? (length (pages view)) 1))

(test-case "Stop ends the making of a long document's pages, and says so"
  (define words (string-append* (for/list ([n 60]) (p (format "Line ~a of a text that goes on for quite some time" n)))))
  (define view (docx "Long one.docx" (string-append* (for/list ([_ 20]) (string-append words (format "<w:p><w:pPr>~a</w:pPr></w:p>" (section 11906 16838 1440)))))))
  (set! printed-so-far '())
  (define (said? rx) (ormap (lambda (m) (regexp-match? rx m)) (messages)))
  (define stopped? #f)
  (run! view 'print-document)
  (until "it to begin" (lambda () (when (said? #rx"Making the pages of .Long one") (unless stopped? (set! stopped? #t) (press! (open-shell!) 'escape))) stopped?))
  (until "the message" (lambda () (said? #rx"Stopped. The pages of .Long one")))
  (check-equal? printed-so-far '())
  ;; and it can be asked for again
  (check-equal? (car (printed view)) "Long one"))

(close-all!)
