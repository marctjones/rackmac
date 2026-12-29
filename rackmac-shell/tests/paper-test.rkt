#lang racket/base
;; A document on its pages: paper and margins as the file says, where pages start while it is typed in, headers and footers, the choice between pages and one long
;; page, and what the status line says.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/runtime-path racket/string
         (only-in "../../rally/rally/main.rkt" signal-peek theme-font window-content)
         (only-in "../../rally/rally/documents.rkt" document-save!)
         (only-in "../../rally/rally/element.rkt" element-descendants element-theme property) (only-in "../../rally/rally/draw.rkt" fill-rect! font-size render-picture write-picture) (only-in "../../rally/rally/test.rkt" press! window-run-frame!)
         (only-in "../../rally/rally/editor.rkt" editor-state-properties editor-state-text inline-image-height inline-image-width decoration-from decoration-kind decoration-set->list decoration-set? decoration-spec shown-as-content shown-as? line-look-background line-look-borders line-look-line-spacing line-look-prefix line-look-prefix-style line-look-style line-look-tab-stops line-look? text-style-color text-style-underline text-style-weight text-style? page-setup-footer page-setup-header page-setup-height page-setup-margins page-setup-width text-view-page-at page-info-number page-info-setup page-setup-header-distance text-view-page-count text-view-page-info text-view? selection-single text-style-size)
         (only-in "../../rally/rally/text.rkt" rope->string)
         (only-in "../../rackmac-docx/main.rkt" docx->bytes open-docx page page-start plain-docx-bytes with-first-page with-page-start with-pages with-section-break with-story with-story-picture)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-docx/tests/build.rkt" doc-xml make-package) (only-in "../../rackmac-docx/package.rkt" package->bytes package-names package-ref read-package)
         (only-in "../../rackmac-odf/main.rkt" empty-odf-bytes)
         (only-in "../../rackmac-kernel/part/text.rkt" change-apply document-change-with document-properties document-text make-document property-set->list same-value? string->rope text-change)
         "../decorations.rkt" "../entries.rkt" "../files.rkt" "../look.rkt" "../paper.rkt" "../settings.rkt" "../status.rkt" "../window.rkt" "../workspace.rkt")
(start-shell!)
(define shell (open-shell!))
(define (pane) (findf text-view? (element-descendants (window-content shell))))
(define (frame!) (turns) (window-run-frame! shell) (turns))
(define (opened name bytes) (define v (or (open-file! (put! name bytes)) (error 'opened "~a ~a" name (messages)))) (frame!) v)
(define (record-of view) (view-record (current-workspace) view))
(define (paper-of view) (paper-in (record-of view) (current-workspace) view))
;; The places of the letters that a page ends with inside a line
(define (properties-of view) (property-set->list (document-properties (document-record-value (record-of view)))))
(define (ends-inside view) (for*/list ([p (in-list (properties-of view))] #:when (eq? (third p) 'page-break) [at (in-range (first p) (second p))]) at))
;; The lines that a page starts with, as their words
(define (starts view)
  (define text (text-in view))
  (define properties (properties-of view))
  (for*/list ([p (in-list (sort properties < #:key first))] #:when (eq? (third p) 'page-break-before) [at (in-range (first p) (second p))] #:when (char=? (string-ref text at) #\newline))
    (define from (let back ([i at]) (if (or (= i 0) (char=? (string-ref text (sub1 i)) #\newline)) i (back (sub1 i)))))
    (string-replace (substring text from at) "\f" "^")))
;; The same, and what a new reading of the file says after it was saved.
;; in a file of its own each time, for one that is open is not read again
(define readings 0)
(define (check-starts view name expected)
  (set! readings (add1 readings))
  (check-equal? (starts view) expected)
  (define inside (ends-inside view))
  (document-save! (file-of view))
  (define again (opened (format "~a-~a" readings name) (file->bytes (file name))))
  (check-equal? (starts again) expected "in the file")
  (check-equal? (ends-inside again) inside "in the file")
  (check-equal? (text-in again) (text-in view)))
(define (edit! view from to words) (check-equal? (run! view 'edit-text (list (list from to words))) 'done))
(define (at view words) (caar (regexp-match-positions (regexp-quote words) (text-in view))))

(define plain (plain-docx-bytes "One\nTwo\nThree\nFour\n"))
(define (made change) (docx->bytes (change (open-docx plain))))
(define (break! view words) (define here (at view words)) (update-view! view #:selection (selection-single here here)) (check-equal? (run! view 'wordprocessor-page-break) 'done))

(test-case "the paper, the margins and the size of the text"
  (define view (opened "a5.docx" (made (lambda (d) (with-pages d '(0) (lambda (p) (page (page-start p) 8400 12000 1500 750 1200 600)))))))
  (define p (paper-of view))
  (check-equal? (list (paper-look-width p) (paper-look-height p) (paper-look-margins p)) '(560 800 (100 40 50 80)))
  (define s (setup-of p (signal-peek letters)))
  (check-equal? (list (page-setup-width s) (page-setup-height s) (page-setup-margins s)) '(560 800 (100 40 50 80)))
  (until "the number of pages" (lambda () (frame!) (page-words view)))
  (check-equal? (text-view-page-count (pane)) 1)
  (check-equal? (page-words view) "Page 1 of 1")
  (close-all!))

(test-case "a page starts after a page break, and where it starts follows what is typed and deleted"
  (define view (opened "breaks.docx" plain))
  (check-equal? (starts view) '())
  (break! view "Three")
  (check-equal? (length (starts view)) 1)
  (check-starts view "breaks.docx" (starts view))
  (edit! view (at view "Three") (at view "Three") "New\n")
  (check-starts view "breaks.docx" (starts view))
  (check-equal? (length (starts view)) 1)
  (define mark (at view "\f"))
  (edit! view mark (add1 mark) "")
  (check-starts view "breaks.docx" '())
  (check-equal? (run! view 'undo) 'done)
  (check-equal? (length (starts view)) 1)
  (close-all!))

(test-case "a section on a new page starts one, and one on the same page does not"
  (define two (opened "two.docx" (made (lambda (d) (with-section-break d 4 'next-page)))))
  (check-equal? (length (starts two)) 1)
  (check-equal? (hash-keys (paper-look-sections (paper-of two))) '(1))
  (check-starts two "two.docx" (starts two))
  (define same (opened "same.docx" (made (lambda (d) (with-section-break d 4 'continuous)))))
  (check-equal? (starts same) '())
  (close-all!))

;; What of a document's breaks the view shows: words, and 'nothing for a page break that takes no room.
(define (breaks-shown view)
  (for*/list ([d (in-list (decorations-for (record-of view) (current-workspace) view))] #:when (decoration-set? d) [m (in-list (decoration-set->list d))]
              [said (in-value (let ([spec (decoration-spec m)]) (if (shown-as? spec) (shown-as-content spec) spec)))]
              #:when (and (string? said) (regexp-match? #rx"break|\u200B" said)))
    (if (string=? said "\u200B") 'nothing (second (regexp-match #px"((?:page|section) break[^\u2009]*)" said)))))

;; They are worked out a moment after a change.
(define (check-breaks view expected) (until (format "~s" expected) (lambda () (frame!) (equal? (breaks-shown view) expected))))

(test-case "breaks are said in words on one long page, and on pages only where no page starts at them"
  (define view (opened "marks.docx" (made (lambda (d) (with-section-break d 4 'next-page)))))
  (check-breaks view '())
  (break! view "Two")
  (check-breaks view '(nothing))
  (define mark (at view "\f"))
  (check-equal? (run! view 'show-continuous) 'done)
  (check-breaks view '("section break, next page" "page break"))
  (check-equal? (run! view 'show-pages) 'done)
  (check-breaks view '(nothing))
  (edit! view mark (add1 mark) "")
  (check-breaks view '())
  (close-all!)
  ;; in a cell of a table nothing starts a page, so there the words stay
  (define broken "<w:p><w:r><w:t>One</w:t><w:br w:type=\"page\"/><w:t>two</w:t></w:r></w:p>")
  (define cell (opened "cell.docx" (package->bytes (make-package (doc-xml (string-append "<w:tbl><w:tblGrid><w:gridCol w:w=\"900\"/></w:tblGrid><w:tr><w:tc>" broken "</w:tc></w:tr></w:tbl><w:p/>"))))))
  (check-breaks cell '("page break"))
  (check-equal? (ends-inside cell) '())
  (close-all!))

(test-case "a page break with words at both sides of it starts a page inside the paragraph"
  (define view (opened "inside.docx" (package->bytes (make-package (doc-xml "<w:p><w:r><w:t>One</w:t><w:br w:type=\"page\"/><w:t>two</w:t></w:r></w:p><w:p/>")))))
  (define mark (at view "\f"))
  (check-breaks view '(nothing))
  (check-equal? (list (starts view) (ends-inside view)) (list '() (list mark)))
  (until "two pages" (lambda () (frame!) (eqv? (text-view-page-count (pane)) 2)))
  (check-equal? (list (text-view-page-at (pane) mark) (text-view-page-at (pane) (+ mark 1))) '(1 2))
  ;; without words before it the line starts the page, and with them again the letter ends one
  (edit! view 0 mark "")
  (check-starts view "inside.docx" '("^two"))
  (check-equal? (ends-inside view) '())
  (check-equal? (run! view 'undo) 'done)
  (check-starts view "inside.docx" '())
  (check-equal? (ends-inside view) (list mark))
  (close-all!))

(test-case "a page break that shows as nothing goes with Backspace and with Delete"
  (for* ([before (in-list '("Two" "One"))] [key (in-list '(backspace delete))] #:unless (and (string=? before "One") (eq? key 'delete)))
    (define view (opened (format "~a-~a.docx" before key) plain))
    (break! view before)
    (check-breaks view '(nothing))
    (define here (if (eq? key 'backspace) (at view before) (sub1 (at view "\f"))))
    (update-view! view #:selection (selection-single here here))
    (frame!)
    (define presses
      (let loop ([n 0])
        (cond [(or (= n 4) (not (string-contains? (text-in view) "\f"))) n]
              [else (press! shell key) (frame!) (loop (add1 n))])))
    (check-true (< 0 presses 4) (format "~a ~a: ~s" before key (text-in view)))
    (check-breaks view '())
    (close-all!)))

(define (sheets) (for/list ([n (in-range 1 (add1 (text-view-page-count (pane))))]) (define i (text-view-page-info (pane) n)) (list (page-setup-width (page-info-setup i)) (page-info-number i))))
(define (sections-of view)
  (for*/list ([p (in-list (sort (properties-of view) < #:key first))] #:when (eq? (third p) 'section) [at (in-range (first p) (second p))])
    (list (fourth p) (last (string-split (substring (text-in view) 0 at) "\n" #:trim? #f)))))
(test-case "each section is on its own paper, with its own numbers, also after edits"
  (define view
    (opened "mixed.docx" (made (lambda (d) (with-pages (with-section-break d 4 'next-page) '(1) (lambda (p) (page (page-start p) 15840 12240 1440 1440 1440 1440)))))))
  (check-equal? (paper-look-width (paper-of view)) 816)
  (until "what the status line says" (lambda () (frame!) (page-words view)))
  (check-equal? (page-words view) "Page 1 of 2")
  (check-equal? (sheets) '((816 1) (1056 2)))
  (define its (sections-of view))
  (check-equal? (map first its) '(1))
  (define first-line (second (first its)))
  ;; a new paragraph at either side of the place where it starts
  (edit! view (+ (at view first-line) 1) (+ (at view first-line) 1) "\n")
  (check-equal? (sections-of view) (list (list 1 (substring first-line 0 1))))
  (run! view 'undo)
  (check-equal? (sections-of view) its)
  (edit! view 0 0 "Dear\n")
  (check-equal? (sections-of view) its)
  (until "the pages" (lambda () (frame!) (equal? (text-view-page-count (pane)) 2)))
  (check-equal? (sheets) '((816 1) (1056 2)))
  (update-view! view #:selection (let ([here (at view first-line)]) (selection-single here here)))
  (check-equal? (run! view 'wordprocessor-remove-section-break) 'done)
  (check-equal? (sections-of view) '())
  (until "the pages" (lambda () (frame!) (equal? (text-view-page-count (pane)) 1)))
  (close-all!))

(test-case "a section has numbers of its own where the file says so, and one that goes on on its page is part of what is before it"
  (define view (opened "numbers-of-sections.docx" (made (lambda (d) (with-page-start (with-section-break (with-section-break d 4 'continuous) 8 'next-page) 2 7)))))
  (check-equal? (hash-keys (paper-look-sections (paper-of view))) '(2))
  (check-equal? (map first (sections-of view)) '(1 2))
  (until "the pages" (lambda () (frame!) (text-view-page-count (pane))))
  (check-equal? (sheets) '((816 1) (816 7)))
  (close-all!))

;; Edits at places by chance, with seeds of their own so that one that fails can be made again
(test-case "where pages start after many edits is what the file says"
  (for ([seed (in-range 4)])
    (define name (format "many-~a.docx" seed))
    (define view (opened name (made (lambda (d) (with-section-break (with-section-break d 4 'next-page) 8 'continuous)))))
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed seed)
      (for ([_ (in-range 25)])
        (define size (string-length (text-in view)))
        (define here (random size))
        (case (random 5)
          [(0) (update-view! view #:selection (selection-single here here)) (run! view 'wordprocessor-page-break)]
          [(1) (run! view 'edit-text (list (list here (min (sub1 size) (+ here (random 6))) "")))]
          [(2) (run! view 'undo)]
          [else (run! view 'edit-text (list (list here here (list-ref '("x" "\n" "a\nb") (random 3)))))])))
    (check-starts view name (starts view))
    (close-all!)))

(test-case "a style that starts a page does so when it is given, and no longer when it is taken away"
  (define styles
    (string-append "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"><w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"><w:name w:val=\"Normal\"/></w:style>"
                   "<w:style w:type=\"paragraph\" w:styleId=\"Title\"><w:name w:val=\"Title\"/><w:pPr><w:pageBreakBefore/></w:pPr></w:style></w:styles>"))
  (define body "<w:p><w:r><w:t>One</w:t></w:r></w:p><w:p><w:r><w:t>Two</w:t></w:r></w:p>")
  (define view (opened "styled.docx" (package->bytes (make-package (doc-xml body) #:parts (list (cons "word/styles.xml" styles))))))
  (define here (at view "Two"))
  (update-view! view #:selection (selection-single here here))
  (check-equal? (run! view 'wordprocessor-title) 'done)
  (check-starts view "styled.docx" '("Two"))
  (check-equal? (run! view 'wordprocessor-normal) 'done)
  (check-starts view "styled.docx" '())
  (close-all!))

(test-case "a table starts a page, after a section, a page break or by itself"
  (define (section before) (string-append "<w:p><w:pPr><w:sectPr/></w:pPr>" before "</w:p>"))
  (define table "<w:tbl><w:tblGrid><w:gridCol w:w=\"900\"/></w:tblGrid><w:tr><w:tc><w:p><w:r><w:t>cell</w:t></w:r></w:p></w:tc></w:tr></w:tbl>")
  (define (its-starts name before after)
    (define view (opened name (package->bytes (make-package (doc-xml (string-append "<w:p><w:r><w:t>One</w:t></w:r></w:p>" (section before) after "<w:p><w:r><w:t>End</w:t></w:r></w:p><w:sectPr/>"))))))
    (begin0 (starts view) (close-all!)))
  (check-equal? (its-starts "s1.docx" "" table) '("cell"))
  (check-equal? (its-starts "s2.docx" "" "") '("End"))
  (check-equal? (its-starts "s3.docx" "<w:r><w:t>words</w:t></w:r>" table) '("cell"))
  (define (pages-of name body)
    (define view (opened name (package->bytes (make-package (doc-xml (string-append "<w:p><w:r><w:t>One</w:t></w:r></w:p>" body "<w:p><w:r><w:t>End</w:t></w:r></w:p><w:sectPr/>"))))))
    (until "its pages" (lambda () (frame!) (page-words view)))
    (begin0 (list (starts view) (text-view-page-count (pane)) (text-view-page-at (pane) (at view "cell"))) (close-all!)))
  (check-equal? (pages-of "t1.docx" (string-append "<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>" table)) '(("cell") 2 2))
  (check-equal? (pages-of "t2.docx" (string-replace table "<w:tc><w:p>" "<w:tc><w:p><w:pPr><w:pageBreakBefore/></w:pPr>")) '(("cell") 2 2))
  (check-equal? (pages-of "t3.docx" (string-replace table "</w:p></w:tc>" "</w:p><w:p><w:pPr><w:pageBreakBefore/></w:pPr><w:r><w:t>more</w:t></w:r></w:p></w:tc>")) '(() 1 1)))

(test-case "between two paragraphs is the larger of their spaces, or both where the file asks for it"
  (define body "<w:p><w:pPr><w:spacing w:after=\"300\"/></w:pPr><w:r><w:t>One</w:t></w:r></w:p><w:p><w:pPr><w:spacing w:before=\"150\"/></w:pPr><w:r><w:t>Two</w:t></w:r></w:p>")
  (define older "<w:settings xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"><w:compat><w:doNotUseHTMLParagraphAutoSpacing/></w:compat></w:settings>")
  (define (its-space name parts)
    (define view (opened name (package->bytes (make-package (doc-xml body) #:parts parts))))
    (define on-pages (property (pane) 'paragraph-space))
    (check-equal? (run! view 'show-continuous) 'done)
    (frame!)
    (begin0 (list on-pages (property (pane) 'paragraph-space)) (run! view 'show-pages) (close-all!)))
  (check-equal? (its-space "larger.docx" '()) '(larger larger))
  (check-equal? (its-space "both.docx" (list (cons "word/settings.xml" older))) '(both both))
  (define note (opened "spaces.txt" "One\n"))
  (check-equal? (property (pane) 'paragraph-space) 'both)
  (close-all!))

(test-case "lines of a set height, which most of a text has, make its line spacing"
  (define (its-spacing name line rule)
    (define body (format "<w:p><w:pPr><w:spacing w:line=\"~a\" w:lineRule=\"~a\"/><w:rPr><w:sz w:val=\"20\"/></w:rPr></w:pPr><w:r><w:rPr><w:sz w:val=\"20\"/></w:rPr><w:t>words</w:t></w:r></w:p>" line rule))
    (define view (opened name (package->bytes (make-package (doc-xml body)))))
    (begin0 (paper-look-line-spacing (paper-of view)) (close-all!)))
  (check-equal? (its-spacing "l1.docx" 360 "auto") 3/2)
  (check-equal? (its-spacing "l2.docx" 360 "exact") 3/2)
  (check-equal? (its-spacing "l3.docx" 100 "exact") 1 "never less than the letters take"))

(test-case "a paragraph has its own line spacing, stops for tabs, lines round it and colour behind it, and its number looks as its words do"
  (define (paragraph properties words) (format "<w:p><w:pPr>~a</w:pPr><w:r><w:t>~a</w:t></w:r></w:p>" properties words))
  (define numbered
    (string-append "<w:numbering xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"><w:abstractNum w:abstractNumId=\"0\"><w:lvl w:ilvl=\"0\"><w:start w:val=\"1\"/>"
                   "<w:numFmt w:val=\"decimal\"/><w:lvlText w:val=\"%1.\"/></w:lvl></w:abstractNum><w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num></w:numbering>"))
  (define body
    (string-append
     (paragraph "<w:spacing w:line=\"480\" w:lineRule=\"auto\"/>" "double")
     (paragraph "" "close")
     (paragraph "<w:tabs><w:tab w:val=\"right\" w:pos=\"9000\" w:leader=\"dot\"/><w:tab w:val=\"bar\" w:pos=\"300\"/><w:tab w:val=\"left\" w:pos=\"1500\"/></w:tabs>" "tabs")
     (paragraph (string-append "<w:pBdr><w:top w:val=\"single\" w:sz=\"12\" w:color=\"FF0000\"/><w:left w:val=\"single\" w:sz=\"4\" w:color=\"auto\"/><w:bottom w:val=\"nil\"/></w:pBdr>"
                               "<w:shd w:val=\"clear\" w:fill=\"FFFF00\"/>") "box")
     (paragraph "<w:shd w:val=\"clear\" w:fill=\"000080\"/>" "blue")
     (paragraph "<w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"1\"/></w:numPr><w:rPr><w:b/><w:u w:val=\"single\"/><w:sz w:val=\"52\"/></w:rPr>" "item")))
  (define view (opened "looks.docx" (package->bytes (make-package (doc-xml body) #:parts (list (cons "word/numbering.xml" numbered))))))
  ;; what is said of the line with these words: the first that says something else than `usual`
  (define (said words get usual)
    (define here (at view words))
    (for*/first ([d (in-list (decorations-for (record-of view) (current-workspace) view))] #:when (decoration-set? d)
                 [m (in-list (decoration-set->list d))] #:when (and (= (decoration-from m) here) (line-look? (decoration-spec m)) (not (equal? (get (decoration-spec m)) usual))))
      (get (decoration-spec m))))
  (until "the looks" (lambda () (turns) (and (said "item" line-look-prefix 0) (said "double" line-look-line-spacing #f))))
  (check-equal? (said "double" line-look-line-spacing #f) 2)
  (check-equal? (said "close" line-look-line-spacing #f) 1)
  (check-equal? (said "tabs" line-look-tab-stops '()) '((100 start #f) (600 end dots)))
  (check-equal? (said "box" line-look-borders #f) '((2 "#FF0000") #f #f 1))
  (check-equal? (list (said "box" line-look-background #f) (text-style-color (said "box" line-look-style #f))) '("#ffff00" "#000000"))
  (check-equal? (list (said "blue" line-look-background #f) (text-style-color (said "blue" line-look-style #f))) '("#000080" "#ffffff"))
  (check-equal? (said "item" line-look-prefix 0) "1. ")
  (define label (said "item" line-look-prefix-style 'dim))
  (check-equal? (list (text-style-weight label) (text-style-underline label)) '(bold #f))
  (check-equal? (text-style-size label) (/ (* 26 4/3) 13))
  (close-all!))

(test-case "a dark blue is a colour, near black is not, and of the same drawing twice each is shown"
  (define (coloured words hex) (format "<w:p><w:r><w:rPr><w:color w:val=\"~a\"/></w:rPr><w:t>~a</w:t></w:r></w:p>" hex words))
  (define line "<w:r><w:pict/></w:r>")
  (define view (opened "look.docx" (package->bytes (make-package (doc-xml (string-append (coloured "blue" "0000FF") (coloured "navy" "000080") (coloured "coal" "1A1A1A") "<w:p>" line line "</w:p>"))))))
  (define (marks) (append-map (lambda (d) (if (decoration-set? d) (decoration-set->list d) '())) (decorations-for (record-of view) (current-workspace) view)))
  (define mark "\uFFFC\uFFFC")
  ;; what Rally keeps in the mark of a style is a structure of its own, with the style first
  (define (colour-of m) (and (eq? (decoration-kind m) 'mark) (let ([s (vector-ref (struct->vector (decoration-spec m)) 1)]) (and (text-style? s) (text-style-color s)))))
  (until "the look" (lambda () (turns) (pair? (marks))))
  (define (colours-at words)
    (define here (at view words))
    (filter values (for/list ([m (in-list (marks))] #:when (= (decoration-from m) here)) (colour-of m))))
  (check-equal? (map colours-at '("blue" "navy" "coal")) '(("#0000ff") ("#000080") ()))
  (define here (at view mark))
  (check-equal? (sort (for/list ([m (in-list (marks))] #:when (eq? (decoration-kind m) 'replace)) (decoration-from m)) <) (list here (add1 here)))
  (close-all!))

(test-case "bullets are the signs that the file means, which Rally draws as text and not as pictures in colour"
  (define (level n sign) (format "<w:abstractNum w:abstractNumId=\"~a\"><w:lvl w:ilvl=\"0\"><w:start w:val=\"1\"/><w:numFmt w:val=\"bullet\"/><w:lvlText w:val=\"~a\"/><w:rPr><w:rFonts w:ascii=\"Symbol\" w:hAnsi=\"Symbol\"/></w:rPr></w:lvl></w:abstractNum>" n sign))
  (define signs '("\uF0A8" "\uF0A9" "\uF0AA" "\uF0A7" "\uF0AB" "\uF0B7"))     ; diamond, heart, spade, club, an arrow both ways, and a usual bullet
  (define lists
    (string-append "<w:numbering xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">"
                   (string-append* (for/list ([s (in-list signs)] [n (in-naturals 1)]) (level n s)))
                   (string-append* (for/list ([_ (in-list signs)] [n (in-naturals 1)]) (format "<w:num w:numId=\"~a\"><w:abstractNumId w:val=\"~a\"/></w:num>" n n))) "</w:numbering>"))
  (define (item n) (format "<w:p><w:pPr><w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"~a\"/></w:numPr></w:pPr><w:r><w:t>Item</w:t></w:r></w:p>" n))
  (define body (string-append* (for/list ([_ (in-list signs)] [n (in-naturals 1)]) (item n))))
  (define view (opened "signs.docx" (package->bytes (make-package (doc-xml body) #:parts (list (cons "word/numbering.xml" lists))))))
  (define (labels)
    (for*/list ([d (in-list (decorations-for (record-of view) (current-workspace) view))] #:when (decoration-set? d) [m (in-list (decoration-set->list d))] #:when (eq? (decoration-kind m) 'line)
                [v (in-vector (struct->vector (decoration-spec m)))] #:when (and (string? v) (not (string=? v ""))))
      (string-trim v)))
  (until "the labels" (lambda () (turns) (= (length (labels)) (length signs))))
  (check-equal? (labels) '("\u2666" "\u2665" "\u2660" "\u2663" "\u2194" "\u2022"))
  (close-all!))

(test-case "an OpenDocument text has pages too"
  (define view (opened "text.odt" (empty-odf-bytes 'text)))
  (define p (paper-of view))
  (check-true (and p (< 700 (paper-look-width p) 850)))
  (until "the page" (lambda () (frame!) (page-words view)))
  (check-equal? (page-words view) "Page 1 of 1")
  (close-all!))

(test-case "a change with more said of the text after it"
  (define d (make-document (string->rope "One\nTwo\n") '((3 4 a 1) (7 8 a 1))))
  (define-values (new back) (change-apply (document-change-with (text-change d '((0 0 "New\n"))) #:set '((3 4 b #t)) #:remove '((7 8 a))) d))
  (check-equal? (rope->string (document-text new)) "New\nOne\nTwo\n")
  (check-equal? (property-set->list (document-properties new)) '((3 4 b #t) (11 12 a 1)))
  (define-values (old _again) (change-apply back new))
  (check-true (same-value? old d)))

;; The letters go by the paper, whatever size the window's own have.
(test-case "the size of the letters goes with the paper"
  (define view (opened "size.docx" plain))
  (define its (font-size (theme-font (element-theme (pane)))))
  (check-equal? (font-size (signal-peek letters)) its)
  (define (size-now) (* its (text-style-size (property (pane) 'font))))
  (check-= (size-now) 13 0.001)
  (check-equal? (property (pane) 'zoom) 1)
  (check-equal? (run! view 'bigger-text) 'done)
  (frame!)
  ;; the pages are drawn larger with all that is on them
  (check-true (> (property (pane) 'zoom) 1))
  (check-= (size-now) 13 0.001)
  (check-equal? (page-setup-width (property (pane) 'pages)) (paper-look-width (paper-of view)))
  (check-equal? (run! view 'show-continuous) 'done)
  (frame!)
  (check-equal? (property (pane) 'zoom) 1)
  (check-equal? (run! view 'show-pages) 'done)
  (check-equal? (run! view 'usual-text-size) 'done)
  (close-all!))

(define (said setup-edge n count info)
  (define v (setup-edge n count info))
  (define words (and v (rope->string (editor-state-text v))))
  words)
;; (list from to value) of each range of a property
(define (ranges v key) (for/list ([p (in-list (property-set->list (editor-state-properties v)))] #:when (eq? (third p) key)) (list (first p) (second p) (fourth p))))
(define (aligned v) (map third (ranges v 'align)))

(define (page-info-of _number) (text-view-page-info (pane) 1))
(test-case "headers and footers, with the page's number, a first page of its own, and numbers that start later"
  (define bytes
    (made (lambda (d)
            (with-page-start
             (with-story (with-story (with-first-page (with-story d 0 'header 'default "{bold}Acme{plain}{tab}Memo{tab}Page {page} of {pages}{line}Second") 0 #t) 0 'header 'first "Cover") 0 'footer 'default "Below")
             0 5))))
  (define view (opened "stories.docx" bytes))
  (define s (setup-of (paper-of view) (signal-peek letters)))
  (break! view "Three")
  (until "two pages" (lambda () (frame!) (eqv? (text-view-page-count (pane)) 2)))
  (define infos (list (text-view-page-info (pane) 1) (text-view-page-info (pane) 2)))
  (define (page-info-of number) (if (= number 5) (first infos) (second infos)))
  (check-equal? (map page-info-number infos) '(5 6))
  (check-equal? (said (page-setup-header s) 5 9 (page-info-of 5)) "Cover\n")
  (check-equal? (said (page-setup-header s) 6 9 (page-info-of 6)) "Acme\tMemo\tPage 6 of 9\nSecond\n")
  (check-equal? (said (page-setup-footer s) 6 9 (page-info-of 6)) "Below\n")
  (check-false ((page-setup-footer s) 5 9 (page-info-of 5)))
  (check-eq? ((page-setup-header s) 6 9 (page-info-of 6)) ((page-setup-header s) 6 9 (page-info-of 6)))
  (check-equal? (ranges ((page-setup-header s) 6 9 (page-info-of 6)) 'bold) '((0 4 #t)))
  (check-equal? (said (page-setup-header s) 1000 1200 (page-info-of 1000)) "Acme\tMemo\tPage 1000 of 1200\nSecond\n")
  (check-equal? (map (lambda (r) (take r 2)) (ranges ((page-setup-header s) 1000 1200 (page-info-of 1000)) 'word-field)) '((15 19) (23 27)) "a number is as long as it is")
  (close-all!))

(test-case "a header has the fonts, colours and pictures of the file, and saving keeps them"
  (define logo (write-picture (render-picture 40 20 (lambda (g) (fill-rect! g "#cc0000" 0 0 40 20)))))
  (define bytes
    (made (lambda (d) (with-story-picture (with-story d 0 'header 'default "Acme{tab}{tab}Page {page}") 0 'header 'default logo '(160 . 80)))))
  (define view (opened "logo.docx" bytes))
  (define its (first (paper-look-edges (paper-of view))))
  (check-equal? (page-edge-distance its) 48)
  (define looks (append-map decoration-set->list ((edge-looks-for (record-of view) (current-workspace) view) (page-edge-text its))))
  (define shown (for/first ([d (in-list looks)] #:when (shown-as? (decoration-spec d))) (shown-as-content (decoration-spec d))))
  (check-equal? (list (inline-image-width shown) (inline-image-height shown)) '(144 72))
  (define s (setup-of (paper-of view) (signal-peek letters) #:looks (edge-looks-for (record-of view) (current-workspace) view)))
  (check-equal? (list (page-setup-header-distance s) (first (page-setup-margins s))) '(48 96) "what it needs more, Rally takes from the page that has it")
  (check-equal? (said (page-setup-header s) 3 4 (page-info-of 3)) "\uFFFCAcme\tPage 3\n")
  ;; an edit leaves the page as it is, and the header in the file
  (define before (paper-of view))
  (edit! view 0 0 "Dear ")
  (check-equal? (paper-of view) before)
  (document-save! (file-of view))
  (define (parts b) (define p (read-package b)) (for/list ([n (in-list (package-names p))] #:when (regexp-match? #rx"header|media" n)) (cons n (package-ref p n))))
  (check-equal? (length (parts bytes)) 3)
  (check-equal? (parts (file->bytes (file "logo.docx"))) (parts bytes))
  (close-all!))

(test-case "Page Numbers puts them in the middle"
  (define view (opened "numbers.docx" plain))
  (check-equal? (run! view 'wordprocessor-page-numbers) 'done)
  (define footer (page-setup-footer (setup-of (paper-of view) (signal-peek letters))))
  (check-equal? (said footer 3 4 (page-info-of 1)) "Page 3 of 4\n")
  (check-equal? (aligned (footer 3 4 (page-info-of 1))) '(center))
  (close-all!))

(test-case "one long page, and back"
  (define view (opened "long.docx" plain))
  (check-equal? (run! view 'show-continuous) 'done)
  (frame!)
  (check-false (paper-of view))
  (check-false (text-view-page-count (pane)))
  (until "no page in the status line" (lambda () (frame!) (not (page-words view))))
  (check-equal? (run! view 'show-pages) 'done)
  (until "the page" (lambda () (frame!) (page-words view)))
  (check-equal? (text-view-page-count (pane)) 1)
  (close-all!))

(test-case "a text that is for no paper has no pages"
  (define view (opened "notes.txt" "One\nTwo\n"))
  (check-false (paper-of view))
  (check-false (page-words view))
  (close-all!))
