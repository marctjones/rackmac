#lang racket/base
;; The Reading view of a Docling document (docs/DOCLING-MODE-DESIGN.md §11): what a person sees, from
;; small built documents (tests/docling-build.rkt) and, when RACKMAC_DOCLING_SAMPLES names the folder
;; of the ten real samples (§11.1), from those. Every check that changes the look also checks that an
;; unedited file still saves byte for byte.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string racket/gui/base racket/math
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/modes.rkt" "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/command.rkt"
         "../rackmac/ext/docling/docling-view.rkt" "docling-page-util.rkt" "../rackmac/ext/docling/docling-table.rkt"
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt"
         "docling-build.rkt" "docling-oracle.rkt"
         (only-in "../rackmac/ext/docling/docling-page.rkt" dlopts-labels?)
         (only-in "../rackmac/ext/docling/docling-kinds.rkt" picture-box kv-lines)
         (only-in "../rackmac/text-engine/view-kinds.rkt" line-style? line-style-label)
         (only-in "../rackmac/text-engine/document.rkt" engine-view-font)
         (rename-in "../rackmac/ui/tokens.rkt" [token color-token]))

(define dir (make-temporary-file "rackmac-docling-reading~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define (open-text text) (let ([b (open-file! (write-docling-file dir text))]) (set-current-buffer! b) b))
(define (open-sample name) (let ([b (open-file! (sample-path name))]) (set-current-buffer! b) b))
(define (lines b) (string-split (page-string b) "\n"))
(define (saved b) (string->jdoc (bytes->string/utf-8 (send b file-bytes))))
(define (unchanged? b) (equal? (send b file-bytes) (file->bytes (send b get-path))))
(define (structure! on?)
  (setting-set! 'docling-show-labels on?)
  (for ([b (in-list (all-buffers))] #:when (docling-shown? b)) (docling-rerender! b)))
;; Each paragraph's head info, in page order.
(define (infos b) (for*/list ([p (in-range (add1 (last-paragraph b)))] [i (in-value (paragraph-info b p))] #:when i) i))
(define (count-of s xs) (length (filter (lambda (x) (equal? x s)) xs)))

;; ---- rich table cells (#509) -------------------------------------------------------------------

;; A table whose first cell is a rich cell: a group under the table, named by the cell's `ref`.
(define rich-doc
  (docling-doc->string
   (list (txt "#/body" "text" "Before the table")
         (txt "#/groups/0" "text" "Feature" #:formatting '(("bold" . #t)))
         (txt "#/groups/0" "text" "in bold")
         (txt "#/body" "text" "After the table")
         (grp "#/tables/0" "unspecified" "rich_cell_group_1_0_0" #:children '("#/texts/1" "#/texts/2"))
         (tbl "#/body" 1 2 (list (cell-at 0 0 "Feature in bold" #:header #t #:ref "#/groups/0") (cell-at 0 1 "Plain" #:header #t))
              #:children '("#/groups/0")))
   #:body '("#/texts/0" "#/tables/0" "#/texts/3")))

(test-case "a rich cell's text is drawn in its grid only, not again after the table"
  (for ([on? '(#f #t)])
    (structure! on?)
    (define b (open-text rich-doc))
    (check-equal? (count-of "Feature" (lines b)) 0 "no loose paragraph repeats the cell")
    (check-equal? (length (regexp-match* #rx"Feature" (page-string b))) 1 "the grid stands for it once")
    (check-equal? (map hd-kind (infos b)) '(text table text))
    (check-true (unchanged? b) "an unedited file saves byte for byte")
    (kill-buffer! b))
  (structure! #f))

(test-case "editing around a table with rich cells leaves the cells' items as they were"
  (define b (open-text rich-doc))
  (define p (position-paragraph b (caar (regexp-match-positions #rx"After" (page-chars b)))))
  (send (pg b) insert "Text " (add1 (paragraph-start b p)))
  (define d (saved b))
  (check-equal? (jref (docling-item d "#/texts/1") "text") "Feature")
  (check-equal? (jref (docling-item d "#/texts/3") "text") "Text After the table")
  (check-equal? (map (lambda (c) (jref c "$ref")) (jref (docling-item d "#/tables/0") "children")) '("#/groups/0"))
  (kill-buffer! b))

;; ---- text inside pictures (#510) ---------------------------------------------------------------

(define picture-doc
  (docling-doc->string
   (list (txt "#/body" "text" "Before the figure")
         (txt "#/pictures/0" "caption" "Figure 1: a chart")
         (txt "#/pictures/0" "text" "42")
         (txt "#/pictures/0" "text" "17")
         (txt "#/body" "text" "After the figure")
         (pic "#/body" #:children '("#/texts/1" "#/texts/2" "#/texts/3") #:captions '("#/texts/1")))
   #:body '("#/texts/0" "#/pictures/0" "#/texts/4")))

(test-case "Reading hides the text a converter found inside a picture; its caption stays"
  (structure! #f)
  (define b (open-text picture-doc))
  (define ls (lines b))
  (check-false (member "42" ls))
  (check-false (member "17" ls))
  (check-not-false (member "Figure 1: a chart" ls) "a caption is not text inside the picture")
  (check-true (unchanged? b))
  (kill-buffer! b))

(test-case "Structure shows it, after its picture"
  (structure! #t)
  (define b (open-text picture-doc))
  (define kinds (map (lambda (i) (cons (hd-kind i) (hd-label i))) (infos b)))
  (check-equal? (map car kinds) '(text picture text text text text))
  (check-not-false (member "42" (lines b)))
  (check-true (unchanged? b))
  (structure! #f)
  (kill-buffer! b))

(test-case "hidden is not gone: editing in Reading keeps the picture's text in the file"
  (structure! #f)
  (define b (open-text picture-doc))
  (define p (position-paragraph b (caar (regexp-match-positions #rx"After" (page-chars b)))))
  (send (pg b) insert "Just " (add1 (paragraph-start b p)))
  ;; and a structural edit: Enter splits the first paragraph, which re-orders the body's children
  (send (pg b) set-position (+ 1 (paragraph-start b 0) 6))
  (run-command 'docling-enter)
  (define d (saved b))
  (check-equal? (for/list ([r (in-list (jref (docling-item d "#/pictures/0") "children"))]) (jref (docling-item d (jref r "$ref")) "text"))
                '("Figure 1: a chart" "42" "17"))
  (check-true (picture-text? d "#/texts/2"))
  (check-false (picture-text? d "#/texts/1") "the caption")
  (kill-buffer! b))

;; ---- the real samples ----------------------------------------------------------------------------

(when samples-dir
  (test-case "samples: rich cells once (docx_rich_tables_01, the 10-Q)"
    (structure! #f)
    (define b (open-sample "docx_rich_tables_01.docx.json"))
    (check-equal? (length (regexp-match* #rx"Reorganize into the mandatory sequence" (page-string b))) 1)
    (check-true (unchanged? b))
    (kill-buffer! b)
    (define q (open-sample "grve_10q_htm.xml.json"))
    (check-equal? (length (regexp-match* #rx"Schedule of dividends payable, related party" (send q document-text))) 2 "once in each of its two tables")
    (check-true (unchanged? q))
    (kill-buffer! q))
  (test-case "samples: 2203.01017v2 hides 290 picture texts (304 children less 14 captions) in Reading and shows them in Structure"
    (define (picture-texts b)
      (define d (docling-document-of b))
      (for/sum ([i (in-list (infos b))] #:when (and (hd-block i) (picture-text? d (block-ref (hd-block i))))) 1))
    (structure! #f)
    (define b (open-sample "2203.01017v2.json"))
    (check-equal? (picture-texts b) 0)
    (check-true (unchanged? b))
    (structure! #t)
    (check-equal? (picture-texts b) 290)
    (structure! #f)
    (kill-buffer! b)))
(unless samples-dir
  (displayln "docling-reading-test: RACKMAC_DOCLING_SAMPLES is not set; the sample checks are skipped."))

;; ---- Reading and Structure (#511) ----------------------------------------------------------------

(define plain-doc
  (docling-doc->string
   (append (list (txt "#/body" "title" "Swimming in the lake")
                 (txt "#/body" "section_header" "Let's swim" #:level 1)
                 (txt "#/body" "text" (string-append "To get started with swimming, first lay down in a water and try not to drown, "
                                                     "then paddle about and enjoy the summer warmth for as long as it lasts.")))
           (list (txt "#/groups/0" "list_item" "You can relax and look around" #:extra '(("enumerated" . #f) ("marker" . "")))
                 (txt "#/groups/0" "checkbox_unselected" "Bring a towel")
                 (grp "#/body" "list" "list" #:children '("#/texts/3" "#/texts/4"))
                 (tbl "#/body" 2 2 (list (cell-at 0 0 "Food" #:header #t) (cell-at 0 1 "Calories" #:header #t)
                                         (cell-at 1 0 "Leaves") (cell-at 1 1 "50")))))
   #:body '("#/texts/0" "#/texts/1" "#/texts/2" "#/groups/0" "#/tables/0")))

;; The page as the engine's view lays it out (tests/docling-page-util.rkt), 1400 px wide as a big window.
(define W 1400)
(define (laid-out b) (page-view b W) b)
;; The x of each paragraph's first character, and the positions where rows start.
(define (geometry b)
  (values (for/list ([p (in-range (last-paragraph b))]) (x-of-pos b (add1 (paragraph-start b p)) W))
          (row-starts b W)))
;; The first replace box whose spec is of `kind` ('dl-table, 'dl-picture, 'dl-kv), as the view lays it out.
(define (box-of b kind [w W])
  (for*/first ([p (in-range (add1 (last-paragraph b)))]
               [pos (in-range (paragraph-start b p) (max (paragraph-start b p) (paragraph-end b p)))]
               [sg (in-value (replace-seg-at b pos w))]
               #:when (and sg (vector? (replace-seg-spec sg)) (eq? (vector-ref (replace-seg-spec sg) 0) kind)))
    sg))
;; Through the tab's own view: a click is given the tab its view shows (VIEW-API-A), so it must be a view the
;; document owns, not this test's sized page-view (whose seg says what was clicked).
(define own-views (make-weak-hasheq))
(define (own-view b)
  (or (send (pg b) current-view)
      (hash-ref! own-views b (lambda () (send (pg b) make-view (new frame% [label "own"] [width W] [height 600]))))))
(define (click! b sg) (send (own-view b) click-replace! sg))

(test-case "a document opens in Reading: no gutter, no lead"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text plain-doc))
  (check-false (dlopts-labels? (page-opts b)) "no names in the margin")
  (kill-buffer! b))

(test-case "Show Structure keeps the text where it was: same x, same line breaks"
  (setting-set! 'docling-show-labels #f)
  (define b (laid-out (open-text plain-doc)))
  (define-values (xs-reading breaks-reading) (geometry b))
  (setting-set! 'docling-show-labels #t)
  (docling-set-structure! b #t)
  (check-true (dlopts-labels? (page-opts b)) "Structure names the blocks")
  (define-values (xs-structure breaks-structure) (geometry b))
  (for ([a (in-list xs-reading)] [s (in-list xs-structure)]) (check-= s a 0.5 "the text's x"))
  (check-equal? breaks-structure breaks-reading "the same line breaks")
  (setting-set! 'docling-show-labels #f)
  (docling-set-structure! b #f)
  (kill-buffer! b))

(test-case "toggling Structure twice after an edit leaves the edit undoable"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text plain-doc))
  (send (pg b) insert "Calm: " (add1 (paragraph-start b 2)))
  (check-true (string-contains? (page-string b) "Calm: To get started"))
  (for ([on? '(#t #f)]) (setting-set! 'docling-show-labels on?) (docling-set-structure! b on?))
  (send (pg b) undo)
  (check-false (string-contains? (page-string b) "Calm:") "⌘Z still undoes the edit")
  (kill-buffer! b))

(test-case "Structure names blocks as the Paragraph menu does, none clipped, at the top of their block"
  (setting-set! 'docling-show-labels #t)
  (define b (laid-out (open-text plain-doc)))
  (define names (for/list ([p (in-range (last-paragraph b))]) (docling-paragraph-name b p)))
  (check-equal? names '("Title" "Heading 1" "Text" "List Item" "Checkbox" "Table"))
  ;; the names are drawn in the page's left margin (text-engine/view.rkt): each fits it
  (define g (send (page-view b W) get-x-inset))
  (define dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
  (send dc set-font (make-font #:size 10 #:family 'swiss))
  (for ([n (in-list names)])
    (define-values (w h d a) (send dc get-text-extent n))
    (check-true (<= (+ w 12) g) (format "~a fits the margin" n)))
  (define table-p (sub1 (last-paragraph b)))
  (define r (vector-ref (row-at b (paragraph-start b table-p) W) 0))
  (check-not-false (for/or ([sp (in-list (row-lines r))]) (and (line-style? sp) (equal? (line-style-label sp) "Table")))
                   "the table's name is on its first row, at its top")
  (setting-set! 'docling-show-labels #f)
  (kill-buffer! b))

(when samples-dir
  (test-case "samples: Wikipedia's Reading view starts with the article, not the site's navigation"
    (setting-set! 'docling-show-labels #f)
    (setting-set! 'docling-show-furniture #f)
    (define b (open-sample "wiki_duck.html.json"))
    (check-equal? (car (lines b)) "Contents" "the article's body starts with its contents")
    (check-false (member "Jump to content" (lines b)) "the site's navigation is furniture")
    (check-true (unchanged? b))
    (kill-buffer! b)))

;; ---- spacing and hanging indents (#512) ------------------------------------------------------------

(define spaced-doc
  (docling-doc->string
   (list (txt "#/body" "text" "First body paragraph.")
         (txt "#/body" "text" "Second body paragraph.")
         (txt "#/body" "section_header" "A heading" #:level 1)
         (txt "#/body" "text" "Body under the heading.")
         (txt "#/groups/0" "list_item" (string-append "A list item long enough to wrap onto a second line, so that the hanging indent "
                                                      "can be measured where the second line of its text begins in the column.")
              #:extra '(("enumerated" . #f) ("marker" . "")))
         (txt "#/groups/0" "list_item" "A second item" #:extra '(("enumerated" . #f) ("marker" . "")))
         (grp "#/body" "list" "list" #:children '("#/texts/4" "#/texts/5")))
   #:body '("#/texts/0" "#/texts/1" "#/texts/2" "#/texts/3" "#/groups/0")))

;; The top of paragraph p's text, and the bottom of paragraph p's last line.
(define (para-top b p) (text-top b (add1 (paragraph-start b p)) W))
(define (para-bottom b p) (text-bottom b (paragraph-end b p) W))
(define (line-height b) (row-text-h (vector-ref (row-at b 1 W) 0)))   ; a body line's text band

(test-case "headings have space above them, body paragraphs half a line, a list's items none"
  (setting-set! 'docling-show-labels #f)
  (define b (laid-out (open-text spaced-doc)))
  (define lh (line-height b))
  (define (gap p) (- (para-top b p) (para-bottom b (sub1 p))))
  (check-= (gap 1) (round (* 0.5 lh)) 1.5 "body after body: half a line")
  (check-= (gap 2) (round (* 1.0 lh)) 1.5 "a Heading 1: a whole line")
  (check-= (gap 3) (round (* 0.25 lh)) 1.5 "body under a heading sits close")
  (check-= (gap 5) 0 1.5 "between the items of one list: none")
  (check-= (para-top b 0) 0 0.5 "nothing above the first paragraph")
  (check-true (unchanged? b) "spacing writes nothing")
  (check-false (string-contains? (page-string b) "  ") "and adds no text")
  (kill-buffer! b))

(test-case "a wrapped list item's second line starts under its text, not under its marker"
  (setting-set! 'docling-show-labels #f)
  (define b (laid-out (open-text spaced-doc)))
  (define p 4)
  (define start (paragraph-start b p))
  (define second-row (for/first ([r (in-list (row-starts b W))] #:when (> r (add1 start))) r))
  (check-true (< second-row (paragraph-end b p)) "the item wraps")
  (check-= (x-of-pos b second-row W) (x-of-pos b (add1 start) W) 0.5)
  (kill-buffer! b))

;; ---- tables (#514) --------------------------------------------------------------------------------

(define table-doc
  (docling-doc->string
   (list (tbl "#/body" 3 4 (list (cell-at 0 0 "Item" #:header #t) (cell-at 0 1 "") (cell-at 0 2 "Amount" #:header #t) (cell-at 0 3 "Note" #:header #t)
                                 (cell-at 1 0 "Dividends payable" #:row-header #t) (cell-at 1 1 "") (cell-at 1 2 "399,506") (cell-at 1 3 "a\nb")
                                 (cell-at 2 0 "Related party" #:row-header #t) (cell-at 2 1 "") (cell-at 2 2 "201,286") (cell-at 2 3 ""))))
   #:body '("#/tables/0")))

(define (table-widths b)
  (define sp (replace-seg-spec (box-of b 'dl-table)))
  (table-column-widths (vector-ref sp 1) (vector-ref sp 2) (vector-ref sp 3) (engine-view-font) (page-wrap-width b W)))

(test-case "a column with no text is only as wide as its padding"
  (define b (laid-out (open-text table-doc)))
  (define ws (table-widths b))
  (check-true (<= (list-ref ws 1) (+ 2 (* 2 6))) (format "the spacer column is ~a px" (list-ref ws 1)))
  (check-true (> (list-ref ws 0) 40) "a column with text keeps its width")
  (kill-buffer! b))

(test-case "only column headers are shaded; row headers are bold; a line break in a cell starts a line"
  (define b (laid-out (open-text table-doc)))
  ;; the grid as the page draws it: a frame of the view, the table's box at its place
  (define sg (box-of b 'dl-table))
  (define v (page-view b W))
  (define img (send v render-frame W 400 1.0))
  (define x0 (+ (send v get-x-inset) (seg-x sg)))
  (define paper (color-token 'surface))
  (define px (make-bytes 4))
  (define (paper-at? x y)
    (send img get-argb-pixels (exact-floor x) (exact-floor y) 1 1 px)
    (and (= (bytes-ref px 1) (send paper red)) (= (bytes-ref px 2) (send paper green)) (= (bytes-ref px 3) (send paper blue))))
  ;; the grid's top edge: the first ink below the row's top, in the first column
  (define y0 (for/first ([y (in-range (exact-floor (text-top b (seg-from sg) W)) 400)] #:unless (paper-at? (+ x0 10) y)) y))
  (define (white-at? x y) (paper-at? (+ x0 x) (+ y0 y)))   ; the paper shows there
  (define ws (table-widths b))
  (define w0 (car ws))
  ;; a point inside the row header "Related party", right of its text: the paper, not the header shade
  (check-true (white-at? (- w0 3) 70) "a row header is not shaded")
  (check-false (white-at? (- w0 3) 4) "a column header is shaded")
  (check-equal? (page-string b (seg-from sg) (seg-to sg)) "Item\t\tAmount\tNote\nDividends payable\t\t399,506\ta b\nRelated party\t\t201,286\t")
  (kill-buffer! b))

;; ---- captions with their table or picture (#513) ------------------------------------------------------

;; The two shapes converters write: a picture whose caption is the item before it (HTML), a table whose
;; caption is its child (PDF).
(define caption-doc
  (docling-doc->string
   (list (txt "#/body" "text" "Opening paragraph")
         (txt "#/body" "caption" "Figure 1: the duck")
         (txt "#/tables/0" "caption" "Table 1: food")
         (txt "#/body" "text" "Closing paragraph")
         (pic "#/body" #:captions '("#/texts/1"))
         (tbl "#/body" 1 1 (list (cell-at 0 0 "Leaves")) #:children '("#/texts/2") #:captions '("#/texts/2")))
   #:body '("#/texts/0" "#/texts/1" "#/pictures/0" "#/tables/0" "#/texts/3")))

(define (page-kinds b)
  (for/list ([i (in-list (infos b))])
    (case (hd-kind i) [(text) (hd-label i)] [else (symbol->string (hd-kind i))])))
(define (body-children d) (map (lambda (c) (jref c "$ref")) (jref (jref (jdoc-value d) "body") "children")))

(test-case "a picture's caption is drawn below it, a table's above it; the file keeps its order"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text caption-doc))
  (check-equal? (page-kinds b) '("text" "picture" "caption" "caption" "table" "text"))
  (check-equal? (lines b) (list "Opening paragraph" "[picture]" "Figure 1: the duck" "Table 1: food" "Leaves" "Closing paragraph"))
  (check-true (unchanged? b))
  (kill-buffer! b))

(test-case "editing a caption drawn away from its place saves only its text"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text caption-doc))
  (for ([cap '("Figure 1" "Table 1")])
    (define at (caar (regexp-match-positions (regexp-quote cap) (page-chars b))))
    (send (pg b) insert "New " at))
  (define d (saved b))
  (check-equal? (jref (docling-item d "#/texts/1") "text") "New Figure 1: the duck")
  (check-equal? (jref (docling-item d "#/texts/2") "text") "New Table 1: food")
  (check-equal? (body-children d) '("#/texts/0" "#/texts/1" "#/pictures/0" "#/tables/0" "#/texts/3") "no item moved")
  (kill-buffer! b))

(test-case "Move Up on a picture takes its caption with it"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text caption-doc))
  (send (pg b) set-position (paragraph-start b 1))       ; the picture's paragraph
  (docling-move! b -1)
  (check-equal? (page-kinds b) '("picture" "caption" "text" "caption" "table" "text"))
  (define d (saved b))
  (check-equal? (body-children d) '("#/texts/1" "#/pictures/0" "#/texts/0" "#/tables/0" "#/texts/3")
                "the caption still stands just before its picture in the file")
  (check-equal? (validate-with-docling-core (list (bytes->string/utf-8 (send b file-bytes)))) '()
                "docling-core loads the moved document (when installed)")
  (send (pg b) undo)
  (check-true (unchanged? b) "one undo")
  (kill-buffer! b))

(test-case "Enter just before a picture's group puts the new paragraph above the whole group"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text caption-doc))
  (send (pg b) set-position (paragraph-end b 0))          ; the end of the opening paragraph
  (run-command 'docling-enter)
  (check-equal? (page-kinds b) '("text" "text" "picture" "caption" "caption" "table" "text"))
  (check-equal? (position-paragraph b (page-caret b)) 1 "the caret is in the new paragraph")
  (check-equal? (cdr (body-children (saved b))) '("#/texts/4" "#/texts/1" "#/pictures/0" "#/tables/0" "#/texts/3")
                "in the file it comes before the caption, which stays just before its picture")
  (kill-buffer! b))

(when samples-dir
  (test-case "samples: Wikipedia's pictures have their captions below, the paper's tables above"
    (setting-set! 'docling-show-labels #f)
    (define (check-sample name kind side)
      (define b (open-sample name))
      (define ks (page-kinds b))
      (define d (docling-document-of b))
      (define is (infos b))
      ;; the captions next to their float in reading order (one far from it stays where it is)
      (define order (map block-ref (docling-blocks d #:furniture? #f #:picture-text? #f)))
      (define (adjacent? f c)
        (define fi (index-of order f)) (define ci (index-of order c))
        (and fi ci (<= (abs (- fi ci)) 1)))
      (for ([i (in-list is)] [k (in-naturals)] #:when (eq? (hd-kind i) kind))
        (define f (block-ref (hd-block i)))
        (define caps (filter (lambda (c) (adjacent? f c)) (map (lambda (c) (jref c "$ref")) (jref (docling-item d f) "captions" '()))))
        (when (pair? caps)
          (define next (list-ref is (+ k side)))
          (check-not-false (member (block-ref (hd-block next)) caps) (format "~a: ~a's caption" name (block-ref (hd-block i))))))
      (check-true (unchanged? b))
      (kill-buffer! b))
    (check-sample "wiki_duck.html.json" 'picture 1)
    (check-sample "2203.01017v2.json" 'table -1)))

;; ---- the look by origin (#515) ------------------------------------------------------------------------

(define (pdf-doc #:origin [origin "application/pdf"])
  (docling-doc->string
   (list (txt "#/body" "text" "On page one" #:prov (list (prov-at 1)))
         (txt "#/body" "text" "On page two" #:prov (list (prov-at 2)))
         (txt "#/body" "text" "Also on page two" #:prov (list (prov-at 2)))
         (pic "#/body" #:prov (list (prov-at 2 10 20 210 120))))           ; a 200 × 100 box
   #:body '("#/texts/0" "#/texts/1" "#/pictures/0" "#/texts/2") #:origin origin #:pages '(1 2)))



(test-case "a PDF's page breaks: the page number at the right; a picture with no image keeps its box's shape"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text (pdf-doc)))
  (check-true (docling-paged? b))
  (check-not-false (member "Page 2" (lines b)))
  (define pic (box-of b 'dl-picture))
  (check-not-false pic "a placeholder box, not the text [picture]")
  (define-values (w h) (picture-box (replace-seg-spec pic) (page-wrap-width b W)))
  (check-= (/ w h) 2.0 0.04 "the box is twice as wide as it is tall")
  (check-true (unchanged? b))
  (kill-buffer! b))

(test-case "clicking a picture's placeholder puts the caret on it and opens its source page"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text (pdf-doc)))
  (define pic (box-of b 'dl-picture))
  (define opened #f)
  (parameterize ([docling-open-source-page (lambda (doc) (set! opened (page-caret doc)))])
    (click! b pic))
  (check-not-false opened "the source page was asked for")
  (check-true (<= (seg-from pic) opened (seg-to pic)) "the request came with the caret on the picture")
  (kill-buffer! b))

(test-case "Go to Page moves to the first paragraph from that page"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text (pdf-doc)))
  (docling-go-to-page! b 2)
  (check-equal? (page-string b (page-caret b) (paragraph-end b (position-paragraph b (page-caret b))))
                "On page two")
  (check-false (docling-go-to-page! b 9) "no paragraph came from page 9")
  (check-equal? (command-asks-for (find-command 'docling-go-to-page)) "a page number")
  (call-with-answers '(1) (lambda () (run-command 'docling-go-to-page)))
  (check-equal? (position-paragraph b (page-caret b)) 0)
  (run-command 'docling-go-to-page 2)      ; a given page is asked nothing
  (define on-page-two (page-caret b))
  (check-equal? (page-string b on-page-two (paragraph-end b (position-paragraph b on-page-two))) "On page two")
  (call-with-answers '(#f) (lambda () (run-command 'docling-go-to-page)))      ; Escape: the caret stays
  (check-equal? (page-caret b) on-page-two)
  (check-exn exn:fail? (lambda () (run-command 'docling-go-to-page 0)) "a page below 1 is refused by the spec")
  (check-exn exn:fail? (lambda () (run-command 'docling-go-to-page "two")) "so is text")
  (kill-buffer! b))

(test-case "flowing documents have no page breaks; a file with no origin but pages is paged"
  (setting-set! 'docling-show-labels #f)
  (define word (open-text (pdf-doc #:origin "application/vnd.openxmlformats-officedocument.wordprocessingml.document")))
  (check-false (docling-paged? word))
  (check-false (member "Page 2" (lines word)))
  (check-false (command-enabled? (find-command 'docling-go-to-page)) "Go to Page is for paged documents")
  (kill-buffer! word)
  (define bare (open-text (pdf-doc #:origin #f)))
  (check-true (docling-paged? bare))
  (kill-buffer! bare))

;; ---- key-value regions and forms (#516) -----------------------------------------------------------------

(define (kv-of b) (box-of b 'dl-kv))
(define (kv-open? b) (vector-ref (replace-seg-spec (kv-of b)) 4))
(define (kv-drawn b) (kv-lines (replace-seg-spec (kv-of b))))

(define small-kv-doc
  (docling-doc->string
   (list (txt "#/body" "text" "Before")
         (kv "#/body" '(("Name" "Ada Lovelace") ("Role" "Analyst" "Writer")) #:loose '("stray")))
   #:body '("#/texts/0" "#/key_value_items/0")))

(test-case "a small key-value region is a key/value list, open, standing for its text"
  (define b (open-text small-kv-doc))
  (check-not-false (kv-of b))
  (check-true (kv-open? b))
  (check-equal? (map car (kv-drawn b)) '("Key-Value Region: 2 keys, 3 values — Hide" "Name" "Ada Lovelace" "Role" "Analyst" "Writer" "Other cells" "stray"))
  (check-true (string-contains? (page-string b) "Name\tAda Lovelace\nRole\tAnalyst\tWriter\nstray"))
  (check-true (unchanged? b))
  (kill-buffer! b))

(test-case "a large one starts closed; a click opens it; Find sees every key either way; nothing can be typed in it"
  (define many (for/list ([k (in-range 30)]) (list (format "Key~a" k) (format "value ~a" k))))
  (define b (open-text (docling-doc->string (list (kv "#/body" many)) #:body '("#/key_value_items/0"))))
  (check-false (kv-open? b))
  (check-equal? (map car (kv-drawn b)) '("Key-Value Region: 30 keys, 30 values — Show"))
  (check-true (string-contains? (page-string b) "Key29\tvalue 29"))
  (click! b (kv-of b))
  (check-true (kv-open? b))
  (check-equal? (length (kv-drawn b)) 61)
  (check-true (string-contains? (page-string b) "Key29\tvalue 29"))
  (define before (page-string b))
  (send (pg b) insert "x" (add1 (seg-from (kv-of b))))
  (check-equal? (page-string b) before "the edit guard refuses typing into it")
  (check-true (unchanged? b))
  (kill-buffer! b))

(test-case "a form is drawn the same way, titled Form"
  (define b (open-text (docling-doc->string (list (kv "#/body" '(("Date" "2026-10-19")) #:label "form" #:kind 'form_items))
                                            #:body '("#/form_items/0"))))
  (check-equal? (car (map car (kv-drawn b))) "Form: 1 key, 1 value — Hide")
  (check-true (unchanged? b))
  (kill-buffer! b))

(when samples-dir
  (test-case "samples: the 10-Q's XBRL facts, closed, with their counts; open, a key and its values"
    (define b (open-sample "grve_10q_htm.xml.json"))
    (check-equal? (car (map car (kv-drawn b))) "Key-Value Region: 379 keys, 1,246 values — Show")
    (click! b (kv-of b))
    (define ls (map car (kv-drawn b)))
    (define at (index-of ls "PreferredStockValue"))
    (check-equal? (take (drop ls at) 5) '("PreferredStockValue" "value: 10" "period: 2025-12-31" "currency: USD" "decimals: 0"))
    (check-true (unchanged? b))
    (kill-buffer! b)))
