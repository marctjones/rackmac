#lang racket/base
;; The Reading view of a Docling document (docs/DOCLING-MODE-DESIGN.md §11): what a person sees, from
;; small built documents (tests/docling-build.rkt) and, when RACKMAC_DOCLING_SAMPLES names the folder
;; of the ten real samples (§11.1), from those. Every check that changes the look also checks that an
;; unedited file still saves byte for byte.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/file racket/class racket/list racket/string racket/gui/base racket/math
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/modes.rkt" "../rackmac/lang-docling.rkt" "../rackmac/command.rkt"
         "../rackmac/docling-view.rkt" "../rackmac/docling-edit.rkt" "../rackmac/docling-table.rkt" "../rackmac/docling-picture.rkt" "../rackmac/docling-kv.rkt"
         "../rackmac/docling/json.rkt" "../rackmac/docling/model.rkt"
         "../rackmac/ui/layout.rkt" "docling-build.rkt" "docling-oracle.rkt")

(define dir (make-temporary-file "rackmac-docling-reading~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define (open-text text) (let ([b (open-file! (write-docling-file dir text))]) (set-current-buffer! b) b))
(define (open-sample name) (let ([b (open-file! (sample-path name))]) (set-current-buffer! b) b))
(define (lines b) (string-split (send b document-text) "\n"))
(define (saved b) (string->jdoc (bytes->string/utf-8 (send b file-bytes))))
(define (unchanged? b) (equal? (send b file-bytes) (file->bytes (send b get-path))))
(define (structure! on?)
  (setting-set! 'docling-show-labels on?)
  (for ([b (in-list (all-buffers))] #:when (docling-shown? b)) (docling-rerender! b)))
;; Each paragraph's head info, in page order.
(define (infos b) (for*/list ([p (in-range (add1 (send b last-paragraph)))] [i (in-value (paragraph-info b p))] #:when i) i))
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
    (check-equal? (length (regexp-match* #rx"Feature" (send b document-text))) 1 "the grid stands for it once")
    (check-equal? (map hd-kind (infos b)) '(text table text))
    (check-true (unchanged? b) "an unedited file saves byte for byte")
    (kill-buffer! b))
  (structure! #f))

(test-case "editing around a table with rich cells leaves the cells' items as they were"
  (define b (open-text rich-doc))
  (define p (send b position-paragraph (caar (regexp-match-positions #rx"After" (send b document-text #:keep-positions? #t)))))
  (send b insert "Text " (add1 (send b paragraph-start-position p)))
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
  (define p (send b position-paragraph (caar (regexp-match-positions #rx"After" (send b document-text #:keep-positions? #t)))))
  (send b insert "Just " (add1 (send b paragraph-start-position p)))
  ;; and a structural edit: Enter splits the first paragraph, which re-orders the body's children
  (send b set-position (+ 1 (send b paragraph-start-position 0) 6))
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
    (check-equal? (length (regexp-match* #rx"Reorganize into the mandatory sequence" (send b document-text))) 1)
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

(define (laid-out b)
  (define f (new frame% [label "reading"] [width 1400] [height 900]))     ; never shown
  (new editor-canvas% [parent f] [editor b])
  (fit! b))
;; What a shown window does when the measure changes: lines wrap at the measure (a hidden frame has no size).
(define (fit! b) (send b set-max-width (send b measure-width)) b)
;; The window x of each paragraph's first character, and the positions where lines start.
(define (geometry b)
  (define lead (send b local-ref 'measure-lead 0))
  (define inset (lead-inset 1400 (send b measure-width) lead))
  (values (for/list ([p (in-range (send b last-paragraph))])
            (define x (box 0.0))
            (send b position-location (add1 (send b paragraph-start-position p)) x #f)
            (+ inset (unbox x)))
          (for/list ([l (in-range (add1 (send b last-line)))]) (send b line-start-position l))))

(test-case "a document opens in Reading: no gutter, no lead"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text plain-doc))
  (check-equal? (layout-gutter (send b local-ref 'docling-layout)) 0)
  (check-equal? (send b local-ref 'measure-lead 0) 0)
  (kill-buffer! b))

(test-case "Show Structure keeps the text where it was: same x, same line breaks"
  (setting-set! 'docling-show-labels #f)
  (define b (laid-out (open-text plain-doc)))
  (define-values (xs-reading breaks-reading) (geometry b))
  (setting-set! 'docling-show-labels #t)
  (docling-set-structure! b #t)
  (fit! b)
  (check-true (> (send b local-ref 'measure-lead 0) 0) "Structure has a gutter")
  (define-values (xs-structure breaks-structure) (geometry b))
  (for ([a (in-list xs-reading)] [s (in-list xs-structure)]) (check-= s a 0.5 "the text's x"))
  (check-equal? breaks-structure breaks-reading "the same line breaks")
  (setting-set! 'docling-show-labels #f)
  (docling-set-structure! b #f)
  (kill-buffer! b))

(test-case "toggling Structure twice after an edit leaves the edit undoable"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text plain-doc))
  (send b insert "Calm: " (add1 (send b paragraph-start-position 2)))
  (check-true (string-contains? (send b document-text) "Calm: To get started"))
  (for ([on? '(#t #f)]) (setting-set! 'docling-show-labels on?) (docling-set-structure! b on?))
  (send b undo)
  (check-false (string-contains? (send b document-text) "Calm:") "⌘Z still undoes the edit")
  (kill-buffer! b))

(test-case "Structure names blocks as the Paragraph menu does, none clipped, at the top of their block"
  (setting-set! 'docling-show-labels #t)
  (define b (laid-out (open-text plain-doc)))
  (define names (for/list ([p (in-range (send b last-paragraph))]) (docling-paragraph-name b p)))
  (check-equal? names '("Title" "Heading 1" "Text" "List Item" "Checkbox" "Table"))
  (define g (layout-gutter (send b local-ref 'docling-layout)))
  (define dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
  (send dc set-font (make-font #:size 10 #:family 'swiss))
  (for ([n (in-list names)])
    (define-values (w h d a) (send dc get-text-extent n))
    (check-true (<= (+ w 12) g) (format "~a fits the gutter" n)))
  (define table-p (sub1 (send b last-paragraph)))
  (define y (box 0.0))
  (send b position-location (send b paragraph-start-position table-p) #f y #f)   ; the bottom of the head, on the grid's baseline
  (check-true (< (docling-label-y b table-p) (- (unbox y) 20)) "the table's name is at its top, not its last line")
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
(define (text-top b p) (let ([y (box 0.0)]) (send b position-location (add1 (send b paragraph-start-position p)) #f y #t) (unbox y)))
(define (para-bottom b p) (let ([y (box 0.0)]) (send b position-location (send b paragraph-end-position p) #f y #f) (unbox y)))
(define (line-height b)
  (define f (send (send (send b get-style-list) find-named-style (send b default-style-name)) get-font))
  (define-values (w h d a) (send (new bitmap-dc% [bitmap (make-bitmap 1 1)]) get-text-extent "Xg" f))
  h)

(test-case "headings have space above them, body paragraphs half a line, a list's items none"
  (setting-set! 'docling-show-labels #f)
  (define b (laid-out (open-text spaced-doc)))
  (define lh (line-height b))
  (define spacing (send b get-line-spacing))
  (define (gap p) (- (text-top b p) (para-bottom b (sub1 p)) spacing))
  (check-= (gap 1) (round (* 0.5 lh)) 1.5 "body after body: half a line")
  (check-= (gap 2) (round (* 1.0 lh)) 1.5 "a Heading 1: a whole line")
  (check-= (gap 3) (round (* 0.25 lh)) 1.5 "body under a heading sits close")
  (check-= (gap 5) 0 1.5 "between the items of one list: none")
  (check-= (text-top b 0) 0 0.5 "nothing above the first paragraph")
  (check-true (unchanged? b) "spacing writes nothing")
  (check-false (string-contains? (send b document-text) "  ") "and adds no text")
  (kill-buffer! b))

(test-case "a wrapped list item's second line starts under its text, not under its marker"
  (setting-set! 'docling-show-labels #f)
  (define b (laid-out (open-text spaced-doc)))
  (define p 4)
  (define start (send b paragraph-start-position p))
  (define first-line (send b position-line (add1 start)))
  (check-true (> (send b position-line (send b paragraph-end-position p)) first-line) "the item wraps")
  (define (x-at pos) (let ([x (box 0.0)]) (send b position-location pos x #f) (unbox x)))
  (check-= (x-at (send b line-start-position (add1 first-line))) (x-at (add1 start)) 0.5)
  (kill-buffer! b))

;; ---- tables (#514) --------------------------------------------------------------------------------

(define table-doc
  (docling-doc->string
   (list (tbl "#/body" 3 4 (list (cell-at 0 0 "Item" #:header #t) (cell-at 0 1 "") (cell-at 0 2 "Amount" #:header #t) (cell-at 0 3 "Note" #:header #t)
                                 (cell-at 1 0 "Dividends payable" #:row-header #t) (cell-at 1 1 "") (cell-at 1 2 "399,506") (cell-at 1 3 "a\nb")
                                 (cell-at 2 0 "Related party" #:row-header #t) (cell-at 2 1 "") (cell-at 2 2 "201,286") (cell-at 2 3 ""))))
   #:body '("#/tables/0")))

(define (table-snip-of b)
  (let loop ([s (send b find-first-snip)]) (cond [(not s) #f] [(is-a? s table-snip%) s] [else (loop (send s next))])))

(test-case "a column with no text is only as wide as its padding"
  (define b (laid-out (open-text table-doc)))
  (define t (table-snip-of b))
  (define ws (send t column-widths (send b get-dc)))
  (check-true (<= (list-ref ws 1) (+ 2 (* 2 6))) (format "the spacer column is ~a px" (list-ref ws 1)))
  (check-true (> (list-ref ws 0) 40) "a column with text keeps its width")
  (kill-buffer! b))

(test-case "only column headers are shaded; row headers are bold; a line break in a cell starts a line"
  (define b (laid-out (open-text table-doc)))
  (define t (table-snip-of b))
  (define dc (new bitmap-dc% [bitmap (make-bitmap 600 200)]))
  (send dc set-background "white") (send dc clear)
  (send t draw dc 0 0 0 0 600 200 0 0 'no-caret)
  (define px (make-bytes 4))
  (define (white-at? x y) (send dc get-argb-pixels (exact-floor x) (exact-floor y) 1 1 px) (equal? (bytes-ref px 1) 255))
  (define ws (send t column-widths (send b get-dc)))
  (define w0 (car ws))
  ;; a point inside the row header "Related party", right of its text: the paper, not the header shade
  (check-true (white-at? (- w0 3) 70) "a row header is not shaded")
  (check-false (white-at? (- w0 3) 4) "a column header is shaded")
  (check-equal? (send t get-text 0 (send t get-count)) "Item\t\tAmount\tNote\nDividends payable\t\t399,506\ta b\nRelated party\t\t201,286\t")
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
    (define at (caar (regexp-match-positions (regexp-quote cap) (send b document-text #:keep-positions? #t))))
    (send b insert "New " at))
  (define d (saved b))
  (check-equal? (jref (docling-item d "#/texts/1") "text") "New Figure 1: the duck")
  (check-equal? (jref (docling-item d "#/texts/2") "text") "New Table 1: food")
  (check-equal? (body-children d) '("#/texts/0" "#/texts/1" "#/pictures/0" "#/tables/0" "#/texts/3") "no item moved")
  (kill-buffer! b))

(test-case "Move Up on a picture takes its caption with it"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text caption-doc))
  (send b set-position (send b paragraph-start-position 1))       ; the picture's paragraph
  (docling-move! b -1)
  (check-equal? (page-kinds b) '("picture" "caption" "text" "caption" "table" "text"))
  (define d (saved b))
  (check-equal? (body-children d) '("#/texts/1" "#/pictures/0" "#/texts/0" "#/tables/0" "#/texts/3")
                "the caption still stands just before its picture in the file")
  (check-equal? (validate-with-docling-core (list (bytes->string/utf-8 (send b file-bytes)))) '()
                "docling-core loads the moved document (when installed)")
  (send b undo)
  (check-true (unchanged? b) "one undo")
  (kill-buffer! b))

(test-case "Enter just before a picture's group puts the new paragraph above the whole group"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text caption-doc))
  (send b set-position (send b paragraph-end-position 0))          ; the end of the opening paragraph
  (run-command 'docling-enter)
  (check-equal? (page-kinds b) '("text" "text" "picture" "caption" "caption" "table" "text"))
  (check-equal? (send b position-paragraph (send b get-start-position)) 1 "the caret is in the new paragraph")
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

(define (picture-snip-of b)
  (let loop ([s (send b find-first-snip)]) (cond [(not s) #f] [(is-a? s picture-snip%) s] [else (loop (send s next))])))

(test-case "a PDF's page breaks: the page number at the right; a picture with no image keeps its box's shape"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text (pdf-doc)))
  (check-true (docling-paged? b))
  (check-not-false (member "Page 2" (lines b)))
  (define pic (picture-snip-of b))
  (check-not-false pic "a placeholder snip, not the text [picture]")
  (define size (send pic drawn-size))
  (check-= (/ (car size) (cdr size)) 2.0 0.04 "the box is twice as wide as it is tall")
  (check-true (unchanged? b))
  (kill-buffer! b))

(test-case "clicking a picture's placeholder puts the caret on it and opens its source page"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text (pdf-doc)))
  (define pic (picture-snip-of b))
  (define opened #f)
  (parameterize ([docling-open-source-page (lambda (doc) (set! opened (send doc get-start-position)))])
    (send pic on-event (send b get-dc) 0 0 0 0 (new mouse-event% [event-type 'left-down])))
  (check-equal? opened (send b get-snip-position pic) "the request came with the caret on the picture")
  (kill-buffer! b))

(test-case "Go to Page moves to the first paragraph from that page"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text (pdf-doc)))
  (docling-go-to-page! b 2)
  (check-equal? (send b get-text (send b get-start-position) (send b paragraph-end-position (send b position-paragraph (send b get-start-position))))
                "On page two")
  (check-false (docling-go-to-page! b 9) "no paragraph came from page 9")
  (parameterize ([docling-page-prompt (lambda () "1")]) (run-command 'docling-go-to-page))
  (check-equal? (send b position-paragraph (send b get-start-position)) 0)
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

(define (kv-snip-of b)
  (let loop ([s (send b find-first-snip)]) (cond [(not s) #f] [(is-a? s kv-snip%) s] [else (loop (send s next))])))

(define small-kv-doc
  (docling-doc->string
   (list (txt "#/body" "text" "Before")
         (kv "#/body" '(("Name" "Ada Lovelace") ("Role" "Analyst" "Writer")) #:loose '("stray")))
   #:body '("#/texts/0" "#/key_value_items/0")))

(test-case "a small key-value region is a key/value list, open, standing for its text"
  (define b (open-text small-kv-doc))
  (define k (kv-snip-of b))
  (check-not-false k)
  (check-true (send k open?*))
  (check-equal? (map car (send k drawn-lines)) '("Key-Value Region: 2 keys, 3 values — Hide" "Name" "Ada Lovelace" "Role" "Analyst" "Writer" "Other cells" "stray"))
  (check-true (string-contains? (send b document-text) "Name\tAda Lovelace\nRole\tAnalyst\tWriter\nstray"))
  (check-true (unchanged? b))
  (kill-buffer! b))

(test-case "a large one starts closed; a click opens it; Find sees every key either way; nothing can be typed in it"
  (define many (for/list ([k (in-range 30)]) (list (format "Key~a" k) (format "value ~a" k))))
  (define b (open-text (docling-doc->string (list (kv "#/body" many)) #:body '("#/key_value_items/0"))))
  (define k (kv-snip-of b))
  (check-false (send k open?*))
  (check-equal? (map car (send k drawn-lines)) '("Key-Value Region: 30 keys, 30 values — Show"))
  (check-true (string-contains? (send b document-text) "Key29\tvalue 29"))
  (send k on-event (send b get-dc) 0 0 0 0 (new mouse-event% [event-type 'left-down]))
  (check-true (send k open?*))
  (check-equal? (length (send k drawn-lines)) 61)
  (check-true (string-contains? (send b document-text) "Key29\tvalue 29"))
  (define before (send b get-text))
  (send b insert "x" (add1 (send b get-snip-position k)))
  (check-equal? (send b get-text) before "the edit guard refuses typing into it")
  (check-true (unchanged? b))
  (kill-buffer! b))

(test-case "a form is drawn the same way, titled Form"
  (define b (open-text (docling-doc->string (list (kv "#/body" '(("Date" "2026-10-19")) #:label "form" #:kind 'form_items))
                                            #:body '("#/form_items/0"))))
  (check-equal? (car (map car (send (kv-snip-of b) drawn-lines))) "Form: 1 key, 1 value — Hide")
  (check-true (unchanged? b))
  (kill-buffer! b))

(when samples-dir
  (test-case "samples: the 10-Q's XBRL facts, closed, with their counts; open, a key and its values"
    (define b (open-sample "grve_10q_htm.xml.json"))
    (define k (kv-snip-of b))
    (check-equal? (car (map car (send k drawn-lines))) "Key-Value Region: 379 keys, 1,246 values — Show")
    (send k toggle!)
    (define ls (map car (send k drawn-lines)))
    (define at (index-of ls "PreferredStockValue"))
    (check-equal? (take (drop ls at) 5) '("PreferredStockValue" "value: 10" "period: 2025-12-31" "currency: USD" "decimals: 0"))
    (check-true (unchanged? b))
    (kill-buffer! b)))
