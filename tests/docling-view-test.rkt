#lang racket/base
;; Docling documents as a Language (rackmac/lang-docling.rkt, rackmac/docling-view.rkt,
;; docs/DOCLING-MODE-DESIGN.md). First, that the view can never destroy the file: opening shows
;; a rendering, while Save, Save As, a backup, switching Language and back, and reloading all
;; keep the JSON byte for byte. Then what the rendering shows: labels, styles, lists, tables,
;; pictures, comments, page lines, furniture; and that a newer schema is read-only. Editing is
;; tested in docling-edit-test.rkt.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/file racket/class racket/list racket/string racket/gui/base racket/runtime-path
         (only-in "../rackmac/buffer.rkt" large-file-threshold)
         "../rackmac/editor.rkt" "../rackmac/annotations.rkt" "../rackmac/definition-site.rkt" "../rackmac/mode.rkt" "../rackmac/modes.rkt" "../rackmac/settings.rkt"
         "../rackmac/recovery.rkt" "../rackmac/lang-docling.rkt" "../rackmac/docling-view.rkt"
         "../rackmac/docling-table.rkt" "../rackmac/docling-picture.rkt" "../rackmac/docling-edit.rkt" (only-in "../rackmac/docling/model.rkt" cell))

(define dir (make-temporary-file "rackmac-docling~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
;; These checks look at the Structure view, with page headers and footers shown: what the page holds
;; and how it is labelled. The Reading view (the default) is docling-reading-test.rkt's.
(setting-set! 'docling-show-labels #t)
(setting-set! 'docling-show-furniture #t)

(define-runtime-path fixtures "data/docling")
;; A fresh copy, so each test opens its own file (open-file! reuses an open document by path).
(define (copy-fixture name)
  (define p (make-temporary-file (string-append "~a-" name) #f dir))
  (delete-file p)
  (copy-file (build-path fixtures name) p)
  p)
(define (open name) (open-file! (copy-fixture name)))
(define (original name) (file->string (build-path fixtures name)))
(define (original-bytes name) (file->bytes (build-path fixtures name)))

(define (style-at b pos)
  (send (send b find-snip pos 'after) get-style))
(define (pos-of b str)
  (define m (regexp-match-positions (regexp-quote str) (send b document-text #:keep-positions? #t)))
  (and m (caar m)))
;; The last occurrence (a phrase can appear plain earlier and formatted later).
(define (last-pos-of b str)
  (define ms (regexp-match-positions* (regexp-quote str) (send b document-text #:keep-positions? #t)))
  (and (pair? ms) (car (car (reverse ms)))))
(define (laid-out! b) (new editor-canvas% [parent (new frame% [label "layout"])] [editor b]))   ; never shown

;; ---- the file is safe ---------------------------------------------------------------------

(test-case "a Docling file opens as a Docling document showing a rendering, not JSON"
  (define b (open "docx_comments.docx.json"))
  (check-eq? (send b get-mode) 'docling-mode)
  (check-true (docling-shown? b))
  (define shown (send b document-text))
  (check-true (string-prefix? shown "Document with Comments\n"))
  (check-false (string-contains? shown "schema_name"))
  (check-false (send b is-modified?)))

(test-case "Save and Save As write the JSON byte for byte"
  (for ([name (list "docx_comments.docx.json" "unit_test_formatting.docx.json" "right_to_left_01.json"
                    "text_document_01.odt.json" "2305.03393v1-pg9.json")])
    (define b (open name))
    (check-equal? (send b file-bytes) (original-bytes name) name)
    (send b save-to! (send b get-path))
    (check-equal? (file->string (send b get-path)) (original name) (string-append "Save: " name))
    (define other (build-path dir (string-append "saved-as-" name)))
    (send b save-to! other)
    (check-equal? (file->string other) (original name) (string-append "Save As: " name))
    (check-eq? (send b get-mode) 'docling-mode)))

(test-case "a backup of a Docling document holds its JSON"
  (define b (open "docx_comments.docx.json"))
  (snapshot-buffer! b)
  (define s (findf (lambda (s) (equal? (snapshot-id s) (buffer-recovery-id b))) (list-snapshots)))
  (check-equal? (snapshot-text s) (original-bytes "docx_comments.docx.json") "the save half's bytes")
  (delete-snapshot! (snapshot-id s)))

(test-case "switching to Plain Text shows the JSON; switching back shows the page; the file is unchanged"
  (define b (open "unit_test_formatting.docx.json"))
  (send b set-mode! 'text-mode)
  (check-equal? (send b document-text) (original "unit_test_formatting.docx.json"))
  (check-false (send b is-locked?) "plain text is editable")
  (check-false (send b is-modified?))
  (send b set-mode! 'docling-mode)
  (check-true (string-prefix? (send b document-text) "italic\n"))
  (send b save-to! (send b get-path))
  (check-equal? (file->string (send b get-path)) (original "unit_test_formatting.docx.json")))

(test-case "reloading a changed file shows the new content, not the old"
  (define p (copy-fixture "docx_comments.docx.json"))
  (define b (open-file! p))
  (define changed (string-replace (original "docx_comments.docx.json") "Document with Comments" "Renamed Title"))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-string changed o)))
  (reload-buffer! b)
  (check-eq? (send b get-mode) 'docling-mode)
  (check-true (string-prefix? (send b document-text) "Renamed Title\n"))
  (check-equal? (send b file-bytes) (string->bytes/utf-8 changed)))

(test-case "a schema newer than the mode reads opens read-only, with a reason: typing changes nothing"
  (define p (make-temporary-file "newer~a.json" #f dir))
  (call-with-output-file p #:exists 'truncate
    (lambda (o) (write-string (string-replace (original "docx_comments.docx.json") "\"1.10.0\"" "\"1.11.0\"") o)))
  (define b (open-file! p))
  (check-eq? (send b get-mode) 'docling-mode)
  (check-true (send b is-locked?))
  (check-regexp-match #rx"read-only" (send b read-only-reason))
  (define before (send b document-text))
  (send b insert "typed" 1)
  (check-equal? (send b document-text) before)
  (check-false (send b is-modified?))
  (define ok (open "docx_comments.docx.json"))
  (check-false (send ok is-locked?) "a current schema can be edited")
  (check-false (send ok read-only-reason)))

(test-case "a .json file that is not a Docling document stays text, unlocked"
  (define p (build-path dir "plain.json"))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-string "{\"a\": 1}" o)))
  (define b (open-file! p))
  (check-not-eq? (send b get-mode) 'docling-mode)
  (send b set-mode! 'docling-mode)
  (check-equal? (send b document-text) "{\"a\": 1}")
  (check-false (send b is-locked?))
  (check-false (docling-shown? b)))

(test-case "the Language is recognized from the file's first key"
  (define head (subbytes (original-bytes "docx_comments.docx.json") 0 200))
  (check-eq? (mode-for-path (build-path dir "x.json") #f head) 'docling-mode "sniffed from the first bytes")
  (check-false (eq? (mode-for-path (build-path dir "x.json") #f #"{\"schema_name\": \"Other\"}") 'docling-mode)))

;; ---- what the page shows ------------------------------------------------------------------

(test-case "comments are not in the page's text: they are in the Comments panel (docling-comments-test.rkt)"
  (define b (open "docx_comments.docx.json"))
  (define lines (string-split (send b document-text) "\n"))
  (check-equal? (second lines) "This is the first paragraph that has a comment attached to it.")
  (check-equal? (third lines) "This second paragraph also has a reviewer annotation.")
  (check-false (for/or ([l lines]) (string-prefix? l "Comment")))
  (check-equal? (length (document-annotations b)) 3))

(test-case "labels name each block; headings use the note heading styles"
  (define b (open "text_document_01.odt.json"))
  (check-equal? (docling-paragraph-label b 0) "title")
  (check-equal? (docling-paragraph-label b 1) "section_header")
  (define title-size (send (style-at b 0) get-size))
  (define body-size (send (style-at b (pos-of b "dummy text of the printing")) get-size))
  (check-true (> title-size body-size) "the title is larger than body text"))

(test-case "runs keep Docling's formatting; struck runs are recorded for painting"
  (define b (open "text_document_01.odt.json"))
  (check-eq? (send (style-at b (last-pos-of b "Lorem Ipsum is not simply random text")) get-weight) 'bold)
  (check-eq? (send (style-at b (last-pos-of b "a Latin professor")) get-style) 'italic)
  (check-true (send (style-at b (last-pos-of b "and going through the cites")) get-underlined))
  (define strike-at (last-pos-of b "The Extremes of Good and Evil"))
  (check-true (for/or ([r (docling-strike-ranges b)]) (= (car r) strike-at)))
  ;; runs "X" "2" " + Y": joined with a space, as Docling's serializers join them
  (check-not-false (pos-of b "X 2  + Y 2  = Z"))
  (define x2 (pos-of b "X 2"))
  (check-true (< (send (style-at b (+ x2 2)) get-size) (send (style-at b x2) get-size)) "a superscript is smaller"))

(test-case "list items are indented by depth and show their stored markers"
  (define b (open "text_document_01.odt.json"))
  (laid-out! b)
  (define text (send b document-text))
  (check-true (string-contains? text "numbered list 1\n"))
  (check-false (string-contains? text "1. numbered list 1") "the marker is decoration, not text")
  (define (glyph-of str)
    (head-glyph (send (paragraph-head b (send b position-paragraph (pos-of b str))) get-info)))
  (check-equal? (glyph-of "numbered list 1") "1. ")
  (check-equal? (glyph-of "bullet list 2.1") "• " "an empty bullet marker shows a bullet")
  (define (x-of str)
    (define x (box 0))
    (send b position-location (send b paragraph-start-position (send b position-paragraph (pos-of b str))) x #f)
    (unbox x))
  (check-true (< (x-of "Title") (x-of "numbered list 1")) "a list is indented")
  (check-true (< (x-of "numbered list 1") (x-of "bullet list 2.1")) "a list in a list is indented further")
  (check-= (- (x-of "bullet list 2.1") (x-of "numbered list 1"))
           (- (x-of "bullet list 2.2.1") (x-of "bullet list 2.1")) 0.5 "by the same step each level"))

(test-case "hiding the labels gives their margin back to the text; the file is unchanged"
  (define b (open "text_document_01.odt.json"))
  (laid-out! b)
  (define (x0) (let ([x (box 0)]) (send b position-location 0 x #f) (unbox x)))
  (define with-labels (x0))
  (setting-set! 'docling-show-labels #f)
  (docling-rerender! b)
  (check-true (< (x0) with-labels))
  (check-equal? (layout-gutter (send b local-ref 'docling-layout)) 0 "no gutter")
  (setting-set! 'docling-show-labels #t)
  (docling-rerender! b)
  (check-equal? (docling-paragraph-label b 0) "title")
  (check-equal? (send b file-bytes) (original-bytes "text_document_01.odt.json")))

(test-case "page headers and footers are dimmed, and can be hidden"
  (define b (open "2305.03393v1-pg9.json"))
  (define header "Optimized Table Tokenization for Table Structure Recognition")
  (check-true (string-prefix? (send b document-text) header))
  (check-equal? (docling-paragraph-label b 0) "page_header")
  (define body-color (send (style-at b (pos-of b "5.1 Hyper")) get-foreground))
  (define header-color (send (style-at b 0) get-foreground))
  (check-false (and (= (send body-color red) (send header-color red))
                    (= (send body-color green) (send header-color green))
                    (= (send body-color blue) (send header-color blue)))
               "furniture is a different, quieter color")
  (setting-set! 'docling-show-furniture #f)
  (docling-rerender! b)
  (check-true (string-contains? (send b document-text) header) "Structure always shows them")
  (setting-set! 'docling-show-labels #f)                  ; Reading
  (docling-rerender! b)
  (check-false (string-contains? (send b document-text) header) "Reading hides them unless asked")
  (setting-set! 'docling-show-furniture #t)
  (docling-rerender! b)
  (check-true (string-contains? (send b document-text) header))
  (setting-set! 'docling-show-labels #t)
  (docling-rerender! b)
  (check-equal? (send b file-bytes) (original-bytes "2305.03393v1-pg9.json")))

(define (table-snip-in b)
  (let loop ([s (send b find-first-snip)])
    (cond [(not s) #f] [(is-a? s table-snip%) s] [else (loop (send s next))])))

(test-case "a table is one grid that stands for its cells' text; its caption is above it"
  (define b (open "2305.03393v1-pg9.json"))
  (define t (table-snip-in b))
  (check-not-false t)
  (define cells (send t get-text 0 (send t get-count)))
  (check-true (string-prefix? cells "# enc-layers\t# dec-layers\tLanguage\tTEDs") "cells, tab-separated, a line per row")
  (check-true (string-contains? (send b document-text) "# enc-layers") "Find and Copy see the table's words")
  (define above (send b paragraph-start-position (sub1 (send b position-paragraph (send b get-snip-position t)))))
  (check-true (string-prefix? (send b document-text (add1 above) (+ above 9)) "Table 1.") "the caption is drawn above its table (§11.3)")
  (check-equal? (docling-paragraph-label b (send b position-paragraph (send b get-snip-position t))) "table"))

(test-case "the grid always fits its line, so wrapping never turns it back into text"
  (define b (open "2305.03393v1-pg9.json"))
  (laid-out! b)
  (for ([width (list 900 600 360)])               ; a narrow window squeezes the eight columns
    (send b set-max-width width)
    (define t (table-snip-in b))
    (check-not-false t (format "still a grid at ~a px" width))
    (define w (box 0))
    (send t get-extent (send b get-dc) 0 0 w #f)
    (check-true (<= (unbox w) (- width (layout-gutter (send b local-ref 'docling-layout)))) (format "fits at ~a px" width))))

(test-case "the grid's text puts each cell in its first row and column"
  (check-equal? (table-plain-text 2 3 (list (cell 0 0 1 2 "spans two" #t #f) (cell 0 2 1 3 "c" #t #f)
                                           (cell 1 0 2 1 "a" #f #f) (cell 1 1 2 2 "b\tx" #f #f)))
                "spans two\t\tc\na\tb x\t"
                "a merged cell leaves its other columns empty; tabs in a cell become spaces")
  (check-equal? (table-plain-text 0 0 '()) " " "never empty: a snip has at least one position"))

(define (picture-snip-in b)
  (let loop ([s (send b find-first-snip)])
    (cond [(not s) #f] [(is-a? s picture-snip%) s] [else (loop (send s next))])))

(test-case "pictures take their size from the document and draw their embedded image"
  (define b (open "unit_test_formatting.docx.json"))
  (define pic (picture-snip-in b))
  (check-not-false pic "the furniture picture is shown")
  (define dc (new bitmap-dc% [bitmap (make-bitmap 100 100)]))
  (define w (box 0)) (define h (box 0))
  (send pic get-extent dc 0 0 w h)
  (check-equal? (list (unbox w) (unbox h)) '(48 48) "the size Docling recorded (image.size), before decoding")
  (send dc set-background "white")
  (send dc clear)
  (send pic draw dc 0 0 0 0 100 100 0 0 'no-caret)
  (define px (make-bytes 4))
  (define drawn? (for*/or ([x (in-range 0 48 4)] [y (in-range 0 48 4)])
                   (send dc get-argb-pixels x y 1 1 px)
                   (not (equal? px (bytes 255 255 255 255)))))
  (check-true drawn? "the PNG is decoded and drawn")
  (define paged (open "code_and_formula.json"))
  (check-not-false (member "Page 2" (string-split (send paged document-text) "\n")) "provenance moves to page 2"))

(test-case "a picture's image comes from a data: URI or a relative path beside the document, nowhere else"
  (check-equal? ((picture-source "data:image/png;base64,iVBORw0KGgo=" #f)) (bytes 137 80 78 71 13 10 26 10) "a data: URI's payload")
  (define img-dir (build-path dir "pics"))
  (make-directory* img-dir)
  (call-with-output-file (build-path img-dir "a.png") #:exists 'truncate (lambda (o) (write-bytes #"png" o)))
  (check-equal? ((picture-source "pics/a.png" dir)) #"png" "Docling's referenced mode: a path next to the JSON")
  (check-false (picture-source "pics/missing.png" dir))
  (check-false (picture-source "../pics/a.png" img-dir) "never out of the document's folder")
  (check-false (picture-source (path->string (build-path img-dir "a.png")) dir) "never an absolute path")
  (check-false (picture-source "https://example.com/a.png" dir) "never the network")
  (check-false (picture-source "pics/a.png" #f) "an untitled document has no folder"))

(test-case "a restored backup is still the JSON when switched to Plain Text, and still unsaved"
  (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s)))
  (define b (open "docx_comments.docx.json"))
  (snapshot-buffer! b)
  (define id (buffer-recovery-id b))
  (kill-buffer! b)                          ; as after a crash
  (parameterize ([recovery-decide! (lambda (snaps) (for/list ([s snaps]) (cons (snapshot-id s) 'restore)))])
    (recover-on-launch!))
  (define r (findf (lambda (x) (and (eq? (send x get-mode) 'docling-mode) (send x is-modified?))) (all-buffers)))
  (check-not-false r)
  (check-true (string-prefix? (send r document-text) "Document with Comments\n") "restored as the page")
  (send r set-mode! 'text-mode)
  (check-equal? (send r document-text) (original "docx_comments.docx.json") "the JSON, not the rendering")
  (check-true (send r is-modified?) "still unsaved")
  (delete-snapshot! id))

(test-case "right after opening, Undo changes nothing: rendering is not an edit to undo"
  (define b (open "docx_comments.docx.json"))
  (define shown (send b document-text))
  (send b undo)
  (check-equal? (send b document-text) shown)
  (check-false (send b is-modified?)))

(test-case "after switching to Plain Text, Undo does not bring the page back"
  (define b (open "docx_comments.docx.json"))
  (send b set-mode! 'text-mode)
  (send b undo)
  (check-equal? (send b document-text) (original "docx_comments.docx.json")))

(test-case "a document too long to color still opens as a page, and still saves its JSON"
  (parameterize ([large-file-threshold 100])     ; every fixture's page is longer than this
    (define b (open "text_document_01.odt.json"))
    (check-true (send b large?))
    (check-false (send b is-locked?))
    (check-equal? (send b file-bytes) (original-bytes "text_document_01.odt.json"))))

(test-case "every fixture opens, renders and saves unchanged"
  (for ([p (directory-list fixtures #:build? #t)] #:when (regexp-match? #rx"[.]json$" (path->string p)))
    (define-values (base name d?) (split-path p))
    (define b (open (path->string name)))
    (check-eq? (send b get-mode) 'docling-mode (path->string name))
    (check-true (> (send b last-position) 0) (path->string name))
    (check-equal? (send b file-bytes) (file->bytes p) (path->string name))))

(test-case "a Language records where define-mode was written, for Show Definition"
  (define site (definition-site 'mode 'docling-mode))
  (check-true (srcloc? site))
  (define (file-of loc) (let ([x (srcloc-source loc)]) (if (path? x) (path->string x) x)))
  (check-regexp-match #rx"lang-docling[.]rkt$" (file-of site))
  (check-true (exact-positive-integer? (srcloc-line site)))
  (check-regexp-match #rx"define-mode docling-mode"
                      (list-ref (file->lines (file-of site)) (sub1 (srcloc-line site)))
                      "the line is the define-mode form")
  (check-regexp-match #rx"modes[.]rkt$" (file-of (definition-site 'mode 'markdown-mode))))
