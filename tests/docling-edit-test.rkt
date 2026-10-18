#lang racket/base
;; Editing a Docling page (rackmac/docling-edit.rkt, docling-view.rkt, docling/sync.rkt,
;; docs/DOCLING-MODE-DESIGN.md §3, §4): typing, deleting and undoing inside a paragraph's text
;; reach the JSON on Save and in a backup, and nothing else in the file moves; the item heads,
;; joins and every other kind of paragraph cannot be typed over; and a saved edit reads back as
;; the page that was edited.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/file racket/class racket/list racket/string racket/gui/base racket/runtime-path
         "../rackmac/editor.rkt" "../rackmac/mode.rkt" "../rackmac/modes.rkt" "../rackmac/settings.rkt"
         "../rackmac/recovery.rkt" "../rackmac/lang-docling.rkt" "../rackmac/docling-view.rkt"
         "../rackmac/docling-edit.rkt" "../rackmac/command.rkt"
         "../rackmac/docling/json.rkt" "../rackmac/docling/model.rkt"
         (only-in "../rackmac/docling/sync.rkt" [tree-problems tree-problems*]))

(define dir (make-temporary-file "rackmac-docling-edit~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define-runtime-path fixtures "data/docling")
(define (copy-fixture name)
  (define p (make-temporary-file (string-append "~a-" name) #f dir))
  (delete-file p)
  (copy-file (build-path fixtures name) p)
  p)
(define (open name) (open-file! (copy-fixture name)))
(define (original-bytes name) (file->bytes (build-path fixtures name)))
(define (saved b) (string->jdoc (bytes->string/utf-8 (send b file-bytes))))
(define (item d ref) (docling-item d ref))
(define (pos-of b str)
  (define m (regexp-match-positions (regexp-quote str) (send b document-text #:keep-positions? #t)))
  (and m (caar m)))
(define (para-of b str) (send b position-paragraph (pos-of b str)))
(define (style-at b pos) (send (send b find-snip pos 'after) get-style))

(define comments "docx_comments.docx.json")
(define first-par "This is the first paragraph that has a comment attached to it.")

;; ---- the page's shape ---------------------------------------------------------------------

(test-case "every paragraph of the page starts with an item head, and joins stand between runs"
  (define b (open "unit_test_formatting.docx.json"))
  (for ([p (in-range (send b last-paragraph))])
    (check-not-false (paragraph-head b p) (format "paragraph ~a" p)))
  (check-false (paragraph-head b (send b last-paragraph)) "the empty last paragraph has none")
  (define inline (para-of b "Normal"))
  (check-equal? (length (paragraph-runs b inline)) 7)
  (check-equal? (send b document-text (send b paragraph-start-position inline) (send b paragraph-end-position inline))
                "Normal italic bold underline and hyperlink on the same line"
                "the head is no text; the joins read as the space between runs"))

(test-case "the caret never rests before an item head"
  (define b (open comments))
  (define p (para-of b first-par))
  (define ps (send b paragraph-start-position p))
  (send b set-position ps)
  (check-equal? (send b get-start-position) (add1 ps) "put after the head")
  (send b set-position (add1 ps))
  (send b move-position 'left)
  (check-equal? (send b get-start-position) (sub1 ps) "moving left leaves for the end of the line above")
  (send b set-position 0)
  (check-equal? (send b get-start-position) 1)
  ;; arriving from further down (a click, Up, Down) is not moving left: it lands after the head
  (send b set-position (send b last-position))
  (send b set-position ps)
  (check-equal? (send b get-start-position) (add1 ps) "a click above goes after the head, not to the line before")
  )

;; ---- typing and deleting ------------------------------------------------------------------

(test-case "typing in a paragraph changes that item's text and orig, and nothing else"
  (define b (open comments))
  (check-false (send b is-modified?))
  (send b insert " really" (+ (pos-of b first-par) 4))
  (check-true (send b is-modified?))
  (check-true (string-contains? (send b document-text) "This really is the first paragraph"))
  (define d (saved b))
  (define t "This really is the first paragraph that has a comment attached to it.")
  (check-equal? (jref (item d "#/texts/1") "text") t)
  (check-equal? (jref (item d "#/texts/1") "orig") t)
  (define before (string->jdoc (bytes->string/utf-8 (original-bytes comments))))
  (for ([ref '("#/texts/0" "#/texts/2" "#/texts/3" "#/texts/4" "#/texts/5")])
    (check-equal? (item d ref) (item before ref) ref))
  (check-equal? (jref (jdoc-value d) "body") (jref (jdoc-value before) "body")))

(test-case "undo restores the file exactly, redo puts the edit back"
  (define b (open comments))
  (define at (+ (pos-of b first-par) 4))
  (send b insert "!!" at)
  (send b delete (pos-of b "Document") (+ (pos-of b "Document") 3))
  (define edited (send b file-bytes))
  (check-not-equal? edited (original-bytes comments))
  (send b undo)
  (send b undo)
  (check-equal? (send b file-bytes) (original-bytes comments))
  (check-true (string-contains? (send b document-text) first-par))
  (send b redo)
  (send b redo)
  (check-equal? (send b file-bytes) edited))

(test-case "an edit saved and opened again reads back as the page that was edited"
  (define b (open comments))
  (send b insert "nicely " (pos-of b "attached"))
  (send b delete (pos-of b "first ") (+ (pos-of b "first ") 6))
  (define shown (send b document-text))
  (send b save-to! (send b get-path))
  (check-false (send b is-modified?))
  (define r (let ([p (build-path dir "reread.json")])
              (copy-file (send b get-path) p #t)
              (open-file! p)))
  (check-equal? (send r document-text) shown)
  (check-equal? (send r file-bytes) (send b file-bytes)))

(test-case "typing takes the look of the run it is in"
  (define b (open "unit_test_formatting.docx.json"))
  (define runs (paragraph-runs b (para-of b "Normal")))       ; Normal italic bold underline ...
  (define (start k) (vector-ref (list-ref runs k) 1))
  ;; from the last edit to the first, so the positions read above stay right
  (send b insert "ZZ" (+ (start 2) 2))
  (check-eq? (send (style-at b (+ (start 2) 3)) get-weight) 'bold "typed inside a bold run is bold")
  (send b insert "AA" (start 1))                             ; at the very start of the italic run
  (check-eq? (send (style-at b (+ (start 1) 1)) get-style) 'italic "at a run's start, the run it begins")
  (send b insert "QQ" (+ (start 0) 1))
  (check-not-eq? (send (style-at b (+ (start 0) 2)) get-weight) 'bold "typed in the plain run is plain")
  (define d (saved b))
  (check-equal? (jref (item d "#/texts/6") "text") "AAitalic" "the run that was typed in")
  (check-equal? (jref (item d "#/texts/5") "text") "NQQormal")
  (check-equal? (jref (item d "#/texts/7") "text") "boZZld"))

;; ---- what cannot be edited ----------------------------------------------------------------

(test-case "heads, joins, line breaks and other kinds of paragraph cannot be typed over"
  (define b (open "unit_test_formatting.docx.json"))
  (define p (para-of b "Normal"))
  (define ps (send b paragraph-start-position p))
  (define pe (send b paragraph-end-position p))
  (define text (send b document-text))
  (send b insert "X" ps)                                     ; before the head
  (send b delete ps (add1 ps))                               ; the head
  (send b delete pe (add1 pe))                               ; the line break
  (send b delete (add1 ps) (+ ps 10))                        ; across a join
  (send b delete (- pe 2) (+ pe 2))                          ; across the line break
  (send b delete (- ps 3) (+ ps 3))                          ; across paragraphs
  (check-equal? (send b document-text) text)
  (check-false (send b is-modified?))
  (check-equal? (send b file-bytes) (original-bytes "unit_test_formatting.docx.json"))
  (define t (open "2305.03393v1-pg9.json"))
  (define tp (send t position-paragraph (send t get-snip-position
                                              (let loop ([s (send t find-first-snip)])
                                                (if (is-a? s (dynamic-require "../rackmac/docling-table.rkt" 'table-snip%)) s (loop (send s next)))))))
  (define tt (send t document-text))
  (send t insert "x" (+ (send t paragraph-start-position tp) 1))
  (send t delete (+ (send t paragraph-start-position tp) 1) (+ (send t paragraph-start-position tp) 2))
  (send t insert "x" 0)
  (check-equal? (send t document-text) tt "tables and page lines are not edited")
  (check-equal? (send t file-bytes) (original-bytes "2305.03393v1-pg9.json")))

(test-case "Enter splits the paragraph (docling-structure-test.rkt has the rest), and a pasted line break becomes a space"
  (define b (open comments))
  (define text (send b document-text))
  (send b set-position (+ (pos-of b first-par) 5))
  (set-current-buffer! b)
  (run-command 'docling-enter)
  (check-not-equal? (send b document-text) text)
  (check-equal? (single-paragraph-text "one\ntwo\r\nthree\n") "one two three"))

(define (press-return b)
  (set-current-buffer! b)
  (send b on-char (new key-event% [key-code #\return])))

(test-case "Return splits the paragraph on a page; in a file that did not parse the command is off, so Return is the usual one"
  (define page (open comments))
  (define text (send page document-text))
  (send page set-position (+ (pos-of page first-par) 5))
  (press-return page)
  (check-not-equal? (send page document-text) text)
  (check-true (command-enabled? (find-command 'docling-enter)))
  (define p (make-temporary-file "broken~a.json" #f dir))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-string "{\"schema_name\": \"DoclingDocument\", " o)))
  (define b (open-file! p))
  (set-current-buffer! b)
  (check-false (command-enabled? (find-command 'docling-enter))
               "a key bound to a command that does not apply is the unbound key (input.rkt), which types"))

(test-case "a Docling file that did not parse is plain text: anything goes"
  (define p (make-temporary-file "broken~a.json" #f dir))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-string "{\"schema_name\": \"DoclingDocument\", " o)))
  (define b (open-file! p))
  (check-eq? (send b get-mode) 'docling-mode)
  (send b insert "}\n" (send b last-position))
  (check-equal? (send b document-text) "{\"schema_name\": \"DoclingDocument\", }\n"))

;; ---- the rest of the Language follows the edits -------------------------------------------

(test-case "a backup holds the edit, and restoring it shows the edited page"
  (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s)))
  (define b (open comments))
  (send b insert "(edited) " (pos-of b first-par))
  (snapshot-buffer! b)
  (define id (buffer-recovery-id b))
  (define bytes (send b file-bytes))
  (kill-buffer! b)
  (parameterize ([recovery-decide! (lambda (snaps) (for/list ([s snaps]) (cons (snapshot-id s) 'restore)))])
    (recover-on-launch!))
  (define r (findf (lambda (x) (and (eq? (send x get-mode) 'docling-mode) (send x is-modified?)
                                    (string-contains? (send x document-text) "(edited) This is the first")))
                   (all-buffers)))
  (check-not-false r)
  (check-true (string-contains? (send r document-text) "(edited) This is the first"))
  (check-equal? (send r file-bytes) bytes)
  (delete-snapshot! id))

(test-case "switching to Plain Text shows the edited JSON, and back shows the edited page"
  (define b (open comments))
  (send b insert "(edited) " (pos-of b first-par))
  (define page (send b document-text))
  (define json (bytes->string/utf-8 (send b file-bytes)))
  (send b set-mode! 'text-mode)
  (check-equal? (send b document-text) json "the JSON holds the edit")
  (check-true (send b is-modified?))
  (send b set-mode! 'docling-mode)
  (check-equal? (send b document-text) page)
  (check-equal? (bytes->string/utf-8 (send b file-bytes)) json))

(test-case "toggling the labels keeps the person's edits"
  (define b (open comments))
  (send b insert "(edited) " (pos-of b first-par))
  (define json (send b file-bytes))
  (setting-set! 'docling-show-labels #f)
  (docling-rerender! b)
  (check-true (string-contains? (send b document-text) "(edited) This is the first"))
  (check-equal? (send b file-bytes) json)
  (setting-set! 'docling-show-labels #t)
  (docling-rerender! b))

(test-case "a heading or list item can be edited; its label and marker stay"
  (define b (open "docx_list_resumed_numbering.docx.json"))
  (define list-par (let loop ([p 0])
                     (define i (paragraph-info b p))
                     (if (and i (equal? (hd-label i) "list_item")) p (loop (add1 p)))))
  (define at (add1 (send b paragraph-start-position list-par)))
  (send b insert "Edited " at)
  (define d (saved b))
  (define bs (docling-blocks d))
  (check-equal? (map block-label (docling-blocks (string->jdoc (bytes->string/utf-8 (original-bytes "docx_list_resumed_numbering.docx.json")))))
                (map block-label bs))
  (check-equal? (for/list ([x bs] #:when (equal? (block-label x) "list_item")) (block-marker x))
                '("1." "2." "" "" "3.")))

;; ---- runs: what dl-format will build on ---------------------------------------------------

(test-case "a join snip inserted into a paragraph splits it into runs: saved as an inline group, undone to the file"
  (define b (open comments))
  (define at (+ (pos-of b first-par) (string-length "This is the first ")))
  (define (bold-run) (run "" #t #f #f #f 'baseline #f #f))
  (send b insert (new docling-join% [run (bold-run)]) at)
  (check-true (string-contains? (send b document-text) "first  paragraph") "the join reads as a space")
  (check-equal? (length (paragraph-runs b (para-of b "This is the first"))) 2)
  (define d (saved b))
  (define g (findf (lambda (x) (equal? (jref x "label") "inline")) (jref (jdoc-value d) "groups")))
  (check-not-false g "an inline group now holds the runs")
  (define blocks (docling-blocks d))
  (define split (findf (lambda (x) (equal? (map run-text (block-runs x)) '("This is the first " "paragraph that has a comment attached to it."))) blocks))
  (check-not-false split)
  (check-equal? (map run-bold (block-runs split)) '(#f #t))
  (check-equal? (length (block-comments split)) 1 "the comment stays")
  ;; typing in the new run, then undoing everything
  (send b insert "so " (add1 at))
  (check-equal? (map run-text (block-runs (findf (lambda (x) (eq? (block-kind x) 'text)
                                                   (member "so paragraph that has a comment attached to it." (map run-text (block-runs x))))
                                                 (docling-blocks (saved b)))))
                '("This is the first " "so paragraph that has a comment attached to it."))
  (send b undo)
  (send b undo)
  (check-equal? (send b file-bytes) (original-bytes comments)))

(test-case "deleting the join of a run saved as a group merges the runs back into one item"
  (define b (open "unit_test_formatting.docx.json"))
  (define parts (paragraph-runs b (para-of b "Normal")))       ; seven runs
  ;; take away every join and the text after the first run: one run, "Normal"
  (define first-end (vector-ref (car parts) 2))
  (define para-end (send b paragraph-end-position (para-of b "Normal")))
  ;; joins cannot be deleted by typing, so the page is rebuilt by hand
  (send b call-with-write-access
        (lambda ()
          (call-rendering (lambda () (send b delete first-end para-end)))))
  (check-equal? (length (paragraph-runs b (para-of b "Normal"))) 1)
  (define d (saved b))
  (define merged (findf (lambda (x) (equal? (map run-text (block-runs x)) '("Normal"))) (docling-blocks d)))
  (check-not-false merged)
  (check-equal? (tree-problems* d) '()))

(test-case "a line break that gets in some other way becomes a space, so no paragraph is left without its head"
  (define b (open comments))
  (define before (length (for/list ([p (in-range (send b last-paragraph))]) p)))
  (send b insert " split\nhere" (+ (pos-of b first-par) 4))
  (check-equal? (send b last-paragraph) before "no new paragraph")
  (check-true (string-contains? (send b document-text) "This split here is the first"))
  (for ([p (in-range (send b last-paragraph))]) (check-not-false (paragraph-head b p)))
  (check-equal? (jref (docling-item (saved b) "#/texts/1") "text")
                "This split here is the first paragraph that has a comment attached to it."))
