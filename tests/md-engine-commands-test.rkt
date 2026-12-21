#lang racket/base
;; Markdown's editing commands on a note in the text engine (G3, docs/TEXT-ENGINE-DESIGN.md §8
;; "Wave G map"): what tests/md-lists-test.rkt, md-tables-test.rkt and md-format-test.rkt check on a
;; earlier editor's tab, checked on a note that opens in the engine. The commands read the note through rackmac/api's structure and seam
;; (md-doc.rkt), so this test drives and reads it only through rackmac/api too: buffer-substring,
;; the selection, the engine document's undo, and keys sent to the engine's view.
;;
;; Left out: the "outside Markdown" cases (a Racket tab is not a note). The pure table-model checks stay in md-tables-test.rkt.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class  racket/file racket/string
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt"
         "../rackmac/editor.rkt" "../rackmac/platform.rkt" "../rackmac/settings.rkt"
         "../rackmac/buffer-api.rkt"
         "../rackmac/ext/markdown/lang-markdown-engine.rkt"
         "../rackmac/ext/markdown/md-lists.rkt" "../rackmac/ext/markdown/md-tables.rkt" "../rackmac/ext/markdown/md-format.rkt"
         "../rackmac/ext/markdown/md-toolbar.rkt" "../rackmac/ext/markdown/outline-structure.rkt"
         racket/list (only-in "../rackmac/toolbar.rkt" toolbar-items-for toolbar-item-command)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/ext/markdown/md-view.rkt" set-markdown-view!))

(define f (open-test-window!))                ; hidden: show is never called
(define dir (make-temporary-file "md-engine-~a" 'directory))
(define (pump [n 3]) (for ([i n]) (pump-for! 0.01)))


;; A note holding `text`, opened from a file as a person opens one: in the engine, unmodified,
;; with nothing to undo.
(define counter 0)
(define (note text)
  (set! counter (add1 counter))
  (define p (build-path dir (format "note-~a.md" counter)))
  (call-with-output-file p (lambda (o) (write-string text o)) #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (unless (eq? (send b get-mode) markdown-mode-name)
    (error 'note "~a opened in ~a, not the engine" p (send b get-mode)))
  b)
(define (doc b) (engine-document-of b))
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (sel! b s [e s]) (set-buffer-selection! s e b))
(define (sel b) (let-values ([(s e) (buffer-selection b)]) (cons s e)))
(define (sel-text b) (let-values ([(s e) (buffer-selection b)]) (buffer-substring s e b)))
(define (undo! b) (send (doc b) undo))
(define (modified? b) (send (doc b) is-modified?))
(define (pos-of b needle) (caar (regexp-match-positions (regexp-quote needle) (text b))))
(define (end-of b) (buffer-length b))
;; Insert Link's caret-in-the-URL behaviour is Markdown Source's (Formatted asks for the address: md-format-test)
(define (source-note text) (define b (note text)) (set-markdown-view! b 'source) b)

;; Keys go to the engine's view, which hands Return, Tab and the shortcuts to the tab's keymaps; the
;; command runs once the key's callback returns (text-engine/document.rkt's route-key), so pump.
(define (kev code #:cmd [cmd #f] #:shift [shift #f] #:alt [alt #f])
  (new fake-key-event% [key-code code] [mod-down cmd] [alt-down alt] [shift-down shift]))
(define (key! b ev) (send (send (doc b) current-view) on-char ev) (pump))

;; ==== lists (md-lists-test.rkt) ===================================================================

(test-case "lists: Enter continues a bulleted item"
  (define b (note "- one\n- two"))
  (sel! b 5)
  (run-command 'markdown-enter)
  (check-equal? (text b) "- one\n- \n- two")
  (check-equal? (sel b) '(8 . 8)))

(test-case "lists: Enter renumbers a continued ordered item, and the ones after it"
  (define b (note "1. one\n2. two"))
  (sel! b 6)
  (run-command 'markdown-enter)
  (check-equal? (text b) "1. one\n2. \n3. two"))

(test-case "lists: Enter carries over an open task marker"
  (define b (note "- [ ] one"))
  (sel! b (end-of b))
  (run-command 'markdown-enter)
  (check-equal? (text b) "- [ ] one\n- [ ] "))

(test-case "lists: Enter on an empty item ends the list"
  (define b (note "- one\n- "))
  (sel! b (end-of b))
  (run-command 'markdown-enter)
  (check-equal? (text b) "- one\n\n" "a blank line keeps what is typed next out of item one"))

(test-case "lists: Enter works inside a block quote"
  (define b (note "> - one"))
  (sel! b (end-of b))
  (run-command 'markdown-enter)
  (check-equal? (text b) "> - one\n> - "))

;; Formatted hides `## ` and `> `: Enter there works as in a word processor (md-lists.rkt's formatted-enter-edits)
(test-case "Formatted: Enter at a heading's text start puts an empty paragraph above; in the middle it splits the heading; at its end a paragraph"
  (define b (note "## Head"))
  (sel! b 3)
  (run-command 'markdown-enter)
  (check-equal? (text b) "\n## Head")
  (check-equal? (sel b) '(4 . 4) "the caret stays at the heading's text")
  (define b2 (note "## Heading"))
  (sel! b2 5)
  (run-command 'markdown-enter)
  (check-equal? (text b2) "## He\n## ading")
  (check-equal? (sel b2) '(9 . 9))
  (define b3 (note "## Head"))
  (sel! b3 (end-of b3))
  (run-command 'markdown-enter)
  (check-equal? (text b3) "## Head\n" "at the end: a plain new line"))

(test-case "Formatted: Enter in a quote continues it; on an empty quote line it ends the quote; one undo step"
  (define b (note "> said"))
  (sel! b (end-of b))
  (run-command 'markdown-enter)
  (check-equal? (text b) "> said\n> ")
  (run-command 'markdown-enter)
  (check-equal? (text b) "> said\n" "Enter again on the empty quote line ends the quote")
  (undo! b)
  (check-equal? (text b) "> said\n> ")
  (define b2 (note "> > deep"))
  (sel! b2 (end-of b2))
  (run-command 'markdown-enter)
  (check-equal? (text b2) "> > deep\n> > "))

(test-case "Source: Enter after a heading or in a quote is the plain Newline"
  (define b (note "> said"))
  (set-markdown-view! b 'source)
  (sel! b (end-of b))
  (run-command 'markdown-enter)
  (check-equal? (text b) "> said\n"))

(test-case "lists: Enter with a selection falls through to plain Newline and Indent"
  (define b (note "- one"))
  (sel! b 2 5)
  (run-command 'markdown-enter)
  (check-equal? (text b) "- \n"))

(test-case "lists: Enter outside a list item falls through to plain Newline and Indent"
  (define b (note "  plain text"))
  (sel! b 2)
  (run-command 'markdown-enter)
  (check-equal? (text b) "  \n  plain text"))

(test-case "lists: Enter is one undo step"
  (define b (note "1. one\n2. two"))
  (sel! b 6)
  (run-command 'markdown-enter)
  (check-true (modified? b) "a real edit marks the note modified (the control for the no-op checks)")
  (undo! b)
  (check-equal? (text b) "1. one\n2. two"))

(test-case "lists: Tab indents a list item; Shift+Tab outdents it"
  (define b (note "- one\n- two"))
  (sel! b 8)
  (run-command 'markdown-indent)
  (check-equal? (text b) "- one\n  - two")
  (check-equal? (sel b) '(10 . 10) "the caret moves with its text")
  (run-command 'markdown-outdent)
  (check-equal? (text b) "- one\n- two"))

(test-case "lists: Tab on a list's first item is a no-op"
  (define b (note "- one"))
  (sel! b 2)
  (run-command 'markdown-indent)
  (check-equal? (text b) "- one")
  (check-false (modified? b)))

(test-case "lists: Tab and Shift+Tab outside a list keep Insert Indent and Outdent Lines"
  (parameterize ([current-platform 'mac])
    (define b (note "plain"))
    (sel! b 0)
    (key! b (kev #\tab))
    (check-equal? (text b) "  plain")
    (define b2 (note "  plain"))
    (sel! b2 2)
    (key! b2 (kev #\tab #:shift #t))
    (check-equal? (text b2) "plain")))

(test-case "lists: Enter and Tab dispatch through the engine Language's keymap"
  (parameterize ([current-platform 'mac])
    (define b (note "- one"))
    (sel! b (end-of b))
    (key! b (kev #\return))
    (check-equal? (text b) "- one\n- ")
    (sel! b (end-of b))
    (key! b (kev #\tab))
    (check-equal? (text b) "- one\n  - " "indents under the previous item")
    (define b2 (note "plain"))
    (sel! b2 0)
    (key! b2 (kev #\tab))
    (check-equal? (text b2) "  plain" "outside a list, Tab still inserts an indent")))

;; ==== tables (md-tables-test.rkt) =================================================================

(define fixture "| Name | Age |\n|---|---:|\n| Bob | 5 |\n| Alexandra | 42 |\n")
(define aligned "| Name      | Age |\n| --------- | --: |\n| Bob       |   5 |\n| Alexandra |  42 |\n")

(test-case "tables: Tab realigns the columns and selects the next cell"
  (define b (note fixture))
  (sel! b 3)
  (run-command 'table-tab)
  (check-equal? (text b) aligned)
  (check-equal? (sel-text b) "Age"))

(test-case "tables: Tab in an aligned table only moves the caret (no edit)"
  (define b (note aligned))
  (sel! b 3)
  (run-command 'table-tab)
  (check-equal? (text b) aligned)
  (check-false (modified? b)))

(test-case "tables: Shift-Tab moves to the previous cell, and stays put at the first"
  (define b (note aligned))
  (sel! b (add1 (pos-of b "Bob")))
  (run-command 'table-shift-tab)
  (check-equal? (sel-text b) "Age")
  (sel! b 3)
  (run-command 'table-shift-tab)
  (check-equal? (sel-text b) "Name")
  (check-equal? (text b) aligned))

(test-case "tables: Tab in the last cell of the last row starts a new row"
  (define b (note aligned))
  (sel! b (- (end-of b) 3))                ; inside "42"
  (run-command 'table-tab)
  (check-equal? (text b) (string-append "| Name      | Age |\n| --------- | --: |\n| Bob       |   5 |"
                                        "\n| Alexandra |  42 |\n|           |     |\n"))
  (check-equal? (sel-text b) ""))

(test-case "tables: Enter adds a row below; on a blank last row it removes it"
  (define b (note aligned))
  (sel! b 3)
  (run-command 'table-enter)
  (check-equal? (text b) (string-append "| Name      | Age |\n| --------- | --: |\n|           |     |"
                                        "\n| Bob       |   5 |\n| Alexandra |  42 |\n"))
  (define b2 (note aligned))
  (sel! b2 (pos-of b2 "Alexandra"))
  (run-command 'table-enter)
  (sel! b2 (- (end-of b2) 2))
  (run-command 'table-enter)
  (check-equal? (text b2) aligned))

(test-case "tables: Insert Row Above / Below, Delete Row"
  (define b (note aligned))
  (sel! b (pos-of b "Bob"))
  (run-command 'table-insert-row-above)
  (check-equal? (text b) (string-append "| Name      | Age |\n| --------- | --: |\n|           |     |"
                                        "\n| Bob       |   5 |\n| Alexandra |  42 |\n"))
  (define b2 (note aligned))
  (sel! b2 (pos-of b2 "Bob"))
  (run-command 'table-insert-row-below)
  (check-equal? (text b2) (string-append "| Name      | Age |\n| --------- | --: |\n| Bob       |   5 |"
                                         "\n|           |     |\n| Alexandra |  42 |\n"))
  (define b3 (note aligned))
  (sel! b3 3)
  (run-command 'table-delete-row)
  (check-false (modified? b3) "no row to delete from the header")
  (sel! b3 (pos-of b3 "Bob"))
  (run-command 'table-delete-row)
  (check-equal? (text b3) "| Name      | Age |\n| --------- | --: |\n| Alexandra |  42 |\n"))

(test-case "tables: Insert Column Left / Right, Delete Column (never the last)"
  (define b (note aligned))
  (sel! b (pos-of b "Name"))
  (run-command 'table-insert-column-left)
  (check-equal? (text b) (string-append "|     | Name      | Age |\n| --- | --------- | --: |"
                                        "\n|     | Bob       |   5 |\n|     | Alexandra |  42 |\n"))
  (define b2 (note aligned))
  (sel! b2 (pos-of b2 "Name"))
  (run-command 'table-insert-column-right)
  (check-equal? (text b2) (string-append "| Name      |     | Age |\n| --------- | --- | --: |"
                                         "\n| Bob       |     |   5 |\n| Alexandra |     |  42 |\n"))
  (define b3 (note aligned))
  (sel! b3 (pos-of b3 "Age"))
  (run-command 'table-delete-column)
  (check-equal? (text b3) "| Name      |\n| --------- |\n| Bob       |\n| Alexandra |\n")
  (define before (text b3))
  (run-command 'table-delete-column)
  (check-equal? (text b3) before "the table's only remaining column stays"))

(test-case "tables: deleting every row leaves the header and delimiter; a one-column table"
  (define b (note aligned))
  (sel! b (pos-of b "Bob"))
  (run-command 'table-delete-row)
  (sel! b (pos-of b "Alexandra"))
  (run-command 'table-delete-row)
  (check-equal? (text b) "| Name | Age |\n| ---- | --: |\n")
  (define b2 (note "| Only |\n|---|\n| a |\n| b |\n"))
  (sel! b2 (pos-of b2 "a"))
  (run-command 'table-tab)
  (check-equal? (text b2) "| Only |\n| ---- |\n| a    |\n| b    |\n")
  (define before (text b2))
  (run-command 'table-delete-column)
  (check-equal? (text b2) before))

(test-case "tables: each structural command, and Tab's realignment, is one undo step"
  (define b (note aligned))
  (sel! b (pos-of b "Bob"))
  (run-command 'table-insert-row-above)
  (undo! b)
  (check-equal? (text b) aligned "Insert Row")
  (sel! b (pos-of b "Age"))
  (run-command 'table-delete-column)
  (undo! b)
  (check-equal? (text b) aligned "Delete Column")
  (define b2 (note fixture))
  (sel! b2 3)
  (run-command 'table-tab)
  (undo! b2)
  (check-equal? (text b2) fixture "Tab"))

(define sort-fixture "| Name | Score |\n|---|---|\n| bob | 2 |\n| Ann | 3 |\n| ann | 1 |\n| Zed | 3 |\n")

(test-case "tables: Sort Table by Column sorts stably, again reverses, from any row; one undo step"
  (define b (note sort-fixture))
  (sel! b (pos-of b "Zed"))
  (run-command 'table-sort-column)
  (check-equal? (text b) "| Name | Score |\n| ---- | ----- |\n| Ann  | 3     |\n| ann  | 1     |\n| bob  | 2     |\n| Zed  | 3     |\n")
  (check-equal? (sel-text b) "Zed" "the caret stays on the sorted column")
  (run-command 'table-sort-column)
  (check-equal? (text b) "| Name | Score |\n| ---- | ----- |\n| Zed  | 3     |\n| bob  | 2     |\n| Ann  | 3     |\n| ann  | 1     |\n")
  (undo! b) (undo! b)
  (check-equal? (text b) sort-fixture))

(test-case "tables: a ragged table degrades gracefully, and every command tolerates it"
  (define ragged "| A | B | C |\n|---|---|---|\n| 1 | 2 | 3 |\n| x |\n")
  (define b (note ragged))
  (sel! b (pos-of b "x"))
  (run-command 'table-tab)
  (check-true (string-contains? (text b) "| x   |     |     |"))
  (for ([cmd '(table-tab table-shift-tab table-enter table-insert-row-above table-insert-row-below
               table-delete-row table-insert-column-left table-insert-column-right
               table-delete-column table-sort-column)])
    (define b (note ragged))
    (sel! b (pos-of b "x"))
    (run-command cmd)))

(test-case "tables: every alignment kind"
  (define b (note "|A|B|C|D|\n|---|:---|:---:|---:|\n|1|2|3|4|\n"))
  (sel! b 1)
  (run-command 'table-tab)
  (check-equal? (text b) "| A   | B   |  C  |   D |\n| --- | :-- | :-: | --: |\n| 1   | 2   |  3  |   4 |\n"))

(test-case "tables: outside a table, Tab/Enter fall through to the list commands; the rest are dimmed"
  (define b (note "- one\n- two"))
  (parameterize ([current-platform 'mac])
    (sel! b 5)
    (key! b (kev #\return))
    (check-equal? (text b) "- one\n- \n- two")
    (sel! b 8)
    (key! b (kev #\tab))                ; in a list item: the list-item region's Tab
    (check-equal? (text b) "- one\n  - \n- two"))
  (define b1 (note "plain"))
  (sel! b1 0)
  (run-command 'table-tab)
  (check-equal? (text b1) "  plain" "table-tab falls through to plain Tab on a plain line")
  (define b2 (note "plain text, no table here"))
  (sel! b2 3)
  (for ([name '(table-insert-row-above table-insert-row-below table-delete-row
                table-insert-column-left table-insert-column-right table-delete-column
                table-sort-column)])
    (check-false (command-enabled? (find-command name)) (format "~a should be disabled" name)))
  (define b3 (note fixture))
  (sel! b3 3)
  (check-true (command-enabled? (find-command 'table-insert-row-above))))

(test-case "tables: a table in a block quote is not edited"
  (define b (note "> | a | b |\n> |---|---|\n> | 1 | 2 |"))
  (sel! b 4)
  (check-false (command-enabled? (find-command 'table-sort-column)))
  (run-command 'table-tab)
  (check-false (string-contains? (text b) "\n|"))
  (check-true (string-prefix? (text b) "> ")))

(test-case "tables: Tab, Shift-Tab and Enter dispatch through the engine Language's keymap"
  (parameterize ([current-platform 'mac])
    (define b (note fixture))
    (sel! b 3)
    (key! b (kev #\tab))
    (check-equal? (text b) aligned)
    (check-equal? (sel-text b) "Age")
    (key! b (kev #\tab #:shift #t))
    (check-equal? (sel-text b) "Name")
    (key! b (kev #\return))
    (check-true (string-contains? (text b) "|           |     |\n| Bob") "Enter added a row below the header")))

;; ==== the Format menu and toolbar (md-format-test.rkt) ============================================

(test-case "format: Bold wraps the selection and leaves it selected; one undo step"
  (define b (note "hello world"))
  (sel! b 6 11)
  (run-command 'toggle-bold)
  (check-equal? (text b) "hello **world**")
  (check-equal? (sel b) '(8 . 13))
  (undo! b)
  (check-equal? (text b) "hello world"))

(test-case "format: Bold at a bare caret takes the word; toggling twice round-trips"
  (define b (note "hello world"))
  (sel! b 8)
  (run-command 'toggle-bold)
  (check-equal? (text b) "hello **world**")
  (define b2 (note "one two three"))
  (sel! b2 4 7)
  (run-command 'toggle-bold)
  (check-equal? (text b2) "one **two** three")
  (run-command 'toggle-bold)
  (check-equal? (text b2) "one two three"))

(test-case "format: Italic nests in bold; Inline Code; Strikethrough"
  (define b (note "one **two** three"))
  (sel! b 6 9)
  (run-command 'toggle-italic)
  (check-equal? (text b) "one ***two*** three")
  (define b2 (note "some code"))
  (sel! b2 5 9)
  (run-command 'toggle-inline-code)
  (check-equal? (text b2) "some `code`")
  (define b3 (note "oops"))
  (sel! b3 0 4)
  (run-command 'toggle-strikethrough)
  (check-equal? (text b3) "~~oops~~"))

(test-case "format: Insert Link wraps the selection, or makes an empty link, the cursor in the URL"
  (define b (source-note "see the docs"))
  (sel! b 8 12)
  (run-command 'insert-link)
  (check-equal? (text b) "see the [docs]()")
  (check-equal? (sel b) '(15 . 15))
  (define b2 (source-note "x"))
  (sel! b2 0)
  (run-command 'insert-link)
  (check-equal? (text b2) "[]()x")
  (check-equal? (sel b2) '(3 . 3)))

(test-case "format: Insert Link on a link selects its URL, its empty URL, an autolink's URL, a reference's label"
  (define b (source-note "see [the docs](https://example.com/a) now"))
  (sel! b 7)
  (run-command 'insert-link)
  (check-equal? (text b) "see [the docs](https://example.com/a) now")
  (check-equal? (sel b) '(15 . 36))
  (run-command 'insert-link)
  (check-equal? (sel b) '(15 . 36))
  (sel! b 5 13)                   ; the link's text selected
  (run-command 'insert-link)
  (check-equal? (sel b) '(15 . 36))
  (define b2 (source-note "a [x]() b"))
  (sel! b2 3)
  (run-command 'insert-link)
  (check-equal? (sel b2) '(6 . 6))
  (define b3 (source-note "go <https://x.org> or [site][ref]\n\n[ref]: https://y.org"))
  (sel! b3 6)
  (run-command 'insert-link)
  (check-equal? (sel b3) '(4 . 17))
  (sel! b3 24)
  (run-command 'insert-link)
  (check-equal? (sel b3) '(29 . 32))
  (define b4 (source-note "[a](/u) b"))
  (sel! b4 8 9)
  (run-command 'insert-link)
  (check-equal? (text b4) "[a](/u) [b]()"))

(test-case "format: the engine Language names link-at, read from the structure"
  (define b (note "see [the docs](https://example.com/a) now"))
  (define link-at (send b local-ref 'link-at #f))
  (check-equal? (link-at b 7) "https://example.com/a")
  (check-false (link-at b 1)))

(test-case "format: Heading 1/2/3 and Body Text"
  (define b (note "Title"))
  (sel! b 0)
  (run-command 'heading-1)
  (check-equal? (text b) "# Title")
  (run-command 'heading-2)
  (check-equal? (text b) "## Title")
  (run-command 'heading-3)
  (check-equal? (text b) "### Title")
  (run-command 'body-text)
  (check-equal? (text b) "Title"))

(test-case "format: Bulleted, Numbered, Checklist and Quote"
  (define b (note "milk\neggs"))
  (sel! b 0 (end-of b))
  (run-command 'toggle-bulleted-list)
  (check-equal? (text b) "- milk\n- eggs")
  (run-command 'toggle-bulleted-list)
  (check-equal? (text b) "milk\neggs")
  (define b2 (note "milk\neggs"))
  (sel! b2 0 (end-of b2))
  (run-command 'toggle-numbered-list)
  (check-equal? (text b2) "1. milk\n2. eggs")
  (define b3 (note "- one"))
  (sel! b3 0)
  (run-command 'toggle-checklist)
  (check-equal? (text b3) "- [ ] one")
  (run-command 'toggle-checklist)
  (check-equal? (text b3) "one")
  (define b4 (note "important"))
  (sel! b4 0)
  (run-command 'toggle-quote)
  (check-equal? (text b4) "> important")
  (run-command 'toggle-quote)
  (check-equal? (text b4) "important"))

(test-case "format: Mark Done toggles the checkbox at the caret, one undo step"
  (define b (note "- [ ] one"))
  (sel! b 7)
  (run-command 'mark-done)
  (check-equal? (text b) "- [x] one")
  (check-equal? (sel b) '(7 . 7))
  (run-command 'mark-done)
  (check-equal? (text b) "- [ ] one")
  (undo! b)
  (check-equal? (text b) "- [x] one"))

(test-case "format: Mark Done on a heading line cycles its keyword"
  (define b (note "# TODO Plan\n"))
  (sel! b 9)
  (run-command 'mark-done)
  (check-equal? (text b) "# DOING Plan\n"))

(test-case "format: Insert Horizontal Rule and Insert Table"
  (define b (note "para one\npara two"))
  (sel! b 3)
  (run-command 'insert-horizontal-rule)
  (check-equal? (text b) "para one\n\n---\n\npara two")
  (check-equal? (sel b) '(14 . 14))
  (undo! b)
  (check-equal? (text b) "para one\npara two")
  (define b2 (note "above\n\nbelow"))
  (sel! b2 6)
  (run-command 'insert-horizontal-rule)
  (check-equal? (text b2) "above\n\n---\n\nbelow")
  (define b4 (note "last line"))
  (sel! b4 9)
  (run-command 'insert-horizontal-rule)
  (check-equal? (text b4) "last line\n\n---\n" "at the end of the document")
  (define b3 (note "intro"))
  (sel! b3 2)
  (run-command 'insert-table)
  (check-equal? (text b3) "intro\n\n| Column 1 | Column 2 |\n| --- | --- |\n|  |  |\n")
  (check-equal? (sel-text b3) "Column 1"))

(test-case "format: the Format menu, the commands and the toolbar's buttons are there for an engine note"
  (note "x")
  (check-not-false (menu-for-title "Format"))
  (for ([name '(toggle-bold toggle-italic toggle-inline-code insert-link heading-1 body-text
                toggle-bulleted-list toggle-numbered-list toggle-checklist toggle-quote mark-done
                insert-table)])
    (check-true (command-enabled? (find-command name)) (format "~a" name)))
  (define buttons (map toolbar-item-command (flatten (toolbar-items-for markdown-mode-name))))
  (for ([name '(toggle-bold toggle-italic insert-link heading-menu toggle-bulleted-list
                toggle-numbered-list toggle-checklist toggle-markdown-view)])
    (check-not-false (memq name buttons) (format "~a" name)))
  (check-true (command-enabled? (find-command 'toggle-markdown-view))
              "the engine has Show Markdown Source too (md-view.rkt's set-markdown-view!)"))

(test-case "format: shortcuts dispatch through the keymaps from the engine's view"
  (let ()   ; Mod is Command on the Mac, Ctrl elsewhere: the keys below are the same on every system
    (define b (note "hello world"))
    (sel! b 6 11)
    (key! b (kev #\b #:cmd #t))
    (check-equal? (text b) "hello **world**" "Cmd+B")
    (sel! b 0)
    ;; Heading 1's key is the Mac's alone (Ctrl+Alt+1 is AltGr+1 on Windows and Linux)
    (when (mac?)
      (key! b (kev #\1 #:cmd #t #:alt #t))
      (check-equal? (text b) "# hello **world**" "Cmd+Option+1"))
    (define b2 (note "x"))
    (sel! b2 0 1)
    (key! b2 (kev #\l #:cmd #t #:shift #t))
    (check-equal? (text b2) "- [ ] x" "Shift+Cmd+L")))

;; ==== headings: Promote / Demote and Move Section (outline-structure.rkt) =========================

(test-case "outline: Demote and Promote Heading run on an engine note, by key too"
  (parameterize ([current-platform 'mac])
    (define b (note "# One\n\ntext\n"))
    (sel! b 2)
    (check-true (command-enabled? (find-command 'demote-heading)))
    (key! b (kev #\] #:cmd #t))
    (check-equal? (text b) "## One\n\ntext\n")
    (run-command 'promote-heading)
    (check-equal? (text b) "# One\n\ntext\n")))

