#lang racket/base
;; Formatting commands for notes (#335, docs/PRODUCT.md, "The toolbar" and "Shortcuts"): each toggles/wraps
;; correctly, including across existing markup, in one undo step, identically in the Formatted
;; and Markdown Source views, only for prose documents (#:when, and the Format menu itself), and
;; dispatches through the real keymaps.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Language, so a Racket tab is one
(require (only-in "../rackmac/mode.rkt" find-mode))
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/class
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt"
         "../rackmac/editor.rkt" "../rackmac/buffer.rkt" "../rackmac/platform.rkt"
         "../rackmac/ext/markdown/md-view.rkt" "../rackmac/ext/markdown/md-view-commands.rkt" "../rackmac/ext/markdown/md-format.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text buffer-length buffer-substring
                  set-buffer-selection! buffer-selection)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))

(define f (open-test-window!))
(define (pump [n 3]) (for ([i n]) (pump-for! 0.01)))

;; A note opens in the engine; the test drives it through rackmac/api, and sends undo, the modified flag and keys
;; to the engine's document and view.
(define (ed b) (engine-document-of b))
(define (note text #:name [name "format.md"])
  (define b (new-buffer! name #:mode 'markdown-mode))
  (insert-text text b)
  (send (ed b) set-modified #f)
  (set-current-buffer! b)
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
;; Insert Link's caret-in-the-URL behaviour is Markdown Source's: Formatted hides the URL and asks for the address
(define (source-note t) (define b (note t)) (set-markdown-view! b 'source) b)
(define (sel! b s [e s]) (set-buffer-selection! s e b))
(define (sel b) (let-values ([(s e) (buffer-selection b)]) (cons s e)))
(define (undo! b) (send (ed b) undo))

;; ---- inline formatting ------------------------------------------------------------------------

(test-case "Bold wraps the selection and leaves it selected; undo is one step"
  (define b (note "hello world"))
  (sel! b 6 11)
  (run-command 'toggle-bold)
  (check-equal? (text b) "hello **world**")
  (check-equal? (sel b) '(8 . 13))
  (undo! b)
  (check-equal? (text b) "hello world" "one undo step"))

(test-case "Bold at a bare caret takes the word under it"
  (define b (note "hello world"))
  (sel! b 8 8)                    ; inside "world"
  (run-command 'toggle-bold)
  (check-equal? (text b) "hello **world**"))

(test-case "Italic adds onto existing bold (nested markup)"
  (define b (note "one **two** three"))
  (sel! b 6 9)                    ; "two", already bold
  (run-command 'toggle-italic)
  (check-equal? (text b) "one ***two*** three" "bold and italic together"))

(test-case "Bold toggles off cleanly on plain text (round trip)"
  (define b (note "one two three"))
  (sel! b 4 7)                    ; "two"
  (run-command 'toggle-bold)
  (check-equal? (text b) "one **two** three")
  (run-command 'toggle-bold)             ; selection is already set to the new "two" by the first call
  (check-equal? (text b) "one two three" "toggling twice restores the original text"))

(test-case "Inline Code and Strikethrough"
  (define b (note "some code"))
  (sel! b 5 9)
  (run-command 'toggle-inline-code)
  (check-equal? (text b) "some `code`")
  (define b2 (note "oops"))
  (sel! b2 0 4)
  (run-command 'toggle-strikethrough)
  (check-equal? (text b2) "~~oops~~"))

;; ---- link ---------------------------------------------------------------------------------

(test-case "Insert Link wraps the selection with the cursor in the URL"
  (define b (source-note "see the docs"))
  (sel! b 8 12)                   ; "docs"
  (run-command 'insert-link)
  (check-equal? (text b) "see the [docs]()")
  (check-equal? (sel b) '(15 . 15) "caret is inside the empty URL"))

(test-case "Insert Link at a bare caret makes an empty link"
  (define b (source-note "x"))
  (sel! b 0 0)
  (run-command 'insert-link)
  (check-equal? (text b) "[]()x")
  (check-equal? (sel b) '(3 . 3)))

(test-case "Insert Link on an existing link selects its URL instead of wrapping again (#335)"
  (define b (source-note "see [the docs](https://example.com/a) now"))
  (sel! b 7 7)                    ; caret in "the docs"
  (run-command 'insert-link)
  (check-equal? (text b) "see [the docs](https://example.com/a) now" "no new brackets")
  (check-equal? (sel b) '(15 . 36) "the URL is selected")
  (run-command 'insert-link)      ; again, with the URL selected: still that link
  (check-equal? (sel b) '(15 . 36))
  (sel! b 5 13)                   ; the link text selected
  (run-command 'insert-link)
  (check-equal? (sel b) '(15 . 36)))

(test-case "Insert Link on a link with an empty URL puts the cursor in it"
  (define b (source-note "a [x]() b"))
  (sel! b 3 3)
  (run-command 'insert-link)
  (check-equal? (text b) "a [x]() b")
  (check-equal? (sel b) '(6 . 6)))

(test-case "Insert Link on an autolink or a reference link selects the URL or the label"
  (define b (source-note "go <https://x.org> or [site][ref]\n\n[ref]: https://y.org"))
  (sel! b 6 6)
  (run-command 'insert-link)
  (check-equal? (sel b) '(4 . 17))
  (sel! b 24 24)
  (run-command 'insert-link)
  (check-equal? (sel b) '(29 . 32)))

(test-case "Insert Link just outside a link still makes a new one"
  (define b (source-note "[a](/u) b"))
  (sel! b 8 9)
  (run-command 'insert-link)
  (check-equal? (text b) "[a](/u) [b]()"))

;; Formatted: the URL is hidden, so Insert Link asks for the address (md-link-prompt); one undo step each
(define (with-answer answer thunk)
  (define asked #f)
  (parameterize ([md-link-prompt (lambda (current) (set! asked current) answer)]) (thunk))
  asked)

(test-case "Formatted: Insert Link asks for the address and makes the selection a link, the caret after it"
  (define b (note "see the docs"))
  (sel! b 8 12)
  (check-equal? (with-answer "https://x.org" (lambda () (run-command 'insert-link))) "" "nothing offered for a new link")
  (check-equal? (text b) "see the [docs](https://x.org)")
  (check-equal? (sel b) '(29 . 29))
  (run-command 'undo)
  (check-equal? (text b) "see the docs" "one undo step")
  (define b2 (note "x"))
  (sel! b2 0 0)
  (with-answer "https://y.org" (lambda () (run-command 'insert-link)))
  (check-equal? (text b2) "[https://y.org](https://y.org)x" "at a bare caret the address is also the text")
  (define b3 (note "keep"))
  (sel! b3 0 4)
  (with-answer #f (lambda () (run-command 'insert-link)))
  (check-equal? (text b3) "keep" "cancelled: nothing")
  (with-answer "  " (lambda () (run-command 'insert-link)))
  (check-equal? (text b3) "keep" "an empty address makes no link"))

(test-case "Formatted: Insert Link on a link offers its address and changes it, or removes the link for an empty one"
  (define b (note "see [the docs](https://example.com/a) now"))
  (sel! b 7 7)
  (check-equal? (with-answer "https://example.com/b" (lambda () (run-command 'insert-link))) "https://example.com/a")
  (check-equal? (text b) "see [the docs](https://example.com/b) now")
  (check-equal? (sel b) '(37 . 37) "after the link")
  (sel! b 7 7)
  (with-answer "" (lambda () (run-command 'insert-link)))
  (check-equal? (text b) "see the docs now" "an empty address removes the link, keeping its text")
  (define b2 (note "go <https://x.org> or [site][ref]\n\n[ref]: https://y.org"))
  (sel! b2 6 6)
  (check-equal? (with-answer "https://z.org" (lambda () (run-command 'insert-link))) "https://x.org" "an autolink's address")
  (check-equal? (text b2) "go [https://x.org](https://z.org) or [site][ref]\n\n[ref]: https://y.org")
  (define b3 (note "a [x]() b"))
  (sel! b3 3 3)
  (with-answer "/u" (lambda () (run-command 'insert-link)))
  (check-equal? (text b3) "a [x](/u) b" "an empty URL filled in"))

;; ---- headings and body text -----------------------------------------------------------------

(test-case "Heading 1/2/3 and Body Text"
  (define b (note "Title"))
  (sel! b 0 0)
  (run-command 'heading-1)
  (check-equal? (text b) "# Title")
  (run-command 'heading-2)
  (check-equal? (text b) "## Title")
  (run-command 'heading-3)
  (check-equal? (text b) "### Title")
  (run-command 'body-text)
  (check-equal? (text b) "Title" "Body Text removes the heading marker"))

;; ---- lists and quote -------------------------------------------------------------------------

(test-case "Bulleted List toggles on and off"
  (define b (note "milk\neggs"))
  (sel! b 0 (string-length (text b)))
  (run-command 'toggle-bulleted-list)
  (check-equal? (text b) "- milk\n- eggs")
  (run-command 'toggle-bulleted-list)
  (check-equal? (text b) "milk\neggs" "toggling again removes the markers"))

(test-case "Numbered List renumbers as it goes"
  (define b (note "milk\neggs"))
  (sel! b 0 (string-length (text b)))
  (run-command 'toggle-numbered-list)
  (check-equal? (text b) "1. milk\n2. eggs"))

(test-case "Checklist adds a task marker to a bulleted item"
  (define b (note "- one"))
  (sel! b 0 0)
  (run-command 'toggle-checklist)
  (check-equal? (text b) "- [ ] one")
  (run-command 'toggle-checklist)
  (check-equal? (text b) "one" "toggling again removes the item entirely, like Bulleted/Numbered"))

(test-case "Quote toggles on and off"
  (define b (note "important"))
  (sel! b 0 0)
  (run-command 'toggle-quote)
  (check-equal? (text b) "> important")
  (run-command 'toggle-quote)
  (check-equal? (text b) "important"))

(test-case "Mark Done toggles the checkbox of the item at the caret"
  (define b (note "- [ ] one"))
  (sel! b 3 3)
  (run-command 'mark-done)
  (check-equal? (text b) "- [x] one")
  (run-command 'mark-done)
  (check-equal? (text b) "- [ ] one"))

;; ---- both views -----------------------------------------------------------------------------

(test-case "formatting commands behave identically in the Markdown Source view"
  (define b (note "hello world"))
  (run-command 'toggle-markdown-view)          ; -> Source
  (check-eq? (markdown-view b) 'source)
  (sel! b 6 11)
  (run-command 'toggle-bold)
  (check-equal? (text b) "hello **world**")
  (check-equal? (sel b) '(8 . 13))
  (sel! b 0 0)
  (run-command 'heading-1)
  (check-equal? (text b) "# hello **world**"))

;; ---- scoping: prose only ----------------------------------------------------------------------

(test-case "formatting commands are no-ops outside prose documents"
  (check-not-false (find-mode 'racket-mode) "racket-mode is registered: its Language is required above")
  (define b (new-buffer! "format.rkt" #:mode 'racket-mode #:text "(+ 1 2)"))
  (set-current-buffer! b)
  (sel! b 0 (buffer-length b))
  (check-false (command-enabled? (find-command 'toggle-bold)))
  (run-command 'toggle-bold)
  (check-equal? (text b) "(+ 1 2)" "the command guards itself and does nothing"))

(test-case "the Format menu appears only for prose documents"
  (check-not-false (find-mode 'racket-mode) "racket-mode is registered: its Language is required above")
  (define md (note "x" #:name "menu.md"))
  (check-not-false (menu-for-title "Format") "shown for Markdown")
  (define rkt (new-buffer! "menu.rkt" #:mode 'racket-mode))
  (set-current-buffer! rkt)
  (check-false (menu-for-title "Format") "hidden for Racket")
  (set-current-buffer! md)
  (check-not-false (menu-for-title "Format") "comes back for Markdown"))

;; ---- key dispatch through the real keymaps ---------------------------------------------------

(define (kev code #:cmd [cmd #f] #:shift [shift #f] #:alt [alt #f])
  (new fake-key-event% [key-code code] [mod-down cmd] [alt-down alt] [shift-down shift]))
;; An engine note takes keys in its view, which runs the command after the key's callback returns.
(define (key! b ev)
  (send (send (engine-document-of b) current-view) on-char ev)
  (pump))

(test-case "default shortcuts dispatch through the real keymaps"
  (let ()   ; Mod is Command on the Mac, Ctrl elsewhere: the keys below are the same on every system
    (define b (note "hello world"))
    (sel! b 6 11)
    (key! b (kev #\b #:cmd #t))
    (check-equal? (text b) "hello **world**" "Cmd+B")
    (sel! b 0 0)
    ;; Heading 1's key is the Mac's alone (Ctrl+Alt+1 is AltGr+1 on Windows and Linux)
    (when (mac?)
      (key! b (kev #\1 #:cmd #t #:alt #t))
      (check-equal? (text b) "# hello **world**" "Cmd+Option+1"))
    (define b2 (note "x"))
    (sel! b2 0 1)
    (key! b2 (kev #\l #:cmd #t #:shift #t))
    (check-equal? (text b2) "- [ ] x" "Shift+Cmd+L")))

;; ---- Insert Horizontal Rule and Insert Table (toolbar-menus audit, 2026-10-11) ------------------

(test-case "Insert Horizontal Rule after a paragraph keeps a blank line above (never a setext heading)"
  (define b (note "para one\npara two"))
  (sel! b 3)
  (run-command 'insert-horizontal-rule)
  (check-equal? (text b) "para one\n\n---\n\npara two")
  (check-equal? (sel b) (cons 14 14) "the caret sits on the blank line after the rule")
  (undo! b)
  (check-equal? (text b) "para one\npara two" "one undo step"))

(test-case "Insert Horizontal Rule on a blank line uses that line and does not double the blanks"
  (define b (note "above\n\nbelow"))
  (sel! b 6)
  (run-command 'insert-horizontal-rule)
  (check-equal? (text b) "above\n\n---\n\nbelow"))

(test-case "Insert Horizontal Rule at the end of the document"
  (define b (note "last line"))
  (sel! b 9)
  (run-command 'insert-horizontal-rule)
  (check-equal? (text b) "last line\n\n---\n"))

(test-case "Insert Table puts a two-column table below the line with the first heading selected"
  (define b (note "intro"))
  (sel! b 2)
  (run-command 'insert-table)
  (check-equal? (text b) "intro\n\n| Column 1 | Column 2 |\n| --- | --- |\n|  |  |\n")
  (check-equal? (let ([s (sel b)]) (buffer-substring (car s) (cdr s) b)) "Column 1"))

(test-case "Insert Horizontal Rule and Insert Table are prose commands (dimmed for code)"
  (check-not-false (find-mode 'racket-mode) "racket-mode is registered: its Language is required above")
  (define b (new-buffer! "code.rkt" #:mode 'racket-mode))
  (set-current-buffer! b)
  (check-false (command-enabled? (find-command 'insert-horizontal-rule)))
  (check-false (command-enabled? (find-command 'insert-table)))
  (note "x")
  (check-true (command-enabled? (find-command 'insert-table))))
