#lang racket/base
;; Enter, Tab and Shift+Tab in Markdown lists (#337, docs/UI-DESIGN.md §2.2 and §2.4): Enter
;; continues a bullet, a renumbering ordered item and a task item; Enter on an empty item ends
;; the list; Tab/Shift+Tab indent and outdent a list item; all three fall through to the plain
;; editor commands outside a list item (and outside Markdown), and work inside a block quote.
;; Driven through the real (hidden) window and the real keymaps.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/class racket/gui/base
         "../rackmac/commands.rkt" "../rackmac/command.rkt" "../rackmac/frame.rkt"
         "../rackmac/editor.rkt" "../rackmac/buffer.rkt" "../rackmac/platform.rkt"
         "../rackmac/md-lists.rkt"
         "../rackmac/md-tables.rkt"   ; markdown-mode's keymap binds table-tab/-enter first, falling through to md-lists
         (only-in "../rackmac/buffer-api.rkt" insert-text buffer-length buffer-substring
                  set-buffer-selection! buffer-selection-start)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))

(define f (make-main-frame))
(define (pump [n 3]) (for ([i n]) (sleep/yield 0.01)))

;; A note opens in the text engine or in text% (Settings' text-engine-markdown), so the test drives
;; it through rackmac/api; keys go to the engine's view when it has one.
(define (note text)
  (define b (new-buffer! "lists.md" #:mode 'markdown-mode))
  (insert-text text b)
  (unless (engine-document-of b) (send b clear-undos))
  (send (or (engine-document-of b) b) set-modified #f)
  (set-current-buffer! b)
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (sel! b s [e s]) (set-buffer-selection! s e b))
;; An engine note takes keys in its view, which runs the command after the key's callback returns.
(define (key! b ev)
  (cond [(engine-document-of b) => (lambda (d) (send (send d current-view) on-char ev) (pump))]
        [else (send b on-char ev)]))

;; ---- Enter --------------------------------------------------------------------------------

(test-case "Enter continues a bulleted item"
  (define b (note "- one\n- two"))
  (sel! b 5)                  ; end of "- one"
  (run-command 'markdown-enter)
  (check-equal? (text b) "- one\n- \n- two")
  (check-equal? (buffer-selection-start b) 8))

(test-case "Enter renumbers a continued ordered item, and the ones after it"
  (define b (note "1. one\n2. two"))
  (sel! b 6)                  ; end of "1. one"
  (run-command 'markdown-enter)
  (check-equal? (text b) "1. one\n2. \n3. two"))

(test-case "Enter carries over an open task marker"
  (define b (note "- [ ] one"))
  (sel! b (buffer-length b))
  (run-command 'markdown-enter)
  (check-equal? (text b) "- [ ] one\n- [ ] "))

(test-case "Enter on an empty item ends the list"
  (define b (note "- one\n- "))
  (sel! b (buffer-length b))
  (run-command 'markdown-enter)
  (check-equal? (text b) "- one\n" "the marker is removed, leaving a plain blank line"))

(test-case "Enter works inside a block quote"
  (define b (note "> - one"))
  (sel! b (buffer-length b))
  (run-command 'markdown-enter)
  (check-equal? (text b) "> - one\n> - "))

(test-case "Enter with a selection falls through to plain Newline and Indent"
  (define b (note "- one"))
  (sel! b 2 5)                ; "one" selected
  (run-command 'markdown-enter)
  (check-equal? (text b) "- \n"))

(test-case "Enter outside a list item falls through to plain Newline and Indent"
  (define b (note "  plain text"))
  (sel! b 2)
  (run-command 'markdown-enter)
  (check-equal? (text b) "  \n  plain text" "keeps the line's indentation, like newline-and-indent"))

;; ---- Tab / Shift+Tab ------------------------------------------------------------------------

(test-case "Tab indents a list item; Shift+Tab outdents it"
  (define b (note "- one\n- two"))
  (sel! b 8)                  ; inside "two"
  (run-command 'markdown-indent)
  (check-equal? (text b) "- one\n  - two")
  (sel! b 10)                 ; still inside "two", now indented
  (run-command 'markdown-outdent)
  (check-equal? (text b) "- one\n- two"))

(test-case "Tab on a list's first item is a no-op (nothing to indent under)"
  (define b (note "- one"))
  (sel! b 2)
  (run-command 'markdown-indent)
  (check-equal? (text b) "- one"))

(test-case "Tab outside a list keeps the normal Insert Indent behavior"
  (define b (note "plain"))
  (sel! b 0)
  (run-command 'markdown-indent)
  (check-equal? (text b) "  plain"))

(test-case "Shift+Tab outside a list keeps the normal Outdent Lines behavior"
  (define b (note "  plain"))
  (sel! b 2 2)
  (run-command 'markdown-outdent)
  (check-equal? (text b) "plain"))

(test-case "Enter and Tab behave the same in the Markdown Source view"
  (define b (note "- one\n- two"))
  (run-command 'toggle-markdown-view)      ; -> Source
  (sel! b 5)
  (run-command 'markdown-enter)
  (check-equal? (text b) "- one\n- \n- two")
  (sel! b 13)                 ; inside "two", now on its own line
  (run-command 'markdown-indent)
  (check-equal? (text b) "- one\n- \n  - two"))

;; ---- scoping: prose only ----------------------------------------------------------------------

(test-case "outside Markdown, all three fall through unchanged"
  (define b (new-buffer! "lists.rkt" #:mode 'racket-mode))
  (send b insert "(+ 1 2)")
  (set-current-buffer! b)
  (sel! b 0)
  (run-command 'markdown-indent)
  (check-equal? (text b) "  (+ 1 2)" "plain Tab behavior"))

;; ---- key dispatch through the real keymaps ---------------------------------------------------

(define (kev code #:shift [shift #f])
  (new key-event% [key-code code] [shift-down shift]))

(test-case "Enter and Tab dispatch through markdown-mode's own keymap, ahead of the global one"
  (parameterize ([current-platform 'mac])
    (define b (note "- one"))
    (sel! b (buffer-length b))
    (key! b (kev #\return))
    (check-equal? (text b) "- one\n- ")
    (sel! b (buffer-length b))
    (key! b (kev #\tab))
    (check-equal? (text b) "- one\n  - " "indents under the previous item")
    (define b2 (note "plain"))
    (sel! b2 0)
    (key! b2 (kev #\tab))
    (check-equal? (text b2) "  plain" "outside a list, Tab still inserts an indent")))
