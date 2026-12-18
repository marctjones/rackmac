#lang racket/base
;; The Formatted view hides Markdown's markup (UI-DESIGN §2.2.1, decided 2026-12-18): what is hidden
;; (md-engine-styles.rkt's hidden-spans), where the caret stops (caret-stops.rkt), and editing as a
;; word processor edits (md-engine-edit.rkt): typing at a styled word's edges, Backspace and Delete
;; next to hidden markup, deleting a selection, undo. Through the engine's view (headless, a fixed
;; size in a hidden frame) and its keys, as a person types.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/list racket/string
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view.rkt"
         "../rackmac/text-engine/view-kinds.rkt" "../rackmac/text-engine/caret-stops.rkt"
         "../rackmac/text-engine/md-engine-styles.rkt"
         (only-in "../rackmac/text-engine/structure.rkt" structure-provider-transaction markdown-structure-provider)
         (prefix-in md: "../rackmac/markdown-lib.rkt")
         "../rackmac-text/main.rkt")

(define hidden-frame (new frame% [label "hide"]))
(define font (engine-view-font))
(define (md-state str)
  (define s0 (make-engine-state str #:kind 'markdown))
  (apply-transaction s0 (structure-provider-transaction s0 markdown-structure-provider)))
(define (md-view str)
  (define d (make-shared-doc (md-state str)))
  (new text-view% [parent hidden-frame] [doc d] [font font] [decorated? #t] [fixed-size (cons 700 500)]))
(define (st v) (shared-doc-state (send v get-doc)))
(define (text v) (text->string (editor-state-text (st v))))
(define (caret v) (send v get-caret))
(define (key! v k #:by [by 'char] #:extend? [extend? #f]) (send v handle-key! k #:by by #:extend? extend?))
(define (type! v str) (for ([c (in-string str)]) (key! v c)))
(define (at! v pos) (send v set-caret! pos))

;; What the Formatted view shows of str: its characters with the hidden ones left out.
(define (shown str)
  (define doc (md:parse-document str #:extensions md:all-extensions))
  (define hid (make-vector (string-length str) #f))
  (for ([v (in-list (hidden-spans doc 0 (string-length str)))])
    (for ([i (in-range (vector-ref v 0) (vector-ref v 1))]) (vector-set! hid i #t)))
  (list->string (for/list ([c (in-string str)] [i (in-naturals)] #:unless (vector-ref hid i)) c)))

;; ---- what is hidden ----------------------------------------------------------------------------------

(test-case "inline markup: emphasis, strong, strike, code, links, autolinks, wiki links, escapes, comments"
  (check-equal? (shown "Some *em*, **strong**, ~~gone~~ and `code`.\n") "Some em, strong, gone and code.\n")
  (check-equal? (shown "A [link](https://x.org \"title\") and [ref][r].\n\n[r]: https://r\n") "A link and ref.\n\n\n")
  (check-equal? (shown "See <https://a.b> now.\n") "See https://a.b now.\n")
  (check-equal? (shown "Go [[Note]] and [[Other|alias]].\n") "Go Note and alias.\n")
  (check-equal? (shown "Not \\*stars\\* here.\n") "Not *stars* here.\n")
  (check-equal? (shown "a<!-- note -->b\n") "ab\n")
  (check-equal? (shown "![alt](p.png)\n") "alt\n")
  (check-equal? (shown "line  \nnext\n") "line\nnext\n"))

(test-case "headings: ATX markers and a closing sequence, a setext underline"
  (check-equal? (shown "## Title ##\n") "Title\n")
  (check-equal? (shown "# **Bold** title\n") "Bold title\n")
  (check-equal? (shown "Title\n=====\n\nBody\n") "Title\n\n\nBody\n"))

(test-case "blocks: quotes, bullets, numbers, tasks, code fences, indents, rules, comments"
  (check-equal? (shown "> quoted\n> more\n") "quoted\nmore\n")
  (check-equal? (shown "- one\n  - two\n") "one\ntwo\n")
  (check-equal? (shown "1. one\n2. two\n") "one\ntwo\n")
  (check-equal? (shown "- [ ] task\n") "[ ]task\n")          ; the box is a checkbox (a replace)
  (check-equal? (shown "```py\ncode\n```\n") "\ncode\n\n")
  (check-equal? (shown "    code\n") "code\n")
  (check-equal? (shown "a\n\n---\n\nb\n") "a\n\n\n\nb\n")
  (check-equal? (shown "<!-- block -->\n\nb\n") "\n\nb\n")
  (check-equal? (shown "> - [x] **done**\n") "[x]done\n"))

(test-case "kept visible: entities, tags, tables, front matter"
  (check-equal? (shown "a &amp; b #tag\n") "a &amp; b #tag\n")
  (check-equal? (shown "| a | b |\n|---|---|\n| 1 | 2 |\n") "| a | b |\n|---|---|\n| 1 | 2 |\n"))

(test-case "skip lines are hidden as skip; prefixes and inline markup are not"
  (define s (md-state "```\ncode\n```\n## H\n**b**\n"))
  (check-true (state-skip-line? s 0))
  (check-false (state-skip-line? s 4))
  (check-false (state-skip-line? s 13))
  (check-true (hidden-style? (hidden-at s 13)))
  (check-false (hidden-style-skip? (hidden-at s 13))))

;; ---- the caret -----------------------------------------------------------------------------------------

(test-case "arrows pass hidden markup in one step: a bold word"
  ;; "x **bold** y": x0 _1 *2 *3 b4 o5 l6 d7 *8 *9 _10 y11
  (define v (md-view "x **bold** y\n"))
  (at! v 1)
  (key! v 'right) (check-equal? (caret v) 2 "after the space: outside the bold, before its **")
  (key! v 'right) (check-equal? (caret v) 5 "after the b: one step")
  (for ([_ 3]) (key! v 'right))
  (check-equal? (caret v) 8 "after the d: inside the closing **")
  (key! v 'right) (check-equal? (caret v) 11 "after the space: one step over ** and the space")
  (key! v 'left) (check-equal? (caret v) 8 "back: after the d")
  (key! v 'left) (check-equal? (caret v) 7)
  (for ([_ 3]) (key! v 'left))
  (check-equal? (caret v) 2 "before the b: outside")
  (key! v 'left) (check-equal? (caret v) 1))

(test-case "Home and End, line starts: after a heading's and a bullet's hidden prefix"
  (define v (md-view "## Title\n- item **b**\n"))
  (at! v 5)
  (key! v 'home) (check-equal? (caret v) 3 "Home: after ## ")
  (key! v 'left) (check-equal? (caret v) 3 "nothing before the line on the first line")
  (key! v 'end) (check-equal? (caret v) 8)
  (key! v 'right) (check-equal? (caret v) 11 "the next line's start: after - ")
  (key! v 'end) (check-equal? (caret v) 19 "End: inside the closing **, typing stays bold")
  (key! v 'home) (check-equal? (caret v) 11)
  (key! v 'left) (check-equal? (caret v) 8 "left from a line's text start: the line before's end"))

(test-case "a code fence is passed over whole, forward and backward"
  (define v (md-view "a\n```\ncode\n```\nb\n"))
  (at! v 1)
  (key! v 'right) (check-equal? (caret v) 6 "over the fence: the code's start")
  (key! v 'end) (check-equal? (caret v) 10)
  (key! v 'right) (check-equal? (caret v) 15 "over the closing fence: b's start")
  (key! v 'left) (check-equal? (caret v) 10 "back over it: the code's end")
  (key! v 'down) (check-equal? (caret v) 15 "down skips the fence row")
  (key! v 'up) (check-true (<= 6 (caret v) 10) "up skips it too"))

(test-case "word moves stop at visible words"
  (define v (md-view "one **two** three\n"))
  (at! v 0)
  (key! v 'right #:by 'word) (check-equal? (caret v) 3)
  (key! v 'right #:by 'word) (check-equal? (caret v) 9 "the end of two, inside its **")
  (key! v 'right #:by 'word) (check-equal? (caret v) 17)
  (key! v 'left #:by 'word) (check-equal? (caret v) 12)
  (key! v 'left #:by 'word) (check-equal? (caret v) 4 "two's start: outside its **"))

(test-case "a click lands on a stop, never inside hidden markup"
  (define v (md-view "## Head\n\nx **bold** y\n"))
  (for* ([y (in-range 5 120 7)] [x (in-range 0 400 5)])
    (define-values (p sg) (send v hit-at x y))
    (define s (st v))
    (define-values (a b) (hidden-cluster s p))
    (check-false (and a (< a p b)) (format "~a,~a -> ~a" x y p))))

(test-case "a caret left inside hidden markup by a change moves out; one put at a cluster's edge stays"
  (define v (md-view "x **bold** y\n"))
  (send v set-selection! 3 3)
  (check-equal? (caret v) 2 "strictly inside the opening ** (not at a line start): before it")
  (at! v 10)
  (check-equal? (caret v) 10 "an edge is a stop: after the closing **"))

;; ---- typing at the edges ------------------------------------------------------------------------------

(test-case "typing at the end of a bold word continues bold; before it, plain"
  (define v (md-view "x **bold** y\n"))
  (at! v 1) (key! v 'right #:by 'word)
  (check-equal? (caret v) 8)
  (type! v "er")
  (check-equal? (text v) "x **bolder** y\n")
  (at! v 1) (key! v 'right)
  (type! v "z")
  (check-equal? (text v) "x z**bolder** y\n" "before the bold word: plain"))

(test-case "a space typed at a styled word's edge goes outside its delimiters"
  (define v (md-view "x **bold**\n"))
  (key! v 'end)
  (check-equal? (caret v) 8)
  (type! v " more")
  (check-equal? (text v) "x **bold** more\n" "after the closing **: plain")
  (define w (md-view "**bold** x\n"))
  (check-equal? (begin (at! w 0) (key! w 'home) (caret w)) 2 "a line's start: after the opening **")
  (type! w " ")
  (check-equal? (text w) " **bold** x\n" "a space before the bold word"))

(test-case "typing ** literally becomes formatting once closed, and what follows is plain"
  (define v (md-view "\n"))
  (type! v "a **b**")
  (check-equal? (text v) "a **b**\n")
  (check-equal? (caret v) 7 "the caret stays after the closing **")
  (type! v " c")
  (check-equal? (text v) "a **b** c\n"))

(test-case "typing at a heading's start types into the heading"
  (define v (md-view "## Title\n"))
  (key! v 'home)
  (type! v "My ")
  (check-equal? (text v) "## My Title\n"))

;; ---- Backspace and Delete -----------------------------------------------------------------------------

(test-case "Backspace deletes visible text, never half a delimiter"
  (define v (md-view "x **bold** y\n"))
  (at! v 11) (key! v #\backspace)
  (check-equal? (text v) "x **bold**y\n" "the space, not the **")
  (key! v #\backspace)
  (check-equal? (text v) "x **bol**y\n" "the d inside the **"))

(test-case "deleting a styled span's last character removes its markup"
  (define v (md-view "x **b** y\n"))
  (at! v 5) (key! v #\backspace)
  (check-equal? (text v) "x  y\n")
  (check-equal? (caret v) 2)
  (define w (md-view "a [l](https://x) b\n"))
  (at! w 2) (key! w 'delete)
  (check-equal? (text w) "a  b\n" "Delete of a link's only character takes the link"))

(test-case "Delete passes hidden markup forward"
  (define v (md-view "x **bold** y\n"))
  (at! v 8) (key! v 'delete)
  (check-equal? (text v) "x **bold**y\n"))

(test-case "Backspace at a line's text start removes the innermost prefix piece"
  (define v (md-view "## Title\n"))
  (key! v 'home) (key! v #\backspace)
  (check-equal? (text v) "Title\n" "the heading becomes body text")
  (define w (md-view "> - [ ] task\n"))
  (key! w 'home)
  (key! w #\backspace) (check-equal? (text w) "> - task\n" "the checkbox first")
  (key! w #\backspace) (check-equal? (text w) "> task\n" "then the bullet")
  (key! w #\backspace) (check-equal? (text w) "task\n" "then the quote"))

(test-case "Backspace joining lines takes the joined line's prefix, never its inline markup"
  (define v (md-view "para\n**bold** x\n"))
  (key! v 'down) (key! v 'home)
  (check-equal? (caret v) 7)
  (key! v #\backspace)
  (check-equal? (text v) "para**bold** x\n"))

(test-case "Delete at a line's end joins the next line without its prefix"
  (define v (md-view "- one\n- two\n"))
  (at! v 5) (key! v 'delete)
  (check-equal? (text v) "- onetwo\n"))

(test-case "a rule goes whole with Backspace; a code fence is never half deleted"
  (define v (md-view "a\n\n---\nb\n"))
  (at! v 7) (key! v #\backspace)
  (check-equal? (text v) "a\n\nb\n")
  (define w (md-view "```\ncode\n```\nb\n"))
  (at! w 13) (key! w #\backspace)
  (check-equal? (text w) "```\ncode\n```\nb\n" "nothing deleted")
  (check-equal? (caret w) 8 "the caret goes to the code's end"))

(test-case "deleting a selection across styled text leaves valid Markdown"
  (define v (md-view "**bold** plain\n"))
  (send v set-selection! 4 11)                ; "ld** pl"
  (key! v #\backspace)
  (check-equal? (text v) "**bo**ain\n")
  (define w (md-view "a **b** c\n"))
  (send w set-selection! 1 8)                 ; " **b** "
  (key! w #\backspace)
  (check-equal? (text w) "ac\n" "a span wholly selected goes with its delimiters")
  (define x (md-view "- one\n- two\n"))
  (send x set-selection! 4 9)                 ; "e\n- t"
  (key! x #\backspace)
  (check-equal? (text x) "- onwo\n" "the second item's bullet goes with the joined break"))

(test-case "typing over a selection replaces only the visible text"
  (define v (md-view "x **bold** y\n"))
  (send v set-selection! 4 8)
  (type! v "B")
  (check-equal? (text v) "x **B** y\n" "typing over a bold word types bold")
  (define w (md-view "x **bold** y\n"))
  (send w set-selection! 2 8)                 ; from the stop before the ** (a drag from the left)
  (type! w "B")
  (check-equal? (text w) "x **B** y\n"))

;; ---- undo -------------------------------------------------------------------------------------------

(test-case "undo restores text and markup together, one step per action"
  (define v (md-view "x **b** y\n"))
  (at! v 5) (key! v #\backspace)
  (check-equal? (text v) "x  y\n")
  (send v undo!)
  (check-equal? (text v) "x **b** y\n")
  (define w (md-view "## Title\n"))
  (key! w 'home) (key! w #\backspace)
  (send w undo!)
  (check-equal? (text w) "## Title\n"))

;; ---- Source shows everything; nothing is planned there -----------------------------------------------

(test-case "in Source nothing is hidden and keys edit the characters"
  (define v (md-view "x **b** y\n"))
  (doc-dispatch! (send v get-doc) (md-view-transaction (st v) 'source))
  (at! v 7) (key! v #\backspace)
  (check-equal? (text v) "x **b* y\n")
  (at! v 3) (key! v 'right)
  (check-equal? (caret v) 4))

;; ---- what an edit leaves for a moment ----------------------------------------------------------------

(test-case "typing a task under a paragraph: the `-` is a setext underline for a moment, and the caret stays"
  (define v (md-view "Notes\n"))
  (at! v 6)
  (type! v "- [ ] Ring")
  (check-equal? (text v) "Notes\n- [ ] Ring")
  (check-equal? (caret v) 16))

(test-case "a task line: the caret never stops before the checkbox, nor between it and its space"
  (define v (md-view "Para\n\n- [ ] task\n"))
  (at! v 6)
  (check-equal? (caret v) 12 "put at the line's start: the task's text")
  (key! v 'left)
  (check-equal? (caret v) 5 "Left from the text: the line before")
  (key! v 'right)
  (check-equal? (caret v) 12 "Right onto the line: the text again")
  (at! v 8)
  (check-equal? (caret v) 12 "put before the box: the text"))

;; ---- HM2: the review's cases (2026-12-18) ------------------------------------------------------------

(test-case "typing over a selection keeps only the span the new text goes into"
  (define (over str from to typed)
    (define v (md-view str)) (send v set-selection! from to) (type! v typed) (text v))
  (check-equal? (over "# T\n\n**a**\n" 0 11 "z") "z" "select all: no emptied ** left")
  (check-equal? (over "x **ab** y" 0 8 "Q") "Q y" "the bold word was wholly selected with text before it")
  (check-equal? (over "**ab** _cd_ e" 3 10 "Q") "**aQ** e" "the text goes into the bold; the emptied _ _ goes")
  (check-equal? (over "x **ab** y" 4 6 "Q") "x **Q** y" "only the bold word selected: typing stays bold")
  (check-equal? (over "x **ab** y" 2 8 "Q") "x **Q** y" "a drag over its delimiters too")
  (define v (md-view "x **ab** y"))
  (send v set-selection! 4 6) (send v insert-string! "")
  (check-equal? (text v) "x  y" "replacing with nothing deletes the span whole")
  (define w (md-view "**ab**\n"))
  (send w set-selection! 2 4) (send w insert-string! "")
  (check-equal? (text w) "\n" "never **** left alone, which would be a rule"))

(test-case "deleting at a span's edge moves its edge spaces outside the delimiters"
  (define v (md-view "x **bold word** y"))
  (at! v 4) (for ([_ 4]) (key! v 'delete))
  (check-equal? (text v) "x  **word** y" "Delete x4: the space goes before the **")
  (check-equal? (caret v) 2 "the caret stays where bold was: before the moved space")
  (type! v "new")
  (check-equal? (text v) "x new **word** y")
  (define w (md-view "x **bold word** y"))
  (send w set-selection! 9 13) (key! w #\backspace)
  (check-equal? (text w) "x **bold**  y" "the word selected and deleted")
  (check-equal? (caret w) 11 "after the moved space")
  (define x (md-view "x **ab cd** y"))
  (at! x 9) (for ([_ 2]) (key! x #\backspace))
  (check-equal? (text x) "x **ab**  y" "Backspace x2")
  (check-equal? (caret x) 9 "after the space")
  (type! x "ef")
  (check-equal? (text x) "x **ab** ef y" "typing after the space")
  (define y (md-view "a ***bold it*** b"))
  (send y set-selection! 5 9) (key! y #\backspace)
  (check-equal? (text y) "a  ***it*** b" "nested spans: the space leaves both")
  (define z (md-view "x **a b** y"))
  (send z set-selection! 4 6) (key! z #\backspace)
  (check-equal? (text z) "x **b** y" "the space after a deleted first word goes with it, as a word processor's"))

(test-case "a selection of hidden markup alone deletes nothing"
  (define v (md-view "x **bold** y"))
  (send v set-selection! 2 4) (key! v #\backspace)
  (check-equal? (text v) "x **bold** y")
  (check-equal? (caret v) 2))

(test-case "Command-Backspace deletes to the line's text start, keeping its prefix"
  (define v (md-view "## Head"))
  (at! v 7) (key! v #\backspace #:by 'line)
  (check-equal? (text v) "## ")
  (check-equal? (caret v) 3)
  (type! v "X")
  (check-equal? (text v) "## X")
  (define w (md-view "- item one"))
  (at! w 10) (key! w #\backspace #:by 'line)
  (check-equal? (text w) "- "))

(test-case "deleting an escaped character takes its hidden backslash"
  (define v (md-view "x \\*y"))
  (at! v 4) (key! v #\backspace)
  (check-equal? (text v) "x y")
  (define w (md-view "x \\*y"))
  (at! w 2) (key! w 'delete)
  (check-equal? (text w) "x y")
  (define u (md-view "x \\*y"))
  (send u set-selection! 2 4) (key! u #\backspace)
  (check-equal? (text u) "x y" "a selection over it too"))

(test-case "Enter at a styled span's start or end leaves the delimiters whole"
  (define v (md-view "x **bold** y"))
  (at! v 4) (key! v #\return)
  (check-equal? (text v) "x \n**bold** y" "at its start: the line breaks before the **")
  (define w (md-view "**bold** y"))
  (at! w 0)
  (check-equal? (caret w) 2 "a line's start: after the opening **")
  (key! w #\return)
  (check-equal? (text w) "\n**bold** y")
  (define u (md-view "x **bold** y"))
  (at! u 8) (key! u #\return)
  (check-equal? (text u) "x **bold**\n y" "at its end: after the closing **"))

(test-case "Shift-arrows extend a selection one visible character at a time across hidden markup"
  (define (heads str start n dir)
    (define v (md-view str)) (at! v start)
    (for/list ([_ n]) (key! v dir #:extend? #t) (send v selected-text)))
  (check-equal? (heads "x **ab** y" 1 5 'right) '(" " " **a" " **ab" " **ab** " " **ab** y"))
  (check-equal? (heads "x **ab** y" 10 5 'left) '("y" "** y" "b** y" "**ab** y" " **ab** y"))
  (check-equal? (heads "# H\n- [ ] t\n```\nc\n```\nz" 0 6 'right)
                '("H" "H\n- [ ] " "H\n- [ ] t" "H\n- [ ] t\n```\n" "H\n- [ ] t\n```\nc" "H\n- [ ] t\n```\nc\n```\n")
                "a line break takes the next prefix and checkbox; a fence goes whole"))

;; Every selection of a few inline lines, deleted or typed over: what shows afterwards is what showed,
;; less the visible characters selected, with the typed text where the first of them was. Markup left
;; invalid (`** word**`, a stray `\`) would show its characters and fail this.
(test-case "every selection: what shows is what showed, less what was selected"
  (define fixtures
    '("x **bold word** y\n" "**ab** _cd_ e\n" "a ***bold it*** b\n" "x \\*y z\n" "p [link text](u) q\n"
      "a ~~gone now~~ b\n" "**a b** _c d_\n"))
  (define (visible-flags str)
    (define doc (md:parse-document str #:extensions md:all-extensions))
    (define hid (make-vector (string-length str) #f))
    (for ([v (in-list (hidden-spans doc 0 (string-length str)))])
      (for ([i (in-range (vector-ref v 0) (vector-ref v 1))]) (vector-set! hid i #t)))
    hid)
  (for* ([str (in-list fixtures)]
         [typed (in-list '("" "Q"))]
         [from (in-range 0 (sub1 (string-length str)))]
         [to (in-range (add1 from) (string-length str))])
    ;; as the view's delete-selection! and insert-string! do, on a shared document without a view
    (define d (make-shared-doc (md-state str)))
    (doc-dispatch! d (make-transaction (shared-doc-state d) #:selection (selection-single from to)))
    (define m (selection-main (editor-state-selection (shared-doc-state d))))
    (define a (min (sel-range-anchor m) (sel-range-head m))) (define b (max (sel-range-anchor m) (sel-range-head m)))
    (unless (= a b)
    (define hid (visible-flags str))
    (define before (for/list ([i (in-range 0 a)] #:unless (vector-ref hid i)) (string-ref str i)))
    (define after (for/list ([i (in-range b (string-length str))] #:unless (vector-ref hid i)) (string-ref str i)))
    (define plan ((view-delete-planner) (shared-doc-state d) (if (string=? typed "") 'range 'insert) a b typed))
    (doc-dispatch! d (make-transaction (shared-doc-state d) #:changes (car plan) #:selection (selection-cursor (cdr plan))))
    (define new (text->string (editor-state-text (shared-doc-state d))))
    (check-equal? (shown new) (string-append (list->string before) typed (list->string after))
                  (format "~s [~a, ~a) ~s -> ~s" str a b typed new)))))
