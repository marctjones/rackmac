#lang racket/base
;; The Formatted view hides Markdown's markup (docs/PRODUCT.md, "Two views of a Markdown document", decided 2026-12-18): what is hidden
;; (md-engine-styles.rkt's hidden-spans), where the caret stops (caret-stops.rkt), and editing as a
;; word processor edits (md-engine-edit.rkt): typing at a styled word's edges, Backspace and Delete
;; next to hidden markup, deleting a selection, undo. Through the engine's view (headless, a fixed
;; size in a hidden frame) and its keys, as a person types.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class  racket/list racket/string
         (only-in "../rackmac/text-engine/edit-planners.rkt" edit-planners)
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view-core.rkt" "../rackmac/text-engine/view-rally.rkt"
         "../rackmac/text-engine/view-kinds.rkt" "../rackmac/text-engine/caret-stops.rkt"
         "../rackmac/ext/markdown/md-engine-styles.rkt"
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")   ; Markdown's engine parts (document.rkt loads none)
         (only-in "../rackmac/text-engine/structure.rkt" structure-provider-transaction)
         (only-in "../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         (prefix-in md: "../rackmac-markdown/main.rkt")
         "../rally/rally-text/main.rkt")

(define hidden-frame #f)
(define font (engine-view-font))
(define (md-state str)
  (define s0 (make-engine-state str #:kind 'markdown))
  (apply-transaction s0 (structure-provider-transaction s0 markdown-structure-provider)))
(define (md-view str)
  (define d (make-shared-doc (md-state str)))
  (new text-view-rally% [parent hidden-frame] [doc d] [font font] [decorated? #t] [fixed-size (cons 700 500)]))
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

;; For each position of str, #f when hidden, 'blank for a space or line break, else the inline kinds
;; around it (and 'code in a code block), sorted.
(define (char-kinds str)
  (define doc (md:parse-document str #:extensions md:all-extensions))
  (define v (make-vector (string-length str) '()))
  (for ([sp (in-list (hidden-spans doc 0 (string-length str)))])
    (for ([i (in-range (vector-ref sp 0) (vector-ref sp 1))])
      (unless (char=? (string-ref str i) #\newline) (vector-set! v i #f))))
  (define (mark! a b k) (for ([i (in-range a (min b (string-length str)))] #:when (vector-ref v i)) (vector-set! v i (cons k (vector-ref v i)))))
  (define (wi x)
    (define k (cond [(md:emph? x) 'emph] [(md:strong? x) 'strong] [(md:strike? x) 'strike] [(md:link? x) 'link]
                    [(md:code-span? x) 'code] [else #f]))
    (when k (mark! (md:inline-start x) (md:inline-end x) k))
    (for-each wi (cond [(md:emph? x) (md:emph-children x)] [(md:strong? x) (md:strong-children x)]
                       [(md:strike? x) (md:strike-children x)] [(md:link? x) (md:link-children x)] [else '()])))
  (define (wb b)
    (cond [(or (md:paragraph? b) (md:heading? b)) (for-each wi (md:block-inlines b))]
          [(md:code-block? b) (mark! (md:block-start b) (md:block-end b) 'code)]
          [(md:document? b) (for-each wb (md:document-children b))]
          [(md:block-quote? b) (for-each wb (md:block-quote-children b))]
          [(md:list-block? b) (for-each wb (md:list-block-children b))]
          [(md:list-item? b) (for-each wb (md:list-item-children b))]))
  (wb doc)
  ;; a space shows no formatting (one moved out of a span's delimiters is unchanged to the eye)
  (for/vector ([k (in-vector v)] [c (in-string str)]) (and k (if (char-whitespace? c) 'blank (sort k symbol<?)))))

;; Every selection of a few inline lines, deleted or typed over: what shows afterwards is what showed,
;; less the visible characters selected, with the typed text where the first of them was. Markup left
;; invalid (`** word**`, a stray `\`) would show its characters and fail this.
(test-case "every selection: what shows is what showed, less what was selected"
  (define fixtures
    '("x **bold word** y\n" "**ab** _cd_ e\n" "a ***bold it*** b\n" "x \\*y z\n" "p [link text](u) q\n"
      "a ~~gone now~~ b\n" "**a b** _c d_\n"
      ;; the review's (HM2-review.md)
      "x **a** **b** y\n" "*a* _b_ *c*\n" "~~a~~ ~~b~~\n" "2*3 _c_ d\n" "Revenue - 2026\n" "x 1. y\n"
      "see [l](u) next\n" "## T ##\nnext\n" "line  \nnext\n"))
  (define (visible-flags str)
    (define doc (md:parse-document str #:extensions md:all-extensions))
    (define hid (make-vector (string-length str) #f))
    (for ([v (in-list (hidden-spans doc 0 (string-length str)))])
      (for ([i (in-range (vector-ref v 0) (vector-ref v 1))]) (vector-set! hid i #t)))
    hid)
  (for* ([str (in-list fixtures)]
         ;; a heading's text drops its edge spaces, and spaces before a line break are part of it
         ;; (Markdown's rules): no " Q " there
         [typed (in-list (cond [(regexp-match? #rx"\n." str) '("" "Q")]
                               [else '("" "Q" " Q " "Q\n\nR" " Q\n\nR ")]))]
         [from (in-range 0 (sub1 (string-length str)))]
         [to (in-range (add1 from) (string-length str))])
    ;; as the view's delete-selection! and insert-string! do, on a shared document without a view
    (define d (make-shared-doc (md-state str)))
    (doc-dispatch! d (make-transaction (shared-doc-state d) #:selection (selection-single from to)))
    (define m (selection-main (editor-state-selection (shared-doc-state d))))
    (define a (min (sel-range-anchor m) (sel-range-head m))) (define b (max (sel-range-anchor m) (sel-range-head m)))
    (define hid (visible-flags str))
    ;; a range of hidden markup alone (no drag or Shift-arrow makes one) is a program's: left to the view
    (when (for/or ([i (in-range a b)]) (not (vector-ref hid i)))
    (define before (for/list ([i (in-range 0 a)] #:unless (vector-ref hid i)) (string-ref str i)))
    (define after (for/list ([i (in-range b (string-length str))] #:unless (vector-ref hid i)) (string-ref str i)))
    (define plan ((car (edit-planners 'markdown)) (shared-doc-state d) (if (string=? typed "") 'range 'insert) a b typed))
    (doc-dispatch! d (make-transaction (shared-doc-state d) #:changes (car plan) #:selection (selection-cursor (cdr plan))))
    (define new (text->string (editor-state-text (shared-doc-state d))))
    (check-equal? (shown new) (string-append (list->string before) typed (list->string after))
                  (format "~s [~a, ~a) ~s -> ~s" str a b typed new))
    ;; and each character not selected keeps its formatting
    (define old-k (char-kinds str)) (define new-k (char-kinds new))
    (define new-vis (for/list ([i (in-range (string-length new))] #:when (vector-ref new-k i)) i))
    (define old-before (for/list ([i (in-range 0 a)] #:unless (vector-ref hid i)) i))
    (define old-after (for/list ([i (in-range b (string-length str))] #:unless (vector-ref hid i)) i))
    (when (= (length new-vis) (+ (length old-before) (string-length typed) (length old-after)))
      (check-equal? (map (lambda (i) (vector-ref new-k i))
                         (append (take new-vis (length old-before)) (take-right new-vis (length old-after))))
                    (map (lambda (i) (vector-ref old-k i)) (append old-before old-after))
                    (format "formatting: ~s [~a, ~a) ~s -> ~s" str a b typed new))))))


;; ---- Copy and Paste: outside text stays text, own copies are balanced Markdown ----------------------

;; A clipboard for the test: (values run! clip bump!), run! calls a thunk with the view's clipboard on
;; it; bump! is another app copying (the owner token changes, as the pasteboard's change count does).
(define (with-clipboard thunk)
  (define clip (box "")) (define owner (box 0))
  (parameterize ([view-clipboard-writer (lambda (s time) (set-box! clip s) (set-box! owner (add1 (unbox owner))))]
                 [view-clipboard-reader (lambda () (unbox clip))]
                 [view-clipboard-owner (lambda () (unbox owner))])
    (thunk clip (lambda (s) (set-box! clip s) (set-box! owner (add1 (unbox owner)))))))
;; The kinds of node in str's parse, other than a document, paragraphs, text and soft breaks.
(define (formatting str)
  (define doc (md:parse-document str #:extensions md:all-extensions))
  (define acc '())
  (define (note! x) (define k (vector-ref (struct->vector x) 0))
    (unless (memq k '(struct:document struct:paragraph struct:text struct:soft-break)) (set! acc (cons k acc))))
  (define (wi x) (note! x)
    (for-each wi (cond [(md:emph? x) (md:emph-children x)] [(md:strong? x) (md:strong-children x)]
                       [(md:strike? x) (md:strike-children x)] [(md:link? x) (md:link-children x)] [else '()])))
  (define (wb b) (note! b)
    (cond [(or (md:paragraph? b) (md:heading? b)) (for-each wi (md:block-inlines b))]
          [(md:document? b) (for-each wb (md:document-children b))]
          [(md:block-quote? b) (for-each wb (md:block-quote-children b))]
          [(md:list-block? b) (for-each wb (md:list-block-children b))]
          [(md:list-item? b) (for-each wb (md:list-item-children b))]))
  (wb doc)
  (reverse acc))

(test-case "text pasted from another app shows exactly as pasted, never as formatting"
  (define corpus
    '("**bold** _it_ `code` ~~gone~~" "a\n---" "a\n===" "1) one" "1. one\n2. two" "- [ ] x" "+ plus\n* star"
      "# head" "> quote" "[r]: https://r" "[[a]] [l](u) ![i](p.png)" "#tag here" "<b>x</b> <!-- c -->"
      "| a | b |\n|---|---|\n| 1 | 2 |" "a\\*b \\ c\\" "line\\\nnext" "&amp; &#35;" "```\ncode\n```" "~~~\nx\n~~~"
      "---\ntitle: x\n---" "x <https://a.b> y"))
  (for* ([str (in-list corpus)]
         [where (in-list '(start middle))])
    (with-clipboard
     (lambda (clip other-app!)
       (define v (md-view (if (eq? where 'start) "\n" "x y\n")))
       (at! v (if (eq? where 'start) 0 2))
       (other-app! str)
       (send v paste!)
       (define expected (if (eq? where 'start) (string-append str "\n") (string-append "x " str "y\n")))
       (check-equal? (shown (text v)) expected (format "~s at the ~a: ~s" str where (text v)))
       (check-equal? (formatting (text v)) '() (format "~s at the ~a: ~s" str where (text v)))))))

(test-case "a pasted indent of four columns stays an indent, not a code block"
  (with-clipboard
   (lambda (clip other-app!)
     (define v (md-view "\n"))
     (other-app! "a\n\n    indented\n\tand tabbed")
     (send v paste!)
     (check-equal? (formatting (text v)) '())
     (check-equal? (shown (text v)) "a\n\n\u00A0\u00A0\u00A0\u00A0indented\n\u00A0\u00A0\u00A0\u00A0and tabbed\n"))))

(test-case "pasting into code puts the characters themselves"
  (with-clipboard
   (lambda (clip other-app!)
     (define v (md-view "```\ncode\n```\n"))
     (at! v 8)
     (other-app! "a*b_c")
     (send v paste!)
     (check-equal? (text v) "```\ncodea*b_c\n```\n")
     (define e (md-view "```\n"))
     (at! e 4)
     (other-app! "a_b")
     (send e paste!)
     (check-equal? (text e) "```\na_b" "at the end of a fence never closed: still code")
     (define i (md-view "x\n\n    code"))
     (at! i 11)
     (other-app! "_")
     (send i paste!)
     (check-equal? (text i) "x\n\n    code_" "at the end of an indented block at the text's end")
     (define c (md-view "```\na\n```\n"))
     (at! c 10)
     (other-app! "_")
     (send c paste!)
     (check-equal? (text c) "```\na\n```\n\\_" "after a closed fence's last line: text")
     (define w (md-view "x `code` y\n"))
     (at! w 5)
     (other-app! "*")
     (send w paste!)
     (check-equal? (text w) "x `co*de` y\n"))))

(test-case "Rackmac's own copy pastes as Markdown until anything else is copied, even the same text"
  (with-clipboard
   (lambda (clip other-app!)
     (define v (md-view "Some **bold** here.\n\n"))
     (send v set-selection! 7 11) (send v copy!)
     (check-equal? (unbox clip) "bold")
     (at! v 21) (send v paste!)
     (check-equal? (text v) "Some **bold** here.\n\n**bold**" "own copy: the formatting comes along")
     (other-app! "bold")
     (at! v 0) (send v paste!)
     (check-equal? (text v) "boldSome **bold** here.\n\n**bold**" "the same words copied elsewhere later: plain"))))

(test-case "a Source copy from a Markdown note is Rackmac's own Markdown"
  (with-clipboard
   (lambda (clip other-app!)
     (define v (md-view "x **b** y\n"))
     (doc-dispatch! (send v get-doc) (md-view-transaction (st v) 'source))
     (send v set-selection! 2 7) (send v copy!)
     (check-equal? (unbox clip) "**b**")
     (define w (md-view "z\n"))
     (at! w 1) (send w paste!)
     (check-equal? (text w) "z**b**\n"))))

(test-case "own Markdown pasted into a span of its kind merges with it"
  (with-clipboard
   (lambda (clip other-app!)
     (define v (md-view "**abcd** x **xy**\n"))
     (send v set-selection! 3 5) (send v copy!)          ; "bc", copied as **bc**
     (at! v 14) (send v paste!)                          ; between x and y
     (check-equal? (text v) "**abcd** x **xbcy**\n")
     (define w (md-view "*it* and **bold**\n"))
     (send w set-selection! 1 3) (send w copy!)          ; "it", copied as *it*
     (at! w 12) (send w paste!)                          ; inside the bold: italic in bold is kept
     (check-equal? (text w) "*it* and **b*it*old**\n"))))

(test-case "a copy into or out of a code block is a balanced code block"
  (define src "a\n```py\none\ntwo\n```\nb\n")
  ;; a0 \n1 ```py2-7 \n7 one8-11 \n11 two12-15 \n15 ```16-19 \n19 b20
  (define (copied from to)
    (with-clipboard
     (lambda (clip other-app!)
       (define v (md-view src))
       (send v set-selection! from to) (send v copy!)
       (define w (md-view "\n"))
       (send w paste!)
       (text w))))
  (check-equal? (copied 0 10) "a\n```py\non\n```\n" "into the code: the fence is closed")
  (check-equal? (copied 13 21) "```py\nwo\n```\nb\n" "out of the code: the fence is opened")
  (check-equal? (copied 8 15) "```py\none\ntwo\n```\n" "lines of code: a code block")
  (check-equal? (copied 9 11) "ne\n" "a piece of one line: text"))

;; ---- the review of 2026-12-18 (HM2-review.md): edits that left the note showing wrongly --------------

(define (deleted str from to) (define v (md-view str)) (send v set-selection! from to) (key! v #\backspace) (text v))

(test-case "two spans of a kind left touching become one, not literal delimiters"
  (check-equal? (deleted "x **a** **b** y\n" 7 8) "x **ab** y\n")
  (check-equal? (deleted "*a* *b*\n" 3 4) "*ab*\n")
  (check-equal? (deleted "_a_ _b_\n" 3 4) "_ab_\n")
  (check-equal? (deleted "~~a~~ ~~b~~\n" 5 6) "~~ab~~\n")
  (check-equal? (deleted "***a*** ***b***\n" 7 8) "***ab***\n" "nested: both levels join")
  (check-equal? (deleted "x **a** and **b** y\n" 7 12) "x **ab** y\n" "the text between deleted"))

(test-case "a selection holding part of a code block keeps its fences"
  ;; a0 \n1 ```2-4 \n5 c6 o7 d8 e9 \n10 ```11-13 \n14 b15 ' '16 m17
  (define src "a\n```\ncode\n```\nb more\n\nnext\n")
  (check-equal? (deleted src 1 8) "a\n```\nde\n```\nb more\n\nnext\n" "from before the block into it")
  (check-equal? (deleted src 8 17) "a\n```\nco\n```\nmore\n\nnext\n" "from inside the block past it")
  (check-equal? (deleted src 0 21) "\n\nnext\n" "the whole block selected: it goes"))

(test-case "Rackmac's own block copy pasted mid-line starts its blocks on their own lines"
  (with-clipboard
   (lambda (clip other-app!)
     ;; ```0-2 \n3 code4-7 \n8 more9-12 \n13 ```14-16 \n17 \n18 para19-22
     (define v (md-view "```\ncode\nmore\n```\n\npara\n"))
     (send v set-selection! 4 10) (send v copy!)          ; "code\nm", copied as a code block
     (at! v 21) (send v paste!)                           ; pa|ra
     (check-equal? (text v) "```\ncode\nmore\n```\n\npa\n```\ncode\nm\n```\nra\n")
     (define w (md-view "# Head\nmore\n\nxx\n"))
     (send w set-selection! 2 9) (send w copy!)           ; "Head\nmo", copied with its `# `
     (at! w 15) (send w paste!)                           ; after "xx": the first line joins it
     (check-equal? (text w) "# Head\nmore\n\nxxHead\nmo\n"))))

(test-case "Option-Delete and Option-Backspace go by the words that show"
  (define v (md-view "see [link](http://u) next\n"))
  (at! v 9) (key! v #\rubout #:by 'word)
  (check-equal? (text v) "see [link](http://u)\n")
  (define w (md-view "x ![pic](p.png)\n"))
  (at! w 15) (key! w #\backspace #:by 'word)
  (check-equal? (text w) "x \n"))

(test-case "pasted text: a line break or an edge space goes outside the span"
  (with-clipboard
   (lambda (clip other-app!)
     (define (pasted str from to what)
       (define v (md-view str)) (send v set-selection! from to) (other-app! what) (send v paste!) (text v))
     (check-equal? (pasted "x **bold** y\n" 4 8 "hello world\n") "x **hello world**\n y\n")
     (check-equal? (pasted "x **bold** y\n" 8 8 "word ") "x **boldword**  y\n")
     (check-equal? (pasted "x **bold** y\n" 4 4 " new") "x  **newbold** y\n")
     (check-equal? (pasted "p [link text](u) q\n" 3 12 "a\n\nb") "p a\n\nb q\n" "a paragraph break: not in the link")
     (check-equal? (pasted "x **bold** y\n" 5 7 "Q\n\nR") "x **bQ**\n\n**Rd** y\n" "split at the paragraph break"))))

(test-case "a pasted URL is pasted as it is, so it stays a link"
  (with-clipboard
   (lambda (clip other-app!)
     (define v (md-view "x y\n"))
     (at! v 2) (other-app! "see https://x.y/a_b#sec and www.x.y/c_d now") (send v paste!)
     (check-equal? (text v) "x see https://x.y/a_b#sec and www.x.y/c_d nowy\n")
     (check-equal? (formatting (text v)) '(struct:link struct:link)))))

(test-case "deleting a line's first word never turns the line into a block"
  (check-equal? (shown (deleted "Revenue - 2026\n" 0 8)) "- 2026\n")
  (check-equal? (formatting (deleted "Revenue - 2026\n" 0 8)) '())
  (check-equal? (formatting (deleted "x 1. y\n" 0 2)) '())
  (check-equal? (formatting (deleted "x # y\n" 0 2)) '())
  (check-equal? (formatting (deleted "- a - b\n" 2 4)) '(struct:list-block struct:list-item) "in a bullet: still one bullet")
  (check-equal? (deleted "x\tcode\n" 0 1) "\u00A0\u00A0\u00A0\u00A0code\n" "a tab at the start: not a code block")
  (check-equal? (formatting (deleted "**a**\tb\n" 2 3)) '())
  (define v (md-view "x - y\n"))
  (at! v 1) (key! v #\backspace)
  (check-equal? (formatting (text v)) '() "Backspace too"))

(test-case "`_` turned to `*` never pairs with a literal `*`"
  (define new (deleted "2*3 _c_ d\n" 3 4))
  (check-equal? (shown new) "2*3c d\n")
  (check-equal? (formatting new) '(struct:emph)))

(test-case "joining lines drops a heading's closing ##, a hard break's spaces"
  (check-equal? (shown (deleted "## T ##\nnext\n" 7 8)) "Tnext\n")
  (check-equal? (shown (deleted "line  \nnext\n" 6 7)) "linenext\n"))

(test-case "text pasted after a line's leading spaces is escaped as at the line's start"
  (with-clipboard
   (lambda (clip other-app!)
     (define v (md-view "  y\n"))
     (at! v 2) (other-app! "- x ") (send v paste!)
     (check-equal? (formatting (text v)) '()))))

;; ---- the review's fixes, checked again (HM2's second pass) -------------------------------------------

(test-case "own copy pasted mid-line keeps a `- ` or `>` it did not carry as a prefix"
  (with-clipboard
   (lambda (clip other-app!)
     (define v (md-view "Section 3 - Scope here\n\nx\n"))
     (send v set-selection! 10 17) (send v copy!)         ; "- Scope", from the middle of a line
     (at! v 25) (send v paste!)
     (check-equal? (text v) "Section 3 - Scope here\n\nx- Scope\n"))))

(test-case "only what the parser links is pasted unescaped"
  (with-clipboard
   (lambda (clip other-app!)
     (for* ([str (in-list '("https://x.y/a*b*c" "*https://x.y/a_b*" "(https://x.y/a_b)." "awww.x*y*z"))]
            [where (in-list '(start middle))])
       (define v (md-view (if (eq? where 'start) "\n" "x y\n")))
       (at! v (if (eq? where 'start) 0 2))
       (other-app! str) (send v paste!)
       (define expected (if (eq? where 'start) (string-append str "\n") (string-append "x " str "y\n")))
       (check-equal? (shown (text v)) expected (format "~s at the ~a: ~s" str where (text v)))
       (check-true (andmap (lambda (k) (eq? k 'struct:link)) (formatting (text v)))
                   (format "~s at the ~a: ~s" str where (text v)))))))

(test-case "typing or pasting over a selection from a paragraph into a code block goes where it starts"
  (define src "a\n```\ncode\n```\nb more\n\nnext\n")
  (define v (md-view src))
  (send v set-selection! 1 8) (type! v "Q")
  (check-equal? (text v) "aQ\n```\nde\n```\nb more\n\nnext\n")
  (with-clipboard
   (lambda (clip other-app!)
     (define w (md-view src))
     (send w set-selection! 1 8) (other-app! "a_b") (send w paste!)
     (check-equal? (text w) "aa\\_b\n```\nde\n```\nb more\n\nnext\n" "escaped: it went into the paragraph"))))

(test-case "a pasted paragraph break at a span's edge: the edge spaces go outside it"
  (with-clipboard
   (lambda (clip other-app!)
     (define v (md-view "x **bold** y\n"))
     (at! v 4) (other-app! " Q\n\nR ") (send v paste!)
     (check-equal? (text v) "x  **Q**\n\n**R bold** y\n")
     (define w (md-view "x **bold** y\n"))
     (at! w 8) (other-app! " Q\n\nR ") (send w paste!)
     (check-equal? (text w) "x **bold Q**\n\n**R**  y\n" "the pasted space, then the one there"))))

(test-case "a line's first word deleted after leading spaces: still not a block"
  (check-equal? (formatting (deleted "  x - y\n" 2 4)) '()))

;; ---- the second review (HM2-review-2.md) --------------------------------------------------------------

(test-case "Rackmac's own code block pasted into or over a styled word leaves the span first"
  (with-clipboard
   (lambda (clip other-app!)
     (define (copy-code!)
       (define c (md-view "```\ncode\nmore\n```\n"))
       (send c set-selection! 4 10) (send c copy!))         ; "code\nm", copied as a code block
     (copy-code!)
     (define v (md-view "x **bold** y\n\nnext *it*\n"))
     (send v set-selection! 4 8) (send v paste!)           ; over "bold"
     (check-equal? (text v) "x \n```\ncode\nm\n```\n y\n\nnext *it*\n")
     (copy-code!)
     (define w (md-view "x **bold** y\n"))
     (at! w 6) (send w paste!)                              ; bo|ld
     (check-equal? (text w) "x **bo**\n```\ncode\nm\n```\n**ld** y\n"))))

(test-case "an escaped line start: Home goes before the hidden `\\`, so typing shows no backslash"
  (define v (md-view "Revenue - 2026\n"))
  (send v set-selection! 0 8) (key! v #\backspace)          ; "\\- 2026"
  (key! v 'home) (type! v "N")
  (check-equal? (shown (text v)) "N- 2026\n")
  (define w (md-view "- a - b\n"))
  (send w set-selection! 2 4) (key! w #\backspace)          ; "- \\- b"
  (key! w 'home) (type! w "N")
  (check-equal? (shown (text w)) "N- b\n" "after a bullet's prefix, still before the `\\`"))

(test-case "`_` made `*` escapes only literal stars in the paragraph's own text"
  (check-equal? (deleted "    a*b\nx _c_ d\n" 9 10) "    a*b\nx*c* d\n" "code on the line before: untouched")
  (check-equal? (deleted "[[a*b]] x _c_ d\n" 9 10) "[[a*b]] x*c* d\n" "a wiki link's target: untouched")
  (check-equal? (deleted "<https://x.y/a*b> x _c_ d\n" 19 20) "<https://x.y/a*b> x*c* d\n" "an autolink: untouched")
  (check-equal? (deleted "2*3 _c_ d\n" 3 4) "2\\*3*c* d\n" "plain text: escaped (item 8)"))

(test-case "Option-Backspace and Option-Delete at the note's edges delete no markup"
  (define v (md-view "**b** x\n"))
  (at! v 2) (key! v #\backspace #:by 'word)
  (check-equal? (text v) "**b** x\n")
  (define w (md-view "x **b**"))                           ; the note's very end
  (at! w 5) (key! w #\rubout #:by 'word)
  (check-equal? (text w) "x **b**"))

;; ---- the third review (HM2-review-3.md) ---------------------------------------------------------------

(test-case "a break typed or pasted next to a space inside a multi-word span: the space goes outside"
  (define (ins note p str) (define v (md-view note)) (at! v p) (send v insert-string! str) (text v))
  (for ([c (list (list "x **a b** d\n" 6 "\n\n") (list "x **a b** d\n" 5 "\n\n")
                 (list "x **a b** d\n" 6 "Q\n\n") (list "x **a b** d\n" 5 "\n\nQ")
                 (list "x *a b* d\n" 5 "\n\n") (list "x [a b](u) d\n" 5 "\n\n")
                 (list "x **a b** d\n" 6 "\n```\nc\n```\n")
                 (list "x **a *b* c** d\n" 8 "\n\n")          ; the space behind the inner span's `*`
                 (list "x **b\nc** y\n" 5 "\n\n") (list "x **b\nc** y\n" 6 "\n\n"))])   ; a line break there
    (define r (apply ins c))
    (check-false (regexp-match? #rx"[*]" (shown r)) (format "~s: ~s shows ~s" c r (shown r)))
    (check-false (regexp-match? #rx"\\[|\\]" (shown r)) (format "~s: ~s shows ~s" c r (shown r))))
  (with-clipboard
   (lambda (clip other-app!)
     (define (copy-code!) (define c (md-view "```\ncode\nmore\n```\n")) (send c set-selection! 4 10) (send c copy!))
     (for ([p '(5 6)])
       (copy-code!)
       (define v (md-view "x **a b** d\n\nnext *it*\n")) (at! v p) (send v paste!)
       (check-equal? (text v) "x **a** \n```\ncode\nm\n```\n**b** d\n\nnext *it*\n" (format "own code at ~a" p)))
     (other-app! "Note.\n\n")
     (define w (md-view "x **a b** d\n")) (at! w 5) (send w paste!)
     (check-false (regexp-match? #rx"[*]" (shown (text w))) (text w)))))

(test-case "an escaped line start in a task item: Home goes before the hidden `\\`"
  (for ([box '("[ ]" "[x]")])
    (define note (format "- ~a Revenue - 2026\n" box))
    (define v (md-view note))
    (send v set-selection! 6 14) (key! v #\backspace)
    (key! v 'home) (type! v "N")
    (check-equal? (text v) (format "- ~a N\\- 2026\n" box))))

(test-case "`_` made `*` escapes literal stars in the whole paragraph, not only the lines read"
  (define r (deleted "2 *3 y\nmore\nx _c_ d\n" 13 14))
  (check-equal? r "2 \\*3 y\nmore\nx*c* d\n"))

;; ---- the fourth review --------------------------------------------------------------------------------

(test-case "a break pasted over a selection inside a span: the space after the selection goes outside too"
  (with-clipboard
   (lambda (clip other-app!)
     (define (copy-code!) (define c (md-view "```\ncode\nmore\n```\n")) (send c set-selection! 4 10) (send c copy!))
     (define (over note from to fill!)
       (fill!) (define v (md-view note)) (send v set-selection! from to) (send v paste!) (text v))
     (check-equal? (over "x **a bc d** y\n" 6 8 (lambda () (other-app! "Note.\n\n"))) "x **a Note.** \n\n**d** y\n")
     (for ([c (list (list "x **a bc d** y\n" 6 8 (lambda () (other-app! "\n\n")))
                    (list "x **a bc d** y\n" 6 8 copy-code!)
                    (list "x **a bc d** y\n" 4 5 copy-code!)
                    (list "x **a  \nb** d\n" 5 5 (lambda () (other-app! "Note.\n\n"))))])   ; a hard break there
       (define r (apply over c))
       (check-false (regexp-match? #rx"[*]" (shown r)) (format "~s ~a-~a: ~s shows ~s" (car c) (cadr c) (caddr c) r (shown r)))))))
