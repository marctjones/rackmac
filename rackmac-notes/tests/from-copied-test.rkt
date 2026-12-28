#lang racket/base
;; What another program copied, as Markdown (rackmac #613). The HTML is as the programs write it, shortened.
(require rackunit (only-in "../../rally/rally/text.rkt" html->styled-text rtf->styled-text) "../from-copied.rkt")

(define (read html) (let-values ([(note in-line?) (copied->markdown (html->styled-text html #:rich? #t))]) (cons note in-line?)))
(define (note html) (car (read html)))

(test-case "a few words are for the middle of a line"
  (check-equal? (read "some <b>bold</b> and <a href=\"https://example.com/a\">a link</a>") '("some **bold** and [a link](https://example.com/a)" . #t))
  (check-equal? (read "<code>x_y</code>") '("`x_y`" . #t))
  (check-equal? (read "1. not * a list") '("1\\. not \\* a list" . #t)))

(test-case "paragraphs, headings and lists keep what they are"
  (check-equal? (read "<h2>Head</h2><p>One <i>two</i></p><p>Three</p>") '("## Head\n\nOne *two*\n\nThree" . #f))
  (check-equal? (note "<ul><li>a<ul><li>b</li></ul></li><li><p>c</p><p>more</p></li></ul><p>End</p>") "- a\n  - b\n- c\n\n  more\n\nEnd")
  (check-equal? (note "<ol start=3><li>x</li><li>y</li></ol>") "3. x\n4. y"))

(test-case "Word's lists are lists, and a number that Markdown cannot write is there in words"
  (define (item label words) (format "<p class=MsoListParagraph style='mso-list:l0 level1 lfo1'><span style='mso-list:Ignore'>~a<span>&nbsp;</span></span>~a</p>" label words))
  (check-equal? (note (string-append (item "\u00B7" "one") (item "\u00B7" "<b>two</b>"))) "- one\n- **two**")
  (check-equal? (note (string-append (item "(a)" "Clause") (item "(b)" "Other"))) "(a) Clause\n\n(b) Other"))

(test-case "tables and code"
  (check-equal? (note "<table><tr><td>A</td><td>B|C</td></tr><tr><td>1</td><td align=right>2</td></tr></table>") "| A | B\\|C |\n| --- | --- |\n| 1 | 2 |")
  (check-equal? (note "<p>Run</p><pre>a\n\n  b*</pre>") "Run\n\n```\na\n\n  b*\n```"))

(test-case "a link that leads nowhere from a note is only its words"
  (check-equal? (note "<a href=\"javascript:x()\">a</a> <a href=\"file:///C:/x\">b</a>") "a b"))

(test-case "RTF, too"
  (let-values ([(note in-line?) (copied->markdown (rtf->styled-text "{\\rtf1\\ansi Some {\\b bold} words.\\par More.\\par}" #:rich? #t))])
    (check-equal? note "Some **bold** words.\n\nMore.") (check-false in-line?)))
