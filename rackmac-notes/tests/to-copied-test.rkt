#lang racket/base
;; A stretch of a note as HTML for the clipboard (rackmac #963).
(require rackunit racket/string (only-in "../../rackmac-markdown/main.rkt" all-extensions parse-document) (only-in "../../rally/rally/text.rkt" html->styled-text)
         "../from-copied.rkt" "../to-copied.rkt")

;; What is selected stands between two signs.
(define (html marked)
  (define from (caar (regexp-match-positions #rx"«" marked)))
  (define to (sub1 (caar (regexp-match-positions #rx"»" marked))))
  (define made (copied-html (parse-document (regexp-replace* #rx"[«»]" marked "") #:extensions all-extensions) from to))
  (string-replace (string-replace made "<meta charset=\"utf-8\">" "") " style=\"white-space:pre-wrap\"" ""))
(define (all text) (html (string-append "«" text "»")))

(test-case "words of a line are for the middle of a line, with their letters"
  (check-equal? (html "Some «words, **bo»ld** here\n") "<span>words, <b>bo</b></span>")
  (check-equal? (html "Some **b«ol»d** here\n") "<span><b>ol</b></span>")
  (check-equal? (html "«*a* ~~b~~ `c<d`» e\n") "<span><i>a</i> <s>b</s> <code>c&lt;d</code></span>")
  (check-equal? (html "`a«b»c`\n") "<span><code>b</code></span>")
  (check-equal? (html "- one «two» three\n") "<span>two</span>")
  (check-equal? (html "# A «head»ing\n") "<span>head</span>")
  (check-equal? (html "« a \\* b &amp; c» d\n") "<span>a * b &amp; c</span>")
  (check-equal? (html "«one **two** »three\n") "<span>one <b>two</b> </span>")
  (check-equal? (html "| a | «b c» |\n| --- | --- |\n| 1 | 2 |\n") "<span>b c</span>")
  (check-equal? (html "one\n\n«<!-- a -->»\n\ntwo\n") "<span>&lt;!-- a --&gt;</span>"))

(test-case "links to the web are links, and others are their words"
  (check-equal? (all "[a](https://example.com/?a=1&b=2)") "<span><a href=\"https://example.com/?a=1&amp;b=2\">a</a></span>")
  (check-equal? (all "[a](other.md) [[Plan]] [[Plan|the plan]] [x](javascript:y())") "<span>a Plan the plan x</span>")
  (check-equal? (html "See [[Plan|the «plan»]]\n") "<span>plan</span>")
  (check-equal? (all "![A chart](c.png) x<br>y<!-- no --> #tag") "<span>A chart x<br>y #tag</span>"))

(test-case "a heading that is selected whole stays one"
  (check-equal? (html "## «A *head*ing»\n") "<h2>A <i>head</i>ing</h2>")
  (check-equal? (html "# «One\n\nTw»o\n") "<h1>One</h1><p>Tw</p>"))

(test-case "lists keep their numbers, levels and boxes"
  (check-equal? (all "- a\n  - b\n- [x] c\n- [ ] d\n") "<ul><li>a<ul><li>b</li></ul></li><li>☑ c</li><li>☐ d</li></ul>")
  (check-equal? (html "1. a\n2. «b\n3. c»\n") "<ol start=\"2\"><li>b</li><li>c</li></ol>")
  (check-equal? (html "- a\n  - «b\n  - c»\n- d\n") "<ul><li>b</li><li>c</li></ul>")
  (check-equal? (all "- [ ] a\n\n  more\n\n- b\n") "<ul><li><p>☐ a</p><p>more</p></li><li><p>b</p></li></ul>"))

(test-case "footnotes are raised numbers"
  (check-equal? (all "A[^x] and [^no]\n\n[^y]: Two\n[^x]: One *a*\n") "<p>A<sup>1</sup> and [^no]</p><p><sup>2</sup> Two<br><sup>1</sup> One <i>a</i></p>"))

(test-case "quotes, code, rules and tables"
  (check-equal? (all "> a\n> b\n\n---\n\n```racket\n(a)\n\n  <b>\n```\n") "<blockquote><p>a b</p></blockquote><hr><pre>(a)\n\n  &lt;b&gt;</pre>")
  (check-equal? (all "---\ntitle: x\n---\n\nWords\n\n<!-- hidden -->\n\n[l]: https://example.com\n") "<p>Words</p>")
  (define table (all "| a | b |\n| --- | ---: |\n| **1** | 2 |\n| 3 | 4 |\n"))
  (check-equal? (regexp-replace* #rx" style=\"[^\"]*\"" table "") "<table><tr><th>a</th><th>b</th></tr><tr><td><b>1</b></td><td>2</td></tr><tr><td>3</td><td>4</td></tr></table>")
  (check-true (string-contains? table "text-align:right\">2")))

(test-case "what is copied so and pasted with formatting is the same Markdown again"
  (define text "# Head\n\nSome **bold** and [a link](https://example.com).\n\n- a\n  - b\n- c\n\nThen\n\n3. x\n4. y\n\n| A | B |\n| --- | --- |\n| 1 | 2 |")
  (define-values (again in-line?) (copied->markdown (html->styled-text (copied-html (parse-document text #:extensions all-extensions) 0 (string-length text)) #:rich? #t)))
  (check-equal? again text))
