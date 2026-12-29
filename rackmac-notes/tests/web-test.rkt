#lang racket/base
;; A note as a web page (rackmac #902).
(require rackunit racket/list racket/string (prefix-in md: "../../rackmac-markdown/main.rkt") (only-in "../word.rkt" word-picture) "../web.rkt")

(define dot (word-picture #"\211PNG\r\n\32\nnot really" 96 48))
(define (page text #:drawn [drawn (lambda (_b) #f)] #:title [title "T"])
  (note->web-page (md:parse-document text #:extensions md:all-extensions) #:title title #:drawn drawn #:picture (lambda (t) (and (string=? t "dot.png") dot))))
;; What stands between the page's own start and end, without line ends between elements.
(define (body text)
  (define-values (its _missing) (page text))
  (regexp-replace* #rx">\n+<" (string-trim (cadr (regexp-match #rx"<main>(.*)</body>" its))) "><"))
(define (in-main text) (string-trim (cadr (regexp-match #rx"^(.*)</main>" (body text))) "\n"))

(test-case "each kind of block and of words"
  (check-equal? (in-main "# One\n\nSome **bold**, *slanted*, ~~struck~~ and `code`.\n") "<h1 id=\"one\">One</h1><p>Some <strong>bold</strong>, <em>slanted</em>, <del>struck</del> and <code>code</code>.</p>")
  (check-equal? (in-main "> quoted\n\n---\n") "<blockquote><p>quoted</p></blockquote><hr/>")
  (check-equal? (in-main "```\na < b\n  c\n```\n") "<pre><code>a &lt; b\n  c\n</code></pre>")
  (check-equal? (in-main "a  \nb") "<p>a<br/>b</p>"))
(test-case "underlined, lowered and raised words, which Markdown writes in HTML; one that is not closed stays as it is written"
  (check-equal? (in-main "<u>a **b**</u> H<sub>2</sub>O x<sup>y<sup>2</sup></sup> <sub>c <b>d</b>") "<p><u>a <strong>b</strong></u> H<sub>2</sub>O x<sup>y<sup>2</sup></sup> &lt;sub&gt;c &lt;b&gt;d&lt;/b&gt;</p>"))
(test-case "lists: close or with room, where they start, and boxes beside the words"
  (check-equal? (in-main "- a\n- b\n") "<ul><li>a\n</li><li>b\n</li></ul>")
  (check-equal? (in-main "3. a\n\n4. b\n") "<ol start=\"3\"><li><p>a</p></li><li><p>b</p></li></ol>")
  (check-regexp-match #rx"^<ul><li class=\"task\"><span class=\"box\" role=\"img\" aria-label=\"Done\">\u2611</span>sent" (in-main "- [x] sent\n"))
  (check-regexp-match #rx"<li class=\"task\"><p><span[^>]*>\u2610</span>a</p></li>" (in-main "- [ ] a\n\n- [ ] b\n")))
(test-case "a table names its columns, and each has its side"
  (check-regexp-match #rx"<thead><tr><th>a</th><th style=\"text-align: right\">b</th></tr></thead><tbody><tr><td>1</td><td style=\"text-align: right\"><strong>2</strong></td></tr></tbody>"
                      (in-main "| a | b |\n|---|--:|\n| 1 | **2** |\n")))
(test-case "links lead to the web and to headings, and what is beside the note is its words"
  (check-equal? (in-main "[w](https://x.y/z?a=1&b=2)") "<p><a href=\"https://x.y/z?a=1&amp;b=2\">w</a></p>")
  (check-equal? (in-main "[a](Other.md) [[Other|b]] [c](javascript:alert(1)) [d](#none)") "<p>a b c d</p>")
  (check-equal? (in-main "# What is left?\n\n[a](#what-is-left) [[#What is left?]]\n\n# What is left?\n")
                "<h1 id=\"what-is-left\">What is left?</h1><p><a href=\"#what-is-left\">a</a> <a href=\"#what-is-left\">What is left?</a></p><h1>What is left?</h1>"))
(test-case "pictures are in the page, one of the web is a link, and one that is not there is named"
  (check-regexp-match #rx"<img src=\"data:image/png;base64,iVBOR[^\"]*\" alt=\"a &quot;dot&quot;\" width=\"96\" height=\"48\"/>" (in-main "![a \"dot\"](dot.png)"))
  (check-equal? (in-main "![far](https://x.y/p.png)") "<p><a href=\"https://x.y/p.png\">far</a></p>")
  (define-values (its missing) (page "![gone](no.png) ![](no.png)"))
  (check-equal? missing '("no.png"))
  (check-regexp-match #rx"\\[Picture: gone\\] \\[Picture: no.png\\]" its))
(test-case "a chart is the picture that is drawn of it, or the sentence that says why there is none"
  (define (with answer) (let-values ([(its _m) (page "```chart\nkind: pie\n```\n" #:drawn (lambda (b) (and (md:code-block? b) answer)))]) its))
  (check-regexp-match #rx"alt=\"Two parts\".*class=\"drawn\"" (with (cons dot "Two parts")))
  (check-regexp-match #rx"<p><em>No table.</em></p>" (with "No table.")))
(test-case "footnotes are at the end, and lead there and back"
  (define its (body "Words[^a] and again[^a].\n\n[^a]: The *note*.\n"))
  (check-regexp-match #rx"Words<sup><a id=\"footnote.1.mark\" href=\"#footnote.1\">1</a></sup> and again<sup><a href=\"#footnote.1\">1</a></sup>" its)
  (check-regexp-match #rx"<li id=\"footnote.1\">The <em>note</em>[.] <a href=\"#footnote.1.mark\"" its)
  (check-false (regexp-match? #rx"footnotes" (body "None\n")) "no list without any"))
(test-case "nothing in a note runs or is fetched, and the page says so to the browser"
  (define-values (its _m) (page "<script>alert(1)</script>\n\nA <b onclick=\"x()\">word</b> <!-- hidden -->\n\n<!-- hidden too -->\n\n![x](https://x.y/z.png)\n" #:title "</title><script>"))
  (check-false (regexp-match? #rx"<script|<b |hidden" its))
  (check-regexp-match #rx"&lt;script&gt;alert" its)
  (check-regexp-match #rx"content=\"default-src 'none'; img-src data:" its)
  (check-regexp-match #rx"<title>&lt;/title&gt;&lt;script&gt;</title>" its)
  (check-false (regexp-match? #rx"src=\"http|url[(]|@import" its)))
(test-case "the look is written as it is, and control characters are left out"
  (define-values (its _m) (page "a\u0001b\n" #:title "x\u0002y"))
  (check-regexp-match #rx"\"Segoe UI\", sans-serif" its)
  (check-regexp-match #rx"<p>ab</p>" its)
  (check-regexp-match #rx"<title>xy</title>" its)
  (check-true (string-prefix? its "<!DOCTYPE html>\n<html><head>")))
