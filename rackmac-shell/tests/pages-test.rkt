#lang racket/base
;; What a web page is read as (pages.rkt). No window. The files are made up here.
(require "isolated.rkt" rackunit racket/list racket/string
         "../pages.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-properties document-text property-set->list rope->string))

(define (words d) (if (string? d) (error 'words "not read: ~a" d) (rope->string (document-text d))))
(define (start d) (let ([s (words d)]) (substring s 0 (min 200 (string-length s)))))
(define (all d key)      ; (list words value) for each stretch with the property
  (for/list ([p (in-list (property-set->list (document-properties d)))] #:when (eq? (third p) key)) (list (substring (words d) (first p) (second p)) (fourth p))))
(define (html . parts) (read-web-page (if (bytes? (car parts)) (apply bytes-append parts) (string->bytes/utf-8 (string-append* parts)))))
(define (times n s) (string-append* (make-list n s)))

(test-case "a web page: headings, bold, lists, links and tables, under the names that the text view draws"
  (define d (html "<!DOCTYPE html><html><head><title>Tab</title><style>p{color:red}</style></head><body><h1>Report</h1><p>One <b>bold</b> word and <a href='https://example.org/a'>a link</a>.</p>"
                  "<ul><li>first<li>second</ul><p align=center>Middle</p><table><tr><td>a</td><td bgcolor=yellow>b</td></tr></table></body></html>"))
  (check-equal? (all d 'heading) '(("Report" 1)))
  (check-equal? (all d 'bold) '(("bold" #t)))
  (check-equal? (all d 'link) '(("a link" "https://example.org/a")))
  (check-equal? (map second (all d 'align)) '(center))
  ;; the view draws the bullets, which are not in the text
  (check-true (string-contains? (words d) "\nfirst\nsecond\n"))
  (check-equal? (all d 'list-level) '(("\n" 1) ("\n" 1)) "what a paragraph is stands on its end")
  (check-equal? (remove-duplicates (map second (all d 'ends))) '(cell row table))
  (check-equal? (map second (all d 'fill)) '("#ffff00"))
  (check-false (regexp-match? #rx"Tab|color|not shown" (words d))))

(test-case "nothing in a page runs, and it leads only to the web, to mail and to telephones"
  (define d (html "<script>alert('</p>x')</script><p onclick='alert(1)'>Text</p><a href='javascript:alert(1)'>a</a><a href='file:///etc/passwd'>b</a><a href=' java\nscript:x'>c</a>"
                  "<a href='data:text/html,x'>d</a><iframe src='https://example.org/'>frame</iframe><img src='https://example.org/a.png'><a href='mailto:a@example.org'>e</a>"))
  (check-equal? (all d 'link) '(("e" "mailto:a@example.org")))
  (check-false (regexp-match? #rx"alert|frame" (words d)))
  (check-regexp-match #rx"^Pictures .* are not shown, and nothing was fetched from the internet[.]\n" (words d)))

(test-case "a page is read in the characters that it is written in"
  (define word "Caf\u00E9 \u201Cok\u201D")
  (check-equal? (words (html "<p>" word)) (string-append word "\n"))
  (check-equal? (words (html #"<p>Caf\351 \223ok\224")) (string-append word "\n") "none is named")
  (check-equal? (words (html #"<meta charset='windows-1251'><p>\317\360\350\342\345\362")) "\u041F\u0440\u0438\u0432\u0435\u0442\n")
  (check-equal? (words (html #"<META http-equiv=Content-Type content=\"text/html; charset=iso-8859-2\"><p>\261")) "\u0105\n")
  (check-equal? (words (html #"<?xml version='1.0' encoding='windows-1251'?><p>\317")) "\u041F\n")
  (check-equal? (words (html #"\357\273\277<p>a")) "a\n")
  (check-equal? (words (html #"\377\376<\0p\0>\0a\0\5\1")) "a\u0105\n")
  (check-equal? (words (html #"<meta charset=utf-16><p>a")) "a\n" "it says so and is not")
  (check-equal? (words (html #"<meta charset=nonsense><p>a\351")) "a\u00E9\n"))

(test-case "a page past the limits is shown with less, and says so"
  (define links (html (times 21000 "<p><a href='https://example.org/'>x</a> y</p>")))
  (check-regexp-match #rx"^This file is too long to show with its formatting[.]\n" (start links))
  (check-equal? (length (regexp-match* #rx"x y" (words links))) 21000)
  (check-regexp-match #rx"deep" (words (html (times 5000 "<div>") "deep")))
  (define long (html (times 300000 "<p>Some words.</p>") "end"))
  (check-regexp-match #rx"^This page is too long. Only its beginning is shown[.]\nSome words[.]" (start long))
  (check-false (regexp-match? #rx"end\n$" (words long)))
  (define cells (html "<table>" (times 1100 (string-append "<tr>" (times 10 "<td>a") "</tr>")) "</table>"))
  (check-regexp-match #rx"^This file is too long to show with all of its formatting[.]\na\ta\t" (start cells))
  (check-false (regexp-match? #rx"too long" (start (html "<table>" (times 900 "<tr><td>a<td>b</tr>") "</table>"))))
  (define drawn (html "<p>Before <img src='data:image/png;base64," (make-string 5000000 #\A) "'> <b>after</b>, data:short"))
  (check-equal? (all drawn 'bold) '(("after" #t)))
  (check-regexp-match #rx"data:short" (words drawn)))

(test-case "a page that only a program fills says so, and an empty one is empty"
  (check-regexp-match #rx"^This page has no words of its own" (words (html "<div id=root></div><script src=app.js></script>")))
  (check-equal? (words (html "")) "\n")
  (check-equal? (page-file (html "")) #"")
  (check-equal? (page-file (html "<p>a")) #"<p>a"))

(test-case "a page that is too large is told in words, and damage does no harm"
  (check-regexp-match #rx"larger than" (read-web-page (make-bytes 100000001 65)))
  (for ([broken '("<" "<a href=" "<!--" "&#xffffffff;" "<table><td" "</p></p>" "<meta charset=")]) (check-pred words (html broken) broken)))
