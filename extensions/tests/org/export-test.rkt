#lang racket/base
;; What an Org file becomes as Markdown. What goes along and what stays out was compared with the export of Emacs (org/EMACS.md); the cases here are what that showed.
(require rackunit racket/file racket/list racket/runtime-path racket/string (prefix-in md: "../../../rackmac-markdown/main.rkt") "export.rkt" "parser.rkt")
(define-runtime-path files "files")
(define-runtime-path hostile "hostile")
(define known (hash "alpha" "\u03B1" "amp" "&" "ast" "*"))
(define (character name) (hash-ref known name #f))
(define settings (settings-with-entities default-settings (lambda (n) (and (character n) #t))))
(define (exported-of text #:for [for 'markdown]) (org->markdown (read-document text settings) character #:for for))
(define (lines . all) (string-append (string-join all "\n") "\n"))
(define-check (check-export org markdown)
  (define its (exported-text (exported-of org)))
  (unless (string=? its markdown) (with-check-info (['given its] ['wanted markdown]) (fail-check))))

(test-case "marks, characters and dashes"
  (check-export "*b* /i/ _u_ +s+ =v= ~c`d~ x_1 y^{2} \\alpha{}s\n" "**b** *i* <u>u</u> ~~s~~ `v` ``c`d`` x<sub>1</sub> y<sup>2</sup> \u03B1s\n")
  (check-export "/a *b* c/ //x//\n" "*a **b** c* _*x*_\n")
  (check-export "a -- b --- c... <2026-01-02 Fri>--<2026-01-03 Sat>\n" "a \u2013 b \u2014 c\u2026 <2026-01-02 Fri>\u2013<2026-01-03 Sat>\n")
  (check-export "a\\\\\nb\n" "a\\\nb\n")
  (check-export "$x^2$ and \\(y\\)\n" "$x^2$ and $y$\n"))
(test-case "what only means something in Markdown stays plain words"
  (check-export "a * b, a_ b, [x](y) #tag a#b &amp; <b> `q` 5 < 6 C:\\dir\n" "a \\* b, a\\_ b, [x\\](y) \\#tag a\\#b \\&amp; \\<b> \\`q\\` 5 < 6 C:\\dir\n")
  (check-export "#tag at the start\n" "\\#tag at the start\n")
  (check-export "text\n= b\n" "text\n\\= b\n")
  (check-export "> no quote\n" "\\> no quote\n"))
(test-case "headings: their level, state and tags"
  (check-export "* TODO [#A] One :a:b:\ntext\n** Two\n" "# TODO One :a:b:\n\ntext\n\n## Two\n")
  (check-export "#+TITLE: The /shed/\n#+AUTHOR: Ann\n** One\n" "# The *shed*\n\nAnn\n\n## One\n")
  (check-export "#+OPTIONS: todo:nil tags:nil pri:t\n* TODO [#A] One :a:\n" "# [\\#A] One\n")
  (check-export "******* Seven\n* One\n" "**Seven**\n\n# One\n"))
(test-case "what stays out, as in Emacs"
  (check-export "* A\n** B :noexport:\nb\n*** C\n* COMMENT D\nd\n* E\n# a comment\ne\n" "# A\n\n# E\n\ne\n")
  (check-export "before\n* A\na\n** B :export:\nb\n* C\n" "# A\n\na\n\n## B :export:\n\nb\n")
  (check-export "* A\nSCHEDULED: <2026-01-02 Fri>\n:PROPERTIES:\n:X: 1\n:END:\n:LOGBOOK:\n- log\n:END:\n:NOTES:\nn\n:END:\n" "# A\n\nn\n")
  (check-export "* A :ARCHIVE:\nold\n** B\n* C\n" "# A :ARCHIVE:\n\n# C\n")
  (check-export "#+OPTIONS: tasks:todo\n* TODO A\n* DONE B\n* C\n" "# TODO A\n\n# C\n"))
(test-case "lists"
  (check-export "- [ ] a\n- [X] b\n  1. n\n  2. m\n- term :: what\n  it is\n- c\n\n  more\n" "- [ ] a\n- [x] b\n  1. n\n  2. m\n- **term:** what\n  it is\n- c\n\n  more\n")
  (check-export "3) a\n4) [@7] b\n" "1. a\n\n<!-- -->\n\n7. b\n")
  (check-export "- a\n\n\n- b\n" "- a\n\n<!-- -->\n\n- b\n"))
(test-case "blocks"
  (check-export "#+begin_quote\na\n\nb\n#+end_quote\n" "> a\n>\n> b\n")
  (check-export "#+begin_src python\n  if x:\n      ,* y\n#+end_src\n" "```python\nif x:\n    * y\n```\n")
  (check-export "#+begin_example\n```\n#+end_example\n" "````\n```\n````\n")
  (check-export "#+begin_verse\n a\nb\n#+end_verse\n" "\u00A0a\\\nb\n")
  (check-export "#+begin_export html\n<i>x</i>\n#+end_export\n" "<i>x</i>\n")
  (check-equal? (exported-text (exported-of #:for 'pages "a\n\n#+begin_export html\n<i>x</i>\n#+end_export\n")) "a\n"))
(test-case "tables"
  (check-export "#+CAPTION: Costs\n| What | Euro |\n|------+------|\n| a\\vert{}b | 4 |\n| *c* | 5 |\n#+TBLFM: @>$2=vsum(@I..@II)\n" "*Costs*\n\n| What | Euro |\n| --- | ---: |\n| a\\vert{}b | 4 |\n| **c** | 5 |\n")
  (check-export "| a | b |\n" "|  |  |\n| --- | --- |\n| a | b |\n")
  (check-export "| ! | x | y |\n| # | <c> | 1 |\n| / | <> | |\n" "|  |  |\n| :---: | ---: |\n| \\<c> | 1 |\n")
  (check-export "| =a= b |\n| <l> |\n" "|  |\n| --- |\n| `a` b |\n"))
(test-case "links lead where they can lead without Org"
  (check-export "[[https://e.com/a b][the /page/]] https://x.org [[file:a.png]] [[file:b.txt]] [[mailto:a@e.com][mail]]\n" "[the *page*](https://e.com/a%20b) <https://x.org> ![](a.png) [b.txt](b.txt) [mail](mailto:a@e.com)\n")
  (check-export "[[*A big, *Shed*][there]] [[*A big, *Shed*]]\n\n* TODO A big, *Shed* :t:\n" "[there](#todo-a-big-shed-t) [A big, **Shed**](#todo-a-big-shed-t)\n\n# TODO A big, **Shed** :t:\n")
  (check-export "[[elisp:(delete-file \"x\")][press]] [[nowhere][words]]\n" "press words\n")
  (check-export "#+LINK: bug https://e.com/?id=\n[[bug:12][b]]\n" "[b](https://e.com/?id=12)\n")
  (check-export "#+CAPTION: A dog\n[[./dog.jpg]]\n" "![A dog](./dog.jpg)\n"))
(test-case "footnotes come at the end, those that a mark leads to"
  (check-export "a[fn:x] b[fn::in /line/] c[fn:x](d)\n\n[fn:x] The note.\n\nMore.\n\n[fn:y] unused\n" "a[^1] b[^2] c[^1]\\(d)\n\n[^1]: The note.\n\n    More.\n\n[^2]: in *line*\n"))
(test-case "macros of the file are filled in, and Lisp is not run"
  (check-export "#+MACRO: two $1 and $2\n#+DATE: May\n{{{two(*a*,b\\,c)}}} {{{date}}} {{{no}}} {{{l}}}\n#+MACRO: l (eval (+ 1 2))\n" "May\n\n**a** and b,c May {{{no}}} {{{l}}}\n"))
(test-case "code is never run: its results go along when they are in the file, and else that is said"
  (define (with exports result) (string-append "#+begin_src sh :exports " exports "\nls\n#+end_src\n" (if result "\n#+RESULTS:\n: a\n" "")))
  (check-export (with "both" #t) "```sh\nls\n```\n\n```\na\n```\n")
  (check-export (with "results" #t) "```\na\n```\n")
  (check-export (with "code" #t) "```sh\nls\n```\n")
  (check-export (with "none" #t) "")
  (check-equal? (exported-missing (exported-of (string-append (with "both" #f) (with "results" #f)))) '("2 results of code, which export does not run"))
  (check-equal? (exported-missing (exported-of "src_sh{ls}\n")) '("a result of code, which export does not run"))
  (check-equal? (exported-missing (exported-of "src_sh{ls} {{{results(=a=)}}}\n")) '())
  (check-export "#+PROPERTY: header-args :exports none\n#+begin_src sh\na\n#+end_src\n* H\n:PROPERTIES:\n:header-args: :exports code\n:END:\n#+begin_src sh\nb\n#+end_src\n#+begin_src sh :exports none\nc\n#+end_src\n"
                "# H\n\n```sh\nb\n```\n"))

;; All files that the parser is tried with, and hostile ones: what comes out can be read, is the same with either line end, and no letter of a plain paragraph is lost.
(define all-files (for*/list ([d (list files hostile)] [f (in-list (directory-list d #:build? #t))] #:when (regexp-match? #rx"[.]org$" (path->string f))) f))
(test-case "every file of the tests"
  (for ([f (in-list all-files)])
    (define text (string-replace (bytes->string/utf-8 (file->bytes f) #\?) "\r\n" "\n"))
    (define its (exported-text (exported-of text)))
    (check-true (md:document? (md:parse-document its #:extensions md:all-extensions)) (path->string f))
    (check-equal? (string-replace (exported-text (exported-of (string-replace text "\n" "\r\n"))) "\r" "") its (path->string f))))
(test-case "any words read the same in the Markdown"
  (define pieces '("a" "b" " " " " "\n" "*" "_" "`" "[" "]" "(" ")" "<" ">" "#" "&" "&lt;" "!" "\\" "-" "+" "=" "1." "|" ":" "~" "^" "TODO" "$" "x_y" "\u00E9"))
  (random-seed 5)
  (for ([_ (in-range 3000)])
    (define s (string-append "w" (string-append* (for/list ([_ (in-range (add1 (random 14)))]) (list-ref pieces (random (length pieces))))) "w\n"))
    (define tree (org-text-tree (read-document s settings)))
    (define p (let ([in (append-map node-children (node-children tree))]) (and (= 1 (length (node-children tree)) (length in)) (eq? (node-type (first in)) 'paragraph) (null? (node-children (first in))) (first in))))
    (when p
      (define d (md:parse-document (exported-text (exported-of (string-append s "\n#+OPTIONS: -:nil\n"))) #:extensions md:gfm-extensions))
      (define (words i) (cond [(md:text? i) (md:text-value i)] [(md:soft-break? i) " "] [else (format "~s" i)]))
      (define its (and (= 1 (length (md:document-children d))) (md:paragraph? (first (md:document-children d))) (string-append* (map words (md:block-inlines (first (md:document-children d)))))))
      (check-equal? (and its (string-normalize-spaces its)) (string-normalize-spaces s) s))))
