#lang racket/base
;; A note as a Word document (rackmac #613, #902), read back with rackmac-docx.
(require rackunit racket/list racket/string (prefix-in md: "../../rackmac-markdown/main.rkt")
         (only-in "../../rackmac-docx/main.rkt" all-paragraphs docx-body docx-numbering-labels docx-pkg [document-text its-text] open-docx) (only-in "../../rackmac-docx/package.rkt" package-names package-ref part-rels rel-mode rel-target)
         (only-in "../../rackmac-docx/xml.rkt" bytes->xdoc x-attr x-elements x-name x-text xdoc-root) "../word.rkt")

;; without the end of its last line
(define (document-text d) (string-trim (its-text d) "\n" #:left? #f))
(define dot (word-picture #"\211PNG\r\n\32\nnot really" 960 480))
(define (made text #:drawn [drawn (lambda (_b) #f)] #:title [title #f])
  (define-values (bytes missing) (note->docx (md:parse-document text #:extensions md:all-extensions) #:title title #:drawn drawn #:picture (lambda (t) (and (string=? t "dot.png") dot))))
  (values (open-docx bytes) missing))
(define (word text) (let-values ([(d _m) (made text)]) d))
(define (part-tree d name) (xdoc-root (bytes->xdoc (package-ref (docx-pkg d) name))))
(define (all-named e name) (append (if (eq? (x-name e) name) (list e) '()) (append-map (lambda (k) (all-named k name)) (x-elements e))))
(define (in-body text name) (all-named (part-tree (word text) "word/document.xml") name))
(define (its-val e) (x-attr e 'w:val))
(define (styles-of text) (map its-val (in-body text 'w:pStyle)))
(define (words-of text) (string-join (map x-text (in-body text 'w:t)) "|"))

(test-case "headings have Word's own styles, and the marks of a note are not in it"
  (check-equal? (styles-of "# One\n\n## Two\n\n###### Six\n") '("Heading1" "Heading2" "Heading6"))
  (check-equal? (document-text (word "# One\n\nSome **bold** and *slanted* `words`.\n")) "One\nSome bold and slanted words.")
  (check-equal? (length (in-body "**a** *b* ~~c~~" 'w:b)) 1)
  (check-equal? (length (in-body "**a** *b* ~~c~~" 'w:strike)) 1)
  (check-equal? (map its-val (in-body "`x`" 'w:rStyle)) '("CodeLetters")))

(define (labels text)
  (define d (word text))
  (define its (docx-numbering-labels d))
  (length (hash-keys its)))
(test-case "lists are Word's: each numbered one counts by itself, from where it starts, at its own level"
  (check-equal? (labels "- a\n- b\n\n1. c\n2. d\n") 4)
  (define text "3. c\n4. d\n   1. deep\n\nWords.\n\n1. again\n")
  (define d (word text))
  (define nums (filter (lambda (n) (pair? (all-named n 'w:startOverride))) (all-named (part-tree d "word/numbering.xml") 'w:num)))
  (check-equal? (for/list ([n (in-list nums)]) (its-val (first (all-named n 'w:startOverride)))) '("3" "1" "1"))
  (check-equal? (map its-val (in-body text 'w:ilvl)) '("0" "0" "1" "0"))
  (check-equal? (length (remove-duplicates (map its-val (in-body text 'w:numId)))) 3))
(test-case "there is room between two lists, and none between the items of one"
  (check-equal? (map its-val (in-body "- a\n- b\n\n1. c\n2. d\n" 'w:contextualSpacing)) '("0" "0"))
  (check-equal? (length (in-body "- a\n\n- b\n\n- c\n" 'w:contextualSpacing)) 3))
(test-case "a further paragraph of an item has no mark of its own"
  (check-equal? (length (in-body "- a\n\n  more\n" 'w:numPr)) 1)
  (check-equal? (length (in-body "- a\n\n  more\n" 'w:p)) 2))
(test-case "an item that begins with something else, or has nothing, keeps its mark"
  (for ([text '("- ```\n  x\n  ```\n" "-\n" "- > quoted\n" "- - inner\n")]) (check-true (pair? (in-body text 'w:numPr)) text)))
(test-case "the box of a task stands for its bullet, and after the number of a numbered one"
  (define ids (map its-val (in-body "- [ ] a\n- [x] b\n- c\n" 'w:numId)))
  (check-equal? (length (remove-duplicates ids)) 3)
  (check-equal? (words-of "1. [x] sent\n") "\u2611 |sent"))

(test-case "a table has its cells, its head on every page, and its columns to one side"
  (define text "| a | b |\n|---|--:|\n| 1 | **2** |\n")
  (check-equal? (words-of text) "a|b|1|2")
  (check-equal? (length (in-body text 'w:tblHeader)) 1)
  (check-equal? (map its-val (in-body text 'w:jc)) '("right" "right"))
  (check-equal? (length (in-body text 'w:gridCol)) 2)
  (check-equal? (words-of "| a |\n|---|\n| x<br>y |\n") "a|x|y"))
(test-case "more columns than Word takes are lines of text"
  (define wide (string-append "|" (string-append* (make-list 70 "a|")) "\n|" (string-append* (make-list 70 "-|")) "\n"))
  (check-equal? (in-body wide 'w:tbl) '())
  (check-equal? (styles-of wide) '("Code")))
(test-case "two tables stay two, and the last thing is a paragraph"
  (define body (first (in-body "| a |\n|---|\n\n| b |\n|---|\n" 'w:body)))
  (check-equal? (map x-name (x-elements body)) '(w:tbl w:p w:tbl w:p w:sectPr)))

(test-case "addresses of the web are links, and those of files are only their words"
  (define d (word "[one](https://example.com/a b) [two](other.md) [[Third note]] <https://example.com/a>\n"))
  (define outside (for/list ([r (in-list (part-rels (docx-pkg d) "word/document.xml"))] #:when (rel-mode r)) (rel-target r)))
  (check-equal? (sort outside string<?) '("https://example.com/a"))
  (check-true (string-contains? (document-text d) "two Third note"))
  (check-equal? (web-address "https://example.com/\u00E9 x%") "https://example.com/%C3%A9%20x%25")
  (check-equal? (web-address "mailto:ann@example.com?subject=Hi there") "mailto:ann@example.com?subject=Hi%20there")
  (for ([no '("file:///etc/passwd" "javascript:alert(1)" "https://" "http://a b/" "mailto:" "\\\\server\\share" "")]) (check-false (web-address no) no)))
(test-case "a link to a heading leads there, and one to none is only words"
  (define text "[down](#what-is-left) [[#What is left?]] [no](#nothing)\n\n# What is left?\n")
  (define mark (x-attr (first (in-body text 'w:bookmarkStart)) 'w:name))
  (check-equal? (map (lambda (l) (x-attr l 'w:anchor)) (in-body text 'w:hyperlink)) (list mark mark)))

(test-case "a picture is in the file once, no wider than the page; one that is not there is named"
  (define-values (d missing) (made "![A dot](dot.png) ![](dot.png)\n\n![Gone](gone.png)\n\n![Far](https://example.com/far.png)\n"))
  (check-equal? missing '("gone.png"))
  (check-equal? (length (filter (lambda (n) (regexp-match? #rx"media/" n)) (package-names (docx-pkg d)))) 1)
  (define root (part-tree d "word/document.xml"))
  (check-equal? (length (all-named root 'w:drawing)) 2)
  (check-equal? (x-attr (first (all-named root 'wp:docPr)) 'descr) "A dot")
  (check-equal? (x-attr (first (all-named root 'wp:extent)) 'cx) (number->string (* 635 (- 12240 2880))))
  (check-equal? (x-attr (first (all-named root 'wp:extent)) 'cy) (number->string (* 635 1/2 (- 12240 2880))))
  (check-true (string-contains? (string-append* (map x-text (all-named root 'w:t))) "[Picture: Gone]")))
(test-case "what is drawn stands for its block, and so does the reason that nothing is"
  (define-values (d _m) (made "```chart\nkind: bar\n```\n" #:drawn (lambda (b) (and (md:code-block? b) (cons dot "Sales")))))
  (check-equal? (length (all-named (part-tree d "word/document.xml") 'w:drawing)) 1)
  (define-values (none _n) (made "```chart\n```\n" #:drawn (lambda (_b) "There is no table.")))
  (check-equal? (document-text none) "There is no table."))

(test-case "code keeps its lines and blanks; HTML is there as it is written, and comments are not"
  (check-equal? (document-text (word "```racket\n(a\n  b)\n```\n")) "(a\n  b)")
  (check-equal? (document-text (word "<div>x</div>\n\n<!-- hidden -->\n\nseen <!-- not --> too\n")) "<div>x</div>\nseen  too"))
(test-case "the fields at the top give the title, and are not in the text"
  (define-values (d _m) (made "---\ntitle: The plan\n---\nWords.\n" #:title "file"))
  (check-equal? (document-text d) "Words.")
  (check-equal? (map x-text (all-named (part-tree d "docProps/core.xml") 'dc:title)) '("The plan")))
(test-case "a note with nothing in it, or very deep, or with signs that XML has not, gives a document"
  (check-equal? (document-text (word "")) "")
  (check-equal? (document-text (word "a\u0001b\uFFFEc\n")) "abc")
  (check-equal? (document-text (word (string-append (make-string 200 #\>) " deep\n"))) "deep")
  (define nested (string-append* (for/list ([n 14]) (string-append (make-string (* 2 n) #\space) "- x\n"))))
  (check-equal? (last (map its-val (in-body nested 'w:ilvl))) "8"))
