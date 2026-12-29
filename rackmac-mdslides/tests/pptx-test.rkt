#lang racket/base
;; A Markdown deck as a PowerPoint file (../pptx.rkt): what is in the package, read back here as the zip file of XML that it is. That Rackmac's own reader of .pptx files draws it is
;; tested in rackmac-shell/tests/note-slides-test.rkt.
(require rackunit file/unzip racket/list racket/port racket/string (only-in xml read-xml/element xml->xexpr)
         "../main.rkt" "../pptx.rkt" "../../rackmac-slides/main.rkt")

(define (made text #:picture [picture (lambda (_) #f)])
  (deck->pptx (view-of text) #:picture picture))
(define (view-of text) (slides-lens-get md-slides-lens (read-md-deck text)))
(define (files its)          ; name -> bytes
  (define all (make-hash))
  (unzip (open-input-bytes (made-pptx-bytes its)) (lambda (name _dir? in . _) (hash-set! all (bytes->string/utf-8 name) (port->bytes in))))
  all)
(define (part all name) (bytes->string/utf-8 (hash-ref all name)))
(define (slide all n) (part all (format "ppt/slides/slide~a.xml" n)))
(define (words xml) (map cadr (regexp-match* #rx"<a:t[^>]*>([^<]*)</a:t>" xml #:match-select values)))
(define (slide-numbers all) (length (filter (lambda (n) (regexp-match? #rx"^ppt/slides/slide[0-9]+[.]xml$" n)) (hash-keys all))))

;; Where a part's relationship leads.
(define (resolved from target)
  (if (string-prefix? target "/")
      (substring target 1)
      (string-join (for/fold ([to '()] #:result (reverse to)) ([p (in-list (append (string-split from "/") (string-split target "/")))]) (if (equal? p "..") (cdr to) (cons p to))) "/")))

(define pandoc
  "---\ntitle: Plans\nslides: true\n---\n\n## First\n\n> - One\n> - Two\n\n::: notes\nSay hello\n:::\n\n## Numbers\n\n| a | b |\n|---|--:|\n| 1 | 2 & 3 |\n\n## Picture\n\n![A field](green.png)\n\n![Gone](gone.png)\n")
(define picture (lambda (ref) (and (equal? ref "green.png") (list #"\211PNG\r\n\32\n" 400 200))))

(test-case "every part is XML, and each one that is named is there"
  (define all (files (made pandoc #:picture picture)))
  (for ([(name bytes) (in-hash all)] #:when (regexp-match? #rx"[.](xml|rels)$" name))
    (check-not-exn (lambda () (xml->xexpr (read-xml/element (open-input-bytes (regexp-replace #rx#"^<[?][^>]*>[ \r\n]*" bytes #""))))) name))
  (define types (part all "[Content_Types].xml"))
  (for ([name (in-list (map cadr (regexp-match* #rx"PartName=\"/([^\"]*)\"" types #:match-select values)))]) (check-true (hash-has-key? all name) name))
  (for* ([(name _) (in-hash all)] #:when (regexp-match? #rx"[.]rels$" name)
         [target (in-list (map cadr (regexp-match* #rx"Target=\"([^\"]*)\"" (part all name) #:match-select values)))] #:unless (regexp-match? #rx"^[a-z]+:" target))
    (define from (regexp-replace #rx"_rels/[^/]*$" name ""))
    (check-true (hash-has-key? all (resolved from target)) (format "~a: ~a" name target))))

(test-case "titles, words, a table, notes and what is not there"
  (define its (made pandoc #:picture picture))
  (define all (files its))
  (define first-with (for/first ([n (in-range 1 (add1 (slide-numbers all)))] #:when (member "First" (words (slide all n)))) n))
  (check-not-false first-with)
  (check-equal? (words (slide all first-with)) '("First" "One" "Two"))
  (check-true (for/or ([(name bytes) (in-hash all)]) (and (regexp-match? #rx"notesSlide[0-9]+[.]xml$" name) (regexp-match? #rx#"Say hello" bytes))))
  (check-regexp-match #rx"<a:tbl>" (slide all (add1 first-with)))
  (check-not-false (member "2 &amp; 3" (words (slide all (add1 first-with)))))
  (check-regexp-match #rx"<p:pic>" (slide all (+ 2 first-with)))
  (check-equal? (length (made-pptx-missing its)) (slide-numbers all))
  (check-equal? (list-ref (made-pptx-missing its) (add1 first-with)) '("A picture is not shown: gone.png"))
  (check-equal? (list-ref (made-pptx-steps its) (sub1 first-with)) '((3 1 2)) "the points come one by one"))

(test-case "Marp: separators, colors, and headings that begin slides"
  (define all (files (made "---\nmarp: true\nbackgroundColor: '#123456'\n---\n\n# A\n\n---\n\n<!-- _color: red -->\n# B\n")))
  (check-equal? (slide-numbers all) 2)
  (check-regexp-match #rx"123456" (slide all 1))
  (check-regexp-match #rx"FF0000|ff0000" (slide all 2))
  (check-equal? (slide-numbers (files (made "---\nmarp: true\nheadingDivider: 2\n---\n\n# A\n\n## B\n\ntext\n\n### C\n\n## D\n"))) 3))

(test-case "the addresses of the pictures, and colors"
  (check-equal? (sort (deck-picture-refs (slides-view-deck (view-of pandoc))) string<?) '("gone.png" "green.png"))
  (check-equal? (css-color "#abc") "AABBCC")
  (check-equal? (css-color "rgb(255, 0, 16)") "FF0010")
  (check-equal? (css-color "no such color") #f))
