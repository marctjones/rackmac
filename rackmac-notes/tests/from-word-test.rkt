#lang racket/base
;; A Word document as a note (rackmac #613).
(require rackunit racket/list racket/string (prefix-in md: "../../rackmac-markdown/main.rkt") (only-in "../../rackmac-docx/main.rkt" open-docx) "../../rackmac-docx/tests/build.rkt" "../from-word.rkt" "../word.rkt" racket/runtime-path)
(define-runtime-path here ".")

(define (p words #:look [look ""]) (format "<w:p><w:pPr>~a</w:pPr>~a</w:p>" look (if (regexp-match? #rx"^<" words) words (r words))))
(define (r words [look ""]) (format "<w:r><w:rPr>~a</w:rPr><w:t xml:space=\"preserve\">~a</w:t></w:r>" look (string-replace (string-replace words "&" "&amp;") "<" "&lt;")))
(define (note+lost . body) (let-values ([(note lost) (docx->note (open-docx (docx-bytes (string-append* body))))]) (cons note lost)))
(define (note . body) (car (apply note+lost body)))
;; A note that goes to Word and comes back.
(define (there-and-back text)
  (define-values (bytes _missing) (note->docx (md:parse-document text #:extensions md:all-extensions) #:picture (lambda (_) #f)))
  (define-values (note lost) (docx->note (open-docx bytes)))
  (check-equal? lost '())
  note)

;; What a parsed note says, and each letter with its marks.
(define (letters-in blocks)
  (define (walk is marks)
    (append* (for/list ([i (in-list is)])
               (cond [(md:text? i) (for/list ([c (in-string (md:text-value i))]) (cons c marks))]
                     [(md:strong? i) (walk (md:strong-children i) (cons 'b marks))]
                     [(md:emph? i) (walk (md:emph-children i) (cons 'i marks))]
                     [(md:strike? i) (walk (md:strike-children i) (cons 's marks))]
                     [(md:link? i) (walk (md:link-children i) marks)]
                     [else (list (cons i marks))]))))
  (walk (append* (map md:block-inlines blocks)) '()))
(define (words-in blocks) (list->string (map car (letters-in blocks))))

(test-case "a note that was exported to Word comes back as it was"
  (for ([text (list "# One\n\nSome **bold**, *slanted*, ~~struck~~ words and `code`.\n\n## Two\n"
                    "- one\n- two\n  - inner\n  - more\n- three\n"
                    "1. one\n2. two\n\n5) five\n6) six\n"
                    "- [ ] open\n- [x] done\n- [-] not wanted\n- [/] begun\n"
                    "Before.\n\n> A quote.\n>\n> And more.\n\nAfter.\n"
                    "```\n(define x\n  \"``\")\n```\n"
                    "| a | b |\n| --- | ---: |\n| one | 1 |\n| x\\|y | 2<br>3 |\n"
                    "[site](https://example.com/a%20b) and [below](#the-end)\n\n# The end\n"
                    "One\\\ntwo\n\n***\n\nThree\n")])
    (check-equal? (there-and-back text) text)))

(test-case "what would mean something in Markdown is only words"
  (for ([words '("1. not a list" "# not a heading" "- nor this" "> or this" "a * b * c, _d_ and [e](f)" "<b> &amp; `x`" "--- " "snake_case ~~x~~" "[x] y" "____" "#tag" "+ 1")])
    (define back (note (p (r words))))
    (define blocks (md:document-children (md:parse-document back #:extensions md:all-extensions)))
    (check-equal? (length blocks) 1 back)
    (check-true (md:paragraph? (first blocks)) back)
    (check-equal? (words-in blocks) (string-trim words) back))
  (check-equal? (note (p "Name: ________ Date: ____")) "Name: ________ Date: ____\n"))

(test-case "any mixture of bold and italic letters keeps its words, and the marks that Markdown can say"
  (define random-numbers (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator random-numbers])
    (random-seed 613)
    (for ([_ (in-range 1500)])
      (define runs (for/list ([_ (in-range (add1 (random 5)))])
                     (list (list-ref '("a" "bc" " " "d e" "(f)" "g." " h" "i " "*" "_" "1.") (random 11)) (zero? (random 2)) (zero? (random 2)))))
      (define words (string-append* (map first runs)))
      (unless (string=? (string-trim words) "")
        (define back (note (p (string-append* (for/list ([run (in-list runs)]) (r (first run) (string-append (if (second run) "<w:b/>" "") (if (third run) "<w:i/>" ""))))))))
        (define letters (letters-in (md:document-children (md:parse-document back #:extensions md:all-extensions))))
        (check-equal? (list->string (map car letters)) (string-trim words) back)
        (define wanted (append* (for/list ([run (in-list runs)]) (for/list ([c (in-string (first run))]) (cons c (filter values (list (and (second run) 'b) (and (third run) 'i))))))))
        (define kept (dropf-right (dropf wanted (lambda (l) (char=? (car l) #\space))) (lambda (l) (char=? (car l) #\space))))
        ;; one mark inside another may go where it is in the middle of a word; none is made up
        (define one-kind? (or (not (ormap second runs)) (not (ormap third runs))))
        (for ([l (in-list letters)] [w (in-list kept)] #:when (char-alphabetic? (car l)))
          (check-not-false (if one-kind? (equal? (cdr l) (cdr w)) (andmap (lambda (m) (memq m (cdr w))) (cdr l))) (format "~s ~s" back runs)))))))

(test-case "tracked changes are accepted, and what Markdown has no place for is named"
  (check-equal? (note+lost (p (string-append (r "Pay ") "<w:ins w:id=\"1\" w:author=\"A\">" (r "ten") "</w:ins><w:del w:id=\"2\" w:author=\"A\"><w:r><w:delText>two</w:delText></w:r></w:del>" (r " euros."))))
                '("Pay ten euros.\n"))
  (define table
    (string-append "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol w:w=\"900\"/><w:gridCol w:w=\"900\"/></w:tblGrid><w:tr><w:tc><w:tcPr><w:gridSpan w:val=\"2\"/></w:tcPr>" (p "Wide") "</w:tc></w:tr><w:tr><w:tc>"
                   (p "a") "</w:tc><w:tc>" (p "b") "</w:tc></w:tr></w:tbl>"))
  (check-equal? (note+lost table (p "")) '("| Wide |  |\n| --- | --- |\n| a | b |\n" "a merged cell")))

(test-case "hidden words are left out, raised numbers stay raised, and a break is one"
  (check-equal? (note (p (string-append (r "x") (r "2" "<w:vertAlign w:val=\"superscript\"/>") (r "secret" "<w:vanish/>") "<w:r><w:br/></w:r>" (r "y")))) "x\u00B2\\\ny\n"))

(test-case "a document that is all in one monospaced font is no code"
  (define mono "<w:rFonts w:ascii=\"Courier New\"/>")
  (check-equal? (note (p (r "All of it." mono))) "All of it.\n")
  (check-equal? (note (p "Words that are longer than the code.") (p (r "x = 1" mono)) (p (r "y = 2" mono))) "Words that are longer than the code.\n\n```\nx = 1\ny = 2\n```\n"))

(test-case "a number that Markdown cannot write is there in words"
  (define back (car (let-values ([(note _) (docx->note (open-docx (build-path here "../../rackmac-docx/tests/corpus/pandoc-contract.docx")))]) (list note))))
  (check-regexp-match #rx"\n   \\(?a[.)] business plans" back)
  (check-regexp-match #rx"\n1[.] [*][*]" back)
  (check-regexp-match #rx"\n## Section 2[.]02 Renewal\n" back)
  (check-regexp-match #rx"\n\u00B9 The Effective Date" back))
