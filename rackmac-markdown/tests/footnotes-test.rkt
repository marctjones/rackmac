#lang racket/base
;; Footnotes in notes (rackmac #963): the marks and their words.
(require rackunit racket/list "../main.rkt" "../footnotes.rkt" (only-in "../headings.rkt" inlines->text))

(define (parse text) (parse-document text #:extensions all-extensions))
(define (seen text) (for/list ([f (in-list (footnotes-all (document-footnotes (parse text))))]) (list (footnote-number f) (footnote-label f) (inlines->text (footnote-words f)))))

(test-case "a mark is an inline of its own, and its words a paragraph's"
  (define doc (parse "One[^1] and [^x y] and [^a](b.md).\n\n[^1]: https://example.com\n"))
  (define marks (filter footnote-ref? (block-inlines (first (document-children doc)))))
  (check-equal? (map (lambda (m) (list (inline-start m) (inline-end m) (footnote-ref-label m))) marks) '((3 7 "1")))
  (check-true (paragraph? (second (document-children doc))))
  (check-equal? (document->markdown doc) "One[^1] and [^x y] and [^a](b.md).\n\n[^1]: https://example.com\n"))

(test-case "without the extension the label is that of a link, as in plain Markdown"
  (check-true (link-ref-def? (last (document-children (parse-document "a [^1]\n\n[^1]: b\n"))))))

(test-case "numbers go by the order of the marks, and the words may stand anywhere"
  (check-equal? (seen "A[^b] B[^a] C[^b] D[^none]\n\n[^a]: First *words*\n[^b]: Second\n  on two lines\n\n[^c]: No mark\n")
                '((1 "b" "Second on two lines") (2 "a" "First words") (3 "c" "No mark")))
  (check-equal? (seen "> - x[^n]\n\n| a[^t] |\n| --- |\n| b |\n\n[^t]: T\n\n[^N]: N\n") '((1 "n" "N") (2 "t" "T")))
  (check-equal? (seen "No [^1] words\n") '()))

(test-case "a mark in the middle of a line begins no words"
  (check-equal? (seen "See [^1]: that is it\n") '())
  (define-values (before notes) (paragraph-parts (block-inlines (first (document-children (parse "Text\n[^1]: a\n[^2]:\n"))))))
  (check-equal? (list (inlines->text before) (map (lambda (n) (cons (footnote-ref-label (car n)) (inlines->text (cdr n)))) notes)) '("Text" (("1" . "a") ("2" . "")))))

(test-case "reading again after an edit gives what reading all of it gives"
  (define old "One[^1]\n\n[^1]: a b\n\nEnd\n")
  (define memo (make-parse-memo #:extensions all-extensions))
  (define-values (doc _r) (reparse #f "" old (edit 0 0 old) memo))
  (define new "One[^1]\n\n[^2]: a b\n\nEnd\n")
  (define-values (again _r2) (reparse doc old new (edit 11 12 "2") memo))
  (check-equal? again (parse new)))
