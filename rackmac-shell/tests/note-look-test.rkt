#lang racket/base
;; What the formatted view of a note hides and shows for the marks of Markdown (rackmac #963), from the decorations that the Markdown part gives.
(require "isolated.rkt" "support.rkt" "note-looks.rkt" rackunit racket/file racket/list racket/string
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-kind decoration-set->list decoration-spec decoration-to line-look-indent-start line-look? shown-as-content styled-style styled?)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../own-command.rkt" "../workspace.rkt")

(start-shell!)
(define (marks text) (decoration-set->list (formatted-look text)))
;; (cons what-is-written what-shows) for each range that shows as something else, in order; #f for what is hidden.
(define (instead text)
  (for/list ([d (in-list (sort (filter (lambda (d) (eq? (decoration-kind d) 'replace)) (marks text)) < #:key decoration-from))])
    (cons (substring text (decoration-from d) (decoration-to d)) (and (decoration-spec d) (shown-as-content (decoration-spec d))))))
(define (names text) (map (lambda (h) (take h 2)) (headings text)))

(test-case "the line under a heading is hidden, and a dash or two, which may be the start of a list, are not"
  (check-equal? (instead "Title\n-----\n\nWords") '(("-----" . #f)))
  (check-equal? (instead "Title\n===\n") '(("===" . #f)))
  (check-equal? (instead "Title\n-\n") '())
  (check-equal? (names "Title\n-----\n") '((2 "Title")))
  (check-equal? (names "Title\n-\n") '((2 "Title"))))

(test-case "the backslash that ends a line is hidden"
  (check-equal? (instead "One\\\ntwo") '(("\\" . #f)))
  (check-equal? (instead "One\\") '() "at the end of a paragraph it is a backslash"))

(test-case "a sign that is written by its name shows as the sign, also in a heading and its place in the outline"
  (check-equal? (instead "&copy; a &amp; b &#8212; &none;") '(("&copy;" . "\u00A9") ("&amp;" . "&") ("&#8212;" . "\u2014")))
  (check-equal? (instead "`&amp;`") '(("`" . #f) ("`" . #f)) "code is as it is written")
  (check-equal? (instead "a&#10;b") '() "one that would break the line stays as it is written")
  (check-equal? (names "# Q &amp; A") '((1 "Q & A"))))

(test-case "the headings' marks alone give the same headings as the whole look"
  (define text (string-append "# *One* &amp; [two](x.md)\n\n**words** &copy;\n\nTitle\n-----\n\n" "> ## In a quote\n\n### Last ###\n"))
  (check-equal? (headings text) (headings text #:with 'markdown-look))
  (check-equal? (names text) '((1 "One & two") (2 "Title") (3 "Last")))
  (define noted "# One[^a]\n\nWords[^b][^a]\n\n## Two[^b]\n\n[^a]: First\n[^b]: Second\n")
  (check-equal? (headings noted) (headings noted #:with 'markdown-look))
  (check-equal? (names noted) '((1 "One\u00B9") (2 "Two\u00B2"))))

(test-case "each list in a list stands further in, with all lines of its items"
  (define text "- one\n  - two\n    more\n    - three\n- four\n")
  (define in (for*/hash ([d (in-list (marks text))] [l (in-value (decoration-spec d))] #:when (and (line-look? l) (positive? (line-look-indent-start l)))) (values (decoration-from d) (line-look-indent-start l))))
  (define (of words) (hash-ref in (caar (regexp-match-positions (string-append "(?m:^[^\n]*" words ")") text)) 0))
  (check-equal? (map of '("one" "four")) '(0 0))
  (check-true (< 0 (of "two") (of "three")))
  (check-equal? (of "more") (of "two")))

(test-case "a line break that is written as HTML, as in a cell of a table, is a sign, and other HTML stays as it is written (#998)"
  (check-equal? (instead "b<br>c<BR />d <b>e</b>") '(("<br>" . "\u21B5") ("<BR />" . "\u21B5"))))

(test-case "a footnote's mark is a raised number, and so is what begins its words (#963)"
  (check-equal? (instead "A[^b] B[^a] C[^b] D[^none]\n\n[^a]: One\n[^b]: https://example.com\n")
                '(("[^b]" . "¹") ("[^a]" . "²") ("[^b]" . "¹") ("[^a]:" . "²") ("[^b]:" . "¹"))))

(test-case "the words of a block of code have colours by its language, also in a list and over several lines"
  (define (coloured text)
    (sort (for*/list ([d (in-list (marks text))] [spec (in-value (decoration-spec d))] #:when (and (eq? (decoration-kind d) 'mark) (styled? spec) (memq (styled-style spec) '(keyword string))))
            (list (decoration-from d) (styled-style spec) (substring text (decoration-from d) (decoration-to d)))) < #:key first))
  (define (seen text) (map rest (coloured text)))
  (check-equal? (seen "```python\ndef f():\n    return 'a'\n```\n") '((keyword "def") (keyword "return") (string "'a'")))
  (check-equal? (seen "~~~ JS title\r\nlet a = `one\r\ntwo`\r\n~~~\r\n") '((keyword "let") (string "`one") (string "two`")))
  (check-equal? (seen "- a\n\n  ```sql\n  SELECT 1\n  ```\n> ```sql\n> SELECT 'a\n> b'\n> ```\n") '((keyword "SELECT") (string "1") (keyword "SELECT") (string "'a") (string "b'")))
  (check-equal? (seen "```\ndef f\n```\n\n```other\ndef f\n```\n\n    def f\n") '() "none is guessed")
  (check-equal? (seen "```python\n```\n") '())
  (check-equal? (seen "```python\ndef") '((keyword "def")) "one that is not ended yet"))

(test-case "a heading in a quote or a list looks like one, and is not in the outline (#413)"
  (check-equal? (names "# One\n\n> ## Quoted\n\n- ## Listed\n\n## Two\n") '((1 "One") (2 "Two")))
  (define (bold text) (for*/list ([d (in-list (marks text))] [spec (in-value (decoration-spec d))] #:when (and (eq? (decoration-kind d) 'mark) (styled? spec) (not (symbol? (styled-style spec))))) (styled-style spec)))
  (check-equal? (bold "> ## Quoted\n") (bold "## Quoted\n")))

(test-case "a section says itself which words are the states of its headings (#812)"
  (define text "# TODO All\n\n## Hiring {workflow=\"OPEN | | HIRED |\"}\n\n### OPEN Recruiter\n\n### TODO Not a state here\n\n## DONE Other\n")
  (define words
    (for*/list ([d (in-list (sort (marks text) < #:key decoration-from))] [spec (in-value (decoration-spec d))] #:when (and (eq? (decoration-kind d) 'mark) (styled? spec) (eq? (styled-style spec) 'keyword)))
      (substring text (decoration-from d) (decoration-to d))))
  (check-equal? words '("TODO" "OPEN" "DONE")))

(test-case "a copy of the Markdown part carries the kind and the look: a sign that is changed there shows, and Rackmac's own comes back (#1045)"
  (define at (copy-of-shipped! 'markdown))
  (define look.rkt (build-path at "look.rkt"))
  (define source (file->string look.rkt))
  (check-true (string-contains? source "\"\\u2022\""))
  (display-to-file (string-replace source "\"\\u2022\"" "\"\\u2023\"") look.rkt #:exists 'truncate)
  (check-equal? (instead "- one\n") '(("-" . "\u2022")))
  (define-values (manifest hash) (read-part-manifest at))
  (define its (load-part! at #:from 'person #:approval (make-approval hash 'markdown (cons '(replace (part markdown)) (part-manifest-needs manifest)))))
  (check-equal? (instead "- one\n") '(("-" . "\u2023")))
  (define view (open-file! (put! "Copy.md" "- one\n")))
  (check-eq? (document-record-kind (view-record (current-workspace) view)) 'markdown)
  (until "its look" (lambda () (hash-ref (document-record-derived (view-record (current-workspace) view)) 'markdown-look #f)))
  (close-all!)
  (end-part! its)
  (check-equal? (instead "- one\n") '(("-" . "\u2022"))))
