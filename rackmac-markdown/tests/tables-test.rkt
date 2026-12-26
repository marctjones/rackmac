#lang racket/base
;; A pipe table as a grid, and the edits that make it another: what changed and nothing else, on cases by hand and on tables and changes made at random.
(require racket/list racket/string rackunit "../main.rkt" "../tables.rkt")

(define (parse s) (parse-document s #:extensions all-extensions))
(define (table-in doc) (findf table? (document-children doc)))
(define (grid-of s) (table-grid (table-in (parse s))))
(define (changed s grid . alignments)
  (define doc (parse s))
  (apply-edits s (if (null? alignments) (table-grid-edits doc (table-in doc) grid) (table-grid-edits doc (table-in doc) grid #:alignments (first alignments)))))
(define (with s row column words)
  (changed s (for/list ([r (in-list (grid-of s))] [i (in-naturals)]) (if (= i row) (list-set r column words) r))))

(define tea "Before\n\n|  Item | Price|\n|:--|--:|\n| Tea   | 3 |\n|Coffee|4|\n\nAfter\n")

(test-case "the grid"
  (check-equal? (grid-of tea) '(("Item" "Price") ("Tea" "3") ("Coffee" "4")))
  (check-equal? (grid-of "a|b\n-|-\nx \\| y|**b**\nonly\n") '(("a" "b") ("x | y" "**b**") ("only" ""))))

(test-case "only the characters of the cell change"
  (check-equal? (changed tea (grid-of tea)) tea)
  (check-equal? (with tea 1 0 "Green tea") (string-replace tea "| Tea  " "| Green tea  "))
  (check-equal? (with tea 2 1 "") (string-replace tea "|4|" "||"))
  (check-equal? (with (with tea 2 1 "") 2 1 "5") (string-replace tea "|4|" "| 5 |"))
  (check-equal? (with tea 2 0 "a|b") (string-replace tea "|Coffee|" "|a\\|b|"))
  (check-equal? (with tea 2 0 "end\\") (string-replace tea "|Coffee|" "|end\\ |"))
  (check-equal? (with tea 0 0 " two\nlines ") (string-replace tea "Item" "two lines"))
  (let* ([doc (parse tea)] [edits (table-grid-edits doc (table-in doc) '(("Item" "Price") ("Teas" "3") ("Coffee" "4")))])
    (check-equal? (map edit-text edits) '("s") "typing is an insertion")))

(test-case "a row without pipes at its ends is written with them"
  (define bare "a | b\n--|--\n1 | 2 | 3\nx\n")
  (check-equal? (with bare 1 0 "") "a | b\n--|--\n|  | 2 | 3|\nx\n")
  (check-equal? (with bare 2 1 "y") "a | b\n--|--\n1 | 2 | 3\n| x | y |\n"))

(test-case "rows come and go, and the others stay as they were typed"
  (check-equal? (changed tea '(("Item" "Price") ("Tea" "3") ("Milk" "1") ("Coffee" "4"))) (string-replace tea "| 3 |\n" "| 3 |\n| Milk | 1 |\n"))
  (check-equal? (changed tea '(("Item" "Price") ("Coffee" "4"))) (string-replace tea "| Tea   | 3 |\n" ""))
  (check-equal? (changed tea '(("Item" "Price"))) "Before\n\n|  Item | Price|\n|:--|--:|\n\nAfter\n")
  (check-equal? (changed tea '(("Item" "Price") ("Tea" "3") ("Coffee" "4") ("" ""))) (string-replace tea "|Coffee|4|\n" "|Coffee|4|\n|  |  |\n"))
  (check-equal? (changed "|a|\r\n|-|\r\n|b|" '(("a") ("b") ("c"))) "|a|\r\n|-|\r\n|b|\r\n| c |"))

(test-case "columns"
  (check-equal? (changed "|a|b|\n|-|:-:|\n|1|2|\n" '(("a" "n" "b") ("1" "" "2")) '(#f #f center)) "| a | n | b |\n| --- | --- | :-: |\n| 1 |  | 2 |\n"))

(test-case "places"
  (define s "| a \\| b | **c** |\n|--|--|\n|  | d |\n")
  (define t (table-in (parse s)))
  (for ([p (in-list '((0 0 0) (0 0 3) (0 0 5) (0 1 2) (0 1 5) (1 0 0) (1 1 1)))])
    (check-equal? (table-position->place t (apply table-place->position t p)) p))
  (check-equal? (string-ref s (table-place->position t 0 0 4)) #\b)
  (check-false (table-position->place t 20)))

;; Whatever is typed in the cells, the table is still there, says it, and has the lines of the rows that were not touched.
(test-case "tables and changes made at random"
  (define words '("" "a" "two words" "a|b" "\\" "\\|" "a\\" "**b**" "`x|y`" "- item" "# head" "> q" "---" ":-:" "1. x" "[l](u)" "é中" "<br>" "\\\\" "|" "||" "  "))
  (define-syntax-rule (one-of l) (list-ref l (random (length l))))
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (random-seed 963)
    (for ([_ (in-range 3000)])
      (define columns (+ 1 (random 4)))
      (define (raw-row pipes?)
        (define cells (for/list ([_ (in-range columns)]) (regexp-replace* #rx"[|\\]" (one-of words) "x")))
        (define spaced (map (lambda (c) (string-append (one-of '("" " " "  ")) c (one-of '("" " " "   ")))) cells))
        (define inner (string-join spaced "|"))
        (if pipes? (string-append "|" inner "|") inner))
      (define plain? (and (> columns 1) (zero? (random 3))))
      (define source
        (string-append "p\n\n" (raw-row #t) "\n|" (string-append* (make-list columns "-|")) "\n"
                       (string-append* (for/list ([_ (in-range (random 4))]) (string-append (raw-row (not plain?)) "\n"))) "\nq\n"))
      (define doc (parse source))
      (define t (table-in doc))
      (define old (table-grid t))
      (define made
        (case (random 4)
          [(0) (append old (list (for/list ([_ (in-range columns)]) (one-of words))))]
          [(1) (if (> (length old) 1) (let ([i (add1 (random (sub1 (length old))))]) (append (take old i) (drop old (add1 i)))) old)]
          [else (let ([r (random (length old))] [c (random columns)]) (list-set old r (list-set (list-ref old r) c (one-of words))))]))
      (define after (apply-edits source (table-grid-edits doc t made)))
      (define again (table-in (parse after)))
      (check-true (table? again) (format "~s to ~s: ~s" source made after))
      (define got (table-grid again))
      (unless (and (= (length got) (length made)) (andmap (lambda (a b) (and (= (length a) (length b)) (andmap same-cell? a b))) got made))
        (fail (format "~s to ~s: ~s" source made after)))
      (check-true (and (string-prefix? after "p\n\n") (string-suffix? after "\n\nq\n"))))))
