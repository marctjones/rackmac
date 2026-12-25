#lang racket/base
;; The rows and columns of a changed text back into the document's tables (tables.rkt), through write.rkt as a save does it.
(require racket/list racket/string rackunit "../model.rkt" (only-in "../model.rkt" [cell a-cell]) "../ranges.rkt" "../text.rkt" "../write.rkt" "../xml.rkt" "build.rkt")

(define (p . inside) (string-append "<w:p>" (string-append* inside) "</w:p>"))
(define (r s) (string-append "<w:r><w:t xml:space=\"preserve\">" s "</w:t></w:r>"))
(define (tc s [properties ""]) (string-append "<w:tc><w:tcPr><w:tcW w:w=\"3000\" w:type=\"dxa\"/>" properties "</w:tcPr>" (p (r s)) "</w:tc>"))
(define (tr . cells) (string-append "<w:tr>" (string-append* cells) "</w:tr>"))
(define (table . rows)
  (string-append "<w:tbl><w:tblPr><w:tblW w:w=\"6000\" w:type=\"dxa\"/></w:tblPr><w:tblGrid><w:gridCol w:w=\"3000\"/><w:gridCol w:w=\"3000\"/></w:tblGrid>"
                 (string-append* rows) "</w:tbl>"))
(define (opened . blocks) (open-docx (make-package (doc-xml (string-append* blocks)))))
(define two (table (tr (tc "A") (tc "B")) (tr (tc "C") (tc "D"))))
(define d (opened (p (r "Above")) two (p (r "Below"))))
(define t (docx->text d))

;; A text as its lines: (cons words what-its-break-says).
(define (lines t)
  (define s (word-text-string t))
  (define-values (all _from)
    (for/fold ([all '()] [from 0]) ([c (in-string s)] [i (in-naturals)] #:when (char=? c #\newline))
      (values (cons (cons (substring s from i)
                          (for/hash ([x (in-list (word-text-settings t))] #:when (and (<= (first x) i) (< i (second x)))) (values (third x) (fourth x))))
                    all)
              (add1 i))))
  (reverse all))
(define (text-of lines)
  (define-values (settings _at)
    (for/fold ([settings '()] [at 0]) ([l (in-list lines)])
      (define b (+ at (string-length (car l))))
      (values (append (for/list ([(k v) (in-hash (cdr l))]) (list b (add1 b) k v)) settings) (add1 b))))
  (word-text (string-append* (for/list ([l (in-list lines)]) (string-append (car l) "\n"))) settings))
(define (saved d lines) (docx-with-text d (text-of lines)))
(define (words d) (word-text-string (docx->text d)))
(define (cell id) (cons "" (hash 'ends 'cell 'word-paragraph id)))
(define (the-row said) (cons "" (hash 'ends 'row 'word-row said)))
(define (with-table-said ls key value) (for/list ([l (in-list ls)]) (if (eq? (hash-ref (cdr l) 'ends #f) 'table) (cons (car l) (hash-set (cdr l) key value)) l)))
(define all (lines t))        ; Above A B row C D row table Below
(define (body-table d) (findf tbl? (docx-body d)))
(define (rows-of d) (filter row? (tbl-kids (body-table d))))

(test-case "the breaks say which table, row and columns they are"
  (check-equal? (map car all) '("Above" "A" "B" "" "C" "D" "" "" "Below"))
  (check-equal? (hash-ref (cdr (list-ref all 3)) 'word-row) '(0 0))
  (check-equal? (hash-ref (cdr (list-ref all 6)) 'word-row) '(0 1))
  (check-equal? (hash-ref (cdr (list-ref all 7)) 'word-table) 0)
  (check-equal? (hash-ref (cdr (list-ref all 7)) 'word-columns) '(0 1)))

(test-case "typing in a cell changes that cell alone"
  (define after (saved d (list-set all 1 (cons "A more" (cdr (list-ref all 1))))))
  (check-equal? (words after) "Above\nA more\nB\n\nC\nD\n\n\nBelow\n")
  (check-equal? (second (rows-of after)) (second (rows-of d))))

(test-case "a new row, with words in it, and the old ones as they were"
  (define more (append (take all 4) (list (cons "new" (cdr (cell "cell-1"))) (cell "cell-2") (the-row '(0 0 new))) (drop all 4)))
  (define after (saved d more))
  (check-equal? (words after) "Above\nA\nB\n\nnew\n\n\nC\nD\n\n\nBelow\n")
  (check-equal? (first (rows-of after)) (first (rows-of d)))
  (check-equal? (third (rows-of after)) (second (rows-of d))))

(test-case "a row above the first, and one below the last"
  (define above (append (take all 1) (list (cell "cell-1") (cell "cell-2") (the-row '(0 0 new))) (drop all 1)))
  (check-equal? (words (saved d above)) "Above\n\n\n\nA\nB\n\nC\nD\n\n\nBelow\n")
  (define below (append (take all 7) (list (cell "cell-1") (cell "cell-2") (the-row '(0 1 new))) (drop all 7)))
  (check-equal? (words (saved d below)) "Above\nA\nB\n\nC\nD\n\n\n\n\n\nBelow\n"))

(test-case "a row taken away"
  (define after (saved d (append (take all 1) (drop all 4))))
  (check-equal? (words after) "Above\nC\nD\n\n\nBelow\n")
  (check-equal? (first (rows-of after)) (second (rows-of d))))

(test-case "a column put in, with the widths of all"
  (define wide
    (with-table-said (with-table-said (append (take all 2) (list (cell "cell-1")) (take (drop all 2) 3) (list (cell "cell-2")) (drop all 5))
                                      'word-columns '(0 (new 0) 1))
                     'column-widths '(200 100 100)))
  (define after (saved d wide))
  (check-equal? (words after) "Above\nA\n\nB\n\nC\n\nD\n\n\nBelow\n")
  (define grid (findf (lambda (k) (and (x? k) (eq? (x-name k) 'w:tblGrid))) (tbl-kids (body-table after))))
  (check-equal? (map (lambda (c) (x-attr c 'w:w)) (x-kids grid)) '("3000" "1500" "1500")))

(test-case "a column taken away"
  (define narrow (with-table-said (with-table-said (append (take all 1) (list (list-ref all 2) (list-ref all 3) (list-ref all 5)) (drop all 6)) 'word-columns '(1))
                                  'column-widths '(200)))
  (check-equal? (words (saved d narrow)) "Above\nB\n\nD\n\n\nBelow\n"))

(test-case "a table taken away, and the paragraphs round it as they were"
  (define after (saved d (list (first all) (last all))))
  (check-equal? (words after) "Above\nBelow\n")
  (check-equal? (docx-body after) (filter para? (docx-body d))))

(define new-table
  (list (cons "x" (cdr (cell "cell-1"))) (cell "cell-2") (the-row '(new))
        (cons "" (hash 'ends 'table 'word-table 'new 'word-columns '((new 0) (new 0)) 'column-widths '(300 300)))))
(test-case "a new table between paragraphs"
  (define only (opened (p (r "One")) (p (r "Two"))))
  (define ls (lines (docx->text only)))
  (define after (saved only (append (take ls 1) new-table (drop ls 1))))
  (check-equal? (words after) "One\nx\n\n\n\nTwo\n")
  (check-equal? (words (open-docx (docx->bytes after))) "One\nx\n\n\n\nTwo\n")
  (check-true (tbl? (second (docx-body after)))))

(test-case "a new table with new lines beside it"
  (define only (opened (p (r "One"))))
  (define ls (lines (docx->text only)))
  (define (new-line s) (cons s (hash 'word-paragraph 'new)))
  (check-equal? (words (saved only (append ls new-table (list (new-line "after"))))) "One\nx\n\n\n\nafter\n")
  (check-equal? (words (saved only (append (list (new-line "before")) new-table ls))) "before\nx\n\n\n\nOne\n")
  (check-equal? (words (saved d (append (take all 8) (list (new-line "")) new-table (drop all 8)))) "Above\nA\nB\n\nC\nD\n\n\n\nx\n\n\n\nBelow\n"))

(test-case "a merged cell stays when a row is put in below it"
  (define merged (opened (table (tr "<w:tc><w:tcPr><w:tcW w:w=\"6000\" w:type=\"dxa\"/><w:gridSpan w:val=\"2\"/></w:tcPr>" (p (r "Both")) "</w:tc>") (tr (tc "C") (tc "D"))) (p)))
  (define ls (lines (docx->text merged)))
  (check-equal? (map car ls) '("Both" "" "" "C" "D" "" "" ""))
  (define after (saved merged (append (take ls 3) (list (cell "cell-1") (cell "cell-2") (the-row '(0 1 new))) (drop ls 3))))
  (check-equal? (words after) "Both\n\n\n\n\n\nC\nD\n\n\n\n")
  (check-equal? (first (rows-of after)) (first (rows-of merged))))

(test-case "a mark between two cells stays where it is, and a bookmark that loses one end to a deleted column keeps it beside the other"
  (define marked
    (opened (table (tr (tc "A") "<w:permStart w:id=\"1\" w:edGrp=\"everyone\"/><w:bookmarkStart w:id=\"2\" w:name=\"m\"/>"
                       "<w:tc><w:tcPr/><w:p><w:r><w:t>B</w:t></w:r><w:permEnd w:id=\"1\"/><w:bookmarkEnd w:id=\"2\"/></w:p></w:tc>")
                   (tr (tc "C") (tc "D")))
            (p (r "Below"))))
  ;; the first row as its marks and the first letter of each cell
  (define (said d)
    (let in ([k (first (rows-of d))])
      (cond [(row? k) (append* (map in (row-kids k)))] [(cell? k) (append '(cell) (append* (map in (cell-kids k))))] [(para? k) (append* (map in (para-kids k)))]
            [(and (x? k) (memq (x-name k) '(w:permStart w:permEnd w:bookmarkStart w:bookmarkEnd))) (list (x-name k))] [else '()])))
  (define its (lines (docx->text marked)))
  ;; the breaks of these columns, and the table with them alone
  (define (with-columns columns)
    (define cells (filter (lambda (l) (member (car l) '("A" "B" "C" "D"))) its))
    (define kept (if (equal? columns '(0)) '("A" "C") '("B" "D")))
    (with-table-said (with-table-said (filter (lambda (l) (or (not (memq l cells)) (member (car l) kept))) its) 'word-columns columns) 'column-widths '(200)))
  (check-equal? (said marked) '(cell w:permStart w:bookmarkStart cell w:permEnd w:bookmarkEnd))
  (check-equal? (said (saved marked (with-columns '(1)))) '(w:permStart w:bookmarkStart cell w:permEnd w:bookmarkEnd))
  (check-equal? (said (saved marked (with-columns '(0)))) '(cell w:permStart w:permEnd w:bookmarkStart w:bookmarkEnd)))

(test-case "a range covers what it did when cells are merged, and nothing else"
  (define (mark name id) (x name (list (cons 'w:id id)) '()))
  (define (words id . kids) (para id '() #f kids))
  (define (the-cell . kids) (a-cell '() kids))
  (define (rows . all) (list (tbl '() (for/list ([kids (in-list all)]) (row '() kids)))))
  (define-values (begins ends) (values (mark 'w:permStart "1") (mark 'w:permEnd "1")))
  (define-values (one two) (values (run '() #f (list (x 'w:t '() '("one")))) (run '() #f (list (x 'w:t '() '("two"))))))
  ;; the range is that of the lower cell, or of the one on the right
  (check-equal? (with-whole-ranges (rows (list (the-cell (words "a" one))) (list begins (the-cell (words "b" two ends))))
                                   (rows (list (the-cell (words "a" one) (words "b" two ends))) (list begins (the-cell (words "c")))))
                (rows (list (the-cell (words "a" one) (words "b" begins two ends))) (list (the-cell (words "c")))))
  (check-equal? (with-whole-ranges (rows (list (the-cell (words "a" one)) begins (the-cell (words "b" two ends))))
                                   (rows (list begins (the-cell (words "a" one) (words "b" two ends)))))
                (rows (list (the-cell (words "a" one) (words "b" begins two ends)))))
  ;; an empty cell that is to be filled in
  (check-equal? (with-whole-ranges (rows (list (the-cell (words "a" one))) (list begins (the-cell (words "b" ends))))
                                   (rows (list (the-cell (words "a" one) (words "b" ends))) (list begins (the-cell (words "c")))))
                (rows (list (the-cell (words "a" one) (words "b" begins ends))) (list (the-cell (words "c")))))
  ;; the cell in which it began goes, and the rest of what it covers stays
  (check-equal? (with-whole-ranges (rows (list (the-cell (words "a" begins one)) (the-cell (words "b" two ends)))) (rows (list (the-cell (words "b" two ends)))))
                (rows (list (the-cell (words "b" begins two ends)))))
  ;; what it covers was all in one that goes
  (check-equal? (with-whole-ranges (rows (list begins (the-cell (words "a" one ends)) (the-cell (words "b" two)))) (rows (list begins (the-cell (words "b" two)))))
                (rows (list begins ends (the-cell (words "b" two)))))
  ;; a range that is as it was
  (define same (rows (list (the-cell (words "b" begins two ends)))))
  (check-eq? (first (with-whole-ranges (rows (list (the-cell (words "a" one)) (the-cell (words "b" begins two ends)))) same)) (first same)))
