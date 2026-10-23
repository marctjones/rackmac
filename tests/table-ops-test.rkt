#lang racket/base
;; Operations on a table (rackmac/table/ops.rkt, docs/TABULAR-MODE-DESIGN.md §2.4, §5.4, §5.7): every
;; operation and its inverse, merges under every row and column operation, the column map, the header,
;; sorting, split and merge columns. Then the properties: random tables, random operation sequences.
(require rackunit racket/list racket/string
         "../rackmac/table/model.rkt" "../rackmac/table/ops.rkt" "table-helpers.rkt")

;; Applies the operation, then checks that its inverse gives back the same table, and that redoing it gives
;; back the changed one. Leaves the table as it was; returns nothing useful.
(define (check-round-trip t o)
  (define before (table-snapshot t))
  (define-values (inv ch) (apply-op! t o))
  (check-equal? (table-problems t) '())
  (define after (table-snapshot t))
  (define-values (redo ch2) (apply-op! t inv))
  (check-equal? (table-snapshot t) before)
  (check-equal? (table-problems t) '())
  (define-values (inv2 ch3) (apply-op! t redo))
  (check-equal? (table-snapshot t) after)
  (apply-op! t inv2)
  (check-equal? (table-snapshot t) before))

(define (merges-of t) (map (lambda (m) (list (merge-row m) (merge-col m) (merge-row-span m) (merge-col-span m)))
                           (table-merges t)))

;; ---- cells --------------------------------------------------------------------------------------

(test-case "setting a cell keeps its flags and extra, marks only its row edited, and undo puts the old row back"
  (define u (toy-table (list '("a" "b") '("c" "d") '("e" "f"))))
  (define r0 (table-row u 0))
  (define r1 (table-row u 1))
  (define r2 (table-row u 2))
  (define inv (check-round-trip u (op:set-cells u '((1 0 "z")))))
  (define-values (undo ch) (apply-op! u (op:set-cells u '((1 0 "z")))))
  (check-equal? (table-row-texts u 1) '("z" "d"))
  (check-eq? (table-row u 0) r0)
  (check-eq? (table-row u 2) r2)
  (check-true (row-edited? (table-row u 1)))
  (check-eq? (row-src (table-row u 1)) (row-src r1))
  (check-equal? (list (row-start (table-row u 1)) (row-end (table-row u 1)) (row-term (table-row u 1)))
                (list (row-start r1) (row-end r1) (row-term r1)))
  (check-equal? (cell-extra (table-cell u 1 0)) (cons "c" "c"))   ; the token stays, the text moved on
  (check-equal? (cell-extra (table-cell u 1 1)) (cons "d" "d"))
  (apply-op! u undo)
  (check-eq? (table-row u 1) r1)
  (check-false (row-edited? (table-row u 1))))

(test-case "a cell given whole replaces the cell; several cells of a row are one change"
  (define t (toy-table '(("a" "b") ("c" "d"))))
  (define c (make-cell "H" #:column-header? #t))
  (define inv (check-round-trip t (op:set-cells t (list (list 0 0 c) (list 0 1 "q")))))
  (define-values (u ch) (apply-op! t (op:set-cells t (list (list 0 0 c) (list 0 1 "q")))))
  (check-true (cell-column-header? (table-cell t 0 0)))
  (check-equal? (table-row-texts t 0) '("H" "q"))
  (check-equal? (change-rows ch) '(0 . 1))
  (check-equal? (change-cols ch) '(0 . 2))
  (check-exn exn:fail:contract? (lambda () (op:set-cells t '((0 0 5)))))
  (check-exn exn:fail:contract? (lambda () (op:set-cells t '((5 0 "x"))))))

(test-case "a ragged row reads empty past its end, and setting a cell past it pads the row"
  (define t (make-table #:rows (list (vector (make-cell "a")) (vector (make-cell "b") (make-cell "c") (make-cell "d")))
                        #:columns 3))
  (check-equal? (table-texts t) '(("a" "" "") ("b" "c" "d")))
  (check-round-trip t (op:set-cells t '((0 2 "z"))))
  (define-values (u ch) (apply-op! t (op:set-cells t '((0 2 "z")))))
  (check-equal? (table-row-texts t 0) '("a" "" "z")))

;; ---- rows ---------------------------------------------------------------------------------------

(test-case "insert, delete and move rows, each with its inverse"
  (define t (toy-table '(("a") ("b") ("c") ("d"))))
  (check-round-trip t (op:insert-rows t 2 2 #:texts '(("x") ("y"))))
  (define-values (u1 c1) (apply-op! t (op:insert-rows t 2 2 #:texts '(("x") ("y")))))
  (check-equal? (table-texts t) '(("a") ("b") ("x") ("y") ("c") ("d")))
  (check-round-trip t (op:delete-rows t 1 3))
  (define-values (u2 c2) (apply-op! t (op:delete-rows t 1 3)))
  (check-equal? (table-texts t) '(("a") ("c") ("d")))
  (check-round-trip t (op:move-rows t 0 1 2))
  (define-values (u3 c3) (apply-op! t (op:move-rows t 0 1 2)))
  (check-equal? (table-texts t) '(("c") ("d") ("a")))
  (define-values (u4 c4) (apply-op! t (op:move-rows t 1 2 0)))
  (check-equal? (table-texts t) '(("d") ("a") ("c")))
  (check-true (op-empty? (op:move-rows t 1 1 1)))
  (check-exn exn:fail:contract? (lambda () (op:delete-rows t 2 2)))
  (check-exn exn:fail:contract? (lambda () (op:insert-rows t 4 1))))

(test-case "rows that no operation touched keep their slice and terminator, whatever happens around them"
  (define t (toy-table '(("a" "1") ("b" "2") ("c" "3") ("d" "4")) #:terminators '("\n" "\r\n" "\r")))
  (define originals (for/hasheqv ([i 4]) (values (row-id (table-row t i)) (table-row t i))))
  (apply-op! t (op:insert-rows t 1 1))
  (apply-op! t (op:move-rows t 0 2 3))
  (apply-op! t (op:delete-rows t 0 1))
  (apply-op! t (op:sort-rows t '((0 descending))))
  (apply-op! t (op:insert-columns t 1 1))
  (apply-op! t (op:delete-columns t 0 1))
  (apply-op! t (op:move-columns t 0 1 1))
  (for ([i (table-nrows t)])
    (define r (table-row t i))
    (define orig (hash-ref originals (row-id r) #f))
    (when orig (check-eq? r orig)))
  (for ([i (table-nrows t)]) (check-false (row-verbatim? t (table-row t i)))))

(test-case "column operations and sorting by a column parse only the rows they have to"
  (define t (toy-table (for/list ([i 50]) (list (number->string i) "x" "y"))))
  (define (parsed) (for/sum ([i (table-nrows t)]) (if (and (row-src (table-row t i)) (row-cache (table-row t i))) 1 0)))
  (apply-op! t (op:insert-columns t 1 2))
  (apply-op! t (op:delete-columns t 0 1))
  (apply-op! t (op:move-columns t 0 1 2))
  (apply-op! t (op:move-rows t 0 3 10))
  (apply-op! t (op:delete-rows t 5 5))
  (apply-op! t (op:insert-rows t 5 5))
  (apply-op! t (op:set-header-rows t 1))
  (check-equal? (parsed) 0))

(test-case "rows inserted in the header are header rows; below it they are not; deleting trims the header"
  (define t (toy-table '(("h1") ("h2") ("a") ("b")) #:header-rows 2))
  (define u1 (check-round-trip t (op:insert-rows t 1 1)))
  (define-values (u ch) (apply-op! t (op:insert-rows t 1 1)))
  (check-equal? (table-header-rows t) 3)
  (apply-op! t u)
  (define-values (u2 ch2) (apply-op! t (op:insert-rows t 2 1)))
  (check-equal? (table-header-rows t) 2)
  (check-round-trip t (op:delete-rows t 1 2))
  (define-values (u3 ch3) (apply-op! t (op:delete-rows t 1 2)))
  (check-equal? (table-header-rows t) 1)
  (define-values (u4 ch4) (apply-op! t (op:delete-rows t 0 1)))
  (check-equal? (table-header-rows t) 0)
  (check-exn exn:fail:contract? (lambda () (op:set-header-rows t 99))))

(test-case "rows can't be moved into or out of the header"
  (define t (toy-table '(("h") ("a") ("b") ("c")) #:header-rows 1))
  (check-equal? (try-op (lambda () (op:move-rows t 0 1 1))) (refusal "Rows can't be moved into or out of the header."))
  (check-true (refusal? (try-op (lambda () (op:move-rows t 2 1 0)))))
  (check-false (refusal? (try-op (lambda () (op:move-rows t 3 1 1))))))

;; ---- sorting ------------------------------------------------------------------------------------

(test-case "sorting is stable, never moves the header, puts blanks last, and is one step to undo"
  (define t (toy-table '(("ID" "n") ("PRIV-10" "b") ("PRIV-9" "a") ("" "c") ("priv-2" "a") ("PRIV-9" "") ("PRIV-1" "a"))
                       #:header-rows 1))
  (define original (table-texts t))
  (check-round-trip t (op:sort-rows t '((0 ascending))))
  (define-values (u ch) (apply-op! t (op:sort-rows t '((0 ascending)))))
  (check-equal? (map car (table-texts t)) '("ID" "PRIV-1" "priv-2" "PRIV-9" "PRIV-9" "PRIV-10" ""))
  ;; the two PRIV-9 rows kept their order
  (check-equal? (map cadr (table-texts t)) '("n" "a" "a" "a" "" "b" "c"))
  (apply-op! t u)
  (check-equal? (table-texts t) original)
  (define-values (u2 ch2) (apply-op! t (op:sort-rows t '((0 descending)))))
  (check-equal? (map car (table-texts t)) '("ID" "PRIV-10" "PRIV-9" "PRIV-9" "priv-2" "PRIV-1" ""))
  (apply-op! t u2)
  ;; two keys: the second breaks the first's ties
  (define-values (u3 ch3) (apply-op! t (op:sort-rows t '((1 ascending) (0 descending)))))
  (check-equal? (cdr (table-texts t))
                '(("PRIV-9" "a") ("priv-2" "a") ("PRIV-1" "a") ("PRIV-10" "b") ("" "c") ("PRIV-9" "")))
  (check-true (op-empty? (op:sort-rows (toy-table '(("a") ("b"))) '((0 ascending))))))

(test-case "sorting takes the comparison it is given"
  (define t (toy-table '(("b") ("A") ("c"))))
  (define-values (u ch) (apply-op! t (op:sort-rows t '((0 ascending)) #:compare (lambda (a b) (cond [(string<? a b) -1] [(string<? b a) 1] [else 0])))))
  (check-equal? (map car (table-texts t)) '("A" "b" "c")))

(test-case "natural comparison reads digit runs as numbers and ignores case"
  (check-equal? (natural-compare "PRIV-9" "PRIV-10") -1)
  (check-equal? (natural-compare "PRIV-10" "PRIV-9") 1)
  (check-equal? (natural-compare "a" "B") -1)
  (check-equal? (natural-compare "abc" "ABC") 0)
  (check-equal? (natural-compare "x2" "x02") 0)
  (check-equal? (natural-compare "a" "ab") -1)
  (check-equal? (natural-compare "" "a") -1)
  (check-equal? (natural-compare "2 Apples" "10 Apples") -1)
  (check-equal? (natural-compare "file1.txt" "file1.txt") 0)
  (check-equal? (natural-compare "007" "7") 0)
  (check-equal? (natural-compare "123456789012345678901" "123456789012345678902") -1))

;; ---- columns and the column map -----------------------------------------------------------------

(test-case "column operations: insert, delete and move; a deleted column is only hidden and comes back whole"
  (define t (toy-table '(("a" "b" "c") ("d" "e" "f"))))
  (define-values (u1 c1) (apply-op! t (op:insert-columns t 1 1)))
  (check-equal? (table-texts t) '(("a" "" "b" "c") ("d" "" "e" "f")))
  (define-values (u2 c2) (apply-op! t (op:set-cells t '((0 1 "new") (1 1 "NEW")))))
  (check-equal? (table-texts t) '(("a" "new" "b" "c") ("d" "NEW" "e" "f")))
  (check-round-trip t (op:delete-columns t 2 2))
  (define-values (u3 c3) (apply-op! t (op:delete-columns t 2 2)))
  (check-equal? (table-texts t) '(("a" "new") ("d" "NEW")))
  (apply-op! t u3)
  (check-equal? (table-texts t) '(("a" "new" "b" "c") ("d" "NEW" "e" "f")))
  (check-round-trip t (op:move-columns t 0 2 2))
  (define-values (u4 c4) (apply-op! t (op:move-columns t 0 2 2)))
  (check-equal? (table-texts t) '(("b" "c" "a" "new") ("e" "f" "d" "NEW")))
  (check-equal? (map column-id (vector->list (table-columns t))) '(1 2 0 3))
  (check-exn exn:fail:contract? (lambda () (op:delete-columns t 3 2)))
  (check-true (op-empty? (op:move-columns t 1 1 1))))

(test-case "values in an added column go with their rows through sorts, moves and deletes, and come back with undo"
  (define t (toy-table '(("c") ("a") ("b"))))
  (apply-op! t (op:insert-columns t 1 1))
  (apply-op! t (op:set-cells t '((0 1 "third") (1 1 "first") (2 1 "second"))))
  (define-values (u ch) (apply-op! t (op:sort-rows t '((0 ascending)))))
  (check-equal? (table-texts t) '(("a" "first") ("b" "second") ("c" "third")))
  (define-values (ud chd) (apply-op! t (op:delete-rows t 1 1)))
  (apply-op! t ud)
  (check-equal? (table-texts t) '(("a" "first") ("b" "second") ("c" "third")))
  ;; a deleted added column keeps its values hidden in the rows, so undo brings them back
  (define-values (uc chc) (apply-op! t (op:delete-columns t 1 1)))
  (apply-op! t uc)
  (check-equal? (table-texts t) '(("a" "first") ("b" "second") ("c" "third"))))

(test-case "a column's type and other properties change without touching a cell"
  (define t (toy-table '(("a" "b"))))
  (check-eq? (column-type (table-column t 0)) 'text)
  (define before-rows (table-row t 0))
  (check-round-trip t (op:set-column-props t 1 #:type 'date #:date-format "MM/DD/YYYY"))
  (define-values (u ch) (apply-op! t (op:set-column-props t 1 #:type 'date #:date-format "MM/DD/YYYY" #:align 'right)))
  (check-eq? (column-type (table-column t 1)) 'date)
  (check-equal? (column-date-format (table-column t 1)) "MM/DD/YYYY")
  (check-eq? (column-align (table-column t 1)) 'right)
  (check-eq? (column-type (table-column t 0)) 'text)
  (check-eq? (table-row t 0) before-rows)
  (check-false (change-structure? ch))
  (check-equal? (change-cols ch) '(1 . 2)))

(test-case "metadata is set and removed with its inverse"
  (define t (toy-table '(("a")) #:meta (hasheq 'caption "T")))
  (check-round-trip t (op:set-meta t 'caption "U"))
  (check-round-trip t (op:set-meta t 'orientation 'rot_0))
  (check-round-trip t (op:remove-meta t 'caption))
  (check-round-trip t (op:remove-meta t 'nothing))
  (apply-op! t (op:remove-meta t 'caption))
  (check-false (table-meta-ref t 'caption)))

(test-case "split and merge columns are compositions with one inverse"
  (define t (toy-table '(("Name" "Id") ("Smith; John" "1") ("Doe; Jane" "2") ("Cher" "3")) #:header-rows 1))
  (check-round-trip t (op:split-column t 0 "; "))
  (define-values (u ch) (apply-op! t (op:split-column t 0 "; ")))
  (check-equal? (table-texts t) '(("Name 1" "Name 2" "Id") ("Smith" "John" "1") ("Doe" "Jane" "2") ("Cher" "" "3")))
  (check-equal? (change-kind ch) 'split-column)
  (check-round-trip t (op:merge-columns t '(0 1) "; "))
  (define-values (u2 ch2) (apply-op! t (op:merge-columns t '(0 1) " ")))
  (check-equal? (table-texts t) '(("Name 1 Name 2" "Id") ("Smith John" "1") ("Doe Jane" "2") ("Cher " "3")))
  (apply-op! t u2)
  (define-values (u3 ch3) (apply-op! t (op:merge-columns t '(0 1) "; " #:keep? #t)))
  (check-equal? (table-ncols t) 3)
  (check-equal? (table-row-texts t 1) '("Smith; John" "John" "1"))
  (apply-op! t u3)
  (apply-op! t u)
  ;; splitting at every separator makes as many columns as the widest row needs
  (define w (toy-table '(("a-b-c" "x") ("d" "y") ("e-f" "z"))))
  (define-values (u4 ch4) (apply-op! w (op:split-column w 0 "-" #:all? #t)))
  (check-equal? (table-texts w) '(("a" "b" "c" "x") ("d" "" "" "y") ("e" "f" "" "z")))
  (check-exn exn:fail:table-refused? (lambda () (op:split-column w 0 "")))
  ;; first occurrence only
  (define f (toy-table '(("a-b-c" "x"))))
  (apply-op! f (op:split-column f 0 "-"))
  (check-equal? (table-texts f) '(("a" "b-c" "x"))))

(test-case "splitting then merging with the same separator gives back the body of the column"
  (define t (toy-table '(("Smith; John") ("Doe; Jane") ("Cher; ") ("x; y; z"))))
  (define before (table-texts t))
  (apply-op! t (op:split-column t 0 "; "))
  (apply-op! t (op:merge-columns t '(0 1) "; "))
  (check-equal? (table-texts t) before))

;; ---- merges (§5.7) ------------------------------------------------------------------------------

(define (grid rows cols) (for/list ([r rows]) (for/list ([c cols]) (format "~a~a" r c))))

(test-case "inserting rows next to a merge shifts it, inside it extends it; the inverse restores it"
  (define (fresh) (toy-table (grid 4 3) #:merges (list (merge 1 0 2 2))))
  (define t (fresh))
  (check-round-trip t (op:insert-rows t 0 1))
  (check-equal? (begin (apply-op! t (op:insert-rows t 0 1)) (merges-of t)) '((2 0 2 2)))
  (define u (fresh))
  (apply-op! u (op:insert-rows u 1 1))      ; at the merge's first row: it moves down
  (check-equal? (merges-of u) '((2 0 2 2)))
  (define v (fresh))
  (check-round-trip v (op:insert-rows v 2 2))
  (apply-op! v (op:insert-rows v 2 2))      ; inside it: it grows
  (check-equal? (merges-of v) '((1 0 4 2)))
  (define w (fresh))
  (apply-op! w (op:insert-rows w 3 1))      ; just below it: it stays
  (check-equal? (merges-of w) '((1 0 2 2))))

(test-case "inserting columns next to a merge shifts it, inside it extends it"
  (define (fresh) (toy-table (grid 3 4) #:merges (list (merge 0 1 2 2))))
  (define t (fresh))
  (check-round-trip t (op:insert-columns t 0 1))
  (apply-op! t (op:insert-columns t 0 1))
  (check-equal? (merges-of t) '((0 2 2 2)))
  (define u (fresh))
  (apply-op! u (op:insert-columns u 2 1))
  (check-equal? (merges-of u) '((0 1 2 3)))
  (define v (fresh))
  (apply-op! v (op:insert-columns v 3 2))
  (check-equal? (merges-of v) '((0 1 2 2))))

(test-case "deleting rows shrinks a merge; deleting its first row moves its text to the next row it covers"
  (define (fresh)
    (toy-table (list '("a" "b" "c") (list "d" "e" "f") '("g" "h" "i") '("j" "k" "l"))
               #:merges (list (merge 1 0 3 2))))
  (define t (fresh))
  (check-round-trip t (op:delete-rows t 2 1))
  (apply-op! t (op:delete-rows t 2 1))                        ; the middle: one row less
  (check-equal? (merges-of t) '((1 0 2 2)))
  (define u (fresh))
  (check-round-trip u (op:delete-rows u 1 1))
  (apply-op! u (op:delete-rows u 1 1))                        ; the first: the text moves down
  (check-equal? (merges-of u) '((1 0 2 2)))
  (check-equal? (table-row-texts u 1) '("d" "h" "i"))        ; "d" was the merge's cell; "g" went with the row
  (check-equal? (table-cell-text u 1 0) "d")
  (define v (fresh))
  (apply-op! v (op:delete-rows v 1 2))                        ; the first two: one row of it is left
  (check-equal? (merges-of v) '((1 0 1 2)))
  (check-equal? (table-row-texts v 1) '("d" "k" "l"))
  (define w (fresh))
  (check-round-trip w (op:delete-rows w 1 3))
  (apply-op! w (op:delete-rows w 1 3))                        ; all of it
  (check-equal? (merges-of w) '())
  (define x (fresh))
  (apply-op! x (op:delete-rows x 0 1))                        ; above it: it moves up
  (check-equal? (merges-of x) '((0 0 3 2)))
  (define y (fresh))
  (apply-op! y (op:delete-rows y 3 1))                        ; its last row
  (check-equal? (merges-of y) '((1 0 2 2))))

(test-case "deleting columns shrinks a merge; deleting its first column moves its text right"
  (define (fresh)
    (toy-table (list '("a" "b" "c" "d") '("e" "f" "g" "h") '("i" "j" "k" "l"))
               #:merges (list (merge 1 1 2 3))))
  (define t (fresh))
  (check-round-trip t (op:delete-columns t 1 1))
  (apply-op! t (op:delete-columns t 1 1))
  (check-equal? (merges-of t) '((1 1 2 2)))
  (check-equal? (table-row-texts t 1) '("e" "f" "h"))         ; "f" is the merge's cell; "g" went with its column
  (check-equal? (table-cell-text t 1 1) "f")
  (define u (fresh))
  (apply-op! u (op:delete-columns u 0 2))                     ; the merge's first column goes: its text moves right
  (check-equal? (merges-of u) '((1 0 2 2)))
  (check-equal? (table-cell-text u 1 0) "f")
  (define v (fresh))
  (apply-op! v (op:delete-columns v 1 3))
  (check-equal? (merges-of v) '())
  (define w (fresh))
  (apply-op! w (op:delete-columns w 0 1))
  (check-equal? (merges-of w) '((1 0 2 3))))

(test-case "a merge left over one slot is no merge, and its text is where it was"
  (define t (toy-table '(("a" "b") ("c" "d")) #:merges (list (merge 0 0 1 2))))
  (define-values (u ch) (apply-op! t (op:delete-columns t 1 1)))
  (check-equal? (merges-of t) '())
  (check-equal? (table-texts t) '(("a") ("c")))
  (apply-op! t u)
  (check-equal? (merges-of t) '((0 0 1 2))))

(test-case "a sort or a move can't go through a cell merged across rows, and says so"
  (define t (toy-table (grid 5 2) #:merges (list (merge 1 0 2 1))))
  (check-true (refusal? (try-op (lambda () (op:sort-rows t '((0 descending)))))))
  (check-true (refusal? (try-op (lambda () (op:move-rows t 0 2 3)))))
  (check-true (refusal? (try-op (lambda () (op:move-rows t 3 1 0)))))
  (check-false (refusal? (try-op (lambda () (op:move-rows t 3 1 4)))) )
  (check-exn #rx"merged across rows" (lambda () (op:sort-rows t '((0 descending)))))
  (define u (toy-table (grid 3 3) #:merges (list (merge 0 0 1 2))))
  (check-true (refusal? (try-op (lambda () (op:move-columns u 0 1 2)))))
  (check-false (refusal? (try-op (lambda () (op:move-columns u 2 1 2))))))

(test-case "a merge of one row goes with its row when rows are sorted or moved"
  (define t (toy-table '(("b" "1" "x") ("a" "2" "y") ("c" "3" "z")) #:merges (list (merge 0 1 1 2))))
  (check-round-trip t (op:sort-rows t '((0 ascending))))
  (apply-op! t (op:sort-rows t '((0 ascending))))
  (check-equal? (map car (table-texts t)) '("a" "b" "c"))
  (check-equal? (merges-of t) '((1 1 1 2)))
  (apply-op! t (op:move-rows t 1 1 2))
  (check-equal? (merges-of t) '((2 1 1 2))))

(test-case "a merge of one column goes with its column when columns are moved"
  (define t (toy-table (grid 3 3) #:merges (list (merge 0 0 2 1))))
  (check-round-trip t (op:move-columns t 0 1 2))
  (apply-op! t (op:move-columns t 0 1 2))
  (check-equal? (merges-of t) '((0 2 2 1))))

(test-case "split and merge columns refuse a column a merge crosses"
  (define t (toy-table (grid 3 3) #:merges (list (merge 0 0 1 2))))
  (check-true (refusal? (try-op (lambda () (op:split-column t 1 "1")))))
  (check-true (refusal? (try-op (lambda () (op:merge-columns t '(1 2) " ")))))
  (check-false (refusal? (try-op (lambda () (op:split-column t 2 "1"))))))

(test-case "set-merges takes sound merges only"
  (define t (toy-table (grid 3 3)))
  (check-round-trip t (op:set-merges t (list (merge 0 0 2 2))))
  (check-exn exn:fail:contract? (lambda () (op:set-merges t (list (merge 2 2 2 2)))))
  (check-exn exn:fail:contract? (lambda () (op:set-merges t (list (merge 0 0 2 2) (merge 1 1 2 2))))))

;; ---- composing ----------------------------------------------------------------------------------

(test-case "composed operations are one step: many cells (Replace All), or steps that follow from each other"
  (define t (toy-table '(("a" "x") ("a" "y") ("b" "a"))))
  (define o (op:compose (list (op:set-cells t '((0 0 "A"))) (op:set-cells t '((1 0 "A") (2 1 "A"))))))
  (define-values (u ch) (apply-op! t o))
  (check-equal? (table-texts t) '(("A" "x") ("A" "y") ("b" "A")))
  (check-equal? (change-rows ch) '(0 . 3))
  (apply-op! t u)
  (check-equal? (table-texts t) '(("a" "x") ("a" "y") ("b" "a")))
  (define s (op:sequence t (list (lambda (c) (op:insert-rows c 0 1))
                                 (lambda (c) (op:set-cells c '((0 0 "first")))))))
  (define before (table-snapshot t))
  (define-values (u2 ch2) (apply-op! t s))
  (check-equal? (table-row-texts t 0) '("first" ""))
  (check-equal? (table-nrows t) 4)
  (apply-op! t u2)
  (check-equal? (table-snapshot t) before)
  (check-true (op-empty? (op:compose '()))))

;; ---- rebasing onto what a save wrote -------------------------------------------------------------

(define (all-verbatim? t) (for/and ([i (table-nrows t)]) (row-verbatim? t (table-row t i))))

(test-case "after a save and a rebase every row is verbatim again, and the next save writes the same bytes"
  (define t (toy-table '(("a" "1" "x") ("b" "2" "y") ("c" "3" "z")) #:terminators '("\r\n" "\n" "\r")))
  (define original-text (let-values ([(text slice) (toy-save t)]) text))
  (check-equal? original-text (source-text (row-src (table-row t 0))))        ; untouched: written as read
  (apply-op! t (op:set-cells t '((1 1 "two"))))
  (apply-op! t (op:insert-columns t 1 1))
  (apply-op! t (op:set-cells t '((0 1 "new") (2 1 "NEW"))))
  (apply-op! t (op:delete-columns t 3 1))
  (apply-op! t (op:sort-rows t '((0 descending))))
  (check-false (all-verbatim? t))
  (define v (table-version t))
  (define content (table-content t))
  (define log-length (length (table-change-log t)))
  (define text (toy-rebase! t))
  (check-equal? text "c,NEW,3\rb,,two\na,new,1\r\n" "each row went out with its own terminator" )
  (check-equal? (table-content t) content)
  (check-equal? (table-version t) v)
  (check-equal? (length (table-change-log t)) log-length)
  (check-true (all-verbatim? t))
  (check-false (for/or ([i (table-nrows t)]) (row-edited? (table-row t i))))
  (let-values ([(again slice) (toy-save t)]) (check-equal? again text))
  (check-equal? (map row-term (for/list ([i 3]) (table-row t i))) '("\r" "\n" "\r\n"))
  ;; an edit after the rebase makes only its row unverbatim
  (apply-op! t (op:set-cells t '((1 0 "B"))))
  (check-equal? (for/list ([i 3]) (row-verbatim? t (table-row t i))) '(#t #f #t))
  (let-values ([(again slice) (toy-save t)]) (check-equal? again "c,NEW,3\rB,,two\na,new,1\r\n")))

(test-case "a column operation after a rebase makes the rows unverbatim, and its undo makes them verbatim again"
  (define t (toy-table '(("a" "b") ("c" "d"))))
  (toy-rebase! t)
  (define-values (undo ch) (apply-op! t (op:delete-columns t 0 1)))
  (check-false (all-verbatim? t))
  (apply-op! t undo)
  (check-true (all-verbatim? t)))

(test-case "undo reaches back across a rebase: edits, rows, and columns inserted, deleted and moved before it"
  (define t (toy-table '(("a" "b" "c") ("d" "e" "f") ("g" "h" "i")) #:header-rows 1))
  (define initial (table-content t))
  (define stack '())
  (define (do! o) (define-values (u c) (apply-op! t o)) (set! stack (cons (cons u (table-content t)) stack)))
  (do! (op:delete-columns t 1 1))                           ; "b" is out of the table, undo can bring it back
  (do! (op:insert-columns t 0 1))
  (do! (op:set-cells t '((1 0 "new") (2 0 "NEW") (1 1 "A"))))
  (do! (op:move-columns t 0 1 2))
  (do! (op:delete-rows t 2 1))
  (do! (op:sort-rows t '((0 descending))))
  (define content (table-content t))
  (define hidden-before (row-extras (table-row t 0)))
  (toy-rebase! t)
  (check-equal? (table-content t) content)
  ;; the deleted column's cells were carried over; the text just written does not have them
  (check-equal? (for/sum ([i (table-nrows t)]) (hash-count (row-extras (table-row t i)))) 2)
  (define-values (u7 c7) (apply-op! t (op:set-cells t '((1 0 "after")))))
  (set! stack (cons (cons u7 (table-content t)) stack))
  ;; undo it all, checking each state against the one that was current when its operation was done
  (define states (map cdr stack))
  (for ([entry (in-list stack)] [prev (in-list (append (cdr states) (list initial)))])
    (apply-op! t (car entry))
    (check-equal? (table-content t) prev)
    (check-equal? (table-problems t) '()))
  (check-equal? (table-content t) initial)
  (check-equal? (table-texts t) '(("a" "b" "c") ("d" "e" "f") ("g" "h" "i")))
  (check-false (all-verbatim? t) "the rebased rows were written with the columns of that time, not these three"))

(test-case "rows that undo brings back from before a rebase still write as their own slices"
  (define t (toy-table '(("a" "1") ("b" "2") ("c" "3"))))
  (define-values (undo ch) (apply-op! t (op:delete-rows t 1 1)))
  (toy-rebase! t)
  (apply-op! t undo)                                   ; row "b" comes back with its old source
  (check-equal? (table-texts t) '(("a" "1") ("b" "2") ("c" "3")))
  (check-true (all-verbatim? t))
  (check-false (eq? (row-src (table-row t 0)) (row-src (table-row t 1))))
  (let-values ([(text slice) (toy-save t)]) (check-equal? text "a,1\nb,2\nc,3\n")))

;; ---- at a million rows --------------------------------------------------------------------------

(test-case "a cell edit in a table of a million rows takes milliseconds, and so do undo and a row insert"
  (define n 1000000)
  (define out (open-output-string))
  (define inits
    (let loop ([i 0] [acc '()] [pos 0])
      (cond [(= i n) (reverse acc)]
            [else
             (define s (format "r~a,PRIV-~a,Open,2026-10-~a" i (modulo i 997) (add1 (modulo i 28))))
             (write-string s out) (write-string "\n" out)
             (loop (add1 i) (cons (cons pos (+ pos (string-length s))) acc) (+ pos (string-length s) 1))])))
  (define src (source (get-output-string out) toy-parse 'toy))
  (define t (make-table #:rows (for/list ([p (in-list inits)]) (lazy-row src (car p) (cdr p) "\n"))
                        #:columns 4))
  (check-equal? (table-nrows t) n)
  (define (median-ms thunk k)
    (define ts (sort (for/list ([i (in-range k)])
                       (define t0 (current-inexact-milliseconds))
                       (thunk i)
                       (- (current-inexact-milliseconds) t0))
                     <))
    (list-ref ts (quotient k 2)))
  (define undo '())
  (define edit-ms (median-ms (lambda (i)
                               (define-values (u c) (apply-op! t (op:set-cells t (list (list (* i 4001) 2 "Closed")))))
                               (set! undo (cons u undo)))
                             200))
  (define undo-ms (median-ms (lambda (i) (apply-op! t (car undo)) (set! undo (cdr undo))) 200))
  (define insert-ms (median-ms (lambda (i) (apply-op! t (op:insert-rows t (quotient n 2) 1))) 20))
  (printf "1M rows: cell edit ~a ms, undo ~a ms, insert row ~a ms (medians)\n"
          (/ (round (* 100 edit-ms)) 100) (/ (round (* 100 undo-ms)) 100) (/ (round (* 100 insert-ms)) 100))
  (check-true (< edit-ms 15.0) (format "cell edit median ~a ms" edit-ms))        ; 5 ms with CI's 3x margin
  (check-true (< undo-ms 15.0) (format "undo median ~a ms" undo-ms))
  (check-true (< insert-ms 100.0) (format "row insert median ~a ms" insert-ms))
  (check-equal? (table-cell-text t 0 2) "Open"))

;; ---- properties ---------------------------------------------------------------------------------

(define (random-merges-for rng N C)
  (if (or (< N 1) (< C 1) (< (* N C) 2))
      '()
      (for/fold ([ms '()]) ([i (in-range (random 4 rng))])
        (define r (random N rng))
        (define c (random C rng))
        (define m (merge r c (add1 (random (min 3 (- N r)) rng)) (add1 (random (min 3 (- C c)) rng))))
        (define cand (cons m ms))
        (if (null? (merge-problems cand N C)) cand ms))))

(define (rand-text rng) (list-ref pool (random (length pool) rng)))

;; A random operation for the table as it is: (values op may-touch-rows). may-touch-rows is #f when the
;; operation can change cells of rows it does not name (anchor moves of a merge, split and merge columns),
;; else the list of row ids it names. (delete-rows and delete-columns on a table with merges say #f: the row
;; a merge's cell moves into is also touched, and the check of untouched rows is skipped for those steps.)
;; Returns #f for the op when the builder refused.
(define (random-op rng t)
  (define N (table-nrows t))
  (define C (table-ncols t))
  (define (row-id-at r) (row-id (table-row t r)))
  (define (pick-block limit) (let* ([n (add1 (random (min 2 limit) rng))] [from (random (add1 (- limit n)) rng)]) (values from n)))
  (define k (random 17 rng))
  (define (with-merges? ) (pair? (table-merges t)))
  (define (build k)
    (case k
      [(0 1 2)
       (if (and (> N 0) (> C 0))
           (let ([entries (for/list ([i (in-range (add1 (random 4 rng)))]) (list (random N rng) (random C rng) (rand-text rng)))])
             (values (op:set-cells t entries) (map (lambda (e) (row-id-at (car e))) entries)))
           (values (op:insert-rows t 0 1) '()))]
      [(3) (values (op:insert-rows t (random (add1 N) rng) (add1 (random 2 rng))
                                   #:texts (if (zero? (random 2 rng)) '() (list (list (rand-text rng) (rand-text rng)))))
                   '())]
      [(4) (if (> N 0)
               (let-values ([(from n) (pick-block N)]) (values (op:delete-rows t from n) (if (with-merges?) #f '())))
               (values (op:insert-rows t 0 1) '()))]
      [(5) (if (> N 1)
               (let-values ([(from n) (pick-block N)]) (values (op:move-rows t from n (random (add1 (- N n)) rng)) '()))
               (values (op:insert-rows t 0 1) '()))]
      [(6) (if (> C 0)
               (values (op:sort-rows t (for/list ([i (in-range (add1 (random 2 rng)))])
                                         (list (random C rng) (if (zero? (random 2 rng)) 'ascending 'descending))))
                       '())
               (values (op:insert-columns t 0 1) '()))]
      [(7) (values (op:insert-columns t (random (add1 C) rng) (add1 (random 2 rng))) '())]
      [(8) (if (> C 0)
               (let-values ([(from n) (pick-block C)]) (values (op:delete-columns t from n) (if (with-merges?) #f '())))
               (values (op:insert-columns t 0 1) '()))]
      [(9) (if (> C 1)
               (let-values ([(from n) (pick-block C)]) (values (op:move-columns t from n (random (add1 (- C n)) rng)) '()))
               (values (op:insert-columns t 0 1) '()))]
      [(10) (values (op:set-header-rows t (random (add1 N) rng)) '())]
      [(11) (if (> C 0)
                (values (op:set-column-props t (random C rng) #:type (list-ref '(text date checkbox choice) (random 4 rng))
                                             #:choices (and (zero? (random 2 rng)) '("Open" "Closed")))
                        '())
                (values (op:insert-columns t 0 1) '()))]
      [(12) (values (op:set-merges t (random-merges-for rng N C)) '())]
      [(13) (values (if (zero? (random 2 rng)) (op:set-meta t 'caption (rand-text rng)) (op:remove-meta t 'caption)) '())]
      [(14) (if (> C 0) (values (op:split-column t (random C rng) (list-ref '("-" " " "1") (random 3 rng)) #:all? (zero? (random 2 rng))) #f)
                (values (op:insert-columns t 0 1) '()))]
      [(15) (if (> C 1)
                (values (op:merge-columns t (list 0 (add1 (random (sub1 C) rng))) "|" #:keep? (zero? (random 2 rng))) #f)
                (values (op:insert-columns t 0 1) '()))]
      [else
       (if (and (> N 0) (> C 0))
           (let ([r (random N rng)])
             (values (op:compose (list (op:set-cells t (list (list r 0 (rand-text rng))))
                                       (op:set-cells t (list (list r (sub1 C) (rand-text rng))))))
                     (list (row-id-at r))))
           (values (op:insert-rows t 0 1) '()))]))
  (with-handlers ([exn:fail:table-refused? (lambda (e) (values #f '()))])
    (build k)))

(define (rows-by-id t) (for/hasheqv ([i (table-nrows t)]) (values (row-id (table-row t i)) (table-row t i))))

;; One random table taken through `steps` random operations; every check of the acceptance list.
(define (run-sequence rng steps stats)
  (define t (random-table rng))
  (define initial (table-content t))
  (define origin (make-hasheqv))   ; id -> every provenance the row has had (a rebase adds one)
  (define (note-provenance!)
    (for ([i (table-nrows t)] #:when (row-src (table-row t i)))
      (define r (table-row t i))
      (hash-update! origin (row-id r) (lambda (l) (cons (list (row-src r) (row-start r) (row-end r) (row-term r)) l)) '())))
  (note-provenance!)
  ;; anchors: one on every cell now, a new one now and then
  (define refs
    (for*/list ([r (table-nrows t)] [c (table-ncols t)]) (make-cell-ref t r c)))
  (define (brute-resolve ref)
    (define loc (cell-ref-locator ref))
    (define r (for/first ([i (table-nrows t)] #:when (eqv? (row-id (table-row t i)) (car (car loc)))) i))
    (define c (for/first ([j (table-ncols t)] #:when (eqv? (column-id (table-column t j)) (cdr (car loc)))) j))
    (cond [(not r) 'row-deleted] [(not c) 'column-deleted]
          [(not (equal? (table-cell-text t r c) (cell-ref-text ref))) 'text-changed]
          [else (cell-pos r c (cdr loc))]))
  (define (check-refs!)
    (for ([ref (in-list refs)])
      (define got (resolve-cell-ref t ref))
      (check-equal? got (brute-resolve ref))
      (hash-update! stats (if (symbol? got) got 'ok) add1 0)))
  (define snaps (list initial))
  (define rebases 0)
  (define undos '())
  (for ([step (in-range steps)])
    (define-values (o touched) (random-op rng t))
    (cond
      [(not o) (hash-update! stats 'refused add1 0)]
      [else
       (hash-update! stats (op-kind o) add1 0)
       (define snap0 (table-snapshot t))
       (define v0 (table-version t))
       (define log0 (length (table-change-log t)))
       (define rows0 (rows-by-id t))
       (define-values (inv ch) (apply-op! t o))
       (define snap1 (table-snapshot t))
       (define rows1 (rows-by-id t))
       (check-equal? (table-problems t) '() (format "after ~a" (op-kind o)))
       (check-true (> (table-version t) v0))
       (check-equal? (length (table-change-log t)) (add1 log0))
       ;; rows nothing named are the very same rows
       (when touched
         (for ([(id r) (in-hash rows1)] #:when (and (hash-has-key? rows0 id) (not (memv id touched))))
           (check-eq? r (hash-ref rows0 id) (format "row ~a changed by ~a" id (op-kind o)))))
       ;; every row that has a source still has the slice it was read with, and a row written as that
       ;; slice says what a fresh serialization says
       (for ([(id r) (in-hash rows1)] #:when (row-src r))
         (check-not-false (member (list (row-src r) (row-start r) (row-end r) (row-term r)) (hash-ref origin id)) "provenance"))
       (for ([i (table-nrows t)] #:when (row-verbatim? t (table-row t i)))
         (check-equal? (toy-slice-text (table-row t i)) (string-join (table-row-texts t i) ",")))
       (check-refs!)
       ;; the inverse gives back the table; redo gives back the change; the log says so
       (define-values (redo ch2) (apply-op! t inv))
       (check-equal? (table-snapshot t) snap0 (format "undo of ~a" (op-kind o)))
       (check-equal? (table-problems t) '())
       (check-true (> (table-version t) (change-to ch)))
       (check-equal? (list (change-from ch2) (change-to ch2)) (list (change-to ch) (table-version t)))
       (check-equal? (table-changes-since t v0) (list ch ch2))
       (define-values (inv2 ch3) (apply-op! t redo))
       (check-equal? (table-snapshot t) snap1 (format "redo of ~a" (op-kind o)))
       (check-refs!)
       (set! snaps (cons (table-content t) snaps))
       (set! undos (cons inv2 undos))
       (when (zero? (random 6 rng))
         (when (and (> (table-nrows t) 0) (> (table-ncols t) 0))
           (set! refs (cons (make-cell-ref t (random (table-nrows t) rng) (random (table-ncols t) rng)) refs))))
       ;; now and then a save, and the rebase onto what it wrote: nothing the table says changes, the
       ;; version stays, every row is verbatim, saving again writes the same bytes, anchors still resolve
       (when (zero? (random 8 rng))
         (define content (table-content t))
         (define v (table-version t))
         (define text (toy-rebase! t))
         (set! rebases (add1 rebases))
         (hash-update! stats 'rebase add1 0)
         (check-equal? (table-content t) content)
         (check-equal? (table-version t) v)
         (check-equal? (table-problems t) '())
         (check-true (for/and ([i (table-nrows t)]) (row-verbatim? t (table-row t i))))
         (let-values ([(again slice) (toy-save t)]) (check-equal? again text))
         (note-provenance!)
         (check-refs!))]))
  ;; undo everything: each state comes back, down to the table we began with; then redo everything
  (define redos
    (for/fold ([redos '()]) ([u (in-list undos)] [snap (in-list (cdr snaps))])
      (define-values (r c) (apply-op! t u))
      (check-equal? (table-content t) snap)
      (cons r redos)))
  (check-equal? (table-content t) initial)
  (check-true (table-equal? t (let ([c (table-copy t)]) c)))
  (for ([r (in-list redos)] [snap (in-list (cdr (reverse snaps)))])
    (define-values (u c) (apply-op! t r))
    (check-equal? (table-content t) snap)))

(test-case "property: random operations on random tables each undo and redo exactly, and keep every promise"
  (define rng (vector->pseudo-random-generator (vector 1 2 3 4 5 6)))
  (define stats (make-hasheq))
  (for ([i (in-range 75)]) (run-sequence rng 150 stats))
  (define applied (for/sum ([(k v) (in-hash stats)] #:unless (memq k '(refused rebase ok row-deleted column-deleted text-changed))) v))
  (printf "table-ops property run: ~a operations applied, ~a refused; anchors ok ~a, row-deleted ~a, column-deleted ~a, text-changed ~a\n"
          applied (hash-ref stats 'refused 0) (hash-ref stats 'ok 0) (hash-ref stats 'row-deleted 0)
          (hash-ref stats 'column-deleted 0) (hash-ref stats 'text-changed 0))
  (check-true (>= applied 10000))
  ;; every kind of operation was exercised, refusals happened, and anchors saw every outcome
  (for ([k '(set-cells insert-rows delete-rows move-rows sort-rows insert-columns delete-columns move-columns
             set-header-rows set-column-props set-merges set-meta remove-meta split-column merge-columns compose)])
    (check-true (> (hash-ref stats k 0) 20) (format "~a was applied ~a times" k (hash-ref stats k 0))))
  (check-true (> (hash-ref stats 'refused 0) 10))
  (check-true (> (hash-ref stats 'rebase 0) 100) "rebases happened")
  (for ([k '(ok row-deleted column-deleted text-changed)])
    (check-true (> (hash-ref stats k 0) 0) (format "anchor outcome ~a" k))))
