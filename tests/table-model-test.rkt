#lang racket/base
;; The table model (rackmac/table/model.rkt, docs/TABULAR-MODE-DESIGN.md §2.2-2.3, §2.6): rows with
;; provenance and lazy cells, the column map, cells' flags and extra, merges, the change log, copies,
;; anchors on a cell. Operations are in table-ops-test.rkt.
(require rackunit racket/list
         "../rackmac/table/model.rkt" "../rackmac/table/ops.rkt" "table-helpers.rkt")

(test-case "a table made of lazy rows parses a row only when a cell of it is read"
  (define t (toy-table '(("a" "b") ("c" "d") ("e" "f"))))
  (check-equal? (table-nrows t) 3)
  (check-equal? (table-ncols t) 2)
  (check-false (for/or ([i 3]) (row-cache (table-row t i))))
  (check-equal? (table-cell-text t 1 1) "d")
  (check-true (vector? (row-cache (table-row t 1))))
  (check-false (row-cache (table-row t 0)))
  (check-false (row-cache (table-row t 2)))
  (check-equal? (table-texts t) '(("a" "b") ("c" "d") ("e" "f"))))

(test-case "a row keeps the slice of the source it came from, with its own terminator"
  (define t (toy-table '(("a" "b") ("c" "d") ("e" "f")) #:terminators '("\n" "\r\n" "\r")))
  (check-equal? (for/list ([i 3]) (row-term (table-row t i))) '("\n" "\r\n" "\r"))
  (check-equal? (toy-slice-text (table-row t 1)) "c,d")
  (check-true (row-verbatim? t (table-row t 0)))
  (check-equal? (for/list ([i 3]) (row-verbatim? t (table-row t i))) '(#t #t #t))
  (check-eq? (row-src (table-row t 0)) (row-src (table-row t 2)))
  (check-eq? (source-tag (row-src (table-row t 0))) 'toy))

(test-case "rows given directly have no provenance; ids are the order they were read in"
  (define t (toy-table (list (direct (list "a" (make-cell "b" #:column-header? #t))) '("c" "d"))))
  (check-false (row-src (table-row t 0)))
  (check-false (row-verbatim? t (table-row t 0)))
  (check-true (cell-column-header? (table-cell t 0 1)))
  (check-false (cell-column-header? (table-cell t 0 0)))
  (check-equal? (list (row-id (table-row t 0)) (row-id (table-row t 1))) '(0 1)))

(test-case "a cell has text, three flags and an extra; changing the text keeps the rest"
  (define c (make-cell "x" #:row-header? #t #:row-section? #t #:extra '(bbox 1 2)))
  (check-false (cell-column-header? c))
  (check-true (cell-row-header? c))
  (check-true (cell-row-section? c))
  (define d (cell-with-text c "y"))
  (check-equal? (cell-text d) "y")
  (check-true (cell-row-header? d))
  (check-equal? (cell-extra d) '(bbox 1 2))
  (check-eq? (cell-with-text c "x") c))

(test-case "a slot the row has no cell for reads as the empty cell, and a bad index is an error"
  (define t (make-table #:rows (list (vector (make-cell "a")) (vector)) #:columns 3))
  (check-equal? (table-row-texts t 0) '("a" "" ""))
  (check-equal? (table-row-texts t 1) '("" "" ""))
  (check-exn exn:fail:contract? (lambda () (table-cell t 2 0)))
  (check-exn exn:fail:contract? (lambda () (table-cell t 0 3))))

(test-case "a table's problems are named: header rows, merges outside the grid or overlapping"
  (check-equal? (table-problems (toy-table '(("a" "b") ("c" "d")) #:header-rows 1)) '())
  (check-exn exn:fail:contract? (lambda () (toy-table '(("a" "b")) #:header-rows 2)))
  (check-exn exn:fail:contract? (lambda () (toy-table '(("a" "b") ("c" "d")) #:merges (list (merge 0 0 3 1)))))
  (check-exn exn:fail:contract? (lambda () (toy-table '(("a" "b") ("c" "d")) #:merges (list (merge 0 0 1 1)))))
  (check-exn exn:fail:contract?
             (lambda () (toy-table '(("a" "b" "c") ("d" "e" "f"))
                                   #:merges (list (merge 0 0 2 2) (merge 1 1 1 2)))))
  (check-equal? (merge-problems (list (merge 0 0 1 2) (merge 1 0 1 2)) 2 2) '()))

(test-case "merges are kept in reading order and found by slot"
  (define t (toy-table '(("a" "b" "c") ("d" "e" "f") ("g" "h" "i"))
                       #:merges (list (merge 1 1 2 2) (merge 0 0 1 2))))
  (check-equal? (table-merges t) (list (merge 0 0 1 2) (merge 1 1 2 2)))
  (check-equal? (table-merge-at t 0 1) (merge 0 0 1 2))
  (check-equal? (table-merge-at t 2 2) (merge 1 1 2 2))
  (check-false (table-merge-at t 2 0)))

(test-case "the table keeps its metadata, and equal tables are equal however their cells were parsed"
  (define a (toy-table '(("a" "b") ("c" "d")) #:meta (hasheq 'caption "T")))
  (define b (toy-table '(("a" "b") ("c" "d")) #:meta (hasheq 'caption "T")))
  (check-equal? (table-meta-ref a 'caption) "T")
  (check-false (table-meta-ref a 'dialect))
  (check-equal? (table-meta-ref a 'dialect 'csv) 'csv)
  (table-cell a 0 0)                      ; a has parsed a row, b has not
  (check-false (table-equal? a b))        ; two sources are two sources
  (check-true (table-equal? a a))
  (define c (table-copy a))
  (check-true (table-equal? a c)))

(test-case "a copy changes on its own, and the two never give out the same id"
  (define a (toy-table '(("a" "b") ("c" "d"))))
  (define c (table-copy a))
  (define-values (inv ch) (apply-op! c (op:set-cells c '((0 0 "z")))))
  (check-equal? (table-cell-text a 0 0) "a")
  (check-equal? (table-cell-text c 0 0) "z")
  (check-equal? (table-version a) 0)
  (define-values (i2 c2) (apply-op! c (op:insert-rows c 0 1)))
  (define-values (i3 c3) (apply-op! a (op:insert-rows a 0 1)))
  (check-not-equal? (row-id (table-row c 0)) (row-id (table-row a 0)))
  (check-equal? (row-id (table-row a 1)) 0))

(test-case "the version moves on with every change, undo included, and never goes back"
  (define t (toy-table '(("a" "b") ("c" "d"))))
  (define v0 (table-version t))
  (define-values (inv ch) (apply-op! t (op:set-cells t '((0 0 "z")))))
  (define v1 (table-version t))
  (define-values (redo ch2) (apply-op! t inv))
  (define v2 (table-version t))
  (check-true (< v0 v1 v2))
  (check-equal? (list (change-from ch) (change-to ch)) (list v0 v1))
  (check-equal? (list (change-from ch2) (change-to ch2)) (list v1 v2))
  (check-equal? (map change-kind (table-change-log t)) '(open set-cells undo-set-cells)))

(test-case "the change log says what each change touched, and what happened since a version"
  (define t (toy-table '(("a" "b" "c") ("d" "e" "f") ("g" "h" "i"))))
  (define v0 (table-version t))
  (define-values (i1 c1) (apply-op! t (op:set-cells t '((1 2 "x")))))
  (check-equal? (change-rows c1) '(1 . 2))
  (check-equal? (change-cols c1) '(2 . 3))
  (check-false (change-structure? c1))
  (define v1 (table-version t))
  (define-values (i2 c2) (apply-op! t (op:set-cells t '((2 0 "y") (0 1 "z")))))
  (check-equal? (change-rows c2) '(0 . 3))
  (check-equal? (table-changes-since t v1) (list c2))
  (check-equal? (table-changes-since t v0) (list c1 c2))
  (check-equal? (table-changes-since t (table-version t)) '())
  (check-false (table-changes-since t 9999))
  (define-values (i3 c3) (apply-op! t (op:insert-rows t 1 1)))
  (check-true (change-structure? c3))
  (define-values (rows cols structure?) (change-extent (table-changes-since t v0)))
  (check-equal? rows '(0 . 4))
  (check-equal? cols '(0 . 3))
  (check-true structure?))

(test-case "the log is bounded, and a version older than it asks for a full repaint"
  (define t (toy-table '(("a"))))
  (define v0 (table-version t))
  (for ([i 9000]) (apply-op! t (op:set-cells t (list (list 0 0 (number->string i))))))
  (check-true (<= (length (table-change-log t)) 8192))
  (check-false (table-changes-since t v0))
  (check-equal? (length (table-changes-since t (- (table-version t) 5))) 5))

(test-case "a cell reference names a cell by ids and the text it held; it survives a sort and reports why not"
  (define t (toy-table '(("c" "1") ("a" "2") ("b" "3"))))
  (define ref (make-cell-ref t 1 0 1))
  (check-equal? (cell-ref-locator ref) (cons (cons (row-id (table-row t 1)) (column-id (table-column t 0))) 1))
  (check-equal? (cell-ref-text ref) "a")
  (check-equal? (resolve-cell-ref t ref) (cell-pos 1 0 1))
  (define-values (sorted ch) (apply-op! t (op:sort-rows t '((0 ascending)))))
  (check-equal? (table-texts t) '(("a" "2") ("b" "3") ("c" "1")))
  (check-equal? (resolve-cell-ref t ref) (cell-pos 0 0 1))
  ;; an edit elsewhere is nothing to it
  (apply-op! t (op:set-cells t '((2 1 "9"))))
  (check-equal? (resolve-cell-ref t ref) (cell-pos 0 0 1))
  ;; an edit to the cell makes it stale, but the ids still say where it is
  (define-values (undo-edit ch2) (apply-op! t (op:set-cells t '((0 0 "q")))))
  (check-equal? (resolve-cell-ref t ref) 'text-changed)
  (check-equal? (resolve-cell-locator t (cell-ref-locator ref)) (cell-pos 0 0 1))
  (apply-op! t undo-edit)
  (check-equal? (resolve-cell-ref t ref) (cell-pos 0 0 1))
  ;; a deleted row, then undone
  (define-values (undo-delete ch3) (apply-op! t (op:delete-rows t 0 1)))
  (check-equal? (resolve-cell-ref t ref) 'row-deleted)
  (apply-op! t undo-delete)
  (check-equal? (resolve-cell-ref t ref) (cell-pos 0 0 1))
  ;; a deleted column
  (define-values (undo-col ch4) (apply-op! t (op:delete-columns t 0 1)))
  (check-equal? (resolve-cell-ref t ref) 'column-deleted)
  (apply-op! t undo-col)
  (check-equal? (resolve-cell-ref t ref) (cell-pos 0 0 1))
  (check-exn exn:fail:contract? (lambda () (make-cell-ref t 0 0 5))))
