#lang racket/base
;; Operations on a table (docs/TABULAR-MODE-DESIGN.md §2.4, §5.4, §5.7): every edit is an operation value
;; built against the table's current state, and applying it returns its inverse and what it changed.
;;
;;   (define o (op:delete-rows t 3 2))             ; built from the table as it is now
;;   (define-values (inverse change) (apply-op! t o))
;;   (apply-op! t inverse)                         ; undo: the table is as it was; the version is new
;;
;; The owner's undo log is a stack of inverses, one per command; redo is the inverse of the inverse. An
;; operation fits only the state it was built on (positions are positions in that state), which an undo
;; stack keeps true. One implementation serves both uses of §2.4: apply in place to a table document
;; (a million rows, O(rows touched)), or to `table-copy` of a Docling table (tens of rows).
;;
;; Builders (`op:...`) refuse what cannot be done, with a reason fit to show the person: they raise
;; `exn:fail:table-refused`, and `try-op` turns that into a `refusal`. Bad arguments raise the usual
;; contract errors. Primitives never refuse and mutate nothing but the table; their inverses are exact
;; (the old rows, columns and merges put back, so a row's provenance, its id and its edited? come back
;; too). Merge rules (§5.7) and the header rule live in the builders, which put the merge list before
;; and after in the operation, so no inverse has to compute anything.
(require racket/list racket/vector racket/string "model.rkt")
(provide apply-op! op? op-empty? op-kind
         op:set-cells op:insert-rows op:delete-rows op:move-rows op:sort-rows
         op:insert-columns op:delete-columns op:move-columns
         op:set-header-rows op:set-column-props op:set-merges op:set-meta op:remove-meta
         op:split-column op:merge-columns op:sequence op:compose
         natural-compare
         (struct-out refusal) try-op exn:fail:table-refused?)

;; ---- refusals -----------------------------------------------------------------------------------

(struct exn:fail:table-refused exn:fail:user ())
(struct refusal (reason) #:transparent)

(define (refuse! fmt . args)
  (raise (exn:fail:table-refused (apply format fmt args) (current-continuation-marks))))

;; (try-op (lambda () (op:sort-rows t ...))) -> the operation, or a `refusal`.
(define (try-op thunk)
  (with-handlers ([exn:fail:table-refused? (lambda (e) (refusal (exn-message e)))]) (thunk)))

;; ---- the operations -----------------------------------------------------------------------------

(struct op (kind))
(struct set-cells-op op (entries))        ; (listof (vector row col cell)); the inverse is a put-rows-op
(struct put-rows-op op (entries))         ; (listof (pos . row)): the rows put in place of those there
(struct insert-rows-op op (pos rows))
(struct delete-rows-op op (pos count))
(struct permute-rows-op op (lo perm))
(struct insert-columns-op op (pos columns))
(struct delete-columns-op op (pos count))
(struct permute-columns-op op (lo perm))
(struct replace-column-op op (pos column))
(struct set-header-rows-op op (n))
(struct set-merges-op op (merges))
(struct set-meta-op op (key value))
(struct compound-op op (ops))

(define absent (string->uninterned-symbol "absent"))

(define (empty-op kind) (compound-op kind '()))
(define (op-empty? o) (and (compound-op? o) (null? (compound-op-ops o))))

;; ---- applying -----------------------------------------------------------------------------------

;; Applies the operation to the table in place. Returns (values inverse change): the operation that undoes
;; it, and the `change` just logged (what it touched, for the grid to repaint). The version moves on.
;; Not atomic: an operation built against another state may fail halfway.
(define (apply-op! t o)
  (define from (table-version t))
  (define-values (inverse rows cols structure?) (apply-prim! t o))
  (define to (table-fresh-version! t))
  (define c (change from to (op-kind o) rows cols structure?))
  (table-log-change! t c)
  (values inverse c))

(define (join-range a b)
  (cond [(not a) b] [(not b) a] [else (cons (min (car a) (car b)) (max (cdr a) (cdr b)))]))

(define (invert-perm perm)
  (define inv (make-vector (vector-length perm) 0))
  (for ([v (in-vector perm)] [i (in-naturals)]) (vector-set! inv v i))
  inv)

(define (undo-kind kind) (string->symbol (format "undo-~a" kind)))

;; -> (values inverse rows cols structure?)
(define (apply-prim! t o)
  (cond
    [(set-cells-op? o)
     (define entries (set-cells-op-entries o))
     (define cur (make-hasheqv))
     (for ([e (in-list entries)])
       (define r (vector-ref e 0))
       (hash-set! cur r (row-with-cell (hash-ref cur r (lambda () (table-row t r)))
                                       (table-column t (vector-ref e 1)) (vector-ref e 2))))
     (define replaced (table-put-rows! t (hash->list cur)))
     (values (put-rows-op (undo-kind (op-kind o)) replaced)
             (for/fold ([a #f]) ([e (in-list entries)]) (join-range a (cons (vector-ref e 0) (add1 (vector-ref e 0)))))
             (for/fold ([a #f]) ([e (in-list entries)]) (join-range a (cons (vector-ref e 1) (add1 (vector-ref e 1)))))
             #f)]
    [(put-rows-op? o)
     (define replaced (table-put-rows! t (put-rows-op-entries o)))
     (values (put-rows-op (op-kind o) replaced)
             (for/fold ([a #f]) ([e (in-list replaced)]) (join-range a (cons (car e) (add1 (car e)))))
             (and (pair? replaced) (cons 0 (table-ncols t)))
             #f)]
    [(insert-rows-op? o)
     (define pos (insert-rows-op-pos o))
     (table-insert-rows! t pos (insert-rows-op-rows o))
     (values (delete-rows-op (undo-kind (op-kind o)) pos (length (insert-rows-op-rows o)))
             (cons pos (table-nrows t)) #f #t)]
    [(delete-rows-op? o)
     (define pos (delete-rows-op-pos o))
     (define removed (table-delete-rows! t pos (delete-rows-op-count o)))
     (values (insert-rows-op (undo-kind (op-kind o)) pos removed) (cons pos (table-nrows t)) #f #t)]
    [(permute-rows-op? o)
     (define lo (permute-rows-op-lo o))
     (define perm (permute-rows-op-perm o))
     (table-permute-rows! t lo perm)
     (values (permute-rows-op (undo-kind (op-kind o)) lo (invert-perm perm))
             (cons lo (+ lo (vector-length perm))) #f #t)]
    [(insert-columns-op? o)
     (define pos (insert-columns-op-pos o))
     (define new (insert-columns-op-columns o))
     (define old (vector->list (table-columns t)))
     (table-set-columns! t (list->vector (append (take old pos) new (drop old pos))))
     (values (delete-columns-op (undo-kind (op-kind o)) pos (length new)) #f (cons pos (table-ncols t)) #t)]
    [(delete-columns-op? o)
     (define pos (delete-columns-op-pos o))
     (define count (delete-columns-op-count o))
     (define old (vector->list (table-columns t)))
     (table-set-columns! t (list->vector (append (take old pos) (drop old (+ pos count)))))
     (values (insert-columns-op (undo-kind (op-kind o)) pos (take (drop old pos) count))
             #f (cons pos (table-ncols t)) #t)]
    [(permute-columns-op? o)
     (define lo (permute-columns-op-lo o))
     (define perm (permute-columns-op-perm o))
     (define old (table-columns t))
     (define new (vector-copy old))
     (for ([i (in-range (vector-length perm))]) (vector-set! new (+ lo i) (vector-ref old (+ lo (vector-ref perm i)))))
     (table-set-columns! t new)
     (values (permute-columns-op (undo-kind (op-kind o)) lo (invert-perm perm))
             #f (cons lo (+ lo (vector-length perm))) #t)]
    [(replace-column-op? o)
     (define pos (replace-column-op-pos o))
     (define old (table-column t pos))
     (define new (vector-copy (table-columns t)))
     (vector-set! new pos (replace-column-op-column o))
     (table-set-columns! t new)
     (values (replace-column-op (undo-kind (op-kind o)) pos old) #f (cons pos (add1 pos)) #f)]
    [(set-header-rows-op? o)
     (define old (table-header-rows t))
     (table-set-header-rows! t (set-header-rows-op-n o))
     (values (set-header-rows-op (undo-kind (op-kind o)) old)
             (cons 0 (max old (set-header-rows-op-n o))) #f #t)]
    [(set-merges-op? o)
     (define old (table-merges t))
     (table-set-merges! t (set-merges-op-merges o))
     (values (set-merges-op (undo-kind (op-kind o)) old) #f #f #t)]
    [(set-meta-op? o)
     (define old (hash-ref (table-meta t) (set-meta-op-key o) absent))
     (table-set-meta! t (if (eq? (set-meta-op-value o) absent)
                            (hash-remove (table-meta t) (set-meta-op-key o))
                            (hash-set (table-meta t) (set-meta-op-key o) (set-meta-op-value o))))
     (values (set-meta-op (undo-kind (op-kind o)) (set-meta-op-key o) old) #f #f #f)]
    [(compound-op? o)
     (define-values (inverses rows cols structure?)
       (for/fold ([inv '()] [rows #f] [cols #f] [structure? #f]) ([p (in-list (compound-op-ops o))])
         (define-values (i r c s) (apply-prim! t p))
         (values (cons i inv) (join-range rows r) (join-range cols c) (or structure? s))))
     (values (compound-op (undo-kind (op-kind o)) inverses) rows cols structure?)]
    [else (raise-argument-error 'apply-op! "an operation" o)]))

;; ---- helpers for the builders -------------------------------------------------------------------

(define (check-range who pos n limit)
  (unless (and (exact-nonnegative-integer? pos) (exact-nonnegative-integer? n) (<= (+ pos n) limit))
    (raise-arguments-error who "range outside the table" "start" pos "count" n "limit" limit)))

(define (m-start m axis) (if (eq? axis 'row) (merge-row m) (merge-col m)))
(define (m-len m axis) (if (eq? axis 'row) (merge-row-span m) (merge-col-span m)))
(define (m-with m axis start len)
  (if (eq? axis 'row)
      (merge start (merge-col m) len (merge-col-span m))
      (merge (merge-row m) start (merge-row-span m) len)))
(define (m-trivial? m) (<= (* (merge-row-span m) (merge-col-span m)) 1))

;; Rows or columns [p, p+k) are inserted: a merge with the new line inside it grows, one after it moves.
(define (merges-after-insert ms axis p k)
  (for/list ([m (in-list ms)])
    (define s (m-start m axis))
    (define l (m-len m axis))
    (cond [(>= s p) (m-with m axis (+ s k) l)]
          [(> (+ s l) p) (m-with m axis s (+ l k))]
          [else m])))

;; Rows or columns [a, b) are deleted: a merge loses the lines it covered there, goes if none are left (or
;; one slot is), and when its first line goes its cell moves to the next slot it covers. Returns the new
;; merges and the moves, each (list from-row from-col to-row to-col) in the table as it is before deleting.
(define (merges-after-delete ms axis a b)
  (define-values (out moves)
    (for/fold ([out '()] [moves '()]) ([m (in-list ms)])
      (define s (m-start m axis))
      (define l (m-len m axis))
      (define e (+ s l))
      (define overlap (max 0 (- (min e b) (max s a))))
      (cond
        [(zero? overlap) (values (cons (if (>= s b) (m-with m axis (- s (- b a)) l) m) out) moves)]
        [(= overlap l) (values out moves)]
        [else
         (define m2 (m-with m axis (if (< s a) s a) (- l overlap)))
         (define move
           (and (<= a s) (< s b)
                (if (eq? axis 'row)
                    (list (merge-row m) (merge-col m) b (merge-col m))
                    (list (merge-row m) (merge-col m) (merge-row m) b))))
         (values (if (m-trivial? m2) out (cons m2 out)) (if move (cons move moves) moves))])))
  (values (normalize-merges out) (reverse moves)))

;; Rows or columns lo..lo+len-1 are reordered: new line lo+i is the old line lo+(perm i). A merge of one
;; line along the axis goes with its line; one of several that touches the range cannot be reordered.
(define (merges-after-permute ms axis lo perm what)
  (define hi (+ lo (vector-length perm)))
  (define newpos (invert-perm perm))
  (normalize-merges
   (for/list ([m (in-list ms)])
     (define s (m-start m axis))
     (define l (m-len m axis))
     (cond [(and (> l 1) (< s hi) (< lo (+ s l)))
            (refuse! "~a can't be moved or sorted through a cell merged across ~a." what
                     (if (eq? axis 'row) "rows" "columns"))]
           [(and (>= s lo) (< s hi)) (m-with m axis (+ lo (vector-ref newpos (- s lo))) l)]
           [else m]))))

;; The operation that reorders lines lo.. by perm (and puts the merges where they go), or an empty one.
(define (permute-op t axis kind lo perm what)
  (define identity? (for/and ([v (in-vector perm)] [i (in-naturals)]) (= v i)))
  (cond
    [identity? (empty-op kind)]
    [else
     (define ms (table-merges t))
     (define ms2 (if (null? ms) ms (merges-after-permute ms axis lo perm what)))
     (compound-op kind
                  (cons (if (eq? axis 'row) (permute-rows-op kind lo perm) (permute-columns-op kind lo perm))
                        (if (equal? ms ms2) '() (list (set-merges-op kind ms2)))))]))

;; perm that moves the block [from, from+n) so that it starts at `to` in the result, over the range it
;; and its destination span: (values lo perm).
(define (move-perm from n to)
  (define lo (min from to))
  (define hi (+ (max from to) n))
  (define block (range from (+ from n)))
  (define rest (for/list ([i (in-range lo hi)] #:unless (and (>= i from) (< i (+ from n)))) i))
  (define at (- to lo))
  (define order (append (take rest at) block (drop rest at)))
  (values lo (for/vector #:length (- hi lo) ([i (in-list order)]) (- i lo))))

;; ---- cells --------------------------------------------------------------------------------------

;; entries: (listof (list row col value)); a string value is new text for the cell there (its flags and
;; extra stay), a `cell` replaces it.
(define (op:set-cells t entries)
  (set-cells-op 'set-cells
                (for/list ([e (in-list entries)])
                  (define r (first e))
                  (define c (second e))
                  (define v (third e))
                  (define old (table-cell t r c))
                  (vector r c (cond [(string? v) (cell-with-text old v)]
                                    [(cell? v) v]
                                    [else (raise-argument-error 'op:set-cells "string or cell" v)])))))

;; ---- rows ---------------------------------------------------------------------------------------

;; n blank rows before row pos (pos = row count appends); texts, a list of lists of strings, fills them from
;; the left. Inserted inside the header (pos < header rows) they are header rows; inside a merge, the merge
;; grows over them.
(define (op:insert-rows t pos n #:texts [texts '()])
  (check-range 'op:insert-rows pos 0 (table-nrows t))
  (define rows
    (for/list ([i (in-range n)])
      (for/fold ([r (table-new-row! t)]) ([txt (in-list (if (< i (length texts)) (list-ref texts i) '()))]
                                          [c (in-range (table-ncols t))])
        (row-with-cell r (table-column t c) (make-cell txt)))))
  (define h (table-header-rows t))
  (define ms (table-merges t))
  (define ms2 (merges-after-insert ms 'row pos n))
  (compound-op 'insert-rows
               (append (list (insert-rows-op 'insert-rows pos rows))
                       (if (< pos h) (list (set-header-rows-op 'insert-rows (+ h n))) '())
                       (if (equal? ms ms2) '() (list (set-merges-op 'insert-rows ms2))))))

;; Rows pos..pos+n-1 deleted. A merge shrinks; if its first row goes, its text moves to its next row.
(define (op:delete-rows t pos n)
  (check-range 'op:delete-rows pos n (table-nrows t))
  (define h (table-header-rows t))
  (define ms (table-merges t))
  (define-values (ms2 moves) (merges-after-delete ms 'row pos (+ pos n)))
  (define h2 (- h (max 0 (- (min h (+ pos n)) pos))))
  (compound-op 'delete-rows
               (append (if (null? moves) '()
                           (list (set-cells-op 'delete-rows
                                               (for/list ([mv (in-list moves)])
                                                 (vector (third mv) (fourth mv) (table-cell t (first mv) (second mv)))))))
                       (list (delete-rows-op 'delete-rows pos n))
                       (if (= h h2) '() (list (set-header-rows-op 'delete-rows h2)))
                       (if (equal? ms ms2) '() (list (set-merges-op 'delete-rows ms2))))))

;; The block of n rows from `from` moved so it starts at row `to` in the result. Not across the header's
;; edge, and not through a cell merged across rows.
(define (op:move-rows t from n to)
  (define N (table-nrows t))
  (check-range 'op:move-rows from n N)
  (check-range 'op:move-rows to n N)
  (cond
    [(or (zero? n) (= from to)) (empty-op 'move-rows)]
    [else
     (define-values (lo perm) (move-perm from n to))
     (define h (table-header-rows t))
     (when (and (> h 0) (< lo h) (< h (+ lo (vector-length perm))))
       (refuse! "Rows can't be moved into or out of the header."))
     (permute-op t 'row 'move-rows lo perm "Rows")]))

;; Sorts the rows below the header, stably, by the keys: (listof (list column direction)) with direction
;; 'ascending or 'descending, and optionally a third element, the comparison (string string -> negative,
;; zero or positive) for that key. The default is `natural-compare`; `#:compare` changes the default.
;; Blank cells come last either way. A table with a cell merged across rows can't be sorted.
(define (op:sort-rows t keys #:compare [default-compare natural-compare])
  (define h (table-header-rows t))
  (define M (- (table-nrows t) h))
  (define specs
    (for/list ([k (in-list keys)])
      (define c (first k))
      (unless (< -1 c (table-ncols t)) (raise-argument-error 'op:sort-rows "a column of the table" c))
      (vector (for/vector #:length M ([i (in-range M)]) (table-cell-text t (+ h i) c))
              (eq? (second k) 'descending)
              (if (> (length k) 2) (third k) default-compare))))
  (define (compare-rows x y)
    (let loop ([ss specs])
      (cond [(null? ss) 0]
            [else
             (define s (car ss))
             (define a (vector-ref (vector-ref s 0) x))
             (define b (vector-ref (vector-ref s 0) y))
             (define c (cond [(and (string=? a "") (string=? b "")) 0]
                             [(string=? a "") 1]
                             [(string=? b "") -1]
                             [else (let ([c ((vector-ref s 2) a b)]) (if (vector-ref s 1) (- c) c))]))
             (if (zero? c) (loop (cdr ss)) c)])))
  (define sorted (sort (range M) (lambda (x y) (< (compare-rows x y) 0))))
  (permute-op t 'row 'sort-rows h (list->vector sorted) "Rows"))

;; ---- columns ------------------------------------------------------------------------------------

;; n new columns before column pos. A merge with the new columns inside it grows over them.
(define (op:insert-columns t pos n)
  (check-range 'op:insert-columns pos 0 (table-ncols t))
  (define new (for/list ([i (in-range n)]) (table-new-column! t)))
  (define ms (table-merges t))
  (define ms2 (merges-after-insert ms 'col pos n))
  (compound-op 'insert-columns
               (append (list (insert-columns-op 'insert-columns pos new))
                       (if (equal? ms ms2) '() (list (set-merges-op 'insert-columns ms2))))))

;; Columns pos..pos+n-1 deleted. The rows are not touched (a column the source had is only hidden).
(define (op:delete-columns t pos n)
  (check-range 'op:delete-columns pos n (table-ncols t))
  (define ms (table-merges t))
  (define-values (ms2 moves) (merges-after-delete ms 'col pos (+ pos n)))
  (compound-op 'delete-columns
               (append (if (null? moves) '()
                           (list (set-cells-op 'delete-columns
                                               (for/list ([mv (in-list moves)])
                                                 (vector (third mv) (fourth mv) (table-cell t (first mv) (second mv)))))))
                       (list (delete-columns-op 'delete-columns pos n))
                       (if (equal? ms ms2) '() (list (set-merges-op 'delete-columns ms2))))))

;; The block of n columns from `from` moved so it starts at column `to` in the result.
(define (op:move-columns t from n to)
  (define N (table-ncols t))
  (check-range 'op:move-columns from n N)
  (check-range 'op:move-columns to n N)
  (cond
    [(or (zero? n) (= from to)) (empty-op 'move-columns)]
    [else
     (define-values (lo perm) (move-perm from n to))
     (permute-op t 'col 'move-columns lo perm "Columns")]))

;; Column pos with another type, alignment, choices or date format (a keyword left out stays as it is).
;; A type is a way of showing text; no cell changes.
(define (op:set-column-props t pos #:type [type (void)] #:align [align (void)] #:choices [choices (void)]
                             #:date-format [df (void)])
  (define col (table-column t pos))
  (replace-column-op 'set-column-props pos
                     (column (column-id col) (column-src col)
                             (if (void? type) (column-type col) type)
                             (if (void? align) (column-align col) align)
                             (if (void? choices) (column-choices col) choices)
                             (if (void? df) (column-date-format col) df))))

;; ---- structure that is not rows or columns ------------------------------------------------------

(define (op:set-header-rows t n)
  (unless (<= 0 n (table-nrows t)) (raise-argument-error 'op:set-header-rows "0..row count" n))
  (set-header-rows-op 'set-header-rows n))

;; The merge list replaced: sound merges only (inside the grid, over more than one slot, not overlapping).
(define (op:set-merges t ms)
  (define problems (merge-problems ms (table-nrows t) (table-ncols t)))
  (unless (null? problems) (raise-arguments-error 'op:set-merges (car problems)))
  (set-merges-op 'set-merges ms))

(define (op:set-meta t key value) (set-meta-op 'set-meta key value))
(define (op:remove-meta t key) (set-meta-op 'remove-meta key absent))

;; ---- composing ----------------------------------------------------------------------------------

;; Operations already built to apply one after another, as one step with one inverse. For steps built from
;; the same state, such as cell edits of many rows (Replace All, Fill Down, a paste).
(define (op:compose ops) (compound-op 'compose ops))

;; Builds steps that each depend on the one before. Each builder is (table -> op); it is given a copy of
;; the table that the steps before it have been applied to. The result is one operation for `t`.
(define (op:sequence t builders #:kind [kind 'sequence])
  (define scratch (table-copy t))
  (compound-op kind
               (for/list ([b (in-list builders)])
                 (define o (b scratch))
                 (apply-op! scratch o)
                 o)))

;; ---- split and merge columns (§5.7) -------------------------------------------------------------

(define (merge-in-columns? t cols)
  (for/or ([m (in-list (table-merges t))])
    (for/or ([c (in-list cols)]) (and (<= (merge-col m) c) (< c (+ (merge-col m) (merge-col-span m)))))))

(define (split-text s sep all?)
  (if all?
      (regexp-split (regexp-quote sep) s)
      (let ([m (regexp-match-positions (regexp-quote sep) s)])
        (if m (list (substring s 0 (caar m)) (substring s (cdar m))) (list s "")))))

;; Column `col` split at the separator, at its first occurrence or (all?) at every one, into new columns
;; after it: the first piece stays, the rest go in the new columns, the header names become "Name 1",
;; "Name 2" and so on. Body rows only (below the header).
(define (op:split-column t col sep #:all? [all? #f])
  (when (string=? sep "") (refuse! "Choose a separator to split at."))
  (when (merge-in-columns? t (list col)) (refuse! "This column is crossed by a merged cell, so it can't be split."))
  (define h (table-header-rows t))
  (define N (table-nrows t))
  (define pieces (for/list ([r (in-range h N)]) (split-text (table-cell-text t r col) sep all?)))
  (define k (max 2 (for/fold ([m 0]) ([p (in-list pieces)]) (max m (length p)))))
  (define name (and (> h 0) (table-cell-text t (sub1 h) col)))
  (op:sequence
   t #:kind 'split-column
   (list (lambda (s) (op:insert-columns s (add1 col) (sub1 k)))
         (lambda (s)
           (op:set-cells
            s
            (append
             (for*/list ([(p i) (in-indexed pieces)] [j (in-range k)])
               (list (+ h i) (+ col j) (if (< j (length p)) (list-ref p j) "")))
             (if name
                 (for/list ([j (in-range k)]) (list (sub1 h) (+ col j) (format "~a ~a" name (add1 j))))
                 '())))))))

;; The columns joined into the first of them with the separator (every row, the header's names too), and the
;; others removed unless keep?.
(define (op:merge-columns t cols sep #:keep? [keep? #f])
  (define cs (sort (remove-duplicates cols) <))
  (when (< (length cs) 2) (raise-argument-error 'op:merge-columns "two or more columns" cols))
  (when (merge-in-columns? t cs) (refuse! "A merged cell crosses one of these columns, so they can't be joined."))
  (define joined
    (for/list ([r (in-range (table-nrows t))])
      (list r (car cs) (string-join (for/list ([c (in-list cs)]) (table-cell-text t r c)) sep))))
  (op:sequence
   t #:kind 'merge-columns
   (cons (lambda (s) (op:set-cells s joined))
         (if keep? '()
             (for/list ([c (in-list (reverse (cdr cs)))]) (lambda (s) (op:delete-columns s c 1)))))))

;; ---- comparing text the way people sort it ------------------------------------------------------

;; Negative, zero or positive: digit runs by value, other characters without regard to case, so "PRIV-9"
;; comes before "PRIV-10" and "a" before "B". A shorter text that is a prefix comes first.
(define (natural-compare a b)
  (define la (string-length a))
  (define lb (string-length b))
  (define (digit? ch) (and (char>=? ch #\0) (char<=? ch #\9)))
  (define (run-end s i len) (let loop ([i i]) (if (and (< i len) (digit? (string-ref s i))) (loop (add1 i)) i)))
  (define (strip s) (let loop ([i 0]) (if (and (< i (sub1 (string-length s))) (char=? (string-ref s i) #\0)) (loop (add1 i)) (substring s i))))
  (let loop ([i 0] [j 0])
    (cond
      [(and (= i la) (= j lb)) 0]
      [(= i la) -1]
      [(= j lb) 1]
      [else
       (define ca (string-ref a i))
       (define cb (string-ref b j))
       (cond
         [(and (digit? ca) (digit? cb))
          (define ei (run-end a i la))
          (define ej (run-end b j lb))
          (define na (strip (substring a i ei)))
          (define nb (strip (substring b j ej)))
          (cond [(< (string-length na) (string-length nb)) -1]
                [(> (string-length na) (string-length nb)) 1]
                [(string<? na nb) -1]
                [(string<? nb na) 1]
                [else (loop ei ej)])]
         [else
          (define fa (char-foldcase ca))
          (define fb (char-foldcase cb))
          (cond [(char<? fa fb) -1]
                [(char<? fb fa) 1]
                [else (loop (add1 i) (add1 j))])])])))
