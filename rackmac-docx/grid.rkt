#lang racket/base
;; The rows, columns and merged cells of a table as the file has them, for whoever reads one (text.rkt), writes one (tables.rkt) or answers its tracked
;; changes (revisions.rkt). In a .docx file a cell that is merged to the right is one cell with a w:gridSpan, and one that is merged downwards has a cell in
;; every row, the first with a w:vMerge that says restart and the others with one that goes on.
(require racket/contract/base racket/list "model.rkt" "xml.rkt")
(provide (contract-out
          ;; A cell at its column. span: how many columns it has. merge: 'restart where one that is merged downwards begins, 'continue where it goes on, or #f.
          [struct placed ([column exact-nonnegative-integer?] [span exact-positive-integer?] [merge (or/c #f 'restart 'continue)] [cell cell?])]
          [contents (-> any/c (or/c #f list?))]
          [rows-of (-> list? (listof row?))]
          [cells-of (-> list? (listof cell?))]
          [element-in (-> list? symbol? (or/c #f x?))]
          [place-rows (-> (listof row?) (listof (listof placed?)))]
          [cell-at (-> (listof placed?) exact-nonnegative-integer? (or/c #f placed?))]
          [cell-over (-> (listof placed?) exact-nonnegative-integer? (or/c #f placed?))]
          [rows-covered (-> placed? (listof (listof placed?)) exact-positive-integer?)]
          [hidden-words? (-> placed? boolean?)]
          [table-widths (-> tbl? (listof (or/c #f exact-positive-integer?)))]
          [table-columns (-> list? (listof (listof placed?)) exact-positive-integer?)]))

(struct placed (column span merge cell))
(define max-columns 200)

(define (element-in kids name) (findf (lambda (k) (and (x? k) (eq? (x-name k) name))) kids))
(define (number-in e name default)
  (define k (and e (x-kid e name)))
  (or (and k (string->number (or (x-attr k 'w:val) "") 10)) default))

;; The elements inside a content control or custom XML, or #f for any other element.
(define (contents e)
  (case (and (x? e) (x-name e))
    [(w:sdt) (let ([c (x-kid e 'w:sdtContent)]) (if c (x-kids c) '()))]
    [(w:customXml) (x-kids e)]
    [else #f]))

;; The rows of a table and the cells of a row, those in content controls too. Such a one is still an element: it is read as
;; the model reads a table that has only this.
(define (rows-of kids)
  (append* (for/list ([k (in-list kids)])
             (cond [(row? k) (list k)]
                   [(contents k) => (lambda (inside) (rows-of (table-kids-of inside)))]
                   [else '()]))))
(define (table-kids-of elements) (tbl-kids (first (x->blocks (list (x 'w:tbl '() elements))))))
(define (cells-of kids)
  (append* (for/list ([k (in-list kids)])
             (cond [(cell? k) (list k)]
                   [(contents k) => (lambda (inside) (cells-of (row-kids (first (table-kids-of (list (x 'w:tr '() inside)))))))]
                   [else '()]))))

;; The cells of each row. One that says it goes on from above where nothing does, as is left when the row of the first was deleted, is where a merged cell
;; begins.
(define (place-rows rows)
  (define-values (placed-rows _above)
    (for/fold ([all '()] [above '()] #:result (values (reverse all) above)) ([r (in-list rows)])
      (define cells
        (for/list ([c (in-list (place-cells r))])
          (define over (cell-at above (placed-column c)))
          (if (and (eq? (placed-merge c) 'continue) (not (and over (placed-merge over) (= (placed-span over) (placed-span c)))))
              (struct-copy placed c [merge 'restart])
              c)))
      (values (cons cells all) cells)))
  placed-rows)
(define (place-cells r)
  (define-values (cells _next)
    (for/fold ([cells '()] [column (min max-columns (max 0 (number-in (element-in (row-kids r) 'w:trPr) 'w:gridBefore 0)))])
              ([c (in-list (cells-of (row-kids r)))] #:break (>= column max-columns))
      (define properties (element-in (cell-kids c) 'w:tcPr))
      (define span (max 1 (min (number-in properties 'w:gridSpan 1) (- max-columns column))))
      (define merge (and properties (x-kid properties 'w:vMerge)))
      (values (cons (placed column span (and merge (if (equal? (x-attr merge 'w:val) "restart") 'restart 'continue)) c) cells)
              (+ column span))))
  (reverse cells))

;; The cell of a row that begins at a column, and the one that has it.
(define (cell-at cells column) (findf (lambda (c) (= (placed-column c) column)) cells))
(define (cell-over cells column) (findf (lambda (c) (< (sub1 (placed-column c)) column (+ (placed-column c) (placed-span c)))) cells))
;; How many rows the cell covers: its own and those right below that go on with it.
(define (rows-covered c below)
  (if (eq? (placed-merge c) 'restart)
      (add1 (length (takef below (lambda (cells)
                                   (define its (cell-at cells (placed-column c)))
                                   (and its (eq? (placed-merge its) 'continue) (= (placed-span its) (placed-span c)))))))
      1))
;; Whether a cell that goes on with one above has something in it all the same, which no program shows.
(define (hidden-words? c)
  (define kids (cell-kids (placed-cell c)))
  (or (ormap tbl? kids) (ormap (lambda (k) (and (contents k) #t)) kids) (not (regexp-match? #px"^\\s*$" (blocks-text (filter para? kids))))))

;; What the grid of a table says of its columns, in twips, #f where it says nothing.
(define (table-widths t)
  (define grid (element-in (tbl-kids t) 'w:tblGrid))
  (for/list ([c (in-list (if grid (x-kids-named grid 'w:gridCol) '()))])
    (define w (string->number (or (x-attr c 'w:w) "") 10))
    (and w (exact-positive-integer? w) w)))
;; How many columns a table has. widths: from table-widths, whose number counts.
(define (table-columns widths placed-rows)
  (for*/fold ([n (max 1 (min max-columns (length widths)))]) ([cells (in-list placed-rows)] [c (in-list cells)])
    (max n (+ (placed-column c) (placed-span c)))))
