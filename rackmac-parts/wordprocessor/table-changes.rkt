#lang rackmac/part
;; Changes of a .docx document's tables: each function takes the document and gives a change of it, with no command round it, so that the
;; commands (table-commands.rkt) and Tab in the last cell (typing.rkt) do the same. The breaks of a table say which row and column of the
;; file each one is, or which one it is like (rackmac-docx/text.rkt), and by that a save finds its way (rackmac-docx/tables.rkt).
;;
;; A new row or column is an empty copy of the one it is put beside. Cells that a merged one runs through are left as they are: those commands
;; say no, since what becomes of the merged cell is not plain. A new row may have cells merged from left to right, as the one it is like.
;;
;; While changes are tracked a new row says in 'inserted who put it in and when, which is `state` below, and one that is deleted stays and says 'deleted
;; (rows-struck). Of a column each cell says so by itself, in 'cell-inserted and 'cell-deleted (tracked-columns).
(require racket/list rackmac/docx rackmac/text "tracked.rkt")
(provide of-its-own table-here? row-inserted column-inserted rows-deleted rows-struck columns-deleted table-deleted table-struck table-inserted row-by-tab columns-struck tracked-columns columns-left joined)

;; What is said of one paragraph or one place, and not of what is typed or put in beside it.
(define of-its-own
  '(docling-cell word-paragraph word-break word-object word-moved inserted deleted word-was word-restored word-paragraph-was word-paragraph-restored ends column-span row-span fill column-widths word-table word-columns word-row cell-inserted cell-deleted word-section))

(define (said-at document at) (property-set-at (document-properties document) at))
(define (table-here? document at) (and (text-table-at document at) #t))

;; ---- one change ---------------------------------------------------------------------------------------

;; new: (cons place breaks) each, empty lines put in there; breaks: what each says, all of it. gone: (cons from to) each. marks: (list place key value),
;; on breaks that stay. Places are the document's as it is.
;; words: (list from to key value), on words that stay.
(define (changed document #:new [new '()] #:gone [gone '()] #:marks [marks '()] #:words [words '()])
  (define edits
    (sort (append (for/list ([n (in-list new)]) (list (car n) (car n) (make-string (length (cdr n)) #\newline)))
                  (for/list ([g (in-list gone)]) (list (car g) (cdr g) "")))
          < #:key first))
  (define (after place)      ; where what is at a place comes to be
    (for/fold ([at place]) ([e (in-list edits)] #:when (<= (first e) place)) (+ at (string-length (third e)) (- (first e) (second e)))))
  (define words-set (for/list ([w (in-list words)]) (let ([at (after (first w))]) (list at (+ at (- (second w) (first w))) (third w) (fourth w)))))
  (define-values (sets removals)
    (for*/fold ([sets (append words-set (for/list ([m (in-list marks)]) (let ([at (after (first m))]) (list at (add1 at) (second m) (third m)))))] [removals '()])
               ([n (in-list new)] [around (in-value (going-on document (car n)))] [(said i) (in-parallel (cdr n) (in-naturals (- (after (car n)) (length (cdr n)))))])
      (values (append (for/list ([(k v) (in-hash said)] #:unless (equal? (hash-ref around k #f) v)) (list i (add1 i) k v)) sets)
              (append (for/list ([k (in-hash-keys around)] #:unless (hash-has-key? said k)) (list i (add1 i) k)) removals))))
  (text-change document edits #:set sets #:remove removals))
;; What goes on at both sides of a place, which a line put in there gets by itself.
(define (going-on document at)
  (define end (rope-length (document-text document)))
  (for/hash ([p (in-list (property-set-in (document-properties document) (max 0 (sub1 at)) (min end (add1 at))))] #:when (< (first p) at (second p)))
    (values (third p) (fourth p))))

;; ---- new breaks -----------------------------------------------------------------------------------------

;; Names for the paragraphs of new cells, none of them in the document yet.
(define (cell-names document)
  (define last-one
    (for/fold ([n 0]) ([p (in-list (property-set->list (document-properties document)))] #:when (and (eq? (third p) 'word-paragraph) (string? (fourth p))))
      (define m (regexp-match #rx"^cell-([0-9]+)$" (fourth p)))
      (if m (max n (string->number (second m))) n)))
  (lambda (i) (string->immutable-string (format "cell-~a" (+ last-one 1 i)))))

(define (copied said) (for/hash ([(k v) (in-hash said)] #:unless (or (pair? k) (memq k of-its-own))) (values k v)))
;; An empty cell like the one whose break says this.
(define (cell-like said name)
  (define-values (cell) (hash-set (copied said) 'ends 'cell))
  (define with-shape (for/fold ([h cell]) ([k (in-list '(column-span fill))] #:when (hash-has-key? said k)) (hash-set h k (hash-ref said k))))
  ;; a new cell of a Docling document has only its words, also beside one whose letters have a look
  (define with-kind (if (hash-ref said 'word-one-piece #f) (hash-set with-shape 'word-plain #t) with-shape))
  (if (or (hash-ref said 'word-paragraph #f) (hash-ref said 'docling-cell #f)) (hash-set with-kind 'word-paragraph name) with-kind))
;; A new row's cell is in a column that can be a tracked change itself, and is as the others of that one.
(define (cell-of-row said name)
  (for/fold ([h (cell-like said name)]) ([k (in-list cell-changes)] #:when (hash-has-key? said k)) (hash-set h k (hash-ref said k))))
(define cell-changes '(cell-inserted cell-deleted))
(define (row-like said state)
  (define of (hash-ref said 'word-row))
  (as-inserted (hash-set* (copied said) 'ends 'row 'word-row (if (= (length of) 2) (append of '(new)) of)) state))
(define (as-inserted said state) (if state (hash-set said 'inserted state) said))

;; ---- the table at a place ---------------------------------------------------------------------------------

(define cannot "That part of the document cannot be changed here.")
(define merged "This goes through merged cells, and cannot be done here.")

;; The table of a selection and the cells its two ends are in.
(define (table-of document selection)
  (define t (text-table-at document (first selection)))
  (unless t (error "This is not in a table."))
  (unless (hash-ref (text-table-properties t) 'word-table #f) (error cannot))
  (define a (text-table-cell-at t (first selection)))
  (define b (text-table-cell-at t (min (second selection) (sub1 (text-table-to t)))))
  (unless a (error "Put the caret in a cell first."))
  (values t a (or b a)))
(define (row-of t n) (list-ref (text-table-rows t) n))
;; The breaks of a row's cells, one for each column, also those that a merged one covers.
(define (breaks-of-row document t n)
  (define r (row-of t n))
  (for/list ([at (in-range (text-table-row-from r) (text-table-row-to r))] #:when (eq? (hash-ref (said-at document at) 'ends #f) 'cell)) at))
(define (cells-of-row t n) (for/list ([c (in-range (text-table-column-count t))]) (text-table-cell-ref t n c)))
(define (one-row? cell n) (and (= (text-table-cell-row cell) n) (= (text-table-cell-row-span cell) 1)))
;; Whether a cell is one of the file's own. One of a Docling document can be so and yet have words that cannot be changed.
(define (own? cell) (for/or ([key (in-list '(word-paragraph docling-cell))]) (and (hash-ref (text-table-cell-properties cell) key #f) #t)))

;; ---- rows -----------------------------------------------------------------------------------------------

(define (row-inserted document selection below? [state #f])
  (define-values (t a b) (table-of document selection))
  (define n (if below? (max (text-table-cell-row a) (text-table-cell-row b)) (min (text-table-cell-row a) (text-table-cell-row b))))
  (define r (row-of t n))
  (row-put document t n (if below? (text-table-row-to r) (text-table-row-from r)) state))
(define (row-put document t n at state)
  (define cells (cells-of-row t n))
  (unless (andmap (lambda (c) (one-row? c n)) cells) (error merged))
  (unless (and (andmap own? cells) (text-table-row-break (row-of t n))) (error cannot))
  (define name (cell-names document))
  (changed document
           #:new (list (cons at (append (for/list ([b (in-list (breaks-of-row document t n))] [i (in-naturals)]) (cell-of-row (said-at document b) (name i)))
                                        (list (row-like (text-table-row-properties (row-of t n)) state)))))))

;; Tab in the last cell puts in a row of bare breaks (Rally's). The change that does so in a document of this kind; #f when `edits` is not that, or
;; the row cannot be.
(define (row-by-tab document edits state)
  (define at (and (= (length edits) 1) (= (first (first edits)) (second (first edits))) (first (first edits))))
  (define t (and at (< at (rope-length (document-text document))) (eq? (hash-ref (said-at document at) 'ends #f) 'table) (text-table-at document at)))
  (define n (and t (sub1 (length (text-table-rows t)))))
  (and t (hash-ref (text-table-properties t) 'word-table #f)
       (string=? (third (first edits)) (make-string (add1 (text-table-column-count t)) #\newline))
       (andmap (lambda (c) (and (one-row? c n) (own? c))) (cells-of-row t n))
       (row-put document t n at state)))

(define (rows-deleted document selection)
  (define-values (t a b) (table-of document selection))
  (define-values (from to) (values (min (text-table-cell-row a) (text-table-cell-row b)) (max (text-table-cell-row a) (text-table-cell-row b))))
  (define rows (range from (add1 to)))
  (cond
    [(= (length rows) (length (text-table-rows t))) (table-deleted document selection)]
    [else
     (unless (for*/and ([n (in-list rows)] [c (in-list (cells-of-row t n))]) (one-row? c n)) (error merged))
     (changed document #:gone (list (cons (text-table-row-from (row-of t from)) (text-table-row-to (row-of t to)))))]))

;; The rows of a selection as deleted, with the words in them. Those that the same person put in go.
(define (rows-struck document selection state)
  (define-values (t a b) (table-of document selection))
  (define rows
    (filter (lambda (r) (<= (min (text-table-cell-row a) (text-table-cell-row b)) (text-table-row-index r) (max (text-table-cell-row a) (text-table-cell-row b))))
            (text-table-rows t)))
  (struck document t rows state))
(define (table-struck document selection state)
  (define-values (t _a _b) (table-of document selection))
  (struck document t (text-table-rows t) state))
(define (struck document t rows state)
  (define (own-row? r) (let ([by (hash-ref (text-table-row-properties r) 'inserted #f)]) (and by (equal? (first by) (first state)))))
  (define-values (gone kept) (partition own-row? rows))
  (unless (for*/and ([r (in-list rows)] [c (in-list (cells-of-row t (text-table-row-index r)))]) (one-row? c (text-table-row-index r))) (error merged))
  (unless (andmap text-table-row-break rows) (error cannot))
  (cond
    [(= (length gone) (length (text-table-rows t))) (whole-table-deleted document t)]
    [else
     (define edits (for/list ([r (in-list gone)]) (list (text-table-row-from r) (text-table-row-to r) "")))
     (define words
       (for*/list ([r (in-list kept)] [c (in-list (remove-duplicates (cells-of-row t (text-table-row-index r))))] #:when (own? c)
                   [w (in-list (words-to-strike document (text-table-cell-from c) (text-table-cell-break c)))])
         w))
     (define breaks (for/list ([r (in-list kept)] #:unless (hash-ref (text-table-row-properties r) 'deleted #f)) (cons (text-table-row-break r) (add1 (text-table-row-break r)))))
     (text-change document edits
                  #:set (for/list ([s (in-list (append breaks words))])
                          (define from (moved-place edits (car s)))
                          (list from (+ from (- (cdr s) (car s))) 'deleted state)))]))
;; What of a cell's text is to be struck through: no break, and nothing that is deleted already.
(define (words-to-strike document from to)
  (define text (document-text document))
  (define lines (for/list ([i (in-range (rope-offset->line text from) (add1 (rope-offset->line text to)))]) (let ([end (rope-line-end text i)]) (cons end (add1 end)))))
  (outside from to (append lines (for/list ([p (in-list (property-set-in (document-properties document) from to))] #:when (eq? (third p) 'deleted)) (cons (first p) (second p))))))

;; ---- columns ---------------------------------------------------------------------------------------------

;; The cells of a column, each with its own break.
(define (column-cells t c)
  (define cells (for/list ([n (in-range (length (text-table-rows t)))]) (text-table-cell-ref t n c)))
  (unless (for/and ([cell (in-list cells)] [n (in-naturals)]) (and (one-row? cell n) (= (text-table-cell-column cell) c) (= (text-table-cell-column-span cell) 1)))
    (error merged))
  (unless (andmap own? cells) (error cannot))
  cells)
(define (columns-of t) (hash-ref (text-table-properties t) 'word-columns))
;; What the table's break says after, of its columns and of their widths where those are known.
(define (column-marks t columns widths)
  (cons (list (text-table-break t) 'word-columns columns) (if widths (list (list (text-table-break t) 'column-widths widths)) '())))
(define (widths-of t) (hash-ref (text-table-properties t) 'column-widths #f))

;; The table stays as wide as it was.
(define (column-inserted document selection right? [state #f])
  (define-values (t a b) (table-of document selection))
  (define c (if right? (max (last-column a) (last-column b)) (min (text-table-cell-column a) (text-table-cell-column b))))
  (define cells (column-cells t c))
  (define name (cell-names document))
  (define (with-new l new) (let-values ([(before after) (split-at l (if right? (add1 c) c))]) (append before (list new) after)))
  (define columns (columns-of t))
  (define its (list-ref columns c))
  (define widths (widths-of t))
  (changed document
           #:new (for/list ([cell (in-list cells)] [i (in-naturals)])
                   (cons (if right? (add1 (text-table-cell-break cell)) (text-table-cell-from cell))
                         (list (let ([new (cell-like (text-table-cell-properties cell) (name i))]) (if state (hash-set new 'cell-inserted state) new)))))
           #:marks (column-marks t (with-new columns (if (pair? its) its (list 'new its))) (and widths (as-wide-as (apply + widths) (with-new widths (list-ref widths c)))))))
(define (last-column cell) (+ (text-table-cell-column cell) (text-table-cell-column-span cell) -1))
;; These widths made larger or smaller until they are this wide together, in whole twips, of which 15 are a pixel.
(define (as-wide-as total widths)
  (define by (/ total (apply + widths)))
  (for/list ([w (in-list widths)]) (/ (max 1 (round (* 15 (inexact->exact (* by w))))) 15)))

(define (columns-deleted document selection)
  (define-values (t a b) (table-of document selection))
  (define gone (range (min (text-table-cell-column a) (text-table-cell-column b)) (add1 (max (last-column a) (last-column b)))))
  (cond
    [(= (length gone) (text-table-column-count t)) (table-deleted document selection)]
    [else
     (define cells (map (lambda (c) (column-cells t c)) gone))
     (changed document
              ;; of a row, those next to each other as one
              #:gone (for/list ([a (in-list (first cells))] [b (in-list (last cells))]) (cons (text-table-cell-from a) (add1 (text-table-cell-break b))))
              #:marks (columns-left t gone #f))]))

;; What the table's break says when these columns are gone: (list place key value) each. as-wide?: whether the others take their width.
(define (columns-left t gone as-wide?)
  (define (left l) (for/list ([v (in-list l)] [i (in-naturals)] #:unless (memv i gone)) v))
  (define widths (widths-of t))
  (column-marks t (left (columns-of t)) (and widths (if as-wide? (as-wide-as (apply + widths) (left widths)) (left widths)))))

;; The columns that are inserted or deleted as a tracked change in every row: (list column key cells) each. Others are left as the file has them.
(define (tracked-columns t)
  (define (state cell key) (hash-ref (text-table-cell-properties cell) key #f))
  (if (and (hash-ref (text-table-properties t) 'word-table #f) (columns-of t))
      (for*/list ([c (in-range (text-table-column-count t))]
                  [cells (in-value (for/list ([n (in-range (length (text-table-rows t)))]) (text-table-cell-ref t n c)))]
                  #:when (for/and ([cell (in-list cells)] [n (in-naturals)]) (and cell (one-row? cell n) (= (text-table-cell-column cell) c) (= (text-table-cell-column-span cell) 1) (own? cell)))
                  [key (in-list cell-changes)] #:when (andmap (lambda (cell) (state cell key)) cells))
        (list c key cells))
      '()))

;; The columns of a selection as deleted, with the words in them. Those that the same person put in go.
(define (columns-struck document selection state)
  (define-values (t a b) (table-of document selection))
  (define all (range (min (text-table-cell-column a) (text-table-cell-column b)) (add1 (max (last-column a) (last-column b)))))
  (define (inserted-by cell) (hash-ref (text-table-cell-properties cell) 'cell-inserted #f))
  (define-values (gone kept)
    (partition (lambda (c) (andmap (lambda (cell) (let ([by (inserted-by cell)]) (and by (equal? (first by) (first state))))) (column-cells t c))) all))
  (define cells (append-map (lambda (c) (column-cells t c)) kept))
  (when (ormap inserted-by cells) (error "This column is a tracked change of somebody else. Accept or reject that first."))
  (cond
    [(= (length gone) (text-table-column-count t)) (whole-table-deleted document t)]
    [else
     (changed document
              #:gone (joined (for*/list ([c (in-list gone)] [cell (in-list (column-cells t c))]) (cons (text-table-cell-from cell) (add1 (text-table-cell-break cell)))))
              #:marks (append (if (null? gone) '() (columns-left t gone #t))
                              (for/list ([cell (in-list cells)] #:unless (hash-ref (text-table-cell-properties cell) 'cell-deleted #f)) (list (text-table-cell-break cell) 'cell-deleted state)))
              #:words (for*/list ([cell (in-list cells)] [w (in-list (words-to-strike document (text-table-cell-from cell) (text-table-cell-break cell)))])
                        (list (car w) (cdr w) 'deleted state)))]))
;; Those that touch as one.
(define (joined stretches)
  (reverse (for/fold ([l '()]) ([s (in-list (sort stretches < #:key car))])
             (if (and (pair? l) (= (cdr (first l)) (car s))) (cons (cons (car (first l)) (cdr s)) (rest l)) (cons s l)))))

;; ---- a whole table ------------------------------------------------------------------------------------------

(define (table-deleted document selection)
  (define-values (t _a _b) (table-of document selection))
  (whole-table-deleted document t))
(define (whole-table-deleted document t)
  (define-values (from to) (values (text-table-from t) (text-table-to t)))
  (when (and (= from 0) (= to (rope-length (document-text document)))) (error "The table is all there is in the document. Type a line below it first."))
  (changed document #:gone (list (cons from to))))

(define table-width 600)      ; pixels: what fits between the usual margins of a sheet of A4 or Letter

;; A new table by the paragraph from `start` to its break at `end`: before it when before? is true, else after it. A table needs an ordinary
;; paragraph at each side, and gets a new empty one where it has none.
(define (table-inserted document start end before? rows columns [state #f])
  (define text (document-text document))
  (define n (rope-length text))
  (define file (hash-ref (said-at document end) 'word-file))
  (define normal (first (style-looks file)))
  (define line (hash-set* (for/hash ([p (in-list (fourth normal))]) (values (car p) (cdr p))) 'word-style (first normal) 'word-file file 'word-paragraph 'new))
  (define plain-line (for/hash ([(k v) (in-hash line)] #:when v) (values k v)))
  (define of-cell (hash-set* (hash-remove* plain-line '(space-before space-after)) 'word-spacing '(0 0)))
  (define (ordinary? at) (let ([said (said-at document at)]) (and (hash-ref said 'word-paragraph #f) (not (hash-ref said 'ends #f)))))
  (define before-it? (and before? (or (= start 0) (ordinary? (sub1 start)))))
  (define at (if before-it? start (add1 end)))
  (define next (and (not before-it?) (< at n) (rope-line-end text (rope-offset->line text at))))
  (define line-below? (not (or before-it? (and next (< next n) (ordinary? next)))))
  (define name (cell-names document))
  (define widths (as-wide-as table-width (make-list columns 1)))
  (define breaks
    (append (append* (for/list ([r (in-range rows)])
                       (append (for/list ([c (in-range columns)]) (cell-like of-cell (name (+ (* r columns) c))))
                               (list (as-inserted (hash 'ends 'row 'word-row '(new) 'word-file file) state)))))
            (list (hash 'ends 'table 'word-table 'new 'word-columns (make-list columns '(new 0)) 'column-widths widths 'word-file file))
            (if line-below? (list plain-line) '())))
  (changed document #:new (list (cons at breaks))))
(define (hash-remove* h keys) (for/fold ([h h]) ([k (in-list keys)]) (hash-remove h k)))
