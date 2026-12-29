#lang rackmac/part
;; Changes of a .docx document's tables: each function takes the document and gives a change of it, with no command round it, so that the
;; commands (table-commands.rkt) and Tab in the last cell (typing.rkt) do the same. The breaks of a table say which row and column of the
;; file each one is, or which one it is like (rackmac-docx/text.rkt), and by that a save finds its way (rackmac-docx/tables.rkt).
;;
;; A new row or column is an empty copy of the one it is put beside. As in Rally, a merged cell that it goes through gets larger, and one that loses a row or
;; column gets smaller and keeps its words. A merged cell covers cells that are there and empty, whose breaks say nothing but that they end one. Merging
;; keeps the words of every cell, and taking a merged cell apart leaves them in the first.
;;
;; While changes are tracked a new row says in 'inserted who put it in and when, which is `state` below, and one that is deleted stays and says 'deleted
;; (rows-struck). Of a column each cell says so by itself, in 'cell-inserted and 'cell-deleted (tracked-columns). That a merged cell
;; got larger or smaller, and that cells were merged, is not recorded here, so what would need that is refused then.
(require racket/list rackmac/docx rackmac/text "tracked.rkt")
(provide of-its-own table-here? row-inserted column-inserted rows-deleted rows-struck columns-deleted table-deleted table-struck table-inserted row-by-tab columns-struck tracked-columns columns-left joined cells-merged cell-split rows-that-go spans-without can-be-copied?)

;; What is said of one paragraph or one place, and not of what is typed or put in beside it.
(define of-its-own
  '(docling-cell page-break-before page-break section word-paragraph word-break word-object word-moved inserted deleted word-was word-restored word-paragraph-was word-paragraph-restored ends column-span row-span fill cell-top cell-end cell-bottom cell-start table-lines cell-margins table-indent table-align heading-row vertical-align column-widths word-table word-columns word-row word-no-cell cell-inserted cell-deleted word-section))

(define (said-at document at) (property-set-at (document-properties document) at))
(define (table-here? document at) (and (text-table-at document at) #t))

;; ---- one change ---------------------------------------------------------------------------------------

;; What takes the place of from..to: a string, and all that is said of it, (list from to key value) each, counted from its start.
(struct put (from to string said))
;; Empty lines put in at a place. breaks: what each says.
(define (lines-at place breaks)
  (put place place (make-string (length breaks) #\newline) (for*/list ([(said i) (in-parallel breaks (in-naturals))] [(k v) (in-hash said)]) (list i (add1 i) k v))))

;; gone: (cons from to) each. marks: (list place key value), on breaks that stay; #f takes the key away. Places are the document's as it is.
;; words: (list from to key value), on words that stay.
(define (changed document #:put [puts '()] #:gone [gone '()] #:marks [marks '()] #:words [words '()])
  (define in-order
    (touching-as-one
     (sort (append puts (for/list ([g (in-list gone)]) (put (car g) (cdr g) "" '())))
           (lambda (a b) (or (< (put-from a) (put-from b)) (and (= (put-from a) (put-from b)) (< (put-to a) (put-to b))))))))
  (define (more p) (- (string-length (put-string p)) (- (put-to p) (put-from p))))
  (define (after place)      ; where what is at a place comes to be
    (for/fold ([at place]) ([p (in-list in-order)] #:when (<= (put-from p) place)) (+ at (more p))))
  (define-values (sets removals)
    (for/fold ([sets (for/list ([w (in-list words)]) (let ([at (after (first w))]) (list at (+ at (- (second w) (first w))) (third w) (fourth w))))] [removals '()])
              ([m (in-list marks)])
      (define at (after (first m)))
      (if (third m) (values (cons (list at (add1 at) (second m) (third m)) sets) removals) (values sets (cons (list at (add1 at) (second m)) removals)))))
  (define-values (all-sets all-removals _shift)
    (for/fold ([sets sets] [removals removals] [shift 0]) ([p (in-list in-order)])
      (define at (+ (put-from p) shift))
      (define size (string-length (put-string p)))
      (define around (if (= size 0) (hash) (going-on document (put-from p) (put-to p))))
      (define (its key) (for/list ([s (in-list (put-said p))] #:when (equal? (third s) key)) (cons (first s) (second s))))
      (values (append (for/list ([s (in-list (put-said p))] #:unless (equal? (hash-ref around (third s) #f) (fourth s))) (list* (+ at (first s)) (+ at (second s)) (cddr s))) sets)
              ;; a comment that goes on at both sides is on what is between too
              (append (for*/list ([key (in-hash-keys around)] #:unless (pair? key) [o (in-list (outside 0 size (its key)))]) (list (+ at (car o)) (+ at (cdr o)) key)) removals)
              (+ shift (more p)))))
  (text-change document (for/list ([p (in-list in-order)]) (list (put-from p) (put-to p) (put-string p))) #:set all-sets #:remove all-removals))
;; Those that touch as one: what is said on both sides of the first can end in the second, and would not be said of what is put in between.
(define (touching-as-one puts)
  (reverse
   (for/fold ([l '()]) ([b (in-list puts)])
     (define a (and (pair? l) (first l)))
     (cond [(and a (= (put-to a) (put-from b)))
            (define by (string-length (put-string a)))
            (cons (put (put-from a) (put-to b) (string-append (put-string a) (put-string b))
                       (append (put-said a) (for/list ([s (in-list (put-said b))]) (list* (+ by (first s)) (+ by (second s)) (cddr s)))))
                  (rest l))]
           [else (cons b l)]))))
;; What goes on at both sides of from..to, which what is put there gets by itself.
(define (going-on document from to)
  (define end (rope-length (document-text document)))
  (for/hash ([p (in-list (property-set-in (document-properties document) (max 0 (sub1 from)) (min end (add1 to))))] #:when (and (< (first p) from) (> (second p) to)))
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
;; What the break of a covered cell says: only what is said of the whole document. / And that of a place where the row has no cell.
(define (covered-like said) (for/hash ([(k v) (in-hash (hash-set said 'ends 'cell))] #:when (memq k '(ends word-file word-edges word-other-format word-tracking only-to-read author-restriction))) (values k v)))
(define (none-like said) (hash-set (covered-like said) 'word-no-cell 'none))
;; How a cell looks by itself, which a new one beside it has too.
(define cell-looks '(fill vertical-align cell-margins cell-top cell-end cell-bottom cell-start))
;; An empty cell like the one whose break says this. wide?: with as many columns.
(define (cell-like said name #:wide? [wide? #f])
  (define-values (cell) (hash-set (copied said) 'ends 'cell))
  (define with-shape (for/fold ([h cell]) ([k (in-list (if wide? (cons 'column-span cell-looks) cell-looks))] #:when (hash-has-key? said k)) (hash-set h k (hash-ref said k))))
  ;; a new cell of a Docling document has only its words, also beside one whose letters have a look
  (define with-kind (if (hash-ref said 'word-one-piece #f) (hash-set with-shape 'word-plain #t) with-shape))
  (if (or (hash-ref said 'word-paragraph #f) (hash-ref said 'docling-cell #f)) (hash-set with-kind 'word-paragraph name) with-kind))
;; A new row's cell is in a column that can be a tracked change itself, and is as the others of that one.
(define (cell-of-row said name)
  (for/fold ([h (cell-like said name #:wide? #t)]) ([k (in-list cell-changes)] #:when (hash-has-key? said k)) (hash-set h k (hash-ref said k))))
(define cell-changes '(cell-inserted cell-deleted))
(define (row-like said state)
  (define of (hash-ref said 'word-row))
  (as-inserted (hash-set* (copied said) 'ends 'row 'word-row (if (= (length of) 2) (append of '(new)) of)) state))
(define (as-inserted said state) (if state (hash-set said 'inserted state) said))

;; ---- the table at a place ---------------------------------------------------------------------------------

(define cannot "That part of the document cannot be changed here.")
(define untracked "This goes through merged cells and cannot be tracked. Turn off Track Changes to do it.")
(define unshown "A merged cell here covers words in the file that no program shows. They would come to light or be lost, so nothing was changed.")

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
(define (row-count t) (length (text-table-rows t)))
;; The row and the column after a cell's last.
(define (row-stop cell) (+ (text-table-cell-row cell) (text-table-cell-row-span cell)))
(define (column-stop cell) (+ (text-table-cell-column cell) (text-table-cell-column-span cell)))
;; row and column -> where the break of the cell in that place is, also of one that a merged cell covers
(define (breaks-in document t)
  (define rows
    (for/vector ([r (in-list (text-table-rows t))])
      (for/vector ([at (in-range (text-table-row-from r) (text-table-row-to r))] #:when (eq? (hash-ref (said-at document at) 'ends #f) 'cell)) at)))
  (lambda (r c) (vector-ref (vector-ref rows r) c)))
(define ((starts-in t break-at) r c) (if (= c 0) (text-table-row-from (row-of t r)) (add1 (break-at r (sub1 c)))))
(define (all-cells t) (append-map text-table-row-cells (text-table-rows t)))
(define (merged? cell) (or (> (text-table-cell-row-span cell) 1) (> (text-table-cell-column-span cell) 1)))
(define (none? cell) (eq? (hash-ref (text-table-cell-properties cell) 'word-no-cell #f) 'none))
(define (check-covered! document place) (when (hash-ref (said-at document place) 'word-no-cell #f) (error unshown)))
(define (span-mark cell key n) (list (text-table-cell-break cell) key (and (> n 1) n)))

;; from..to with all that is said of it, and what its last break says instead.
(define (moved-cell document cell to-from to-to last-break)
  (define-values (from break) (values (text-table-cell-from cell) (text-table-cell-break cell)))
  (define size (- break from))
  (put to-from to-to (string-append (rope-ref-string (document-text document) from break) "\n")
       (append (for/list ([p (in-list (property-set-in (document-properties document) from break))])
                 (list (max 0 (- (first p) from)) (min size (- (second p) from)) (third p) (fourth p)))
               (for/list ([(k v) (in-hash last-break)]) (list size (add1 size) k v)))))
(define (with-span said key n) (if (> n 1) (hash-set said key n) (hash-remove said key)))

;; Whether a cell is one of the file's own. One of a Docling document can be so and yet have words that cannot be changed.
(define (own? cell) (for/or ([key (in-list '(word-paragraph docling-cell))]) (and (hash-ref (text-table-cell-properties cell) key #f) #t)))

;; ---- rows -----------------------------------------------------------------------------------------------

(define (row-inserted document selection below? [state #f])
  (define-values (t a b) (table-of document selection))
  (define-values (from to) (chosen-rows a b))
  (if below? (row-put document t to (sub1 to) state) (row-put document t from from state)))
;; The rows of a selection: the first, and the one after the last.
(define (chosen-rows a b) (values (min (text-table-cell-row a) (text-table-cell-row b)) (max (row-stop a) (row-stop b))))

;; Whether a row is all the file's own, so that it can be copied or go.
(define (can-be-copied? t n) (and (text-table-row-break (row-of t n)) (for/and ([c (in-range (text-table-column-count t))]) (let ([cell (text-table-cell-ref t n c)]) (or (none? cell) (own? cell))))))
;; A row above row k, or below all for the one after the last, like row n beside it.
(define (row-put document t k n state)
  (unless (can-be-copied? t n) (error cannot))
  (define at (if (< k (row-count t)) (text-table-row-from (row-of t k)) (text-table-row-to (row-of t (sub1 k)))))
  (define name (cell-names document))
  (define of-row (text-table-row-properties (row-of t n)))
  (define (through? cell) (< (text-table-cell-row cell) k (row-stop cell)))
  (define breaks
    (for/list ([c (in-range (text-table-column-count t))])
      (define cell (text-table-cell-ref t n c))
      (cond [(or (through? cell) (> c (text-table-cell-column cell))) (covered-like of-row)]
            [(none? cell) (none-like of-row)]
            [else (cell-of-row (text-table-cell-properties cell) (name c))])))
  (changed document
           #:put (list (lines-at at (append breaks (list (row-like of-row state)))))
           #:marks (for/list ([cell (in-list (all-cells t))] #:when (through? cell)) (span-mark cell 'row-span (add1 (text-table-cell-row-span cell))))))

;; Tab in the last cell puts in a row of bare breaks (Rally's). The change that does so in a document of this kind; #f when `edits` is not that, or
;; the row cannot be.
(define (row-by-tab document edits state)
  (define at (and (= (length edits) 1) (= (first (first edits)) (second (first edits))) (first (first edits))))
  (define t (and at (< at (rope-length (document-text document))) (eq? (hash-ref (said-at document at) 'ends #f) 'table) (text-table-at document at)))
  (and t (hash-ref (text-table-properties t) 'word-table #f)
       (string=? (third (first edits)) (make-string (add1 (text-table-column-count t)) #\newline))
       (can-be-copied? t (sub1 (row-count t)))
       (row-put document t (row-count t) (sub1 (row-count t)) state)))

;; One merged cell that goes over the whole table, such as a title, is not all of its rows or columns to a person, who would lose the table.
(define (check-meant! a b count what way)
  (when (and (> count 1) (eq? a b))
    (error (format "This cell goes ~a the whole table, so all of it would go. Put the caret in a cell of the ~a that is to go, or use Delete Table." way what))))
(define (rows-deleted document selection)
  (define-values (t a b) (table-of document selection))
  (define-values (from to) (chosen-rows a b))
  (cond
    [(= (- to from) (row-count t)) (check-meant! a b (row-count t) "row" "down") (table-deleted document selection)]
    [else
     (define break-at (breaks-in document t))
     ;; a merged cell that begins here and goes on below does so in its next row
     (define moved
       (for/list ([cell (in-list (all-cells t))] #:when (and (<= from (text-table-cell-row cell) (sub1 to)) (> (row-stop cell) to)))
         (define target (break-at to (text-table-cell-column cell)))
         (check-covered! document target)
         (moved-cell document cell target (add1 target) (with-span (text-table-cell-properties cell) 'row-span (- (row-stop cell) to)))))
     (changed document
              #:put moved
              #:gone (list (cons (text-table-row-from (row-of t from)) (text-table-row-to (row-of t (sub1 to)))))
              #:marks (spans-without t (range from to)))]))

;; What the merged cells that begin above these rows say when the rows are gone: marks, as `changed` has them.
(define (spans-without t gone)
  (for*/list ([cell (in-list (all-cells t))] #:unless (memv (text-table-cell-row cell) gone)
              [n (in-value (count (lambda (r) (< (text-table-cell-row cell) r (row-stop cell))) gone))] #:when (> n 0))
    (span-mark cell 'row-span (- (text-table-cell-row-span cell) n))))
;; Those of these rows that can go by themselves: no merged cell begins in one and goes on in a row that stays.
(define (rows-that-go t rows)
  (define left
    (for/list ([r (in-list rows)]
               #:when (for/and ([cell (in-list (text-table-row-cells (row-of t r)))]) (for/and ([i (in-range r (row-stop cell))]) (memv i rows))))
      r))
  (if (= (length left) (length rows)) rows (rows-that-go t left)))

;; The rows of a selection as deleted, with the words in them. Those that the same person put in go.
(define (rows-struck document selection state)
  (define-values (t a b) (table-of document selection))
  (define-values (from to) (chosen-rows a b))
  (struck document t (for/list ([n (in-range from to)]) (row-of t n)) state))
(define (table-struck document selection state)
  (define-values (t _a _b) (table-of document selection))
  (struck document t (text-table-rows t) state))
(define (struck document t rows state)
  (define (own-row? r) (let ([by (hash-ref (text-table-row-properties r) 'inserted #f)]) (and by (equal? (first by) (first state)))))
  (define-values (gone kept) (partition own-row? rows))
  (define (whole? rows) (let ([its (map text-table-row-index rows)]) (= (length (rows-that-go t its)) (length its))))
  (unless (and (whole? rows) (whole? gone)) (error untracked))
  (unless (andmap text-table-row-break rows) (error cannot))
  (cond
    [(= (length gone) (row-count t)) (whole-table-deleted document t)]
    [else
     (changed document
              #:gone (joined (for/list ([r (in-list gone)]) (cons (text-table-row-from r) (text-table-row-to r))))
              #:marks (append (spans-without t (map text-table-row-index gone))
                              (for/list ([r (in-list kept)] #:unless (hash-ref (text-table-row-properties r) 'deleted #f)) (list (text-table-row-break r) 'deleted state)))
              #:words (for*/list ([r (in-list kept)] [c (in-list (text-table-row-cells r))] #:when (own? c)
                                  [w (in-list (words-to-strike document (text-table-cell-from c) (text-table-cell-break c)))])
                        (list (car w) (cdr w) 'deleted state)))]))
;; What of a cell's text is to be struck through: no break, and nothing that is deleted already.
(define (words-to-strike document from to)
  (define text (document-text document))
  (define lines (for/list ([i (in-range (rope-offset->line text from) (add1 (rope-offset->line text to)))]) (let ([end (rope-line-end text i)]) (cons end (add1 end)))))
  (outside from to (append lines (for/list ([p (in-list (property-set-in (document-properties document) from to))] #:when (eq? (third p) 'deleted)) (cons (first p) (second p))))))

;; ---- columns ---------------------------------------------------------------------------------------------

;; The cells of a column that is to be a tracked change, each with its own break.
(define (column-cells t c)
  (define cells (for/list ([n (in-range (row-count t))]) (text-table-cell-ref t n c)))
  (when (ormap (lambda (cell) (or (merged? cell) (none? cell))) cells) (error untracked))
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
  (define-values (from to) (chosen-columns a b))
  (define-values (k c) (if right? (values to (sub1 to)) (values from from)))     ; before column k, like column c beside it
  (define cells (for/list ([r (in-range (row-count t))]) (text-table-cell-ref t r c)))
  (define (through? cell) (< (text-table-cell-column cell) k (column-stop cell)))
  (unless (andmap (lambda (cell) (or (own? cell) (none? cell))) cells) (error cannot))
  (when (and state (ormap (lambda (cell) (or (through? cell) (none? cell))) cells)) (error untracked))
  (define start-of (starts-in t (breaks-in document t)))
  (define name (cell-names document))
  (define (with-new l new) (let-values ([(before after) (split-at l k)]) (append before (list new) after)))
  (define columns (columns-of t))
  (define its (list-ref columns c))
  (define widths (widths-of t))
  (changed document
           #:put (for/list ([cell (in-list cells)] [r (in-naturals)])
                   (define said (text-table-cell-properties cell))
                   (lines-at (start-of r k)
                             (list (cond [(through? cell) (covered-like said)]
                                         [(none? cell) (none-like said)]
                                         [else (let ([new (cell-like said (name r))]) (if state (hash-set new 'cell-inserted state) new))]))))
           #:marks (append (for/list ([cell (in-list (all-cells t))] #:when (through? cell)) (span-mark cell 'column-span (add1 (text-table-cell-column-span cell))))
                           (column-marks t (with-new columns (if (pair? its) its (list 'new its))) (and widths (as-wide-as (apply + widths) (with-new widths (list-ref widths c))))))))
;; The columns of a selection: the first, and the one after the last.
(define (chosen-columns a b) (values (min (text-table-cell-column a) (text-table-cell-column b)) (max (column-stop a) (column-stop b))))
;; These widths made larger or smaller until they are this wide together, in whole twips, of which 15 are a pixel.
(define (as-wide-as total widths)
  (define by (/ total (apply + widths)))
  (for/list ([w (in-list widths)]) (/ (max 1 (round (* 15 (inexact->exact (* by w))))) 15)))

(define (columns-deleted document selection)
  (define-values (t a b) (table-of document selection))
  (define-values (from to) (chosen-columns a b))
  (define (among cell) (max 0 (- (min to (column-stop cell)) (max from (text-table-cell-column cell)))))     ; how many of its columns go
  (define (goes-on? cell) (and (<= from (text-table-cell-column cell) (sub1 to)) (> (column-stop cell) to)))
  (cond
    [(= (- to from) (text-table-column-count t)) (check-meant! a b (text-table-column-count t) "column" "across") (table-deleted document selection)]
    [(for/or ([cell (in-list (all-cells t))]) (and (> (among cell) 0) (not (own? cell)) (not (none? cell)))) (error cannot)]
    [else
     (define break-at (breaks-in document t))
     (define start-of (starts-in t break-at))
     (changed document
              #:gone (append*
                      (for/list ([r (in-list (text-table-rows t))] [n (in-naturals)])
                        ;; a merged cell that goes on after them stays where it is, and a cell that it covers goes in its place
                        (define stays (findf goes-on? (text-table-row-cells r)))
                        (define c (and stays (text-table-cell-column stays)))
                        (define (stretch from to) (if (< from to) (list (cons (start-of n from) (add1 (break-at n (sub1 to))))) '()))
                        (if stays (append (stretch from c) (stretch (add1 c) (add1 to))) (stretch from to))))
              #:marks (append (for*/list ([cell (in-list (all-cells t))] [n (in-value (among cell))] #:when (< 0 n (text-table-cell-column-span cell)))
                                (span-mark cell 'column-span (- (text-table-cell-column-span cell) n)))
                              (columns-left t (range from to) #f)))]))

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
                  [cells (in-value (for/list ([n (in-range (row-count t))]) (text-table-cell-ref t n c)))]
                  #:when (for/and ([cell (in-list cells)]) (and (not (merged? cell)) (own? cell)))
                  [key (in-list cell-changes)] #:when (andmap (lambda (cell) (state cell key)) cells))
        (list c key cells))
      '()))

;; The columns of a selection as deleted, with the words in them. Those that the same person put in go.
(define (columns-struck document selection state)
  (define-values (t a b) (table-of document selection))
  (define all (let-values ([(from to) (chosen-columns a b)]) (range from to)))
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

;; ---- merged cells ----------------------------------------------------------------------------------------------

;; The rectangle with the two cells in its corners, larger where a merged cell reaches out of it: its first row and column, and those after its last.
(define (rectangle t a b)
  (let grow ([top (min (text-table-cell-row a) (text-table-cell-row b))] [left (min (text-table-cell-column a) (text-table-cell-column b))]
             [bottom (max (row-stop a) (row-stop b))] [right (max (column-stop a) (column-stop b))])
    (define inside (for*/list ([r (in-range top bottom)] [c (in-range left right)]) (text-table-cell-ref t r c)))
    (define-values (top* left* bottom* right*)
      (values (apply min (map text-table-cell-row inside)) (apply min (map text-table-cell-column inside)) (apply max (map row-stop inside)) (apply max (map column-stop inside))))
    (if (and (= top top*) (= left left*) (= bottom bottom*) (= right right*)) (values top left bottom right) (grow top* left* bottom* right*))))

;; One cell of those between the two that a selection begins and ends in. The words of each are in it, a paragraph or more for each that has any.
(define (cells-merged document selection)
  (define-values (t a b) (table-of document selection))
  (define-values (top left bottom right) (rectangle t a b))
  (define cells
    (for*/list ([r (in-range top bottom)] [cell (in-list (text-table-row-cells (row-of t r)))] #:when (<= left (text-table-cell-column cell) (sub1 right))) cell))
  (when (null? (rest cells)) (error "Select the cells first that are to be one."))
  (define (changed-by-row? r) (let ([said (text-table-row-properties (row-of t r))]) (or (hash-ref said 'inserted #f) (hash-ref said 'deleted #f))))
  (when (or (for*/or ([cell (in-list cells)] [key (in-list cell-changes)]) (hash-ref (text-table-cell-properties cell) key #f))
            (and (> (- bottom top) 1) (ormap changed-by-row? (range top bottom))))
    (error "A row or column here is a tracked change. Accept or reject that first."))
  (unless (andmap (lambda (cell) (all-shown? document cell)) cells) (error "One of these cells has something that cannot be moved here, so they cannot be merged."))
  (define into (first cells))
  (define (words? cell) (< (text-table-cell-from cell) (text-table-cell-break cell)))
  (define moving (filter words? (rest cells)))
  (define break (text-table-cell-break into))
  (define of-into (text-table-cell-properties into))
  (define (as-the-cell said)
    (define looking (for/fold ([h said]) ([k (in-list cell-looks)]) (if (hash-has-key? of-into k) (hash-set h k (hash-ref of-into k)) (hash-remove h k))))
    (with-span (with-span (hash-set looking 'ends 'cell) 'row-span (- bottom top)) 'column-span (- right left)))
  (define (as-a-paragraph said) (for/fold ([h (hash-set said 'ends 'cell-paragraph)]) ([k (in-list (list* 'row-span 'column-span cell-looks))]) (hash-remove h k)))
  (changed document
           #:put (append (for/list ([cell (in-list moving)])
                           (define said (as-a-paragraph (text-table-cell-properties cell)))
                           (moved-cell document cell (add1 break) (add1 break) (if (eq? cell (last moving)) (as-the-cell said) said)))
                         (for/list ([cell (in-list (rest cells))])
                           (define at (text-table-cell-break cell))
                           (put (text-table-cell-from cell) (add1 at) "\n" (for/list ([(k v) (in-hash (covered-like (text-table-cell-properties cell)))]) (list 0 1 k v)))))
           #:gone (if (or (null? moving) (words? into)) '() (list (cons (text-table-cell-from into) (add1 break))))
           #:marks (cond [(null? moving) (list (span-mark into 'row-span (- bottom top)) (span-mark into 'column-span (- right left)))]
                         [(words? into) (cons (list break 'ends 'cell-paragraph) (for/list ([k (in-list (list* 'row-span 'column-span cell-looks))]) (list break k #f)))]
                         [else '()])))
;; Whether every paragraph of a cell can be changed: none is in a content control or in a table in the cell.
(define (all-shown? document cell)
  (define text (document-text document))
  (for/and ([i (in-range (rope-offset->line text (text-table-cell-from cell)) (add1 (rope-offset->line text (text-table-cell-break cell))))])
    (define said (said-at document (rope-line-end text i)))
    (and (or (hash-ref said 'word-paragraph #f) (eq? (hash-ref said 'word-break #f) 'line)) #t)))

;; The merged cell that the caret is in as the cells it was made of, with its words in the first.
(define (cell-split document selection)
  (define-values (t cell _b) (table-of document selection))
  (unless (merged? cell) (error "This cell is not a merged one."))
  (unless (own? cell) (error cannot))
  (define break-at (breaks-in document t))
  (define name (cell-names document))
  (define-values (row column said) (values (text-table-cell-row cell) (text-table-cell-column cell) (text-table-cell-properties cell)))
  (define places (for*/list ([r (in-range row (row-stop cell))] [c (in-range column (column-stop cell))] #:unless (and (= r row) (= c column))) (break-at r c)))
  (for ([at (in-list places)]) (check-covered! document at))
  (changed document
           #:put (for/list ([at (in-list places)] [i (in-naturals)])
                   (put at (add1 at) "\n" (for/list ([(k v) (in-hash (cell-like said (name i)))]) (list 0 1 k v))))
           #:marks (list (span-mark cell 'row-span 1) (span-mark cell 'column-span 1))))

;; ---- a whole table ------------------------------------------------------------------------------------------

(define (table-deleted document selection)
  (define-values (t _a _b) (table-of document selection))
  (whole-table-deleted document t))
(define (whole-table-deleted document t)
  (define-values (from to) (values (text-table-from t) (text-table-to t)))
  (when (and (= from 0) (= to (rope-length (document-text document)))) (error "The table is all there is in the document. Type a line below it first."))
  (changed document #:gone (list (cons from to))))

;; What a table that is put in looks like, as rackmac-docx/tables.rkt writes it: thin lines, and Word's usual margins.
(define new-lines '(2/3 2/3))
(define new-margins '(0 36/5 0 36/5))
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
            (list (hash 'ends 'table 'word-table 'new 'word-columns (make-list columns '(new 0)) 'column-widths widths 'table-lines new-lines 'cell-margins new-margins 'word-file file))
            (if line-below? (list plain-line) '())))
  (changed document #:put (list (lines-at at breaks))))
(define (hash-remove* h keys) (for/fold ([h h]) ([k (in-list keys)]) (hash-remove h k)))
