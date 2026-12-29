#lang racket/base
;; The rows and columns of a changed text's tables back into the document (docs/WORD-PROCESSOR.md, step 6): the first thing that write.rkt
;; does. The breaks of a table say which row and column of the file each one was, or which one it is like (text.rkt). So a table's own
;; rows and cells stay the very ones they were, a new one is an empty copy, and what is in the cells is write.rkt's to compare: the paragraph
;; in a new cell gets the id that the text has for it.
;;
;; Which cells there are, and how many rows and columns each has, is as the breaks say too, with Rally's spans. A paragraph is told by its id, so one that is in
;; another cell of the text than in the file, as when cells were merged, is put in that cell here: write.rkt only changes what is in a paragraph. What the text
;; does not show of a cell that is merged into another, such as a bookmark, goes with it.
;;
;; A new table goes in the body before the paragraph that follows it, or after the one before it. Lines that are new and stand beside it are made here
;; too, as write.rkt puts a new line in the paragraph that comes after it, which would be the table's first cell.
(require racket/contract/base racket/list racket/set "grid.rkt" "model.rkt" "ops.rkt" "ranges.rkt" "text.rkt" "xml.rkt" (submod "ops.rkt" internals))
(provide (contract-out
          ;; The document with the tables of the text, and the text with the ids of the paragraphs that were made.
          [with-tables (-> docx? word-text? (values docx? word-text?))]))

;; ---- the tables of a text ---------------------------------------------------------------------------

;; id: 'word-table. widths: in twips, or #f. rows: (cons 'word-row places) each, with a place for each column.
;; from, to: where it is in the text, with its last break.
(struct wanted (id columns widths rows from to))
;; ids: of the paragraphs in it, #f for one that is only shown, the last one's last. none?: the row has no cell there.
(struct place (ids across down none?))

(define ((places t) key)
  (for*/hasheqv ([s (in-list (word-text-settings t))] #:when (eq? (third s) key) [i (in-range (first s) (second s))]) (values i (fourth s))))

(define (wanted-tables t)
  (define-values (ends ids rows tables columns widths across down no-cell)
    (apply values (map (places t) '(ends word-paragraph word-row word-table word-columns column-widths column-span row-span word-no-cell))))
  (define-values (found _paragraphs _places _rows _from)
    (for/fold ([found '()] [paragraphs '()] [its-places '()] [its-rows '()] [from 0]) ([c (in-string (word-text-string t))] [i (in-naturals)] #:when (char=? c #\newline))
      (define (id) (hash-ref ids i #f))
      (case (hash-ref ends i #f)
        [(cell-paragraph) (values found (cons (id) paragraphs) its-places its-rows from)]
        [(cell)
         (define here (place (reverse (cons (id) paragraphs)) (hash-ref across i 1) (hash-ref down i 1) (eq? (hash-ref no-cell i #f) 'none)))
         (values found '() (cons here its-places) its-rows from)]
        [(row) (values found '() '() (cons (cons (hash-ref rows i #f) (reverse its-places)) its-rows) from)]
        [(table)
         (define its-widths (hash-ref widths i #f))
         (values (cons (wanted (hash-ref tables i #f) (hash-ref columns i #f) (and its-widths (map (lambda (w) (round (* 15 w))) its-widths))
                               (reverse its-rows) from (add1 i))
                       found)
                 '() '() '() (add1 i))]
        [else (values found '() '() '() (add1 i))])))
  (reverse found))

;; What a file has for a row: a cell for each that begins there, and one for each that goes on from above. down: how many rows it has, or #f for one that goes
;; on. ids: as a place's, or #f.
(struct piece (column across down ids) #:transparent)
(define (shape p) (list (piece-column p) (piece-across p) (piece-down p)))
;; rows: a list of places each -> a list of pieces each
(define (pieces-of rows)
  (define taken (make-hash))      ; (cons row column) -> #t, or the piece that goes on there
  (for/list ([its-places (in-list rows)] [r (in-naturals)])
    (define left (list-tail rows r))
    (for*/list ([(p c) (in-indexed its-places)]
                [there (in-value (hash-ref taken (cons r c) #f))]
                #:unless (or (eq? there #t) (and (not there) (place-none? p))))
      (cond
        [there there]
        [else
         (define across (min (place-across p) (- (length its-places) c)))
         (define down (min (place-down p) (length left)))
         (for* ([i (in-range down)] [j (in-range across)] #:unless (= i j 0))
           (hash-set! taken (cons (+ r i) (+ c j)) (if (= j 0) (piece c across #f #f) #t)))
         (piece c across down (place-ids p))]))))
(define (pieces-of-file placed-rows)
  (for/list ([cells (in-list placed-rows)] [i (in-naturals 1)])
    (for/list ([c (in-list cells)])
      (piece (placed-column c) (placed-span c) (and (not (eq? (placed-merge c) 'continue)) (rows-covered c (list-tail placed-rows i))) #f))))

(define (with-tables d t)
  (define all (filter wanted-id (wanted-tables t)))
  (define-values (new old) (partition (lambda (w) (eq? (wanted-id w) 'new)) all))
  (define by-id (for/hasheqv ([w (in-list old)]) (values (wanted-id w) w)))
  (define numbers (numbered-tables d))
  (define used #f)
  (define (fresh)
    (unless used (set! used (used-paragraph-ids d)))
    (define-values (id paraId) (fresh-paragraph-id d used))
    (empty-paragraph id #f paraId))
  (define body
    (append* (for/list ([b (in-list (docx-body d))])
               (define number (hash-ref numbers b #f))
               (cond [(not number) (list b)]
                     [(hash-ref by-id number #f) => (lambda (w) (list (changed b w fresh)))]
                     [else '()]))))
  (define d1 (if (and (= (length body) (length (docx-body d))) (andmap eq? body (docx-body d))) d (docx-with-body d (with-whole-ranges (docx-body d) body))))
  (if (null? new) (values d1 t) (with-new-tables d1 t new fresh)))

;; ---- a table of the document --------------------------------------------------------------------------

(define (changed t w fresh)
  (define rows (filter row? (tbl-kids t)))
  (define originals (list->vector rows))
  (define placed-rows (list->vector (place-rows rows)))
  (define count (table-columns (table-widths t) (vector->list placed-rows)))
  (define-values (columns widths) (values (wanted-columns w) (wanted-widths w)))
  (define sources (map car (wanted-rows w)))
  (define wanted-pieces (pieces-of (map cdr (wanted-rows w))))
  (define same-columns? (equal? columns (range count)))

  ;; which cell of the file each paragraph is in, and the paragraph
  (define-values (owners paragraphs)
    (for*/fold ([owners (hash)] [paragraphs (hash)]) ([cells (in-vector placed-rows)] [c (in-list cells)] [k (in-list (cell-kids (placed-cell c)))] #:when (para? k))
      (values (hash-set owners (para-id k) (placed-cell c)) (hash-set paragraphs (para-id k) k))))
  (define wanted-somewhere (for*/set ([ps (in-list wanted-pieces)] [p (in-list ps)] [id (in-list (or (piece-ids p) '()))] #:when (string? id)) id))

  ;; The cell of the file that has this row and column, #f for one that was made since. like?: of a new one, that which it is like.
  (define (cell-of r c #:like? [like? #f])
    (define-values (source column) (values (list-ref sources r) (list-ref columns c)))
    (and (or like? (not (or (pair? column) (pair? (cddr source)))))
         (cell-over (vector-ref placed-rows (second source)) (if (pair? column) (second column) column))))

  (define same?
    (and same-columns?
         (equal? (map cdr sources) (map list (range (vector-length originals))))
         (equal? (map (lambda (ps) (map shape ps)) wanted-pieces) (map (lambda (ps) (map shape ps)) (pieces-of-file (vector->list placed-rows))))
         (for*/and ([(ps r) (in-indexed wanted-pieces)] [p (in-list ps)] #:when (piece-ids p))
           (define its (placed-cell (cell-of r (piece-column p))))
           (for/and ([id (in-list (piece-ids p))]) (or (not (string? id)) (eq? (hash-ref owners id #f) its))))))

  (define used (mutable-seteq))      ; the cells of the file that have a place
  (define (use! c) (and c (not (set-member? used c)) (begin (set-add! used c) c)))
  (define (made-cell r p)
    (define c (piece-column p))
    (define like (cell-of r c #:like? #t))
    (define its (cell-of r c))
    (define goes-on? (and its (eq? (placed-merge its) 'continue)))
    (define (its-own? id) (and (string? id) (eq? (hash-ref owners id #f) (placed-cell its))))
    (define ids (piece-ids p))
    (define own
      (cond [(not its) #f]
            [(not ids) (and goes-on? (use! (placed-cell its)))]
            ;; the first cell of a merged one, whose row is gone
            [goes-on? (use! (for/or ([id (in-list ids)]) (hash-ref owners id #f)))]
            [(or (= (placed-column its) (list-ref columns c)) (ormap its-own? ids)) (use! (placed-cell its))]
            [else #f]))
    (define base (or own (cell '() (if like (properties-like (placed-cell like)) '()))))
    (define with-its-words
      (cond [ids (filled base ids (if like (last-look (placed-cell like)) #f) (left-behind r p own))]
            [own own]
            [else (struct-copy cell base [kids (append (cell-kids base) (list (fresh)))])]))
    (define width (and widths (or (not same-columns?) (not (= (placed-span (or like (placed 0 1 #f base))) (piece-across p))))
                       (for/sum ([w (in-list (drop widths c))] [_ (in-range (piece-across p))]) w)))
    (shaped with-its-words (piece-across p) (cond [(not (piece-down p)) 'continue] [(> (piece-down p) 1) 'restart] [else #f]) width))

  ;; The cell with these paragraphs in this order: its own, those of other cells, and new ones. Its own that the text no longer has come before one that it has,
  ;; so that write.rkt joins them to that one.
  (define (filled c ids look before)
    (define here (list->set (filter string? ids)))
    (define (stays? k) (not (and (para? k) (set-member? wanted-somewhere (para-id k)) (not (set-member? here (para-id k))))))
    (define (wanted-here? k) (and (para? k) (set-member? here (para-id k))))
    (define-values (properties others) (partition properties? (filter stays? (cell-kids c))))
    (define-values (out left)
      (for/fold ([out '()] [left (append before others)]) ([id (in-list ids)] #:when (string? id))
        (define-values (passed from) (splitf-at left (lambda (k) (not (wanted-here? k)))))
        (cond [(and (pair? from) (equal? (para-id (first from)) id)) (values (append (list (first from)) (reverse passed) out) (rest from))]
              [else (values (cons (hash-ref paragraphs id (lambda () (empty-paragraph id look))) (append (reverse passed) out)) from)])))
    (define kids (append properties (reverse out) left))
    (cond [(not (ormap para? kids)) (struct-copy cell c [kids (append kids (list (fresh)))])]
          [(and (= (length kids) (length (cell-kids c))) (andmap eq? kids (cell-kids c))) c]
          [else (struct-copy cell c [kids kids])]))

  ;; What the text does not have of the cells that this one now covers.
  (define (left-behind r p own)
    (append*
     (for*/list ([i (in-range (or (piece-down p) 1))] [j (in-range (piece-across p))]
                 [its (in-value (cell-of (+ r i) (+ (piece-column p) j)))]
                 #:when (and its (not (eq? (placed-merge its) 'continue)) (not (eq? (placed-cell its) own)) (eqv? (placed-column its) (list-ref columns (+ (piece-column p) j)))))
       (filter (lambda (k) (not (or (properties? k) (and (para? k) (or (null? (para-kids k)) (set-member? wanted-somewhere (para-id k)))))))
               (cell-kids (placed-cell its))))))

  (define (made r)
    (define source (list-ref sources r))
    (define its-row (vector-ref originals (second source)))
    (define pieces (list-ref wanted-pieces r))
    (define cells (for/list ([p (in-list pieces)]) (made-cell r p)))
    (define with-its
      (cond [(pair? (cddr source)) (new-row its-row cells)]
            [(let ([old (filter cell? (row-kids its-row))]) (and (= (length cells) (length old)) (andmap eq? cells old))) its-row]
            [else (with-cells its-row cells)]))
    (if (or same-columns? (null? pieces))
        with-its
        (with-gaps with-its (piece-column (first pieces)) (- (length columns) (piece-column (last pieces)) (piece-across (last pieces))))))
  (cond
    [same? t]
    [else
     ;; what stands between the rows stays where it is, and new rows come before the next old one that is left
     (define-values (kids left)
       (for/fold ([kids '()] [left (range (length sources))]) ([k (in-list (tbl-kids t))])
         (cond
           [(not (row? k)) (values (cons k kids) left)]
           [else
            (define-values (before from)
              (splitf-at left (lambda (r) (let ([source (list-ref sources r)]) (not (and (null? (cddr source)) (eq? (vector-ref originals (second source)) k)))))))
            (if (null? from)
                (values kids left)
                (values (append (reverse (map made (append before (list (first from))))) kids) (rest from)))])))
     (define all (append (reverse kids) (map made left)))
     (struct-copy tbl t [kids (if same-columns? all (with-grid all columns widths))])]))
(define (in-indexed l) (in-parallel l (in-naturals)))
(define (properties? k) (and (x? k) (eq? (x-name k) 'w:tcPr)))

;; The row with these cells. What stands between two of its own, such as the beginning of a bookmark, stays in front of the first cell after it that is left.
(define (with-cells r cells)
  (define-values (before from) (splitf-at (row-kids r) (lambda (k) (not (cell? k)))))
  (define (paragraphs c) (for/list ([k (in-list (cell-kids c))] #:when (para? k)) (para-id k)))
  (define (place-of c) (let ([ids (paragraphs c)]) (index-where cells (lambda (new) (for/or ([id (in-list (paragraphs new))]) (member id ids))))))
  ;; the last first: which new cell each mark stands in front of
  (define-values (marks _at)
    (for/fold ([marks '()] [at (length cells)]) ([k (in-list (reverse from))])
      (if (cell? k) (values marks (min at (or (place-of k) at))) (values (cons (cons at k) marks) at))))
  (define (marks-at i) (for/list ([m (in-list marks)] #:when (= (car m) i)) (cdr m)))
  (struct-copy row r [kids (append before (append* (for/list ([c (in-list cells)] [i (in-naturals)]) (append (marks-at i) (list c)))) (marks-at (length cells)))]))

;; The row with no cells in so many columns at its start and its end. One that says nothing of its end goes on saying nothing.
(define (with-gaps r before after)
  (define (said p name) (let ([k (x-kid p name)]) (and k (string->number (or (x-attr k 'w:val) "")))))
  (define (of p)
    (for/fold ([p p]) ([name (in-list '(w:gridBefore w:gridAfter))] [width (in-list '(w:wBefore w:wAfter))] [n (in-list (list before after))]
                       #:when (let ([now (said p name)]) (and now (not (= now n)))))
      (define others (without p (list name width)))
      (if (= n 0) others (struct-copy x others [kids (cons (x name (list (cons 'w:val (number->string n))) '()) (x-kids others))]))))
  (struct-copy row r [kids (for/list ([k (in-list (row-kids r))]) (if (and (x? k) (eq? (x-name k) 'w:trPr)) (of k) k))]))

;; An empty row like this one. It is no heading that is repeated on each page, and no tracked change.
(define (new-row r cells)
  (define properties
    (for*/list ([k (in-list (row-kids r))] #:when (and (x? k) (memq (x-name k) '(w:trPr w:tblPrEx))))
      (without k '(w:tblHeader w:cnfStyle w:ins w:del w:trPrChange w:tblPrExChange))))
  (row '() (append properties cells)))

;; What a new cell has from the one it is like, and its paragraph. How far it is merged is its own.
(define (properties-like c) (for/list ([k (in-list (cell-kids c))] #:when (properties? k)) (without k '(w:cnfStyle w:vMerge w:cellIns w:cellDel w:cellMerge w:tcPrChange))))
(define (last-look c) (let ([p (for/last ([k (in-list (cell-kids c))] #:when (para? k)) k)]) (and p (para-ppr p))))
(define (empty-paragraph id ppr [paraId #f]) (para id (if paraId (list (cons 'w14:paraId paraId)) '()) (copied-ppr ppr) '()))

(define (without e names) (struct-copy x e [kids (filter (lambda (k) (not (and (x? k) (memq (x-name k) names)))) (x-kids e))]))

;; ---- spans and widths -----------------------------------------------------------------------------------

(define (twips name w) (x name (list (cons 'w:w (number->string w)) '(w:type . "dxa")) '()))
(define (value name v) (x name (list (cons 'w:val v)) '()))
;; The cell with so many columns. merge: as place-rows says it. width: in twips, or #f to leave it, but for a cell that has other columns than it had.
(define (shaped c across merge width)
  (define properties (or (findf properties? (cell-kids c)) (x 'w:tcPr '() '())))
  (define now-across (let ([k (x-kid properties 'w:gridSpan)]) (or (and k (string->number (or (x-attr k 'w:val) ""))) 1)))
  (define its-merge (x-kid properties 'w:vMerge))
  (define now-merge (and its-merge (if (equal? (x-attr its-merge 'w:val) "restart") 'restart 'continue)))
  ;; a merged cell of one row says the same as one that is not merged
  (define merge* (if (and (not merge) (eq? now-merge 'restart)) 'restart merge))
  (cond
    [(and (not width) (= across now-across) (eq? merge* now-merge)) c]
    [else
     (define-values (before others) (splitf-at (x-kids (without properties '(w:tcW w:gridSpan w:vMerge))) (lambda (k) (and (x? k) (eq? (x-name k) 'w:cnfStyle)))))
     ;; in the order of the schema: w:cnfStyle, w:tcW, w:gridSpan, w:vMerge, the others
     (define kids
       (append before
               (cond [width (list (twips 'w:tcW width))] [(= across now-across) (x-kids-named properties 'w:tcW)] [else '()])
               (if (> across 1) (list (value 'w:gridSpan (number->string across))) '())
               (case merge* [(restart) (list (value 'w:vMerge "restart"))] [(continue) (list (x 'w:vMerge '() '()))] [else '()])
               others))
     (struct-copy cell c [kids (cons (struct-copy x properties [kids kids]) (remq properties (cell-kids c)))])]))

(define (with-grid kids columns widths)
  (define (grid-of g)
    (define its (x-kids-named g 'w:gridCol))
    (define (like c) (let ([n (if (pair? c) (second c) c)]) (if (< n (length its)) (list-ref its n) (x 'w:gridCol '() '()))))
    (struct-copy x g [kids (if widths
                               (for/list ([w (in-list widths)]) (x 'w:gridCol (list (cons 'w:w (number->string w))) '()))
                               (map like columns))]))
  (define (properties-of p)
    (define w (x-kid p 'w:tblW))
    (if (and widths w (equal? (x-attr w 'w:type) "dxa"))
        (struct-copy x p [kids (for/list ([k (in-list (x-kids p))]) (if (eq? k w) (twips 'w:tblW (apply + widths)) k))])
        p))
  (for/list ([k (in-list kids)])
    (cond [(not (x? k)) k] [(eq? (x-name k) 'w:tblGrid) (grid-of k)] [(eq? (x-name k) 'w:tblPr) (properties-of k)] [else k])))

;; ---- a new table --------------------------------------------------------------------------------------

(define cell-margin 108)      ; twips, at both sides
;; Its edge is in line with the words around it, also in a file that would have it out by the margin of its cells.
(define (new-table w fresh out-by-margin?)
  (define (line side) (x side '((w:val . "single") (w:sz . "4") (w:space . "0") (w:color . "auto")) '()))
  (define widths (wanted-widths w))
  (tbl '() (append
            (list (x 'w:tblPr '() (list (x 'w:tblW '((w:w . "0") (w:type . "auto")) '())
                                        (twips 'w:tblInd (if out-by-margin? cell-margin 0))
                                        (x 'w:tblBorders '() (map line '(w:top w:left w:bottom w:right w:insideH w:insideV)))
                                        (x 'w:tblCellMar '() (list (twips 'w:left cell-margin) (twips 'w:right cell-margin)))))
                  (x 'w:tblGrid '() (for/list ([w (in-list widths)]) (x 'w:gridCol (list (cons 'w:w (number->string w))) '()))))
            (for/list ([pieces (in-list (pieces-of (map cdr (wanted-rows w))))])
              (row '() (for/list ([p (in-list pieces)])
                         (define paragraphs (for/list ([id (in-list (or (piece-ids p) '()))] #:when (string? id)) (empty-paragraph id #f)))
                         (shaped (cell '() (if (null? paragraphs) (list (fresh)) paragraphs)) (piece-across p)
                                 (cond [(not (piece-down p)) 'continue] [(> (piece-down p) 1) 'restart] [else #f])
                                 (for/sum ([w (in-list (drop widths (piece-column p)))] [_ (in-range (piece-across p))]) w))))))))

;; ids: place of a break -> id, changed as paragraphs are made
(define (with-new-tables d t new fresh)
  (define s (word-text-string t))
  (define length (string-length s))
  (define ends ((places t) 'ends))
  (define used (used-paragraph-ids d))
  (define out-by-margin? (tables-out-by-margin? d))
  (define-values (body ids)
    (for/fold ([body (docx-body d)] [ids ((places t) 'word-paragraph)]) ([w (in-list new)])
      ;; the breaks of the lines at one side: those that are new, nearest first, and the one after them, or #f
      (define (beside at next)
        (let loop ([at at] [new-ones '()])
          (define b (next at))
          (if (and b (not (hash-ref ends b #f)) (eq? (hash-ref ids b #f) 'new)) (loop b (cons b new-ones)) (values (reverse new-ones) b))))
      (define-values (above before) (beside (wanted-from w) (lambda (at) (for/first ([i (in-range (sub1 at) -1 -1)] #:when (char=? (string-ref s i) #\newline)) i))))
      (define-values (below after) (beside (sub1 (wanted-to w)) (lambda (at) (for/first ([i (in-range (add1 at) length)] #:when (char=? (string-ref s i) #\newline)) i))))
      (define (own b) (and b (not (hash-ref ends b #f)) (hash-ref ids b #f)))
      (define-values (id after?) (if (own after) (values (own after) #f) (values (own before) #t)))
      (define at (and id (index-where body (lambda (b) (and (para? b) (equal? (para-id b) id))))))
      (unless at (refuse "a table was put where the document cannot have one"))
      (define ppr (para-ppr (list-ref body at)))
      (define (made breaks)
        (for/lists (paragraphs named) ([b (in-list breaks)])
          (define-values (id paraId) (fresh-paragraph-id d used))
          (values (empty-paragraph id ppr paraId) (cons b id))))
      (define-values (over names) (made (reverse above)))
      (define-values (under more-names) (made (if after? below '())))
      (define-values (first-part last-part) (split-at body (if after? (add1 at) at)))
      (values (append first-part over (list (new-table w fresh out-by-margin?)) under last-part)
              (for/fold ([ids ids]) ([n (in-list (append names more-names))]) (hash-set ids (car n) (cdr n))))))
  (values (docx-with-body d body)
          (word-text s (append (for/list ([(at id) (in-hash ids)]) (list at (add1 at) 'word-paragraph id))
                               (filter (lambda (s) (not (eq? (third s) 'word-paragraph))) (word-text-settings t))))))
