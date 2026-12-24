#lang racket/base
;; The rows and columns of a changed text's tables back into the document (docs/WORD-EDITOR.md, step 6): the first thing that write.rkt
;; does. The breaks of a table say which row and column of the file each one was, or which one it is like (text.rkt). So a table's own
;; rows and cells stay the very ones they were, a new one is an empty copy, and what is in the cells is write.rkt's to compare: the paragraph
;; in a new cell gets the id that the text has for it.
;;
;; A new table goes in the body before the paragraph that follows it, or after the one before it. Lines that are new and stand beside it are made here
;; too, as write.rkt puts a new line in the paragraph that comes after it, which would be the table's first cell.
(require racket/contract/base racket/list "model.rkt" "ops.rkt" "text.rkt" "xml.rkt" (submod "ops.rkt" internals))
(provide (contract-out
          ;; The document with the tables of the text, and the text with the ids of the paragraphs that were made.
          [with-tables (-> docx? word-text? (values docx? word-text?))]))

;; ---- the tables of a text ---------------------------------------------------------------------------

;; id: 'word-table. widths: in twips, or #f. rows: (cons 'word-row ids) each, with the id of the last paragraph for each column, or #f.
;; from, to: where it is in the text, with its last break.
(struct wanted (id columns widths rows from to))

(define ((places t) key)
  (for*/hasheqv ([s (in-list (word-text-settings t))] #:when (eq? (third s) key) [i (in-range (first s) (second s))]) (values i (fourth s))))

(define (wanted-tables t)
  (define-values (ends ids rows tables columns widths)
    (apply values (map (places t) '(ends word-paragraph word-row word-table word-columns column-widths))))
  (define-values (found _slots _rows _from)
    (for/fold ([found '()] [slots '()] [its-rows '()] [from 0]) ([c (in-string (word-text-string t))] [i (in-naturals)] #:when (char=? c #\newline))
      (case (hash-ref ends i #f)
        [(cell) (values found (cons (hash-ref ids i #f) slots) its-rows from)]
        [(row) (values found '() (cons (cons (hash-ref rows i #f) (reverse slots)) its-rows) from)]
        [(cell-paragraph) (values found slots its-rows from)]
        [(table)
         (define its-widths (hash-ref widths i #f))
         (values (cons (wanted (hash-ref tables i #f) (hash-ref columns i #f) (and its-widths (map (lambda (w) (round (* 15 w))) its-widths))
                               (reverse its-rows) from (add1 i))
                       found)
                 '() '() (add1 i))]
        [else (values found '() '() (add1 i))])))
  (reverse found))

(define (with-tables d t)
  (define all (filter wanted-id (wanted-tables t)))
  (define-values (new old) (partition (lambda (w) (eq? (wanted-id w) 'new)) all))
  (define by-id (for/hasheqv ([w (in-list old)]) (values (wanted-id w) w)))
  (define numbers (numbered-tables (docx-body d)))
  (define body
    (append* (for/list ([b (in-list (docx-body d))])
               (define number (hash-ref numbers b #f))
               (cond [(not number) (list b)]
                     [(hash-ref by-id number #f) => (lambda (w) (list (changed b w)))]
                     [else '()]))))
  (define d1 (if (and (= (length body) (length (docx-body d))) (andmap eq? body (docx-body d))) d (docx-with-body d body)))
  (if (null? new) (values d1 t) (with-new-tables d1 t new)))

;; ---- a table of the document --------------------------------------------------------------------------

(define (changed t w)
  (define rows (filter row? (tbl-kids t)))
  (define count (table-columns (table-widths t) (map place-cells rows)))
  (define columns (wanted-columns w))
  (define same-columns? (equal? columns (range count)))
  (cond
    [(and same-columns? (equal? (map (lambda (r) (rest (car r))) (wanted-rows w)) (map list (range (length rows))))) t]
    [else
     (define originals (list->vector rows))
     (define (made r)
       (define source (car r))
       (define its-row (vector-ref originals (second source)))
       (define cells (cells-in its-row columns (cdr r) (and (not same-columns?) (wanted-widths w))))
       (cond [(pair? (cddr source)) (new-row its-row cells (cdr r))]
             [same-columns? its-row]
             [else (with-cells its-row (map cdr cells))]))
     ;; what stands between the rows stays where it is, and new rows come before the next old one that is left
     (define-values (kids left)
       (for/fold ([kids '()] [left (wanted-rows w)]) ([k (in-list (tbl-kids t))])
         (cond
           [(not (row? k)) (values (cons k kids) left)]
           [else
            (define-values (before from) (splitf-at left (lambda (r) (not (and (null? (cddar r)) (eq? (vector-ref originals (second (car r))) k))))))
            (if (null? from)
                (values kids left)
                (values (append (reverse (map made (append before (list (first from))))) kids) (rest from)))])))
     (define all (append (reverse kids) (map made left)))
     (struct-copy tbl t [kids (if same-columns? all (with-grid all columns (wanted-widths w)))])]))

;; The cells of a row for these columns, each with the number of its own: (cons column cell).
(define (cells-in r columns ids widths)
  (define placed-cells (place-cells r))
  (define (at n) (for/first ([c (in-list placed-cells)] #:when (= (placed-column c) n)) c))
  (for*/list ([(c i) (in-indexed columns)] [id (in-value (list-ref ids i))]
              [its (in-value (at (if (pair? c) (second c) c)))] #:when its)
    (define one (if (pair? c) (empty-cell (placed-cell its) id) (placed-cell its)))
    (cons i (if widths (with-width one (for/sum ([w (in-list (drop widths i))] [_ (in-range (placed-span its))]) w)) one))))
(define (in-indexed l) (in-parallel l (in-naturals)))

(define (with-cells r cells)
  (define-values (before from) (splitf-at (row-kids r) (lambda (k) (not (cell? k)))))
  (struct-copy row r [kids (append before cells (filter (lambda (k) (not (cell? k))) from))]))

;; An empty row like this one. It is no heading that is repeated on each page, and no tracked change.
(define (new-row r cells ids)
  (define properties
    (for*/list ([k (in-list (row-kids r))] #:when (and (x? k) (memq (x-name k) '(w:trPr w:tblPrEx))))
      (without k '(w:tblHeader w:cnfStyle w:ins w:del w:trPrChange w:tblPrExChange))))
  (row '() (append properties (for/list ([c (in-list cells)]) (empty-cell (cdr c) (list-ref ids (car c)))))))

(define (empty-cell c id)
  (define last-paragraph (for/last ([k (in-list (cell-kids c))] #:when (para? k)) k))
  (cell '() (append (for/list ([k (in-list (cell-kids c))] #:when (and (x? k) (eq? (x-name k) 'w:tcPr)))
                      (without k '(w:cnfStyle w:cellIns w:cellDel w:cellMerge w:tcPrChange)))
                    (list (empty-paragraph id (and last-paragraph (para-ppr last-paragraph)))))))
(define (empty-paragraph id ppr [paraId #f]) (para id (if paraId (list (cons 'w14:paraId paraId)) '()) (copied-ppr ppr) '()))

(define (without e names) (struct-copy x e [kids (filter (lambda (k) (not (and (x? k) (memq (x-name k) names)))) (x-kids e))]))

;; ---- widths ------------------------------------------------------------------------------------------

(define (twips name w) (x name (list (cons 'w:w (number->string w)) '(w:type . "dxa")) '()))
(define (with-width c w)
  (define properties (or (for/first ([k (in-list (cell-kids c))] #:when (and (x? k) (eq? (x-name k) 'w:tcPr))) k) (x 'w:tcPr '() '())))
  (define-values (before others) (splitf-at (x-kids (without properties '(w:tcW))) (lambda (k) (and (x? k) (eq? (x-name k) 'w:cnfStyle)))))
  (struct-copy cell c [kids (cons (struct-copy x properties [kids (append before (list (twips 'w:tcW w)) others)]) (remq properties (cell-kids c)))]))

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

(define (new-table w)
  (define (line side) (x side '((w:val . "single") (w:sz . "4") (w:space . "0") (w:color . "auto")) '()))
  (define widths (wanted-widths w))
  (tbl '() (append
            (list (x 'w:tblPr '() (list (x 'w:tblW '((w:w . "0") (w:type . "auto")) '())
                                        (x 'w:tblBorders '() (map line '(w:top w:left w:bottom w:right w:insideH w:insideV)))))
                  (x 'w:tblGrid '() (for/list ([w (in-list widths)]) (x 'w:gridCol (list (cons 'w:w (number->string w))) '()))))
            (for/list ([r (in-list (wanted-rows w))])
              (row '() (for/list ([id (in-list (cdr r))] [w (in-list widths)])
                         (with-width (cell '() (list (empty-paragraph id #f))) w)))))))

;; ids: place of a break -> id, changed as paragraphs are made
(define (with-new-tables d t new)
  (define s (word-text-string t))
  (define length (string-length s))
  (define ends ((places t) 'ends))
  (define used (used-paragraph-ids d))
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
      (values (append first-part over (list (new-table w)) under last-part)
              (for/fold ([ids ids]) ([n (in-list (append names more-names))]) (hash-set ids (car n) (cdr n))))))
  (values (docx-with-body d body)
          (word-text s (append (for/list ([(at id) (in-hash ids)]) (list at (add1 at) 'word-paragraph id))
                               (filter (lambda (s) (not (eq? (third s) 'word-paragraph))) (word-text-settings t))))))
