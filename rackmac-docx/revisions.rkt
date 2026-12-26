#lang racket/base
;; Accepting and rejecting tracked changes as pure functions over the model
;; (docs/RICH-DOCUMENTS-DESIGN.md §1, §3.3 rule 8). One resolver serves Accept All, Reject All and
;; Accept or Reject by author: it asks a `decide` function about every revision it meets and gets
;; back 'accept, 'reject or #f (leave it as it is).
;;
;; The rules, for each kind:
;; - w:ins / w:moveTo: accept unwraps, reject removes. w:del / w:moveFrom: accept removes, reject
;;   unwraps and turns w:delText back into w:t (w:delInstrText into w:instrText). Children are
;;   resolved before their wrapper, so a deletion nested in someone else's insertion behaves as
;;   in Word: accepting both removes the text, rejecting both removes it too.
;; - w:rPrChange (in a run's or a paragraph mark's w:rPr): accept drops it; reject puts back the
;;   properties it holds. w:pPrChange: the same, keeping the current mark formatting (w:rPr) and
;;   section properties (w:sectPr), which a w:pPrChange never contains. Any other *PrChange
;;   (tables, rows, cells, sections): accept drops it, reject restores its properties.
;; - A paragraph-mark revision (w:pPr/w:rPr/w:ins or w:del): when the mark goes (an accepted
;;   deletion, a rejected insertion) the paragraph joins the one after it, and the joined
;;   paragraph keeps the following paragraph's properties, because its mark is the one that
;;   survives. A join passes over a table that the same resolution removes entirely. With no
;;   paragraph after it (end of a cell or body, or a table that stays), the mark stays and only
;;   the revision is cleared.
;; - Row revisions (w:trPr/w:ins, w:trPr/w:del): accept or reject the whole row.
;; - Moves: w:moveFrom resolves like a deletion and w:moveTo like an insertion, so accepting a move
;;   leaves the text only at its destination and rejecting it only at its origin; a moved paragraph
;;   mark resolves like a deleted or inserted one; and the move's range markers
;;   (w:moveFromRangeStart/End, w:moveToRangeStart/End) go once the move is resolved, an end found
;;   by its start's w:id since ends carry no author. Cell insertions and deletions are skipped and
;;   counted, but for whole columns, which accept-all and reject-all answer.
;;
;; Selection is by author, never by w:id: ids need not be unique across kinds (pandoc writes
;; w:id="1" on an insertion and a deletion alike), so an id names nothing reliably.
(require racket/list racket/set racket/string "grid.rkt" "xml.rkt" "package.rkt" "model.rkt")
(provide with-columns-answered resolve-revisions accept-all reject-all accept-by-author reject-by-author
         resolve-docx (struct-out revision) list-revisions
         unwrap-deleted range-markers)       ; for revision-changes.rkt

(struct revision (kind author date text) #:transparent)

(define (attr attrs name) (cond [(assq name attrs) => cdr] [else #f]))

;; ---- inlines -------------------------------------------------------------------------------

(define (del->text e)
  (cond
    [(x? e)
     (define name (case (x-name e) [(w:delText) 'w:t] [(w:delInstrText) 'w:instrText] [else (x-name e)]))
     (x name (x-attrs e) (map del->text (x-kids e)))]
    [else e]))

(define (unwrap-deleted i)
  (cond
    [(run? i) (struct-copy run i [items (map del->text (run-items i))])]
    [(rev? i) (struct-copy rev i [kids (map unwrap-deleted (rev-kids i))])]
    [(wrap? i) (struct-copy wrap i [kids (map unwrap-deleted (wrap-kids i))])]
    [else i]))

(define change-names '(w:rPrChange w:pPrChange w:tblPrChange w:trPrChange w:tcPrChange
                       w:sectPrChange w:tblGridChange w:tblPrExChange))

;; keep: names of the current element's children that the change element never holds.
(define (resolve-prop-change e decide keep)
  (cond
    [(not (x? e)) e]
    [else
     (define ch (for/first ([k (in-list (x-kids e))] #:when (and (x? k) (memq (x-name k) change-names))) k))
     (define d (and ch (decide (string->symbol (substring (symbol->string (x-name ch)) 2)) (x-attrs ch))))
     (case d
       [(accept) (struct-copy x e [kids (remq ch (x-kids e))])]
       [(reject)
        (define old (for/first ([k (in-list (x-kids ch))] #:when (x? k)) k))
        (define kept (filter (lambda (k) (and (x? k) (memq (x-name k) keep))) (x-kids e)))
        (struct-copy x e [kids (append (if old (x-kids old) '()) kept)])]
       [else e])]))

(define (resolve-rpr rpr decide)
  (and rpr (resolve-prop-change rpr decide '())))

(define (resolve-inlines kids decide)
  (append*
   (for/list ([i (in-list kids)])
     (cond
       [(run? i) (list (struct-copy run i [rpr (resolve-rpr (run-rpr i) decide)]))]
       [(rev? i)
        (define inner (resolve-inlines (rev-kids i) decide))
        (define inserted? (memq (rev-kind i) '(ins moveTo)))
        (case (decide (rev-kind i) (rev-attrs i))
          [(accept) (if inserted? inner (marks-in inner))]
          [(reject) (if inserted? (marks-in inner) (map unwrap-deleted inner))]
          [else (list (struct-copy rev i [kids inner]))])]
       ;; a link or a field whose words all went goes too, with its address; what only marks a place stays
       [(wrap? i)
        (define inner (resolve-inlines (wrap-kids i) decide))
        (cond [(and (andmap marker-only? inner) (not (andmap marker-only? (wrap-kids i)))) (filter x? inner)]
              [else (list (struct-copy wrap i [kids inner]))])]
       [(resolved-range-marker? i) '()]
       [else (list i)]))))

;; What marks a place and is half of a pair, whose other half can stand elsewhere: it stays when the words round it go.
(define (marks-in kids)
  (append* (for/list ([i (in-list kids)])
             (cond [(rev? i) (marks-in (rev-kids i))]
                   [(wrap? i) (marks-in (wrap-kids i))]
                   [(and (x? i) (memq (x-name i) '(w:bookmarkStart w:bookmarkEnd w:commentRangeStart w:commentRangeEnd w:permStart w:permEnd))) (list i)]
                   [else '()]))))

;; The w:ids of move ranges whose move this resolution resolves (set by resolve-revisions).
(define resolved-move-ranges (make-parameter (hash)))
(define range-starts '((w:moveFromRangeStart . moveFrom) (w:moveToRangeStart . moveTo)))
(define range-markers '(w:moveFromRangeStart w:moveFromRangeEnd w:moveToRangeStart w:moveToRangeEnd))
(define (resolved-range-marker? i)
  (and (x? i) (memq (x-name i) range-markers) (hash-ref (resolved-move-ranges) (x-attr i 'w:id) #f)))
(define (move-ranges-resolved bs decide)
  (define h (make-hash))
  (define (look i)
    (cond
      [(and (x? i) (assq (x-name i) range-starts))
       => (lambda (p) (when (decide (cdr p) (x-attrs i)) (hash-set! h (x-attr i 'w:id) #t)))]
      [(rev? i) (for-each look (rev-kids i))]
      [(wrap? i) (for-each look (wrap-kids i))]
      [(para? i) (for-each look (para-kids i))]
      [(tbl? i) (for* ([r (in-list (tbl-kids i))] #:when (row? r) [c (in-list (row-kids r))] #:when (cell? c)) (for-each look (cell-kids c)))]
      [else (void)]))
  (for-each look bs)
  h)

;; ---- paragraphs and the mark ---------------------------------------------------------------

(define mark-kinds '((w:ins . mark-ins) (w:del . mark-del) (w:moveFrom . moveFrom) (w:moveTo . moveTo)))

(define (mark-element ppr)
  (define rpr (and ppr (x-kid ppr 'w:rPr)))
  (and rpr (for/first ([k (in-list (x-kids rpr))] #:when (and (x? k) (assq (x-name k) mark-kinds))) k)))

(define (clear-mark ppr)
  (define rpr (x-kid ppr 'w:rPr))
  (define rpr2 (struct-copy x rpr [kids (filter (lambda (k) (not (and (x? k) (assq (x-name k) mark-kinds)))) (x-kids rpr))]))
  (struct-copy x ppr [kids (if (null? (x-kids rpr2))
                               (remq rpr (x-kids ppr))
                               (for/list ([k (in-list (x-kids ppr))]) (if (eq? k rpr) rpr2 k)))]))

;; -> (values paragraph mark-goes?)
(define (resolve-para p decide)
  (define ppr0 (para-ppr p))
  (define ppr1 (and ppr0
                    (let* ([e (resolve-prop-change ppr0 decide '(w:rPr w:sectPr))]
                           [rpr (x-kid e 'w:rPr)]
                           [e (if rpr
                                  (struct-copy x e [kids (for/list ([k (in-list (x-kids e))])
                                                           (if (eq? k rpr) (resolve-rpr rpr decide) k))])
                                  e)]
                           [sect (x-kid e 'w:sectPr)])
                      (if sect
                          (struct-copy x e [kids (for/list ([k (in-list (x-kids e))])
                                                   (if (eq? k sect) (resolve-prop-change sect decide '(w:headerReference w:footerReference)) k))])
                          e))))
  (define m (mark-element ppr1))
  (define kind (and m (cdr (assq (x-name m) mark-kinds))))
  (define d (and m (decide kind (x-attrs m))))
  (define goes? (or (and (memq kind '(mark-del moveFrom)) (eq? d 'accept)) (and (memq kind '(mark-ins moveTo)) (eq? d 'reject))))
  (define ppr (if (memq d '(accept reject)) (clear-mark ppr1) ppr1))
  ;; A paragraph with nothing to resolve stays the very same object: the view's projection cache
  ;; (projection.rkt) recognizes it, so one Accept re-derives the paragraphs it touched, not all of them.
  (define kids (resolve-inlines (para-kids p) decide))
  (values (if (and (equal? ppr ppr0) (equal? kids (para-kids p))) p (struct-copy para p [ppr ppr] [kids kids])) goes?))

;; ---- blocks --------------------------------------------------------------------------------

(define (row-mark r)
  (define trpr (for/first ([k (in-list (row-kids r))] #:when (and (x? k) (eq? (x-name k) 'w:trPr))) k))
  (define m (and trpr (for/first ([k (in-list (x-kids trpr))] #:when (and (x? k) (memq (x-name k) '(w:ins w:del)))) k)))
  (values trpr m))

(define (resolve-row r decide)
  (define-values (trpr m) (row-mark r))
  (define kind (and m (if (eq? (x-name m) 'w:ins) 'row-ins 'row-del)))
  (define d (and m (decide kind (x-attrs m))))
  (cond
    [(or (and (eq? kind 'row-del) (eq? d 'accept)) (and (eq? kind 'row-ins) (eq? d 'reject))) '()]
    [else
     (list
      (struct-copy row r
                   [kids (for/list ([k (in-list (row-kids r))])
                           (cond
                             [(eq? k trpr)
                              (define cleared (if d (struct-copy x trpr [kids (remq m (x-kids trpr))]) trpr))
                              (resolve-prop-change cleared decide '())]
                             [(cell? k) (struct-copy cell k [kids (resolve-blocks (cell-kids k) decide)])]
                             [(x? k) (resolve-prop-change k decide '())]
                             [else k]))]))]))

(define (resolve-table t decide)
  (define kids (append* (for/list ([k (in-list (tbl-kids t))])
                          (cond [(row? k) (resolve-row k decide)]
                                [(x? k) (list (resolve-prop-change k decide '()))]
                                [else (list k)]))))
  (struct-copy tbl t [kids (if (= (length kids) (length (tbl-kids t))) kids (with-merges-begun kids))]))
;; When the row is gone in which a merged cell began, the cell below that went on with it is where it begins.
(define (with-merges-begun kids)
  (define begun
    (for*/seteq ([cells (in-list (place-rows (filter row? kids)))] [c (in-list cells)]
                 #:when (and (eq? (placed-merge c) 'restart) (goes-on? (placed-cell c))))
      (placed-cell c)))
  (define (begin-merge e) (struct-copy x e [attrs (cons '(w:val . "restart") (filter (lambda (a) (not (eq? (car a) 'w:val))) (x-attrs e)))]))
  (define (with-merge e change) (struct-copy x e [kids (for/list ([k (in-list (x-kids e))]) (if (and (x? k) (eq? (x-name k) 'w:vMerge)) (change k) k))]))
  (define (of-cell c)
    (struct-copy cell c [kids (for/list ([k (in-list (cell-kids c))]) (if (and (x? k) (eq? (x-name k) 'w:tcPr)) (with-merge k begin-merge) k))]))
  (for/list ([r (in-list kids)])
    (if (and (row? r) (for/or ([k (in-list (row-kids r))]) (set-member? begun k)))
        (struct-copy row r [kids (for/list ([k (in-list (row-kids r))]) (if (set-member? begun k) (of-cell k) k))])
        r)))
(define (goes-on? c)
  (define properties (element-in (cell-kids c) 'w:tcPr))
  (define merge (and properties (x-kid properties 'w:vMerge)))
  (and merge (not (equal? (x-attr merge 'w:val) "restart"))))

;; True for an inline that shows nothing: a position marker, or a run, revision or container
;; holding only empty text.
(define (marker-only? i)
  (cond
    [(run? i) (for/and ([it (in-list (run-items i))]) (and (x? it) (memq (x-name it) '(w:t w:delText)) (string=? (x-text it) "")))]
    [(rev? i) (andmap marker-only? (rev-kids i))]
    [(wrap? i) (andmap marker-only? (wrap-kids i))]
    [(x? i) (and (memq (x-name i) pass-over) #t)]
    [else #t]))

;; Islands a paragraph join may pass over: they mark positions, not content.
(define pass-over '(w:bookmarkStart w:bookmarkEnd w:commentRangeStart w:commentRangeEnd w:proofErr
                    w:permStart w:permEnd w:moveFromRangeStart w:moveFromRangeEnd
                    w:moveToRangeStart w:moveToRangeEnd))

(define (resolve-blocks bs decide)
  ;; carry: #f, or (cons inlines carrier) -- paragraphs whose mark went, waiting to join the next.
  (define out '())
  (define (emit! b) (set! out (cons b out)))
  (define carry #f)
  ;; A pending join with nowhere to go: if nothing visible is left, the paragraph was inserted
  ;; or deleted whole and goes entirely (its zero-width markers stay, at block level);
  ;; otherwise it stays, with its mark revision cleared.
  (define (flush!)
    (when carry
      (define carrier (cdr carry))
      (cond
        [(andmap marker-only? (car carry))
         (for ([m (in-list (car carry))] #:when (x? m)) (emit! m))]
        [else
         (emit! (struct-copy para carrier [ppr (let ([pp (para-ppr carrier)]) (if (mark-element pp) (clear-mark pp) pp))]
                             [kids (car carry)]))])
      (set! carry #f)))
  (for ([b (in-list bs)])
    (cond
      [(para? b)
       (define-values (p goes?) (resolve-para b decide))
       (define joined (if carry (struct-copy para p [kids (append (car carry) (para-kids p))]) p))
       (set! carry #f)
       (if goes? (set! carry (cons (para-kids joined) joined)) (emit! joined))]
;; A table whose rows were all removed goes too (a w:tbl needs a w:tr), and a pending join
      ;; passes over it: in that view the paragraphs on either side are neighbours.
      [(tbl? b) (let ([t (resolve-table b decide)]) (when (ormap row? (tbl-kids t)) (flush!) (emit! t)))]
      [(resolved-range-marker? b) (void)]
      [(and (x? b) (memq (x-name b) pass-over)) (emit! b)]
      [(and (x? b) (eq? (x-name b) 'w:sectPr))
       (flush!) (emit! (resolve-prop-change b decide '(w:headerReference w:footerReference)))]
      [else (flush!) (emit! b)]))
  (flush!)
  (reverse out))

;; -> (values blocks skipped), skipped counting the revisions `decide` left in place.
(define (resolve-revisions bs decide)
  (define skipped 0)
  (define (counting kind attrs)
    (define d (decide kind attrs))
    (unless d (set! skipped (add1 skipped)))
    d)
  (define result (parameterize ([resolved-move-ranges (move-ranges-resolved bs decide)])
                   (resolve-blocks bs counting)))
  (values result skipped))

(define (all-but-cells d) (lambda (kind attrs) (if (eq? kind 'cell) #f d)))
(define (by-author who d)
  (lambda (kind attrs) (and (not (eq? kind 'cell)) (equal? (attr attrs 'w:author) who) d)))

(define (accept-all bs) (let-values ([(r n) (resolve-revisions (with-columns-answered bs #t) (all-but-cells 'accept))]) r))
(define (reject-all bs) (let-values ([(r n) (resolve-revisions (with-columns-answered bs #f) (all-but-cells 'reject))]) r))

;; Columns that are inserted or deleted in every row of a table are made final or taken back. Cells that are so by themselves, and those of a column that a
;; merged cell goes through, are left, since what becomes of the other columns is not plain.
(define (with-columns-answered bs accept?)
  (for/list ([b (in-list bs)]) (if (tbl? b) (table-with-columns-answered b accept?) b)))
(define (table-with-columns-answered t accept?)
  (define rows (filter row? (tbl-kids t)))
  (define (marked? c name) (let ([p (element-in (cell-kids c) 'w:tcPr)]) (and p (x-kid p name) #t)))
  (define plain?
    (and (pair? rows) (not (ormap contents (tbl-kids t)))
         (for*/and ([r (in-list rows)] [k (in-list (row-kids r))]) (if (cell? k) (not (marked? k 'w:hMerge)) (not (contents k))))))
  (define placed-rows (if plain? (place-rows rows) '()))
  (define count (table-columns (table-widths t) placed-rows))
  (define (columns-with name)
    (for/list ([i (in-range (if plain? count 0))]
               #:when (for/and ([cells (in-list placed-rows)] [n (in-naturals 1)])
                        (define c (cell-at cells i))
                        (and c (= (placed-span c) 1) (not (eq? (placed-merge c) 'continue)) (= (rows-covered c (list-tail placed-rows n)) 1) (marked? (placed-cell c) name))))
      i))
  (define-values (inserted deleted) (values (columns-with 'w:cellIns) (columns-with 'w:cellDel)))
  (define-values (gone kept) (if accept? (values deleted inserted) (values inserted deleted)))
  (define (without-mark c)
    (define p (element-in (cell-kids c) 'w:tcPr))
    (struct-copy cell c [kids (for/list ([k (in-list (cell-kids c))])
                                (if (eq? k p) (struct-copy x p [kids (filter (lambda (o) (not (and (x? o) (memq (x-name o) '(w:cellIns w:cellDel))))) (x-kids p))]) k))]))
  (define (of-row r cells)
    (define column-of (for/hasheq ([c (in-list cells)]) (values (placed-cell c) (placed-column c))))
    (struct-copy row r [kids (for/list ([k (in-list (row-kids r))] #:unless (and (cell? k) (memv (hash-ref column-of k) gone)))
                               (if (and (cell? k) (memv (hash-ref column-of k) kept)) (without-mark k) k))]))
  (cond
    [(and (null? gone) (null? kept)) t]
    [else
     (define all-gone? (= (length gone) count))
     (define answered (for/hasheq ([r (in-list rows)] [cells (in-list placed-rows)]) (values r (of-row r cells))))
     (struct-copy tbl t
                  [kids (for/list ([k (in-list (tbl-kids t))] #:unless (and all-gone? (row? k)))
                          (cond [(row? k) (hash-ref answered k)]
                                [(and (x? k) (eq? (x-name k) 'w:tblGrid))
                                 (struct-copy x k [kids (for/list ([v (in-list (x-elements k))] [i (in-naturals)] #:unless (memv i gone)) v)])]
                                [else k]))])]))
(define (accept-by-author bs who) (let-values ([(r n) (resolve-revisions bs (by-author who 'accept))]) r))
(define (reject-by-author bs who) (let-values ([(r n) (resolve-revisions bs (by-author who 'reject))]) r))

;; The whole document: the body, and every other place that holds paragraphs, by what it is and not by the name of its part: headers, footers, notes, comments,
;; text boxes, which are deep in a drawing, and content controls. -> (values docx skipped)
;; A content control that was itself put in or taken out has a pair of marks round its beginning and one round its end, whose ends name no author. Taking away
;; the control leaves what is in it.
(define control-marks
  '((w:customXmlInsRangeStart . ins) (w:customXmlMoveToRangeStart . moveTo) (w:customXmlDelRangeStart . del) (w:customXmlMoveFromRangeStart . moveFrom)))
(define control-mark-ends '(w:customXmlInsRangeEnd w:customXmlMoveToRangeEnd w:customXmlDelRangeEnd w:customXmlMoveFromRangeEnd))
(define (with-controls-answered root decide)
  (define answers (make-hash))   ; id -> whether the control goes
  (let look ([e root])
    (define kind (assq (x-name e) control-marks))
    (when kind
      (define answer (decide (cdr kind) (x-attrs e)))
      (when answer (hash-set! answers (x-attr e 'w:id) (eq? (eq? answer 'accept) (and (memq (cdr kind) '(del moveFrom)) #t)))))
    (for ([k (in-list (x-kids e))] #:when (x? k)) (look k)))
  (define (answered? k) (and (x? k) (or (assq (x-name k) control-marks) (memq (x-name k) control-mark-ends)) (hash-has-key? answers (x-attr k 'w:id))))
  (define (inside e)
    (define-values (kids _goes?)
      (for/fold ([out '()] [goes? #f] #:result (values (reverse out) goes?)) ([k (in-list (x-kids e))])
        (cond [(answered? k) (values out (and (assq (x-name k) control-marks) (hash-ref answers (x-attr k 'w:id))))]
              [(not (x? k)) (values (cons k out) goes?)]
              [(and goes? (eq? (x-name k) 'w:sdt)) (values (append (reverse (let ([content (x-kid (inside k) 'w:sdtContent)]) (if content (x-kids content) '()))) out) #f)]
              [else (values (cons (inside k) out) #f)])))
    (if (and (= (length kids) (length (x-kids e))) (andmap eq? kids (x-kids e))) e (struct-copy x e [kids kids])))
  (if (hash-empty? answers) root (inside root)))


;; Changes in what the model keeps whole: the look of a cell, the number of a paragraph in a list, and formulas. A formula's structure that was itself put in or
;; taken out says so in its m:ctrlPr, and is left where the structure would have to go. The same element when nothing in it changed.
(define (with-kept-parts-answered e decide)
  (define (pieces k)          ; what stands for a child of a formula's element
    (define kind (and (x? k) (assq (x-name k) mark-kinds)))
    (define answer (and kind (decide (string->symbol (substring (symbol->string (x-name k)) 2)) (x-attrs k))))
    (define stays? (eq? (eq? answer 'accept) (and (memq (and (x? k) (x-name k)) '(w:ins w:moveTo)) #t)))
    (cond [(not answer) (list k)]
          [stays? (x-kids k)]
          [(eq? (x-name e) 'm:ctrlPr) (list k)]
          [else '()]))
  (define its
    (case (x-name e)
      [(w:tcPr) (resolve-prop-change e decide '(w:cellIns w:cellDel w:cellMerge))]
      [(w:pPr)
       (define numbers (x-kid e 'w:numPr))
       (define mark (and numbers (x-kid numbers 'w:ins)))
       (define answer (and mark (decide 'ins (x-attrs mark))))
       (define old (and numbers (x-kid numbers 'w:numberingChange)))      ; only tells what the number was
       (define gone (append (if answer (list mark) '()) (if (and old (decide 'numberingChange (x-attrs old))) (list old) '())))
       (cond [(eq? answer 'reject) (struct-copy x e [kids (remq numbers (x-kids e))])]
             [(null? gone) e]
             [else (struct-copy x e [kids (for/list ([k (in-list (x-kids e))]) (if (eq? k numbers) (struct-copy x k [kids (remq* gone (x-kids k))]) k))])])]
      [else (if (and (regexp-match? #rx"^m:" (symbol->string (x-name e))) (ormap (lambda (k) (and (x? k) (assq (x-name k) mark-kinds))) (x-kids e)))
                (struct-copy x e [kids (append-map pieces (x-kids e))])
                e)]))
  (define kids (for/list ([k (in-list (x-kids its))]) (if (x? k) (with-kept-parts-answered k decide) k)))
  (if (andmap eq? kids (x-kids its)) its (struct-copy x its [kids kids])))

(define story-containers '(w:hdr w:ftr w:footnote w:endnote w:comment w:txbxContent w:docPartBody))
(define (resolve-docx d decide)
  (define skipped 0)
  (define (resolved kids)
    (define-values (r n) (resolve-revisions (x->blocks kids) decide))
    (set! skipped (+ skipped n))
    (blocks->x r))
  ;; A content control has what stands where it does: paragraphs, or a part of one, or rows or cells of a table. Marks can stand before it.
  (define (resolved-content kids)
    (define (one-of . names) (findf (lambda (k) (and (x? k) (memq (x-name k) names))) kids))
    (define first-one (or (one-of 'w:p 'w:tbl) (one-of 'w:tr) (one-of 'w:tc) (findf x? kids)))
    (define (inside outer) (append-map x-kids (filter x? (resolved (list (outer kids))))))
    (define (element name) (lambda (kids) (x name '() kids)))
    (case (and first-one (x-name first-one))
      [(w:p w:tbl w:sdt) (if (ormap (lambda (k) (and (x? k) (memq (x-name k) '(w:p w:tbl)))) kids) (resolved kids) (inside (element 'w:p)))]
      [(w:tr) (inside (element 'w:tbl))]
      [(w:tc) (append-map x-kids (inside (lambda (kids) (x 'w:tbl '() (list (x 'w:tr '() kids))))))]
      [else (inside (element 'w:p))]))
  ;; the same element when nothing in it changed
  (define (with-stories e)
    (define kids (map (lambda (k) (if (x? k) (with-stories k) k)) (x-kids e)))
    (cond [(or (memq (x-name e) story-containers) (eq? (x-name e) 'w:sdtContent))
           (let ([new (if (eq? (x-name e) 'w:sdtContent) (resolved-content kids) (resolved kids))]) (if (equal? new (x-kids e)) e (struct-copy x e [kids new])))]
          [(andmap eq? kids (x-kids e)) e]
          [else (struct-copy x e [kids kids])]))
  (define p (docx->package d))
  (define with-all
    (for*/fold ([to p]) ([name (in-list (package-names p))] #:when (regexp-match? #rx"[.]xml$" name)
                         [xd (in-value (with-handlers ([exn:fail:user? (lambda (_e) #f)]) (package-xdoc p name)))] #:when xd)   ; another program's may not be readable
      (define root (with-stories (with-kept-parts-answered (with-controls-answered (xdoc-root xd) decide) decide)))
      (if (eq? root (xdoc-root xd)) to (package-set to name (struct-copy xdoc xd [root root])))))
  (define new (if (eq? with-all p) d (open-docx with-all)))
  (define-values (body n) (resolve-revisions (docx-body new) decide))
  (values (docx-with-body new body) (+ skipped n)))

;; ---- listing -------------------------------------------------------------------------------

(define (list-revisions bs)
  (define out '())
  (define (add! kind attrs text) (set! out (cons (revision kind (attr attrs 'w:author) (attr attrs 'w:date) text) out)))
  (define (scan-props e)
    (when (x? e)
      (for ([k (in-list (x-kids e))] #:when (and (x? k) (memq (x-name k) change-names)))
        (add! (string->symbol (substring (symbol->string (x-name k)) 2)) (x-attrs k) ""))))
  (define (scan-inlines kids)
    (for ([i (in-list kids)])
      (cond
        [(run? i) (scan-props (run-rpr i))]
        [(rev? i) (add! (rev-kind i) (rev-attrs i) (para-text (para #f '() #f (list i)) #:view 'all))
                  (scan-inlines (rev-kids i))]
        [(wrap? i) (scan-inlines (wrap-kids i))])))
  (let scan ([bs bs])
    (for ([b (in-list bs)])
      (cond
        [(para? b)
         (scan-props (para-ppr b))
         (define m (mark-element (para-ppr b)))
         (when m (add! (cdr (assq (x-name m) mark-kinds)) (x-attrs m) ""))
         (scan-inlines (para-kids b))]
        [(tbl? b)
         (for ([r (in-list (tbl-kids b))] #:when (row? r))
           (define-values (trpr m) (row-mark r))
           (when m (add! (if (eq? (x-name m) 'w:ins) 'row-ins 'row-del) (x-attrs m) ""))
           (for ([c (in-list (row-kids r))] #:when (cell? c)) (scan (cell-kids c))))])))
  (reverse out))
