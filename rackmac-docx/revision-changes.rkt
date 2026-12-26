#lang racket/base
;; Tracked changes of a changed text back into the document (docs/WORD-PROCESSOR.md, step 6), for write.rkt: which letters, breaks and rows are inserted
;; or deleted, by whom and when, and what formatting was changed. A state is what the text says of a place (text.rkt): (list author time), or #f.
(require racket/contract/base racket/list "model.rkt" "revisions.rkt" "track.rkt" "xml.rkt" (submod "ops.rkt" internals))
(define state/c (or/c #f (list/c (or/c #f string?) (or/c #f string?))))
(provide (contract-out
          ;; The kids with from..to inserted and deleted as said, whatever they were before.
          [with-state (-> list? exact-nonnegative-integer? exact-nonnegative-integer? state/c state/c list?)]
          ;; The same for the break at the end of a paragraph.
          [with-break-state (-> para? state/c state/c para?)]
          ;; The kids so that something can go in at this offset, also when it is in words that are deleted.
          [apart (-> list? exact-nonnegative-integer? list?)]
          ;; A row of one of the body's tables inserted and deleted as said, by the numbers that text.rkt gives.
          [with-row-state (-> docx? exact-nonnegative-integer? exact-nonnegative-integer? state/c state/c docx?)]
          ;; Cells of the body's tables inserted and deleted as said: the id of the last paragraph of each -> its two states. The file can say only one of them.
          [with-cell-states (-> docx? (hash/c string? (list/c state/c state/c)) docx?)]
          ;; A run's or a break's w:rPr, or a paragraph, whose formatting is a tracked change no longer: with what was there before when back? is true.
          [answered-rpr (-> (or/c #f x?) boolean? (or/c #f x?))]
          [answered-mark (-> para? boolean? para?)]
          [answered-paragraph (-> para? boolean? para?)]
          ;; These properties as a tracked change of the old ones.
          [changed-rpr (-> (or/c #f x?) (or/c #f x?) state/c x?)]
          [changed-paragraph (-> para? (or/c #f x?) state/c para?)]
          ;; Without the marks for where something was moved, once nothing in the document is moved.
          [without-idle-moves (-> docx? docx?)]
          ;; The attributes of a change of this state, with an id of its own.
          [attributes (-> state/c list?)]))

(define (deletion? k) (and (rev? k) (memq (rev-kind k) '(del moveFrom)) #t))
(define (width kids) (for/sum ([u (in-list (measure-kids kids '()))]) (unit-w u)))
(define (attributes state)
  (append (list (cons 'w:id (number->string (next-id!))) (cons 'w:author (or (first state) "Author"))) (if (second state) (list (cons 'w:date (second state))) '())))

;; ---- letters ------------------------------------------------------------------------------------------

(define (apart kids at)
  (define units (measure-kids kids '()))
  (define-values (kind i inner) (locate units at))
  (define k (and (eq? kind 'inside) (unit-v (list-ref units i))))
  (define (instead . new) (append (take kids i) new (drop kids (add1 i))))
  (cond
    [(deletion? k)
     (define-values (before after _split?) (cut-kids (apart (rev-kids k) inner) '() inner #:any-depth? #t))
     (instead (struct-copy rev k [kids before]) (struct-copy rev k [attrs (cons (cons 'w:id (number->string (next-id!))) (filter (lambda (a) (not (eq? (car a) 'w:id))) (rev-attrs k)))] [kids after]))]
    [(rev? k) (instead (struct-copy rev k [kids (apart (rev-kids k) inner)]))]
    [(wrap? k) (instead (struct-copy wrap k [kids (apart (wrap-kids k) inner)]))]
    [else kids]))

(define (with-state kids from to inserted deleted)
  (define-values (left rest _split?) (cut-kids (apart kids from) '() from))
  (define-values (its right _split-too?) (cut-kids (apart rest (- to from)) '() (- to from)))
  ;; a change that a cut left with no letters has the beginning or the end of a field in it, which goes with the rest of the field
  (define (empty-change? k) (and (rev? k) (zero? (width (list k)))))
  (define-values (before its-start) (splitf-at-right left empty-change?))
  (define-values (its-end after) (splitf-at right empty-change?))
  (append before (marked (bare (append its-start its its-end)) inserted deleted) after))

;; Without the changes round them.
(define (bare kids)
  (append* (for/list ([k (in-list kids)])
             (cond [(deletion? k) (map unwrap-deleted (bare (rev-kids k)))]
                   [(rev? k) (bare (rev-kids k))]
                   [(wrap? k) (list (struct-copy wrap k [kids (bare (wrap-kids k))]))]
                   [else (list k)]))))
;; Runs that stand together are one change. A link is not in a change but has it in it, as Word writes it, and what only marks a place stays outside.
(define (marked kids inserted deleted)
  (define (in-change? k) (or (run? k) (and (x? k) (positive? (width (list k))))))
  (define (changed runs)
    (define gone (if deleted (list (rev 'del (attributes deleted) (map (lambda (k) (if (run? k) (deleted-run k) k)) runs))) runs))
    (if inserted (list (rev 'ins (attributes inserted) gone)) gone))
  (let loop ([kids kids])
    (cond
      [(null? kids) '()]
      [(in-change? (first kids)) (let-values ([(runs others) (splitf-at kids in-change?)]) (append (changed runs) (loop others)))]
      [(wrap? (first kids)) (cons (struct-copy wrap (first kids) [kids (marked (wrap-kids (first kids)) inserted deleted)]) (loop (rest kids)))]
      [else (cons (first kids) (loop (rest kids)))])))

;; ---- breaks and rows ----------------------------------------------------------------------------------

(define (without-named kids names) (filter (lambda (k) (not (and (x? k) (memq (x-name k) names)))) kids))

(define (with-break-state p inserted deleted)
  (define ppr (or (para-ppr p) (x 'w:pPr '() '())))
  (define rpr (x-kid ppr 'w:rPr))
  (define kids
    (append (if inserted (list (x 'w:ins (attributes inserted) '())) '())
            (if deleted (list (x 'w:del (attributes deleted) '())) '())
            (if rpr (without-named (x-kids rpr) '(w:ins w:del w:moveFrom w:moveTo)) '())))
  (define others (without-named (x-kids ppr) '(w:rPr)))
  (define all (if (null? kids) others (ordered-insert others (x 'w:rPr (if rpr (x-attrs rpr) '()) kids) ppr-order)))
  (struct-copy para p [ppr (and (or (para-ppr p) (pair? all)) (struct-copy x ppr [kids all]))]))

(define (with-row-state d table row-number inserted deleted)
  (define its (list-ref (filter tbl? (docx-body d)) table))
  (define its-row (list-ref (filter row? (tbl-kids its)) row-number))
  (define-values (first-ones others) (splitf-at (row-kids its-row) (lambda (k) (and (x? k) (eq? (x-name k) 'w:tblPrEx)))))
  (define old (for/first ([k (in-list others)] #:when (and (x? k) (eq? (x-name k) 'w:trPr))) k))
  ;; in the order of the schema: the row's own properties, then w:ins, w:del and w:trPrChange
  (define-values (change its-own) (partition (lambda (k) (and (x? k) (eq? (x-name k) 'w:trPrChange))) (without-named (if old (x-kids old) '()) '(w:ins w:del))))
  (define kids (append its-own (if inserted (list (x 'w:ins (attributes inserted) '())) '()) (if deleted (list (x 'w:del (attributes deleted) '())) '()) change))
  (define new (if (null? kids) '() (list (x 'w:trPr (if old (x-attrs old) '()) kids))))
  (define new-row (struct-copy row its-row [kids (append first-ones new (remq old others))]))
  (define new-table (struct-copy tbl its [kids (map (lambda (k) (if (eq? k its-row) new-row k)) (tbl-kids its))]))
  (docx-with-body d (map (lambda (b) (if (eq? b its) new-table b)) (docx-body d))))

(define (with-cell-states d states)
  (define (of-cell c)
    (define last-paragraph (for/last ([k (in-list (cell-kids c))] #:when (para? k)) k))
    (define state (and last-paragraph (hash-ref states (para-id last-paragraph) #f)))
    (cond
      [(not state) c]
      [else
       (define old (for/first ([k (in-list (cell-kids c))] #:when (and (x? k) (eq? (x-name k) 'w:tcPr))) k))
       ;; in the order of the schema: the cell's own properties, then this, then w:tcPrChange
       (define-values (change its-own) (partition (lambda (k) (and (x? k) (eq? (x-name k) 'w:tcPrChange))) (without-named (if old (x-kids old) '()) '(w:cellIns w:cellDel))))
       (define mark (cond [(second state) (list (x 'w:cellDel (attributes (second state)) '()))] [(first state) (list (x 'w:cellIns (attributes (first state)) '()))] [else '()]))
       (define kids (append its-own mark change))
       (define new (if (null? kids) '() (list (x 'w:tcPr (if old (x-attrs old) '()) kids))))
       (struct-copy cell c [kids (append new (remq old (cell-kids c)))])]))
  (docx-with-body d
    (for/list ([b (in-list (docx-body d))])
      (if (tbl? b)
          (struct-copy tbl b [kids (for/list ([r (in-list (tbl-kids b))]) (if (row? r) (struct-copy row r [kids (for/list ([c (in-list (row-kids r))]) (if (cell? c) (of-cell c) c))]) r))])
          b))))

;; ---- formatting -----------------------------------------------------------------------------------------

(define mark-names '(w:ins w:del w:moveFrom w:moveTo))
;; The properties an element's change holds, or its own, without the change. kept-first, kept-last: names of what a change never holds, and where it stands.
(define (answered e change-name back? [kept-first '()] [kept-last '()])
  (define change (x-kid e change-name))
  (define (named names) (filter (lambda (k) (and (x? k) (memq (x-name k) names))) (x-kids e)))
  (cond [(not change) e]
        [back? (define old (x-kid change (x-name e)))
               (struct-copy x e [kids (append (named kept-first) (if old (x-kids old) '()) (named kept-last))])]
        [else (struct-copy x e [kids (without-named (x-kids e) (list change-name))])]))
(define (answered-rpr rpr back?)
  (define its (and rpr (answered rpr 'w:rPrChange back?)))
  (and its (or (pair? (x-kids its)) (pair? (x-attrs its))) its))
(define (answered-paragraph p back?)
  (struct-copy para p [ppr (and (para-ppr p) (answered (para-ppr p) 'w:pPrChange back? '() '(w:rPr w:sectPr)))]))
(define (answered-mark p back?)
  (define ppr (para-ppr p))
  (define rpr (and ppr (x-kid ppr 'w:rPr)))
  (if rpr
      (struct-copy para p [ppr (struct-copy x ppr [kids (for/list ([k (in-list (x-kids ppr))]) (if (eq? k rpr) (answered rpr 'w:rPrChange back? mark-names) k))])])
      p))

(define (changed-rpr new old state)
  (define was (x 'w:rPr '() (if old (without-named (x-kids old) '(w:rPrChange)) '())))
  (x 'w:rPr (if new (x-attrs new) '()) (append (if new (without-named (x-kids new) '(w:rPrChange)) '()) (list (x 'w:rPrChange (attributes state) (list was))))))
(define (changed-paragraph p old state)
  (define ppr (or (para-ppr p) (x 'w:pPr '() '())))
  (define was (x 'w:pPr '() (if old (without-named (x-kids old) '(w:rPr w:sectPr w:pPrChange)) '())))
  (struct-copy para p [ppr (struct-copy x ppr [kids (append (without-named (x-kids ppr) '(w:pPrChange)) (list (x 'w:pPrChange (attributes state) (list was))))])]))

(define (without-idle-moves d)
  (define body (docx-body d))
  (cond
    [(for/or ([r (in-list (list-revisions body))]) (memq (revision-kind r) '(moveFrom moveTo))) d]
    [else
     (define (plain kids) (without-named kids range-markers))
     (docx-with-body d (map-paragraphs (lambda (p) (list (if (ormap (lambda (k) (and (x? k) (memq (x-name k) range-markers))) (para-kids p)) (struct-copy para p [kids (plain (para-kids p))]) p)))
                                       (edit-lists plain body)))]))
