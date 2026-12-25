#lang racket/base
;; The units of an RTF file as paragraphs and tables, and a number for each thing in it, which as-word.rkt says in the .docx document and from-word.rkt finds it by. Both
;; read the same file, so both get the same numbers.
(require racket/contract/base racket/list "read.rkt")
(provide
 (struct-out table-block)      ; and a unit stands for a paragraph
 (struct-out table-row) (struct-out table-cell) (struct-out cell-definition)
 (contract-out
  [blocks-of (-> story? list?)]
  ;; One row's entries, in order: those of the row itself, and one definition for each cell.
  [row-definition (-> entries? (values entries? (listof cell-definition?)))]
  [struct parts ([units hash?] [things hash?] [numbers hash?] [rows hash?] [cells hash?] [blocks hash?])]
  [parts-of (-> rtf? parts?)]))

(struct table-block (rows))
;; entries: of the row, the last first. end: the unit of its end. units: all of it, in order.
(struct table-row (entries cells end units))
;; definition: or #f where the row defines fewer cells than it has. unit: that of its end.
(struct table-cell (definition blocks end units))
;; right: its right edge, in twips from the margin
(struct cell-definition (entries right))

(define definitions (make-weak-hasheq))          ; the rows of a table often share one, which is then the same list
(define (row-definition entries)
  (apply values (hash-ref definitions entries (lambda () (let ([its (call-with-values (lambda () (find-definition entries)) list)]) (hash-set! definitions entries its) its)))))
(define (find-definition entries)
  (define-values (row cells now)
    (for/fold ([row '()] [cells '()] [now '()]) ([e (in-list (reverse entries))])
      (define cell? (regexp-match? #rx"^cl" (symbol->string (entry-name e))))
      (cond [(eq? (entry-name e) 'cellx) (values row (cons (cell-definition (reverse now) (or (entry-number e) 0)) cells) '())]
            ;; behind the first word of a cell all is the cell's, such as how its borders are drawn
            [(or cell? (pair? now)) (values row cells (cons e now))]
            [else (values (cons e row) cells now)])))
  (values (append (reverse row) (reverse now)) (reverse cells)))

;; level: how deep in tables these units are
(define (blocks-of s) (in-level (story-units s) 0))
(define (in-level units level)
  (define deeper (add1 level))
  (define (cell-end? u) (and (memq (unit-end u) '(cell nested-cell)) (= (unit-level u) deeper)))
  (define (row-end? u) (and (memq (unit-end u) '(row nested-row)) (= (unit-level u) deeper)))
  (define (outside? u) (or (<= (unit-level u) level) (memq (unit-end u) '(section text))))
  (define (put-table rows blocks) (if (null? rows) blocks (cons (table-block (reverse rows)) blocks)))
  (let loop ([units units] [rows '()] [blocks '()])
    (cond
      [(null? units) (reverse (put-table rows blocks))]
      [(outside? (car units)) (loop (cdr units) '() (cons (car units) (put-table rows blocks)))]
      [else
       (define-values (its others) (splitf-at units (lambda (u) (not (or (outside? u) (row-end? u))))))
       (cond
         [(and (pair? others) (row-end? (car others)))
          (define end (car others))
          (define all (append its (list end)))
          (define-values (cells left) (cells-of its deeper cell-end?))
          (cond
            ;; a row without a cell, or with words behind its last one, which no program shows in it
            [(null? cells) (loop (cdr others) '() (append (reverse all) (put-table rows blocks)))]
            [else
             (define-values (_row its-definitions) (row-definition (unit-row end)))
             (define definitions (list->vector its-definitions))
             (define with-definitions
               (for/list ([c (in-list cells)] [i (in-naturals)]) (struct-copy table-cell c [definition (and (< i (vector-length definitions)) (vector-ref definitions i))])))
             (loop (cdr others) (cons (table-row (unit-row end) with-definitions end all) rows) (append (reverse left) blocks))])]
         ;; no row ends here: the file is damaged, or it was cut. What is in it shows as paragraphs
         [else (loop others '() (append (reverse its) (put-table rows blocks)))])])))
(define (cells-of units level cell-end?)
  (let loop ([units units] [cells '()])
    (define-values (its others) (splitf-at units (lambda (u) (not (cell-end? u)))))
    (cond [(null? others) (values (reverse cells) its)]
          [else (define end (car others))
                (define all (append its (list end)))
                (loop (cdr others) (cons (table-cell #f (append (in-level its level) (list end)) end all) cells))])))

;; units: n -> unit. things: n -> thing. numbers: thing, row or cell -> its n. rows, cells: n -> table-row, table-cell. blocks: story -> its blocks.
(struct parts (units things numbers rows cells blocks))
(define (parts-of r)
  (define-values (units things rows cells) (values (make-hasheqv) (make-hasheqv) (make-hasheqv) (make-hasheqv)))
  (define numbers (make-hasheq))
  (define blocks (make-hasheq))
  (define (number! all e) (define n (hash-count all)) (hash-set! all n e) (hash-set! numbers e n))
  (define (story! s)
    (define its (blocks-of s))
    (hash-set! blocks s its)
    (for ([u (in-list (story-units s))])
      (hash-set! units (unit-n u) u)
      (for ([t (in-list (unit-items u))] #:when (thing? t))
        (number! things t)
        (case (thing-kind t) [(note) (story! (cdr (thing-data t)))] [(comment) (story! (fourth (thing-data t)))] [else (void)])))
    (let look ([its its])
      (for* ([t (in-list its)] #:when (table-block? t) [w (in-list (table-block-rows t))])
        (number! rows w)
        (for ([c (in-list (table-row-cells w))]) (number! cells c) (look (table-cell-blocks c))))))
  (story! (rtf-story r))
  (for* ([s (in-list (rtf-sections r))] [i (in-list (section-stories s))]) (story! (third i)))
  (parts units things numbers rows cells blocks))
