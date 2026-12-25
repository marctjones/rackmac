#lang racket/base
;; Formulas under a table of a note (docs/OUTLINE-FORMAT.md, section 13). A block of code that is called formula says what the cells of the table right above it
;; come to:
;;
;;   Amount = Hours * Rate          the cell of this column in each row
;;   Total row = sum of Hours       the cells of the row whose first cell says Total
;;   Rate[Total] = 1.5              one cell
;;
;; The table keeps the values, so any other program shows them. Nothing is worked out by reading a note: the program asks for the edits when it wants them.
(require racket/contract/base racket/list racket/string
         (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/tables.rkt" (only-in "../rackmac-markdown/headings.rkt" inlines->text) (only-in "../rackmac-markdown/outline.rkt" parse-date)
         (only-in "../rackmac-sheets/functions.rkt" function-takes result-of) (only-in "../rackmac-sheets/values.rkt" book place zone zone-sheet zone-top zone-left zone-bottom zone-right)
         (only-in "../rackmac-sheets/kinds.rkt" written-number) (only-in "../rackmac-sheets/number-format.rkt" format-number general-text parse-number-format) "expression.rkt")
(provide
 (contract-out
  [formula-block? (-> any/c boolean?)]
  ;; from, to: the line that something is wrong with. words: what, for the person.
  [struct problem ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [words string?])]
  [table-above (-> (listof md:block?) md:block? (or/c #f md:table?))]          ; the one that a formula block is for
  ;; The edits that make the cells what their formulas come to, and what is wrong. today: "2027-01-08". function: from a name in small letters, a procedure of
  ;; as many values as the formula gives it, numbers, strings and booleans, or #f; that is for functions that a part adds. 'later is one that is there and not
  ;; called now: its cells stay as they are, and nothing is wrong with them.
  [formula-results (->* (md:document? #:today string?) (#:function (-> string? (or/c #f 'later procedure?))) (values (listof md:edit?) (listof problem?)))]
  ;; The formula that fills the cell of the table that a place is in, as it is written, or #f.
  [formula-at (-> md:document? exact-nonnegative-integer? (or/c #f string?))]))

(struct problem (from to words) #:transparent)
(define most-cells 20000)

(define (formula-block? b)
  (and (md:code-block? b) (md:code-block-fenced? b) (equal? "formula" (string-downcase (first (string-split (string-append (or (md:code-block-info b) "") " -")))))
       (= 2 (count (lambda (t) (eq? (md:token-role t) 'fence)) (md:block-tokens b)))))
(define (table-above blocks b)
  (let find ([before #f] [all blocks]) (cond [(null? all) #f] [(eq? (car all) b) (and (md:table? before) before)] [else (find (car all) (cdr all))])))

;; ---- what a block says ------------------------------------------------------------------------------

;; what: 'column, 'row or 'cell. row, column: their numbers, or #f; columns: those that a row's rule is for, or #f for all that have numbers. bare: the name of a
;; function alone, which is of the cells above. format: a code as in a workbook, or #f.
(struct rule (what row column columns tree bare format line) #:transparent)
(struct line (text from to) #:transparent)
;; name: what other blocks call the table, or #f. head, labels: the words of its first row and column. cells: a vector of rows, vectors of words.
(struct sheet (block table name grid cells head labels rules) #:transparent)

(define (plain-words cell) (string-trim (inlines->text (cell-words-inlines cell 0))))
(define (rule-lines text b)
  (for*/list ([l (in-list (md:code-block-lines b))] [s (in-value (string-trim (substring text (first l) (second l))))] #:unless (string=? s "")) (line s (first l) (second l))))
(define (said-of l words) (problem (line-from l) (line-to l) (format "~a: ~a" (line-text l) words)))
(define (block-problem b words) (problem (md:block-start b) (md:block-end b) words))
(define (name-line l) (name-in (line-text l)))
(define (name-in s) (let ([m (regexp-match #px"^(?i:table)\\s*:\\s*(.+)$" s)]) (and m (string-trim (cadr m)))))

(define formats (hash "whole" "0" "money" "#,##0.00" "percent" "0%" "date" "yyyy-mm-dd"))
;; The sheet of a block, with the rules that can be read, and the words of what is wrong. others: (cons name sheet-without-rules) of the note.
(define (read-rules s number others text)
  (define columns (for/list ([h (in-list (sheet-head s))] [i (in-naturals)] #:unless (string=? h "")) (cons h i)))
  (define rows (for/list ([l (in-list (sheet-labels s))] [i (in-naturals 1)] #:unless (string=? l "")) (cons l i)))
  (define (index names said what)
    (define found (assoc (string-trim said) names string-ci=?))
    (if found (cdr found) (raise-user-error (format "The table has no ~a named \u201C~a\u201D." what (string-trim said)))))
  (define-values (rules wrong)
    (for/fold ([rules '()] [wrong '()]) ([l (in-list (rule-lines text (sheet-block s)))] #:unless (name-line l))
      (with-handlers ([exn:fail:user? (lambda (e) (values rules (cons (said-of l (exn-message e)) wrong)))])
        (values (cons (read-rule l columns rows index number others) rules) wrong))))
  (values (struct-copy sheet s [rules (reverse rules)]) (reverse wrong)))

(define (read-rule written-line columns rows index number others)
  (define split (regexp-match #px"^([^=]*[^=<>!\\s])\\s*=\\s*(.*\\S)\\s*$" (line-text written-line)))
  (unless split (raise-user-error "A formula is written as Column = what it comes to."))
  (define target (second split))
  (define-values (said format)
    (let ([m (regexp-match #px"^(.*\\S)\\s+(?i:as)\\s+(\\S.*)$" (third split))])
      (if (and m (even? (length (regexp-match* #rx"\"" (second m))))) (values (second m) (hash-ref formats (string-downcase (third m)) (third m))) (values (third split) #f))))
  (define (names-in kind)
    (lambda (s i)
      (define (with-row its t c)      ; Amount[Total] or Amount[June:August]
        (define m (regexp-match #px"^\\s*\\[([^]]*)\\]" s (cdr its)))
        (cond
          [(not m) (cons (list 'column t c) (cdr its))]
          [else
           (define labels (if (= t number) rows (for*/list ([o (in-list others)] #:when (= t (cadr o)) [(l i) (in-indexed (sheet-labels (cddr o)))]) (cons l (add1 i)))))
           (define end (+ (cdr its) (string-length (car m))))
           (define both (and (not (assoc (string-trim (cadr m)) labels string-ci=?)) (regexp-match #rx"^(.*):(.*)$" (cadr m))))
           (define (row said) (index labels said "row"))
           (cons (if both (list 'cells t c (row (second both)) (row (third both))) (list 'cells t c (row (cadr m)) (row (cadr m)))) end)]))
      (define mine (name-at columns s i))
      (define other
        (for/or ([o (in-list others)])
          (define m (regexp-match (regexp (string-append "^(?i:" (regexp-quote (car o)) ")[.]")) s i))
          (define its (and m (name-at (for/list ([h (in-list (sheet-head (cdr (cdr o))))] [c (in-naturals)]) (cons h c)) s (+ i (string-length (car m))))))
          (and its (with-row its (car (cdr o)) (car its)))))
      (cond [other other]
            [mine (with-row mine number (car mine))]
            [(and (eq? kind 'row) (name-at rows s i)) => (lambda (its) (cons (list 'in-row number (car its)) (cdr its)))]
            [else #f])))
  (define (made what row column columns tree bare) (rule what row column columns tree bare format written-line))
  (define (tree kind s) (read-expression s (names-in kind)))
  (cond
    [(regexp-match #px"^(.*\\S)\\s+(?i:row)$" target)
     => (lambda (m)
          (define row (index rows (second m) "row"))
          (define of (regexp-match #px"^([A-Za-z]+)(?:\\s+(?i:of)\\s+(\\S.*))?$" said))
          (define bare (and of (eq? 'ranges (function-takes (string-upcase (second of)))) (string-upcase (second of))))
          (define wanted (and bare (third of) (map (lambda (c) (index columns c "column")) (string-split (third of) ","))))
          (define t (and (not bare) (tree 'row said)))
          (define lone (and t (lone-column t)))
          (when lone (raise-user-error (format "In the formula of a row, ~a is a whole column. Write ~a[row] for one cell of it." (car (list-ref columns (index-where columns (lambda (c) (= (cdr c) lone))))) (car (list-ref columns (index-where columns (lambda (c) (= (cdr c) lone))))))))
          (made 'row row #f wanted t bare))]
    [(regexp-match #px"^(.*\\S)\\s*\\[([^]]*)\\]$" target)
     => (lambda (m) (made 'cell (index rows (third m) "row") (index columns (second m) "column") #f (tree 'cell said) #f))]
    [else (made 'column #f (index columns target "column") #f (tree 'column said) #f)]))

;; A column that stands where one value has to be.
(define (lone-column t)
  (cond [(not (pair? t)) #f]
        [(eq? (car t) 'column) (third t)]
        [(memq (car t) '(cells in-row)) #f]
        [(eq? (car t) 'call) (if (eq? (function-takes (cadr t)) 'ranges) (for/or ([a (in-list (cddr t))]) (and (pair? a) (not (eq? (car a) 'column)) (lone-column a))) (ormap lone-column (cddr t)))]
        [else (ormap lone-column (cdr t))]))

;; ---- what they come to ------------------------------------------------------------------------------

(define (value-of words)      ; of a cell that somebody typed. A day counts only as it is written everywhere in a note
  (cond [(string=? words "") #f]
        [(parse-date words) (iso->number words)]
        [(written-number words) => values]
        [else (string->immutable-string words)]))

(define (sheets-of doc)
  (define blocks (md:document-children doc))
  (define text (md:document-text doc))
  (define first-read
    (for*/list ([b (in-list blocks)] #:when (formula-block? b) [t (in-value (table-above blocks b))])
      (cond
        [(not t) (block-problem b "Formulas work on the table right above them, and there is none.")]
        [(> (* (length (md:table-alignments t)) (length (md:table-rows t))) most-cells) (block-problem b "The table above is too large for formulas.")]
        [else
         (define grid (table-grid t))
         (define cells (for/vector ([row (in-list grid)]) (for/vector ([c (in-list row)]) (plain-words c))))
         (sheet b t (ormap name-line (rule-lines text b)) grid cells (vector->list (vector-ref cells 0)) (for/list ([row (in-vector cells 1)]) (vector-ref row 0)) '())])))
  (define-values (sheets none) (partition sheet? first-read))
  (define others (for/list ([s (in-list sheets)] [i (in-naturals)] #:when (sheet-name s)) (list* (sheet-name s) i s)))
  (for/fold ([out '()] [wrong none] #:result (values (reverse out) wrong)) ([s (in-list sheets)] [i (in-naturals)])
    (define-values (read its) (read-rules s i others text))
    (values (cons read out) (append wrong its))))

(define (rule-for s row column)
  (define rules (sheet-rules s))
  (define (its what ok?) (findf (lambda (r) (and (eq? (rule-what r) what) (ok? r))) rules))
  (and (positive? row)
       (or (its 'cell (lambda (r) (and (= (rule-row r) row) (= (rule-column r) column))))
           (its 'row (lambda (r) (and (= (rule-row r) row) (in-row-rule? s r column))))
           (and (not (row-ruled? s row)) (its 'column (lambda (r) (= (rule-column r) column)))))))
(define (row-ruled? s row) (ormap (lambda (r) (and (eq? (rule-what r) 'row) (= (rule-row r) row))) (sheet-rules s)))
;; Without names, a row's formula is for each column but the first that has a number, or a formula of its own, in another row.
(define (in-row-rule? s r column)
  (cond [(rule-columns r) => (lambda (its) (and (memv column its) #t))]
        [(zero? column) #f]
        [(ormap (lambda (x) (and (eq? (rule-what x) 'column) (= (rule-column x) column))) (sheet-rules s)) #t]
        [else (for/or ([row (in-vector (sheet-cells s) 1)] [i (in-naturals 1)]) (and (not (row-ruled? s i)) (real? (value-of (vector-ref row column)))))]))

;; Which cells a zone of a table is of: all of them, or without the rows that have a formula of their own and the cell `but`, (cons row column) or #f, for a
;; whole column.
(struct cells-of (table whole? but) #:transparent)

(define (formula-results doc #:today today #:function [function (lambda (_) #f)])
  (define-values (sheets wrong) (sheets-of doc))
  (define all (list->vector sheets))
  (define worked (make-hash))           ; (list table row column) -> value, or 'working
  (define problems '())
  (define unknown 0)                    ; how often a cell that cannot be worked out was asked for: it has said why, so what hangs on it says nothing
  (define (say! r words)
    (define p (said-of (rule-line r) words))
    (unless (member p problems) (set! problems (cons p problems))))
  (define (cell-value table row column)
    (define s (vector-ref all table))
    (define r (rule-for s row column))
    (cond
      [(not r) (value-of (vector-ref (vector-ref (sheet-cells s) row) column))]
      [else
       (define key (list table row column))
       (define known (hash-ref worked key 'new))
       (cond
         [(eq? known 'working) (say! r "It needs its own result.") (set! unknown (add1 unknown)) '?]
         [(not (eq? known 'new)) (when (eq? known '?) (set! unknown (add1 unknown))) known]
         [else
          (hash-set! worked key 'working)
          (define before unknown)
          (define v
            (with-handlers ([exn:fail:user? (lambda (e) (when (= before unknown) (say! r (exn-message e))) '?)])
              (worked-out table row column r)))
          (hash-set! worked key v)
          (when (eq? v '?) (set! unknown (add1 unknown)))
          v])]))
  (define (value-at from row column)
    (define s (vector-ref all (cells-of-table from)))
    (cond [(not (cells-of-whole? from)) (cell-value (cells-of-table from) row column)]
          [(or (row-ruled? s row) (equal? (cells-of-but from) (cons row column))) #f]
          [else (cell-value (cells-of-table from) row column)]))
  (define (rows-in from) (length (sheet-grid (vector-ref all (cells-of-table from)))))
  (define (each-value z proc)
    (for* ([i (in-range (zone-top z) (min (add1 (zone-bottom z)) (rows-in (zone-sheet z))))] [j (in-range (zone-left z) (add1 (zone-right z)))])
      (define v (value-at (zone-sheet z) i j))
      (when v (proc (- i (zone-top z)) (- j (zone-left z)) v))))
  (define (nothing . _) #f)
  (define a-book
    (lambda () (book value-at each-value rows-in nothing nothing (lambda (_n p) (values #f p)) (lambda (_) (vector)) (lambda (_) '()) nothing (make-hash) #f (iso->number today))))
  (define (worked-out table row column r)
    (define s (vector-ref all table))
    (define last-row (sub1 (length (sheet-grid s))))
    (define (cells t c from to) (zone (cells-of t #f #f) (min from to) c (max from to) c))
    (define (whole t c)
      (cond [(and (= t table) (not (eq? (rule-what r) 'column))) (zone (cells-of t #t (cons row column)) 1 c last-row c)]
            [else (zone (cells-of t #t #f) 1 c (max 1 (sub1 (length (sheet-grid (vector-ref all t))))) c)]))
    (define (placed t)       ; names become ranges of cells
      (cond [(not (pair? t)) t]
            [else (case (car t)
                    [(column) (whole (second t) (third t))]
                    [(cells) (cells (second t) (third t) (fourth t) (fifth t))]
                    [(in-row) (cells (second t) column (third t) (third t))]
                    [(call) (list* 'call (cadr t) (map placed (cddr t)))]
                    [else (cons (car t) (map placed (cdr t)))])]))
    (define here (place (cells-of table #f #f) row column 0 0))
    (define (result tree) (result-of tree here (a-book)))
    (define (added name trees)
      (define f (function (string-downcase name)))
      (unless f (raise-user-error (format "There is no function named ~a." (string-downcase name))))
      (when (eq? f 'later) (set! unknown (add1 unknown)) (raise-user-error "It is not worked out now."))
      (define given (map result trees))
      (when (memq '? given) (raise-user-error "What it is given cannot be worked out."))
      (as-value (apply f (map plain given)) name))
    (define tree
      (cond [(rule-bare r) (list 'call (rule-bare r) (zone (cells-of table #t (cons row column)) 1 column (max 1 (sub1 row)) column))]
            [else (placed (rule-tree r))]))
    (define v (result (with-functions tree added)))
    (when (eq? v '?) (raise-user-error "This cannot be worked out."))
    v)

  (define edits
    (append*
     (for/list ([s (in-list sheets)] [t (in-naturals)])
       (define grid
         (for/list ([row (in-list (sheet-grid s))] [i (in-naturals)])
           (for/list ([old (in-list row)] [j (in-naturals)])
             (define r (rule-for s i j))
             (define v (if r (cell-value t i j) '?))
             (if (eq? v '?) old (written old (vector-ref (vector-ref (sheet-cells s) i) j) v (rule-format r) (day? r (lambda (c) (column-of-days? s c))))))))
       (if (equal? grid (sheet-grid s)) '() (table-grid-edits doc (sheet-table s) grid)))))
  (values edits (append wrong (reverse problems))))

(define (plain v) (cond [(eq? v 'TRUE) #t] [(eq? v 'FALSE) #f] [(symbol? v) (symbol->string v)] [else v]))
(define (as-value v name)
  (cond [(eq? v #t) 'TRUE] [(eq? v #f) 'FALSE] [(and (real? v) (rational? v)) v] [(string? v) (string->immutable-string v)]
        [else (raise-user-error (format "The function ~a gave something that is no number and no text." (string-downcase name)))]))

;; Whether what a formula gives is a day: a day, today, one of a column of days, or one of those and so many days more or less.
(define (day? r days?)
  (define (its t)
    (cond [(not (pair? t)) #f]
          [else (case (car t)
                  [(column cells) (days? (third t))]
                  [(+) (or (its (second t)) (its (third t)))]
                  [(-) (and (its (second t)) (not (its (third t))))]
                  [(call) (cond [(member (cadr t) '("TODAY" "DATE" "EDATE" "EOMONTH" "WORKDAY")) #t]
                                [(member (cadr t) '("MIN" "MAX")) (ormap its (cddr t))]
                                [(string=? (cadr t) "IF") (ormap its (drop (cddr t) (min 1 (length (cddr t)))))]
                                [else #f])]
                  [else #f])]))
  (its (rule-tree r)))
(define (column-of-days? s c)
  (define words (for*/list ([row (in-vector (sheet-cells s) 1)] [w (in-value (vector-ref row c))] #:unless (string=? w "")) w))
  (and (pair? words) (andmap (lambda (w) (and (parse-date w) #t)) words)))

;; The words of a cell with this value. One that says the same number already stays as it is typed, and one that was all bold stays so.
(define (written old words v format day?)
  (define (short n) (general-text n 10))
  (define new
    (cond [(not v) ""]
          [(eq? v 'TRUE) "yes"] [(eq? v 'FALSE) "no"]
          [(symbol? v) (symbol->string v)]
          [(string? v) v]
          [format (let-values ([(s _color) (format-number (parse-number-format format) v)]) s)]
          [(and day? (>= v 1)) (number->iso (inexact->exact (floor v)))]
          [(let ([was (written-number words)]) (and was (string=? (short was) (short v)))) words]
          [else (short v)]))
  (define marks (regexp-match #px"^(\\*\\*|__|\\*|_)(.*)\\1$" old))
  (define shown (if (string? v) (regexp-replace* #px"[][\\\\`*_<~!&]" new "\\\\&") new))       ; a text that comes out of a formula is words, never markup
  (cond [(string=? new words) old] [(and marks (not (string=? new ""))) (string-append (second marks) shown (second marks))] [else shown]))

(define (formula-at doc position)
  (define-values (sheets _wrong) (sheets-of doc))
  (for/or ([s (in-list sheets)])
    (define t (sheet-table s))
    (define at (and (<= (md:block-start t) position (md:block-end t)) (table-position->place t position)))
    (define r (and at (rule-for s (first at) (second at))))
    (and r (line-text (rule-line r)))))
