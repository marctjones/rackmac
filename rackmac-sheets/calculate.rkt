#lang racket/base
;; What the formulas of a workbook give after some cells changed. Only those that hang on a changed cell are worked out; the others keep what Excel wrote.
;; One that cannot be worked out here gives '?, and so does each that hangs on it: a result of before must not pass for one of now.
(require racket/contract/base racket/list racket/string "formula.rkt" "functions.rkt" "parse-formula.rkt" "references.rkt" "sheet.rkt" "values.rkt")
(define index/c exact-nonnegative-integer?)
(provide
 (contract-out
  ;; sheet: its index. columns: their names, from left to right. totals?: whether its last row has them. headings?: whether its first row has the names.
  [struct table ([name string?] [sheet index/c] [top index/c] [left index/c] [bottom index/c] [right index/c] [columns (listof string?)] [totals? boolean?] [headings? boolean?])]
  [table-first-row (-> table? index/c)]      ; the first below its headings
  ;; sheets: with rows and columns as the file counts them. changed: (list sheet row column) for each cell that has something else than before, or whose
  ;; formula means other cells. names: (cons its name in small letters, and the index of the sheet that it is for or #f) -> its formula.
  ;; hidden: the hidden rows of each sheet. filtered: of a sheet, the first and last row of what each filter that is set there is about. today: the date and time, as a number of the workbook's calendar.
  [recalculated (-> #:sheets (vectorof sheet?) #:changed (listof (list/c index/c index/c index/c)) #:names hash? #:tables (listof table?)
                    #:hidden (vectorof vector?) #:filtered (-> index/c (listof (cons/c index/c index/c))) #:date1904? boolean? #:today real?
                    (listof (list/c index/c index/c index/c any/c)))]        ; sheet row column and the value now
  ;; What a formula that is in no cell comes to at a place, with everything worked out already: 'value for its value, 'range for the cells or values that it names;
  ;; '? for unknown.
  [asked (-> #:formula string? #:as (or/c 'value 'range) #:at place? #:sheets (vectorof sheet?) #:names hash? #:tables (listof table?)
             #:hidden (vectorof vector?) #:filtered (-> index/c (listof (cons/c index/c index/c))) #:date1904? boolean? #:today real? any/c)]))

(struct table (name sheet top left bottom right columns totals? headings?) #:transparent)
(define (table-first-row t) (if (table-headings? t) (add1 (table-top t)) (table-top t)))
(define last-row 1048576)
(define last-column 16384)
(define (key sheet row column) (+ (* (+ (* sheet last-row) row) last-column) column))

;; Which cells of a set are in a range: for each column of each sheet, their rows in order.
(define (make-places all)      ; all: a list of (list sheet row column)
  (define found (make-hasheqv))
  (for ([p (in-list all)]) (hash-update! found (key (car p) 0 (caddr p)) (lambda (rows) (cons (cadr p) rows)) '()))
  (define columns (make-hasheqv))      ; sheet -> its columns
  (for ([k (in-hash-keys found)]) (hash-update! columns (quotient k (* last-row last-column)) (lambda (cs) (cons (remainder k last-column) cs)) '()))
  (cons columns (for/hasheqv ([(k rows) (in-hash found)]) (values k (list->vector (sort rows <))))))
(define (first-at-least v n)
  (let find ([low 0] [high (vector-length v)])
    (if (= low high) low (let ([middle (quotient (+ low high) 2)]) (if (< (vector-ref v middle) n) (find (add1 middle) high) (find low middle))))))
;; Whether ok? holds for one of those in a zone: (ok? row column).
(define (any-place? places z ok?)
  (for/or ([c (in-list (hash-ref (car places) (zone-sheet z) '()))] #:when (<= (zone-left z) c (zone-right z)))
    (define rows (hash-ref (cdr places) (key (zone-sheet z) 0 c)))
    (let next ([i (first-at-least rows (zone-top z))])
      (and (< i (vector-length rows)) (<= (vector-ref rows i) (zone-bottom z))
           (or (ok? (vector-ref rows i) c) (next (add1 i)))))))

(define (recalculated #:sheets sheets #:changed changed #:names names #:tables tables #:hidden hidden #:filtered filtered #:date1904? date1904? #:today today #:ask [ask #f])
  (define by-name (for/hash ([s (in-vector sheets)] [i (in-naturals)]) (values (string-foldcase (sheet-name s)) i)))
  (define formulas
    (for*/list ([(s i) (in-indexed (if ask (vector) sheets))] [l (in-vector (sheet-lines s))] [c (in-vector (line-cells l))] #:when (cell-formula c)) (list i (line-row l) (cell-column c))))
  (define with-formulas (make-places formulas))
  (define with-changes (make-places changed))
  (define changed-keys (for/hasheqv ([p (in-list changed)]) (values (apply key p) #t)))
  (define (cell-of sheet row column) (cell-at (vector-ref sheets sheet) row column))

  ;; ---- what a formula names, as zones
  (define (zone-of r at)      ; #f for what is not in this workbook
    (define name (reference-sheet-name r))
    (define sheet (cond [(not name) (place-sheet at)] [(string? name) (hash-ref by-name (string-foldcase name) #f)] [else #f]))
    (define now (reference-shifted r (place-rows at) (place-columns at)))
    (and sheet now
         (let* ([a (reference-first now)] [b (or (reference-last now) a)])
           (define (ends get last) (if (get a) (values (min (get a) (get b)) (max (get a) (get b))) (values 0 (sub1 last))))
           (define-values (top bottom) (ends corner-row last-row))
           (define-values (left right) (ends corner-column last-column))
           (zone sheet top left bottom right))))
  (define (table-zone name words at)
    (define t
      (if (string=? name "")
          (for/first ([t (in-list tables)] #:when (and (= (table-sheet t) (place-sheet at)) (<= (table-top t) (place-row at) (table-bottom t)) (<= (table-left t) (place-column at) (table-right t)))) t)
          (for/first ([t (in-list tables)] #:when (string-ci=? (table-name t) name)) t)))
    (define its (and t (table-words words)))
    (define (column-of name) (let ([i (index-where (table-columns t) (lambda (c) (string-ci=? c name)))]) (and i (+ (table-left t) i))))
    (define columns (and its (map column-of (cdr its))))
    (define-values (first-data last-data) (if t (values (table-first-row t) (- (table-bottom t) (if (table-totals? t) 1 0))) (values 0 0)))
    (define rows
      (and its
           (case (car its)
             [(data) (cons first-data last-data)] [(all) (cons (table-top t) (table-bottom t))] [(headers) (and (table-headings? t) (cons (table-top t) (table-top t)))]
             [(totals) (and (table-totals? t) (cons (table-bottom t) (table-bottom t)))]
             [(this-row) (and (= (table-sheet t) (place-sheet at)) (<= first-data (place-row at) last-data) (cons (place-row at) (place-row at)))]
             [else #f])))
    (and rows (andmap values columns)
         (zone (table-sheet t) (car rows) (if (null? columns) (table-left t) (apply min columns)) (cdr rows) (if (null? columns) (table-right t) (apply max columns)))))
  ;; A name's formula, as it is read for a cell; the sheet's own first.
  (define (named-formula name at)
    (define small (string-foldcase name))
    (define text (or (hash-ref names (cons small (place-sheet at)) #f) (hash-ref names (cons small #f) #f)))
    (and text (read-formula text)))
  ;; at a name's formula, places are as they are written
  (define (at-name at) (struct-copy place at [rows 0] [columns 0]))

  ;; ---- which are to be worked out
  (define dirty (make-hasheqv))      ; key -> whether it is, or 'asked while that is found out
  (define (dirty? sheet row column)
    (define k (key sheet row column))
    (define known (hash-ref dirty k 'new))
    (cond
      [(eq? known 'asked) #f]
      [(not (eq? known 'new)) known]
      [else
       (hash-set! dirty k 'asked)
       (define f (cell-formula (cell-of sheet row column)))
       (define now (or (hash-ref changed-keys k #f) (touched? (formula-read f) (place-at sheet row column f))))
       (hash-set! dirty k now)
       now]))
  (define (touched? its at [depth 0])
    (cond
      [(or (not its) (> depth 20)) #t]
      [else
       (or (formula-roams? its)
           (for/or ([u (in-list (formula-uses its))])
             (cond
               [(reference? u) (let ([z (zone-of u at)]) (and z (touched-zone? z)))]
               [(string? u) (let ([named (named-formula u at)]) (and named (touched? named (at-name at) (add1 depth))))]
               [else (let ([z (table-zone (car u) (cdr u) at)]) (or (not z) (touched-zone? z)))])))]))
  (define (touched-zone? z)
    (or (any-place? with-changes z (lambda (_r _c) #t))
        (any-place? with-formulas z (lambda (r c) (dirty? (zone-sheet z) r c)))))

  ;; ---- working out
  (define worked (make-hasheqv))     ; key -> its value, or 'working
  (define (value-at sheet row column)
    (define c (cell-of sheet row column))
    (cond [(not c) #f] [(not (cell-formula c)) (cell-value c)] [else (formula-value sheet row c)]))
  (define (formula-value sheet row c)
    (define column (cell-column c))
    (cond
      [(not (dirty? sheet row column)) (cell-value c)]
      [else
       (define k (key sheet row column))
       (define known (hash-ref worked k 'new))
       (cond
         [(eq? known 'working) '?]      ; it hangs on itself
         [(not (eq? known 'new)) known]
         [else
          (hash-set! worked k 'working)
          (define now (worked-out (cell-formula c) sheet row column))
          (hash-set! worked k now)
          now])]))
  (define the-book
    (book value-at
          (lambda (z proc)      ; each that is not empty, with its row and column in the zone
            (define s (zone-sheet z))
            (for-cells (vector-ref sheets s) (zone-top z) (zone-left z) (zone-bottom z) (zone-right z)
                       (lambda (row c)
                         (define v (if (cell-formula c) (formula-value s row c) (cell-value c)))
                         (when v (proc (- row (zone-top z)) (- (cell-column c) (zone-left z)) v)))))
          (lambda (sheet) (sheet-rows (vector-ref sheets sheet)))
          zone-of table-zone
          (lambda (name at) (let ([its (named-formula name at)]) (values (and its (formula-tree its)) (at-name at))))
          (lambda (sheet) (vector-ref hidden sheet))
          filtered
          (lambda (sheet row column) (let ([c (cell-of sheet row column)]) (and c (cell-formula c) (formula->string (cell-formula c)))))
          (make-hash) date1904? today))
  (define (worked-out f sheet row column)
    (define its (and (or (not (spread? f)) (one-cell? f)) (formula-read f)))
    (if (and its (formula-tree its)) ((if (spread? f) first-result-of result-of) (formula-tree its) (place-at sheet row column f) the-book) '?))

  ;; what an array formula fills hangs on it, though the cells have only values
  (define results
    (for*/list ([p (in-list formulas)] #:when (apply dirty? p))
      (define c (apply cell-of p))
      (append p (list (formula-value (car p) (cadr p) c)))))
  (define filled
    (for*/list ([r (in-list results)] [f (in-value (cell-formula (apply cell-of (take r 3))))] #:when (spread? f)
                [all (in-value (formula-pieces (spread-range f)))] #:when (and (= (length all) 1) (reference? (car all)))
                [z (in-value (zone-of (car all) (place (car r) 0 0 0 0)))]
                [row (in-inclusive-range (zone-top z) (min (zone-bottom z) (sheet-rows (vector-ref sheets (car r)))))] [column (in-inclusive-range (zone-left z) (zone-right z))]
                #:unless (and (= row (cadr r)) (= column (caddr r))))
      (list (car r) row column '?)))
  (cond
    [ask (ask the-book)]
    [(null? filled) results]
    [else      ; what hangs on those is unknown too
     (define again
       (recalculated #:sheets (vector-map* sheets (append results filled)) #:changed (map (lambda (r) (take r 3)) filled) #:names names #:tables tables #:hidden hidden #:filtered filtered
                     #:date1904? date1904? #:today today))
     (define later (for/hash ([r (in-list again)]) (values (take r 3) r)))
     (append filled again (filter (lambda (r) (not (hash-ref later (take r 3) #f))) results))]))

(define (asked #:formula formula #:as as #:at at #:sheets sheets #:names names #:tables tables #:hidden hidden #:filtered filtered #:date1904? date1904? #:today today)
  (define tree (let ([its (read-formula formula)]) (and its (formula-tree its))))
  (recalculated #:sheets sheets #:changed '() #:names names #:tables tables #:hidden hidden #:filtered filtered #:date1904? date1904? #:today today
                #:ask (lambda (b) (if tree ((if (eq? as 'value) result-of range-of) tree at b) '?))))

(define (place-at sheet row column f)
  (if (moved? f) (place sheet row column (moved-rows f) (moved-columns f)) (place sheet row column 0 0)))
(define (formula-read f) (read-formula (cond [(string? f) f] [(moved? f) (moved-text f)] [else (spread-text f)])))

;; The sheets with these values in them. An array formula of several cells that was already worked out has its text no more, or it would be asked about for ever.
(define (vector-map* sheets results)
  (define by-sheet (for/fold ([all (hasheqv)]) ([r (in-list results)]) (hash-update all (car r) (lambda (h) (hash-update h (cadr r) (lambda (its) (hash-set its (caddr r) (cadddr r))) (hasheqv))) (hasheqv))))
  (for/vector ([(s i) (in-indexed sheets)])
    (define its (hash-ref by-sheet i #f))
    (if its
        (with-cells s (for/hasheqv ([(r cells) (in-hash its)])
                        (values r (for/hasheqv ([(c v) (in-hash cells)])
                                    (define old (cell-at s r c))
                                    (define f (and old (cell-formula old)))
                                    (values c (cell c v (if old (cell-style old) 0) (if (and (spread? f) (not (one-cell? f))) #f f)))))))
        s)))

;; What stands between the brackets after a table's name: (cons which-rows columns), or #f. All between two columns is given by those two.
(define (table-words words)
  (define inside (string-trim (substring words 1 (max 1 (sub1 (string-length words))))))
  (define (plain s) (regexp-replace* #rx"'(.)" s "\\1"))
  (define (rows-of s) (case (string-foldcase s) [("#all") 'all] [("#data") 'data] [("#headers") 'headers] [("#totals") 'totals] [("#this row") 'this-row] [else #f]))
  (cond
    [(string=? inside "") (list 'data)]
    [(rows-of inside) => list]
    [(regexp-match #rx"^@(.*)$" inside)
     => (lambda (m) (let ([name (string-trim (cadr m))]) (if (string=? name "") (list 'this-row) (list 'this-row (plain (regexp-replace #px"^\\[(.*)\\]$" name "\\1"))))))]
    [(regexp-match? #rx"^\\[" inside)
     (define all (map cadr (regexp-match* #px"\\[((?:[^]'[]|'.)*)\\]" inside #:match-select values)))
     (define-values (rows columns) (partition rows-of all))
     (and (<= (length rows) 1) (<= (length columns) 2) (cons (if (null? rows) 'data (rows-of (car rows))) (map plain columns)))]
    [else (list 'data (plain inside))]))
