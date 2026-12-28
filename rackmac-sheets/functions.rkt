#lang racket/base
;; Works out the tree of a formula (parse-formula.rkt), with Excel's functions that offices use most.
;;
;; A value is a number, a string, 'TRUE or 'FALSE, an error such as '|#N/A|, or #f for an empty cell. A zone is a range of cells, a matrix values in rows. An error that is
;; used is raised, as a fault. What this file does not know, or is not sure to do as Excel does, raises unknown, so that no wrong number shows.
(require racket/contract/base racket/list racket/math racket/string "kinds.rkt" "number-format.rkt" "parse-formula.rkt" "references.rkt" "scan.rkt" "values.rkt")
(provide (contract-out [function-takes (-> string? (or/c #f 'one 'ranges))]                  ; what a function of this name, in capitals, is given: one value for each argument, or ranges; #f: there is none
                       [result-of (-> any/c place? book? any/c)]                             ; a value, or '? for unknown
                       [first-result-of (-> any/c place? book? any/c)]                       ; the same, of an array formula
                       [range-of (-> any/c place? book? (or/c '? zone? list?))]))            ; the cells, or the values that are no cells'

(struct matrix (rows columns values))      ; values: a vector, row after row
(struct fault (error))
(struct unknown ())
(define (give-up) (raise (unknown)))
(define (fail error) (raise (fault error)))
(define-values (no-value no-number not-there by-zero bad-reference no-name)
  (values '|#VALUE!| '|#NUM!| '|#N/A| '|#DIV/0!| '|#REF!| '|#NAME?|))
(define (error-value? v) (and (symbol? v) (not (memq v '(TRUE FALSE ?)))))

;; The formula's cell, the workbook, and whether ranges are worked out value by value, as in SUMPRODUCT and in an array formula.
(struct context (place book each?))

(define (result-of tree place b)
  (define c (context place b #f))
  (with-handlers ([fault? fault-error] [unknown? (lambda (_) '?)])
    (define v (work tree c))
    (when (matrix? v) (give-up))       ; it would fill more than its cell
    (tidy (or (one v c) 0))))
;; What an array formula shows in its first cell.
(define (first-result-of tree place b)
  (define c (context place b #t))
  (with-handlers ([fault? fault-error] [unknown? (lambda (_) '?)])
    (define v (work tree c))
    (tidy (or (used (if (range? v) ((reader v c) 0 0) v)) 0))))
(define (range-of tree place b)
  (define c (context place b #f))
  (with-handlers ([fault? (lambda (_) '())] [unknown? (lambda (_) '?)])
    (define v (work tree c))
    (cond [(zone? v) v] [(matrix? v) (filter values (vector->list (matrix-values v)))] [else (list (tidy (or (one v c) 0)))])))
(define (tidy v)
  (cond [(not (real? v)) (if (string? v) (string->immutable-string v) v)]
        [(or (nan? (exact->inexact v)) (infinite? (exact->inexact v))) no-number]
        [(exact-integer? v) v]
        [else (let ([f (exact->inexact v)]) (if (and (= f (round f)) (< (abs f) 1e15)) (inexact->exact f) f))]))

;; ---- values -----------------------------------------------------------------------------------------

(define (used v) (cond [(eq? v '?) (give-up)] [(error-value? v) (fail v)] [else v]))
(define (value-at c sheet row column) ((book-value-at (context-book c)) sheet row column))
;; One value: of a range, the one in the formula's own row or column.
;; Where ranges are worked out value by value there is no such one, and to take any would show a wrong number.
(define (one v c)
  (cond
    [(and (context-each? c) (several? v)) (give-up)]
    [(zone? v)
     (define at (context-place c))
     (define-values (row column) (values (place-row at) (place-column at)))
     (define-values (one-row? one-column?) (values (= (zone-top v) (zone-bottom v)) (= (zone-left v) (zone-right v))))
     (used (cond [(and one-row? one-column?) (value-at c (zone-sheet v) (zone-top v) (zone-left v))]
                 [(and one-column? (<= (zone-top v) row (zone-bottom v))) (value-at c (zone-sheet v) row (zone-left v))]
                 [(and one-row? (<= (zone-left v) column (zone-right v))) (value-at c (zone-sheet v) (zone-top v) column)]
                 [else (fail no-value)]))]
    [(matrix? v) (used (vector-ref (matrix-values v) 0))]
    [else (used v)]))

(define (number v)
  (cond [(not v) 0] [(real? v) v] [(eq? v 'TRUE) 1] [(eq? v 'FALSE) 0]
        [(string? v) (or (read-number (string-trim v)) (if (or (written-number v) (written-time v) (maybe-day? v)) (give-up) (fail no-value)))]
        [else (used v)]))
;; Whether Excel may read it as a day, which depends on the country and on today: 3/4/2026, 1 Dec 2025 or Jan 24.
(define (maybe-day? s)
  (and (< (string-length s) 40) (regexp-match? #rx"[0-9]" s)
       (or (day-order (list s)) (regexp-match? #px"(?i:(?<![a-z])(?:jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec))" s))
       #t))
(define (whole v) (exact-floor (number v)))
(define (words v)
  (cond [(not v) ""] [(string? v) v] [(real? v) (general-text v 15)] [else (used v) (symbol->string v)]))
(define (yes? v)
  (cond [(not v) #f] [(real? v) (not (zero? v))] [(eq? v 'TRUE) #t] [(eq? v 'FALSE) #f]
        [(string? v) (case (string-upcase v) [("TRUE") #t] [("FALSE") #f] [else (fail no-value)])]
        [else (used v)]))
(define (said b) (if b 'TRUE 'FALSE))

;; Numbers before texts before yes and no. An empty cell is the other's zero, empty text or no.
(define (rank v) (cond [(real? v) 0] [(string? v) 1] [else 2]))
(define (compare a b)      ; -1, 0 or 1
  (define (filled v other) (or v (cond [(string? other) ""] [(symbol? other) 'FALSE] [else 0])))
  (define-values (x y) (values (filled a b) (filled b a)))
  (define (sign n) (cond [(< n 0) -1] [(> n 0) 1] [else 0]))
  (cond [(not (= (rank x) (rank y))) (sign (- (rank x) (rank y)))]
        [(real? x) (if (<= (abs (- x y)) (* 1e-15 (max (abs x) (abs y)))) 0 (sign (- x y)))]      ; Excel compares fifteen digits
        [(string? x) (let ([p (string-foldcase x)] [q (string-foldcase y)]) (cond [(string=? p q) 0] [(string<? p q) -1] [else 1]))]
        [else (sign (- (if (eq? x 'TRUE) 1 0) (if (eq? y 'TRUE) 1 0)))]))
;; ---- operators --------------------------------------------------------------------------------------

(define (plus a b) (+ (inexact a) (inexact b)))
(define (inexact n) (if (exact-integer? n) n (exact->inexact n)))
(define (power a b)
  (define-values (x y) (values (inexact a) (inexact b)))
  (cond [(and (zero? x) (zero? y)) (fail no-number)]
        [(and (zero? x) (negative? y)) (fail by-zero)]
        [else (define r (expt (exact->inexact x) (if (exact-integer? y) y (exact->inexact y)))) (if (real? r) r (fail no-number))]))
(define (divided a b) (if (zero? b) (fail by-zero) (/ (exact->inexact a) (exact->inexact b))))
(define ((compared ok?) a b) (said (ok? (compare a b))))
(define operators
  (hasheq '+ (lambda (a b) (plus (number a) (number b))) '- (lambda (a b) (- (inexact (number a)) (inexact (number b))))
          '* (lambda (a b) (* (inexact (number a)) (inexact (number b)))) '/ (lambda (a b) (divided (number a) (number b)))
          '^ (lambda (a b) (power (number a) (number b))) '& (lambda (a b) (string-append (words a) (words b)))
          '= (compared zero?) '<> (compared (lambda (n) (not (zero? n)))) '< (compared negative?) '> (compared positive?)
          '<= (compared (lambda (n) (<= n 0))) '>= (compared (lambda (n) (>= n 0)))))

(define (work tree c)
  (cond
    [(not (pair? tree)) (used tree)]
    [else
     (case (car tree)
       [(place) (or ((book-zone-of (context-book c)) (cadr tree) (context-place c)) (if (eq? (reference-sheet-name (cadr tree)) 'other) (give-up) (fail bad-reference)))]
       [(table) (or ((book-table-zone (context-book c)) (cadr tree) (caddr tree) (context-place c)) (give-up))]
       [(name) (let-values ([(its at) ((book-named (context-book c)) (cadr tree) (context-place c))])
                 (if its (work its (struct-copy context c [place at])) (give-up)))]
       [(array) (matrix (length (cdr tree)) (length (cadr tree)) (list->vector (append* (cdr tree))))]
       [(missing) #f]
       [(call) (call (cadr tree) (cddr tree) c)]
       [(negated) (each c (lambda (v) (- (number v))) (work (cadr tree) c))]
       [(percent) (each c (lambda (v) (/ (number v) 100)) (work (cadr tree) c))]
       [else (each c (hash-ref operators (car tree)) (work (cadr tree) c) (work (caddr tree) c))])]))
;; Of one value each, or of ranges value by value.
(define (each c f . all) (each-of c f all used))
(define (each-of c f all given)      ; given: what f is given for a value, or raises
  (cond
    [(and (context-each? c) (ormap (lambda (v) (or (zone? v) (matrix? v))) all))
     (define rows (apply max (map high all)))
     (define columns (apply max (map wide all)))
     (when (> (* rows columns) 2000000) (give-up))
     (define gets (for/list ([v (in-list all)]) (if (or (zone? v) (matrix? v)) (reader v c) (lambda (_i _j) v))))
     (define-values (highs wides) (values (map high all) (map wide all)))
     (matrix rows columns
             (for*/vector #:length (* rows columns) ([i (in-range rows)] [j (in-range columns)])
               (with-handlers ([fault? fault-error])
                 (apply f (for/list ([get (in-list gets)] [h (in-list highs)] [w (in-list wides)])
                            (define-values (y x) (values (if (= h 1) 0 i) (if (= w 1) 0 j)))
                            (if (and (< y h) (< x w)) (given (get y x)) (fail not-there)))))))]
    [else (apply f (for/list ([v (in-list all)]) (one v c)))]))

;; ---- ranges -----------------------------------------------------------------------------------------

(define (high v) (cond [(zone? v) (add1 (- (zone-bottom v) (zone-top v)))] [(matrix? v) (matrix-rows v)] [else 1]))
(define (wide v) (cond [(zone? v) (add1 (- (zone-right v) (zone-left v)))] [(matrix? v) (matrix-columns v)] [else 1]))
(define (reader v c)      ; (row column) in it -> its value, an error too
  (cond [(zone? v) (lambda (i j) (value-at c (zone-sheet v) (+ (zone-top v) i) (+ (zone-left v) j)))]
        [(matrix? v) (lambda (i j) (vector-ref (matrix-values v) (+ (* i (matrix-columns v)) j)))]
        [else (lambda (_i _j) v)]))
;; How many of its rows can have something.
(define (used-rows v c) (if (zone? v) (max 0 (min (high v) (- ((book-rows-in (context-book c)) (zone-sheet v)) (zone-top v)))) (high v)))
(define (for-each-in v c proc)      ; (row column value) for each that is not empty
  (cond [(zone? v) ((book-each-value (context-book c)) v proc)]
        [(matrix? v) (for ([x (in-vector (matrix-values v))] [k (in-naturals)]) (when x (proc (quotient k (matrix-columns v)) (remainder k (matrix-columns v)) x)))]
        [v (proc 0 0 v)]
        [else (void)]))
(define (part v c top left rows columns)
  (cond [(zone? v) (zone (zone-sheet v) (+ (zone-top v) top) (+ (zone-left v) left) (+ (zone-top v) top rows -1) (+ (zone-left v) left columns -1))]
        [else (define get (reader v c)) (matrix rows columns (for*/vector ([i (in-range rows)] [j (in-range columns)]) (get (+ top i) (+ left j))))]))
(define (range? v) (or (zone? v) (matrix? v)))
(define (several? v) (and (range? v) (< 1 (* (high v) (wide v)))))

;; The numbers of a function's arguments: in a range only what is a number counts, and what is given itself is made one.
(define (numbers-in all c)
  (define out '())
  (for ([v (in-list all)])
    (cond [(range? v) (for-each-in v c (lambda (_i _j x) (when (real? (used x)) (set! out (cons x out)))))]
          [else (set! out (cons (number (used v)) out))]))
  (reverse out))
(define (sum all) (for/fold ([n 0]) ([x (in-list all)]) (plus n x)))
(define (average all) (if (null? all) (fail by-zero) (divided (sum all) (length all))))
(define (variance all less)
  (define n (length all))
  (when (<= n less) (fail by-zero))
  (define mean (average all))
  (/ (for/fold ([t 0.0]) ([x (in-list all)]) (+ t (expt (- x mean) 2))) (- n less)))
(define (middle all)
  (define s (list->vector (sort all <)))
  (define n (vector-length s))
  (cond [(zero? n) (fail no-number)] [(odd? n) (vector-ref s (quotient n 2))] [else (/ (plus (vector-ref s (quotient n 2)) (vector-ref s (sub1 (quotient n 2)))) 2)]))

;; ---- conditions such as ">5" -------------------------------------------------------------------------

(define (pattern text)      ; of * and ?, with ~ before one that is meant itself
  (regexp (string-append "^" (string-append*
                              (let next ([cs (string->list text)])
                                (cond [(null? cs) '()]
                                      [(and (char=? (car cs) #\~) (pair? (cdr cs)) (memv (cadr cs) '(#\* #\? #\~))) (cons (regexp-quote (string (cadr cs))) (next (cddr cs)))]
                                      [(char=? (car cs) #\*) (cons ".*" (next (cdr cs)))]
                                      [(char=? (car cs) #\?) (cons "." (next (cdr cs)))]
                                      [else (cons (regexp-quote (string (car cs))) (next (cdr cs)))]))) "$")))
(define (matches-text words)
  (define p (pattern (string-foldcase words)))
  (lambda (v) (and (string? v) (regexp-match? p (string-foldcase v)))))
(define (meets criterion)
  (define k (or criterion 0))
  (define m (and (string? k) (regexp-match #rx"^(<>|<=|>=|=|<|>)?(.*)$" k)))
  (define-values (op rest) (if m (values (or (cadr m) "") (caddr m)) (values "" k)))
  (define target
    (cond [(not (string? rest)) rest]
          [(or (read-number (string-trim rest)) (written-number rest))]
          [(day-order (list rest)) (give-up)]
          [(member (string-upcase rest) '("TRUE" "FALSE")) (string->symbol (string-upcase rest))]
          [else rest]))
  (define equal
    (cond [(real? target) (lambda (v) (or (and (real? v) (= v target)) (and (string? v) (if (maybe-day? v) (give-up) (eqv? (read-number (string-trim v)) target)))))]
          [(symbol? target) (lambda (v) (eq? v target))]
          [(string=? target "") (if (string=? op "") (lambda (v) (or (not v) (equal? v ""))) not)]
          [else (matches-text target)]))
  (define ((ordered ok?) v) (and v (= (rank v) (rank target)) (not (error-value? v)) (ok? (compare v target))))
  (case op
    [("" "=") equal]
    [("<>") (lambda (v) (not (equal v)))]
    [("<") (ordered negative?)] [(">") (ordered positive?)] [("<=") (ordered (lambda (n) (<= n 0)))] [else (ordered (lambda (n) (>= n 0)))]))
(define (known v) (if (eq? v '?) (give-up) v))

;; Calls proc with each place, as (row column), where all of the ranges meet their conditions, and gives how many more there are after the last used row.
(define (where-met pairs c proc)
  (define first-one (caar pairs))
  (define-values (rows columns) (values (high first-one) (wide first-one)))
  (unless (for/and ([p (in-list pairs)]) (and (= (high (car p)) rows) (= (wide (car p)) columns))) (fail no-value))
  (define tests (map (lambda (p) (meets (with-handlers ([fault? fault-error]) (one (cdr p) c)))) pairs))      ; an error is counted like any other value
  (define gets (map (lambda (p) (reader (car p) c)) pairs))
  (define all-empty? (andmap (lambda (t) (t #f)) tests))
  (define strict (for/first ([p (in-list pairs)] [t (in-list tests)] #:unless (t #f)) (cons (car p) t)))
  (cond
    [strict      ; only where that range has something
     (for-each-in (car strict) c
                  (lambda (i j v) (when (and ((cdr strict) (known v)) (for/and ([t (in-list tests)] [get (in-list gets)]) (t (known (get i j))))) (proc i j))))
     0]
    [else
     (define reach (min rows (apply max (map (lambda (p) (used-rows (car p) c)) pairs))))
     (for* ([i (in-range reach)] [j (in-range columns)]) (when (for/and ([t (in-list tests)] [get (in-list gets)]) (t (known (get i j)))) (proc i j)))
     (if all-empty? (* (- rows reach) columns) 0)]))
(define (pairs-of all)
  (if (and (pair? all) (even? (length all)))
      (let next ([all all]) (if (null? all) '() (cons (cons (used (car all)) (cadr all)) (next (cddr all)))))
      (give-up)))
(define (values-where from pairs c)      ; the numbers of a range at those places
  (define first-one (caar pairs))
  ;; SUMIF takes a range as large as the first one, from its corner
  (define its (if (zone? from) (part from c 0 0 (high first-one) (wide first-one)) from))
  (define get (reader its c))
  (define out '())
  (where-met pairs c (lambda (i j) (let ([v (used (get i j))]) (when (real? v) (set! out (cons v out))))))
  (reverse out))
(define (same-size from pairs) (used from) (unless (and (= (high from) (high (caar pairs))) (= (wide from) (wide (caar pairs)))) (fail no-value)))

;; ---- looking up -------------------------------------------------------------------------------------

;; The place of a value among the cells of one row or column, or #f. how: 'same; 'below for the last that is not larger, in a list in order; 'above the other way round.
(define (place-in v line c how)
  (define down? (= (wide line) 1))
  (unless (or down? (= (high line) 1)) (fail not-there))
  (define count (if down? (used-rows line c) (wide line)))
  (define get (let ([get (reader line c)]) (if down? (lambda (i) (known (get i 0))) (lambda (i) (known (get 0 i))))))
  (define wild? (and (string? v) (regexp-match? #rx"[*?~]" v)))
  (define sought (or v 0))
  (case how
    [(same)
     (cond
       [wild? (define ok? (matches-text v)) (for/first ([i (in-range count)] #:when (ok? (get i))) i)]
       [else
        ;; the whole line once, as a column of formulas looks in the same one
        (define (name x) (cond [(real? x) (exact->inexact x)] [(string? x) (string-foldcase x)] [else x]))
        (define (all-of) (for/fold ([h (hash)]) ([i (in-range (sub1 count) -1 -1)]) (define x (get i)) (if x (hash-set h (name x) i) h)))
        (hash-ref (if (zone? line) (hash-ref! (book-found (context-book c)) line all-of) (all-of)) (name sought) #f)])]
    [else
     (define ok? (if (eq? how 'below) (lambda (n) (<= n 0)) (lambda (n) (>= n 0))))
     (let next ([i 0] [found #f])
       (cond [(= i count) found]
             [else (define x (get i))
                   (cond [(or (not x) (error-value? x) (not (= (rank x) (rank sought)))) (next (add1 i) found)]
                         [(ok? (compare x sought)) (next (add1 i) i)]
                         [else found])]))]))
;; The place of the one that comes closest after a value, or before it, in any order.
(define (nearest v line c beyond?)
  (define-values (at _best)
    (for*/fold ([at #f] [best #f]) ([x+i (in-list (let ([out '()]) (for-each-in line c (lambda (i j x) (set! out (cons (cons (known x) (max i j)) out)))) (reverse out)))])
      (define x (car x+i))
      (if (and (not (error-value? x)) (= (rank x) (rank (or v 0))) (beyond? (compare x v)) (or (not at) (beyond? (compare best x)))) (values (cdr x+i) x) (values at best))))
  at)
(define (looked-up all c down?)      ; VLOOKUP, and HLOOKUP when it is not down
  (define-values (sought where index) (values (one (first all) c) (second all) (whole (one (third all) c))))
  (define near? (or (< (length all) 4) (yes? (one (fourth all) c))))
  (unless (range? where) (fail not-there))
  (when (< index 1) (fail no-value))
  (when (> index (if down? (wide where) (high where))) (fail bad-reference))
  (define line (if down? (part where c 0 0 (high where) 1) (part where c 0 0 1 (wide where))))
  (define at (or (place-in sought line c (if near? 'below 'same)) (fail not-there)))
  (define get (reader where c))
  (used (if down? (get at (sub1 index)) (get (sub1 index) at))))

;; ---- rounding and dates ------------------------------------------------------------------------------

(define (decimal x) (if (exact? x) x (string->number (number->string x) 10 'read 'decimal-as-exact)))      ; what is written, not what the machine has
(define (rounded x digits way)      ; way: of a number that is not negative
  (when (> (abs digits) 300) (give-up))
  (define scale (expt 10 digits))
  (define n (/ (way (* (abs (decimal x)) scale)) scale))
  (if (negative? x) (- n) n))
(define (half-up n) (floor (+ n 1/2)))
(define (multiple x of way) (if (zero? of) 0 (* (way (/ (decimal x) (decimal of))) (decimal of))))
(define (date-of v c)
  (define n (number v))
  (when (or (negative? n) (>= n 2958466)) (fail no-number))
  (day->date (exact-floor n) (book-date1904? (context-book c))))
(define (day-of year month day c)
  (define n (date->day (if (< -1 year 1900) (+ year 1900) year) month day (book-date1904? (context-book c))))
  (if (< -1 n 2958466) n (fail no-number)))
(define (month-length year month) (- (date->day year (add1 month) 1 #t) (date->day year month 1 #t)))
(define (seconds-of v) (let ([n (number v)]) (when (negative? n) (fail no-number)) (modulo (exact-round (* 86400 (- n (floor n)))) 86400)))
(define (week-day n c) (modulo (+ (exact-floor n) (if (book-date1904? (context-book c)) 5 6)) 7))      ; 0 for a Sunday
;; The week that has the year's first Thursday is the first; each begins on a Monday.
(define (iso-week day c)
  (define thursday (+ day (- 3 (modulo (sub1 (week-day day c)) 7))))
  (define-values (year _m _d) (date-of thursday c))
  (add1 (quotient (- thursday (day-of year 1 1 c)) 7)))
(define (work-days from to free c)
  (define-values (low high) (values (min from to) (max from to)))
  (define n (for/sum ([d (in-inclusive-range low high)] #:unless (or (memv (week-day d c) '(0 6)) (memv d free))) 1))
  (if (> from to) (- n) n))

;; ---- the functions ----------------------------------------------------------------------------------

;; IF and its like, of every value in a range. What they are given may be an error in places that are not asked for.
(define (every-value? v c) (and (context-each? c) (several? v)))
(define (result tree c) (with-handlers ([fault? fault-error]) (work tree c)))
(define (filled-in v) (if (error-value? v) (fail v) (or v 0)))      ; an empty cell in an array is a zero
(define ((instead-of bad?) all c)
  (define v (result (first all) c))
  (cond [(every-value? v c) (each-of c (lambda (v other) (filled-in (if (bad? v) other v))) (list v (result (second all) c)) known)]
        [else (define its (with-handlers ([fault? fault-error]) (one v c))) (if (bad? its) (work (second all) c) (used its))]))
;; Those that need not all of their arguments, or are asked about an error.
(define lazy
  (hash
   "IF" (lambda (all c)
          (define asked (work (first all) c))
          (cond [(every-value? asked c)
                 (each-of c (lambda (v a b) (filled-in (if (yes? v) a b))) (list asked (if (null? (cdr all)) 'TRUE (result (second all) c)) (if (< (length all) 3) 'FALSE (result (third all) c))) known)]
                [(yes? (one asked c)) (if (null? (cdr all)) 'TRUE (work (second all) c))]
                [(< (length all) 3) 'FALSE]
                [else (work (third all) c)]))
   "IFS" (lambda (all c) (let next ([all (pairs-of all)]) (cond [(null? all) (fail not-there)] [(yes? (one (work (caar all) c) c)) (work (cdar all) c)] [else (next (cdr all))])))
   "SWITCH" (lambda (all c)
              (define v (one (work (first all) c) c))
              (let next ([left (cdr all)])
                (cond [(null? left) (fail not-there)]
                      [(null? (cdr left)) (work (car left) c)]
                      [(zero? (compare v (one (work (car left) c) c))) (work (cadr left) c)]
                      [else (next (cddr left))])))
   "CHOOSE" (lambda (all c) (define i (whole (one (work (first all) c) c))) (if (< 0 i (length all)) (work (list-ref all i) c) (fail no-value)))
   "IFERROR" (instead-of error-value?) "IFNA" (instead-of (lambda (v) (eq? v not-there)))
   "SUMPRODUCT" (lambda (all c)
                  (define inside (struct-copy context c [each? #t]))
                  (define its (map (lambda (a) (work a inside)) all))
                  (define-values (rows columns) (values (high (car its)) (wide (car its))))
                  (unless (for/and ([v (in-list its)]) (and (= (high v) rows) (= (wide v) columns))) (fail no-value))
                  (define gets (map (lambda (v) (reader v c)) its))
                  (define reach (apply min (map (lambda (v) (used-rows v c)) its)))
                  (for*/fold ([t 0]) ([i (in-range reach)] [j (in-range columns)])
                    (plus t (for/fold ([p 1]) ([get (in-list gets)]) (let ([v (used (get i j))]) (* p (if (real? v) (inexact v) 0)))))))
   "ROW" (lambda (all c)
           (define z (if (null? all) #f (zone-or-fail (work (car all) c))))
           (cond [(not z) (add1 (place-row (context-place c)))]
                 [(context-each? c) (matrix (high z) 1 (for/vector ([i (in-inclusive-range (zone-top z) (zone-bottom z))]) (add1 i)))]
                 [else (add1 (zone-top z))]))
   "COLUMN" (lambda (all c)
              (define z (if (null? all) #f (zone-or-fail (work (car all) c))))
              (cond [(not z) (add1 (place-column (context-place c)))]
                    [(context-each? c) (matrix 1 (wide z) (for/vector ([i (in-inclusive-range (zone-left z) (zone-right z))]) (add1 i)))]
                    [else (add1 (zone-left z))]))
   "SUBTOTAL" (lambda (all c) (subtotal (whole (one (work (first all) c) c)) (map (lambda (a) (zone-or-fail (work a c))) (cdr all)) c))))
(define (zone-or-fail v) (if (zone? v) v (fail no-value)))

;; What kind of value it is: an error is one too, and is not passed on.
(define about
  (hash "ISERROR" error-value? "ISERR" (lambda (v) (and (error-value? v) (not (eq? v not-there)))) "ISNA" (lambda (v) (eq? v not-there))
        "ISBLANK" not "ISNUMBER" real? "ISTEXT" string? "ISNONTEXT" (lambda (v) (not (string? v))) "ISLOGICAL" (lambda (v) (memq v '(TRUE FALSE)))))
(define (kind-asked is? tree c)
  (define (answer v) (said (is? (known v))))
  (define v (with-handlers ([fault? fault-error]) (work tree c)))
  (cond
    [(and (context-each? c) (several? v))
     (when (> (* (high v) (wide v)) 2000000) (give-up))
     (define get (reader v c))
     (matrix (high v) (wide v) (for*/vector #:length (* (high v) (wide v)) ([i (in-range (high v))] [j (in-range (wide v))]) (answer (get i j))))]
    [else (answer (with-handlers ([fault? fault-error]) (one v c)))]))
;; Hidden rows count or not by the number; those that a filter hides never do. While one is set Excel takes every hidden row that it is about for its own.
(define (subtotal which zones c)
  (define kind (if (> which 100) (- which 100) which))
  (define b (context-book c))
  (define out '())
  (for ([z (in-list zones)])
    (define hidden
      (for/hasheqv ([r (in-vector ((book-hidden b) (zone-sheet z)))]
                    #:when (and (<= (zone-top z) r (zone-bottom z)) (or (> which 100) (for/or ([f (in-list ((book-filtered b) (zone-sheet z)))]) (<= (car f) r (cdr f))))))
        (values r #t)))
    (for-each-in z c (lambda (i j v)
                       (define f ((book-formula-at b) (zone-sheet z) (+ (zone-top z) i) (+ (zone-left z) j)))
                       (unless (or (hash-ref hidden (+ (zone-top z) i) #f) (and f (regexp-match? #rx"SUBTOTAL[(]" f)))
                         (set! out (cons (used v) out))))))
  (define numbers (filter real? out))
  (case kind
    [(1) (average numbers)] [(2) (length numbers)] [(3) (length out)] [(4) (if (null? numbers) 0 (apply max numbers))] [(5) (if (null? numbers) 0 (apply min numbers))]
    [(6) (apply * numbers)] [(7) (sqrt (variance numbers 1))] [(8) (sqrt (variance numbers 0))] [(9) (sum (reverse numbers))] [(10) (variance numbers 1)] [(11) (variance numbers 0)]
    [else (fail no-value)]))

(define (call name all c)
  (cond
    [(hash-ref about name #f) => (lambda (is?) (if (= (length all) 1) (kind-asked is? (car all) c) (give-up)))]
    [(hash-ref lazy name #f) => (lambda (f) (f (checked name all) c))]
    [(hash-ref plain name #f)
     => (lambda (f)
          (define its (map (lambda (a) (work a c)) all))
          (if (procedure-arity-includes? f (length its)) (apply each c f its) (give-up)))]
    [(hash-ref wide-ones name #f)
     => (lambda (f)
          ;; two work out an array at some places without being asked to, and those that count what meets a condition take an error for one
          (define its
            (for/list ([a (in-list all)] [i (in-naturals)])
              (define array? (or (and (string=? name "INDEX") (= i 0)) (and (string=? name "LOOKUP") (> i 0))))
              ((if (hash-has-key? conditions name) result work) a (if array? (struct-copy context c [each? #t]) c))))
          (wide-call f name its c))]
    [else (give-up)]))
;; Where every value of a range is worked out by itself, one that takes a single value at a place is asked for each that a range has there.
(define (wide-call f name all c)
  (define single? (hash-ref singles name (lambda () (lambda (_i) #f))))
  (define asked (for/list ([v (in-list all)] [i (in-naturals)] #:when (single? i)) v))
  (cond
    [(and (context-each? c) (ormap several? asked))
     (when (> (* (apply max (map high asked)) (apply max (map wide asked)) (apply max (map (lambda (v) (* (used-rows v c) (wide v))) all))) 20000000) (give-up))
     (each-of c
              (lambda now
                (define-values (its _left)
                  (for/fold ([its '()] [left now]) ([v (in-list all)] [i (in-naturals)]) (if (single? i) (values (cons (car left) its) (cdr left)) (values (cons v its) left))))
                (one (f (reverse its) c) c))
              asked (if (hash-has-key? conditions name) known used))]
    [else (f all c)]))
(define conditions      ; which arguments are conditions, by their index
  (hash "COUNTIF" (lambda (i) (= i 1)) "SUMIF" (lambda (i) (= i 1)) "AVERAGEIF" (lambda (i) (= i 1)) "COUNTIFS" odd?
        "SUMIFS" (lambda (i) (and (even? i) (> i 0))) "AVERAGEIFS" (lambda (i) (and (even? i) (> i 0))) "MINIFS" (lambda (i) (and (even? i) (> i 0))) "MAXIFS" (lambda (i) (and (even? i) (> i 0)))))
(define singles         ; which arguments are one value
  (let ([every (lambda (_i) #t)] [first-one zero?] [second-one (lambda (i) (= i 1))])
    (for/fold ([all conditions])
              ([p (in-list `((,every "YEAR" "MONTH" "DAY" "WEEKDAY" "WEEKNUM" "ISOWEEKNUM" "DATEDIF" "DATE" "TEXT" "CONCATENATE")
                             (,first-one "MATCH" "VLOOKUP" "HLOOKUP" "LOOKUP" "XLOOKUP" "RANK" "RANK.EQ") (,second-one "LARGE" "SMALL")))]
               #:when #t [name (in-list (cdr p))])
      (hash-set all name (car p)))))
(define (function-takes name)
  (cond [(or (hash-has-key? plain name) (member name '("ISBLANK" "ISNUMBER" "ISTEXT" "ISNONTEXT" "ISLOGICAL"))) 'one]
        [(or (hash-has-key? about name) (hash-has-key? lazy name) (hash-has-key? wide-ones name)) 'ranges] [else #f]))
(define (checked name all)
  (define least (case name [("ROW" "COLUMN") 0] [("IFERROR" "IFNA" "SUBTOTAL" "IFS" "CHOOSE" "IF") (if (string=? name "IF") 1 2)] [("SWITCH") 3] [else 1]))
  (if (< (length all) least) (give-up) all))

;; Of one value each.
(define plain
  (hash
   "PI" (lambda () pi) "NA" (lambda () (fail not-there)) "TRUE" (lambda () 'TRUE) "FALSE" (lambda () 'FALSE)
   "ABS" (lambda (v) (abs (number v))) "SIGN" (lambda (v) (let ([n (number v)]) (cond [(> n 0) 1] [(< n 0) -1] [else 0])))
   "INT" (lambda (v) (floor (decimal (number v)))) "TRUNC" (lambda (v [d 0]) (rounded (number v) (whole d) floor))
   "ROUND" (lambda (v d) (rounded (number v) (exact-truncate (number d)) half-up)) "ROUNDUP" (lambda (v d) (rounded (number v) (exact-truncate (number d)) ceiling))
   "ROUNDDOWN" (lambda (v d) (rounded (number v) (exact-truncate (number d)) floor))
   "MROUND" (lambda (v m) (let ([x (number v)] [y (number m)]) (when (negative? (* x y)) (fail no-number)) (multiple x y half-up)))
   "CEILING" (lambda (v m) (let ([x (number v)] [y (number m)]) (when (and (positive? x) (negative? y)) (fail no-number)) (multiple x y ceiling)))
   "FLOOR" (lambda (v m) (let ([x (number v)] [y (number m)]) (cond [(zero? y) (fail by-zero)] [(and (positive? x) (negative? y)) (fail no-number)] [else (multiple x y floor)])))
   "MOD" (lambda (a b) (let ([x (number a)] [y (number b)]) (if (zero? y) (fail by-zero) (- x (* y (floor (/ x y)))))))
   "QUOTIENT" (lambda (a b) (let ([y (number b)]) (if (zero? y) (fail by-zero) (truncate (/ (number a) y)))))
   "SQRT" (lambda (v) (let ([n (number v)]) (if (negative? n) (fail no-number) (sqrt (exact->inexact n))))) "POWER" (lambda (a b) (power (number a) (number b)))
   "EXP" (lambda (v) (exp (exact->inexact (number v)))) "LN" (lambda (v) (logarithm (number v) #f)) "LOG10" (lambda (v) (logarithm (number v) 10))
   "LOG" (lambda (v [base 10]) (logarithm (number v) (number base)))
   "EVEN" (lambda (v) (let ([n (number v)]) (* (if (negative? n) -2 2) (ceiling (/ (abs (decimal n)) 2)))))
   "NOT" (lambda (v) (said (not (yes? v))))
   "N" (lambda (v) (cond [(real? v) v] [(eq? v 'TRUE) 1] [else 0])) "T" (lambda (v) (if (string? v) v ""))
   "LEN" (lambda (v) (string-length (words v))) "UPPER" (lambda (v) (string-upcase (words v))) "LOWER" (lambda (v) (string-downcase (words v)))
   "PROPER" (lambda (v) (regexp-replace* #px"\\p{L}+" (words v) (lambda (w) (string-append (string-upcase (substring w 0 1)) (string-downcase (substring w 1))))))
   "TRIM" (lambda (v) (string-trim (regexp-replace* #rx" +" (words v) " ") " ")) "EXACT" (lambda (a b) (said (string=? (words a) (words b))))
   "LEFT" (lambda (v [n 1]) (let ([s (words v)]) (substring s 0 (min (string-length s) (counted n)))))
   "RIGHT" (lambda (v [n 1]) (let ([s (words v)]) (substring s (max 0 (- (string-length s) (counted n))))))
   "MID" (lambda (v from n)
           (define s (words v))
           (define i (whole from))
           (when (< i 1) (fail no-value))
           (define start (min (string-length s) (sub1 i)))
           (substring s start (min (string-length s) (+ start (counted n)))))
   "REPT" (lambda (v n) (let ([s (words v)] [k (counted n)]) (if (> (* k (string-length s)) 32767) (fail no-value) (string-append* (for/list ([_ (in-range k)]) s)))))
   "FIND" (lambda (sought v [from 1]) (found-at (regexp (regexp-quote (words sought))) (words v) (whole from)))
   "SEARCH" (lambda (sought v [from 1])
              (define p (object-name (pattern (string-foldcase (words sought)))))
              (found-at (regexp (substring p 1 (sub1 (string-length p)))) (string-foldcase (words v)) (whole from)))
   "SUBSTITUTE" (lambda (v old new [which #f])
                  (define-values (s o n) (values (words v) (words old) (words new)))
                  (cond [(string=? o "") s]
                        [(not which) (string-replace s o n)]
                        [else (define all (regexp-match-positions* (regexp-quote o) s))
                              (define k (whole which))
                              (cond [(< k 1) (fail no-value)] [(> k (length all)) s]
                                    [else (define p (list-ref all (sub1 k))) (string-append (substring s 0 (car p)) n (substring s (cdr p)))])]))
   "REPLACE" (lambda (v from n new)
               (define s (words v))
               (define i (whole from))
               (when (< i 1) (fail no-value))
               (define start (min (string-length s) (sub1 i)))
               (string-append (substring s 0 start) (words new) (substring s (min (string-length s) (+ start (counted n))))))
   "VALUE" (lambda (v) (cond [(string? v) (or (read-number (string-trim v)) (written-number v) (written-time v) (if (maybe-day? v) (give-up) (fail no-value)))] [else (number v)]))
   "CHAR" (lambda (v) (let ([n (whole v)]) (if (< 0 n 128) (string (integer->char n)) (give-up))))
   "CODE" (lambda (v) (let ([s (words v)]) (cond [(string=? s "") (fail no-value)] [(< (char->integer (string-ref s 0)) 128) (char->integer (string-ref s 0))] [else (give-up)])))
   "DAYS" (lambda (to from) (- (whole to) (whole from)))
   "TIME" (lambda (h m s) (let ([n (+ (* 3600 (whole h)) (* 60 (whole m)) (whole s))]) (if (negative? n) (fail no-number) (/ (modulo n 86400) 86400))))
   "HOUR" (lambda (v) (quotient (seconds-of v) 3600)) "MINUTE" (lambda (v) (quotient (remainder (seconds-of v) 3600) 60)) "SECOND" (lambda (v) (remainder (seconds-of v) 60))
   "PMT" (lambda (rate n now [then 0] [first? 0]) (payment (number rate) (number n) (number now) (number then) (yes? first?)))
   "PV" (lambda (rate n paid [then 0] [first? 0])
          (define-values (r k p f) (values (exact->inexact (number rate)) (number n) (number paid) (number then)))
          (if (zero? r) (- (+ f (* p k))) (let ([g (expt (+ 1 r) k)]) (- (/ (+ f (* p (if (yes? first?) (+ 1 r) 1) (/ (- g 1) r))) g)))))
   "FV" (lambda (rate n paid [now 0] [first? 0])
          (define-values (r k p v) (values (exact->inexact (number rate)) (number n) (number paid) (number now)))
          (if (zero? r) (- (+ v (* p k))) (let ([g (expt (+ 1 r) k)]) (- (+ (* v g) (* p (if (yes? first?) (+ 1 r) 1) (/ (- g 1) r)))))))))
(define (payment rate n now then first?)
  (define r (exact->inexact rate))
  (cond [(zero? n) (fail no-number)]
        [(zero? r) (- (/ (+ now then) n))]
        [else (define g (expt (+ 1 r) n)) (- (/ (* r (+ (* now g) then)) (* (- g 1) (if first? (+ 1 r) 1))))]))
(define (counted n) (let ([k (whole n)]) (if (negative? k) (fail no-value) k)))
(define (logarithm n base)
  (when (or (<= n 0) (and base (<= base 0))) (fail no-number))
  (cond [(not base) (log (exact->inexact n))]
        [(= base 1) (fail by-zero)]
        [(and (= base 10) (exact-power n))]
        [else (/ (log (exact->inexact n)) (log (exact->inexact base)))]))
(define (exact-power n) (for/first ([k (in-range -15 16)] #:when (= (decimal n) (expt 10 k))) k))
(define (found-at rx s from)
  (when (or (< from 1) (> from (add1 (string-length s)))) (fail no-value))
  (define m (regexp-match-positions rx s (sub1 from)))
  (if m (add1 (caar m)) (fail no-value)))

;; Of ranges.
(define (numbers f) (lambda (all c) (f (numbers-in all c))))
(define (extreme f) (numbers (lambda (all) (if (null? all) 0 (apply f all)))))
(define (truths all c)
  (define out (append* (for/list ([v (in-list all)])
                         (cond [(range? v) (define its '())
                                           (for-each-in v c (lambda (_i _j x) (unless (string? (used x)) (set! its (cons (yes? x) its)))))
                                           its]
                               [else (list (yes? (used v)))]))))
  (if (null? out) (fail no-value) out))
(define (nth way) (lambda (all c)
                    (define its (sort (numbers-in (list (first all)) c) way))
                    (define k (exact-ceiling (number (one (second all) c))))
                    (if (<= 1 k (length its)) (list-ref its (sub1 k)) (fail no-number))))
(define (where f)        ; SUMIFS and its like: the range first
  (lambda (all c) (define pairs (pairs-of (cdr all))) (same-size (car all) pairs) (f (values-where (car all) pairs c))))
(define (where-one f)    ; SUMIF and its like: the range last, or none
  (lambda (all c) (f (values-where (used (if (= (length all) 3) (third all) (first all))) (pairs-of (take all 2)) c))))
(define (joined all c) (string-append* (texts-in all c)))
(define (texts-in all c)
  (append* (for/list ([v (in-list all)])
             (define get (reader v c))
             (when (> (* (used-rows v c) (wide v)) 100000) (give-up))
             (for*/list ([i (in-range (used-rows v c))] [j (in-range (wide v))]) (words (used (get i j)))))))
(define (free-days all c) (map exact-floor (numbers-in all c)))
(define needs      ; how many arguments, from and to
  (hash "SUMIF" '(2 . 3) "AVERAGEIF" '(2 . 3) "COUNTIF" '(2 . 2) "SUMIFS" '(3 . 255) "AVERAGEIFS" '(3 . 255) "MINIFS" '(3 . 255) "MAXIFS" '(3 . 255) "COUNTIFS" '(2 . 254)
        "VLOOKUP" '(3 . 4) "HLOOKUP" '(3 . 4) "MATCH" '(2 . 3) "INDEX" '(2 . 3) "XLOOKUP" '(3 . 6) "LOOKUP" '(2 . 3) "LARGE" '(2 . 2) "SMALL" '(2 . 2) "RANK" '(2 . 3) "RANK.EQ" '(2 . 3)
        "DATE" '(3 . 3) "YEAR" '(1 . 1) "MONTH" '(1 . 1) "DAY" '(1 . 1) "WEEKDAY" '(1 . 2) "WEEKNUM" '(1 . 2) "ISOWEEKNUM" '(1 . 1) "DATEDIF" '(3 . 3) "TRANSPOSE" '(1 . 1) "EDATE" '(2 . 2) "EOMONTH" '(2 . 2) "TODAY" '(0 . 0) "NOW" '(0 . 0) "NETWORKDAYS" '(2 . 3)
        "WORKDAY" '(2 . 3) "ROWS" '(1 . 1) "COLUMNS" '(1 . 1) "TEXT" '(2 . 2) "TEXTJOIN" '(3 . 255) "COUNTBLANK" '(1 . 1) "NPV" '(2 . 255)))
(define (moved-months v by c)
  (define-values (y m d) (date-of v c))
  (define all (+ (* 12 y) (sub1 m) (exact-truncate (number by))))
  (values (quotient all 12) (add1 (remainder all 12)) d))
(define all-wide
  (hash
   "SUM" (numbers sum) "AVERAGE" (numbers average) "MIN" (extreme min) "MAX" (extreme max) "PRODUCT" (numbers (lambda (all) (if (null? all) 0 (apply * all))))
   "MEDIAN" (numbers middle) "STDEV" (numbers (lambda (all) (sqrt (variance all 1)))) "STDEV.S" (numbers (lambda (all) (sqrt (variance all 1))))
   "STDEV.P" (numbers (lambda (all) (sqrt (variance all 0)))) "STDEVP" (numbers (lambda (all) (sqrt (variance all 0)))) "VAR" (numbers (lambda (all) (variance all 1)))
   "VAR.S" (numbers (lambda (all) (variance all 1))) "VAR.P" (numbers (lambda (all) (variance all 0))) "VARP" (numbers (lambda (all) (variance all 0)))
   "COUNT" (lambda (all c)
             (for/sum ([v (in-list all)])
               (cond [(range? v) (define n 0) (for-each-in v c (lambda (_i _j x) (when (real? (known x)) (set! n (add1 n))))) n]
                     [(or (real? v) (memq v '(TRUE FALSE)) (and (string? v) (read-number (string-trim v)))) 1] [else 0])))
   "COUNTA" (lambda (all c) (for/sum ([v (in-list all)]) (cond [(range? v) (define n 0) (for-each-in v c (lambda (_i _j x) (known x) (set! n (add1 n)))) n] [else 1])))
   "COUNTBLANK" (lambda (all c)
                  (define v (first all))
                  (define n 0)
                  (for-each-in v c (lambda (_i _j x) (unless (equal? (known x) "") (set! n (add1 n)))))
                  (- (* (high v) (wide v)) n))
   "AND" (lambda (all c) (said (andmap values (truths all c)))) "OR" (lambda (all c) (said (and (ormap values (truths all c)) #t)))
   "XOR" (lambda (all c) (said (odd? (count values (truths all c)))))
   "LARGE" (nth >) "SMALL" (nth <)
   "RANK" (lambda (all c) (rank-of all c)) "RANK.EQ" (lambda (all c) (rank-of all c))
   "SUMIF" (where-one sum) "AVERAGEIF" (where-one average) "SUMIFS" (where sum) "AVERAGEIFS" (where average)
   "MINIFS" (where (lambda (all) (if (null? all) 0 (apply min all)))) "MAXIFS" (where (lambda (all) (if (null? all) 0 (apply max all))))
   "COUNTIF" (lambda (all c) (define n 0) (+ (where-met (pairs-of all) c (lambda (_i _j) (set! n (add1 n)))) n))
   "COUNTIFS" (lambda (all c) (define n 0) (+ (where-met (pairs-of all) c (lambda (_i _j) (set! n (add1 n)))) n))
   "VLOOKUP" (lambda (all c) (looked-up all c #t)) "HLOOKUP" (lambda (all c) (looked-up all c #f))
   "MATCH" (lambda (all c)
             (define how (if (= (length all) 3) (number (one (third all) c)) 1))
             (add1 (or (place-in (one (first all) c) (second all) c (cond [(zero? how) 'same] [(positive? how) 'below] [else 'above])) (fail not-there))))
   "INDEX" (lambda (all c)
             (define v (first all))
             (define a (whole (one (second all) c)))
             (define-values (row column) (cond [(= (length all) 3) (values a (whole (one (third all) c)))] [(= (high v) 1) (values 1 a)] [else (values a (if (= (wide v) 1) 1 0))]))
             (when (or (negative? row) (negative? column)) (fail no-value))
             (when (or (> row (high v)) (> column (wide v))) (fail bad-reference))
             (part v c (if (zero? row) 0 (sub1 row)) (if (zero? column) 0 (sub1 column)) (if (zero? row) (high v) 1) (if (zero? column) (wide v) 1)))
   "LOOKUP" (lambda (all c)
              ;; of one range with rows and columns it looks along the longer side, and takes what is at the other end
              (define its (second all))
              (define across? (> (wide its) (high its)))
              (define-values (line from)
                (cond [(or (= (high its) 1) (= (wide its) 1)) (values its (last all))]
                      [(= (length all) 3) (fail not-there)]
                      [across? (values (part its c 0 0 1 (wide its)) (part its c (sub1 (high its)) 0 1 (wide its)))]
                      [else (values (part its c 0 0 (high its) 1) (part its c 0 (sub1 (wide its)) (high its) 1))]))
              (define at (or (place-in (one (first all) c) line c 'below) (fail not-there)))
              (used ((reader from c) (if (= (wide from) 1) at 0) (if (= (wide from) 1) 0 at))))
   "XLOOKUP" (lambda (all c)
               (define-values (line from) (values (second all) (third all)))
               (define (given i usual) (if (> (length all) i) (number (one (list-ref all i) c)) usual))
               (define mode (given 4 0))
               (unless (and (memv mode '(-1 0 1 2)) (= 1 (given 5 1))) (give-up))
               (define sought (one (first all) c))
               (define at
                 (or (place-in (if (and (string? sought) (not (= mode 2))) (regexp-replace* #rx"[*?~]" sought "~\\0") sought) line c 'same)
                     (and (memv mode '(-1 1)) (nearest sought line c (if (= mode 1) positive? negative?)))))
               (cond [at (if (= (wide line) 1) (part from c at 0 1 (wide from)) (part from c 0 at (high from) 1))]
                     [(> (length all) 3) (or (fourth all) (fail not-there))]
                     [else (fail not-there)]))
   "TRANSPOSE" (lambda (all c)
                 (define v (first all))
                 (when (> (* (high v) (wide v)) 2000000) (give-up))
                 (define get (reader v c))
                 (matrix (wide v) (high v) (for*/vector #:length (* (wide v) (high v)) ([j (in-range (wide v))] [i (in-range (high v))]) (get i j))))
   "ROWS" (lambda (all _c) (high (first all))) "COLUMNS" (lambda (all _c) (wide (first all)))
   "CONCATENATE" (lambda (all c) (string-append* (map (lambda (v) (words (one v c))) all))) "CONCAT" joined
   "TEXTJOIN" (lambda (all c)
                (define skip? (or (not (second all)) (yes? (one (second all) c))))      ; left out, it is yes
                (string-join (filter (lambda (s) (not (and skip? (string=? s "")))) (texts-in (cddr all) c)) (words (one (first all) c))))
   "TEXT" (lambda (all c)
            (define-values (v f) (values (one (first all) c) (parse-number-format (words (one (second all) c)))))
            (define-values (text _color) (if (and (string? v) (not (read-number (string-trim v)))) (if (maybe-day? v) (give-up) (format-text f v)) (format-number f (number v) #:date1904? (book-date1904? (context-book c)))))
            text)
   "TODAY" (lambda (_all c) (exact-floor (book-today (context-book c)))) "NOW" (lambda (_all c) (book-today (context-book c)))
   "DATE" (lambda (all c) (apply day-of (append (map (lambda (v) (exact-truncate (number (one v c)))) all) (list c))))
   "YEAR" (lambda (all c) (let-values ([(y _m _d) (date-of (one (first all) c) c)]) y)) "MONTH" (lambda (all c) (let-values ([(_y m _d) (date-of (one (first all) c) c)]) m))
   "DAY" (lambda (all c) (let-values ([(_y _m d) (date-of (one (first all) c) c)]) d))
   "WEEKDAY" (lambda (all c)
               (define day (week-day (number (one (first all) c)) c))
               (define kind (if (= (length all) 2) (whole (one (second all) c)) 1))
               (case kind [(1) (add1 day)] [(2) (add1 (modulo (sub1 day) 7))] [(3) (modulo (sub1 day) 7)]
                 [(11 12 13 14 15 16 17) (add1 (modulo (- day (- kind 10)) 7))] [else (fail no-number)]))
   "WEEKNUM" (lambda (all c)
               (define day (whole (one (first all) c)))
               (define kind (if (= (length all) 2) (whole (one (second all) c)) 1))
               (define-values (year _m _d) (date-of day c))
               (define first-day (case kind [(1 17) 0] [(2 11) 1] [(12 13 14 15 16) (- kind 10)] [(21) #f] [else (fail no-number)]))      ; of the week, 0 for a Sunday
               (cond [first-day (define start (day-of year 1 1 c))
                                (add1 (quotient (+ (- day start) (modulo (- (week-day start c) first-day) 7)) 7))]
                     [else (iso-week day c)]))
   "ISOWEEKNUM" (lambda (all c) (iso-week (whole (one (first all) c)) c))
   "DATEDIF" (lambda (all c)
               (define-values (from to) (values (whole (one (first all) c)) (whole (one (second all) c))))
               (when (> from to) (fail no-number))
               (define-values (y m d) (date-of from c))
               (define-values (y2 m2 d2) (date-of to c))
               (define months (- (+ (* 12 (- y2 y)) (- m2 m)) (if (< d2 d) 1 0)))
               (case (string-upcase (words (one (third all) c)))
                 [("D") (- to from)] [("M") months] [("Y") (quotient months 12)] [("YM") (remainder months 12)]
                 [("YD" "MD") (give-up)]      ; Excel's own answers are wrong for some days, as its documentation says
                 [else (fail no-number)]))
   "EDATE" (lambda (all c) (let-values ([(y m d) (moved-months (one (first all) c) (one (second all) c) c)]) (day-of y m (min d (month-length y m)) c)))
   "EOMONTH" (lambda (all c) (let-values ([(y m _d) (moved-months (one (first all) c) (one (second all) c) c)]) (day-of y m (month-length y m) c)))
   "NETWORKDAYS" (lambda (all c) (work-days (whole (one (first all) c)) (whole (one (second all) c)) (free-days (cddr all) c) c))
   "WORKDAY" (lambda (all c)
               (define by (exact-truncate (number (one (second all) c))))
               (define free (free-days (cddr all) c))
               (when (> (abs by) 100000) (give-up))
               (let next ([day (whole (one (first all) c))] [left (abs by)])
                 (cond [(zero? left) day]
                       [else (define d ((if (negative? by) sub1 add1) day)) (next d (if (or (memv (week-day d c) '(0 6)) (memv d free)) left (sub1 left)))])))
   "NPV" (lambda (all c)
           (define rate (exact->inexact (number (one (first all) c))))
           (for/fold ([t 0.0]) ([x (in-list (numbers-in (cdr all) c))] [i (in-naturals 1)]) (+ t (/ x (expt (+ 1 rate) i)))))))
(define (rank-of all c)
  (define x (number (one (first all) c)))
  (define its (numbers-in (list (second all)) c))
  (unless (memf (lambda (y) (= x y)) its) (fail not-there))
  (define up? (and (= (length all) 3) (yes? (one (third all) c))))
  (add1 (count (lambda (y) (if up? (< y x) (> y x))) its)))
(define wide-ones
  (for/hash ([(name f) (in-hash all-wide)])
    (define n (hash-ref needs name '(1 . 255)))
    (values name (lambda (all c) (if (<= (car n) (length all) (cdr n)) (f all c) (give-up))))))
