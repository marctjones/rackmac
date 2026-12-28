#lang racket/base
;; What the columns of a CSV file have, for a file that keeps numbers and dates apart from texts: each column is one kind as a whole, so a code
;; such as 007 stays as it is written and takes the codes beside it along.
(require racket/contract/base racket/list racket/string "formula.rkt" "kinds.rkt" "number-format.rkt" "sheet.rkt")
(provide
 (contract-out
  ;; The table with numbers and dates for the texts that are written so, by the kinds that a person gave its columns (sheet-kinds) or by what is in them; and in
  ;; words for the person what was not certain, or "".
  [with-typed-columns (-> sheet? (values sheet? string?))]))

(define text-look (struct-copy look plain-look [format (parse-number-format "@")]))

(define (with-typed-columns s)
  (define columns       ; column -> (cons row text), from the top
    (for*/fold ([all (hasheqv)] #:result (for/hasheqv ([(c its) (in-hash all)]) (values c (reverse its))))
               ([l (in-vector (sheet-lines s))] [c (in-vector (line-cells l))] #:when (string? (cell-value c)) #:unless (string=? (string-trim (cell-value c)) ""))
      (hash-update all (cell-column c) (lambda (its) (cons (cons (line-row l) (cell-value c)) its)) '())))
  (define comma? (decimal-comma? (for*/list ([its (in-hash-values columns)] [t (in-list its)]) (cdr t))))
  (define found
    (for/hasheqv ([(c its) (in-hash columns)])
      (define given (hash-ref (sheet-kinds s) c #f))
      (define below (let ([its (filter (lambda (t) (positive? (car t))) its)]) (map cdr (if (null? its) (hash-ref columns c) its))))
      (values c (or given (kind-of below (map cdr its) comma?)))))
  (define (fits? kind text) (case kind [(number) (number-in text comma?)] [(ymd dmy mdy) (day-in text kind)] [else #f]))
  ;; names of columns stand in the first row when one of them is not what its column has
  (define heading?
    (for/or ([(c its) (in-hash columns)])
      (define kind (hash-ref found c))
      (and (memq kind '(number ymd dmy mdy)) (zero? (car (first its))) (pair? (cdr its)) (not (fits? kind (cdr (first its)))))))

  (define looks (make-hash (list (cons plain-look 0) (cons text-look 1))))
  (define (look-number code)
    (define l (struct-copy look plain-look [format (parse-number-format code)]))
    (hash-ref! looks l (lambda () (hash-count looks))))
  (define makers       ; column -> a procedure of a text that gives its value and look, or #f to leave it a text
    (for/hasheqv ([(c kind) (in-hash found)])
      (define texts (map cdr (let ([its (hash-ref columns c)]) (if (and heading? (zero? (car (first its)))) (cdr its) its))))
      (values c
              (case kind
                [(number) (define code (number-codes texts comma?)) (lambda (t) (let ([n (number-in t comma?)]) (and n (cons n (look-number (code t))))))]
                [(ymd dmy mdy) (define its-look (look-number (day-code texts kind))) (lambda (t) (let ([d (day-in t kind)]) (and d (cons d its-look))))]
                [(text) (lambda (t) (cons (string->immutable-string t) 1))]
                [else (lambda (_t) #f)]))))
  (define lines
    (for/vector #:length (vector-length (sheet-lines s)) ([l (in-vector (sheet-lines s))])
      (define names? (and heading? (zero? (line-row l))))
      (line (line-row l)
            (for/vector #:length (vector-length (line-cells l)) ([c (in-vector (line-cells l))])
              (define v (cell-value c))
              (define its (and (not names?) (string? v) ((hash-ref makers (cell-column c) (lambda () (lambda (_t) #f))) v)))
              (if its (cell (cell-column c) (car its) (cdr its) #f) (cell (cell-column c) v 0 #f))))))
  (define unsure
    (sort (for/list ([(c kind) (in-hash found)]
                     #:when (and (eq? kind 'mdy) (not (hash-ref (sheet-kinds s) c #f))
                                 (for/and ([t (in-list (hash-ref columns c))]) (let ([d (day-parts (cdr t))]) (or (not d) (<= (second d) 12))))))
            c) <))
  (values (struct-copy sheet s [lines lines] [looks (for/vector ([p (in-list (sort (hash->list looks) < #:key cdr))]) (car p))]
                       [column-looks (for/hasheqv ([(c kind) (in-hash found)] #:when (eq? kind 'text)) (values c 1))])
          (if (null? unsure)
              ""
              (format "The dates in column~a ~a are read with the month first. If the day comes first, say so with Kind of Column in the CSV file, and make the .xlsx file again."
                      (if (null? (cdr unsure)) "" "s") (string-join (map column->letters unsure) ", ")))))

;; below: the texts without the first row's, which may be the column's name. #f for words.
(define (kind-of below all comma?)
  (define numbers (count (lambda (t) (number-in t comma?)) below))
  (cond [(ormap code? all) 'text]
        [(day-order below) => (lambda (order) (and (andmap (lambda (t) (day-in t order)) below) order))]
        [(> (* 2 numbers) (length below)) 'number]
        [else #f]))

;; ---- numbers ----------------------------------------------------------------------------------------

;; What only looks like a number: with zeros or a plus sign before it, more digits than Excel keeps, digits in groups as in telephone numbers, or an E as in 12E5.
(define (code? t)
  (define s (string-trim t))
  (and (written-number s)
       (or (regexp-match? #px"^(?:[+]|-?0[0-9])|^[0-9]+[eE][0-9]+$" s)
           (> (string-length (regexp-replace* #px"^0*|[^0-9]" (regexp-replace #px"[eE].*$" (regexp-replace* #px"[^0-9eE]" s "") "") "")) 15)
           (and (regexp-match? #px"[0-9][ '\u00A0\u202F]+[0-9]" s) (not (regexp-match? #px"^[^0-9]*[0-9]{1,3}(?:[ '\u00A0\u202F][0-9]{3})+(?:[.,][0-9]+)?[^0-9]*$" s))))))

;; Whether the table has a comma before the decimals: 1,234 says neither, so the others do.
(define (decimal-comma? texts)
  (define (some? rx) (for/or ([t (in-list texts)]) (and (regexp-match? rx t) (written-number t) #t)))
  (and (some? #px"^[^.,]*(?:[.][0-9]{3})*,(?:[0-9]{1,2}|[0-9]{4,})[^0-9]*$|[.][0-9]{3},[0-9]")
       (not (some? #px"^[^.,]*(?:,[0-9]{3})*[.](?:[0-9]{1,2}|[0-9]{4,})[^0-9]*$|,[0-9]{3}[.][0-9]|^[^0-9.,]*[.][0-9]"))))
(define (with-point t comma?) (if comma? (string-replace (string-replace t "." "") "," ".") t))
(define (number-in t comma?)
  (define plain (string-replace (with-point t comma?) "%" ""))
  (define n (written-number plain))
  (define v (and n (if (string-contains? t "%") (/ (exactly n) 100) n)))
  (and v (if (integer? v) (inexact->exact v) (exact->inexact v))))
(define (exactly n) (if (exact? n) n (string->number (number->string n) 10 'read 'decimal-as-exact)))

;; Gives the code of the number format for each text: as many decimals as the column has, and the text's own sign.
(define (number-codes texts comma?)
  (define (decimals t) (let ([m (regexp-match #px"[.]([0-9]+)[^0-9]*$" (as-numbers t comma?))]) (if m (string-length (cadr m)) 0)))
  (define numbers (filter (lambda (t) (number-in t comma?)) texts))
  (define all (map decimals numbers))
  (define most (min 10 (apply max 0 all)))
  (define even? (or (null? all) (= (apply min all) (apply max all))))
  (define groups? (for/or ([t (in-list numbers)]) (regexp-match? #px"[0-9][, '\u00A0\u202F][0-9]{3}" (as-numbers t comma?))))
  (define digits (string-append (if groups? "#,##0" "0") (if (zero? most) "" (string-append "." (make-string most #\0)))))
  (lambda (t)
    (define money (regexp-match #px"\\p{Sc}" t))
    (cond [(regexp-match? #rx"%" t) (string-append digits "%")]
          [money (define sign (string-append "\"" (car money) "\""))
                 (define one (if (regexp-match? #px"\\p{Sc}\\s*[)]?$" t) (string-append digits " " sign) (string-append sign digits)))
                 (string-append one ";-" one)]
          [(or groups? (and even? (positive? most))) digits]
          [else "General"])))
;; With a point for the decimals and commas between the thousands, where a single comma or point can be either.
(define (as-numbers t comma?)
  (if comma? (list->string (for/list ([c (in-string t)]) (case c [(#\.) #\,] [(#\,) #\.] [else c]))) t))

;; ---- days -------------------------------------------------------------------------------------------

(define day-text #px"^\\s*([0-9]{1,4})([-/.])([0-9]{1,2})\\2([0-9]{1,4})(?:[T ]+([0-9]{1,2}):([0-9]{2})(?::([0-9]{2}))?(?:\\s*([aApP])[mM])?)?\\s*$")
;; The three numbers as they stand, and the time as a part of a day; #f for a text with more to it, such as a time zone.
(define (day-parts t)
  (define m (regexp-match day-text t))
  (define (at i) (let ([s (list-ref m i)]) (if s (string->number s) 0)))
  (and m
       (let* ([half (list-ref m 8)] [hours (if half (+ (modulo (at 5) 12) (if (string-ci=? half "p") 12 0)) (at 5))])
         (and (< hours 24) (< (at 6) 60) (< (at 7) 60) (or (not half) (<= 1 (at 5) 12))
              (list (at 1) (at 3) (at 4) (/ (+ (* 3600 hours) (* 60 (at 6)) (at 7)) 86400))))))
(define (day-in t order)
  (define p (day-parts t))
  (define-values (y m d)
    (cond [(not p) (values 0 0 0)]
          [else (case order [(ymd) (values (first p) (second p) (third p))] [(dmy) (values (third p) (second p) (first p))] [else (values (third p) (first p) (second p))])]))
  (define year (if (< y 100) (+ y (if (< y 50) 2000 1900)) y))
  (and p (<= 1900 year 9999) (<= 1 m 12) (<= 1 d 31)
       (let ([n (date->day year m d #f)])
         (define-values (_y month _d) (day->date n #f))
         (and (= month m) (let ([v (+ n (fourth p))]) (if (integer? v) v (exact->inexact v)))))))
;; As the texts have them: the sign between the numbers, zeros before them, and the time.
(define (day-code texts order)
  (define all (filter values (for/list ([t (in-list texts)]) (regexp-match day-text t))))
  (define sign (if (null? all) "-" (third (first all))))
  (define short? (for/or ([m (in-list all)]) (or (= 1 (string-length (fourth m))) (= 1 (string-length (if (eq? order 'ymd) (fifth m) (second m)))))))
  (define-values (month day) (if short? (values "m" "d") (values "mm" "dd")))
  (string-append (string-join (case order [(ymd) (list "yyyy" month day)] [(dmy) (list day month "yyyy")] [else (list month day "yyyy")]) sign)
                 (cond [(ormap (lambda (m) (list-ref m 7)) all) " hh:mm:ss"] [(ormap (lambda (m) (list-ref m 5)) all) " hh:mm"] [else ""])))
