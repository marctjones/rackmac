#lang racket/base
;; What a text that somebody types in a cell of Excel's becomes: a number, a date, yes or no, a formula or a text, and the number format that it asks for.
;; As in Excel, but that a number with zeros before it, or with more digits than Excel keeps, stays the text that it is.
(require racket/contract/base racket/list racket/string "kinds.rkt" "number-format.rkt" "parse-formula.rkt" "references.rkt" "scan.rkt" "sheet.rkt")
(provide
 (contract-out
  ;; format: the one that the cell has. Gives the value, the formula or #f, and the code of a number format, or #f to leave the cell's own.
  [as-in-files (-> string? string?)]       ; a formula with the names of its functions as Excel's files have them
  [text-to-edit (-> sheet? exact-nonnegative-integer? exact-nonnegative-integer? string?)]      ; what a person edits in a cell: typed again it gives the same
  [typed-value (-> string? number-format? #:date1904? boolean? (values (or/c #f real? string? symbol?) (or/c #f string?) (or/c #f string?)))]))

(define most-characters 32767)
(define (typed-value s format #:date1904? date1904?)
  (define t (string-trim s))
  (define plain? (equal? format general-format))
  (define (text) (values (string->immutable-string s) #f #f))
  (define negative? (regexp-match? #px"^[-(]" t))
  (cond
    [(string=? s "") (values #f #f #f)]
    [(> (string-length s) most-characters) (raise-user-error (string-append "A cell of an Excel file holds " (number->string most-characters) " characters at most."))]
    [(text-format? format) (text)]
    [(char=? (string-ref s 0) #\') (values (string->immutable-string (substring s 1)) #f #f)]
    [(and (char=? (string-ref s 0) #\=) (> (string-length t) 1))
     (define formula (as-in-files (substring t 1)))
     (define problem (formula-problem formula))
     (when problem (raise-user-error problem))
     (values '? formula #f)]
    [(member (string-upcase t) '("TRUE" "FALSE")) (values (string->symbol (string-upcase t)) #f #f)]
    [(day-in t format date1904?) => (lambda (found) (values (car found) #f (if (date-format? format) #f (cdr found))))]
    [(time-in t) => (lambda (found) (values (car found) #f (if (date-format? format) #f (cdr found))))]
    [(regexp-match? #px"^[-+]?0[0-9]" t) (text)]                              ; 00123 is a number of something, and no quantity
    [(> (string-length (regexp-replace* #px"^[-+]?0*|[^0-9]" (regexp-replace #px"[eE].*$" t "") "")) 15) (text)]
    ;; 47 1234 5678 is a telephone number, and 1 234 567 is not
    [(and (regexp-match? #px"[0-9][ '\u00A0\u202F]+[0-9]" t) (not (regexp-match? #px"^[^0-9]*[0-9]{1,3}(?:[ '\u00A0\u202F][0-9]{3})+(?:[.,][0-9]+)?[^0-9]*$" t))) (text)]
    [(written-number t)
     => (lambda (n)
          (define decimals (let ([m (regexp-match #px"[.,]([0-9]+)[^0-9]*$" t)]) (if (and m (not (= (string-length (cadr m)) 3))) "0.00" "0")))
          (define percent? (regexp-match? #rx"%" t))
          (define code
            (cond [(not plain?) #f]
                  [percent? (if (string=? decimals "0") "0%" "0.00%")]
                  [(regexp-match #px"\\p{Sc}" t)
                   => (lambda (m)
                        (define sign (string-append "\"" (car m) "\""))
                        (define digits (if (string=? decimals "0") "#,##0" "#,##0.00"))
                        (define (one digits) (if (regexp-match? #px"\\p{Sc}\\s*[)]?$" t) (string-append digits " " sign) (string-append sign digits)))
                        (string-append (one digits) ";-" (one digits)))]
                  [(regexp-match? #px"[0-9][,.' \u00A0\u202F][0-9]{3}" t) (if (string=? decimals "0") "#,##0" "#,##0.00")]
                  [else #f]))
          ;; a cell that shows percents takes 12 as 12%
          (define v (if (and (percent-format? format) (not percent?) (>= (abs n) 1)) (/ n 100) n))
          (values (if (exact-integer? v) v (exact->inexact v)) #f code))]
    [else (text)]))

(define day #px"^([0-9]{1,4})([-/.])([0-9]{1,2})[-/.]([0-9]{1,4})(?:[T ]+(.*))?$")
;; 24 Dec 2026, 24-Dec-26 and December 24, 2026, as formats show them
(define named-day #px"^(?i:([0-9]{1,2})[- ]+([a-z]{3,9})[-, ]+([0-9]{4}|[0-9]{2})|([a-z]{3,9}) +([0-9]{1,2}),? +([0-9]{4}))$")
(define months '("january" "february" "march" "april" "may" "june" "july" "august" "september" "october" "november" "december"))
(define (month-named s)
  (define small (string-downcase s))
  (for/first ([m (in-list months)] [n (in-naturals 1)] #:when (or (string=? m small) (string=? (substring m 0 3) small))) n))
;; (cons number format), or #f. A day like 3/4/2026 is read in the order in which the cell shows days.
(define (day-in s format date1904?)
  (define named (regexp-match named-day s))
  (define month (and named (month-named (or (third named) (fifth named)))))
  (if month
      (let ([found (numbered-day (string-join (list (or (fourth named) (seventh named)) (number->string month) (or (second named) (sixth named))) "-") format date1904? (and (fourth named) (= (string-length (fourth named)) 2)))])
        (and found (cons (car found) (if (second named) "d mmm yyyy" "mmm d, yyyy"))))
      (numbered-day s format date1904? #f)))
(define (numbered-day s format date1904? short-year?)
  (define m (regexp-match day s))
  (define guessed (and m (if short-year? 'ymd (day-order (list s)))))
  (define order (if (and (eq? guessed 'mdy) (<= (string->number (fourth m)) 12) (day-first? format)) 'dmy guessed))
  (define its (and order (map string->number (list (second m) (fourth m) (fifth m)))))
  (define-values (year month d)
    (case order [(ymd) (apply values its)] [(dmy) (values (third its) (second its) (first its))] [(mdy) (values (third its) (first its) (second its))] [else (values 0 0 0)]))
  (define full (if (< year 100) (+ year (if (< year 30) 2000 1900)) year))
  (define time (and m (sixth m) (time-in (sixth m))))
  (define n (and order (>= full 1900) (<= 1 month 12) (date->day full month d date1904?)))
  (and n (>= n 0) (or (not (sixth m)) time)
       (let-values ([(_y back _d) (day->date n date1904?)])
         (and (= back month)      ; there is no 31 June
              (cons (if time (exact->inexact (+ n (car time))) n)
                    (string-append (case order
                                     [(ymd) (string-join '("yyyy" "mm" "dd") (third m))]
                                     [(dmy) (string-join '("dd" "mm" "yyyy") (third m))]
                                     [else (string-join '("m" "d" "yyyy") (third m))])
                                   (if time " h:mm" "")))))))
(define (time-in s)
  (define m (regexp-match #px"^([0-9]{1,2}):([0-9]{2})(?::([0-9]{2}))?\\s*(?i:(am|pm))?$" s))
  (define-values (h mi se) (if m (values (string->number (second m)) (string->number (third m)) (string->number (or (fourth m) "0"))) (values 99 0 0)))
  (define half (and m (fifth m) (string-downcase (fifth m))))
  (and (< mi 60) (< se 60) (if half (<= 1 h 12) (< h 24))
       (cons (exact->inexact (/ (+ (* 3600 (if half (+ (remainder h 12) (if (string=? half "pm") 12 0)) h)) (* 60 mi) se) 86400))
             (string-append "h:mm" (if (fourth m) ":ss" "") (if half " AM/PM" "")))))

;; A formula, or the whole value; a day as it shows, or as 2026-03-04 where the format leaves something of it out.
(define (text-to-edit s r c)
  (define found (cell-at s r c))
  (define v (and found (not (cell-formula found)) (cell-value found)))
  (define format (look-format (look-of s found)))
  (cond
    [(and (real? v) (date-format? format))
     (define shown (cell-text s r c))
     (define-values (again _formula _code) (typed-value shown format #:date1904? (sheet-date1904? s)))
     (cond [(and (real? again) (= again v)) shown]
           [else
            (define whole (cell-content s r c))
            (if (< 0 v 1) (last (string-split whole)) (string-replace whole " 00:00:00" ""))])]
    [else (cell-content s r c)]))

;; Names of functions and places in capitals, and the newer functions with what Excel writes before them.
(define newer '("XLOOKUP" "XMATCH" "IFS" "SWITCH" "TEXTJOIN" "CONCAT" "MAXIFS" "MINIFS" "IFNA" "XOR" "DAYS" "FILTER" "SORT" "SORTBY" "UNIQUE" "SEQUENCE" "LET" "LAMBDA"
                "STDEV.S" "STDEV.P" "VAR.S" "VAR.P" "RANK.EQ" "RANK.AVG" "MODE.SNGL" "PERCENTILE.INC" "PERCENTILE.EXC" "QUARTILE.INC" "QUARTILE.EXC" "CEILING.MATH" "FLOOR.MATH"))
(define (as-in-files s)
  (pieces->formula
   (for/list ([p (in-list (formula-pieces s))])
     (cond [(reference? p) p]
           [(eq? (piece-kind p) 'function) (define name (string-upcase (piece-text p))) (piece 'function (if (member name newer) (string-append "_xlfn." name) name))]
           [(and (eq? (piece-kind p) 'name) (member (string-upcase (piece-text p)) '("TRUE" "FALSE"))) (piece 'name (string-upcase (piece-text p)))]
           [else p]))))
