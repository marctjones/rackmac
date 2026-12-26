#lang racket/base
;; Values that stand in an attribute: dates, times and formulas.
(require racket/contract/base racket/string "../rackmac-sheets/number-format.rkt")
(provide
 (contract-out
  [date-number (-> string? (or/c #f real?))]            ; "2026-01-15" or "2026-01-15T10:30:00", as the number that a sheet has for it
  [time-number (-> string? (or/c #f real?))]            ; "PT14H30M00S", in days
  [plain-formula (-> string? string?)]                  ; "of:=SUM([.B2:.B4];1)" -> "SUM(B2:B4,1)", as Excel writes it
  [range-name (-> string? (or/c #f string?))]))         ; "Budget.B2:Budget.B9" -> "Budget!B2:B9"

(define (date-number s)
  (define m (regexp-match #px"^([0-9]{4})-([0-9]{2})-([0-9]{2})(?:T([0-9]{2}):([0-9]{2})(?::([0-9]{2}(?:[.][0-9]{1,9})?))?)?Z?$" s))
  (define (n i) (string->number (or (list-ref m i) "0") 10))
  (and m (>= (n 1) 1900) (<= 1 (n 2) 12) (<= 1 (n 3) 31)
       (let ([day (date->day (n 1) (n 2) (n 3) #f)] [time (/ (+ (* 3600 (n 4)) (* 60 (n 5)) (n 6)) 86400)])
         (if (zero? time) day (exact->inexact (+ day time))))))
(define (time-number s)
  (define m (regexp-match #px"^(-)?P(?:([0-9]{1,7})D)?(?:T(?:([0-9]{1,9})H)?(?:([0-9]{1,9})M)?(?:([0-9]{1,9}(?:[.,][0-9]{1,12})?)S)?)?$" s))
  (define (n i) (string->number (string-replace (or (list-ref m i) "0") "," ".") 10 'read 'decimal-as-exact))
  (and m (let ([v (exact->inexact (+ (n 2) (/ (+ (* 3600 (n 3)) (* 60 (n 4)) (n 5)) 86400)))]) (if (cadr m) (- v) v))))

;; Texts in quotes stay as they are. A place is in brackets, with a dot before it and the name of its sheet before that.
(define (plain-formula s)
  (define body (regexp-replace #px"^(?:[a-zA-Z]+:)?=" s ""))
  (string-append*
   (for/list ([piece (in-list (regexp-match* #px"\"(?:[^\"]|\"\")*\"|\\[(?:'(?:[^']|'')*'|[^]'])*\\]|[^\"\\[]+|." body))])
     (case (string-ref piece 0)
       [(#\") piece]
       [(#\[) (or (range-name (substring piece 1 (max 1 (sub1 (string-length piece))))) piece)]
       [else (string-replace piece ";" ",")]))))

(define (range-name s)
  (define one "((?:[$]?'(?:[^']|'')*'|[^.:']*))[.]([$]?[A-Z]{1,3}[$]?[0-9]{1,7}|[$]?[A-Z]{1,3}|[$]?[0-9]{1,7})")
  (define m (regexp-match (pregexp (string-append "^" one "(?::" one ")?$")) s))
  (and m
       (let ([sheet (string-trim (cadr m) "$" #:right? #f)])
         (string-append (if (string=? sheet "") "" (string-append sheet "!")) (caddr m) (if (list-ref m 4) (string-append ":" (list-ref m 4)) "")))))
