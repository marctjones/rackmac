#lang racket/base
;; Counting days (rackmac #1020): how many there are from one day to another, and which day is so many days, working days, weeks, months or years from one. Pure.
;; The first day is not counted and the last one is, as is usual for terms. Working days are Monday to Friday without the holidays, which the caller has.
(require racket/contract/base racket/list racket/string (only-in "../rackmac-markdown/outline.rkt" date/c parse-date) "calendar.rkt")
(provide
 (contract-out
  ;; count of unit after a day, or before it
  [struct distance ([count exact-nonnegative-integer?] [unit (or/c 'day 'working-day 'week 'month 'year)] [before? boolean?])]
  [distance-from-words (-> string? (or/c #f distance?))]           ; "30 days", "in 2 weeks", "10 working days before"
  ;; holidays: day -> its name
  [working-day? (-> date/c (hash/c date/c string?) boolean?)]
  [day-at (-> date/c distance? (hash/c date/c string?) (or/c #f date/c))]           ; #f when that is too far away
  ;; The days from the one to the other, and the working days among them. `to` can be the earlier one. `from` itself is not counted, and `to` is.
  [days-between (-> date/c date/c exact-nonnegative-integer?)]
  [working-days-between (-> date/c date/c (hash/c date/c string?) exact-nonnegative-integer?)]
  ;; The holidays among them that would have been working days, in order: (cons day name).
  [holidays-between (-> date/c date/c (hash/c date/c string?) (listof (cons/c date/c string?)))]))

(struct distance (count unit before?) #:transparent)

(define most (hasheq 'day 40000 'working-day 25000 'week 5000 'month 1200 'year 100))
(define (distance-from-words words)
  (define m (regexp-match #px"^(?:in )?(\\d{1,6}|an?|one) (working |business |work ?|week)?(days?|weeks?|months?|years?)(?: (after|later|from then|before|earlier))?$"
                          (string-foldcase (string-normalize-spaces words))))
  (define its (and m (string->symbol (string-trim (fourth m) "s" #:left? #f))))
  (define unit (and m (if (third m) (and (eq? its 'day) 'working-day) its)))
  (define count (and unit (or (string->number (second m)) 1)))
  (and count (distance count unit (and (member (fifth m) '("before" "earlier")) #t))))

(define (weekday n) (modulo (+ n 3) 7))              ; 0 is Monday
(define (weekend? n) (>= (weekday n) 5))
(define (free? n holidays) (or (weekend? n) (hash-has-key? holidays (number->day n))))
(define (working-day? day holidays) (not (free? (day->number day) holidays)))

(define (day-at from d holidays)
  (define-values (count unit way) (values (distance-count d) (distance-unit d) (if (distance-before? d) -1 1)))
  (define start (day->number from))
  (define (days n) (as-day (+ start (* way n))))
  (cond
    [(> count (hash-ref most unit)) #f]
    [else
     (case unit
       [(day) (days count)]
       [(week) (days (* 7 count))]
       [(month) (months-on from (* way count))]
       [(year) (months-on from (* way 12 count))]
       [else
        (let step ([n start] [left count])
          (cond [(zero? left) (as-day n)]
                [(not (as-day (+ n way))) #f]
                [else (step (+ n way) (if (free? (+ n way) holidays) left (sub1 left)))]))])]))
(define-values (first-day last-day) (values (day->number "0001-01-01") (day->number "9999-12-31")))
(define (as-day n) (and (<= first-day n last-day) (number->day n)))
;; The same day of the month, or its last one when it has none such.
(define (months-on day n)
  (define-values (y m d) (apply values (parse-date day)))
  (define-values (year month) (let ([all (+ (* 12 y) (sub1 m) n)]) (values (quotient all 12) (add1 (remainder all 12)))))
  (define (first-of y m) (day->number (format "~a-~a-1" y m)))
  (and (<= 1 year 9999)
       (as-day (min (+ (first-of year month) (sub1 d)) (sub1 (if (= month 12) (first-of (add1 year) 1) (first-of year (add1 month))))))))

(define (days-between from to) (abs (- (day->number to) (day->number from))))
;; The day that is counted from is left out and the other one is not, whichever is earlier: the days after the first and up to the second of these.
(define (counted from to)
  (define-values (a b) (values (day->number from) (day->number to)))
  (if (<= a b) (values a b) (values (sub1 b) (sub1 a))))
(define (working-days-between from to holidays)
  (define-values (a b) (counted from to))
  (define-values (weeks more) (quotient/remainder (- b a) 7))
  (- (+ (* 5 weeks) (for/sum ([n (in-range (add1 (- b more)) (add1 b))]) (if (weekend? n) 0 1)))
     (length (holidays-between from to holidays))))
(define (holidays-between from to holidays)
  (define-values (a b) (counted from to))
  (sort (for*/list ([(day name) (in-hash holidays)] [n (in-value (day->number day))] #:when (and (< a n) (<= n b) (not (weekend? n)))) (cons day name))
        string<? #:key car))
