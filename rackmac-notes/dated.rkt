#lang racket/base
;; What in a note has a day (docs/OUTLINE-FORMAT.md, section 5), for reminders and for calendar files (rackmac #771).
(require racket/contract/base racket/list racket/string "../rackmac-markdown/outline.rkt" "calendar.rkt")
(provide
 (contract-out
  ;; task?: whether it is one that is left to do; else it is an event, and comes back by itself when it repeats. what: 'on for the day that something happens,
  ;; 'due for a deadline. time, end-time: minutes after midnight, or #f.
  ;; lead: how many minutes before its time the line itself asks to be reminded, or #f. place: where its line starts.
  [struct dated ([title string?] [what (or/c 'on 'due)] [task? boolean?] [day date/c] [time (or/c #f exact-nonnegative-integer?)] [end-time (or/c #f exact-nonnegative-integer?)]
                 [repeats (or/c #f repeat?)] [id (or/c #f string?)] [lead (or/c #f exact-nonnegative-integer?)] [place exact-nonnegative-integer?])]
  [dated-in (-> string? (listof dated?))]             ; of a note's text; not what is done or cancelled
  ;; Those whose time comes, less their own lead or else this one, in minutes, after `from` and not after `to`, each with the day it is on. Moments are minutes since 1970 where the reader is.
  [reminders (-> (listof dated?) #:lead exact-nonnegative-integer? #:from exact-integer? #:to exact-integer? (listof (cons/c dated? date/c)))]
  [calendar-entry (-> dated? #:note string? dated-entry?)]))

(struct dated (title what task? day time end-time repeats id lead place))

(define may-have #px"(?:due|on) \\d{4}-\\d{2}-\\d{2}")
(define (dated-in text)
  (if (regexp-match? may-have text)
      (append*
       (for/list ([i (in-list (outline-items text))])
         (define l (outline-item-item i))
         (define kind (item-line-kind l (outline-item-workflow i)))
         (define (value name) (item-line-field-value l name))
         (define-values (on due) (values (value 'on) (value 'due)))
         (define-values (time end-time) (times-of (value 'at)))
         (define warn (value 'warn))
         (define lead (and warn (zero? (duration-days warn)) (duration-minutes warn)))
         (define (make what day time end-time) (dated (item-line-title-text l) what (and kind #t) day time end-time (value 'every) (value 'id) lead (outline-item-pos i)))
         (if (memq kind '(done cancelled)) '()
             ;; the time is of the day that it happens; without one, of the deadline
             (append (if on (list (make 'on on time end-time)) '()) (if due (list (if on (make 'due due #f #f) (make 'due due time end-time))) '())))))
      '()))
(define (times-of at)
  (define m (and at (regexp-match* #px"(\\d{1,2}):(\\d{2})" (format "~a" at) #:match-select cdr)))
  (define (minutes p) (+ (* 60 (string->number (first p))) (string->number (second p))))
  (cond [(or (not m) (null? m)) (values #f #f)] [(null? (rest m)) (values (minutes (first m)) #f)] [else (values (minutes (first m)) (minutes (second m)))]))

(define (reminders all #:lead lead #:from from #:to to)
  (for*/list ([d (in-list all)] #:when (dated-time d)
              [its (in-value (or (dated-lead d) lead))]
              [day (in-list (days-of d (day-of (- from 1440)) (day-of (+ to its))))]
              #:when (< from (- (+ (* 1440 (day->number day)) (dated-time d)) its) (add1 to)))
    (cons d day)))
(define (day-of minutes) (number->day (floor (/ minutes 1440))))
;; Its days until `last`; of an event that repeats, those after `first` too.
(define (days-of d first last)
  (define again? (and (dated-repeats d) (not (dated-task? d))))
  (define start (if (and again? (string<=? (dated-day d) first)) (next-from d first) (dated-day d)))
  (let loop ([day start])
    (cond [(or (not day) (string<? last day)) '()] [again? (cons day (loop (next-from d day)))] [else (list day)])))
(define (next-from d day) (next-repeat-date (dated-repeats d) (dated-day d) day))

;; ---- for a calendar ---------------------------------------------------------------------------------

(define (calendar-entry d #:note note)
  (define r (dated-repeats d))
  (define-values (day rule) (if r (rule-of r (dated-day d)) (values (dated-day d) #f)))
  (dated-entry (format "~a@rackmac" (hashed (string-append note "\n" (symbol->string (dated-what d)) "\n" (or (dated-id d) (dated-title d)) (if r "" (string-append "\n" (dated-day d))))))
         (if (eq? 'due (dated-what d)) (string-append "Due: " (dated-title d)) (dated-title d)) day (dated-time d) (dated-end-time d) rule note))
(define (hashed s) (apply string-append (for/list ([b (in-bytes (sha1-bytes (string->bytes/utf-8 s)))]) (string-append (if (< b 16) "0" "") (number->string b 16)))))

;; The first day that the rule has, and the rule. What counts from the day it was done has none, since nobody knows that day.
(define (rule-of r day)
  (define-values (y m d) (apply values (map string->number (string-split day "-"))))
  (define wd (date-weekday day))                       ; 0 is Sunday
  (define codes '("SU" "MO" "TU" "WE" "TH" "FR" "SA"))
  (define names '(sunday monday tuesday wednesday thursday friday saturday))
  (define n (repeat-n r))
  (define (every freq [n n]) (string-append "FREQ=" freq (if (= n 1) "" (format ";INTERVAL=~a" n))))
  ;; the last day of a month where that has fewer
  (define (month-end) (if (> d 28) (format ";BYMONTHDAY=~a;BYSETPOS=-1" (string-join (map number->string (range 28 (add1 d))) ",")) ""))
  (define until (if (repeat-until r) (format ";UNTIL=~a" (string-replace (repeat-until r) "-" "")) ""))
  (define named (index-of names (repeat-unit r)))
  (define-values (start rule)
    (case (repeat-unit r)
      [(day) (values day (every "DAILY"))]
      [(week) (values day (every "WEEKLY"))]
      [(month) (values day (string-append (every "MONTHLY") (month-end)))]
      [(quarter) (values day (string-append (every "MONTHLY" (* 3 n)) (month-end)))]
      [(year) (values day (string-append (every "YEARLY") (if (> d 28) (format ";BYMONTH=~a~a" m (month-end)) "")))]
      [(weekday) (values (case wd [(6) (date-add-days day 2)] [(0) (date-add-days day 1)] [else day]) "FREQ=WEEKLY;BYDAY=MO,TU,WE,TH,FR")]
      [else (values (if named (date-add-days day (modulo (- named wd) 7)) day) (if named (string-append "FREQ=WEEKLY;BYDAY=" (list-ref codes named)) #f))]))
  (if (or (repeat-from-done? r) (not rule)) (values day #f) (values start (string-append rule until))))
