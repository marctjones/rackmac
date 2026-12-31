#lang rackmac/part
;; The panel Calendar (rackmac #1020): one month, with a dot under each day on which something is due or happens. The window knows the days, and shows the one that is chosen in
;; the panel Today; here is only how it looks and which keys it has. The arrows go by day and week, Page Up and Page Down by month, and Return or a click chooses.
;; TRIAL: with state, derived, part and each of Rally's language (rackmac/live).
(require rackmac/days rackmac/elements rackmac/live rackmac/shell racket/list racket/string)
(provide start)

(define (start _grants) (provide-service! 'calendar (lambda (request) (element-view "Calendar" (lambda () (month-view request))))))

(define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
(define (day-of y m d) (format "~a-~a-~a" y (two m) (two d)))
(define (year-and-month day) (let ([its (map string->number (string-split day "-"))]) (cons (first its) (second its))))
;; so many months on
(define (month-after shown n) (let ([all (+ (* 12 (car shown)) (sub1 (cdr shown)) n)]) (cons (quotient all 12) (add1 (remainder all 12)))))
(define (days-in shown)
  (define first-one (day-of (car shown) (cdr shown) 1))
  (for/list ([i (in-range 31)] #:when (equal? (year-and-month (day-after first-one i)) shown)) (day-after first-one i)))

(define weekdays '("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))
(define months '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
(define (title shown) (format "~a ~a" (list-ref months (sub1 (cdr shown))) (car shown)))

(define (number-of day) (string->number (third (string-split day "-"))))

(part (day-button day marks today chosen in-words choose!)
  (derive due (hash-ref marks day 0))
  (derive today? (string=? day today))
  (column #:gap 0 #:align 'center
          (button (number->string (number-of day)) #:key (snapshot day) #:style 'icon-button #:min-width 0 #:padding-x 6 #:toggle? #t
                  #:name (string-append (in-words day) (if today? ", today" "") (if (zero? due) "" (format ", ~a due" due)))
                  #:checked? (equal? chosen day)
                  #:on-change (lambda (_) (choose! day)))
          (text (string-append (if today? "\u25CB" "") (if (zero? due) "" "\u2022")) #:font 'caption #:foreground 'accent)))

(define (month-view request)
  (state month #:from (calendar-request-month request))
  (state marks #:from (calendar-request-marks request))
  (state today #:from (calendar-request-today request))
  (state chosen #:from (calendar-request-chosen request))
  (state at (or chosen today))      ; the day that the keys are on
  (define (turn-to! shown) (when (<= 1 (car shown) 9998) ((calendar-request-turn! request) (car shown) (cdr shown))))
  (define (turn-by! n) (turn-to! (month-after month n)))
  (define choose! (calendar-request-choose! request))
  (define first-weekday (first-day-of-week))
  (define (cell i el) (column #:grid-row (quotient i 7) #:grid-column (remainder i 7) #:align 'center el))
  (define (days-of month)
    (define all (days-in month))
    (define blanks (modulo (- (weekday-of (first all)) first-weekday) 7))
    (grid #:columns (for/list ([_ (in-range 7)]) (fr 1)) #:rows (for/list ([_ (in-range 7)]) auto) #:roving 'horizontal #:role 'group #:name "Days"
          (for/list ([i (in-range 7)]) (cell i (text (list-ref weekdays (modulo (+ first-weekday i) 7)) #:font 'caption #:foreground 'text-2)))
          (for/list ([day (in-list all)] [i (in-naturals (+ 7 blanks))])
            (cell i (day-button day marks today chosen (calendar-request-in-words request) (lambda (day) (set! at day) (choose! day)))))))
  (define (go! day)
    (set! at day)
    (turn-to! (year-and-month day))
    (element-after-layout! days (lambda ()
                                  (define to (findf (lambda (e) (equal? (element-key e) day)) (element-descendants days)))
                                  (when to (focus! to)))))
  (define ((by n)) (go! (day-after at n)))
  (define ((by-month n)) (let ([to (days-in (month-after (year-and-month at) n))]) (go! (list-ref to (min (sub1 (length to)) (sub1 (number-of at)))))))
  (define days (column #:align 'stretch
                       #:keys (hash 'left (by -1) 'right (by 1) 'up (by -7) 'down (by 7) 'page-up (by-month -1) 'page-down (by-month 1) 'enter (lambda () (choose! at)))
                       (days-of month)))
  (column #:grow 1 #:padding 10 #:gap 8 #:align 'stretch
          (row #:gap 6 #:align 'center
               (icon-button 'chevron-left #:name "Previous month" #:action (lambda () (turn-by! -1)))
               (text (title month) #:style-class 'heading #:live 'polite #:grow 1 #:align 'center)
               (icon-button 'chevron-right #:name "Next month" #:action (lambda () (turn-by! 1))))
          days
          (row (button "Today" #:action (lambda () (define was chosen) (go! today) (unless (equal? today was) (choose! today)))))))
