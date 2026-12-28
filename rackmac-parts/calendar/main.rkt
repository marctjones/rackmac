#lang rackmac/part
;; The panel Calendar (rackmac #1020): one month, with a dot under each day on which something is due or happens. The window knows the days, and shows the one that is chosen in
;; the panel Today; here is only how it looks and which keys it has. The arrows go by day and week, Page Up and Page Down by month, and Return or a click chooses.
(require rackmac/days rackmac/elements rackmac/shell racket/list racket/string)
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

(define (month-view request)
  (define-values (month marks today chosen) (values (calendar-request-month request) (calendar-request-marks request) (calendar-request-today request) (calendar-request-chosen request)))
  (define (turn-to! shown) (when (<= 1 (car shown) 9998) ((calendar-request-turn! request) (car shown) (cdr shown))))
  (define (turn-by! n) (turn-to! (month-after (signal-peek month) n)))
  (define choose! (calendar-request-choose! request))
  ;; the day that the keys are on
  (define at (signal (or (signal-peek chosen) (signal-peek today))))
  (define (day-button day)
    (define n (signal-map (lambda (marks) (hash-ref marks day 0)) marks))
    (column #:gap 0 #:align 'center
            (button (number->string (third (map string->number (string-split day "-")))) #:key day #:style 'icon-button #:min-width 0 #:padding-x 6 #:toggle? #t
                    #:name (signal-map (lambda (n today) (string-append ((calendar-request-in-words request) day) (if (string=? day today) ", today" "") (if (zero? n) "" (format ", ~a due" n)))) n today)
                    #:checked? (signal-map (lambda (chosen) (equal? chosen day)) chosen)
                    #:on-change (lambda (_) (signal-set! at day) (choose! day)))
            (text (signal-map (lambda (n today) (string-append (if (string=? day today) "\u25CB" "") (if (zero? n) "" "\u2022"))) n today) #:font 'caption #:foreground 'accent)))
  (define (days-of shown)
    (define first-weekday (first-day-of-week))
    (define all (days-in shown))
    (define blanks (modulo (- (weekday-of (first all)) first-weekday) 7))
    (define (cell i el) (column #:grid-row (quotient i 7) #:grid-column (remainder i 7) #:align 'center el))
    (grid #:columns (for/list ([_ (in-range 7)]) (fr 1)) #:rows (for/list ([_ (in-range 7)]) auto) #:roving 'horizontal #:role 'group #:name "Days"
          (for/list ([i (in-range 7)]) (cell i (text (list-ref weekdays (modulo (+ first-weekday i) 7)) #:font 'caption #:foreground 'text-2)))
          (for/list ([day (in-list all)] [i (in-naturals (+ 7 blanks))]) (cell i (day-button day)))))
  (define days (signal-view month days-of))
  (define (go! day)
    (signal-set! at day)
    (turn-to! (year-and-month day))
    (element-after-layout! days (lambda ()
                                  (define to (findf (lambda (e) (equal? (element-key e) day)) (element-descendants days)))
                                  (when to (focus! to)))))
  (define ((by n)) (go! (day-after (signal-peek at) n)))
  (define ((by-month n)) (let ([to (days-in (month-after (year-and-month (signal-peek at)) n))]) (go! (list-ref to (min (sub1 (length to)) (sub1 (third (map string->number (string-split (signal-peek at) "-")))))))))
  (column #:grow 1 #:padding 10 #:gap 8 #:align 'stretch
          (row #:gap 6 #:align 'center
               (icon-button 'chevron-left #:name "Previous month" #:action (lambda () (turn-by! -1)))
               (text (signal-map title month) #:style-class 'heading #:live 'polite #:grow 1 #:align 'center)
               (icon-button 'chevron-right #:name "Next month" #:action (lambda () (turn-by! 1))))
          (column #:align 'stretch
                  #:keys (hash 'left (by -1) 'right (by 1) 'up (by -7) 'down (by 7) 'page-up (by-month -1) 'page-down (by-month 1) 'enter (lambda () (choose! (signal-peek at))))
                  days)
          (row (button "Today" #:action (lambda () (define now (signal-peek today)) (go! now) (unless (equal? now (signal-peek chosen)) (choose! now)))))))
