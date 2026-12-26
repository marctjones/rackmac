#lang racket/base
;; What in a note has a day: reminders, and what goes into a calendar file (rackmac #771).
(require rackunit racket/list "../calendar.rkt" "../dated.rkt")
(define note "# Week\n- [ ] Call Bob due 2027-01-08 at 14:00\n- [x] Old due 2027-01-08 at 14:00 done 2027-01-07\n- Stand-up every weekday on 2027-01-04 at 09:30\n- Offsite on 2027-01-20 at 10:00-15:30\n- [ ] Report due 2027-01-31 every month\n- [ ] Pack\n- [ ] File on 2027-01-12 at 08:00 due 2027-01-15\n")
(define all (dated-in note))
(define (at day h m) (+ (* 1440 (day->number day)) (* 60 h) m))
(define (told from to #:lead [lead 10]) (map (lambda (p) (list (dated-title (car p)) (cdr p))) (reminders all #:lead lead #:from from #:to to)))
(test-case "what has a day"
  (check-equal? (map (lambda (d) (list (dated-title d) (dated-what d) (dated-task? d) (dated-day d) (dated-time d) (dated-end-time d))) all)
                '(("Call Bob" due #t "2027-01-08" 840 #f) ("Stand-up" on #f "2027-01-04" 570 #f) ("Offsite" on #f "2027-01-20" 600 930) ("Report" due #t "2027-01-31" #f #f)
                  ("File" on #t "2027-01-12" 480 #f) ("File" due #t "2027-01-15" #f #f))))
(test-case "reminders come once, before the time"
  (check-equal? (told (at "2027-01-08" 13 49) (at "2027-01-08" 13 50)) '(("Call Bob" "2027-01-08")))
  (check-equal? (told (at "2027-01-08" 13 50) (at "2027-01-08" 13 51)) '())
  (check-equal? (told (at "2027-01-08" 13 48) (at "2027-01-08" 13 49)) '())
  (check-equal? (told (at "2027-01-08" 0 0) (at "2027-01-08" 23 59)) '(("Call Bob" "2027-01-08") ("Stand-up" "2027-01-08"))))
(test-case "an event that repeats comes back by itself, and not on a day it has not"
  (check-equal? (told (at "2027-01-11" 9 19) (at "2027-01-11" 9 20)) '(("Stand-up" "2027-01-11")))
  (check-equal? (told (at "2027-01-09" 0 0) (at "2027-01-09" 23 0)) '())
  (check-equal? (told (at "2027-01-10" 23 0) (at "2027-01-10" 23 59) #:lead 600) '(("Stand-up" "2027-01-11"))))
(test-case "a line's own lead comes before the setting's, also over days"
  (define own (dated-in "- [ ] Plane due 2027-01-08 at 06:00 warn 30h\n- Gym every monday on 2027-01-04 at 08:00 warn 50h\n- [ ] Tax due 2027-01-08 at 06:00 warn 1w\n"))
  (define (told from to) (map (lambda (p) (list (dated-title (car p)) (cdr p))) (reminders own #:lead 10 #:from from #:to to)))
  (check-equal? (map dated-lead own) '(1800 3000 #f))
  (check-equal? (told (at "2027-01-06" 23 59) (at "2027-01-07" 0 0)) '(("Plane" "2027-01-08")))
  (check-equal? (told (at "2027-01-09" 5 59) (at "2027-01-09" 6 0)) '(("Gym" "2027-01-11")))
  (check-equal? (told (at "2027-01-08" 5 49) (at "2027-01-08" 5 50)) '(("Tax" "2027-01-08"))))
(define (events from to) (calendar-events (calendar-text (map (lambda (d) (calendar-entry d #:note "Week")) all) #:stamp 0) #:from from #:to to #:local (lambda (_) (values 0 0))))
(test-case "the calendar file has the same days as the notes"
  (check-equal? (map (lambda (e) (list (event-title e) (event-day e))) (events "2027-01-08" "2027-01-12"))
                '(("Stand-up" "2027-01-08") ("Due: Call Bob" "2027-01-08") ("Stand-up" "2027-01-11") ("File" "2027-01-12") ("Stand-up" "2027-01-12")))
  (check-equal? (filter (lambda (d) (not (regexp-match? #rx"Stand" d))) (map (lambda (e) (string-append (event-title e) " " (event-day e))) (events "2027-01-31" "2027-04-30")))
                '("Due: Report 2027-01-31" "Due: Report 2027-02-28" "Due: Report 2027-03-31" "Due: Report 2027-04-30")))
(test-case "an entry has the same name each time, and no two have one"
  (define ids (map (lambda (d) (dated-entry-uid (calendar-entry d #:note "Week"))) all))
  (check-equal? ids (map (lambda (d) (dated-entry-uid (calendar-entry d #:note "Week"))) (dated-in note)))
  (check-false (check-duplicates ids)))
