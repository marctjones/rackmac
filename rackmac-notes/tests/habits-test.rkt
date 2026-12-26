#lang racket/base
;; What the activity log says of habits (rackmac #769).
(require rackunit "../habits.rkt")
(define log (log-entries "# Activity\n\n- 2027-01-04 08:00 DONE [[Home]] Run ^run\n- 2027-01-05 08:00 DONE [[Home]] Run fast ^run\n- 2027-01-05 09:00 CANCELLED [[Home]] Run ^run\n- 2027-01-05 20:00 DONE [[Home]] Run ^run\n- 2027-01-06 08:00 DONE [[Other]] Run\nnot a line\n- 2027-02-31 08:00 DONE [[Home]] Run\n"))
(test-case "the days of one task of one note, also after it was renamed"
  (check-equal? (days-done log "Home" #:title "Run" #:id "run" #:words '("DONE")) '("2027-01-04" "2027-01-05"))
  (check-equal? (days-done log "Other" #:title "Run" #:id #f #:words '("DONE")) '("2027-01-06"))
  (check-equal? (days-done log "Home" #:title "Swim" #:id #f #:words '("DONE")) '()))
(test-case "a streak goes on until a time is missed"
  (define days '("2027-01-01" "2027-01-04" "2027-01-05" "2027-01-06"))
  (check-equal? (streak days "day" "2027-01-06") 3)
  (check-equal? (streak days "day" "2027-01-07") 3 "today can still be done")
  (check-equal? (streak days "day" "2027-01-08") 0)
  (check-equal? (streak '("2027-01-07" "2027-01-08" "2027-01-11") "weekday" "2027-01-12") 3 "a weekend is no gap")
  (check-equal? (streak '("2026-12-21" "2027-01-04" "2027-01-12" "2027-01-18") "monday" "2027-01-20") 3 "a day late is in time")
  (check-equal? (streak '() "day" "2027-01-06") 0))
