#lang racket/base
;; Calendar files (rackmac #771). The reader here is in a zone two hours before UTC, all year.
(require rackunit racket/list racket/string "../calendar.rkt")
(define (local seconds) (let ([m (+ 120 (quotient seconds 60))]) (values (floor (/ m 1440)) (modulo m 1440))))
(define (cal . lines) (string-append "BEGIN:VCALENDAR\r\nVERSION:2.0\r\n" (string-join lines "\r\n") "\r\nEND:VCALENDAR\r\n"))
(define (ev . lines) (string-join (append '("BEGIN:VEVENT") lines '("END:VEVENT")) "\r\n"))
(define (days text from to) (map event-day (calendar-events text #:from from #:to to #:local local)))
(define (all text from to) (calendar-events text #:from from #:to to #:local local))

(test-case "days as numbers"
  (check-equal? (day->number "1970-01-01") 0)
  (for ([d '("2027-01-08" "2024-02-29" "1601-01-01" "2000-12-31")]) (check-equal? (number->day (day->number d)) d)))
(test-case "a time of the reader's own, one of UTC, whole days, and what is folded and escaped"
  (define text (cal (ev "UID:1" "DTSTART:20270108T140000" "DTEND:20270108T153000" "SUMMARY:Call\\, with " " Bob" "LOCATION:Room 2") (ev "UID:2" "DTSTART:20270108T230000Z" "DURATION:PT1H" "SUMMARY:Late")
                    (ev "UID:3" "DTSTART;VALUE=DATE:20270107" "DTEND;VALUE=DATE:20270109" "SUMMARY:Fair" "BEGIN:VALARM" "TRIGGER:-PT15M" "SUMMARY:no" "END:VALARM") (ev "UID:4" "DTSTART:20270108T140000" "STATUS:CANCELLED" "SUMMARY:Off")))
  (check-equal? (all text "2027-01-08" "2027-01-09")
                (list (event "Fair" "2027-01-07" #f "2027-01-08" #f "") (event "Call, with Bob" "2027-01-08" 840 "2027-01-08" 930 "Room 2") (event "Late" "2027-01-09" 60 "2027-01-09" 120 ""))))
(test-case "a zone that the file describes, as Outlook does, in winter and in summer"
  (define zone "BEGIN:VTIMEZONE\r\nTZID:Pacific Standard Time\r\nBEGIN:STANDARD\r\nDTSTART:16010101T020000\r\nTZOFFSETFROM:-0700\r\nTZOFFSETTO:-0800\r\nRRULE:FREQ=YEARLY;INTERVAL=1;BYDAY=1SU;BYMONTH=11\r\nEND:STANDARD\r\nBEGIN:DAYLIGHT\r\nDTSTART:16010101T020000\r\nTZOFFSETFROM:-0800\r\nTZOFFSETTO:-0700\r\nRRULE:FREQ=YEARLY;INTERVAL=1;BYDAY=2SU;BYMONTH=3\r\nEND:DAYLIGHT\r\nEND:VTIMEZONE")
  (define text (cal zone (ev "UID:1" "DTSTART;TZID=\"Pacific Standard Time\":20270108T090000" "DTEND;TZID=Pacific Standard Time:20270108T100000" "RRULE:FREQ=MONTHLY" "SUMMARY:Call")))
  (check-equal? (map event-time (all text "2027-01-01" "2027-07-30")) (map (lambda (h) (* 60 h)) '(19 19 19 18 18 18 18))))
(test-case "rules"
  (define (rule start r) (cal (ev "UID:1" (string-append "DTSTART:" start) (string-append "RRULE:" r) "SUMMARY:x")))
  (for ([e (in-list '(("20270104T090000" "FREQ=DAILY;COUNT=3" "2027-01-04" "2027-01-05" "2027-01-06")
                      ("20270104T090000" "FREQ=WEEKLY;BYDAY=MO,WE;UNTIL=20270113T070000Z" "2027-01-04" "2027-01-06" "2027-01-11" "2027-01-13")
                      ("20270104T090000" "FREQ=WEEKLY;INTERVAL=2" "2027-01-04" "2027-01-18" "2027-02-01" "2027-02-15" "2027-03-01" "2027-03-15" "2027-03-29")
                      ("20270131T090000" "FREQ=MONTHLY" "2027-01-31" "2027-03-31")
                      ("20270131T090000" "FREQ=MONTHLY;BYMONTHDAY=-1" "2027-01-31" "2027-02-28" "2027-03-31")
                      ("20270112T090000" "FREQ=MONTHLY;BYDAY=2TU" "2027-01-12" "2027-02-09" "2027-03-09")
                      ("20270129T090000" "FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1" "2027-01-29" "2027-02-26" "2027-03-31")
                      ("20200229T090000" "FREQ=YEARLY;BYMONTH=2;BYMONTHDAY=28" "2027-02-28")
                      ("20270104T090000" "FREQ=SOMETIMES" "2027-01-04")))])
    (check-equal? (days (rule (first e) (second e)) "2027-01-01" "2027-03-31") (cddr e) (second e))))
(test-case "one of a row that was deleted, and one that was moved"
  (define text (cal (ev "UID:1" "DTSTART:20270104T090000" "RRULE:FREQ=DAILY;COUNT=4" "EXDATE:20270105T090000" "SUMMARY:x") (ev "UID:1" "RECURRENCE-ID:20270106T090000" "DTSTART:20270106T110000" "SUMMARY:moved")))
  (check-equal? (map (lambda (e) (list (event-title e) (event-day e) (event-time e))) (all text "2027-01-01" "2027-01-31")) '(("x" "2027-01-04" 540) ("moved" "2027-01-06" 660) ("x" "2027-01-07" 540))))
(test-case "what is no calendar gives nothing, and what is broken spoils nothing else"
  (check-equal? (days "words" "2027-01-01" "2027-01-31") '())
  (check-equal? (days (cal (ev "DTSTART:20271399T990000" "SUMMARY:x") (ev "SUMMARY:y") (ev "DTSTART:20270108" "SUMMARY:z")) "2027-01-01" "2027-01-31") '("2027-01-08"))
  (check-equal? (days (cal (ev "DTSTART:00010101T000000" "RRULE:FREQ=DAILY" "SUMMARY:x")) "2027-01-01" "2027-01-02") '()))
(test-case "written, and read again"
  (define text (calendar-text (list (dated-entry "a@rackmac" "Call; Bob, soon" "2027-01-08" 840 930 "FREQ=WEEKLY;COUNT=2" "Lease") (dated-entry "b@rackmac" (make-string 100 #\é) "2027-01-09" #f #f #f "") (dated-entry "c@rackmac" "Night" "2027-01-10" 1380 60 #f "")) #:stamp 1798293600))
  (check-true (andmap (lambda (l) (<= (bytes-length (string->bytes/utf-8 l)) 75)) (string-split text "\r\n")))
  (check-equal? (all text "2027-01-01" "2027-01-31")
                (list (event "Call; Bob, soon" "2027-01-08" 840 "2027-01-08" 930 "") (event (make-string 100 #\é) "2027-01-09" #f "2027-01-09" #f "") (event "Night" "2027-01-10" 1380 "2027-01-11" 60 "") (event "Call; Bob, soon" "2027-01-15" 840 "2027-01-15" 930 ""))))
