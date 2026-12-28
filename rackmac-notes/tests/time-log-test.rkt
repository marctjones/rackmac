#lang racket/base
;; The time log: its lines, what starting, stopping and forgetting change, and what a view finds in it.
(require rackunit racket/list racket/string (only-in "../../rally/rally/text.rkt" apply-edits edit) "../conflicts.rkt" "../records.rkt" "../time-log.rkt" "../view-form.rkt" "../view-query.rkt")
(define (does text edits) (if (list? edits) (apply-edits text (map (lambda (e) (apply edit e)) edits)) edits))
(define (started text day time note what [id #f]) (does text (start-edits text day time #:note note #:what what #:id id)))
(define (stopped text day time) (does text (stop-edits text day time)))
(define day "2027-01-08")

(test-case "started, another one started, stopped"
  (define one (started log-start day "09:15" "Lease" "Read  the draft" "read"))
  (check-equal? one "# Time Log\n\n- 2027-01-08 09:15-running [[Lease]] Read the draft ^read\n")
  (define two (started one day "10:00" "Lease" ""))
  (check-equal? two "# Time Log\n\n- 2027-01-08 09:15-10:00 (0:45) [[Lease]] Read the draft ^read\n- 2027-01-08 10:00-running [[Lease]]\n")
  (check-equal? (started two day "10:05" "Lease" "") "\u201CLease\u201D is being timed already.")
  (check-equal? (stretch-name (running (stretches two))) "Lease")
  (define three (stopped two "2027-01-09" "00:15"))
  (check-true (string-suffix? three "- 2027-01-08 10:00-2027-01-09 00:15 (14:15) [[Lease]]\n"))
  (check-false (running (stretches three)))
  (check-false (stop-edits three day "11:00")))
(test-case "stopped and started again in the same minute it runs"
  (define again (started (stopped (started log-start day "09:15" "A" "B") day "09:15") day "09:15" "A" "B"))
  (check-equal? (stretch-name (running (stretches again))) "B")
  (check-false (running (stretches (stopped again day "09:16")))))
(test-case "a time that is still to come is not ended"
  (check-regexp-match #rx"still to come" (stopped "- 2027-01-08 09:15-running A\n" day "09:00"))
  (check-regexp-match #rx"still to come" (started "- 2027-01-08 09:15-running A\n" day "09:00" #f "B")))
(test-case "forgotten, with the line"
  (check-equal? (does "a\r\n- 2027-01-08 09:15-running A\r\nb" (forget-edits "a\r\n- 2027-01-08 09:15-running A\r\nb")) "a\r\nb")
  (check-false (forget-edits "- 2027-01-08 09:15-10:00 A")))
(test-case "lines as a person writes them, and what is none"
  (define (read s) (let ([all (stretches s)]) (and (pair? all) (let ([s (first all)]) (list (stretch-from s) (stretch-to-day s) (stretch-to s) (stretch-note s) (stretch-what s) (stretch-id s) (stretch-days s))))))
  (check-equal? (read "* 2027-01-08 9:15-10:00 Phone") '("09:15" "2027-01-08" "10:00" #f "Phone" #f (("2027-01-08" . 45))))
  (check-equal? (read "- 2027-01-08 23:30-00:15 [[A]]") '("23:30" "2027-01-09" "00:15" "A" "" #f (("2027-01-08" . 30) ("2027-01-09" . 15))))
  (check-equal? (read "- 2027-01-08 09:15-09:15 [[A]] running late ^x-1") '("09:15" "2027-01-08" "09:15" "A" "running late" "x-1" (("2027-01-08" . 0))))
  (for ([s (in-list '("- 2027-02-30 09:15-10:00 A" "- 2027-01-08 25:00-26:00 A" "2027-01-08 09:15-10:00 A" "- Lease" "- 2027-01-08 09:15 DONE [[A]] B"))]) (check-false (read s) s))
  (check-equal? (stopped "- 2027-01-08 09:15-running  [[A]] running  late" day "09:20") "- 2027-01-08 09:15-09:20 (0:05)  [[A]] running  late"))
(test-case "two copies of the log are one, and what ended on one of the computers does not run"
  (define both (merged-logs "# Time Log\n\n- 2027-01-08 09:15-running [[A]] B\n" "# Time Log\n\n- 2027-01-08 09:15-10:00 (0:45) [[A]] B\n- 2027-01-08 11:00-12:00 (1:00) C\n"))
  (check-equal? (length (stretches both)) 3)
  (check-false (running (stretches both)))
  (check-equal? (length (stretches (started both day "13:00" "A" "B"))) 3))

(define log
  (string-append "- 2026-12-31 09:00-10:00 [[Lease]] Draft\n- 2027-01-04 09:00-10:00 [[Lease]] Draft\n- 2027-01-04 11:00-11:30 [[Lease]] Draft\n- 2027-01-08 09:00-09:15 [[Trip]]\n"
                 "- 2027-01-08 10:00-11:00 Phone\n- 2027-01-08 11:00-running [[Lease]] Draft\n"))
(define records (time-records (stretches log) #:today day #:folder-of (lambda (n) (and (string=? n "Lease") "Work")) #:source values))
(define (ask q) (ask-view q records #:today day #:me "" #:this "Lease"))
(define (rows q) (for*/list ([g (in-list (answer-groups (ask q)))] [r (in-list (group-rows g))]) (map value-words (row-cells r))))
(test-case "a view of the time, a row for each thing and day"
  (check-equal? (rows "time") '(("Draft" "Lease" "2026-12-31" "1") ("Draft" "Lease" "2027-01-04" "1.5") ("Trip" "Trip" "2027-01-08" "0.25") ("Phone" "" "2027-01-08" "1")))
  (check-equal? (length (rows "time where this week")) 3)
  (check-equal? (length (rows "time where last week")) 1)
  (check-equal? (length (rows "time where last month and note is Lease")) 1)
  (check-equal? (length (rows "time where note is this and this month")) 1)
  (check-equal? (rows "time where folder is Work and day after 2027-01-01 show as list with title, times") '(("Draft" "09:00-10:00, 11:00-11:30"))))
(test-case "each group has its own sum"
  (define a (ask "time group by note limit 1 show as table with title, hours total hours"))
  (check-equal? (map (lambda (g) (cons (group-name g) (group-totals g))) (answer-groups a)) '(("Lease" #f 5/2)))
  (check-equal? (answer-totals a) '(#f 15/4)))
(test-case "the form asks for time too"
  (for ([q (in-list '("time show as table total hours" "time where last month and note is \"Lease\" group by title show as table with title, hours total hours" "time where this week group by note"))])
    (define f (question->form q))
    (check-not-false f q)
    (check-equal? (form->question f) q)
    (check-true (answer? (ask q))))
  (check-false (question->form "tasks show as table with title, estimate total hours")))
