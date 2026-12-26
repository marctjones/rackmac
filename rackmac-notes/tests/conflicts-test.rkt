#lang racket/base
;; Copies that sync programs leave on a conflict (rackmac #768).
(require rackunit racket/list "../conflicts.rkt")
(test-case "the names of each program"
  (for ([copy (in-list '("Lease (Jane's conflicted copy 2027-01-08).md" "Lease (Marcs-MacBook conflicted copy 2027-01-08).md" "Lease (conflicted copy 2027-01-08 101500).md"
                         "Lease (Jane (work)'s conflicted copy 2027-01-08).md" "Lease.sync-conflict-20270108-101500-ABCDEFG.md"))])
    (check-equal? (conflicts-among (list "Lease.md" copy "Other.md")) (list (list "Lease.md" copy #t)) copy))
  (for ([copy (in-list '("Lease 2.md" "Lease (1).md" "Lease(1).md" "Lease-DESKTOP-4F7A.md" "Lease-Marcs-MacBook-Pro.md"))])
    (check-equal? (conflicts-among (list copy "Lease.md")) (list (list "Lease.md" copy #f)) copy))
  (check-equal? (conflicts-among '("To-do.md" "Week 1.md" "Week 2.md" "Lease (conflicted copy).txt" "Lease.md")) '()))
(test-case "alike"
  (check-true (alike? "a\nb\nc\n" "a\nb\nd\n"))
  (check-false (alike? "a\nb\nc\n" "x\ny\nb\n"))
  (check-false (alike? "" "")))
(define a "# Activity\n\n- 2027-01-08 09:00 DONE [[Lease]] Call\n- 2027-01-08 11:00 DONE [[Lease]] Sign\n")
(define b "# Activity\n\n- 2027-01-08 09:00 DONE [[Lease]] Call\n- 2027-01-08 10:00 DONE [[Trip]] Pack\n")
(test-case "logs have every line of both, by their time"
  (define both "# Activity\n\n- 2027-01-08 09:00 DONE [[Lease]] Call\n- 2027-01-08 10:00 DONE [[Trip]] Pack\n- 2027-01-08 11:00 DONE [[Lease]] Sign\n")
  (check-equal? (merged-logs a b) both)
  (check-equal? (merged-logs b a) both)
  (check-equal? (merged-logs both a) both)
  (check-equal? (merged-logs "---\ntype: Log\n---\n- 2027-01-08 09:00 A\n- 2027-01-08 09:00 A\n" "- 2027-01-08 09:00 A\n") "---\ntype: Log\n---\n- 2027-01-08 09:00 A\n- 2027-01-08 09:00 A\n")
  (check-false (merged-logs a "# Activity\n\n- [ ] Call\n"))
  (check-false (merged-logs a (string-append b "a note of mine\n"))))
(define (suggested ours theirs . earlier) (map difference-suggested (filter difference? (differences ours theirs earlier))))
(test-case "what differs, and what is suggested"
  (define ours "one\n- [x] two\nthree\nfour\n")
  (define theirs "one\n- [ ] two\nthree\nfour and more\nfive\n")
  (define start "one\n- [ ] two\nthree\nfour\n")
  (check-equal? (suggested ours theirs) '(both both))
  (check-equal? (suggested ours theirs ours start) '(ours theirs))
  (check-equal? (suggested theirs ours ours start) '(theirs ours))        ; the copy is this computer's
  (check-equal? (suggested ours theirs theirs ours start) '(both both))   ; not clear whose
  (define parts (differences ours theirs))
  (check-equal? (merged ours parts '(ours theirs)) "one\n- [x] two\nthree\nfour and more\nfive\n")
  (check-equal? (merged ours parts '(ours ours)) ours)
  (check-equal? (merged ours parts '(theirs theirs)) theirs)
  (check-equal? (merged ours parts '(both both)) "one\n- [x] two\n- [ ] two\nthree\nfour\nfour and more\nfive\n")
  (check-equal? (merged "a\r\nb\r\n" (differences "a\r\nb\r\n" "a\nc\n") '(both)) "a\r\nb\r\nc\r\n"))
(test-case "a line that one side deleted"
  (check-equal? (suggested "a\nb\nc\n" "a\nc\n" "a\nb\nc\n") '(theirs))
  (check-equal? (suggested "a\nc\n" "a\nb\nc\nd\n" "a\nc\n" "a\nb\nc\n") '(ours both))
  (check-equal? (suggested "a\nc\n" "a\nb\nc\n") '(both)))
