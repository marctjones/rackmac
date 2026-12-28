#lang racket/base
;; Time spent on headings: the clock lines and the tables of time, as Emacs writes them for the same texts (EMACS.md); and the commands, in Rackmac without a window.
(require "../../../rackmac-shell/tests/isolated.rkt" "../../../rackmac-shell/tests/support.rkt" rackunit racket/file racket/list racket/runtime-path racket/string
         (only-in "../../../rally/rally/editor.rkt" selection-cursor) "../../../rackmac-kernel/main.rkt" (only-in "../../../rackmac-shell/entries.rkt" status-segment-text task-format-change)
         (only-in "../../../rackmac-shell/text-tasks.rkt" own-format) "../../../rackmac-shell/files.rkt" "../../../rackmac-shell/workspace.rkt"
         (only-in "parser.rkt" [read-document read-org]) (only-in "edits.rkt" apply-changes moved? moved-changes) "clocks.rkt")
(define-runtime-path extension "../../org")

(define (lines . all) (string-append* (map (lambda (l) (string-append l "\n")) all)))
(define (at s words) (caar (regexp-match-positions (regexp-quote words) s)))
(define (does s edit) (let ([its (edit (read-org s))]) (cond [(moved? its) (apply-changes s (moved-changes its))] [(list? its) (apply-changes s its)] [else its])))
(define (start s words [day "2026-12-28"] [now "05:01"]) (does s (lambda (d) (start-timing d (at s words) day now))))
(define (stop s [day "2026-12-28"] [now "05:01"]) (does s (lambda (d) (stop-timing d day now))))
(define running "CLOCK: [2026-12-28 Mon 05:01]")

(test-case "a heading is timed: where its line goes"
  (check-equal? (start "* A\ntext\n" "A") (lines "* A" ":LOGBOOK:" running ":END:" "text"))
  (check-equal? (start "* A" "A") (lines "* A" ":LOGBOOK:" running ":END:"))
  (define book (lines "* A" ":LOGBOOK:" "- State x" "CLOCK: [2026-12-22 Tue 09:00]--[2026-12-22 Tue 10:00] =>  1:00" ":END:" "text"))
  (check-equal? (start book "text") (string-replace book ":LOGBOOK:\n" (string-append ":LOGBOOK:\n" running "\n")))
  (check-equal? (start (lines "** A" "  SCHEDULED: <2026-12-28 Mon>" "  :PROPERTIES:" "  :X: 1" "  :END:" "  text") "text")
                (lines "** A" "  SCHEDULED: <2026-12-28 Mon>" "  :PROPERTIES:" "  :X: 1" "  :END:" "  :LOGBOOK:" (string-append "  " running) "  :END:" "  text"))
  (check-equal? (start "* A\r\ntext\r\n" "A") (string-append "* A\r\n:LOGBOOK:\r\n" running "\r\n:END:\r\ntext\r\n"))
  (check-false (start "text\n* A\n" "text")))

(test-case "it ends, or was never there"
  (define one (start "* A\ntext\n" "A"))
  (check-equal? (stop one) (string-replace one running (string-append running "--[2026-12-28 Mon 05:01] =>  0:00")))
  (check-equal? (stop one "2026-12-28" "17:06") (string-replace one running (string-append running "--[2026-12-28 Mon 17:06] => 12:05")))
  (check-equal? (stop one "2027-01-02" "00:00") (string-replace one running (string-append running "--[2027-01-02 Sat 00:00] => 114:59")))
  (check-true (string-contains? (stop one "2026-12-28" "05:00") "still to come"))
  (check-false (stop "* A\nCLOCK: [2026-12-22 Tue 09:00]--[2026-12-22 Tue 10:00] =>  1:00\n"))
  (check-equal? (does one cancel-timing) "* A\ntext\n")
  (define book (lines "* A" ":LOGBOOK:" "CLOCK: [2026-12-22 Tue 09:00]--[2026-12-22 Tue 10:00] =>  1:00" ":END:" "text"))
  (check-equal? (does (start book "A") cancel-timing) book)
  (define crlf "* A\r\ntext\r\n")
  (check-equal? (does (start crlf "A") cancel-timing) crlf)
  (check-equal? (timed-in (read-org (string-append "* B\n" one))) '("A" 4 "2026-12-28" "05:01")))

(test-case "one heading at a time"
  (define one (start "* A\ntext\n* B\n" "A"))
  (check-equal? (start one "* B" "2026-12-28" "06:31")
                (lines "* A" ":LOGBOOK:" (string-append running "--[2026-12-28 Mon 06:31] =>  1:30") ":END:" "text" "* B" ":LOGBOOK:" "CLOCK: [2026-12-28 Mon 06:31]" ":END:"))
  (check-true (string-contains? (start one "text") "timed already")))

(test-case "a task that is done is not timed any more; one that gets another state is, and so is one with a done one under it"
  (define (state s words word) (does s (lambda (d) (state-changed d (at s words) word "2026-12-28" "05:01"))))
  (define one (start "* TODO A\ntext\n** TODO B\n" "A"))
  (check-equal? (state one "A\n" "DONE") (lines "* DONE A" ":LOGBOOK:" (string-append running "--[2026-12-28 Mon 05:01] =>  0:00") ":END:" "text" "** TODO B"))
  (check-equal? (state one "B\n" "DONE") (string-replace one "TODO B" "DONE B"))
  (check-equal? (state one "A\n" #f) (string-replace one "TODO A" "A"))
  (define again (state (start "* TODO A\nSCHEDULED: <2026-12-28 Mon +1d>\ntext\n" "A") "A\n" "DONE"))
  (check-true (string-contains? again "<2026-12-29 Tue +1d>"))
  (check-true (string-contains? again (string-append running "--[2026-12-28 Mon 05:01] =>  0:00"))))

;; ---- tables of time

(define work
  (lines "* Top" "** TODO [#A] Mid :work:" "CLOCK: [2026-12-27 Sun 00:00]--[2026-12-28 Mon 02:05] => 26:05" "*** Low" "CLOCK: [2026-12-28 Mon 09:00]--[2026-12-28 Mon 10:30] =>  9:99"
         "* Else" ":LOGBOOK:" "CLOCK: [2026-12-28 Mon 12:00]" "CLOCK: [2026-12-28 Mon 09:00]--[2026-12-28 Mon 10:30] =>  1:30" ":END:" "* Nothing" "* Tables"))
(define (table words [day "2026-12-28"] #:in [s work] #:old [old ""])          ; what stands after the time in the caption, and below it
  (define now (does (string-append s "#+BEGIN: clocktable" words "\n" old "#+END:\n") (lambda (d) (update-time-tables d day "05:02"))))
  (cond [(regexp-match #rx"#[+]CAPTION: Clock summary at .[^]]*.(.*)#[+]END:" now) => cadr] [else now]))

(test-case "a table of time is what Emacs makes"
  (check-equal? (table " :scope file :maxlevel 9" #:old "| old |\n")
                (lines "" "| Headline     | Time      |         |      |" "|--------------+-----------+---------+------|" "| *Total time* | *1d 5:05* |         |      |" "|--------------+-----------+---------+------|"
                       "| Top          | 1d 3:35   |         |      |" "| \\_  Mid      |           | 1d 3:35 |      |" "| \\_    Low    |           |         | 1:30 |" "| Else         | 1:30      |         |      |"))
  (check-equal? (table " :block yesterday")
                (lines ", for Sunday, December 27, 2026." "| Headline     | Time      |         |" "|--------------+-----------+---------|" "| *Total time* | *1d 0:00* |         |" "|--------------+-----------+---------|"
                       "| Top          | 1d 0:00   |         |" "| \\_  Mid      |           | 1d 0:00 |"))
  (check-equal? (table " :block lastmonth") (lines ", for November 2026." "| Headline     | Time   |" "|--------------+--------|" "| *Total time* | *0:00* |"))
  (check-equal? (table " :block thisyear :maxlevel 1")
                (lines ", for the year 2026." "| Headline     | Time      |" "|--------------+-----------|" "| *Total time* | *1d 5:05* |" "|--------------+-----------|" "| Top          | 1d 3:35   |" "| Else         | 1:30      |"))
  (check-equal? (table " :scope subtree :maxlevel 3" #:in (lines "* Top" "*** Low" "CLOCK: [2026-12-28 Mon 09:00]--[2026-12-28 Mon 10:30] =>  1:30"))
                (lines "" "| Headline     | Time   |   |      |" "|--------------+--------+---+------|" "| *Total time* | *1:30* |   |      |" "|--------------+--------+---+------|" "| \\_    Low    |        |   | 1:30 |")))

(test-case "weeks, days and months of a table"
  (define (words block [day "2026-12-28"]) (first (string-split (table (string-append " :block " block) day) "\n")))
  (check-equal? (words "thisweek") ", for week 2026-W53.")
  (check-equal? (words "lastweek") ", for week 2026-W52.")
  (check-equal? (words "2026-W53") ", for week 2026-W53.")
  (check-equal? (words "2025-01-01") ", for Wednesday, January 01, 2025.")
  (check-equal? (words "thisweek" "2027-01-03") ", for week 2026-W53.")
  (check-equal? (words "thisweek" "2027-01-04") ", for week 2027-W01.")
  (check-equal? (words "lastmonth" "2027-01-04") ", for December 2026."))

(test-case "what Rackmac does not know in a table is not guessed"
  (for ([words (in-list '(" :scope agenda" " :tstart \"<2026-12-28 Mon>\"" " :block 2026-02-30" " :block untilnow" " :maxlevel many"))])
    (check-true (string-contains? (table words) "left as it is") words))
  (check-true (string-contains? (table "" #:old "#+TBLFM: $1=1\n") "formulas"))
  (check-false (does "* A\n#+BEGIN: other\n#+END:\n" (lambda (d) (update-time-tables d "2026-12-28" "05:02")))))

(test-case "a new table is up to date, and a bar in a title does not break it"
  (define s (string-append (string-replace work "Else" "This | that") "\n"))
  (define with (does s (lambda (d) (new-time-table d (sub1 (string-length s)) #f "2026-12-28" "05:02"))))
  (check-true (string-contains? with "\n#+BEGIN: clocktable :scope file :maxlevel 3\n#+CAPTION"))
  (check-true (string-contains? with "This \\vert{} that"))
  (check-equal? (does with (lambda (d) (update-time-tables d "2026-12-28" "05:02"))) with)
  (define crlf (string-replace with "\n" "\r\n"))
  (check-equal? (does crlf (lambda (d) (update-time-tables d "2026-12-28" "05:02"))) crlf)
  (check-true (string-contains? (does "* A\ntext" (lambda (d) (new-time-table d 5 "today" "2026-12-28" "05:02"))) "text\n#+BEGIN: clocktable :scope file :maxlevel 3 :block today\n")))

;; ---- in Rackmac

(start-shell!)
(define part (build-path test-temp-dir "parts" "org"))
(make-directory* part)
(for ([f (in-list (directory-list extension))] #:when (regexp-match? #rx"[.]rktd?$" (path->string f))) (copy-file (build-path extension f) (build-path part f)))
(void (load-approved! part #:callback-ms 100))
(void (until "the part" (lambda () (pair? (registry-entries 'document-kind 'org)))))
(define (caret! view words) (update-view! view #:selection (selection-cursor (at (text-in view) words))))
(define (status) (or ((status-segment-text (entry-value (first (registry-entries 'status-segment 'org-timed)))) (make-context (current-workspace) #:source 'menu #:view (active-view (current-workspace)))) ""))
(define (said? words) (void (until words (lambda () (string-contains? (status) words)))))
(define open-line #px"CLOCK: \\[[^]]*\\]\n")

(test-case "from file to file, and what the status line says"
  (define one (open-file! (put! "one.org" "* Paint\n* Rest\n")))
  (caret! one "Paint")
  (check-equal? (run! one 'org-start-timing '#:document) 'done)
  (check-true (regexp-match? open-line (text-in one)))
  (said? "Timing \u201CPaint\u201D since ")
  (define two (open-file! (put! "two.org" "words\n* Write\n")))
  (check-exn #rx"no heading" (lambda () (run! two 'org-start-timing '#:document)))
  (check-true (regexp-match? open-line (text-in one)) "nothing ends when nothing begins")
  (caret! two "Write")
  (check-equal? (run! two 'org-start-timing '#:document) 'done)
  (check-false (regexp-match? open-line (text-in one)))
  (check-true (regexp-match? open-line (text-in two)))
  (said? "Timing \u201CWrite\u201D since ")
  (check-equal? (run! two 'org-stop-timing '#:document) 'done)
  (check-false (regexp-match? open-line (text-in two)))
  (void (until "nothing timed" (lambda () (not (string-contains? (status) "Timing")))))
  (check-equal? (run! two 'org-time-table '#:document "This Week") 'done)
  (check-true (string-contains? (text-in two) ":block thisweek\n#+CAPTION"))
  (check-equal? (run! two 'org-update-time-tables '#:document) 'done)
  (close-all!))

(test-case "a task that is ticked in Today is not timed any more"
  (define s (start "* TODO A\n" "A" "2020-01-01" "10:00"))
  (check-true (regexp-match? #px"=> +\\d+:\\d\\d\n" (apply-changes s ((task-format-change (own-format 'text-tasks 'org)) s 0 'done)))))
