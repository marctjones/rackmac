#lang racket/base
;; The tasks of Org files in Rackmac's panel Today, and what is done to them there; and a link to an Org file, which opens it. In Rackmac without a window.
(require "../../../rackmac-shell/tests/isolated.rkt" "../../../rackmac-shell/tests/support.rkt" rackunit racket/file racket/list racket/runtime-path racket/string
         (only-in "../../../rally/rally/editor.rkt" sel-range-from selection-main selection-single)
         "../../../rackmac-kernel/main.rkt" (only-in "../../../rackmac-markdown/outline.rkt" date-add-days)
         (only-in "../../../rackmac-shell/date-words.rkt" day-in-words today) (except-in "../../../rackmac-shell/entries.rkt" panel)
         "../../../rackmac-shell/files.rkt" (only-in "../../../rackmac-shell/links.rkt" link-in-view) (only-in "../../../rackmac-shell/note-tasks.rkt") "../../../rackmac-shell/panel.rkt"
         "../../../rackmac-shell/text-tasks.rkt" "../../../rackmac-shell/workspace.rkt")
(define-runtime-path extension "../../org")
(start-shell!)

(define notes (build-path folder "Notes"))
(define (note name) (build-path notes name))
(define (write! name words) (make-directory* notes) (call-with-output-file (note name) #:exists 'truncate (lambda (out) (void (write-string words out)))))
(define (now-in name) (if (file-exists? (note name)) (file->string (note name)) ""))
(define day (today))
(define (days n) (date-add-days day n))
(define (rows [panel 'today]) ((panel-content (panel-named panel)) (make-context (current-workspace) #:source 'menu #:view (active-view (current-workspace)))))
(define (all-rows rows) (append-map (lambda (r) (cons r (all-rows (panel-item-children r)))) rows))
(define (row-of words [panel 'today]) (findf (lambda (r) (string-prefix? (first (panel-item-cells r)) words)) (all-rows (rows panel))))
(define (shown) (for/list ([g (in-list (rows))]) (cons (first (panel-item-cells g)) (map panel-item-cells (panel-item-children g)))))
(define (on r command . arguments)
  (apply run! #f command #:subject (chosen-subject (list (presented (panel-item-value r) (address 'workspace '(today)) 0 #f))) '#:subject arguments))
(define (on-row command words . arguments) (check-equal? (apply on (until words (lambda () (row-of words))) command arguments) 'done))
(define (holds? name words) (until words (lambda () (string-contains? (now-in name) words))) (void))
(define (caret view) (sel-range-from (selection-main (view-state-selection (view-of (current-workspace) view)))))

(write! "Home.md" "- [ ] Call Jo\n")
(write! "work.org"
        (string-append "#+TODO: TODO STARTED | DONE CANCELLED\nTODO not a heading\n"
                       "* TODO [#A] Sign the lease :home:\nDEADLINE: <" day " Fri 10:00>\n"
                       "* Plans\n** STARTED Paint\n** TODO Water the plants\nSCHEDULED: <" (days -2) " Thu ++1w>\n"
                       "** TODO Book a train\nSCHEDULED: <" (days -1) " Mon> DEADLINE: <" (days 20) " Mon -3w>\n"
                       "** TODO Hidden until later\nSCHEDULED: <" (days 3) " Mon> DEADLINE: <" (days 4) " Mon>\n"
                       "** DONE Old\n* COMMENT Not now\n** TODO In a comment\n* Away :ARCHIVE:\n** TODO In an archive\n* Plain\n"))
(void (choosing notes (run! #f 'add-notes-folder)))
(test-case "without the part an Org file is no note, and has no tasks"
  (void (until "the note" (lambda () (and (row-of "Home.md" 'folders) (row-of "Call Jo")))))
  (check-false (row-of "work.org" 'folders))
  (check-equal? (length (all-rows (rows))) 2))

(define at (build-path test-temp-dir "parts" "org"))
(make-directory* at)
(for ([f (in-list (directory-list extension))] #:when (regexp-match? #rx"[.]rktd?$" (path->string f))) (copy-file (build-path extension f) (build-path at f)))
(void (load-approved! at #:callback-ms 100))

(test-case "with it the file is listed, and Today has its tasks among those of the notes"
  (void (until "the file" (lambda () (row-of "work.org" 'folders))))
  (void (until "its tasks" (lambda () (row-of "Sign"))))
  (check-equal? (shown)
                (list (list "Overdue (1)" (list "Water the plants  \u2013 work" (day-in-words (days -2) day)))
                      '("Today (1)" ("Sign the lease  \u2013 work" "Today"))
                      (list "Coming Up (1)" (list "Book a train  \u2013 work" (day-in-words (days 20) day)))
                      '("No Date (2)" ("\u25B8 Paint  \u2013 work" "") ("Call Jo  \u2013 Home" "")))))
(test-case "a task done there is done in its file, which need not be open, and is in the log"
  (on-row 'finish-the-task "Sign")
  (holds? "work.org" "* DONE [#A] Sign the lease :home:\n")
  (void (until "it to be gone" (lambda () (not (row-of "Sign")))))
  (holds? "Activity.md" " DONE work.org: Sign the lease\n"))
(test-case "one that repeats goes to its next day, and is told"
  (on-row 'finish-the-task "Water")
  (holds? "work.org" (string-append "** TODO Water the plants\nSCHEDULED: <" (days 5)))
  (void (until "the words" (lambda () (ormap (lambda (m) (string-contains? m "is due again")) (messages))))))
(test-case "another day: of the date that it has"
  (on-row 'move-the-task "Water" "tomorrow")
  (holds? "work.org" (string-append "** TODO Water the plants\nSCHEDULED: <" (days 1)))
  (on-row 'move-the-task "\u25B8 Paint" "tomorrow")
  (holds? "work.org" (string-append "** STARTED Paint\nDEADLINE: <" (days 1))))
(test-case "in an open file it is a step of Undo, and what is not saved counts"
  (define view (open-file! (note "work.org")))
  (void (until "Book" (lambda () (row-of "Book"))))
  (define before (row-of "Book"))
  (type! view "# first\n")
  (check-equal? (on before 'cancel-the-task) 'done)
  (void (until "it" (lambda () (string-contains? (text-in view) "** CANCELLED Book a train\n"))))
  (run! view 'undo)
  (check-true (string-contains? (text-in view) "** TODO Book a train\n"))
  (on-row 'start-the-task "Book")
  (void (until "it" (lambda () (string-contains? (text-in view) "** STARTED Book a train\n"))))
  (on-row 'open-the-task "\u25B8 Paint")
  (turns)
  (check-true (string-suffix? (substring (text-in view) 0 (caret view)) "** STARTED Paint"))
  (run! view 'undo)
  (close-all!))
(test-case "what the file has no state for is said, and nothing changes"
  (write! "plain.org" "* TODO Sweep\r\n* TODO Mop\r\n")
  (run! #f 'refresh-notes)
  (on-row 'cancel-the-task "Sweep")
  (void (until "the words" (lambda () (ormap (lambda (m) (string-contains? m "no state that means cancelled")) (messages)))))
  (check-equal? (call-with-input-file (note "plain.org") (lambda (in) (read-string 100 in))) "* TODO Sweep\r\n* TODO Mop\r\n")
  (on-row 'finish-the-task "Mop")
  (holds? "plain.org" "* TODO Sweep\r\n* DONE Mop\r\n"))
(test-case "a link to an Org file opens it here, at its heading"
  (define view (open-file! (put! "from.md" "See [this](Notes/work.org#Plans).\n")))
  (until "Markdown to be read" (lambda () (link-in-view (current-workspace) view 6)))
  (update-view! view #:selection (selection-single 6 6))
  (check-equal? (run! view 'open-link) 'done)
  (until "the file" (lambda () (view-of-file (note "work.org"))))
  (define opened (view-of-file (note "work.org")))
  (until "the heading" (lambda () (string-prefix? (substring (text-in opened) (caret opened)) "* Plans")))
  (close-all!))
(test-case "only the part that has a kind may say what tasks its files have"
  (check-not-false (task-format-of (note "work.org")))
  (check-false (task-format-of (note "Home.md")))
  (define id (register! 'text-tasks 'code (task-format (lambda (_) '()) (lambda (_t _p _w) '()))))
  (check-false (task-format-of (note "a.py")))
  (check-equal? (task-endings) '("org")))
