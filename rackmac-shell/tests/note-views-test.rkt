#lang racket/base
;; Views in notes, over all the notes of a folder (rackmac #769).
;; The system tells of changes in a folder only where there is a host, so the test does (as in folders-test.rkt).
(module stand-in racket/base
  (require "isolated.rkt" (only-in "../../rally/rally/platform/files.rkt" current-files-backend make-files-backend))
  (provide tell-of-changes!)
  (define watched (make-hash))
  (define (tell-of-changes! changes) (for ([tell! (in-hash-values watched)]) (tell! changes)))
  (current-files-backend
   (make-files-backend #:name 'test #:trash! void #:reveal! void #:open-file void #:open-url void #:cloud-only? (lambda (_) #f)
                       #:watch (lambda (folder deliver!) (hash-set! watched folder deliver!) void))))

(require "isolated.rkt" 'stand-in "support.rkt" rackunit (only-in "../../rally/rally/platform/files.rkt" file-change) racket/file racket/list racket/string
         (only-in "../../rally/rally/main.rkt" signal-peek window-content) (only-in "../../rally/rally/element.rkt" element-descendants)
         (only-in "../../rally/rally/editor.rkt" sel-range-from selection-cursor selection-main)
         (rename-in (only-in "../../rally/rally/test.rkt" click! find find-all window-run-frame!) [find find-in])
         "../../rackmac-kernel/main.rkt" "../../rackmac-notes/view-query.rkt" "../files.rkt" "../folders.rkt" "../kinds/markdown-view.rkt" "../kinds/markdown-view-commands.rkt" "../window.rkt" "../workspace.rkt")

(define notes (build-path test-temp-dir "Views"))
(make-directory* notes)
(define (write! name text) (call-with-output-file (build-path notes name) #:exists 'truncate (lambda (o) (write-string text o))) (build-path notes name))
(define lease (write! "Lease.md" "---\ntype: Project\n---\n# Lease\n\n- [ ] Call Bob due 2020-01-08 !high\n- [ ] Sign after [[#Budget]]\n- [x] Old\n## Budget\n- [ ] Count estimate 2h\n"))
(void (write! "Trip.md" "- [ ] Pack\n"))
(define (note . lines) (string-append "Before.\n\n```view\n" (string-join lines "\n") "\n```\n\nAfter.\n"))

(start-shell!)
(define shell (open-shell!))
(void (choosing notes (run! #f 'add-notes-folder)))
(define (frame!) (turns) (window-run-frame! shell) (turns))
(define (the-answer) (let ([els (filter view-in-text? (element-descendants (window-content shell)))]) (and (pair? els) (view-in-text-answer (first els)))))
(define (titles) (let ([a (the-answer)]) (and (answer? a) (for*/list ([g (in-list (answer-groups a))] [r (in-list (group-rows g))]) (first (map value-words (row-cells r)))))))
(define (shows wanted) (until (format "~s" wanted) (lambda () (frame!) (equal? (titles) wanted))))

(test-case "a view shows what it asks for, follows the notes, and ticks a task in its note"
  (define path (write! "Mine.md" (note "tasks where not done" "sort by title")))
  (define text (file->string path))
  (define view (open-file! path))
  (shows '("Call Bob" "Count" "Pack" "Sign"))
  (check-equal? (text-in view) text)
  (tell-of-changes! (list (file-change 'modified (write! "Trip.md" "- [ ] Pack\n- [ ] Book\n") 'file)))
  (shows '("Book" "Call Bob" "Count" "Pack" "Sign"))
  (click! (find-in shell #:role 'checkbox #:name "Done: Call Bob"))
  (until "the tick" (lambda () (turns) (regexp-match? #rx"\\[x\\] Call Bob" (file->string lease))))
  (tell-of-changes! (list (file-change 'modified lease 'file)))
  (shows '("Book" "Count" "Pack" "Sign"))
  (check-regexp-match #px"- \\[x\\] Call Bob due 2020-01-08 !high done \\d{4}-" (file->string lease))
  (check-equal? (text-in view) text)
  (click! (find-in shell #:role 'button #:name "Count"))     ; and a row goes to its place
  (until "the note" (lambda () (frame!) (equal? (document-record-source (view-record (signal-peek workspace-signal) (active-view (signal-peek workspace-signal)))) lease)))
  (close-all!))

(test-case "tasks that wait, notes, a table and a board; what cannot be read is said"
  (define (asks . lines) (define view (open-file! (put! (format "~a.md" (gensym 'v)) (apply note lines)))) view)
  (void (asks "tasks where blocked"))
  (shows '("Sign")) (close-all!)
  (void (asks "notes where type is Project" "show as table with title, open tasks" "total open tasks"))
  (shows '("Lease")) (check-equal? (answer-totals (the-answer)) '(#f 2)) (close-all!)
  (void (asks "tasks where not done" "group by note" "show as board"))
  (until "the board" (lambda () (frame!) (let ([a (the-answer)]) (and (answer? a) (equal? '("Lease" "Trip") (map group-name (answer-groups a))))))) (close-all!)
  (void (asks "tasks where dew before today"))
  (until "why not" (lambda () (frame!) (string? (the-answer)))) (close-all!))

(test-case "Insert View, Change View and Freeze Results"
  (define view (open-file! (put! "New.md" "Words.\n")))
  (frame!)
  (check-equal? (run! view 'insert-view "tasks where title is \"Pack\" show as table with title, note") 'done)
  (define made "Words.\n\n```view\ntasks\nwhere title is \"Pack\"\nshow as table with title, note\n```\n\n")
  (check-equal? (text-in view) made)
  (update-view! view #:selection (selection-cursor 12)) (turns)
  (check-equal? (run! view 'change-view "tasks where title is \"Book\" show as table with title, note") 'done)
  (check-equal? (text-in view) (string-replace made "Pack" "Book"))
  (update-view! view #:selection (selection-cursor 12)) (turns)
  (check-equal? (run! view 'freeze-view) 'done)
  (until "the table" (lambda () (turns) (equal? (text-in view) "Words.\n\n| Title | Note |\n| --- | --- |\n| Book | Trip |\n\n")))
  (close-all!))

(test-case "Open My Views makes the note once"
  (check-equal? (run! #f 'open-views-note) 'done)
  (define path (build-path notes "Views.md"))
  (until "the note" (lambda () (frame!) (pair? (open-views))))
  (check-equal? (length (regexp-match* #rx"```view\n" (file->string path))) 4)
  (until "answers and no complaints" (lambda () (frame!) (answer? (the-answer))))
  (close-all!)
  (write! "Views.md" "mine\n")
  (void (run! #f 'open-views-note))
  (turns)
  (check-equal? (file->string path) "mine\n")
  (close-all!))

(test-case "Change beside a view is for that view, also when it is not the first"
  (define words (string-append (note "tasks where title is \"Pack\"") "\n" (note "tasks where title is \"Book\"")))
  (define view (open-file! (put! "Two.md" words)))
  (until "both" (lambda () (frame!) (= 2 (length (find-all shell #:role 'button #:name "Change View")))))
  (click! (second (find-all shell #:role 'button #:name "Change View")))
  (turns)
  (define caret (sel-range-from (selection-main (view-state-selection (view-of (signal-peek workspace-signal) view)))))
  (check-equal? caret (caar (regexp-match-positions #rx"```view\ntasks where title is \"Book\"" words)))
  (close-all!))
