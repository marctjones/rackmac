#lang racket/base
;; Saved searches (rackmac/saved-searches.rkt): the note's searches with their positions, prose left
;; alone, adding or changing one search as a one-line patch, the query syntax, a query run against
;; a fixture Library's index, and the commands.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string racket/date
         "../rackmac/ext/library/saved-searches.rkt" "../rackmac/patch.rkt" "../rackmac/command.rkt"
         "../rackmac/editor.rkt" "../rackmac/ext/library/index.rkt")

(define note (string-append "# Saved searches\n\nMy searches, by matter.\n\n"
                            "- **Smith matter, open tasks**: `#smith TODO`\n"
                            "- A plain item, not a search\n"
                            "* **Due this week** `due:week`\n"
                            "- **Not a search**, then prose with `code`\n"))

(test-case "a list item that starts with bold text and a code span is a search; the rest is prose"
  (define ss (parse-saved-searches note))
  (check-equal? (map saved-search-name ss) '("Smith matter, open tasks" "Due this week")
                "bold text, then prose before the code span: not a search")
  (check-equal? (map saved-search-query ss) '("#smith TODO" "due:week"))
  (define s (car ss))
  (check-equal? (substring note (saved-search-query-start s) (saved-search-query-end s)) "#smith TODO")
  (check-equal? (substring note (saved-search-start s) (saved-search-end s)) "- **Smith matter, open tasks**: `#smith TODO`")
  (check-equal? (parse-saved-searches "") '()))

(test-case "saving a search changes one line, or adds one after the last search"
  (define (put text name q) (apply-edits text (saved-search-edits text name q)))
  (define changed (put note "smith matter, open tasks" "#smith DONE"))
  (check-equal? changed (string-replace note "#smith TODO" "#smith DONE") "the same name, any case: its query changes")
  (check-equal? (saved-search-edits note "Due this week" "due:week") '() "the same query: nothing written")
  (check-equal? (put note "Overdue" "due:overdue")
                (string-replace note "* **Due this week** `due:week`\n"
                                "* **Due this week** `due:week`\n- **Overdue**: `due:overdue`\n"))
  (check-equal? (put "" "Overdue" "due:overdue") (string-append saved-searches-header "- **Overdue**: `due:overdue`\n"))
  (check-equal? (put "Just prose." "Overdue" "due:overdue") "Just prose.\n- **Overdue**: `due:overdue`\n"))

(define now (find-seconds 0 0 12 15 10 2026))   ; noon, 2026-10-15
(test-case "the query: tags, task states, due dates, words and phrases"
  (check-equal? (parse-query "#smith TODO \"motion to dismiss\" brief" now)
                (list (query-term 'tag "smith") (query-term 'state 'open)
                      (query-term 'text "motion to dismiss") (query-term 'text "brief")))
  (check-equal? (parse-query "is:done DONE" now) (list (query-term 'state 'done) (query-term 'state 'done)))
  (check-equal? (query-term-value (car (parse-query "due:week" now))) '("2026-10-15" . "2026-10-21"))
  (check-equal? (query-term-value (car (parse-query "due:tomorrow" now))) '("2026-10-16" . "2026-10-16"))
  (check-equal? (query-term-value (car (parse-query "due:overdue" now))) '(#f . "2026-10-14"))
  (check-equal? (query-term-value (car (parse-query "due:2026-11-01..2026-11-30" now))) '("2026-11-01" . "2026-11-30"))
  (check-false (query-problem "due:week #smith"))
  (check-regexp-match #rx"after due: comes" (query-problem "due:someday")))

;; ---- run against a fixture Library ---------------------------------------------------------------

(define (p . parts) (path->string (apply build-path parts)))
(define (write! f s) (make-parent-directory* f) (display-to-file s f #:exists 'truncate))
(define lib (path->string (simplify-path (path->complete-path (make-temporary-file "rackmac-saved~a" 'directory)))))
(define smith (p lib "Smith.md"))
(define jones (p lib "Jones.md"))
(define misc (p lib "Misc.md"))
(write! smith "# Smith v. Acme #smith\n\n- [ ] draft the motion to dismiss due 2026-10-17\n")
(write! jones "# Jones #jones\n\n- [x] filed due 2026-10-01\n- [ ] reply brief due 2026-11-20\n")
(write! misc "# Misc #smith\n\nNotes about the motion to dismiss.\n")
(write! (p lib "Saved searches.md") "# Saved searches\n\n- **Smith**: `#smith TODO \"motion to dismiss\"`\n")
(define idx (open-library-index (build-path lib "index.sqlite")))
(define-values (built removed) (library-index-reconcile! idx (list lib)))

(test-case "a query is every term at once, against the Library index"
  (parameterize ([saved-search-now (lambda () now)])
    (check-equal? (run-query "#smith" #:index idx) (sort (list smith misc) string<?))
    (check-equal? (run-query "#smith TODO" #:index idx) (list smith))
    (check-equal? (run-query "DONE" #:index idx) (list jones))
    (check-equal? (run-query "due:week" #:index idx) (list smith))
    (check-equal? (run-query "due:2026-11-01..2026-11-30" #:index idx) (list jones))
    (check-equal? (run-query "due:overdue" #:index idx) '() "a done task is never overdue")
    (check-equal? (run-query "\"motion to dismiss\" #smith" #:index idx) (sort (list smith misc) string<?))
    (check-equal? (run-query "zeppelin" #:index idx) '())
    (check-equal? (run-query "due:someday" #:index idx) '() "a term Rackmac does not understand matches nothing")
    (check-equal? (run-query "" #:index idx) '())
    (check-equal? (run-query "Smith" #:index idx) (sort (list smith misc) string<?) "the Saved searches note never matches its own searches")))

;; ---- the commands --------------------------------------------------------------------------------

(define (activity) (buffer-string (messages-buffer)))
(test-case "Save Search…, Saved Searches…, Edit Saved Searches"
  (when (file-exists? (saved-searches-path)) (delete-file (saved-searches-path)))
  (define-values (search-spec note-spec) (apply values (command-arguments (find-command 'saved-searches))))
  (check-equal? (arg-spec-items search-spec) '() "no saved searches yet: an empty list...")
  (check-regexp-match #rx"No saved searches yet" (arg-spec-option search-spec 'empty) "...that says how to add one")
  (check-equal? (command-asks-for (find-command 'save-search)) "a search, a name")
  (check-equal? (map arg-spec-prompt (command-arguments (find-command 'save-search)))
                '("Search, for example #smith TODO or due:week" "Name") "the search first, then its name, with the example")
  (call-with-answers '("due:someday" "Bad") (lambda () (run-command 'save-search)))
  (check-false (file-exists? (saved-searches-path)) "a query Rackmac does not understand is not saved")
  (call-with-answers '(#f) (lambda () (run-command 'save-search)))                ; Escape at the search
  (call-with-answers '("zeppelin-xyz" #f) (lambda () (run-command 'save-search)))  ; Escape at the name
  (call-with-answers '("  " "Blank") (lambda () (run-command 'save-search)))       ; a blank search saves nothing
  (call-with-answers '("zeppelin-xyz" "  ") (lambda () (run-command 'save-search))) ; a blank name saves nothing
  (check-false (file-exists? (saved-searches-path)) "none of those saved anything")
  (call-with-answers '("  zeppelin-xyz " " Nothing ") (lambda () (run-command 'save-search)))
  (check-equal? (file->string (saved-searches-path)) (string-append saved-searches-header "- **Nothing**: `zeppelin-xyz`\n"))
  (check-equal? (map caddr (arg-spec-items search-spec)) '("Nothing") "the saved search is listed by name")
  (parameterize ([answers-so-far '("Nothing")])
    (check-equal? (arg-spec-items note-spec) '() "it matches no note...")
    (check-regexp-match #rx"No notes match “Nothing”" (arg-spec-option note-spec 'empty) "...and the list says so"))
  (check-exn #rx"does not answer" (lambda () (run-command 'saved-searches "Nothing" "/no/such/note.md"))
             "a note the search does not match is refused")
  (run-command 'edit-saved-searches)
  (check-equal? (send (current-buffer) get-path) (simplify-path (path->complete-path (saved-searches-path)))))
