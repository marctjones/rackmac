#lang rackmac/part
;; What is done with the views of a note: a new one, another question, its results as a plain table, and a note of ready-made ones.
(require racket/list racket/string rackmac/markdown rackmac/shell "editing.rkt")
(provide add-view-commands!)

(define (view-here ctx)
  (define at (caret-in ctx))
  (findf (lambda (b) (and (view-block? b) (<= (md:block-start b) at (md:block-end b)))) (blocks-in (md:document-children (tree-in ctx)))))
(define (the-view ctx) (or (view-here ctx) (error "There is no view at the caret. Click beside one, or choose Insert View.")))
;; The line break that the block ends with, or "".
(define (last-break text b) (if (regexp-match? #rx"\n$" (substring text (md:block-start b) (md:block-end b))) (line-break-in text) ""))
;; Each clause on a line of its own, as it is easiest to read in other programs.
(define (as-lines query break)
  (regexp-replace* #px"(?i:,?\\s+(?=(?:where|group by|sort by|limit|show|total|order:)(?:\\s|$)))(?=(?:[^\"]*\"[^\"]*\")*[^\"]*$)" (string-normalize-spaces query) break))
(define (block-of query break) (string-append "```view" break (as-lines query break) break "```"))

;; What the time of a table is from, and how a view says so.
(define periods '(("Everything" . "") ("Today" . " and day = today") ("This Week" . " and this week") ("Last Week" . " and last week") ("This Month" . " and this month") ("Last Month" . " and last month")))
(define (time-table ctx period)
  (define question (format "time where note is this~a group by title show as table with day, times, hours total hours" (cdr (assoc period periods))))
  (put-below! ctx (lambda (break) (block-of question break)) #f "Table of Time"))

(define (insert-view ctx question) (put-below! ctx (lambda (break) (block-of question break)) #f "Insert View"))
(define (question-now ctx) (let ([b (and (in-writable-note? ctx) (view-here ctx))]) (if b (view-words (string-in ctx) b) "")))
(define (change-view ctx question)
  (define-values (b text) (values (the-view ctx) (string-in ctx)))
  (change! ctx (list (list (md:block-start b) (md:block-end b) (string-append (block-of question (line-break-in text)) (last-break text b)))) #:label "Change View"))
;; The window reads all notes for it, which this part cannot.
(define (freeze-view ctx)
  (define-values (b text) (values (the-view ctx) (string-in ctx)))
  (run-named-command 'put-answer ctx (view-words text b) (md:block-start b) (md:block-end b) (line-break-in text) (last-break text b)))

;; ---- ready-made views -------------------------------------------------------------------------------

(define ready-made
  (string-append
   "# Views\n\nEach list below is a question about all your notes. Change them, or copy one into another note.\n\n"
   (string-append*
    (for/list ([v (in-list '(("Today" "tasks where due on or before today and not done and not cancelled" "sort by due, priority" "show as list with title, due, note")
                             ("Upcoming" "tasks where due after today and due before today + 15 and not done and not cancelled" "group by due" "show as list with title, note")
                             ("Waiting On" "tasks where blocked" "show as table with title, waits for, note")
                             ("Projects" "notes where type is Project" "show as table with title, open tasks, overdue tasks, modified")))])
      (format "## ~a\n\n```view\n~a\n```\n\n" (first v) (string-join (rest v) "\n"))))))

(define (add-view-commands!)
  (add-command! 'insert-view "Insert &View\u2026" "Shows tasks, notes or sections from all your notes here. You choose which, and it stays up to date." insert-view #:in '(format 50 10)
                #:arguments (list (make-argument 'question view-question-type #:prompt "Show" #:default (lambda (_ctx) "tasks where not done and not cancelled group by note"))))
  (add-command! 'change-view "Change Vie&w\u2026" "Changes what the view at the caret asks for." change-view #:in '(format 50 20)
                #:arguments (list (make-argument 'question view-question-type #:prompt "Show" #:default question-now)))
  (add-command! 'time-table "Table of T&ime\u2026" "Puts a table here that says how long you worked on what is in this note, from the note Time Log. It stays up to date." time-table #:in '(format 50 25)
                #:arguments (list (make-argument 'period (one-of-type "period" (map car periods)) #:prompt "Time from")))
  (add-command! 'freeze-view "Free&ze Results" "Puts what the view at the caret shows now into the note as a plain table, in the view's place." freeze-view #:in '(format 50 30))
  (add-command! 'open-views-note "Open My V&iews" "Opens the note Views in your first folder of notes, with Today, Upcoming, Waiting On and Projects. It is made the first time."
                (lambda (ctx) (run-named-command 'open-or-make-note ctx "Views" ready-made))
                #:in '(file 10 16) #:applies (lambda (_ctx) #t) #:scope everywhere))
