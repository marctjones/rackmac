#lang racket/base
;; Today: what is due, in one place (docs/PRODUCT.md, "a task in one note shows up in one place with every
;; other open task"; the developers-and-modes plan, B1). A panel lists the Library's open tasks in four
;; groups: Overdue, Today, Next 7 days and No date. Open goes to the task's line; Mark Done ticks it in its
;; note (Markdown's Mark Done) and saves the note.
;;
;; A task is a checkbox list item (`- [ ] Call J. Roe due 2026-09-30`) or a heading with a keyword
;; (`## TODO Draft the letter`); the Library index already extracts both, with their due dates
;; (ext/library/index-facts.rkt). This extension only reads the index, through the Library's door.
;;
;; Written as an outside author would: rackmac/api, the Library's door, the core's date text and Racket's own
;; libraries (tests/today-test.rkt checks the imports).
(require racket/date racket/string
         "../api.rkt"                         ; an outside extension writes (require rackmac/api)
         "../date-text.rkt"                   ; ... and (require rackmac/date-text)
         "library/api.rkt")                   ; ... and (require rackmac/ext/library/api)

(provide today-groups today-rows group-label
         open-task! mark-task-done!)

(declare-extension! #:name "Today" #:version "0.1" #:requires-api 1
                    #:doc "Every open task in the Library, by when it is due.")

;; ---- grouping (pure) --------------------------------------------------------------------------

;; The groups, in the order shown.
(define group-order '(overdue today week later none))
(define (group-label g)
  (case g
    [(overdue) "Overdue"] [(today) "Today"] [(week) "Next 7 days"] [(later) "Later"] [(none) "No date"]))

;; The date `days` after `today` ("YYYY-MM-DD"), by the calendar (noon avoids daylight-saving edges).
(define (date-after today days)
  (define parts (map string->number (string-split today "-")))
  (define noon (find-seconds 0 0 12 (caddr parts) (cadr parts) (car parts)))
  (date-string (+ noon (* days 86400))))

;; tasks: index-task values. today: "YYYY-MM-DD". Returns (listof (cons group tasks)), only the groups
;; that have tasks, in group-order; within a group by due date, then note, then line.
(define (today-groups tasks today)
  (define week-end (date-after today 7))
  (define (group-of t)
    (define due (index-task-due t))
    (cond [(not due) 'none]
          [(string<? due today) 'overdue]
          [(string=? due today) 'today]
          [(string<=? due week-end) 'week]
          [else 'later]))
  (define (before? a b)
    (define da (or (index-task-due a) "")) (define db (or (index-task-due b) ""))
    (cond [(not (string=? da db)) (string<? da db)]
          [(not (equal? (index-task-path a) (index-task-path b)))
           (string<? (path->string* (index-task-path a)) (path->string* (index-task-path b)))]
          [else (< (index-task-line a) (index-task-line b))]))
  (define groups
    (for/fold ([h (hasheq)]) ([t (in-list tasks)])
      (hash-update h (group-of t) (lambda (ts) (cons t ts)) '())))
  (for/list ([g (in-list group-order)] #:when (hash-ref groups g #f))
    (cons g (sort (hash-ref groups g) before?))))

(define (path->string* p) (if (path? p) (path->string p) p))

;; ---- the panel --------------------------------------------------------------------------------

;; Tests fix the day with date-text's current-clock.
(define (today-text) (date-string))

(define (note-title path)
  (define n (library-index-note path))
  (if n (index-note-title n) (let-values ([(_d name _m) (split-path path)]) (path->string name))))

(define (task-label t)
  (define text (string-trim (index-task-text t)))
  (if (index-task-keyword t) (format "~a ~a" (index-task-keyword t) text) text))

;; A group row's data is (group G); a task row's is (task PATH LINE).
(define (today-rows)
  (for/list ([g (in-list (today-groups (library-index-tasks #:state 'open) (today-text)))])
    (panel-row `(group ,(car g))
               (list (format "~a (~a)" (group-label (car g)) (length (cdr g))) "" "")
               `(group ,(car g))
               #:children (for/list ([t (in-list (cdr g))])
                            (define p (path->string* (index-task-path t)))
                            (panel-row `(task ,p ,(index-task-line t))
                                       (list (task-label t) (or (index-task-due t) "") (note-title p))
                                       `(task ,p ,(index-task-line t)))))))

(define (task-row? r) (and r (pair? (panel-row-data r)) (eq? (car (panel-row-data r)) 'task)))

;; Opens the task's note at its line and makes it current; returns the tab.
(define (open-task! path line)
  (define b (open-file! path))
  (set-current-buffer! b)
  (goto-line! line b)
  b)

;; Ticks the task (Markdown's Mark Done: a checkbox is checked, a heading keyword moves on) and saves.
(define (mark-task-done! path line)
  (open-task! path line)
  (run-command 'mark-done)
  (run-command 'save))

(define-panel today
  #:title "Today"
  #:place 'right
  #:view (panel-tree-view
          #:columns '("Task" "Due" "Note")
          #:rows today-rows
          #:empty "Nothing open. A line like \"- [ ] Call the client due 2026-12-21\" in any note shows up here."
          #:note (lambda ()
                   (cond [(null? (library-folder-paths)) "Add a Library folder to see its tasks."]
                         [(not (library-index-ready?)) "Still reading the Library\u2026"]
                         [else #f]))
          #:refresh-on '(library-index-changed library-changed setting-changed))
  #:actions (list (panel-action "Open" (lambda (r) (apply open-task! (cdr (panel-row-data r))))
                                #:default? #t #:when task-row?)
                  (panel-action "Mark Done" (lambda (r) (apply mark-task-done! (cdr (panel-row-data r))))
                                #:when task-row?)))

(define-command (show-today)
  #:title "Today"
  #:menu "View" #:menu-order 45
  #:icon "calendar"
  #:aliases ("agenda" "due today" "open tasks" "to-do list" "todo" "what is due" "overdue")
  #:category "Today"
  #:help "List every open task in your Library, by when it is due."
  #:doc "Open the Today panel: overdue tasks, tasks due today, in the next 7 days, later, and open tasks with no date."
  (set-panel-shown! 'today #t))

(define-command (hide-today)
  #:title "Hide Today"
  #:category "Today"
  #:help "Close the Today panel."
  #:when (lambda () (panel-shown? 'today))
  (set-panel-shown! 'today #f))
