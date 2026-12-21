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
         open-task! mark-task-done!
         parse-natural-date set-due-text)

(declare-extension! #:name "Today" #:version "0.1" #:requires-api 1
                    #:doc "Every open task in the Library, by when it is due.")

;; ---- grouping (pure) --------------------------------------------------------------------------

;; The groups, in the order shown.
(define group-order '(overdue today week soon later none))
(define (group-label g)
  (case g
    [(overdue) "Overdue"] [(today) "Today"] [(week) "Next 7 days"] [(soon) "Coming up"] [(later) "Later"]
    [(none) "No date"]))

;; The date `days` after `today` ("YYYY-MM-DD"), by the calendar (noon avoids daylight-saving edges).
(define (date-after today days)
  (define parts (map string->number (string-split today "-")))
  (define noon (find-seconds 0 0 12 (caddr parts) (cadr parts) (car parts)))
  (date-string (+ noon (* days 86400))))

;; tasks: index-task values. today: "YYYY-MM-DD". Returns (listof (cons group tasks)), only the groups
;; that have tasks, in group-order; within a group by due date, then priority (`!1` first, none last), then
;; note, then line. A task past the next 7 days whose `warn` reaches today is Coming up (docs/OUTLINE-FORMAT.md).
(define (today-groups tasks today)
  (define week-end (date-after today 7))
  (define (group-of t)
    (define due (index-task-due t))
    (define warn (index-task-warn t))
    (cond [(not due) 'none]
          [(string<? due today) 'overdue]
          [(string=? due today) 'today]
          [(string<=? due week-end) 'week]
          [(and warn (string<=? (date-after due (- warn)) today)) 'soon]
          [else 'later]))
  (define (before? a b)
    (define da (or (index-task-due a) "")) (define db (or (index-task-due b) ""))
    (define pa (or (index-task-priority a) 6)) (define pb (or (index-task-priority b) 6))
    (cond [(not (string=? da db)) (string<? da db)]
          [(not (= pa pb)) (< pa pb)]
          [(not (equal? (index-task-path a) (index-task-path b)))
           (string<? (path->string* (index-task-path a)) (path->string* (index-task-path b)))]
          [else (< (index-task-line a) (index-task-line b))]))
  (define groups
    (for/fold ([h (hasheq)]) ([t (in-list tasks)])
      (hash-update h (group-of t) (lambda (ts) (cons t ts)) '())))
  (for/list ([g (in-list group-order)] #:when (hash-ref groups g #f))
    (cons g (sort (hash-ref groups g) before?))))

(define (path->string* p) (if (path? p) (path->string p) p))

;; ---- dates in words (pure) ------------------------------------------------------------------------
;; "tomorrow", "next Friday", "in 2 weeks", "Dec 21": what a person types where a date is asked for, as
;; "YYYY-MM-DD" relative to `today`, or #f. Slash dates (12/11) are refused: they read differently in
;; different countries.

(define weekdays '("sunday" "monday" "tuesday" "wednesday" "thursday" "friday" "saturday"))
(define months '("january" "february" "march" "april" "may" "june" "july" "august" "september" "october"
                 "november" "december"))

;; A day or month name, whole or cut to three letters or more: its index, or #f.
(define (name-index word names)
  (and (>= (string-length word) 3)
       (for/first ([n (in-list names)] [i (in-naturals)] #:when (string-prefix? n word)) i)))

(define (ymd today) (map string->number (string-split today "-")))
(define (ymd->string y m d) (format "~a-~a-~a" y (pad m) (pad d)))
(define (pad n) (if (< n 10) (format "0~a" n) (number->string n)))
(define (weekday-of today)
  (define parts (ymd today))
  (date-week-day (seconds->date (find-seconds 0 0 12 (caddr parts) (cadr parts) (car parts)))))
(define (days-in-month y m)
  (case m [(4 6 9 11) 30] [(2) (if (and (zero? (modulo y 4)) (or (not (zero? (modulo y 100))) (zero? (modulo y 400)))) 29 28)] [else 31]))
(define (valid-date? y m d) (and (<= 1 m 12) (<= 1 d (days-in-month y m))))
(define (add-months today n)
  (define-values (y m d) (apply values (ymd today)))
  (define total (+ (* y 12) (sub1 m) n))
  (define y* (quotient total 12)) (define m* (add1 (remainder total 12)))
  (ymd->string y* m* (min d (days-in-month y* m*))))

(define (parse-natural-date text today)
  (define t (string-downcase (string-normalize-spaces (string-trim text))))
  (define words (string-split t))
  (define (unit-days u n)
    (cond [(regexp-match? #px"^days?$" u) (date-after today n)]
          [(regexp-match? #px"^weeks?$" u) (date-after today (* 7 n))]
          [(regexp-match? #px"^months?$" u) (add-months today n)]
          [else #f]))
  (cond
    [(regexp-match #px"^(\\d{4})-(\\d{2})-(\\d{2})$" t)
     => (lambda (m) (define-values (y mo d) (apply values (map string->number (cdr m))))
          (and (valid-date? y mo d) t))]
    [(member t '("today" "now")) today]
    [(string=? t "tomorrow") (date-after today 1)]
    [(string=? t "yesterday") (date-after today -1)]
    [(string=? t "next week") (date-after today 7)]
    [(string=? t "next month") (add-months today 1)]
    [(member t '("end of month" "end of the month" "eom"))
     (define-values (y m d) (apply values (ymd today)))
     (ymd->string y m (days-in-month y m))]
    [(regexp-match #px"^in (\\d+) (\\w+)$" t)
     => (lambda (m) (unit-days (caddr m) (string->number (cadr m))))]
    [(regexp-match #px"^(\\d+) (\\w+) from (?:now|today)$" t)
     => (lambda (m) (unit-days (caddr m) (string->number (cadr m))))]
    ;; a weekday: the next one after today ("friday", "this friday"); "next friday" is the same day
    ;; (as most calendars read it when today is not Friday) and a week on when today is Friday
    [(and (<= 1 (length words) 2) (member (car words) '("this" "next" "on")) (= (length words) 2)
          (name-index (cadr words) weekdays))
     => (lambda (wd) (date-after today (let ([d (modulo (- wd (weekday-of today)) 7)]) (if (zero? d) 7 d))))]
    [(and (= (length words) 1) (name-index (car words) weekdays))
     => (lambda (wd) (date-after today (let ([d (modulo (- wd (weekday-of today)) 7)]) (if (zero? d) 7 d))))]
    ;; a month and a day, either way round, with an optional year: "Dec 21", "21 December 2027", "December 21, 2027"
    [(or (regexp-match #px"^([a-z]+)\\.? (\\d{1,2})(?:st|nd|rd|th)?,? ?(\\d{4})?$" t)
         (regexp-match #px"^(\\d{1,2})(?:st|nd|rd|th)? (?:of )?([a-z]+)\\.?,? ?(\\d{4})?$" t))
     => (lambda (m)
          (define month-first? (regexp-match? #px"^[a-z]" t))
          (define mi (name-index (if month-first? (cadr m) (caddr m)) months))
          (define d (string->number (if month-first? (caddr m) (cadr m))))
          (define-values (ty tm td) (apply values (ymd today)))
          (and mi
               (let* ([mo (add1 mi)]
                      [y (cond [(cadddr m) (string->number (cadddr m))]
                               ;; no year: this year, or next year when that day has passed
                               [(or (< mo tm) (and (= mo tm) (< d td))) (add1 ty)]
                               [else ty])])
                 (and (valid-date? y mo d) (ymd->string y mo d)))))]
    [else #f]))

;; The line `line` with its due date set to `date`: an existing `due YYYY-MM-DD` is replaced, else
;; " due DATE" is added at the end. Pure.
(define (set-due-text line date)
  (if (regexp-match? #px"(?i:\\bdue \\d{4}-\\d{2}-\\d{2})" line)
      (regexp-replace #px"(?i:\\b(due) \\d{4}-\\d{2}-\\d{2})" line (string-append "\\1 " date))
      (string-append (regexp-replace #px"[ \t]+$" line "") " due " date)))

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
;; Open and in-progress tasks, less those whose `start` date is still ahead (Org's SCHEDULED).
(define (today-rows)
  (for/list ([g (in-list (today-groups (library-index-tasks #:state '(open in-progress) #:started-by (today-text))
                                       (today-text)))])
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

;; Completes the task and saves: Tasks' Complete Task (the note's workflow, repeats, the activity log) when
;; Tasks is loaded, else Markdown's Mark Done (a checkbox is checked).
(define (mark-task-done! path line)
  (open-task! path line)
  (run-command (if (find-command 'complete-task) 'complete-task 'mark-done))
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

(define-command (set-due-date [when (ask-text "Due (for example: tomorrow, next Friday, in 2 weeks, Dec 21)")])
  #:title "Set Due Date…"
  #:aliases ("due date" "deadline" "set deadline" "due" "schedule task")
  #:category "Today"
  #:help "Give the task on this line a due date, typed in words or as a date."
  #:doc "Ask for a date in words (today, tomorrow, Friday, next Friday, in 3 days, in 2 weeks, end of month, Dec 21) or as 2026-12-21, and write it on the current line as `due 2026-12-21`, replacing a due date already there. The task then shows in Today under that date."
  #:when (lambda () (let ([b (current-buffer)]) (and b (text-buffer? b) (not (buffer-read-only-reason b)))))
  (define b (current-buffer))
  (define date (and when (parse-natural-date when (today-text))))
  (cond
    [(not when) (void)]
    [(not date) (message "Rackmac did not understand \"~a\" as a date. Try tomorrow, Friday, in 2 weeks or 2026-12-21." when)]
    [else
     (define-values (s e) (buffer-selection b))
     (define line (buffer-position->line s b))
     (define start (buffer-line-start line b))
     (define end (buffer-line-end line b))
     (define new (set-due-text (buffer-substring start end b) date))
     (replace-range! start end new b)
     (set-buffer-selection! (+ start (string-length new)) (+ start (string-length new)) b)
     (message "Due ~a" date)]))

(define-command (hide-today)
  #:title "Hide Today"
  #:category "Today"
  #:help "Close the Today panel."
  #:when (lambda () (panel-shown? 'today))
  (set-panel-shown! 'today #f))
