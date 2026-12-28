#lang rackmac/part
;; What is done to the task at the caret of a note (rackmac #899): done, in progress, cancelled, its day and its priority. The line changes as docs/OUTLINE-FORMAT.md says, by the
;; workflow of the note, and each is one step of Undo. The panel Today does the same to a task there, and keeps the log of both (rackmac-shell/note-tasks.rkt).
(require racket/list racket/string rackmac/days rackmac/editor rackmac/markdown rackmac/shell rackmac/text "editing.rkt")
(provide add-tasks!)

(define (add-tasks!)
  (define (add! name title help run order #:arguments [arguments '()] #:group [group 45])
    (register! 'command name (make-command name run #:title title #:help help #:applies in-writable-note? #:arguments arguments) #:scope here)
    (register! 'menu-item name (menu-item name 'format group order) #:scope here))
  ;; position: in the box that was clicked. Without it, it is the item at the caret.
  (add! 'mark-done "Mark &Done" "Checks the box of the task at the caret, with the day, or clears it. One that repeats moves on to its next day." mark-done 10 #:group 40
        #:arguments (list (make-argument 'position number-type #:optional? #t)))
  (add! 'start-task "&Start Task" "Marks the task at the caret as in progress." (lambda (ctx) (move! ctx (the-task ctx) 'in-progress "Start Task")) 10)
  (add! 'cancel-task "&Cancel Task" "Marks the task at the caret as cancelled, with the day." (lambda (ctx) (move! ctx (the-task ctx) 'cancelled "Cancel Task")) 20)
  (add! 'due-date "D&ue Date\u2026" "Says when the task at the caret is due, in words or as a date." set-due 30
        #:arguments (list (make-argument 'day day-type #:prompt "Due (tomorrow, Friday, in 2 weeks, Dec 21, none)" #:default due-now)))
  (add! 'priority "&Priority\u2026" "Says how much the task at the caret matters. In Today, what matters most comes first of each day." set-priority 40
        #:arguments (list (make-argument 'priority (one-of-type "priority" (append (map priority-title priorities) (list no-priority))) #:prompt "Priority")))
  (add! 'fix-task-line "Fi&x Task Line" "Puts a day and a priority where they count, at the end of the task at the caret, writes days as dates, and gives a ticked task its day." fix-line 50)
  (add! 'explain-task-line "E&xplain This Line" "Says how the task at the caret is read: its state, its days, and what it has from the headings above it." explain-line 60)
  (register! 'key-binding (key-chord "Mod+Shift+U") (invocation-template 'mark-done '()) #:scope here)
  (register! 'derived 'task-lines (derived marks-in 700) #:scope here #:doc "The lines of tasks that are nearly what somebody meant.")
  (register! 'text-decorations 'task-lines (lambda (record) (marks-among (hash-ref (document-record-derived record) 'task-lines #f))) #:scope here)
  (register! 'status-segment 'task-lines (status-segment said-of-line 'explain-task-line 24) #:scope here))

;; ---- the task at the caret --------------------------------------------------------------------------

(define (caret ctx) (first (or (context-selection ctx) '(0 0))))
(define (the-task ctx) (or (task-on (whole-text ctx) (caret ctx)) (error "There is no task at the caret. Checklist in the Format menu makes one.")))
(define (rewrite! ctx item new label) (change! ctx (line-edits item new) #:label label))
(define (move! ctx item kind label)
  (rewrite! ctx item (moved-to item kind) label)
  (run-named-command 'record-task-move ctx item kind))

;; An item without a box gets one. The second click of two selects something, and what is typed next must not take the box's place: the caret goes after the box.
(define (mark-done ctx position)
  (define at (or position (caret ctx)))
  (define item (task-on (whole-text ctx) at))
  (define box (and position (md:task-box-at (tree-in ctx) position)))
  (if item
      (move! ctx item (if (memq (kind-of item) '(open in-progress)) 'done 'open) "Mark Done")
      (change! ctx (md:toggle-task-edits (tree-in ctx) at) #:label "Mark Done"))
  (when box (select! ctx (cdr box) (cdr box))))
(define (kind-of item) (item-line-kind (outline-item-item item) (outline-item-workflow item)))

(define (due-now ctx)
  (define t (task-on (whole-text ctx) (caret ctx)))
  (or (and t (item-line-field-value (outline-item-item t) 'due)) ""))
(define (set-due ctx day) (set-field ctx 'due (due-from day) "Due Date"))

(define no-priority "None")
(define (priority-title p) (string-titlecase (symbol->string p)))
(define (set-priority ctx title) (set-field ctx 'priority (findf (lambda (p) (equal? title (priority-title p))) priorities) "Priority"))
;; value: #f takes the field away.
(define (set-field ctx name value label)
  (define item (the-task ctx))
  (define line (outline-item-item item))
  (rewrite! ctx item (if value (set-item-field line name value) (remove-item-field line name)) label))

;; ---- how a line is read -----------------------------------------------------------------------------

(define (fixed item) (fixed-task-line (outline-item-item item) (outline-item-workflow item) (today)))
(define (fix-line ctx)
  (define item (the-task ctx))
  (define new (fixed item))
  (if new (rewrite! ctx item new "Fix Task Line") (tell-person! "There is nothing to fix in this line." #:level 'info)))

(define (explain-line ctx)
  (define item (the-task ctx))
  (define front (findf md:front-matter? (md:document-children (tree-in ctx))))
  (define words (string-join (explained item (note-workflow (if front (md:front-matter-fields front) '())) (today)) "\n"))
  (run-named-command 'show-explanation ctx "How this line is read" words (and (near-miss item (today)) (fixed item) 'fix-task-line)))

;; A mark under what is nearly a day or a priority (rackmac #772).
(define mark (text-style #:underline 'wavy))
(define (marks-in value)
  (define text (rope->string (document-text value)))
  (define now (today))
  (decoration-set (for*/list ([t (in-list (if (regexp-match? #px"\\[[ /xX-]\\]|(?m:^ {0,3}#)" text) (outline-tasks text) '()))] [at (in-value (near-miss t now))] #:when at)
                    (style-range (car at) (cdr at) mark))))
(define (marks-among its) (if (decoration-set? its) (list its) '()))
(define (said-of-line ctx)
  (define at (and (in-writable-note? ctx) (caret ctx)))
  (and at (for/or ([its (in-list (marks-among (context-derived ctx 'task-lines)))]) (pair? (decorations-in its (max 0 (sub1 at)) (add1 at))))
       "This task may not be read as you mean it"))
