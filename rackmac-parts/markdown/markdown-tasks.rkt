#lang rackmac/part
(provide add-markdown-tasks!)
;; What is done to the task at the caret of a note (rackmac #899): done, in progress, cancelled, its day and its priority. The line changes as
;; docs/OUTLINE-FORMAT.md says, by the workflow of the note, and each is one step of Undo. note-tasks.rkt does the same to a task in the panel Today.
(require racket/list racket/string rackmac/editor rackmac/shell rackmac/text rackmac/days
         (prefix-in md: rackmac/markdown)
         (only-in rackmac/markdown document-children front-matter? front-matter-fields
                  outline-item-item outline-item-workflow item-line-kind item-line-field-value
                  set-item-field remove-item-field outline-tasks note-workflow priorities)
         "markdown-parse.rkt" "note.rkt")

(define here (in-kind 'markdown))
(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record))))
(define (view-now ctx) (view-of (signal-peek workspace-signal) (context-view ctx)))
(define (caret ctx) (sel-range-from (selection-main (or (view-state-selection (view-now ctx)) (selection-cursor 0)))))
(define (task-of ctx [place (caret ctx)]) (task-on (rope->string (document-text (context-value ctx))) place))

(define (change! ctx item new label)
  (define edits (line-edits item new))
  (unless (null? edits) (edit-note! ctx edits #:label label)))
(define (move! ctx item kind label)
  (define source (document-record-source (context-record ctx)))
  (change! ctx item (moved-to item kind) label)
  (call-soon (lambda () (task-moved! (and (path? source) source) item kind))))
(define (the-task ctx) (or (task-of ctx) (error "There is no task at the caret. Checklist in the Format menu makes one.")))

;; position: in the box that was clicked. Without it, it is the item at the caret; an item without a box gets one. The second click of two selects something, and
;; what is typed next must not take the box's place: the caret goes after the box.
(define priority-words (append (map symbol->string priorities) '("none")))
(define task-priority-type (one-of-type "priority" priority-words))

(define (add-markdown-tasks!)
(define (mark-done ctx position)
  (let ([item (task-of ctx (or position (caret ctx)))] [box (and position (md:task-box-at (parsed (context-value ctx)) position))])
    (cond
      [item (define kind (item-line-kind (outline-item-item item) (outline-item-workflow item)))
            (move! ctx item (if (memq kind '(open in-progress)) 'done 'open) "Mark Done")]
      [else (define edits (md:toggle-task-edits (parsed (context-value ctx)) (or position (caret ctx))))
            (unless (null? edits) (edit-note! ctx (for/list ([e (in-list edits)]) (list (md:edit-start e) (md:edit-end e) (md:edit-text e))) #:label "Mark Done"))])
    (when box (arrange! (view-change (context-view ctx) (with-view (view-now ctx) #:selection (selection-cursor (cdr box))))))))
(register! 'command 'mark-done
           (make-command 'mark-done mark-done #:title "Mark &Done" #:help "Checks the box of the task at the caret, with the day, or clears it. One that repeats moves on to its next day."
                         #:applies in-note? #:arguments (list (make-argument 'position number-type #:optional? #t)) #:repeatable? #t)
           #:scope here #:doc "Checks the box of the task at the caret, with the day, or clears it. One that repeats moves on to its next day.")
(define (start-task ctx)
  (move! ctx (the-task ctx) 'in-progress "Start Task"))
(register! 'command 'start-task
           (make-command 'start-task start-task #:title "&Start Task" #:help "Marks the task at the caret as in progress."
                         #:applies in-note? #:arguments '() #:repeatable? #t)
           #:scope here #:doc "Marks the task at the caret as in progress.")
(define (cancel-task ctx)
  (move! ctx (the-task ctx) 'cancelled "Cancel Task"))
(register! 'command 'cancel-task
           (make-command 'cancel-task cancel-task #:title "&Cancel Task" #:help "Marks the task at the caret as cancelled, with the day."
                         #:applies in-note? #:arguments '() #:repeatable? #t)
           #:scope here #:doc "Marks the task at the caret as cancelled, with the day.")

(define (fix-task-line ctx)
  (let* ([item (the-task ctx)] [new (fixed-task-line (outline-item-item item) (outline-item-workflow item) (today))])
    (if new
        (change! ctx item new "Fix Task Line")
        (arrange! (message-change (make-message "There is nothing to fix in this line."))))))
(register! 'command 'fix-task-line
           (make-command 'fix-task-line fix-task-line #:title "Fi&x Task Line" #:help "Puts a day and a priority where they count, at the end of the task at the caret, writes days as dates, and gives a ticked task its day."
                         #:applies in-note? #:arguments '() #:repeatable? #t)
           #:scope here #:doc "Puts a day and a priority where they count, at the end of the task at the caret, writes days as dates, and gives a ticked task its day.")

;; How a line was read, and a mark under what is nearly a day or a priority (task-explained.rkt, rackmac #772).
(define (note-words ctx)
  (define front (findf front-matter? (document-children (parsed (context-value ctx)))))
  (note-workflow (if front (front-matter-fields front) '())))
(define (explain-task-line ctx)
  (let* ([item (the-task ctx)] [words (explained item (note-words ctx) (today))] [view (context-view ctx)] [fixes? (and (near-miss item (today)) (fixed-task-line (outline-item-item item) (outline-item-workflow item) (today)) #t)])
    (call-soon (lambda ()
                 (ask-choice #f "How this line is read" (if fixes? '("Fix Task Line" "OK") '("OK"))
                             (lambda (answer) (when (and fixes? (eqv? answer 0)) (run-from-window! view 'fix-task-line)))
                             #:detail (string-join words "\n") #:default (if fixes? 1 0))))))
(register! 'command 'explain-task-line
           (make-command 'explain-task-line explain-task-line #:title "E&xplain This Line" #:help "Says how the task at the caret is read: its state, its days, and what it has from the headings above it."
                         #:applies in-note? #:arguments '() #:repeatable? #t)
           #:scope here #:doc "Says how the task at the caret is read: its state, its days, and what it has from the headings above it.")
(define mark (text-style #:underline 'wavy))
(define (marks-in value)
  (define text (rope->string (document-text value)))
  (define now (today))
  (decoration-set (for*/list ([t (in-list (if (regexp-match? #px"\\[[ /xX-]\\]|(?m:^ {0,3}#)" text) (outline-tasks text) '()))] [at (in-value (near-miss t now))] #:when at) (style-range (car at) (cdr at) mark))))
(define (marks-of record) (let ([its (hash-ref (document-record-derived record) 'task-lines #f)]) (and (decoration-set? its) its)))
(void
 (register! 'derived 'task-lines (derived marks-in 700) #:scope here #:doc "The lines of tasks that are nearly what somebody meant.")
 (register! 'text-decorations 'task-lines (lambda (record) (let ([its (marks-of record)]) (if its (list its) '()))) #:scope here)
 (register! 'status-segment 'task-lines
            (status-segment (lambda (ctx)
                              (define its (and (in-note? ctx) (marks-of (context-record ctx))))
                              (define at (and its (caret ctx)))
                              (and its (pair? (decorations-in its (max 0 (sub1 at)) (add1 at))) "This task may not be read as you mean it"))
                            'explain-task-line 24)
            #:scope here))

(define (due-now ctx) (or (let ([t (and (in-note? ctx) (task-of ctx))]) (and t (item-line-field-value (outline-item-item t) 'due))) ""))
(define (due-date ctx day)
  (let* ([item (the-task ctx)] [l (outline-item-item item)] [due (due-from day)])
    (change! ctx item (if due (set-item-field l 'due due) (remove-item-field l 'due)) "Due Date")))
(register! 'command 'due-date
           (make-command 'due-date due-date #:title "D&ue Date\u2026" #:help "Says when the task at the caret is due, in words or as a date."
                         #:applies in-note? #:arguments (list (make-argument 'day day-type #:prompt "Due (tomorrow, Friday, in 2 weeks, Dec 21, none)" #:default due-now)) #:repeatable? #t)
           #:scope here #:doc "Says when the task at the caret is due, in words or as a date.")

(define (priority ctx priority)
  (let* ([item (the-task ctx)] [l (outline-item-item item)] [word (and (not (string=? priority "none")) (string->symbol priority))])
    (change! ctx item (if word (set-item-field l 'priority word) (remove-item-field l 'priority)) "Priority")))
(register! 'command 'priority
           (make-command 'priority priority #:title "&Priority\u2026" #:help "Says how much the task at the caret matters. In Today, what matters most comes first of each day."
                         #:applies in-note? #:arguments (list (make-argument 'priority task-priority-type #:prompt "Priority")) #:repeatable? #t)
           #:scope here #:doc "Says how much the task at the caret matters. In Today, what matters most comes first of each day.")

(for ([item (in-list '((mark-done 40 10) (start-task 45 10) (cancel-task 45 20) (due-date 45 30) (priority 45 40) (fix-task-line 45 50) (explain-task-line 45 60)))])
  (void (register! 'menu-item (first item) (menu-item (first item) 'format (second item) (third item)) #:scope here)))
(void (register! 'key-binding (key-chord "Mod+Shift+U") (invocation-template 'mark-done '()) #:scope here)))
