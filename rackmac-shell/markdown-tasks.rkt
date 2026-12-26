#lang racket/base
(provide add-markdown-tasks!)
;; What is done to the task at the caret of a note (rackmac #899): done, in progress, cancelled, its day and its priority. The line changes as
;; docs/OUTLINE-FORMAT.md says, by the workflow of the note, and each is one step of Undo. note-tasks.rkt does the same to a task in the panel Today.
(require racket/list racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon) (only-in "../rally/rally/editor.rkt" decoration-set decoration-set? decorations-in rope->string style-range text-style sel-range-from selection-cursor selection-main)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: (only-in "../rackmac-markdown/main.rkt" edit-end edit-start edit-text task-box-at toggle-task-edits)) (only-in "../rackmac-markdown/main.rkt" document-children front-matter? front-matter-fields) "../rackmac-markdown/outline.rkt"
         (only-in "commands.rkt" edit-document! read-only-document?) "date-words.rkt" (only-in "days.rkt" day-type) "derived.rkt" "entries.rkt" "menus.rkt" "note-tasks.rkt" (only-in "status.rkt") "task-explained.rkt" "workspace.rkt" "markdown-parse.rkt")

(define here (in-kind 'markdown))
(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record))))
(define (view-now ctx) (view-of (context-workspace ctx) (context-view ctx)))
(define (caret ctx) (sel-range-from (selection-main (or (view-state-selection (view-now ctx)) (selection-cursor 0)))))
(define (task-of ctx [place (caret ctx)]) (task-on (rope->string (document-text (context-value ctx))) place))

(define (change! ctx item new label)
  (define edits (line-edits item new))
  (unless (null? edits) (edit-document! ctx edits #:label label)))
(define (move! ctx item kind label)
  (define source (document-record-source (context-record ctx)))
  (change! ctx item (moved-to item kind) label)
  (call-soon (lambda () (task-moved! (and (path? source) source) item kind))))
(define (the-task ctx) (or (task-of ctx) (raise-user-error "There is no task at the caret. Checklist in the Format menu makes one.")))

;; position: in the box that was clicked. Without it, it is the item at the caret; an item without a box gets one. The second click of two selects something, and
;; what is typed next must not take the box's place: the caret goes after the box.
(struct task-priority (word)
  #:transparent
  #:methods gen:presentable
  [(define (present-title p) (if (task-priority-word p) (string-titlecase (symbol->string (task-priority-word p))) "None"))
   (define (present-text p) (if (task-priority-word p) (symbol->string (task-priority-word p)) "none"))])
(define all-priorities (append (map task-priority priorities) (list (task-priority #f))))
(define-presentation-type task-priority
  #:contract task-priority? #:noun "priority" #:examples (list (first all-priorities)) #:candidates (lambda (_ctx) all-priorities)
  #:doc "How much a task matters.")

(define (add-markdown-tasks!)
(define-command (mark-done [position number-type #:optional])
  #:title "Mark &Done" #:help "Checks the box of the task at the caret, with the day, or clears it. One that repeats moves on to its next day." #:applies in-note? #:scope here
  (let ([item (task-of ctx (or position (caret ctx)))] [box (and position (md:task-box-at (parsed (context-value ctx)) position))])
    (cond
      [item (define kind (item-line-kind (outline-item-item item) (outline-item-workflow item)))
            (move! ctx item (if (memq kind '(open in-progress)) 'done 'open) "Mark Done")]
      [else (define edits (md:toggle-task-edits (parsed (context-value ctx)) (or position (caret ctx))))
            (unless (null? edits) (edit-document! ctx (for/list ([e (in-list edits)]) (list (md:edit-start e) (md:edit-end e) (md:edit-text e))) #:label "Mark Done"))])
    (when box (arrange! (view-change (context-view ctx) (with-view (view-now ctx) #:selection (selection-cursor (cdr box))))))))
(define-command (start-task)
  #:title "&Start Task" #:help "Marks the task at the caret as in progress." #:applies in-note? #:scope here
  (move! ctx (the-task ctx) 'in-progress "Start Task"))
(define-command (cancel-task)
  #:title "&Cancel Task" #:help "Marks the task at the caret as cancelled, with the day." #:applies in-note? #:scope here
  (move! ctx (the-task ctx) 'cancelled "Cancel Task"))

(define-command (fix-task-line)
  #:title "Fi&x Task Line" #:help "Puts a day and a priority where they count, at the end of the task at the caret, writes days as dates, and gives a ticked task its day." #:applies in-note? #:scope here
  (let* ([item (the-task ctx)] [new (fixed-task-line (outline-item-item item) (outline-item-workflow item) (today))])
    (if new
        (change! ctx item new "Fix Task Line")
        (arrange! (message-change (make-message "There is nothing to fix in this line."))))))

;; How a line was read, and a mark under what is nearly a day or a priority (task-explained.rkt, rackmac #772).
(define (note-words ctx)
  (define front (findf front-matter? (document-children (parsed (context-value ctx)))))
  (note-workflow (if front (front-matter-fields front) '())))
(define-command (explain-task-line)
  #:title "E&xplain This Line" #:help "Says how the task at the caret is read: its state, its days, and what it has from the headings above it." #:applies in-note? #:scope here
  (let* ([item (the-task ctx)] [words (explained item (note-words ctx) (today))] [view (context-view ctx)] [fixes? (and (near-miss item (today)) (fixed-task-line (outline-item-item item) (outline-item-workflow item) (today)) #t)])
    (call-soon (lambda ()
                 (ask-choice #f "How this line is read" (if fixes? '("Fix Task Line" "OK") '("OK"))
                             (lambda (answer) (when (and fixes? (eqv? answer 0)) (run-from-window! view 'fix-task-line)))
                             #:detail (string-join words "\n") #:default (if fixes? 1 0))))))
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
(define-command (due-date [day day-type #:prompt "Due (tomorrow, Friday, in 2 weeks, Dec 21, none)" #:default due-now])
  #:title "D&ue Date\u2026" #:help "Says when the task at the caret is due, in words or as a date." #:applies in-note? #:scope here
  (let* ([item (the-task ctx)] [l (outline-item-item item)] [due (due-from day)])
    (change! ctx item (if due (set-item-field l 'due due) (remove-item-field l 'due)) "Due Date")))

(define-command (priority [priority task-priority-type #:prompt "Priority"])
  #:title "&Priority\u2026" #:help "Says how much the task at the caret matters. In Today, what matters most comes first of each day." #:applies in-note? #:scope here
  (let* ([item (the-task ctx)] [l (outline-item-item item)] [word (task-priority-word priority)])
    (change! ctx item (if word (set-item-field l 'priority word) (remove-item-field l 'priority)) "Priority")))

(for ([item (in-list '((mark-done 40 10) (start-task 45 10) (cancel-task 45 20) (due-date 45 30) (priority 45 40) (fix-task-line 45 50) (explain-task-line 45 60)))])
  (void (register! 'menu-item (first item) (menu-item (first item) 'format (second item) (third item)) #:scope here)))
(void (register! 'key-binding (key-chord "Mod+Shift+U") (invocation-template 'mark-done '()) #:scope here)))
