#lang racket/base
;; Tasks: a task's life on its own line (docs/OUTLINE-FORMAT.md; the modern Org design's Phase 2). Complete,
;; Start, Cancel and Reopen move the task on the current line to another state, as the note's own workflow
;; reads it; completing a repeating task advances its dates on the same line instead (decision 4). Each
;; change is one line of the note, one undoable step, and one line appended to the activity log, an ordinary
;; Markdown note (`Activity.md` in the first Library folder), so two devices merge it by keeping every line:
;;
;;   - 2027-01-08 14:03 DONE [[Lease]] Call Bob ^lease-call
;;
;; The grammar and the state change itself are the Markdown library's (rackmac-markdown/outline.rkt, through
;; Markdown's door); this extension applies them to the tab and writes the log.
;;
;; Written as an outside author would: rackmac/api, Markdown's and the Library's doors, date-text and Racket's
;; own libraries (tests/tasks-test.rkt checks the imports).
(require racket/file racket/path racket/string
         "../api.rkt"                         ; an outside extension writes (require rackmac/api)
         "../date-text.rkt"                   ; ... (require rackmac/date-text)
         "markdown/api.rkt"                   ; ... (require rackmac/ext/markdown/api)
         "library/api.rkt")                   ; ... and (require rackmac/ext/library/api)

(provide activity-line activity-log-path change-current-task! log-activity!)

(declare-extension! #:name "Tasks" #:version "0.1" #:requires-api 1
                    #:doc "Complete, start, cancel and reopen the task on a line; repeats advance in place; every change is logged.")

(define-setting activity-log-name
  #:contract (lambda (v) (and (string? v) (regexp-match? #px"^[^/\\\\:*?\"<>|]+\\.md$" v)))
  #:default "Activity.md"
  #:doc "The file name of the activity log note, in the first Library folder: one line per task state change."
  #:category "Tasks"
  #:label "Activity log note")

;; ---- the log's line (pure) ---------------------------------------------------------------------------------

;; The word a log line gives a state: the keyword when the task has one, else the kind's built-in word.
(define (state-word kind keyword)
  (or keyword (case kind [(open) "OPEN"] [(in-progress) "DOING"] [(done) "DONE"] [(cancelled) "CANCELLED"])))

;; "- DATE HH:MM WORD [[Note]] title ^id" (docs/OUTLINE-FORMAT.md, section 8).
(define (activity-line date-time kind keyword note-title title id)
  (string-append "- " date-time " " (state-word kind keyword) " [[" note-title "]] " title
                 (if id (string-append " ^" id) "")))

;; ---- the log note ------------------------------------------------------------------------------------------

;; The log's path, or #f when there is no Library folder.
(define (activity-log-path)
  (define folders (library-folder-paths))
  (and (pair? folders) (path->string (build-path (car folders) (setting-ref 'activity-log-name)))))

(define log-start "# Activity\n\n")

(define (open-tab-for path)
  (define want (simplify-path (path->complete-path path)))
  (for/first ([b (in-list (all-buffers))]
              #:when (and (text-buffer? b) (buffer-path b)
                          (equal? (simplify-path (path->complete-path (buffer-path b))) want)))
    b))

;; Appends `line` to the log: into its tab when it is open (the person saves it, as any edit), else to the
;; file. Returns the log's path, or #f with no Library folder.
(define (log-activity! line)
  (define path (activity-log-path))
  (when path
    (define tab (open-tab-for path))
    (cond
      [tab
       (define end (buffer-length tab))
       (define before (if (zero? end) "" (buffer-substring (sub1 end) end tab)))
       (replace-range! end end (string-append (if (or (zero? end) (string=? before "\n")) "" "\n") line "\n") tab)]
      [else
       (define old (if (file-exists? path) (file->string path) log-start))
       (define sep (if (or (string=? old "") (string-suffix? old "\n")) "" "\n"))
       (call-with-atomic-output-file path (lambda (out _tmp) (write-string (string-append old sep line "\n") out)))]))
  path)

;; ---- the current line ----------------------------------------------------------------------------------------

(define (editable-note)
  (define b (current-buffer))
  (and b (text-buffer? b) (not (buffer-read-only-reason b)) b))

(define (note-title b)
  (define p (buffer-path b))
  (cond [(not p) "Untitled"]
        [(library-index-note p) => index-note-title]
        [else (path->string (path-replace-extension (file-name-from-path p) #""))]))

;; Moves the task on the current line to `kind`: one replacement of that line, then a log line. Returns the
;; change, or #f (no task on the line; a message says so).
(define (change-current-task! kind)
  (define b (editable-note))
  (define-values (s _e) (if b (buffer-selection b) (values 0 0)))
  (define line (and b (buffer-position->line s b)))
  ;; buffer lines count from 1, as the grammar's do
  (define c (and b (change-task-state (buffer-string b) line kind (date-string))))
  (cond
    [(not c) (message "There is no task on this line. A task is a line like \"- [ ] Call the client\".") #f]
    [else
     (define start (buffer-line-start line b))
     (define end (buffer-line-end line b))
     (replace-range! start end (task-change-new c) b)
     (log-activity! (activity-line (date-time-string) (task-change-kind c) (task-change-keyword c)
                                   (note-title b) (task-change-title c) (task-change-id c)))
     (message (if (task-change-repeated? c)
                  "Done. It repeats: its dates moved on."
                  (format "~a: ~a" (state-word (task-change-kind c) (task-change-keyword c)) (task-change-title c))))
     c]))

(define (on-task-line?) (and (editable-note) #t))

(define-command (complete-task)
  #:title "Complete Task"
  #:aliases ("done" "mark done" "finish task" "tick" "check off" "complete")
  #:category "Tasks"
  #:help "Mark the task on this line done; a repeating task moves on to its next date."
  #:doc "Mark the task on the current line done, as its note's workflow names done, and write `done` with today's date. A task with `every` stays open with its dates moved to the next one. One line is added to the activity log."
  #:when on-task-line?
  (change-current-task! 'done))

(define-command (start-task)
  #:title "Start Task"
  #:aliases ("in progress" "doing" "begin task" "working on")
  #:category "Tasks"
  #:help "Mark the task on this line in progress."
  #:doc "Mark the task on the current line in progress (`[/]`, or the workflow's first in-progress keyword). One line is added to the activity log."
  #:when on-task-line?
  (change-current-task! 'in-progress))

(define-command (cancel-task)
  #:title "Cancel Task"
  #:aliases ("drop task" "won't do" "cancelled")
  #:category "Tasks"
  #:help "Mark the task on this line cancelled."
  #:doc "Mark the task on the current line cancelled (`[-]`, or the workflow's first cancelled keyword) and write `done` with today's date; a repeat ends. One line is added to the activity log."
  #:when on-task-line?
  (change-current-task! 'cancelled))

(define-command (reopen-task)
  #:title "Reopen Task"
  #:aliases ("not done" "undo done" "open task")
  #:category "Tasks"
  #:help "Mark the task on this line open again."
  #:doc "Mark the task on the current line open again and remove its `done` date. One line is added to the activity log."
  #:when on-task-line?
  (change-current-task! 'open))

(define-command (open-activity-log)
  #:title "Open Activity Log"
  #:aliases ("activity" "task history" "what did I do")
  #:category "Tasks"
  #:help "Open the note that lists every task state change."
  (define path (activity-log-path))
  (cond
    [(not path) (message "Add a Library folder first: the activity log lives in it.")]
    [else
     (unless (file-exists? path) (display-to-file log-start path))
     (set-current-buffer! (open-file! path))]))

;; After Library and Markdown, whose doors it uses.
(module load-order racket/base (provide priority) (define priority 110))
