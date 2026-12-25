#lang racket/base
;; The tasks in all the notes of the person's folders (rackmac #899): the panel Today, what is done to a task there, the note that a line is captured into, and
;; the log of what was done. What a line means is docs/OUTLINE-FORMAT.md's to say, and rackmac-markdown/outline.rkt reads it. The commands for the
;; task at the caret are in kinds/markdown-tasks.rkt.
;;
;; How the tasks are arranged says the service `today`, whose provider is a part. It is given each task as an open-task (entries.rkt), and the value of a row
;; of its answer is the number of a task, from 0.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon signal signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/editor.rkt" selection-cursor)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-write! folder-file) (only-in "../rackmac-kernel/part/text.rkt" document?)
         "../rackmac-markdown/outline.rkt"
         "date-words.rkt" (only-in "days.rkt" day-type no-day? not-a-day) "entries.rkt" "files.rkt" "folders.rkt" "keys.rkt" "menus.rkt" (only-in "note-calendar.rkt" calendar-rows) "note-changes.rkt" "note-texts.rkt" "note-waits.rkt" "panel.rkt" "registry-changes.rkt" "workspace.rkt")
(provide task-in capture open-the-task finish-the-task start-the-task cancel-the-task move-the-task
         (contract-out
          [task-on (-> string? exact-nonnegative-integer? (or/c #f outline-item?))]        ; the one whose line has this place of the text
          ;; The edits that make the line of an item another one, no more than what is different.
          [line-edits (-> outline-item? item-line? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]
          [moved-to (-> outline-item? kind/c item-line?)]
          ;; Writes in the log that the task was moved, and says when one that repeats is due again. path: its note's, or #f.
          [task-moved! (-> (or/c #f path?) outline-item? kind/c void?)]
          [due-from (-> string? (or/c #f date/c))]))         ; from what a person typed; #f for none. It raises for what is no day.

;; ---- a task's line --------------------------------------------------------------------------------------

(define (task-on text place)
  (define line (add1 (for/sum ([c (in-string text 0 (min place (string-length text)))]) (if (char=? c #\newline) 1 0))))
  (findf (lambda (t) (= (outline-item-line t) line)) (outline-tasks text)))

(define (line-edits item new)
  (define (pieces l)
    (define head (item-line-prefix l))
    (define word (string-append (or (item-line-keyword l) "") (item-line-keyword-gap l)))
    (list head word (substring (item-line->string l) (+ (string-length head) (string-length word)))))
  (define-values (edits _end)
    (for/fold ([edits '()] [at (outline-item-pos item)]) ([a (in-list (pieces (outline-item-item item)))] [b (in-list (pieces new))])
      (values (if (string=? a b) edits (cons (what-differs at a b) edits)) (+ at (string-length a)))))
  (reverse edits))
(define (what-differs at a b)
  (define shorter (min (string-length a) (string-length b)))
  (define (same most at-a at-b) (or (for/first ([i (in-range most)] #:unless (char=? (string-ref a (at-a i)) (string-ref b (at-b i)))) i) most))
  (define before (same shorter values values))
  (define after (same (- shorter before) (lambda (i) (- (string-length a) i 1)) (lambda (i) (- (string-length b) i 1))))
  (list (+ at before) (+ at (- (string-length a) after)) (substring b before (- (string-length b) after))))

(define (moved-to item kind)
  (define-values (new _again?) (transition-item-line (outline-item-item item) (outline-item-workflow item) kind (today)))
  new)

(define (due-from words)
  (cond [(no-day? words) #f]
        [(day-from-words words (today))]
        [else (raise-user-error (not-a-day words))]))

;; ---- the log ------------------------------------------------------------------------------------------

(void
 (register! 'setting 'tasks.log (make-setting-spec 'tasks.log boolean? #t #:doc "Whether what is done to tasks is written in the note Activity."))
 (register! 'settings-item 'tasks.log
            (settings-item "Keep a log of tasks" "Writes a line in the note Activity, in your first folder of notes, for each task that is done, started or cancelled." "Notes" 10 'switch)))

(define (task-moved! path item kind)
  (define-values (new again?) (transition-item-line (outline-item-item item) (outline-item-workflow item) kind (today)))
  (define title (item-line-title-text new))
  (define-values (folder _way) (if path (added-folder-of path) (values #f #f)))
  (when (and folder (setting-ref 'tasks.log (context-scope (make-context (signal-peek workspace-signal) #:source 'menu))))
    (define word (or (and (not again?) (item-line-keyword new))
                     (and again? (item-line-keyword new) (workflow-first (outline-item-workflow item) 'done))
                     (case kind [(open) "OPEN"] [(in-progress) "DOING"] [(done) "DONE"] [else "CANCELLED"])))
    (define id (item-line-field-value new 'id))
    (define line (format "- ~a ~a ~a [[~a]] ~a~a" (today) (clock-time) word (stem-of path) title (if id (string-append " ^" id) "")))
    (try! "The log of tasks was not written" (lambda () (add-line! "Activity.md" "# Activity\n\n" line))))
  (when again?
    (define day (item-line-field-value new 'due))
    (when day (say! (format "\u201C~a\u201D is due again: ~a." title (day-in-words day (today)))))))
(define (stem-of path) (regexp-replace #rx"[.][^.]*$" (name-of path) ""))
(define (say! words) (change-workspace! (message-change (make-message words))))

;; At the end of a note of the first folder, which is made when it is not there.
(define (add-line! name start line)
  (define path (build-path (first-notes-folder) name))
  (cond
    [(or (open-text path) (file-exists? path))
     (define text (text-now path))
     (define end (string-length text))
     (define break (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
     (change-note! (note-change path text (list (list end end (string-append (if (regexp-match? #rx"(?:^|\n)$" text) "" break) line break)))))]
    [else (call-with-writing path (lambda (g way) (file-write! (folder-file g way) (string->bytes/utf-8 (string-append start line "\n")))))]))

;; ---- Capture --------------------------------------------------------------------------------------------

(define-command (capture [words string-type #:prompt "Add to your Inbox"])
  #:title "&Capture\u2026" #:repeatable? #f
  #:help "Adds a line to the note Inbox in your first folder of notes, as a task, wherever you are. \"due Friday\" at its end says when."
  (let ([typed (string-normalize-spaces words)])
    (unless (any-notes-folder?) (raise-user-error "There is no folder of notes yet. Choose File > Add Notes Folder."))
    (when (string=? typed "") (raise-user-error "Type what to remember."))
    (define line (string-append "- [ ] " typed))
    (try! "It was not added to your Inbox"
          (lambda ()
            (add-line! "Inbox.md" "# Inbox\n\n" (or (due-in-numbers line (today)) line))
            (say! (format "Added to Inbox: ~a" typed))))))

;; ---- the tasks of all notes -----------------------------------------------------------------------------

;; file: a grant to read the note. line: its text, and at which line of the note it was, from 1.
(struct note-task (file number line title)
  #:transparent
  #:methods gen:presentable [(define (present-title t) (note-task-title t)) (define (present-text t) (note-task-title t))])
(define (task-in file item)       ; of a note that this grant reads, the task that an outline-item is; #f for what is no task
  (define l (outline-item-item item))
  (and (item-line-kind l (outline-item-workflow item)) (note-task file (outline-item-line item) (item-line->string l) (item-line-title-text l))))
(define-presentation-type note-task
  #:contract (lambda (v) (and (note-task? v) (grant-live? (note-task-file v)))) #:noun "task" #:default 'open-the-task
  #:doc "A task in a note of the person's folders.")
(define (path-of t) (string->path (cadr (grant-request (note-task-file t)))))

(define slot-doc "Says how the open tasks of all notes are shown in the panel Today.")
(void
 (register! 'service-slot 'today
            (make-service-slot 'today (-> (listof open-task?) (listof panel-item?)) #f #:deadline 200 #:doc slot-doc)
            #:doc slot-doc)
 (register! 'setting 'services.today (make-setting-spec 'services.today symbol? 'default #:doc "Which provider the service today uses.")))

(define (as-given n item now waits)
  (define l (outline-item-item item))
  (define (days name) (let ([day (item-line-field-value l name)]) (and day (date-diff now day))))
  (define due (item-line-field-value l 'due))
  (define warn (let ([w (item-line-field-value l 'warn)]) (and w (positive? (duration-days w)) w)))    ; hours and minutes are for a reminder
  (open-task (item-line-title-text l) (stem-of (note-text-path n)) (and due (day-in-words due now)) (days 'due) (and warn (duration-days warn)) (days 'start)
             (item-line-field-value l 'priority) (item-line-kind l (outline-item-workflow item)) (waits (note-text-path n) item)))

;; What was found last: (list day note-tasks open-tasks left-out), or #f before that.
(define found (signal #f #:equal? eq?))
(define wanted #f)               ; what the rows are, or will be, the answer to
(define looking? #f)
(define pause 0.5)               ; seconds without a change before all are looked through again

(define (look!)
  (define question wanted)
  (define now (today))
  (define (tasks-of notes left-out)
    (define all (for*/list ([n (in-list notes)] [t (in-list (note-text-tasks n))]) (cons n t)))
    (define waits (waiting (notes-index notes left-out) (for/list ([n (in-list notes)]) (cons (note-text-path n) (note-text-tasks n)))))
    (list now
          (for/list ([p (in-list all)]) (let ([l (outline-item-item (cdr p))]) (note-task (note-text-file (car p)) (outline-item-line (cdr p)) (item-line->string l) (item-line-title-text l))))
          (for/list ([p (in-list all)]) (as-given (car p) (cdr p) now waits))
          (length left-out)))
  (define (done answer)
    (signal-set! found answer)
    (if (equal? question wanted) (set! looking? #f) (look-soon!)))
  (call-with-notes! (lambda (files) (with-note-texts! files tasks-of done))))
(define (look-soon!)
  (void (spawn-task #:name 'wait-for-tasks
          (lambda (_w)
            (let wait ([question wanted]) (sleep pause) (unless (equal? question wanted) (wait wanted)))
            (call-soon look!)))))

(define provider (following (lambda (chain) (provider-of 'today chain)) active-view))
(define last-rows (list #f #f '()))      ; what was found and the provider that the rows are for, and the rows
(define (today-rows ctx) (append (calendar-rows) (task-rows ctx)))
(define (task-rows ctx)
  (define texts
    (for/hash ([(number r) (in-hash (workspace-documents (context-workspace ctx)))] #:when (and (path? (document-record-source r)) (document? (document-record-value r))))
      (values number (document-record-version r))))
  (define question (list (listed-notes) texts (notes-written) (today)))
  (unless (equal? question wanted)
    (set! wanted question)
    (unless looking?
      (set! looking? #t)
      (if (signal-peek found) (look-soon!) (call-soon look!))))
  (define answer (signal-ref found))
  (define now (signal-ref provider))
  (cond
    [(not answer) (if (any-notes-folder?) (list (panel-item 'looking '("Looking\u2026") "Looking\u2026" '() #f)) '())]
    [else
     (unless (and (eq? answer (first last-rows)) (equal? now (second last-rows)))
       (set! last-rows (list answer now '()))            ; one that fails is not asked the same at every key
       (define rows (if (null? (third answer)) '() ((service-ref 'today (context-scope ctx)) (third answer))))
       (set! last-rows (list answer now (append (with-tasks rows (list->vector (second answer))) (left-out-row (fourth answer))))))
     (third last-rows)]))
(define (with-tasks rows tasks)
  (for/list ([r (in-list rows)])
    (define n (panel-item-value r))
    (struct-copy panel-item r [value (and (exact-nonnegative-integer? n) (< n (vector-length tasks)) (vector-ref tasks n))] [children (with-tasks (panel-item-children r) tasks)])))
(define (left-out-row n)
  (define words (format "~a not looked at: too large, or only in the cloud" (if (= n 1) "1 note was" (format "~a notes were" n))))
  (if (zero? n) '() (list (panel-item 'left-out (list words) words '() #f))))

;; ---- what is done to one of them ------------------------------------------------------------------------

;; The task in the note as it is now: at its line, or at the only other one with the same words. Raises when there is none.
(define (task-now t text)
  (define same (filter (lambda (i) (string=? (item-line->string (outline-item-item i)) (note-task-line t))) (outline-tasks text)))
  (or (findf (lambda (i) (= (outline-item-line i) (note-task-number t))) same)
      (and (= (length same) 1) (first same))
      (raise-user-error "the note was changed meanwhile")))
;; new-line: from the task's outline-item. then: with its path and that item, once the note is changed.
(define (change-task! t new-line [then void])
  (try! (format "\u201C~a\u201D was not changed" (note-task-title t))
        (lambda ()
          (define path (path-of t))
          (define text (text-now path))
          (define item (task-now t text))
          (define edits (line-edits item (new-line item)))
          (unless (null? edits)
            (change-note! (note-change path text edits))
            (then path item)))))
(define (move! t kind words)
  (change-task! t (lambda (item) (moved-to item kind))
                (lambda (path item)
                  (say! (format words (note-task-title t)))
                  (task-moved! path item kind))))

(define (chosen? ctx) (let ([v (subject-focus (context-subject ctx))]) (note-task? (if (presented? v) (presented-value v) v))))
(define-command (open-the-task [task note-task-type #:from-subject])
  #:title "Go to This Task" #:help "Opens the note, with the caret at the task." #:repeatable? #f #:applies chosen?
  (call-soon (lambda ()
               (define view (open-file! (path-of task)))
               (when view
                 (with-handlers ([exn:fail:user? (lambda (_) (tell! "The note was changed since, and the task is not there any more."))])
                   (define item (task-now task (text-now (path-of task))))
                   (define l (outline-item-item item))
                   (define at (+ (outline-item-pos item) (- (string-length (item-line->string l)) (string-length (item-line-trailing l)))))
                   (update-view! view #:selection (selection-cursor at)))))))
(define-command (finish-the-task [task note-task-type #:from-subject])
  #:title "Mark This Task Done" #:help "Ticks the task in its note, with the day. One that repeats moves on to its next day." #:repeatable? #f #:applies chosen?
  (move! task 'done "\u201C~a\u201D is done."))
(define-command (start-the-task [task note-task-type #:from-subject])
  #:title "Start This Task" #:help "Marks the task in its note as in progress." #:repeatable? #f #:applies chosen?
  (move! task 'in-progress "\u201C~a\u201D is in progress."))
(define-command (cancel-the-task [task note-task-type #:from-subject])
  #:title "Cancel This Task" #:help "Marks the task in its note as cancelled, with the day." #:repeatable? #f #:applies chosen?
  (move! task 'cancelled "\u201C~a\u201D is cancelled."))
(define-command (move-the-task [task note-task-type #:from-subject] [day day-type #:prompt "Due (tomorrow, Friday, in 2 weeks, Dec 21, none)"])
  #:title "Change Due Date\u2026" #:help "Gives the task in its note another day, or none." #:repeatable? #f #:applies chosen?
  (let ([due (due-from day)])
    (change-task! task (lambda (item) (let ([l (outline-item-item item)]) (if due (set-item-field l 'due due) (remove-item-field l 'due)))))))

(void
 (register! 'menu-item 'capture (menu-item 'capture 'file 10 15))
 (register! 'key-binding (key-chord "Mod+Shift+I") (invocation-template 'capture '()))
 (register! 'panel 'today
            (panel "Today" 'sidebar today-rows #:type (lambda (v) (and (note-task? v) 'note-task)) #:activate-on 'click #:ticks 'finish-the-task #:columns '(("Task" #f) ("Due" 76))
                   #:empty "No open tasks. A line such as \u201C- [ ] Call Jo due 2027-01-08\u201D in a note shows here.")))
