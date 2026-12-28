#lang racket/base
;; The tasks in all the notes of the person's folders (rackmac #899): the panel Today, what is done to a task there, the note that a line is captured into, and
;; the log of what was done. What a line means is docs/OUTLINE-FORMAT.md's to say, and rackmac-markdown/outline.rkt reads it. The commands for the
;; task at the caret are the Markdown part's (rackmac-parts/markdown/tasks.rkt). Files of other kinds have their tasks here too, when a part knows them (text-tasks.rkt); such a file is read and written here,
;; and the part says what is in it.
;;
;; How the tasks are arranged says the service `today`, whose provider is a part. It is given each task as an open-task (entries.rkt), and the value of a row
;; of its answer is the number of a task, from 0.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon signal signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/editor.rkt" selection-cursor) (only-in "../rally/rally/text.rkt" apply-edits edit)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-write! folder-file) (only-in "../rackmac-kernel/part/text.rkt" document?)
         "../rackmac-markdown/outline.rkt"
         "date-words.rkt" (only-in "days.rkt" day-type no-day? not-a-day) "entries.rkt" "files.rkt" "folders.rkt" "jumps.rkt" "keys.rkt" "menus.rkt" (only-in "note-calendar.rkt" appointment-row appointments-on calendar-rows) "note-changes.rkt" "note-texts.rkt" (only-in "note-timing.rkt" task-ended!) "note-waits.rkt" "text-tasks.rkt" "panel.rkt" "registry-changes.rkt" "workspace.rkt")
(provide task-in capture open-the-task finish-the-task start-the-task cancel-the-task move-the-task record-task-move
         (contract-out
          [task-on (-> string? exact-nonnegative-integer? (or/c #f outline-item?))]        ; the one whose line has this place of the text
          ;; The edits that make the line of an item another one, no more than what is different.
          [line-edits (-> outline-item? item-line? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]
          [moved-to (-> outline-item? kind/c item-line?)]
          ;; Writes in the log that the task was moved, and says when one that repeats is due again. path: its note's, or #f.
          [task-moved! (-> (or/c #f path?) outline-item? kind/c void?)]
          [due-from (-> string? (or/c #f date/c))]          ; from what a person typed; #f for none. It raises for what is no day.
          [days-with-tasks (-> context? (listof date/c))]   ; for each open task that is due on one, its day; a signal's value
          [day-in-today (-> (or/c #f date/c))]              ; the one that Today shows before all others; a signal's value
          [show-day-in-today! (-> date/c any)]))            ; the one that shows already goes out of it again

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

;; For whoever changed the task at the caret of a note: task-moved! for the note of this context. item: the task as it was.
(define-presentation-type task-of-a-note
  #:contract outline-item? #:noun "task of a note" #:parent #f #:examples (list (first (outline-tasks "- [ ] Call"))) #:doc "A task as it stands in the text of a note.")
(define-command (record-task-move [item task-of-a-note-type] [kind symbol-type])
  #:title "Record a Task\u2019s Change" #:help "Writes in the log what became of a task, and says when one that repeats is due again."
  #:applies context-record
  (let ([source (document-record-source (context-record ctx))])
    (unless (memq kind '(open in-progress done cancelled)) (raise-argument-error 'record-task-move "a state of a task" kind))
    (call-soon (lambda () (task-moved! (and (path? source) source) item kind)))
    (void)))

;; ---- the log ------------------------------------------------------------------------------------------

(void
 (register! 'setting 'tasks.log (make-setting-spec 'tasks.log boolean? #t #:doc "Whether what is done to tasks is written in the note Activity." #:scopes '(everywhere)))
 (register! 'settings-item 'tasks.log
            (settings-item "Keep a log of tasks" "Writes a line in the note Activity, in your first folder of notes, for each task that is done, started or cancelled." "Notes" 10 'switch)))

(define (task-moved! path item kind)
  (define-values (new again?) (transition-item-line (outline-item-item item) (outline-item-workflow item) kind (today)))
  (define title (item-line-title-text new))
  (define word (or (and (not again?) (item-line-keyword new))
                   (and again? (item-line-keyword new) (workflow-first (outline-item-workflow item) 'done))
                   (usual-word kind)))
  (define id (item-line-field-value new 'id))
  (log-task! path word (format "[[~a]] ~a~a" (and path (stem-of path)) title (if id (string-append " ^" id) "")))
  (when (memq kind '(done cancelled)) (task-ended! path title))
  (when again? (say-again! title (item-line-field-value new 'due))))
(define (usual-word kind) (case kind [(open) "OPEN"] [(in-progress) "DOING"] [(done) "DONE"] [else "CANCELLED"]))
(define (log-task! path word what)
  (define-values (folder _way) (if path (added-folder-of path) (values #f #f)))
  (when (and folder (setting-ref 'tasks.log (context-scope (make-context (signal-peek workspace-signal) #:source 'menu))))
    (define line (format "- ~a ~a ~a ~a" (today) (clock-time) word what))
    (try! "The log of tasks was not written" (lambda () (add-line! "Activity.md" "# Activity\n\n" line)))))
(define (say-again! title day) (when day (say! (format "\u201C~a\u201D is due again: ~a." title (day-in-words day (today))))))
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

;; Which file of the first folder: a note, or one of a kind that a part can add a task to.
(define (inboxes)
  (cons '("Inbox.md" . "Inbox, a note")
        (for*/list ([ending (in-list (task-endings))] [name (in-value (string-append "Inbox." ending))] [format (in-value (task-format-of (string->path name)))]
                    #:when (and format (task-format-add format)))
          (cons name name))))
(void
 (register! 'setting 'tasks.inbox (make-setting-spec 'tasks.inbox (lambda (v) (and (string? v) (regexp-match? #px"^Inbox[.][^./\\\\:*?\"<>|]+$" v))) "Inbox.md" #:doc "The file that Capture adds to." #:scopes '(everywhere)))
 (register! 'settings-item 'tasks.inbox
            (settings-item "Capture adds to" "The file in your first folder of notes. A part that shows the tasks of another kind of file can offer one." "Notes" 9 (list 'choice-of inboxes))))

(define-command (capture [words string-type #:prompt "Add to your Inbox"])
  #:title "&Capture\u2026" #:repeatable? #f
  #:help "Adds a task to your Inbox, in your first folder of notes, wherever you are. \"due Friday\" at its end says when."
  (let ([typed (string-normalize-spaces words)])
    (unless (any-notes-folder?) (raise-user-error "There is no folder of notes yet. Choose File > Add Notes Folder."))
    (when (string=? typed "") (raise-user-error "Type what to remember."))
    (define inbox (setting-ref 'tasks.inbox (context-scope ctx)))
    (define line (let ([line (string-append "- [ ] " typed)]) (or (due-in-numbers line (today)) line)))
    (define (added!) (say! (format "Added to ~a: ~a" (if (string=? inbox "Inbox.md") "Inbox" inbox) typed)))
    (if (string=? inbox "Inbox.md")
        (try! not-added (lambda () (add-line! inbox "# Inbox\n\n" line) (added!)))
        (add-by-part! inbox (parse-item-line line) added!))))
(define not-added "It was not added to your Inbox")
;; To a file that a part knows the tasks of: the part says where it goes and how it is written.
(define (add-by-part! name l done)
  (define path (build-path (first-notes-folder) name))
  (define format-of-it (task-format-of path))
  (define add (and format-of-it (task-format-add format-of-it)))
  (unless add (raise-user-error (format "No part that is on can add to ~a. Choose another file in Settings, at \u201CCapture adds to\u201D." name)))
  (define new (item-line->string (remove-item-field l 'due)))
  (define task (text-task 0 (string-trim (substring new (string-length (item-line-prefix l)))) (item-line-field-value l 'due) #f #f #f 'open))
  (try! not-added
        (lambda ()
          (define there? (and (or (open-text path) (file-exists? path)) #t))
          (define text (if there? (text-now path) ""))
          (beside-the-window! not-added
            (lambda ()
              (define edits (add text task))
              (lambda ()
                (cond [there? (change-note! (note-change path text edits))]
                      [else (check-free path)
                            (define content (string->bytes/utf-8 (apply-edits "" (map (lambda (e) (apply edit e)) edits))))
                            (call-with-writing path (lambda (g way) (file-write! (folder-file g way) content)))])
                (done)))))))
;; work: for a thread of its own; it gives what is then to do on the window's.
(define (beside-the-window! not-done work)
  (void (spawn-task #:name 'change-task
          (lambda (_w)
            (define done (with-handlers ([exn:fail? (lambda (e) (lambda () (raise e)))]) (work)))
            (try! not-done done)))))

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
  (define (days name) (days-until now (item-line-field-value l name)))
  (define due (item-line-field-value l 'due))
  (define warn (let ([w (item-line-field-value l 'warn)]) (and w (positive? (duration-days w)) w)))    ; hours and minutes are for a reminder
  (open-task (item-line-title-text l) (stem-of (note-text-path n)) (and due (day-in-words due now)) (days 'due) (and warn (duration-days warn)) (days 'start)
             (item-line-field-value l 'priority) (item-line-kind l (outline-item-workflow item)) (waits (note-text-path n) item)))

(define (days-until now day) (and day (date-diff now day)))

;; Those of a file that a part knows the tasks of: pairs of a note-task and an open-task. One whose tasks cannot be found has none, and the kernel has told of it.
(define (tasks-by-part n format now)
  (define text (note-text-text n))
  (for/list ([t (in-list (found-by format n))])
    (define due (text-task-due t))
    (cons (note-task (note-text-file n) (line-number text (text-task-place t)) (line-at text (text-task-place t)) (text-task-title t))
          (open-task (text-task-title t) (stem-of (note-text-path n)) (and due (day-in-words due now)) (days-until now due) (text-task-warn t) (days-until now (text-task-start t))
                     (text-task-priority t) (text-task-state t) '()))))
;; Each text is read once by each format. Only the one task that looks uses it.
(define kept-by-part (make-weak-hasheq))      ; note-text -> (cons format text-tasks)
(define (found-by format n)
  (define had (hash-ref kept-by-part n #f))
  (cond [(and had (eq? (car had) format)) (cdr had)]
        [else (define its (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the tasks of ~a were not found: ~a" (note-text-path n) (exn-message e)) '())])
                            (define all ((task-format-find format) (note-text-text n)))
                            (define end (string-length (note-text-text n)))
                            (for/list ([t (in-list all)] #:when (<= (text-task-place t) end))
                              (struct-copy text-task t [due (real-day (text-task-due t))] [start (real-day (text-task-start t))]))))
              (hash-set! kept-by-part n (cons format its))
              its]))
(define (real-day day) (and day (date/c day) day))      ; a file can say February 30
(define (line-number text place) (add1 (for/sum ([c (in-string text 0 place)]) (if (char=? c #\newline) 1 0))))
(define (line-at text place)
  (define (from i) (if (or (= i 0) (char=? (string-ref text (sub1 i)) #\newline)) i (from (sub1 i))))
  (car (regexp-match #rx"^[^\r\n]*" text (from place))))

;; What was found last: (list day note-tasks open-tasks left-out), or #f before that.
(define found (signal #f #:equal? eq?))
(define wanted #f)               ; what the rows are, or will be, the answer to
(define looking? #f)
(define pause 0.5)               ; seconds without a change before all are looked through again

(define (look!)
  (define question wanted)
  (define now (today))
  (define formats (hash))                 ; path -> the format of its tasks
  (define (tasks-of all-files left-out)
    (define-values (others notes) (partition (lambda (n) (hash-ref formats (note-text-path n) #f)) all-files))
    (define by-part (append* (for/list ([n (in-list others)]) (tasks-by-part n (hash-ref formats (note-text-path n)) now))))
    (define all (for*/list ([n (in-list notes)] [t (in-list (note-text-tasks n))]) (cons n t)))
    (define waits (waiting (notes-index notes left-out) (for/list ([n (in-list notes)]) (cons (note-text-path n) (note-text-tasks n)))))
    (list now
          (append (map car by-part)
           (for/list ([p (in-list all)]) (let ([l (outline-item-item (cdr p))]) (note-task (note-text-file (car p)) (outline-item-line (cdr p)) (item-line->string l) (item-line-title-text l)))))
          (append (map cdr by-part) (for/list ([p (in-list all)]) (as-given (car p) (cdr p) now waits)))
          (length left-out)))
  (define (done answer)
    (signal-set! found answer)
    (if (equal? question wanted) (set! looking? #f) (look-soon!)))
  (call-with-notes! #:tasks? #t
                    (lambda (files)
                      (set! formats (task-formats-of (map (lambda (f) (string->path (cadr (grant-request f)))) files)))
                      (with-note-texts! files tasks-of done))))
(define (look-soon!)
  (void (spawn-task #:name 'wait-for-tasks
          (lambda (_w)
            (let wait ([question wanted]) (sleep pause) (unless (equal? question wanted) (wait wanted)))
            (call-soon look!)))))

(define provider (following (lambda (chain) (provider-of 'today chain)) active-view))
(define known-formats (following (lambda (_chain) (task-formats)) active-view))
(define last-rows (list #f #f '()))      ; what was found and the provider that the rows are for, and the rows
(define (today-rows ctx) (append (chosen-day-rows ctx) (calendar-rows) (task-rows ctx)))
;; What was found last, once it is seen to that all are looked through again when something changed.
(define (found-now ctx)
  (define texts
    (for/hash ([(number r) (in-hash (workspace-documents (context-workspace ctx)))] #:when (and (path? (document-record-source r)) (document? (document-record-value r))))
      (values number (document-record-version r))))
  (define question (list (listed-task-files) texts (notes-written) (signal-ref known-formats) (today)))
  (unless (equal? question wanted)
    (set! wanted question)
    (unless looking?
      (set! looking? #t)
      (if (signal-peek found) (look-soon!) (call-soon look!))))
  (signal-ref found))
(define (task-rows ctx)
  (define answer (found-now ctx))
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

;; ---- one day --------------------------------------------------------------------------------------------

;; The day that was chosen in the calendar, whose tasks and appointments stand before all others. #f for none.
(define shown-day (signal #f))
(define (day-in-today) (signal-ref shown-day))
(define (show-day-in-today! day)
  (define w (signal-peek workspace-signal))
  (define there? (panel-in-front? (shown-layout w) 'today))
  (signal-set! shown-day (if (and there? (equal? day (signal-peek shown-day))) #f day))
  (unless there? (void (run-from-window! (active-view w) 'show-panel 'today))))
(define (chosen-day-rows ctx)
  (define day (signal-ref shown-day))
  (define its
    (if day
        (append (map (lambda (e) (appointment-row e day)) (appointments-on day))
                (for/list ([p (in-list (due-by-day ctx))] #:when (string=? (car p) day))
                  (define words (format "~a  \u2013 ~a" (note-task-title (cdr p)) (stem-of (path-of (cdr p)))))
                  (panel-item (list 'due words) (list words "") (cdr p) '() #f)))
        '()))
  (cond [(not day) '()]
        [else (list (panel-item (list 'day day) (list (format "~a (~a)" (day-in-words day (today)) (length its)) "") #f
                                (if (null? its) (list (panel-item 'nothing '("Nothing is due" "") #f '() #f)) its) #t))]))
;; (cons day note-task) of each open task that has a day.
(define (due-by-day ctx)
  (define answer (found-now ctx))
  (if answer
      (for/list ([t (in-list (second answer))] [o (in-list (third answer))] #:when (open-task-days o)) (cons (date-add-days (first answer) (open-task-days o)) t))
      '()))
(define (days-with-tasks ctx) (map car (due-by-day ctx)))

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
  (define format (task-format-of (path-of t)))
  (if format (change-by-part! t format kind words) (move-in-note! t kind words)))
(define (move-in-note! t kind words)
  (change-task! t (lambda (item) (moved-to item kind))
                (lambda (path item)
                  (say! (format words (note-task-title t)))
                  (task-moved! path item kind))))

;; The same in a file that a part knows the tasks of: it says what changes, on a thread beside the window's, since it reads the whole text.
(define (change-by-part! t task-format what [words #f])
  (define title (note-task-title t))
  (define not-changed (format "\u201C~a\u201D was not changed" title))
  (define path (path-of t))
  (define find (task-format-find task-format))
  (try! not-changed
        (lambda ()
          (define text (text-now path))
          (define (work)
            (define now (by-part-now t text (find text)))
            (define edits ((task-format-change task-format) text (text-task-place now) what))
            (when (string? edits) (raise-user-error edits))
            ;; one that repeats is open again
            (define after (and (eq? what 'done) (apply-edits text (map (lambda (e) (apply edit e)) edits))))
            (values edits (and after (findf (lambda (n) (and (= (text-task-place n) (text-task-place now)) (string=? (text-task-title n) title))) (find after)))))
          (beside-the-window! not-changed
            (lambda ()
              (define-values (edits again) (work))
              (lambda ()
                (unless (null? edits)
                  (change-note! (note-change path text edits))
                  (when words
                    (say! (format words title))
                    (log-task! path (usual-word what) (format "~a: ~a" (name-of path) title)))
                  (when again (say-again! title (text-task-due again))))))))))
;; Where the line of the task ends in the file as it is now. The part is not asked, for the window waits.
(define (end-of-line t text)
  (define-values (ends _at _number)          ; (cons number end) of each line that is the same
    (for/fold ([ends '()] [at 0] [number 1]) ([l (in-list (regexp-split #rx"\n" text))])
      (define bare (string-trim l "\r" #:left? #f))
      (values (if (string=? bare (note-task-line t)) (cons (cons number (+ at (string-length bare))) ends) ends) (+ at (string-length l) 1) (add1 number))))
  (cond [(assv (note-task-number t) ends) => cdr]
        [(= (length ends) 1) (cdr (first ends))]
        [else (raise-user-error "the file was changed meanwhile")]))
(define (by-part-now t text all)
  (define same (filter (lambda (n) (string=? (line-at text (text-task-place n)) (note-task-line t))) all))
  (or (findf (lambda (n) (= (line-number text (text-task-place n)) (note-task-number t))) same)
      (and (= (length same) 1) (first same))
      (raise-user-error "the file was changed meanwhile")))

(define (chosen? ctx) (let ([v (subject-focus (context-subject ctx))]) (note-task? (if (presented? v) (presented-value v) v))))
(define-command (open-the-task [task note-task-type #:from-subject])
  #:title "Go to This Task" #:help "Opens the note, with the caret at the task." #:repeatable? #f #:applies chosen?
  (leaving!)
  (call-soon (lambda ()
               (define view (open-file! (path-of task)))
               (when view
                 (with-handlers ([exn:fail:user? (lambda (_) (tell! "The note was changed since, and the task is not there any more."))])
                   (define text (text-now (path-of task)))
                   (define at
                     (cond [(task-format-of (path-of task)) (end-of-line task text)]
                           [else (define item (task-now task text))
                                 (define l (outline-item-item item))
                                 (+ (outline-item-pos item) (- (string-length (item-line->string l)) (string-length (item-line-trailing l))))]))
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
  (let ([due (due-from day)] [format (task-format-of (path-of task))])
    (if format
        (change-by-part! task format (list 'due due))
        (change-task! task (lambda (item) (let ([l (outline-item-item item)]) (if due (set-item-field l 'due due) (remove-item-field l 'due))))))))

(void
 (register! 'menu-item 'capture (menu-item 'capture 'file 10 15))
 (register! 'key-binding (key-chord "Mod+Shift+I") (invocation-template 'capture '()))
 (register! 'panel 'today
            (panel "Today" 'sidebar today-rows #:type (lambda (v) (and (note-task? v) 'note-task)) #:activate-on 'click #:ticks 'finish-the-task #:columns '(("Task" #f) ("Due" 76))
                   #:empty "No open tasks. A line such as \u201C- [ ] Call Jo due 2027-01-08\u201D in a note shows here.")))
