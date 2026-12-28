#lang racket/base
(provide add-markdown-view-commands!)
;; What is done with the views of a note (markdown-view.rkt): a new one, another question, its results as a plain table, and a note of ready-made ones.
(require racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon signal-peek) (only-in "../rally/rally/editor.rkt" rope->string sel-range-from selection-cursor selection-main)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-write! folder-file) (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/tables.rkt" blocks-in) "../rackmac-notes/view-query.rkt" "../rackmac-notes/view-table.rkt"
         (only-in "commands.rkt" edit-document! read-only-document?) "files.rkt" "folders.rkt" "menus.rkt" "note-views.rkt" "view-asking.rkt" "workspace.rkt"
         (only-in "markdown-table-commands.rkt" put-below!) "markdown-parse.rkt" (only-in "note-blocks.rkt" view-block? view-words))

(define here (in-kind 'markdown))
(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record))))
(define (caret ctx) (sel-range-from (selection-main (or (view-state-selection (view-of (context-workspace ctx) (context-view ctx))) (selection-cursor 0)))))
(define (view-here ctx)
  (define at (caret ctx))
  (findf (lambda (b) (and (view-block? b) (<= (md:block-start b) at (md:block-end b)))) (blocks-in (md:document-children (parsed (context-value ctx))))))
(define (the-view ctx) (or (view-here ctx) (raise-user-error "There is no view at the caret. Click beside one, or choose Insert View.")))
(define (text-of ctx) (rope->string (document-text (context-value ctx))))
(define (break-in text) (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
;; Each clause on a line of its own, as it is easiest to read in other programs.
(define (as-lines query break)
  (regexp-replaces (string-normalize-spaces query) (list (list #px"(?i:,?\\s+(?=(?:where|group by|sort by|limit|show|total|order:)(?:\\s|$)))(?=(?:[^\"]*\"[^\"]*\")*[^\"]*$)" break))))
(define (block-of query break) (string-append "```view" break (as-lines query break) break "```"))

;; What the time of a table is from, and how a view says so.
(define periods '(("Everything" . "") ("Today" . " and day = today") ("This Week" . " and this week") ("Last Week" . " and last week") ("This Month" . " and this month") ("Last Month" . " and last month")))

(define (add-markdown-view-commands!)
(define-command (insert-view [question view-question-type #:prompt "Show" #:default (lambda (_) "tasks where not done and not cancelled group by note")])
  #:title "Insert &View\u2026" #:help "Shows tasks, notes or sections from all your notes here. You choose which, and it stays up to date." #:applies in-note? #:scope here
  (put-below! ctx (lambda (break) (block-of question break)) #f "Insert View"))

(define-command (time-table [period (one-of-type "period" (map car periods)) #:prompt "Time from"])
  #:title "Table of T&ime\u2026" #:help "Puts a table here that says how long you worked on what is in this note, from the note Time Log. It stays up to date." #:applies in-note? #:scope here
  (put-below! ctx (lambda (break) (block-of (format "time where note is this~a group by title show as table with day, times, hours total hours" (cdr (assoc period periods))) break)) #f "Table of Time"))

(define (question-now ctx) (let ([b (and (in-note? ctx) (view-here ctx))]) (if b (view-words (text-of ctx) b) "")))
(define-command (change-view [question view-question-type #:prompt "Show" #:default question-now])
  #:title "Change Vie&w\u2026" #:help "Changes what the view at the caret asks for." #:applies in-note? #:scope here
  (let ([b (the-view ctx)])
    (edit-document! ctx (list (list (md:block-start b) (md:block-end b) (string-append (block-of question (break-in (text-of ctx))) (if (regexp-match? #rx"\n$" (substring (text-of ctx) (md:block-start b) (md:block-end b))) (break-in (text-of ctx)) ""))))
                    #:label "Change View")))

(define-command (freeze-view)
  #:title "Free&ze Results" #:help "Puts what the view at the caret shows now into the note as a plain table, in the view's place." #:applies in-note? #:scope here
  (let* ([b (the-view ctx)] [text (text-of ctx)] [view (context-view ctx)] [version (document-record-version (context-record ctx))] [source (document-record-source (context-record ctx))])
    (define-values (from to) (values (md:block-start b) (md:block-end b)))
    (define end (if (regexp-match? #rx"\n$" (substring text from to)) (break-in text) ""))
    (call-soon
     (lambda ()
       (ask-notes! (view-words text b) (and (path? source) (stem-of-path source))
                   (lambda (a)
                     (cond [(string? a) (change-workspace! (message-change (make-message a #:level 'warning)))]
                           [(null? (answer-groups a)) (change-workspace! (message-change (make-message "The view shows nothing now, so nothing was put into the note.")))]
                           [else (run-from-window! view 'replace-text (list (list from to (string-append (answer-table a #:line-break (break-in text)) end))) version)])))))))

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
(define-command (open-views-note)
  #:title "Open My V&iews" #:help "Opens the note Views in your first folder of notes, with Today, Upcoming, Waiting On and Projects. It is made the first time."
  (let ()
    (unless (any-notes-folder?) (raise-user-error "There is no folder of notes yet. Choose File > Add Notes Folder."))
    (define path (build-path (first-notes-folder) "Views.md"))
    (unless (or (file-exists? path) (link-exists? path))
      (call-with-writing path (lambda (g way) (file-write! (folder-file g way) (string->bytes/utf-8 ready-made)))))
    (call-soon (lambda () (void (open-file! path))))))

(void (register! 'menu-item 'open-views-note (menu-item 'open-views-note 'file 10 16)))
(for ([item (in-list '((insert-view 50 10) (change-view 50 20) (time-table 50 25) (freeze-view 50 30)))])
  (void (register! 'menu-item (first item) (menu-item (first item) 'format (second item) (third item)) #:scope here))))
