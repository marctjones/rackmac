#lang rackmac/part
(provide add-markdown-view-commands!)
;; What is done with the views of a note (markdown-view.rkt): a new one, another question, its results as a plain table, and a note of ready-made ones.
(require racket/list racket/string rackmac/editor rackmac/shell rackmac/text
         (prefix-in md: rackmac/markdown)
         (only-in rackmac/markdown answer-groups answer-table)
         (only-in "markdown-table-commands.rkt" put-below!)
         (only-in "markdown-view.rkt" view-block? view-words)
         "markdown-parse.rkt" "note.rkt")

(define here (in-kind 'markdown))
(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record))))
(define (caret ctx) (sel-range-from (selection-main (or (view-state-selection (view-of (signal-peek workspace-signal) (context-view ctx))) (selection-cursor 0)))))
(define (view-here ctx)
  (define at (caret ctx))
  (findf (lambda (b) (and (view-block? b) (<= (md:block-start b) at (md:block-end b)))) (md:document-children (parsed (context-value ctx)))))
(define (the-view ctx) (or (view-here ctx) (error "There is no view at the caret. Click beside one, or choose Insert View.")))
(define (text-of ctx) (rope->string (document-text (context-value ctx))))
(define (break-in text) (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
;; Each clause on a line of its own, as it is easiest to read in other programs.
(define (as-lines query break)
  (regexp-replaces (string-normalize-spaces query) (list (list #px"(?i:,?\\s+(?=(?:where|group by|sort by|limit|show|total|order:)(?:\\s|$)))(?=(?:[^\"]*\"[^\"]*\")*[^\"]*$)" break))))
(define (block-of query break) (string-append "```view" break (as-lines query break) break "```"))

(define (add-markdown-view-commands!)
(define (insert-view ctx question)
  (put-below! ctx (lambda (break) (block-of question break)) #f "Insert View"))
(register! 'command 'insert-view
           (make-command 'insert-view insert-view #:title "Insert &View\u2026" #:help "Shows tasks, notes or sections from all your notes here. You choose which, and it stays up to date."
                         #:applies in-note? #:arguments (list (make-argument 'question view-question-type #:prompt "Show" #:default (lambda (_) "tasks where not done and not cancelled group by note"))) #:repeatable? #t)
           #:scope here #:doc "Shows tasks, notes or sections from all your notes here. You choose which, and it stays up to date.")

(define (question-now ctx) (let ([b (and (in-note? ctx) (view-here ctx))]) (if b (view-words (text-of ctx) b) "")))
(define (change-view ctx question)
  (let ([b (the-view ctx)])
    (edit-note! ctx (list (list (md:block-start b) (md:block-end b) (string-append (block-of question (break-in (text-of ctx))) (if (regexp-match? #rx"\n$" (substring (text-of ctx) (md:block-start b) (md:block-end b))) (break-in (text-of ctx)) ""))))
                    #:label "Change View")))
(register! 'command 'change-view
           (make-command 'change-view change-view #:title "Change Vie&w\u2026" #:help "Changes what the view at the caret asks for."
                         #:applies in-note? #:arguments (list (make-argument 'question view-question-type #:prompt "Show" #:default question-now)) #:repeatable? #t)
           #:scope here #:doc "Changes what the view at the caret asks for.")

(define (freeze-view ctx)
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
(register! 'command 'freeze-view
           (make-command 'freeze-view freeze-view #:title "Free&ze Results" #:help "Puts what the view at the caret shows now into the note as a plain table, in the view's place."
                         #:applies in-note? #:arguments '() #:repeatable? #t)
           #:scope here #:doc "Puts what the view at the caret shows now into the note as a plain table, in the view's place.")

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
(define (open-views-note ctx)
  (let ()
    (unless (any-notes-folder?) (error "There is no folder of notes yet. Choose File > Add Notes Folder."))
    (define path (build-path (first-notes-folder) "Views.md"))
    (unless (or (file-exists? path) (link-exists? path))
      (call-with-writing path (lambda (g way) (file-write! (folder-file g way) (string->bytes/utf-8 ready-made)))))
    (call-soon (lambda () (void (open-file! path))))))
(register! 'command 'open-views-note
           (make-command 'open-views-note open-views-note #:title "Open My V&iews" #:help "Opens the note Views in your first folder of notes, with Today, Upcoming, Waiting On and Projects. It is made the first time."
                         #:applies in-note? #:arguments '() #:repeatable? #t)
           #:scope here #:doc "Opens the note Views in your first folder of notes, with Today, Upcoming, Waiting On and Projects. It is made the first time.")

(void (register! 'menu-item 'open-views-note (menu-item 'open-views-note 'file 10 16)))
(for ([item (in-list '((insert-view 50 10) (change-view 50 20) (freeze-view 50 30)))])
  (void (register! 'menu-item (first item) (menu-item (first item) 'format (second item) (third item)) #:scope here))))
