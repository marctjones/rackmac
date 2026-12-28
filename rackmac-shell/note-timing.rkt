#lang racket/base
;; How long the person works on something (rackmac #905): started at a task, a heading or a note, and written in the note Time Log in the first folder of notes, as
;; docs/OUTLINE-FORMAT.md, section 8, says. rackmac-notes/time-log.rkt reads and changes its lines; a view that begins with `time` shows them (note-views.rkt).
;;
;; One thing is timed at once. The log says what that is, so it is still timed when Rackmac starts again, and on another computer that has the same notes.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon computed signal signal-observe! signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/editor.rkt" rope->string sel-range-from selection-cursor selection-main) (only-in "../rally/rally/text.rkt" apply-edits edit)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-write! folder-file) (only-in "../rackmac-kernel/part/text.rkt" document? document-text)
         "../rackmac-markdown/outline.rkt" "../rackmac-notes/time-log.rkt"
         "date-words.rkt" "entries.rkt" "files.rkt" "folders.rkt" "jumps.rkt" "menus.rkt" "note-changes.rkt" "note-texts.rkt" (only-in "status.rkt") "workspace.rkt")
(provide start-timing stop-timing forget-timing go-to-timed
         (contract-out
          [timed-now (-> (or/c #f stretch?))]                       ; what is timed; a signal's value
          ;; A task of the note in this file, or in none, is done or cancelled: if it is what is timed, its time ends.
          [task-ended! (-> (or/c #f path?) string? void?)]))

(define timed (signal #f #:equal? equal?))
(define (timed-now) (signal-ref timed))
(define nothing-timed "Nothing is being timed.")

;; ---- the log ------------------------------------------------------------------------------------------

(define (log-path) (build-path (first-notes-folder) "Time Log.md"))
(define (need-folder!) (unless (any-notes-folder?) (raise-user-error "There is no folder of notes yet. Choose File > Add Notes Folder. The time is kept in a note there.")))

;; On the window's thread. edits-of: is given the log's text, and gives edits, words that say why not, or #f when nothing is timed.
(define (change-log! edits-of)
  (need-folder!)
  (define path (log-path))
  (define there? (or (open-text path) (file-exists? path)))
  (define text (if there? (text-now path) log-start))
  (define edits (edits-of text))
  (cond [(not edits) (signal-set! timed #f) (raise-user-error nothing-timed)] [(string? edits) (raise-user-error edits)])
  (define new (apply-edits text (map (lambda (e) (apply edit e)) edits)))
  (if there?
      (change-note! (note-change path text edits))
      (call-with-writing path (lambda (g way) (file-write! (folder-file g way) (string->bytes/utf-8 new)))))
  (set! changes (add1 changes))
  (void (signal-set! timed (running (stretches new)))))
(define changes 0)            ; how many were made here: what was read before the last of them is out of date

;; It is read anew when it was changed, here or by another program, and when the first folder is another one.
(define log-now
  (computed (lambda ()
              (define listed (listed-notes))           ; also changes when there is a first folder
              (define path (and (any-notes-folder?) (log-path)))
              (define file (and path (hash-ref listed (path->string path) #f)))
              (define version
                (and file (for/first ([r (in-hash-values (workspace-documents (signal-ref shown-signal)))] #:when (and (equal? (document-record-source r) path) (document? (document-record-value r))))
                            (document-record-version r))))
              (list file version (notes-written)))
            #:equal? equal?))
(define (read-log! now)
  (define file (first now))
  (define before changes)
  (if file
      (with-note-texts! (list file) (lambda (notes _left-out) (and (pair? notes) (running (stretches (note-text-text (first notes))))))
        (lambda (its)
          (cond [(not (equal? (signal-peek log-now) now)) (void)]       ; it is being read again
                [(= changes before) (void (signal-set! timed its))]
                [else (read-log! now)])))
      (void (signal-set! timed #f))))
(void (signal-observe! log-now (lambda (now) (call-soon (lambda () (read-log! now))))))

;; ---- what is at the caret -------------------------------------------------------------------------------

(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown)))
(define (title-of i) (item-line-title-text (outline-item-item i)))
;; -> (cons words id): the task on the caret's line, or else the heading that the caret is under, or the note.
(define (what-is-at text place name)
  (define line-start (let back ([i (min place (string-length text))]) (if (or (= i 0) (char=? (string-ref text (sub1 i)) #\newline)) i (back (sub1 i)))))
  (define before (filter (lambda (i) (<= (outline-item-pos i) line-start)) (outline-items text)))
  (define (task? i) (item-line-task? (outline-item-item i)))
  (define its
    (or (and (pair? before) (let ([i (last before)]) (and (= (outline-item-pos i) line-start) (task? i) i)))
        (for/last ([i (in-list before)] #:when (eq? 'heading (item-line-form (outline-item-item i)))) i)))
  (define words (if its (title-of its) ""))
  (if (or (string=? words "") (string-ci=? words name)) (cons "" #f) (cons words (item-line-field-value (outline-item-item its) 'id))))
(define (stem-of path) (regexp-replace #rx"[.][^.]*$" (name-of path) ""))

(define-command (start-timing)
  #:title "Start Ti&ming" #:repeatable? #f #:applies in-note?
  #:help "Notes in Time Log from when on you work on the task at the caret, or on the heading or the note that it is in. What was timed before ends."
  (let ([path (document-record-source (context-record ctx))] [view (context-view ctx)])
    (unless (path? path) (raise-user-error "Save this note first. The time is written down with its name."))
    (define caret (sel-range-from (selection-main (or (view-state-selection (view-of (context-workspace ctx) view)) (selection-cursor 0)))))
    (define what (what-is-at (rope->string (document-text (context-value ctx))) caret (stem-of path)))
    (need-folder!)
    (try! "The time was not started" (lambda () (change-log! (lambda (text) (start-edits text (today) (clock-time) #:note (stem-of path) #:what (car what) #:id (cdr what))))))))

(define (stop!)
  (define was (signal-peek timed))
  (change-log! (lambda (text) (stop-edits text (today) (clock-time))))
  (when was
    (define day (today))
    (define time (clock-time))
    (define minutes (for/sum ([d (in-list (stretch-days (struct-copy stretch was [to-day day] [to time])))]) (cdr d)))
    (change-workspace! (message-change (make-message (format "\u201C~a\u201D: ~a is in Time Log." (stretch-name was) (hours-words minutes)))))))
(define (timing? _ctx) (and (signal-peek timed) #t))
(define-command (stop-timing)
  #:title "St&op Timing" #:help "Notes in Time Log when you stopped, and how long it took." #:applies timing? #:repeatable? #f
  (try! not-ended stop!))
(define-command (forget-timing)
  #:title "Forget This T&ime" #:help "Takes the time that is running out of Time Log, as if it had not been started." #:applies timing? #:repeatable? #f
  (try! "The time was not forgotten" (lambda () (change-log! forget-edits))))
(define (task-ended! path title)
  (define its (signal-peek timed))
  (when (and its path (equal? (stretch-note its) (stem-of path)) (string=? (stretch-what its) title))
    (try! not-ended stop!)))
(define not-ended "The time was not ended")

;; ---- where it is ----------------------------------------------------------------------------------------

(define-command (go-to-timed)
  #:title "&Go to What Is Timed" #:help "Opens the note of what is being timed, with the caret at it." #:applies timing? #:repeatable? #f
  (let* ([its (or (signal-peek timed) (raise-user-error nothing-timed))] [name (stretch-note its)])
    ;; the note as a link to it in the log would find it
    (define paths (sort (filter (lambda (p) (and name (string-ci=? (stem-of p) name))) (map string->path (hash-keys (listed-notes)))) < #:key (lambda (p) (length (explode-path p)))))
    (define path (if (pair? paths) (first paths) (log-path)))
    (leaving!)
    (call-soon
     (lambda ()
       (define view (open-file! path))
       (when view
         (define text (or (open-text path) ""))
         (define item
           (and (pair? paths) (not (string=? (stretch-what its) ""))
                (findf (lambda (i) (or (and (stretch-id its) (equal? (item-line-field-value (outline-item-item i) 'id) (stretch-id its))) (string=? (title-of i) (stretch-what its)))) (outline-items text))))
         (define at (cond [item (outline-item-pos item)] [(pair? paths) 0] [else (stretch-start its)]))
         (update-view! view #:selection (selection-cursor (min at (string-length text)))))))))

(define (timed-words _ctx)
  (define its (timed-now))
  (define now (today))
  (and its (format "Timing \u201C~a\u201D since ~a~a" (stretch-name its) (if (string=? (stretch-day its) now) "" (string-append (day-in-words (stretch-day its) now) " ")) (stretch-from its))))
(void
 (register! 'status-segment 'timing (status-segment timed-words 'go-to-timed 30) #:doc "What is being timed.")
 (register! 'menu-item 'start-timing (menu-item 'start-timing 'tools 7 10))
 (register! 'menu-item 'stop-timing (menu-item 'stop-timing 'tools 7 20))
 (register! 'menu-item 'forget-timing (menu-item (list 'when-it-applies 'forget-timing) 'tools 7 30))
 (register! 'menu-item 'go-to-timed (menu-item (list 'when-it-applies 'go-to-timed) 'tools 7 40)))
