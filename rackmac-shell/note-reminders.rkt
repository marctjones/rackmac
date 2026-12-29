#lang racket/base
;; Reminders of what has a time in the notes (rackmac #771): `- [ ] Call Bob due 2027-01-08 at 14:00` and `- Offsite on 2027-01-20 at 10:00`. They come from the desktop, and in
;; the status line too, since the person may have turned the desktop's off. A part says what has a time in files of its own kind (text-tasks.rkt), and starts no timer for it. Only while Rackmac runs: nothing is left behind that would do it later.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" action call-soon signal-peek)
         (only-in "../rally/rally/system.rkt" notification notify!)
         (only-in "../rally/rally/editor.rkt" selection-cursor)
         "../rackmac-kernel/main.rkt" "../rackmac-notes/calendar.rkt" "../rackmac-notes/dated.rkt"
         "date-words.rkt" "entries.rkt" "files.rkt" "folders.rkt" "note-calendar.rkt" "note-texts.rkt" "text-tasks.rkt" "workspace.rkt")
(provide (contract-out
          [start-reminders! (-> void?)]                       ; from now on, looks each minute. Once, for the real program
          ;; Reminds of what came up since it was called last, or since the lead before now at first. seconds: now. done: is called when all are out. For the window's thread.
          [remind! (->* (exact-integer?) ((-> any)) void?)]))

(void
 (register! 'setting 'notes.remind
            (make-setting-spec 'notes.remind (or/c 'never 0 5 10 15 30 60) 10 #:doc "How many minutes before its time the person is reminded of what has one in the notes." #:scopes '(everywhere)))
 (register! 'settings-item 'notes.remind
            (settings-item "Remind me" "Before the time of tasks and events in your notes, such as \u201C- [ ] Call Bob due 2027-01-08 at 14:00\u201D. A line can say it for itself, as \u201Cwarn 2h\u201D. Only while Rackmac is running." "Notes" 30
                           '(choice (10 . "10 minutes before") (0 . "At the time") (5 . "5 minutes before") (15 . "15 minutes before") (30 . "30 minutes before") (60 . "1 hour before") (never . "Never")))))
(define (lead) (setting-ref 'notes.remind (context-scope (make-context (signal-peek workspace-signal) #:source 'menu))))

(define last-look #f)          ; the minute up to which all were given
(define a-week (* 7 1440))
(define longest 60)            ; minutes; after a longer sleep of the computer, what is long over is not told

(define (remind! seconds [done void])
  (define-values (day minute) (local-minutes seconds))
  (define now (+ (* 1440 day) minute))
  (define before (lead))
  (cond
    [(or (not (exact-integer? before)) (not (any-notes-folder?))) (set! last-look now) (void (done))]
    [else
     ;; a clock that was set back tells nothing twice, and one set far back starts anew
     (define first? (not (and last-look (<= last-look (+ now longest)))))
     (define from (if first? (- now a-week) (max last-look (- now a-week))))
     (set! last-look (max now from))
     (cond
       [(>= from now) (void (done))]
       [else
        ;; what is over is not told, but for what went by while the computer slept a while
        (define oldest (if first? now (- now longest)))
        (define ((due formats) notes _left-out)
          (for*/list ([n (in-list notes)] [r (in-list (reminders (dated-of n (hash-ref formats (note-text-path n) #f)) #:lead before #:from from #:to now))]
                      #:when (<= oldest (+ (* 1440 (day->number (cdr r))) (dated-time (car r)))))
            (cons (note-text-path n) r)))
        (call-with-notes! #:tasks? #t
         (lambda (files)
           (with-note-texts! files (due (task-formats-of (map (lambda (f) (string->path (cadr (grant-request f)))) files)))
             (lambda (found)
               (for ([f (in-list found)]) (tell-of! (car f) (cadr f) (cddr f) day))
               (void (done))))))])]))

(define (tell-of! path d on today)
  (define at (string-append (let ([words (day-in-words on (number->day today))]) (if (= (day->number on) today) "At " (string-append words " at "))) (clock-words (dated-time d))))
  (define body (format "~a  \u2013 ~a" at (stem-of path)))
  (define (go!)
    (call-soon (lambda ()
                 (define view (open-file! path))
                 (define text (open-text path))
                 (when view (update-view! view #:selection (selection-cursor (min (dated-place d) (if text (string-length text) 0))))))))
  ;; macOS has none for a program that is not a bundle, as when it is run from its source
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the desktop did not show a reminder: ~a" (exn-message e)))])
    (notify! (notification (dated-title d) #:body body #:action (action 'go-to-reminder "Show" #:run go!))))
  (change-workspace! (message-change (make-message (format "~a: ~a" (dated-title d) body)))))

(define running #f)
(define (start-reminders!)
  (unless running
    (set! running
          (thread (lambda ()
                    (let loop ()
                      (call-soon (lambda ()
                                   (look-at-calendars!)
                                   (remind! (current-seconds))))
                      (sleep (- 60.5 (remainder (current-seconds) 60)))     ; just after the minute
                      (loop))))))
  (void))
