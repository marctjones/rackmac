#lang racket/base
;; Calendar files beside the notes (rackmac #771): the appointments of an .ics file that the person picked, which only show in the panel Today, and a file with
;; what has a day in the notes, for another calendar. A file is only ever one on this computer: nothing is fetched. What is read of it is words and times, by
;; rackmac-notes/calendar.rkt, on a thread of its own.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" call-soon choose-file setting signal signal-peek signal-ref signal-set!)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/files.rkt" may-be-granted? write-whole-file!) (only-in "../rackmac-kernel/part/kernel.rkt" file-read)
         "../rackmac-notes/calendar.rkt" "../rackmac-notes/dated.rkt" (only-in "../rackmac-markdown/outline.rkt" date/c repeat) "date-words.rkt" "entries.rkt" "folders.rkt" "menus.rkt" "note-texts.rkt" "panel.rkt" "picked.rkt" "text-tasks.rkt" "workspace.rkt")
(provide add-calendar remove-calendars export-dates
         (contract-out
          [calendar-rows (-> (listof panel-item?))]           ; for Today; a signal's value
          ;; Reads the files again that changed, or all when it is another day. For the window's thread.
          [look-at-calendars! (-> any)]
          [local-minutes (-> exact-integer? (values exact-integer? exact-nonnegative-integer?))]   ; seconds since 1970 -> the day's number and the minute here
          [clock-words (-> exact-nonnegative-integer? string?)]
          ;; What has a day in a note, or in a file that a part knows the tasks of, by its format. Only for the work of with-note-texts!.
          [dated-of (-> note-text? (or/c #f task-format?) (listof dated?))]
          [stem-of (-> path? string?)]))

(define (path-of file) (string->path (cadr (grant-request file))))
(define (stem-of path) (regexp-replace #rx"[.][^.]*$" (name-of path) ""))
(define (say! words) (change-workspace! (message-change (make-message words))))
(define (local-minutes seconds)
  (define d (seconds->date seconds))
  (values (day->number (format "~a-~a-~a" (date-year d) (date-month d) (date-day d))) (+ (* 60 (date-hour d)) (date-minute d))))
(define (clock-words minutes) (let ([two (lambda (n) (if (< n 10) (format "0~a" n) (number->string n)))]) (format "~a:~a" (two (quotient (modulo minutes 1440) 60)) (two (remainder minutes 60)))))

(define kept-dated (make-weak-hasheq))       ; note-text -> (cons format dateds)
(define (dated-of n format)
  (define had (hash-ref kept-dated n #f))
  (define text (note-text-text n))
  (cond
    [(and had (eq? (car had) format)) (cdr had)]
    [else
     (define its
       (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the days of ~a were not read: ~a" (note-text-path n) (exn-message e)) '())])
         (cond [(not format) (dated-in text)] [(task-format-dates format) => (lambda (dates) (filter-map as-dated (dates text)))] [else '()])))
     (hash-set! kept-dated n (cons format its))
     its]))
;; One of a part's. #f for a day that the calendar does not have.
(define (as-dated d)
  (define-values (day event?) (values (text-date-day d) (not (text-date-task? d))))
  (define r (text-date-repeats d))
  (and (date/c day)
       (dated (text-date-title d) (text-date-what d) (text-date-task? d) day (text-date-time d) (text-date-end-time d) (and r (repeat (first r) (second r) #f #f))
              ;; an event that repeats is known by its day too, since one heading can have several
              (and r event? (format "~a ~a ~a" (text-date-title d) day (text-date-time d))) (text-date-lead d) (text-date-place d))))

;; ---- appointments -----------------------------------------------------------------------------------

(define files (setting 'calendar-files '() #:contract (listof string?)))
(define appointments (signal '()))    ; (list day events)
(define seen #f)                       ; the day, and the facts of each file, that they were read for
(define reading? #f)
(define most-bytes 20000000)
(define (facts path) (and (file-exists? path) (list path (file-size path) (file-or-directory-modify-seconds path))))

(define (look-at-calendars!)
  (define day (today))
  (define now (cons day (map facts (signal-peek files))))
  (unless (or reading? (equal? now seen))
    (set! reading? #t)
    (define to-read (for/list ([f (in-list (cdr now))] #:when (and f (<= (second f) most-bytes))) (picked-grant (first f) 'file 'read)))
    (void
     (spawn-task #:name 'read-calendars
       (lambda (_w)
         (define found
           (for/list ([g (in-list to-read)] #:when g)
             (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a calendar file was not read: ~a" (exn-message e)) '())])
               (calendar-events (bytes->string/utf-8 (file-read g) #\?) #:from day #:to (number->day (+ 7 (day->number day))) #:local local-minutes))))
         (call-soon (lambda ()
                      (for ([g (in-list to-read)] #:when g) (revoke-grant! g))
                      (set! reading? #f)
                      (set! seen now)
                      (signal-set! appointments (list day (append* found))))))))))

(define (calendar-rows)
  (define now (signal-ref appointments))
  (cond
    [(or (null? now) (null? (second now))) '()]
    [else
     (define day (first now))
     (define-values (of-today later) (partition (lambda (e) (string<=? (event-day e) day)) (second now)))
     (define (row e)
       (define words (string-append (event-title e) (if (string=? (event-where e) "") "" (string-append "  \u2013 " (event-where e)))))
       (define when (string-append (if (string<=? (event-day e) day) "" (string-append (day-in-words (event-day e) day) " ")) (cond [(event-time e) => clock-words] [else ""])))
       (panel-item (list 'appointment (event-day e) (event-time e) words) (list words when) #f '() #f))
     (define (in-group title its open?) (if (null? its) '() (list (panel-item (list 'appointments title) (list (format "~a (~a)" title (length its)) "") #f (map row its) open?))))
     (append (in-group "Appointments Today" of-today #t) (in-group "Appointments, Next 7 Days" later #f))]))

(define-command (add-calendar)
  #:title "Show a &Calendar File in Today\u2026" #:repeatable? #f
  #:help "Shows the appointments of an .ics file, such as one that Outlook or Apple Calendar saved, above your tasks in Today. Rackmac only reads the file, and reads it again when it changes."
  (call-soon
   (lambda ()
     (choose-file #f 'open #:title "Choose a Calendar File"
                  (lambda (paths)
                    (when paths
                      (define path (written-path (first paths)))
                      (cond [(not (regexp-match? #px"(?i:[.](?:ics|ical|ifb|icalendar))$" path)) (tell! (format "\u201C~a\u201D is not a calendar file. Its name should end in .ics." (name-of (string->path path))))]
                            [(not (may-be-granted? (string->path path))) (tell! "This file cannot be shown.")]
                            [else
                             (unless (member path (signal-peek files)) (signal-set! files (append (signal-peek files) (list path))))
                             (look-at-calendars!)
                             (run-from-window! (active-view (signal-peek workspace-signal)) 'show-panel 'today)])))))))
(define-command (remove-calendars)
  #:title "Remove Calendar Files from Today" #:help "No longer shows appointments in Today. The files stay as they are." #:repeatable? #f
  #:applies (lambda (_ctx) (pair? (signal-ref files)))
  (call-soon (lambda () (signal-set! files '()) (look-at-calendars!))))

;; ---- for another calendar ---------------------------------------------------------------------------

(define-command (export-dates)
  #:title "E&xport Dates to a Calendar File\u2026" #:repeatable? #f
  #:help "Writes what has a day in your notes, tasks that are due and events, into an .ics file that Outlook, Apple Calendar and others open. It is a copy of now and does not follow the notes."
  (let ()
    (unless (any-notes-folder?) (raise-user-error "There is no folder of notes yet. Choose File > Add Notes Folder."))
    (call-soon
     (lambda ()
       (choose-file #f 'save #:name "Notes.ics" #:title "Export Dates"
                    (lambda (paths) (when paths (export! (simple-form-path (first paths))))))))))
(define (export! path)
  (call-with-notes! #:tasks? #t
   (lambda (files)
     (define formats (task-formats-of (map path-of files)))
     (define (entries notes _left-out)
       (for*/list ([n (in-list notes)] [d (in-list (dated-of n (hash-ref formats (note-text-path n) #f)))]) (calendar-entry d #:note (stem-of (note-text-path n)))))
     (with-note-texts! files entries
       (lambda (all)
         (with-handlers ([exn:fail? (lambda (e) (tell! (format "The calendar file was not written. ~a" (exn-message e))))])
           (cond [(null? all) (tell! "Nothing in your notes has a day, so no file was written.")]
                 [(not (may-be-granted? path)) (raise-user-error "It cannot be written there.")]
                 [else (write-whole-file! path (string->bytes/utf-8 (calendar-text all #:stamp (current-seconds))))
                       (say! (format "\u201C~a\u201D has ~a from your notes." (name-of path) (if (= 1 (length all)) "1 date" (format "~a dates" (length all)))))])))))))

(for ([item (in-list '((add-calendar 50 10) (remove-calendars 50 20) (export-dates 50 30)))])
  (void (register! 'menu-item (first item) (menu-item (first item) 'file (second item) (third item)))))
