#lang racket/base
;; Time Tracking: start and stop a timer on whatever you are working on, and read the totals in hours
;; (the developers-and-modes plan, B4). The log is an ordinary Markdown note, `Time Log.md` in the first
;; Library folder, one list item per stretch of work, so it can be read, corrected and sent as it is:
;;
;;   - 2026-12-20 09:15-10:00 (0:45) Lease review
;;   - 2026-12-20 10:05-running Board minutes
;;
;; Only one timer runs at a time: starting a new one stops the running one, as a person would. A timer
;; left running when Rackmac quits is still running when it starts again, because the log says so.
;; The status bar shows the running timer; clicking it stops it.
;;
;; Written as an outside author would: rackmac/api, the Library's door, date-text and Racket's own
;; libraries (tests/time-tracking-test.rkt checks the imports).
(require racket/date racket/file racket/list racket/path racket/string
         "../api.rkt"                         ; an outside extension writes (require rackmac/api)
         "../date-text.rkt"                   ; ... (require rackmac/date-text)
         "library/api.rkt")                   ; ... and (require rackmac/ext/library/api)

(provide (struct-out time-entry) parse-time-entry time-entry-line entry-minutes
         minutes->text minutes->hours week-start time-totals
         time-log-path start-timer! stop-timer! running-entry time-report-text)

(declare-extension! #:name "Time Tracking" #:version "0.1" #:requires-api 1
                    #:doc "Start and stop a timer on what you are working on; read the totals in hours.")

(define-setting time-log-name
  #:contract (lambda (v) (and (string? v) (regexp-match? #px"^[^/\\\\:*?\"<>|]+\\.md$" v)))
  #:default "Time Log.md"
  #:doc "The file name of the time log note, in the first Library folder."
  #:category "Time Tracking"
  #:label "Time log note")

;; ---- the log's lines (pure) ------------------------------------------------------------------------------

;; date: "YYYY-MM-DD"; start, end: minutes after midnight (end #f while running); label: a string.
(struct time-entry (date start end label) #:transparent)

(define entry-rx #px"^\\s*[-*] (\\d{4}-\\d{2}-\\d{2}) (\\d{1,2}):(\\d{2})-(?:(\\d{1,2}):(\\d{2})(?: \\(\\d+:\\d{2}\\))?|running) (.+?)\\s*$")

(define (parse-time-entry line)
  (define m (regexp-match entry-rx line))
  (and m
       (let ([n (lambda (i) (and (list-ref m i) (string->number (list-ref m i))))])
         (and (< (n 2) 24) (< (n 3) 60)
              (or (not (n 4)) (and (< (n 4) 24) (< (n 5) 60)))
              (time-entry (list-ref m 1) (+ (* 60 (n 2)) (n 3))
                          (and (n 4) (+ (* 60 (n 4)) (n 5)))
                          (list-ref m 6))))))

(define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
(define (clock m) (format "~a:~a" (two (quotient m 60)) (two (remainder m 60))))

;; Minutes worked; a stretch that passes midnight counts to its end the next day. `now` is used for a
;; running entry (minutes after midnight, same day as the entry or later).
(define (entry-minutes e [now #f])
  (define end (or (time-entry-end e) now))
  (cond [(not end) 0]
        [(>= end (time-entry-start e)) (- end (time-entry-start e))]
        [else (- (+ end 1440) (time-entry-start e))]))

(define (minutes->text m) (format "~a:~a" (quotient m 60) (two (remainder m 60))))
;; Decimal hours to the tenth, the way time is billed: 0:45 is "0.8".
(define (minutes->hours m)
  (define tenths (quotient (+ (* m 10) 30) 60))
  (format "~a.~a" (quotient tenths 10) (remainder tenths 10)))

(define (time-entry-line e)
  (if (time-entry-end e)
      (format "- ~a ~a-~a (~a) ~a" (time-entry-date e) (clock (time-entry-start e))
              (clock (time-entry-end e)) (minutes->text (entry-minutes e)) (time-entry-label e))
      (format "- ~a ~a-running ~a" (time-entry-date e) (clock (time-entry-start e)) (time-entry-label e))))

;; The Monday on or before `day` ("YYYY-MM-DD").
(define (week-start day)
  (define secs (date->secs day))
  (define wd (date-week-day (seconds->date secs #f)))         ; 0 = Sunday
  (date-string* (- secs (* 86400 (modulo (- wd 1) 7)))))
(define (date->secs day)
  (define p (map string->number (string-split day "-")))
  (find-seconds 0 0 12 (caddr p) (cadr p) (car p) #f))
(define (date-string* secs)
  (define d (seconds->date secs #f))
  (format "~a-~a-~a" (date-year d) (two (date-month d)) (two (date-day d))))

;; ((label . minutes) ...) for the finished entries dated from..to (inclusive), most time first.
(define (time-totals entries from to)
  (define h
    (for/fold ([h (hash)]) ([e (in-list entries)]
                            #:when (and (time-entry-end e)
                                        (string<=? from (time-entry-date e))
                                        (string<=? (time-entry-date e) to)))
      (hash-update h (time-entry-label e) (lambda (v) (+ v (entry-minutes e))) 0)))
  (sort (hash->list h) (lambda (a b) (or (> (cdr a) (cdr b))
                                         (and (= (cdr a) (cdr b)) (string<? (car a) (car b)))))))

(define (report-section title rows)
  (define total (apply + (map cdr rows)))
  (string-append
   "## " title "\n\n"
   (if (null? rows)
       "Nothing recorded.\n\n"
       (string-append
        "| Work | Time | Hours |\n|---|---|---|\n"
        (string-append*
         (for/list ([r (in-list rows)])
           (format "| ~a | ~a | ~a |\n" (car r) (minutes->text (cdr r)) (minutes->hours (cdr r)))))
        (format "| **Total** | **~a** | **~a** |\n\n" (minutes->text total) (minutes->hours total))))))

(define (time-report-text entries today)
  (define monday (week-start today))
  (define last-monday (date-string* (- (date->secs monday) (* 7 86400))))
  (define last-sunday (date-string* (- (date->secs monday) 86400)))
  (string-append
   "# Time Report\n\n"
   (report-section (format "Today, ~a" today) (time-totals entries today today))
   (report-section (format "This week, from ~a" monday) (time-totals entries monday today))
   (report-section (format "Last week, ~a to ~a" last-monday last-sunday)
                   (time-totals entries last-monday last-sunday))
   "Hours are rounded to the tenth. A running timer is not counted until it stops.\n"))

;; ---- the log note ----------------------------------------------------------------------------------------

(define log-start "# Time Log\n\n")

(define (time-log-path)
  (define folders (library-folder-paths))
  (and (pair? folders) (path->string (build-path (car folders) (setting-ref 'time-log-name)))))

(define (open-tab-for path)
  (define want (simplify-path (path->complete-path path)))
  (for/first ([b (in-list (all-buffers))]
              #:when (and (text-buffer? b) (buffer-path b)
                          (equal? (simplify-path (path->complete-path (buffer-path b))) want)))
    b))

;; The log's text: its open tab's, else the file's, else "".
(define (log-text path)
  (define tab (open-tab-for path))
  (cond [tab (buffer-string tab)]
        [(file-exists? path) (file->string path)]
        [else ""]))

(define (log-entries path)
  (filter-map parse-time-entry (string-split (log-text path) "\n" #:trim? #f)))

;; Replaces the whole log text: one edit in its open tab (left unsaved, one Undo takes it back), or an
;; atomic write of the file.
(define (write-log! path new)
  (define tab (open-tab-for path))
  (cond
    [tab
     ;; Only the part that changed is replaced, so the caret and the rest of the note stay put.
     (define old (buffer-string tab))
     (define max-common (min (string-length old) (string-length new)))
     (define pre (or (for/first ([i (in-range max-common)]
                                 #:unless (char=? (string-ref old i) (string-ref new i))) i)
                     max-common))
     (define suf (or (for/first ([i (in-range (- max-common pre))]
                                 #:unless (char=? (string-ref old (- (string-length old) i 1))
                                                  (string-ref new (- (string-length new) i 1)))) i)
                     (- max-common pre)))
     (replace-range! pre (- (string-length old) suf) (substring new pre (- (string-length new) suf)) tab)]
    [else (call-with-atomic-output-file path (lambda (out _tmp) (write-string new out)))]))

(define (now-minutes)
  (define d (seconds->date ((current-clock))))
  (+ (* 60 (date-hour d)) (date-minute d)))

(define (running-entry [path (time-log-path)])
  (and path (for/last ([e (in-list (log-entries path))] #:unless (time-entry-end e)) e)))

;; The log text with every running line finished at `end` (minutes), and `add` appended when given.
(define (finish-running text end add)
  (define lines (string-split text "\n" #:trim? #f))
  (define finished
    (for/list ([l (in-list lines)])
      (define e (parse-time-entry l))
      (if (and e (not (time-entry-end e)))
          (time-entry-line (struct-copy time-entry e [end end]))
          l)))
  (define body (string-join finished "\n"))
  (cond
    [(not add) body]
    [else
     (define base (if (string=? (string-trim body) "") log-start body))
     (string-append base (if (or (string=? base "") (string-suffix? base "\n")) "" "\n") add "\n")]))

(define (no-folder) (message "Add a Library folder first: the time log lives in it.") #f)

;; Starts a timer on `label`, stopping any running one. Returns the log's path, or #f.
(define (start-timer! label)
  (define path (time-log-path))
  (define text (string-normalize-spaces (string-trim label)))
  (cond
    [(not path) (no-folder)]
    [(string=? text "") #f]
    [else
     (define e (time-entry (date-string) (now-minutes) #f text))
     (write-log! path (finish-running (log-text path) (now-minutes) (time-entry-line e)))
     (message "Timing \u201c~a\u201d. Stop Timer, or click the timer in the status bar, when you finish." text)
     path]))

;; Stops the running timer. Returns the finished entry, or #f when none was running.
(define (stop-timer!)
  (define path (time-log-path))
  (define running (and path (running-entry path)))
  (cond
    [(not path) (no-folder)]
    [(not running) (message "No timer is running.") #f]
    [else
     (define done (struct-copy time-entry running [end (now-minutes)]))
     (write-log! path (finish-running (log-text path) (now-minutes) #f))
     (message "Stopped \u201c~a\u201d after ~a." (time-entry-label done) (minutes->text (entry-minutes done)))
     done]))

;; ---- commands, status and report -------------------------------------------------------------------------

(define (current-note-title)
  (define b (current-buffer))
  (and b (text-buffer? b) (buffer-path b)
       (path->string (path-replace-extension (file-name-from-path (buffer-path b)) #""))))

(define-command (start-timer [label (ask-text "What are you working on?")])
  #:title "Start Timer\u2026"
  #:menu "Tools" #:menu-order 60
  #:aliases ("clock in" "track time" "timer" "start working on" "billable time")
  #:category "Time Tracking"
  #:help "Start timing what you are working on; a running timer stops first."
  #:doc "Ask what you are working on and add a running line to the Time Log note in your first Library folder. Only one timer runs at a time."
  (start-timer! label))

(define-command (time-current-note)
  #:title "Start Timer on This Note"
  #:menu "Tools" #:menu-order 61
  #:aliases ("clock in here" "track time on this note")
  #:category "Time Tracking"
  #:help "Start timing work on the note you are in, named by its title."
  #:when (lambda () (and (current-note-title) #t))
  (define t (current-note-title))
  (when t (start-timer! t)))

(define-command (stop-timer)
  #:title "Stop Timer"
  #:menu "Tools" #:menu-order 62
  #:aliases ("clock out" "stop tracking" "stop working")
  #:category "Time Tracking"
  #:help "Stop the running timer and record how long it ran."
  (stop-timer!))

(define-command (show-time-report)
  #:title "Time Report"
  #:menu "Tools" #:menu-order 63
  #:aliases ("time sheet" "timesheet" "hours this week" "billable hours" "clock report")
  #:category "Time Tracking"
  #:help "See the time recorded today, this week and last week, in hours."
  (define path (time-log-path))
  (cond
    [(not path) (no-folder)]
    [else
     (define b (or (for/first ([x (in-list (all-buffers))] #:when (equal? (send x get-name) "Time Report")) x)
                   (new-buffer! "Time Report")))
     (set-buffer-text! (time-report-text (log-entries path) (date-string)) b)
     (send b set-shown! #t)
     (set-current-buffer! b)]))

(define-command (open-time-log)
  #:title "Open Time Log"
  #:aliases ("time log" "edit time entries")
  #:category "Time Tracking"
  #:help "Open the Time Log note, to read or correct entries."
  (define path (time-log-path))
  (cond
    [(not path) (no-folder)]
    [else
     (unless (file-exists? path) (display-to-file log-start path))
     (set-current-buffer! (open-file! path))]))

;; The running timer, in the status bar; reading the log on each refresh is cheap (one small note).
(add-status-segment! 'time-tracking
  (lambda ()
    (define e (with-handlers ([exn:fail? (lambda (_) #f)]) (running-entry)))
    (and e (format "\u23F1 ~a ~a" (time-entry-label e) (minutes->text (entry-minutes e (now-minutes))))))
  #:command 'stop-timer
  #:hint "A timer is running. Click to stop it."
  #:priority 20)
