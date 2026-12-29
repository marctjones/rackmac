#lang rackmac/part
;; The panel Agenda over all Org files in the person's folders of notes: what each day has, the open tasks, or the headings that a search finds. agenda.rkt and match.rkt say what those are; Rackmac
;; reads the files. A row goes to its heading, and its state and its days can be changed there, in a file that is open or not.
(require racket/list racket/string rackmac/days rackmac/elements rackmac/note-questions rackmac/shell "agenda.rkt" "match.rkt")
(provide add-agenda!)

;; What the panel shows: (list 'agenda day), from today on for #f, '(tasks) or (list 'search words).
(define asked (signal '(agenda #f)))
(define days-shown 7)

;; read-org: a text -> what parser.rkt makes of it. next, schedule, due: what the commands of the same names for the heading at the caret do: a reading, a place and, for the last two, what was typed
;; -> changes, a text that says why not, or #f.
(define (add-agenda! read-org next schedule due)
  (register! 'text-readers 'org (lambda (name text) (entries-in (read-org text) name)))
  (register! 'panel 'org-agenda
             (panel "Org Agenda" 'right rows #:type 'found-in-text #:columns '(("Heading" #f) ("When" 130))
                    #:empty "Nothing is planned. Headings of the .org files in your notes folders show here when they have a date or a state such as TODO."))
  (define (add! name title help order run . arguments)
    (register! 'command name (make-command name run #:title title #:help help #:repeatable? #f #:arguments arguments))
    (register! 'menu-item name (menu-item name 'view 25 order)))
  (define ((show! what) ctx . values)
    (signal-post! asked (apply what values))
    (void (run-named-command 'show-panel ctx 'org-agenda #t)))
  (add! 'org-agenda "Org A&genda" "Shows what the next seven days have, from all Org files in your notes folders." 10 (show! (lambda () '(agenda #f))))
  (add! 'org-agenda-from "Org Agenda from a Day\u2026" "Shows the seven days from another day on." 20
        (show! (lambda (words) (list 'agenda (or (day-from-words words (today)) (error (not-a-day words))))))
        (make-argument 'day day-type #:prompt "Seven days from (Monday, next month, Dec 21)"))
  (add! 'org-open-tasks "Open Org Tas&ks" "Lists every heading with a state that is not done, from all Org files in your notes folders." 30 (show! (lambda () '(tasks))))
  (add! 'org-search "Search Org &Headings\u2026" "Finds headings by their tags, states and properties, in the way that Org writes such a search." 40
        (show! (lambda (words)
                 (define its (read-match words (day-number (today)) (clock-time)))
                 (when (string? its) (error its))
                 (list 'search words)))
        (make-argument 'words string-type #:prompt "Search, such as +work-later, PRIORITY=\"A\", DEADLINE<=\"<+1w>\" or /WAIT"
                       #:default (lambda (_ctx) (let ([now (signal-peek asked)]) (if (eq? (first now) 'search) (second now) "")))))
  (define (add-change! name title help edit . more)
    (register! 'command name
               (make-command name (lambda (_ctx found . values) (change-heading! found (lambda (d place) (apply edit d place values)) read-org))
                             #:title title #:help help #:repeatable? #f #:applies on-heading? #:arguments (cons (make-argument 'heading found-in-text-type #:from-subject? #t) more))))
  (add-change! 'org-next-state-there "Next State" "Gives the task its next state, in its file. One that repeats goes to its next date when it is done." next)
  (add-change! 'org-schedule-there "Scheduled\u2026" "Says from which day on you mean to do this, in its file." schedule
               (make-argument 'day day-type #:prompt "Scheduled (tomorrow, Friday, in 2 weeks, Dec 21, none)"))
  (add-change! 'org-deadline-there "Deadline\u2026" "Says when this is due, in its file." due
               (make-argument 'day day-type #:prompt "Due (tomorrow, Friday, in 2 weeks, Dec 21, none)")))

(define (own? v) (and (found-in-text? v) (eq? (read-text-kind (found-in-text-text v)) 'org)))
(define (on-heading? ctx) (and (found-in-text-in ctx 'org) #t))
;; Beside the person's typing, since the whole file is read for it.
(define (change-heading! found edit read-org)
  (unless (own? found) (error "This is no heading of an Org file."))
  (define not-changed (format "\u201C~a\u201D was not changed" (found-in-text-title found)))
  (void (start-work
    (lambda ()
      (define t (found-in-text-text found))
      (define changes (with-handlers ([exn:fail? exn-message]) (edit (read-org (read-text-text t)) (found-in-text-place found))))
      (cond [(string? changes) (tell-person! (format "~a: ~a" not-changed changes))]
            [(pair? changes) (change-read-text! t (map (lambda (c) (list (first c) (second c) (string->immutable-string (third c)))) changes) not-changed)])))))

;; ---- rows ---------------------------------------------------------------------------------------------

(define last-rows (box #f))            ; (cons what they were made of, the rows)
(define (rows ctx)
  (define texts (texts-read ctx 'org))
  (define what (signal-ref asked))
  (cond
    [(not texts) (list (said 'looking "Looking\u2026"))]
    [else
     (define key (list texts what (today)))
     (define had (unbox last-rows))
     (cond [(and had (andmap (lambda (a b) (or (eq? a b) (and (string? a) (equal? a b)))) (car had) key)) (cdr had)]
           [else (define made (made-rows texts what (day-number (today))))
                 (set-box! last-rows (cons key made))
                 made])]))
(define (said key words) (panel-item key (list words "") #f '() #f))
(define (made-rows texts what now)
  (define all (for*/list ([t (in-list texts)] #:when (read-text-data t) [e (in-list (read-text-data t))]) (cons e t)))
  (define text-of (for/hasheq ([p (in-list all)]) (values (car p) (cdr p))))
  (define (row key e words) (let ([title (shown-title e)]) (panel-item key (list title words) (found-in-text (hash-ref text-of e) (entry-place e) title) '() #f)))
  (define (by-file entries)            ; under the name of each file that has some
    (for*/list ([t (in-list texts)] [its (in-value (filter (lambda (e) (eq? (hash-ref text-of e) t)) entries))] #:when (pair? its))
      (panel-item (list 'file (read-text-name t)) (list (format "~a (~a)" (read-text-name t) (length its)) "") #f
                  (for/list ([e (in-list its)]) (row (list (entry-title e) (entry-level e)) e (planned-words e now))) #t)))
  (define (found-row words entries) (said 'about (format "~a: ~a" words (length entries))))
  (case (first what)
    [(agenda)
     (define from (if (second what) (day-number (second what)) now))
     (for/list ([lines (in-list (days-of-agenda (map car all) from days-shown now))] [day (in-naturals from)] #:when (or (pair? lines) (= day now)))
       (panel-item (list 'day day) (list (day-title day now) "") #f
                   (if (null? lines) (list (said 'nothing "Nothing")) (for/list ([l (in-list lines)]) (row (list (entry-title (shown-entry l)) (shown-what l)) (shown-entry l) (when-words l))))
                   #t))]
    [(tasks) (by-file (sort (filter (lambda (e) (and (entry-state e) (not (entry-done? e)))) (map car all)) string<? #:key (lambda (e) (or (entry-priority e) "B"))))]
    [else
     (define finds? (read-match (second what) now (clock-time)))
     (define its (filter finds? (map car all)))
     (cons (found-row (second what) its) (by-file its))]))

(define weekdays '("Thursday" "Friday" "Saturday" "Sunday" "Monday" "Tuesday" "Wednesday"))
(define (day-title day now)
  (string-append (cond [(= day now) "Today, "] [(= day (add1 now)) "Tomorrow, "] [else ""]) (list-ref weekdays (modulo day 7)) " " (day-of day)))
(define (days n) (if (= n 1) "1 day" (format "~a days" n)))
(define (when-words l)
  (define what (shown-what l))
  (define words
    (cond [(not what) ""]
          [(eq? (first what) 'part) (format "day ~a of ~a" (second what) (third what))]
          [else (define n (second what))
                (define due? (eq? (first what) 'deadline))
                (cond [(zero? n) (if due? "due" "scheduled")] [(positive? n) (format "due in ~a" (days n))] [due? (format "due ~a ago" (days (- n)))] [else (format "scheduled ~a ago" (days (- n)))])]))
  (string-append (or (shown-time l) "") (if (and (shown-time l) (not (string=? words ""))) ", " "") words))
(define (planned-words e now)          ; the day of a deadline, or the scheduled one
  (or (for*/or ([kind (in-list '(deadline scheduled))]) (for/or ([d (in-list (entry-dates e))]) (and (eq? (dated-kind d) kind) (string-append (if (eq? kind 'deadline) "due " "from ") (day-of (dated-from d))))))
      ""))
;; Without its dates, since the row says when; a link has its words.
(define (shown-title e)
  (define bare (regexp-replace* #px"\\[\\[[^]]*\\]\\[([^]]*)\\]\\]" (regexp-replace* #px"[ ]*[<[]\\d{4}-\\d\\d-\\d\\d[^]>]*[]>](?:--?[<[]\\d{4}-\\d\\d-\\d\\d[^]>]*[]>])?" (entry-title e) "") "\\1"))
  (define title (if (string=? (string-trim bare) "") "(no title)" (string-trim bare)))
  (string->immutable-string (string-append (if (entry-state e) (string-append (entry-state e) " ") "") title)))
