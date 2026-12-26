#lang racket/base
;; Days as a person types and reads them, for the tasks in notes (docs/OUTLINE-FORMAT.md, 5). A day is "2027-01-08" everywhere else. 12/11 is not taken, since
;; it is another day in another country.
(require racket/contract/base racket/list racket/string
         (only-in "../rackmac-markdown/outline.rkt" date-add-days date-add-months date-diff date-weekday date/c item-line->string item-line-field item-line-field-value item-line-kind item-line-title item-line? parse-date parse-item-line set-item-field transition-item-line workflow?))
(provide (contract-out
          [today (-> date/c)]                                    ; where the person is
          [clock-time (-> string?)]                              ; "14:03"
          [day-from-words (-> string? date/c (or/c #f date/c))]  ; "tomorrow", "next Friday", "in 2 weeks", "Dec 21"; the second is today
          [day-in-words (-> date/c date/c string?)]              ; short, seen from the second
          ;; The line of a task with `due friday` at its end, or before other fields there, as `due 2027-01-08`; #f when nothing changes.
          [due-in-numbers (-> string? date/c (or/c #f string?))]
          ;; A task's line as docs/OUTLINE-FORMAT.md reads it: a due or start day, or a priority, from among its words to the end; days and repeats as they are
          ;; written there; and for one that is closed without a day, today, or its next one when it repeats. #f when nothing changes.
          [fixed-task-line (-> item-line? workflow? date/c (or/c #f item-line?))]))

(define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
(define (today) (let ([d (seconds->date (current-seconds))]) (ymd (date-year d) (date-month d) (date-day d))))
(define (clock-time) (let ([d (seconds->date (current-seconds))]) (format "~a:~a" (two (date-hour d)) (two (date-minute d)))))
(define (ymd y m d) (format "~a-~a-~a" y (two m) (two d)))

(define weekdays '("sunday" "monday" "tuesday" "wednesday" "thursday" "friday" "saturday"))
(define months '("january" "february" "march" "april" "may" "june" "july" "august" "september" "october" "november" "december"))
;; Which one a name means, whole or its first three letters or more, or #f.
(define (index-in names word) (and (>= (string-length word) 3) (index-where names (lambda (n) (string-prefix? n word)))))

(define (day-from-words words now)
  (define t (string-foldcase (string-normalize-spaces words)))
  (define (after n unit)
    (define count (string->number n))
    (and (< count 10000)
         (case (string-ref unit 0) [(#\d) (date-add-days now count)] [(#\w) (date-add-days now (* 7 count))] [(#\m) (date-add-months now count)] [else (date-add-months now (* 12 count))])))
  ;; the next one after today
  (define (weekday word) (let ([n (index-in weekdays word)]) (and n (date-add-days now (add1 (modulo (- n (date-weekday now) 1) 7))))))
  ;; without a year, the next time that there is this day
  (define (month-day month day year)
    (define m (index-in months month))
    (define (in y) (let ([s (ymd y (add1 m) (string->number day))]) (and (parse-date s) s)))
    (define this-year (first (parse-date now)))
    (and m (if year (in (string->number year)) (let ([s (in this-year)]) (if (and s (string>=? s now)) s (in (add1 this-year)))))))
  (cond
    [(parse-date t) t]
    [(string=? t "today") now]
    [(string=? t "tomorrow") (date-add-days now 1)]
    [(string=? t "next week") (date-add-days now 7)]
    [(string=? t "next month") (date-add-months now 1)]
    [(string=? t "end of month") (let ([d (parse-date now)]) (date-add-days (date-add-months (ymd (first d) (second d) 1) 1) -1))]
    [(regexp-match #px"^in (\\d+) (days?|weeks?|months?|years?)$" t) => (lambda (m) (after (second m) (third m)))]
    [(regexp-match #px"^(?:(?:next|this|on) )?([a-z]+)$" t) => (lambda (m) (weekday (second m)))]
    [(regexp-match #px"^([a-z]+)[.]? (\\d{1,2})(?:st|nd|rd|th)?(?:,? (\\d{4}))?$" t) => (lambda (m) (month-day (second m) (third m) (fourth m)))]
    [(regexp-match #px"^(\\d{1,2})(?:st|nd|rd|th|[.])? (?:of )?([a-z]+)[.]?(?:,? (\\d{4}))?$" t) => (lambda (m) (month-day (third m) (second m) (fourth m)))]
    [else #f]))

(define (day-in-words day now)
  (define away (date-diff now day))
  (define-values (y m d) (apply values (parse-date day)))
  (cond [(= away 0) "Today"] [(= away 1) "Tomorrow"] [(= away -1) "Yesterday"]
        [(< 1 away 7) (string-titlecase (list-ref weekdays (date-weekday day)))]
        [else (string-append (number->string d) " " (string-titlecase (substring (list-ref months (sub1 m)) 0 3)) (if (= y (first (parse-date now))) "" (format " ~a" y)))]))

(define (due-in-numbers line now)
  (define at (let ([all (regexp-match-positions* #px"(?i:(?<=\\s)due)\\s+(?=\\S)" line)]) (and (pair? all) (last all))))
  (define words (if at (regexp-match-positions* #px"\\S+" line (cdr at)) '()))
  ;; as many words as make a day
  (for/or ([last-word (in-list (reverse (take words (min 5 (length words)))))])
    (define end (cdr last-word))
    (define day (day-from-words (substring line (cdr at) end) now))
    (define new (and day (string-append (substring line 0 (car at)) "due " day (substring line end))))
    (and new (not (string=? new line)) (item-line-field (parse-item-line new) 'due) new)))

;; ---- a line put right -----------------------------------------------------------------------------------

(define (fixed-task-line line wf now)
  (define (parse s) (parse-item-line s #:workflow wf))
  (define was (item-line->string line))
  (define repeats (parse (plain-repeat was)))
  (define with-repeat (if (and (item-line-field repeats 'every) (not (item-line-field line 'every))) (item-line->string repeats) was))
  (define dated (parse (or (due-in-numbers with-repeat now) with-repeat)))
  (define moved (for/fold ([l dated]) ([name (in-list '(due start priority))]) (at-the-end l name now parse)))
  (define kind (item-line-kind moved wf))
  (define closed
    (cond [(not (and (memq kind '(done cancelled)) (not (item-line-field moved 'done)))) moved]
          [else (define-values (l _again?) (transition-item-line moved wf kind now)) l]))
  (and (not (string=? (item-line->string closed) was)) closed))

(define (plain-repeat s)
  (define one (regexp-replace #px"(?<=\\s)every 1 (day|week|month|quarter|year)(?=\\s|$)" s "every \\1"))
  (regexp-replace #px"(?<=\\s)every other (day|week|month|quarter|year)(?=\\s|$)" one "every 2 \\1s"))

;; name: due, start or priority, when the line has none that counts. What is in code or in a link stays.
(define (at-the-end l name now parse)
  (define title (item-line-title l))
  (define open-text (regexp-replace* #px"`[^`]*`|\\[\\[[^]]*\\]\\]|\\[[^]]*\\]\\([^)]*\\)" title (lambda (s) (make-string (string-length s) #\nul))))
  (define found                       ; (list from to value)
    (cond
      [(item-line-field l name) #f]
      [(eq? name 'priority)
       (define m (regexp-match-positions #px"(?<=^|\\s)!(highest|high|medium|low|lowest)(?=\\s|$)" open-text))
       (and m (list (caar m) (cdar m) (string->symbol (substring title (add1 (caar m)) (cdar m)))))]
      [else
       (for*/or ([at (in-list (regexp-match-positions* (pregexp (format "(?i:(?<=^|\\s)~a)\\s+(?=\\S)" name)) open-text))]
                 [words (in-value (regexp-match-positions* #px"\\S+" open-text (cdr at)))]
                 [last-word (in-list (reverse (take words (min 5 (length words)))))])
         (define day (day-from-words (substring open-text (cdr at) (cdr last-word)) now))
         (and day (list (car at) (cdr last-word) day)))]))
  (cond
    [(not found) l]
    [else
     (define s (item-line->string l))
     (define start (caar (regexp-match-positions (regexp-quote title) s)))
     (define-values (before after) (values (string-trim (substring title 0 (first found)) #:left? #f) (string-trim (substring title (second found)) #:right? #f)))
     (define rest-of-it (string-append before (if (or (string=? before "") (string=? after "")) "" " ") after))
     (if (string=? (string-trim rest-of-it) "")
         l
         (set-item-field (parse (string-append (substring s 0 start) rest-of-it (substring s (+ start (string-length title))))) name (third found)))]))
