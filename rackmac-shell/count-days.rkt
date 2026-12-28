#lang racket/base
;; Count Days (rackmac #1020): how many days there are between two, or which day is so many days or working days from another, answered while it is typed, with how it was
;; counted. Which days are holidays says a calendar file that the person picked. It is only read. The counting is rackmac-notes/day-count.rkt's.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" button call-soon column computed format-date row set-clipboard-text! setting signal signal-peek signal-ref signal-set! text text-field)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-markdown/outline.rkt" date/c parse-date) "../rackmac-notes/calendar.rkt" "../rackmac-notes/day-count.rkt"
         (only-in "date-words.rkt" day-from-words today) (only-in "days.rkt" not-a-day) "entries.rkt" (only-in "folders.rkt" name-of) "menus.rkt" "note-calendar.rkt" "picker.rkt")
(provide count-days
         (contract-out
          ;; Two texts, the answer and how it was counted, or #f and what to type. from: words for a day; to: for a day, or for how far away it is. now: today.
          ;; holidays: day -> name, or #f when the person has no file with them.
          [count-in-words (-> string? string? date/c (or/c #f (hash/c date/c string?)) (list/c (or/c #f string?) string?))]
          ;; The words for a whole day, as this computer writes one.
          [whole-day (-> date/c string?)]))

(define (in-style d style) (let-values ([(y m d) (apply values (parse-date d))]) (format-date (date 0 0 0 d m y 0 0 #f 0) style)))
(define (whole-day d) (in-style d 'full))
(define (counted n what) (format "~a ~a~a" n what (if (= n 1) "" "s")))
(define (distance-in-words d)
  (string-append (counted (distance-count d) (if (eq? (distance-unit d) 'working-day) "working day" (symbol->string (distance-unit d)))) (if (distance-before? d) " before " " after ")))

(define (count-in-words from-words to-words now holidays)
  (define from (day-from-words from-words now))
  (define far (distance-from-words to-words))
  ;; a day without a year is the next one after the day that is counted from
  (define to (and from (not far) (day-from-words to-words (if (and (string>? from now) (regexp-match? #px"\\d" to-words)) from now))))
  (define known (or holidays (hash)))
  (cond
    [(string=? (string-trim from-words) "") (list #f "Type the day to count from, such as today, Jan 4 or 2027-01-04.")]
    [(not from) (list #f (not-a-day from-words))]
    [(string=? (string-trim to-words) "") (list #f "Type another day, or how far away it is, such as 30 days, 10 working days or 2 weeks before.")]
    [far
     (define day (day-at from far known))
     (cond [(not day) (list #f "That is too far away to count.")]
           [else
            (list (whole-day day)
                  (how from day holidays
                       (string-append (distance-in-words far) (whole-day from) (if (eq? (distance-unit far) 'day) "" (format ", which is ~a" (counted (days-between from day) "day"))) ".")
                       (if (working-day? day known) #f
                           (format "It is ~a. The next working day is ~a." (cond [(hash-ref known day #f) => (lambda (name) (format "a holiday, ~a" name))] [else "at a weekend"])
                                   (whole-day (or (day-at day (distance 1 'working-day #f) known) day))))))])]
    [(not to) (list #f (format "\u201C~a\u201D is not a day, and not how far away one is. Try Mar 3, 30 days, 10 working days or 2 weeks before." to-words))]
    [(string=? from to) (list "It is the same day." (whole-day from))]
    [else
     (define days (days-between from to))
     (define-values (weeks more) (quotient/remainder days 7))
     (list (string-append (counted days "day") ", or " (counted (working-days-between from to known) "working day"))
           (how from to holidays
                (format "From ~a to ~a~a." (whole-day from) (whole-day to)
                        (cond [(zero? weeks) ""] [(zero? more) (format ", which is ~a" (counted weeks "week"))] [else (format ", which is ~a and ~a" (counted weeks "week") (counted more "day"))]))
                #f))]))
;; How it was counted, a sentence on each line. first-words: of what. more: another sentence, or #f.
(define (how from to holidays first-words more)
  (define left-out (if holidays (holidays-between from to holidays) '()))
  (define most-named 6)
  (define names (for/list ([h (in-list (take left-out (min most-named (length left-out))))]) (format "~a (~a)" (cdr h) (in-style (car h) 'medium))))
  ;; a calendar file seldom has every year
  (define years (let ([y (lambda (d) (first (parse-date d)))]) (range (min (y from) (y to)) (add1 (max (y from) (y to))))))
  (define has (for/hasheqv ([day (in-hash-keys (or holidays (hash)))]) (values (first (parse-date day)) #t)))
  (define without (filter (lambda (y) (not (hash-ref has y #f))) years))
  (string-join
   (filter values
           (list first-words more
                 "The day that is counted from is not itself counted, and the last one is. Working days are Monday to Friday."
                 (cond [(not holidays) "Holidays count as working days: there is no calendar file with them yet."]
                       [(null? left-out) "No holiday falls on one of them."]
                       [else (format "~a left out: ~a~a." (if (null? (rest left-out)) "1 holiday is" (format "~a holidays are" (length left-out))) (string-join names ", ")
                                     (if (> (length left-out) most-named) (format " and ~a more" (- (length left-out) most-named)) ""))])
                 (and holidays (pair? without)
                      (format "Your calendar file has no holidays in ~a." (if (> (length without) 3) (format "~a of these years" (length without)) (string-join (map number->string without) ", "))))))
   "\n"))

;; ---- the holidays -----------------------------------------------------------------------------------

(define file (setting 'holidays-file #f #:contract (or/c #f string?)))
(define holidays (signal #f))          ; day -> name, or #f without a file
(define around 10)                     ; years before and after now that are read

;; What lasts whole days is one. What has a time is an appointment.
(define (read-holidays!)
  (define path (signal-peek file))
  (define year (first (parse-date (today))))
  (cond
    [(not path) (signal-set! holidays #f)]
    [else
     (read-calendars! (list path) (list (cons (format "~a-01-01" (- year around)) (format "~a-12-31" (+ year around))))
       (lambda (found)
         (when (equal? path (signal-peek file))
           (signal-set! holidays
             (for*/hash ([e (in-list (first (first found)))] #:unless (event-time e) [n (in-range (day->number (event-day e)) (add1 (day->number (event-end-day e))))])
               (values (number->day n) (event-title e)))))))]))

;; ---- the question -----------------------------------------------------------------------------------

(define (asking)
  (define from (signal "today"))
  (define to (signal ""))
  (define answer (computed (lambda () (count-in-words (signal-ref from) (signal-ref to) (today) (signal-ref holidays)))))
  (define (field its name placeholder) (text-field its #:name name #:placeholder placeholder #:on-edit (lambda (s) (signal-set! its s))))
  (define (copy! . _) (let ([a (signal-peek answer)]) (when (first a) (set-clipboard-text! (string-append (first a) "\n" (second a))))))
  (column #:grow 1 #:gap 8 #:align 'stretch
          (text "From") (field from "From" "today, Jan 4, 2027-01-04")
          (text "To, or how far") (field to "To, or how far" "Mar 3, 30 days, 10 working days, 2 weeks before")
          (text (computed (lambda () (or (first (signal-ref answer)) ""))) #:style-class 'heading #:wrap? #t #:live 'polite)
          (text (computed (lambda () (second (signal-ref answer)))) #:wrap? #t #:foreground 'text-2 #:live 'polite)
          (row #:gap 8
               (button "Copy Answer" #:enabled? (computed (lambda () (and (first (signal-ref answer)) #t))) #:action copy!)
               (button "Holidays\u2026" #:action choose-holidays!)
               (button "No Holidays" #:visible? (computed (lambda () (and (signal-ref file) #t))) #:action (lambda () (signal-set! file #f) (read-holidays!))))
          (text (computed (lambda () (let ([path (signal-ref file)]) (if path (string-append "Holidays: " (name-of (string->path path))) "")))) #:font 'caption #:foreground 'text-2)))
(define (choose-holidays!) (choose-calendar! "Choose a Calendar File with Holidays" (lambda (path) (signal-set! file path) (read-holidays!))))

(define-command (count-days)
  #:title "Count &Days\u2026" #:repeatable? #f
  #:help "Counts the days and the working days between two days, or says which day is so many days, working days, weeks or months from another."
  (call-soon (lambda () (read-holidays!) (void (show-over! "Count Days" asking void)))))
(void (register! 'menu-item 'count-days (menu-item 'count-days 'tools 5 15)))
