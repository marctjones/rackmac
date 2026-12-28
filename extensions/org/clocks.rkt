#lang rackmac/part
;; Time spent on headings: a line `CLOCK: [from]--[to] =>  1:30` for each time, as Org has them. One without an end is being timed now, so the file itself says what that is.
;; As in edits.rkt. Times are those of the clock on the wall, in minutes since 1970.
(require racket/list racket/string "parser.rkt" "edits.rkt" "dates.rkt" "links.rkt" "tables.rkt")
(provide timed-in start-timing stop-timing cancel-timing state-changed new-time-table update-time-tables periods)

(define moment "\\[(\\d{4}-\\d\\d-\\d\\d)[^]0-9\r\n]*(\\d{1,2}:\\d\\d)\\]")
(define clock-rx (pregexp (string-append "^[ \t]*(?i:clock):[ \t]*" moment "(?:--" moment ")?")))
(define length-rx #px"^[ \t]*(?i:clock):[ \t]*=>[ \t]+(\\d+):(\\d\\d)")
(define (minute-of day time) (+ (* 1440 (day-number day)) (minutes time)))
(define (moment-of day time) (string-append "[" (named day) " " time "]"))
(define (hours n) (format "~a:~a" (quotient n 60) (two (remainder n 60))))
(define (padded n) (let ([t (hours n)]) (string-append (make-string (max 0 (- 5 (string-length t))) #\space) t)))

;; ------------------------------------------------------------------------------------------------ what is being timed

;; Each heading with its own text and without the headings under it.
(define (of-each d proc) (map (lambda (p) (apply proc p)) (whole-headings d)))
;; line: where its clock line begins; end: where the time it began ends there.
(struct timed (heading title line end day time) #:transparent)
(define (all-timed d)
  (append*
   (of-each d
     (lambda (h s place)
       (for*/list ([c (in-list (nodes-of h 'clock))] [m (in-value (regexp-match-positions clock-rx s (node-begin c)))] #:when (and m (not (fourth m))))
         (define (word k) (substring s (car (list-ref m k)) (cdr (list-ref m k))))
         (timed place (title-of s h) (+ place (node-begin c)) (+ place (cdar m)) (word 1) (word 2)))))))
(define (timed-in d)                   ; -> (list title place day time) of the first, or #f
  (define all (all-timed d))
  (and (pair? all) (let ([t (first all)]) (list (timed-title t) (timed-heading t) (timed-day t) (timed-time t)))))

(define (ended s t day now)            ; -> a change, or a text that says why not
  (define spent (- (minute-of day now) (minute-of (timed-day t) (timed-time t))))
  (if (negative? spent)
      (format "\u201C~a\u201D is timed from ~a ~a, which is still to come. Correct that time first." (timed-title t) (timed-day t) (timed-time t))
      (list (timed-end t) (words-end s (timed-end t)) (string-append "--" (moment-of day now) " => " (padded spent)))))
(define (ends s all day now)
  (define changes (for/list ([t (in-list all)]) (ended s t day now)))
  (or (findf string? changes) changes))

(define (stop-timing d day now)
  (define all (all-timed d))
  (and (pair? all) (ends (org-text-text d) all day now)))

;; The heading at `place` is timed from now on, and nothing else in the file is.
(define (start-timing d place day now)
  (define s (org-text-text d))
  (define h (heading-at d place))
  (define all (all-timed d))
  (define others (ends s all day now))
  (cond
    [(not h) #f]
    [(findf (lambda (t) (= (timed-heading t) (node-begin h))) all) (format "\u201C~a\u201D is being timed already." (title-of s h))]
    [(string? others) others]
    [else
     (define newline (newline-at s (node-begin h)))
     (define line (string-append "CLOCK: " (moment-of day now) newline))
     (define book (findf (lambda (c) (logbook? s c)) (own-elements h)))
     (define its
       (cond
         [book (define at (min (string-length s) (add1 (line-end s (node-begin book) (string-length s)))))
               (list at at (string-append (indent-at s (node-begin book)) line))]
         [else (define at (after-head s h))
               ;; in line with the days or the properties above it
               (define above (line-start s (sub1 at)))
               (define indent (if (= above (node-begin h)) "" (indent-at s above)))
               (list at at (string-append (if (char=? (string-ref s (sub1 at)) #\newline) "" newline) indent ":LOGBOOK:" newline indent line indent ":END:" newline))]))
     (sort (cons its others) < #:key first)]))
(define (logbook? s c) (and (eq? (node-type c) 'drawer) (regexp-match? #px"^[ \t]*:(?i:logbook):" s (node-begin c))))

;; The lines go, and a drawer that had nothing else goes with its line.
(define (cancel-timing d)
  (define s (org-text-text d))
  (define all (all-timed d))
  (define (line-after i) (min (string-length s) (add1 (line-end s i (string-length s)))))
  (define books (filter (lambda (c) (logbook? s c)) (nodes-of (org-text-tree d) 'drawer)))
  (and (pair? all)
       (for/list ([t (in-list all)])
         (define-values (from to) (values (timed-line t) (line-after (timed-line t))))
         (define alone (findf (lambda (b) (and (= (line-after (node-begin b)) from) (regexp-match? #px"^[ \t]*:(?i:end):" s to))) books))
         (if alone (list (node-begin alone) (line-after to) "") (list from to "")))))

;; `change-state` of dates.rkt, which also ends the time of a task that is done now, as Emacs does.
(define (state-changed d place word day now)
  (define changes (change-state d place word day now))
  (define h (heading-at d place))
  (define its (if (and h word (member word (settings-done (org-text-settings d)))) (filter (lambda (t) (= (timed-heading t) (node-begin h))) (all-timed d)) '()))
  (define end (ends (org-text-text d) its day now))
  (if (and (pair? changes) (pair? end)) (sort (append changes end) < #:key first) changes))

;; ------------------------------------------------------------------------------------------------ periods

(define periods '(("Everything" . #f) ("Today" . "today") ("Yesterday" . "yesterday") ("This Week" . "thisweek") ("Last Week" . "lastweek") ("This Month" . "thismonth") ("Last Month" . "lastmonth")
                  ("This Year" . "thisyear") ("Last Year" . "lastyear")))
(define months '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
(define weekdays '("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"))
(define (monday-of n) (- n (modulo (+ n 3) 7)))

;; What Org calls a block: a word, a day, a month, a week or a year. -> (list from to words), days as numbers and `to` the one after the last; or #f
(define (period-of words today)
  (define n (day-number today))
  (define-values (year month _day) (apply values (day-parts today)))
  (define (a-day n) (define-values (y m d) (apply values (day-parts (day-of n))))
    (list n (add1 n) (format "~a, ~a ~a, ~a" (list-ref weekdays (- n (monday-of n))) (list-ref months (sub1 m)) (two d) y)))
  (define (a-week n)
    (define monday (monday-of n))
    (define year (first (day-parts (day-of (+ monday 3)))))         ; that of its Thursday, as ISO 8601 counts
    (list monday (+ monday 7) (format "week ~a-W~a" year (two (add1 (quotient (- (+ monday 3) (days year 1 1)) 7))))))
  (define (a-month y m) (list (days y m 1) (if (= m 12) (days (add1 y) 1 1) (days y (add1 m) 1)) (format "~a ~a" (list-ref months (sub1 m)) y)))
  (define (a-year y) (list (days y 1 1) (days (add1 y) 1 1) (format "the year ~a" y)))
  (define (numbers rx) (let ([m (regexp-match rx words)]) (and m (map string->number (rest m)))))
  (case words
    [("today") (a-day n)]
    [("yesterday") (a-day (sub1 n))]
    [("thisweek") (a-week n)]
    [("lastweek") (a-week (- n 7))]
    [("thismonth") (a-month year month)]
    [("lastmonth") (if (= month 1) (a-month (sub1 year) 12) (a-month year (sub1 month)))]
    [("thisyear") (a-year year)]
    [("lastyear") (a-year (sub1 year))]
    [else
     (cond [(numbers #px"^(\\d{4})-(\\d\\d)-(\\d\\d)$") => (lambda (its) (define n (apply days its)) (and (string=? (day-of n) words) (a-day n)))]
           [(numbers #px"^(\\d{4})-(\\d\\d)$") => (lambda (its) (and (<= 1 (second its) 12) (apply a-month its)))]
           [(numbers #px"^(\\d{4})-[wW](\\d\\d?)$") => (lambda (its) (and (<= 1 (second its) 53) (a-week (+ (monday-of (days (first its) 1 4)) (* 7 (sub1 (second its)))))))]
           [(numbers #px"^(\\d{4})$") => (lambda (its) (apply a-year its))]
           [else #f])]))

;; ------------------------------------------------------------------------------------------------ tables of time

;; How many minutes the heading h itself took in the period, or ever for #f. A line that only says how long it was counts always.
(define (spent s h period)
  (for/sum ([c (in-list (nodes-of h 'clock))])
    (define m (regexp-match clock-rx s (node-begin c)))
    (define said (regexp-match length-rx s (node-begin c)))
    (cond [(and m (fourth m))
           (define-values (from to) (values (minute-of (second m) (third m)) (minute-of (fourth m) (fifth m))))
           (max 0 (- (if period (min to (* 1440 (second period))) to) (if period (max from (* 1440 (first period))) from)))]
          [said (+ (* 60 (string->number (second said))) (string->number (third said)))]
          [else 0])))
;; Each heading with what it and all under it took: (list level title place minutes)
(define (totals d period)
  (define all (of-each d (lambda (h s place) (list (first (node-facts h)) (title-of s h) place (spent s h period)))))
  (define-values (done _open)
    ;; from the last one up; open: (cons level minutes) of those after it that no heading has taken in yet, the nearest first
    (for/fold ([done '()] [open '()]) ([h (in-list (reverse all))])
      (define-values (under others) (splitf-at open (lambda (o) (> (car o) (first h)))))
      (define sum (+ (fourth h) (for/sum ([u (in-list under)]) (cdr u))))
      (values (cons (list (first h) (second h) (third h) sum) done) (cons (cons (first h) sum) others))))
  done)
(define (days-and-hours n) (if (< n 1440) (hours n) (format "~ad ~a" (quotient n 1440) (hours (remainder n 1440)))))

(define usual-levels 2)
;; What stands in such a block, by the words after its name; or a text that says why it cannot be made.
(define (table-lines d place words day now)
  (define given (regexp-match* #px":([^\\s]+)(?:[ \t]+(\"[^\"]*\"|[^\\s:][^\\s]*))?" words #:match-select rest))
  (define (its name) (let ([g (assoc name given)]) (and g (second g) (not (string=? (second g) "nil")) (string-trim (second g) "\""))))
  (define strange (findf (lambda (g) (not (member (first g) '("scope" "maxlevel" "block")))) given))
  (define-values (scope block levels) (values (or (its "scope") "file") (its "block") (or (its "maxlevel") (number->string usual-levels))))
  (define period (and block (period-of block day)))
  (define around (heading-at d place))
  (cond
    [strange (format "This table of time asks for :~a, which Rackmac does not know. It was left as it is." (first strange))]
    [(not (member scope '("file" "subtree"))) (format "This table of time is of :scope ~a, and Rackmac only knows file and subtree. It was left as it is." scope)]
    [(and block (not period)) (format "This table of time is of :block ~a, which Rackmac does not know. It was left as it is." block)]
    [(not (regexp-match? #px"^\\d{1,3}$" levels)) (format "This table of time has :maxlevel ~a, which is no number. It was left as it is." levels)]
    [else
     (define most (string->number levels))
     (define all (totals d period))
     (define in-scope (if (and (string=? scope "subtree") around) (filter (lambda (h) (and (<= (node-begin around) (third h)) (< (third h) (node-end around)))) all) all))
     (define total
       (let loop ([hs in-scope] [level #f] [sum 0])          ; those that are under no other one of these
         (cond [(null? hs) sum] [(and level (> (first (first hs)) level)) (loop (rest hs) level sum)] [else (loop (rest hs) (first (first hs)) (+ sum (fourth (first hs))))])))
     (define shown (filter (lambda (h) (and (positive? (fourth h)) (<= (first h) most))) in-scope))
     (define columns (apply max 1 (map first shown)))
     (define (row title level minutes [mark ""])
       (cons title (for/list ([k (in-range 1 (add1 columns))]) (if (= k level) (string-append mark (days-and-hours minutes) mark) ""))))
     (define rule (add1 columns))
     (define rows
       (append (list (list* "Headline" "Time" (make-list (sub1 columns) "")) rule (row "*Total time*" 1 total "*"))
               (if (positive? total) (list rule) '())
               (for/list ([h (in-list shown)])
                 (define-values (level title) (values (first h) (string-replace (second h) "|" "\\vert{}")))
                 (row (if (= level 1) title (string-append "\\_" (make-string (* 2 (sub1 level)) #\space) title)) level (fourth h)))))
     (cons (string-append "#+CAPTION: Clock summary at " (moment-of day now) (if period (format ", for ~a." (third period)) "")) (lines-of rows))]))

(define begin-rx #px"^([ \t]*)#\\+(?i:begin):[ \t]*clocktable(?![^ \t\r\n])([^\r\n]*)")
(define (update-time-tables d day now)
  (define s (org-text-text d))
  (define all (for*/list ([b (in-list (nodes-of (org-text-tree d) 'dynamic-block))] [m (in-value (regexp-match begin-rx s (node-begin b)))] #:when m) (cons b m)))
  (define changes
    (for/list ([its (in-list all)])
      (define-values (b indent words) (values (car its) (third its) (fourth its)))
      (define newline (newline-at s (node-begin b)))
      (define from (add1 (line-end s (node-begin b) (string-length s))))
      (define to (if (node-inside b) (max from (node-inside-end b)) from))
      (define lines (table-lines d (node-begin b) words day now))
      (cond [(string? lines) lines]
            [(regexp-match? #px"(?mi:^[ \t]*#\\+tblfm:)" s from to) "This table of time has formulas, which Rackmac does not work out. It was left as it is."]
            [else (define new (string-append* (map (lambda (l) (string-append indent l newline)) lines)))
                  (if (string=? new (substring s from to)) #f (list from to new))])))
  (and (pair? all) (or (findf string? changes) (filter values changes))))

;; A new one below the line at `place`, or in place of it when it is empty.
(define (new-time-table d place period day now)
  (define s (org-text-text d))
  (define words (string-append ":scope file :maxlevel 3" (if period (string-append " :block " period) "")))
  (define newline (newline-at s place))
  (define end (words-end s place))
  (define start (line-start s place))
  (define empty? (= (blank-from s start) end))
  (define text (string-join (append (list (string-append "#+BEGIN: clocktable " words)) (table-lines d place words day now) (list "#+END:")) newline))
  (moved (list (if empty? (list start end text) (list end end (string-append newline text)))) (if empty? start (+ end (string-length newline)))))
