#lang rackmac/part
;; Dates: when a task is planned or due, what its repeats do when it is done, and a date in the text. As in edits.rkt. A day is "2027-01-08".
(require racket/list racket/string "parser.rkt" "edits.rkt")
(provide named set-planning planned-at planned stamp-of change-state set-date date-at stamps-of property add-properties
         own-elements after-head indent-at days day-of day-parts day-number minutes two)

;; ------------------------------------------------------------------------------------------------ days as numbers

(define (days y m d)                   ; from 1970-01-01, in the calendar of today
  (define y* (if (<= m 2) (sub1 y) y))
  (define era (floor (/ y* 400)))
  (define of-era (- y* (* era 400)))
  (define of-year (+ (quotient (+ (* 153 (+ m (if (> m 2) -3 9))) 2) 5) (sub1 d)))
  (+ (* era 146097) (* of-era 365) (quotient of-era 4) (- (quotient of-era 100)) of-year -719468))
(define (day-of n)                     ; -> "2027-01-08"
  (define z (+ n 719468))
  (define era (floor (/ z 146097)))
  (define doe (- z (* era 146097)))
  (define yoe (quotient (- doe (quotient doe 1460) (- (quotient doe 36524)) (quotient doe 146096)) 365))
  (define doy (- doe (- (+ (* 365 yoe) (quotient yoe 4)) (quotient yoe 100))))
  (define mp (quotient (+ (* 5 doy) 2) 153))
  (define m (if (< mp 10) (+ mp 3) (- mp 9)))
  (written-day (+ yoe (* era 400) (if (<= m 2) 1 0)) m (add1 (- doy (quotient (+ (* 153 mp) 2) 5)))))
(define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
(define (written-day y m d) (string-append (make-string (max 0 (- 4 (string-length (number->string y)))) #\0) (format "~a-~a-~a" y (two m) (two d))))
(define (day-parts day) (map string->number (string-split day "-")))
(define (day-number day) (apply days (day-parts day)))
(define (named day) (string-append day " " (list-ref '("Thu" "Fri" "Sat" "Sun" "Mon" "Tue" "Wed") (modulo (day-number day) 7))))

;; ------------------------------------------------------------------------------------------------ timestamps

;; day, the time or a range of times as text or #f, and what else stands in it: repeats and how long before it is to be seen.
(define stamp-rx #px"^([<[])(\\d{4}-\\d\\d-\\d\\d)(?:[ ]+[^]+0-9>\r\n -]+)?(?:[ ]+(\\d{1,2}:\\d\\d(?:-\\d{1,2}:\\d\\d)?))?((?:[ ]+(?:[.+]?[+]|--?)\\d+[hdwmy](?:/\\d+[hdwmy])?)*)[ ]*[]>]")
(define (stamp day time more [open "<"]) (string-append open (named day) (if time (string-append " " time) "") more (if (string=? open "<") ">" "]")))
(define (stamp-of day) (stamp day #f ""))

;; The dates of a heading in the text s that mean a day of the agenda, as (list word day time more) with word "DEADLINE", "SCHEDULED" or #f for one in its title or its text. Of a
;; range of days, the first. h is without the headings under it.
(define (stamps-of s h)
  (define (read-at word from) (let ([t (regexp-match stamp-rx s from)]) (and t (string=? (second t) "<") (list word (third t) (fourth t) (fifth t)))))
  (append (for*/list ([word (in-list '("DEADLINE" "SCHEDULED"))] [m (in-value (its-stamp s h word))] #:when m [r (in-value (read-at word (car (second m))))] #:when r) r)
          (for*/list ([n (in-list (nodes-of h 'timestamp))] #:when (memq (first (node-facts n)) '(active active-range)) [r (in-value (read-at #f (node-begin n)))] #:when r) r)))

;; ------------------------------------------------------------------------------------------------ planning

(define (planning-of h) (for/or ([c (in-list (own-elements h))]) (and (eq? (node-type c) 'planning) c)))
(define (own-elements h) (append* (for/list ([c (in-list (node-children h))] #:when (eq? (node-type c) 'section)) (node-children c))))
;; Where the date after this word stands in the heading's planning line: positions of all of `WORD: <date>`, and of the date.
(define (its-stamp s h word)
  (define p (planning-of h))
  (define m (and p (regexp-match-positions (pregexp (string-append "(?i:" word "):[ \t]*([<[][^]>\r\n]*[]>](?:--[<[][^]>\r\n]*[]>])?)")) s (node-begin p) (node-end p))))
  (and m (values m)))
(define (planned-at d place word)      ; -> the day, or #f
  (define h (heading-at d place))
  (define its (and h (planned (org-text-text d) h word)))
  (and its (car its)))
;; The same of a heading in the text s, with what else the date says: its repeat and how long before it is to be seen.
(define (planned s h word)             ; -> (cons day more), or #f
  (define m (its-stamp s h word))
  (define t (and m (regexp-match stamp-rx s (car (second m)))))
  (and t (cons (third t) (fifth t))))

;; word: "SCHEDULED" or "DEADLINE". The task at `place` has this day there, or none for #f. Its repeats stay, and its time does, which
;; Emacs drops. A task with a day to come is not closed any more.
(define (set-planning d place word day)
  (define s (org-text-text d))
  (define h (heading-at d place))
  (define changes (set-day d place word day))
  (define closed (and h day (its-stamp s h "CLOSED")))
  (cond [closed (define without (apply-changes s (set-day d place "CLOSED" #f)))
                (define after (apply-changes without (set-day (read-document without) place word day)))
                (define p (planning-of h))
                (define-values (from to) (values (node-begin p) (+ (node-end p) (- (string-length after) (string-length s)))))
                (list (list from (node-end p) (substring after from to)))]
        [else changes]))
(define (set-day d place word day)
  (define s (org-text-text d))
  (define h (heading-at d place))
  (define old (and h (its-stamp s h word)))
  (define p (and h (planning-of h)))
  (cond
    [(not h) #f]
    [(and old day)
     (define-values (from to) (values (car (second old)) (cdr (second old))))
     (define t (regexp-match stamp-rx s from to))
     (define new (stamp day (and t (fourth t)) (if t (fifth t) "")))
     (if (string=? new (substring s from to)) '() (list (list from to new)))]
    [old
     (define line (line-start s (caar old)))
     (define end (line-end s line (string-length s)))
     (define others (string-append (substring s line (caar old)) (substring s (cdar old) end)))
     (cond [(string=? (string-trim others) "") (list (list line (min (string-length s) (add1 end)) ""))]
           ;; one space less, so that none is left over
           [else (define next (blank-from s (cdar old)))
                 (if (or (= next end) (char=? (string-ref s next) #\return))
                     (list (list (let back ([i (caar old)]) (if (memv (string-ref s (sub1 i)) '(#\space #\tab)) (back (sub1 i)) i)) next ""))
                     (list (list (caar old) next "")))])]
    [(not day) '()]
    [p (define at (blank-from s (node-begin p))) (list (list at at (string-append word ": " (stamp day #f "") " ")))]
    [else
     (define end (line-end s (node-begin h) (string-length s)))
     (define text (string-append word ": " (stamp day #f "")))
     (if (= end (string-length s))
         (list (list end end (string-append (newline-at s end) text)))
         (list (list (add1 end) (add1 end) (string-append text (newline-at s (node-begin h))))))]))

;; ------------------------------------------------------------------------------------------------ repeats

(define (minutes time) (let ([m (regexp-match #px"^(\\d+):(\\d+)" time)]) (+ (* 60 (string->number (second m))) (string->number (third m)))))
;; A date with a repeat, as it is once the task was done today at `now` ("14:05"): +1w is one week later, ++1w the first of these weeks that is
;; still to come, .+1w a week from today.
(define (repeated day time how count unit today now)
  (define (later day time n)           ; -> day and time, n steps later. A day that a month does not have runs over into the next
    (define-values (y m dd) (apply values (day-parts day)))
    (case unit
      [("d") (values (day-of (+ (day-number day) n)) time)]
      [("w") (values (day-of (+ (day-number day) (* 7 n))) time)]
      [("m") (define all (+ (* 12 y) (sub1 m) n)) (values (day-of (+ (days (quotient all 12) (add1 (remainder all 12)) 1) (sub1 dd))) time)]
      [("y") (values (day-of (+ (days (+ y n) m 1) (sub1 dd))) time)]
      [else
       (define (moved-time t) (let ([v (modulo (+ (minutes t) (* 60 n)) 1440)]) (format "~a:~a" (two (quotient v 60)) (two (remainder v 60)))))
       (define all (+ (minutes (or time "00:00")) (* 60 n)))
       (values (day-of (+ (day-number day) (floor (/ all 1440)))) (and time (string-join (map moved-time (string-split time "-")) "-")))]))
  (define (to-come? day time) (or (string>? day today) (and (string=? day today) time (> (minutes time) (minutes now)))))
  (case how
    [("+") (later day time count)]
    [(".+") (if (string=? unit "h") (later today (and time (if (regexp-match? #rx"-" time) time now)) count) (later today time count))]
    [else (let loop ([n count])
            (define-values (day* time*) (later day time n))
            (if (or (to-come? day* time*) (zero? count)) (values day* time*) (loop (+ n count))))]))
(define repeat-rx #px"(?:^|[ ])([.+]?[+])(\\d+)([hdwmy])")

;; Every date with a repeat that is the heading's own, moved on. -> changes, none when nothing repeats.
(define (repeats s h today now)
  (append*
   (for/list ([from (in-list (sort (append (map node-begin (append* (map (lambda (e) (nodes-of e 'timestamp)) (own-elements h))))
                                           (let ([p (planning-of h)]) (if p (map car (regexp-match-positions* #rx"<" s (node-begin p) (node-end p))) '())))
                                   <))]
              #:when (char=? (string-ref s from) #\<))
     (define m (regexp-match-positions stamp-rx s from))
     (define t (regexp-match stamp-rx s from))
     (define r (and t (regexp-match repeat-rx (fifth t))))
     (cond [(and r (not (string=? (third r) "0")))
            (define-values (day time) (repeated (third t) (fourth t) (second r) (string->number (third r)) (fourth r) today now))
            (list (list (caar m) (cdar m) (stamp day time (fifth t))))]
           [else '()]))))

;; The task at `place` gets the state `word`, or none for #f. When that means it is done, one that repeats goes to its next date and is open again; when it was done is
;; written in its property LAST_REPEAT and in a line under it, as Emacs does.
(define (change-state d place word today now)
  (define s (org-text-text d))
  (define h (heading-at d place))
  (define old (and h (cadr (node-facts h))))
  (define moved-on (if (and h word (member word (settings-done (org-text-settings d)))) (repeats s h today now) '()))
  (cond
    [(not h) #f]
    [(null? moved-on) (set-state d place word)]
    [else
     (define words (settings-states (org-text-settings d)))
     (define its (or (findf (lambda (q) (member word (second q))) words) (first words)))
     (define open-word (or (property s h "REPEAT_TO_STATE") (and (pair? (first its)) (first (first its))) old word))
     (define newline (newline-at s (node-begin h)))
     (define moment (string-append "[" (named today) " " now "]"))
     (define (padded w) (let ([q (format "\"~a\"" w)]) (string-append q (make-string (max 0 (- 12 (string-length q))) #\space))))
     (define log (string-append "- State " (padded word) " from " (padded (or old "")) " " moment newline))
     (define drawer (for/or ([c (in-list (own-elements h))]) (and (eq? (node-type c) 'property-drawer) c)))
     (define last-repeat (string-append ":LAST_REPEAT: " moment newline))
     (define after (after-head s h))
     (define (whole-line at text) (if (and (= at (string-length s)) (not (char=? (string-ref s (sub1 at)) #\newline))) (string-append newline text) text))
     (define written
       (cond
         [drawer
          (define end-line (caar (regexp-match-positions #px"(?mi:^[ \t]*:end:)" s (node-begin drawer) (node-end drawer))))
          (define was (regexp-match-positions #px"(?mi:^[ \t]*:last_repeat:)([^\r\n]*)" s (node-begin drawer) end-line))
          (define indent (substring s end-line (blank-from s end-line)))
          (append (if was (list (list (car (second was)) (cdr (second was)) (string-append " " moment))) (list (list end-line end-line (string-append indent last-repeat))))
                  (list (list after after (whole-line after log))))]
         [else (list (list after after (whole-line after (string-append ":PROPERTIES:" newline last-repeat ":END:" newline log))))]))
     (sort (append (set-state d place open-word) moved-on written) < #:key first)]))
;; Where a heading's own text begins, after the line with its days and its properties: what is noted about it goes there.
(define (after-head s h)
  (define drawer (for/or ([c (in-list (own-elements h))]) (and (eq? (node-type c) 'property-drawer) c)))
  (define last-line (if drawer (caar (regexp-match-positions #px"(?mi:^[ \t]*:end:)" s (node-begin drawer) (node-end drawer))) (node-begin (or (planning-of h) h))))
  (min (string-length s) (add1 (line-end s last-line (string-length s)))))
(define (indent-at s line) (substring s line (blank-from s line)))
(define (property s h key)
  (for*/or ([c (in-list (own-elements h))] #:when (eq? (node-type c) 'property-drawer) [p (in-list (node-children c))])
    (and (string-ci=? (first (node-facts p)) key) (second (node-facts p)))))

;; The heading h of the text s gets these properties, each (list name value), after those that it has. -> changes
(define (add-properties s h pairs)
  (define newline (newline-at s (node-begin h)))
  (define drawer (for/or ([c (in-list (own-elements h))]) (and (eq? (node-type c) 'property-drawer) c)))
  (define (lines indent) (string-append* (for/list ([p (in-list pairs)]) (string-append indent ":" (first p) ": " (second p) newline))))
  (cond
    [drawer (define end-line (caar (regexp-match-positions #px"(?mi:^[ \t]*:end:)" s (node-begin drawer) (node-end drawer))))
            (list (list end-line end-line (lines (substring s end-line (blank-from s end-line)))))]
    [else (define at (min (string-length s) (add1 (line-end s (node-begin (or (planning-of h) h)) (string-length s)))))
          (define break (if (char=? (string-ref s (sub1 at)) #\newline) "" newline))
          (list (list at at (string-append break ":PROPERTIES:" newline (lines "") ":END:" newline)))]))

;; ------------------------------------------------------------------------------------------------ a date in the text

(define (stamp-at d place)
  (for/first ([n (in-list (nodes-of (org-text-tree d) 'timestamp))] #:when (and (<= (node-begin n) place) (<= place (- (node-end n) (node-blank n))))) n))
(define (date-at d place) (let* ([n (stamp-at d place)] [t (and n (regexp-match stamp-rx (org-text-text d) (node-begin n)))]) (and t (third t))))
;; The date at `place` is this day, with its time and repeats; where there is none, one is put there.
(define (set-date d place day)
  (define s (org-text-text d))
  (define n (stamp-at d place))
  (define t (and n (regexp-match-positions stamp-rx s (node-begin n))))
  (cond [t (define old (regexp-match stamp-rx s (node-begin n)))
           (define new (stamp day (fourth old) (fifth old) (second old)))
           (if (string=? new (car old)) '() (list (list (caar t) (cdar t) new)))]
        [else (define new (stamp day #f "")) (moved (list (list place place new)) (+ place (string-length new)))]))
