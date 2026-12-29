#lang rackmac/part
;; What an agenda shows: the headings of Org files, each with what the agenda and a search go by, and which of them belong to a day. It knows nothing of Rackmac.
(require racket/list racket/string "parser.rkt" "edits.rkt" "dates.rkt" "links.rkt")
(provide (struct-out entry) (struct-out dated) (struct-out shown) entries-in days-of-agenda day-number day-of)

;; place: where the heading starts. line: all of it as it stands there. tags: with those of the headings above and of the file. properties: its own, as (name . value) with the name in capitals.
;; stamps: what `<...>` and `[...]` it has, as (active? . day), without its planned days.
(struct entry (place line level title state done? priority tags own-tags category properties planned dates stamps) #:transparent)
;; A day of a heading. kind: 'deadline, 'scheduled or 'date. from, to: numbers of days. times: "14:00" or #f. every: #f or (cons n unit). ahead: days, or #f.
;; title-time: one that the title says beside its dates.
(struct dated (kind from to time end-time title-time every ahead) #:transparent)
;; One line of a day. what: #f, or (list 'deadline n), (list 'scheduled n) with n days from then to now, or (list 'part k n) of a range.
(struct shown (entry day time what) #:transparent)

(define stamp-rx #px"^([<[])(\\d{4}-\\d\\d-\\d\\d)([^]>\r\n]*)[]>](?:--?[<[](\\d{4}-\\d\\d-\\d\\d)([^]>\r\n]*)[]>])?")
(define time-rx #px"(?<![\\d:])(\\d{1,2}:\\d\\d)(?:--?(\\d{1,2}:\\d\\d))?(?![\\d:])")
(define (padded t) (and t (if (= (string-length t) 4) (string-append "0" t) t)))

(define (entries-in d name)            ; name: of the file, for a heading without a category
  (define s (org-text-text d))
  (define all-states (settings-states (org-text-settings d)))
  (define done-words (settings-done (org-text-settings d)))
  (define tree (org-text-tree d))
  (define file-tags (append* (for/list ([m (in-list (regexp-match* #px"(?mi:^[ \t]*#\\+filetags:[ \t]*([^\r\n]*))" s #:match-select second))]) (string-split m #px"[: \t]+"))))
  (define file-category (let ([m (regexp-match #px"(?mi:^[ \t]*#\\+category:[ \t]*([^\r\n]*?)[ \t]*\r?$)" s)]) (if m (second m) name)))
  (define (under n tags category)      ; the headings in n; what is in one that is hidden is left out with it
    (append*
     (for/list ([h (in-list (node-children n))] #:when (eq? (node-type h) 'headline))
       (define-values (level state priority own comment?) (apply values (node-facts h)))
       (define all-tags (remove-duplicates (append tags own)))
       (define its-category (or (property s h "CATEGORY") category))
       (define hidden? (or comment? (commented? s h) (member "ARCHIVE" own) (property s h "ARCHIVE_TIME")))
       (cond [hidden? '()]
             [else (cons (read-entry s h level state (and state (member state done-words) #t) priority all-tags own its-category) (under h all-tags its-category))]))))
  (if (member "ARCHIVE" file-tags) '() (under tree file-tags (or (property s tree "CATEGORY") file-category))))

(define (read-entry s h level state done? priority tags own category)
  (define end (string-length s))
  (define elements (filter (lambda (c) (not (eq? (node-type c) 'headline))) (node-children h)))
  (define properties
    (for*/list ([c (in-list (own-elements h))] #:when (eq? (node-type c) 'property-drawer) [p (in-list (node-children c))] #:when (second (node-facts p)))
      (cons (string-upcase (first (node-facts p))) (second (node-facts p)))))
  (define planned-ones
    (for*/list ([word (in-list '("DEADLINE" "SCHEDULED" "CLOSED"))] [its (in-value (planned-stamp s h word))] #:when its) (cons word its)))
  (define title (title-of s h))
  (define title-time (let ([m (regexp-match time-rx (regexp-replace* #px"[<[]\\d{4}-[^]>]*[]>]" title ""))]) m))
  (define (title-part which) (and title-time (padded (which title-time))))
  (define (times-of more) (let ([m (regexp-match time-rx more)]) (if m (values (padded (second m)) (padded (third m))) (values #f #f))))
  (define (read-dated kind text)       ; -> dated, or #f for a day that there is not
    (define m (regexp-match stamp-rx text))
    (and m (string=? (second m) "<")
         (let-values ([(time end-time) (times-of (fourth m))] [(to-time _to-end) (times-of (or (sixth m) ""))])
           (define from (day-number (third m)))
           (define to (if (fifth m) (day-number (fifth m)) from))
           (and from to
                (dated kind from to (or time (title-part second)) (if (fifth m) (or to-time (title-part second)) (or end-time (and (not time) (title-part third)))) (and (not time) (not to-time) (title-part second))
                       (repeat-in (fourth m)) (ahead-in (fourth m)))))))
  (define found
    (for*/list ([e (in-list elements)] [n (in-list (nodes-of e 'timestamp))] #:when (not (in-planning? h n))) (substring s (node-begin n) (node-end n))))
  (define in-title (regexp-match* #px"[<[]\\d{4}-\\d\\d-\\d\\d[^]>\r\n]*[]>](?:--?[<[]\\d{4}-\\d\\d-\\d\\d[^]>\r\n]*[]>])?" title))
  (define stamps (remove-duplicates (append in-title (filter (lambda (t) (not (member t in-title))) found))))
  (entry (node-begin h) (substring s (node-begin h) (line-end* s (node-begin h) end)) level title state done? (and priority (string (if (char? priority) priority (integer->char priority)))) tags own category properties
         (for/list ([p (in-list planned-ones)]) (cons (car p) (cdr p)))
         (filter values
                 (append (for*/list ([p (in-list planned-ones)] [kind (in-value (assoc (car p) '(("DEADLINE" deadline) ("SCHEDULED" scheduled))))] #:when kind) (read-dated (second kind) (cdr p)))
                         (map (lambda (t) (read-dated 'date t)) stamps)))
         (for*/list ([t (in-list stamps)] [m (in-value (regexp-match stamp-rx t))] #:when m) (cons (string=? (second m) "<") t))))
(define (line-end* s i end) (if (or (= i end) (memv (string-ref s i) '(#\newline #\return))) i (line-end* s (add1 i) end)))
(define (in-planning? h n) (for/or ([c (in-list (own-elements h))]) (and (eq? (node-type c) 'planning) (<= (node-begin c) (node-begin n)) (< (node-begin n) (node-end c)))))
(define (planned-stamp s h word)
  (define c (for/or ([c (in-list (own-elements h))]) (and (eq? (node-type c) 'planning) c)))
  (define m (and c (regexp-match (pregexp (string-append "(?i:" word "):[ \t]*([<[][^]>\r\n]*[]>](?:--?[<[][^]>\r\n]*[]>])?)")) s (node-begin c) (node-end c))))
  (and m (second m)))
(define (repeat-in more) (let ([m (regexp-match #px"(?:^|[ ])[.+]?[+]([1-9]\\d{0,3})([dwmy])" more)]) (and m (cons (string->number (second m)) (string->symbol (third m))))))
(define (ahead-in more)
  (define m (regexp-match #px"(?:^|[ ])--?(\\d{1,4})([dwmy])" more))
  (and m (* (string->number (second m)) (case (third m) [("d") 1] [("w") 7] [("m") 30] [else 365]))))

;; ---- days ---------------------------------------------------------------------------------------------

(define (days-between-months from day)         ; how many months from one day to another with the same day of the month, or #f. A day that a month does not have runs over, as elsewhere here
  (define-values (y1 m1 d1) (apply values (day-parts (day-of from))))
  (define-values (y2 m2 _d2) (apply values (day-parts (day-of day))))
  (for/first ([k (in-list (list (+ (* 12 (- y2 y1)) (- m2 m1)) (sub1 (+ (* 12 (- y2 y1)) (- m2 m1)))))]
              #:when (and (positive? k) (let ([all (+ (* 12 y1) (sub1 m1) k)]) (= day (days (quotient all 12) (add1 (remainder all 12)) d1)))))
    k))
(define (falls-on? d day)              ; whether the date, or one of its repeats, is that day
  (define from (dated-from d))
  (define every (dated-every d))
  (cond [(= day from) #t]
        [(or (not every) (< day from)) #f]
        [else (case (cdr every)
                [(d) (zero? (modulo (- day from) (car every)))]
                [(w) (zero? (modulo (- day from) (* 7 (car every))))]
                [(m) (let ([k (days-between-months from day)]) (and k (zero? (modulo k (car every)))))]
                [else (let ([k (days-between-months from day)]) (and k (zero? (modulo k (* 12 (car every))))))])]))

(define usual-warning 14)
;; The lines of so many days from `from`, a number, on, seen from today: for each day a list of shown.
(define (days-of-agenda entries from count today #:warning [warning usual-warning])
  (for/list ([day (in-range from (+ from count))])
    (sort (for*/list ([e (in-list entries)] [d (in-list (entry-dates e))] [its (in-value (on-day e d day today warning))] #:when its) its) before?)))
(define (on-day e d day today warning)
  (define from (dated-from d))
  (define open? (not (entry-done? e)))
  (define (planned-on? d day) (or (= day from) (and open? (>= day today) (falls-on? d day))))       ; what is done does not come again, and a repeat before today is none
  (define (line time what) (shown e day time what))
  (case (dated-kind d)
    [(deadline)
     (cond [(and (= day today) open? (< from today)) (line #f (list 'deadline (- from today)))]
           [(planned-on? d day) (line (dated-time d) (list 'deadline 0))]
           [(and (= day today) open? (> from today) (<= (- from today) (or (dated-ahead d) warning))) (line #f (list 'deadline (- from today)))]
           [else #f])]
    [(scheduled)
     (define seen (+ from (or (dated-ahead d) 0)))         ; one that is put off is seen so many days later
     (cond [(and (= day today) open? (< from today)) (and (>= today seen) (line #f (list 'scheduled (- from today))))]
           [(planned-on? d day) (and (>= day seen) (line (dated-time d) (list 'scheduled 0)))]
           [else #f])]
    [else
     (define to (dated-to d))
     (cond [(> to from) (and (<= from day to) (line (cond [(= day from) (dated-time d)] [(= day to) (dated-end-time d)] [else (dated-title-time d)]) (list 'part (add1 (- day from)) (add1 (- to from)))))]
           [else (and (falls-on? d day) (line (dated-time d) #f))])]))

;; What has a time comes first, by it. Then what is due, the longest overdue first, what is planned, what only happens that day, and last what is due later. Among equals the priority counts.
(define (rank i)
  (define what (shown-what i))
  (cond [(shown-time i) 0]
        [(not what) 3]
        [(eq? (first what) 'part) 3]
        [(eq? (first what) 'deadline) (if (positive? (second what)) 4 1)]
        [else 2]))
(define (away i) (let ([what (shown-what i)]) (if (and what (memq (first what) '(deadline scheduled))) (second what) 0)))
(define (priority-rank i) (or (entry-priority (shown-entry i)) "B"))
(define (before? a b)
  (define-values (ra rb) (values (rank a) (rank b)))
  (cond [(not (= ra rb)) (< ra rb)]
        [(and (shown-time a) (not (string=? (shown-time a) (shown-time b)))) (string<? (shown-time a) (shown-time b))]
        [(not (string=? (priority-rank a) (priority-rank b))) (string<? (priority-rank a) (priority-rank b))]
        [else (< (away a) (away b))]))
