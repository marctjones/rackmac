#lang racket/base
;; Calendar files, .ics as RFC 5545 has them (rackmac #771): what happens in some days, read from the text of one, and the text of one from what notes have.
;; Nothing here opens a file. The text comes from another program, or from a stranger, so whatever cannot be read is passed over, and no rule runs for ever.
(require racket/contract/base racket/list racket/string)
(provide
 (contract-out
  [day->number (-> string? exact-integer?)]           ; "2027-01-08" -> days since 1970
  [number->day (-> exact-integer? string?)]
  ;; day, end-day: the first and the last. time, end-time: minutes after midnight where the reader is, or #f for one that lasts whole days.
  [struct event ([title string?] [day string?] [time (or/c #f exact-nonnegative-integer?)] [end-day string?] [end-time (or/c #f exact-nonnegative-integer?)] [where string?])]
  ;; Those of the days from..to, in order. local: seconds since 1970 -> that moment where the reader is: a day's number and its minute.
  [calendar-events (-> string? #:from string? #:to string? #:local (-> exact-integer? (values exact-integer? exact-nonnegative-integer?)) (listof event?))]
  ;; What is written of an entry. rule: the text of an RRULE, or #f. uid: the same for the same entry each time, so that a calendar replaces it.
  [struct dated-entry ([uid string?] [title string?] [day string?] [time (or/c #f exact-nonnegative-integer?)] [end-time (or/c #f exact-nonnegative-integer?)] [rule (or/c #f string?)] [note string?])]
  ;; stamp: seconds since 1970, when it is written
  [calendar-text (-> (listof dated-entry?) #:stamp exact-integer? string?)]))

;; ---- days -------------------------------------------------------------------------------------------

;; The calendar of now for every year, as days since 1970-01-01.
(define (civil->number y m d)
  (define y* (if (<= m 2) (sub1 y) y))
  (define era (floor (/ y* 400)))
  (define yoe (- y* (* era 400)))
  (define doy (+ (quotient (+ (* 153 (modulo (+ m 9) 12)) 2) 5) (sub1 d)))
  (+ (* era 146097) (* yoe 365) (quotient yoe 4) (- (quotient yoe 100)) doy -719468))
(define (number->civil n)
  (define z (+ n 719468))
  (define era (floor (/ z 146097)))
  (define doe (- z (* era 146097)))
  (define yoe (quotient (- doe (quotient doe 1460) (- (quotient doe 36524)) (quotient doe 146096)) 365))
  (define doy (- doe (- (+ (* 365 yoe) (quotient yoe 4)) (quotient yoe 100))))
  (define mp (quotient (+ (* 5 doy) 2) 153))
  (define m (if (< mp 10) (+ mp 3) (- mp 9)))
  (values (+ yoe (* era 400) (if (<= m 2) 1 0)) m (add1 (- doy (quotient (+ (* 153 mp) 2) 5)))))
(define (days-in y m) (- (if (= m 12) (civil->number (add1 y) 1 1) (civil->number y (add1 m) 1)) (civil->number y m 1)))
(define (weekday n) (modulo (+ n 3) 7))             ; 0 is Monday
(define (day->number s) (apply civil->number (map string->number (string-split s "-"))))
(define (pad n width) (let ([s (number->string n)]) (string-append (make-string (max 0 (- width (string-length s))) #\0) s)))
(define (number->day n) (let-values ([(y m d) (number->civil n)]) (format "~a-~a-~a" (pad y 4) (pad m 2) (pad d 2))))

;; ---- the lines --------------------------------------------------------------------------------------

(struct prop (name params value))
(define (lines-of text) (regexp-split #rx"\r?\n|\r" (regexp-replace* #px"(?:\r?\n|\r)[ \t]" text "")))
(define (read-prop line)
  (define m (regexp-match #px"^([A-Za-z0-9-]+)((?:;[A-Za-z0-9-]+=(?:\"[^\"]*\"|[^\";:,]*)(?:,(?:\"[^\"]*\"|[^\";:,]*))*)*):(.*)$" line))
  (and m (prop (string-upcase (second m))
               (for/list ([p (in-list (regexp-match* #px";([A-Za-z0-9-]+)=((?:\"[^\"]*\"|[^\";])*)" (third m) #:match-select cdr))]) (cons (string-upcase (first p)) (string-replace (second p) "\"" "")))
               (fourth m))))
;; Each component with the properties that are its own: (list name props below).
(define (components text)
  (define (read lines)       ; -> what stands before the next END, and the lines after it
    (let loop ([lines lines] [props '()] [below '()])
      (cond
        [(null? lines) (values (reverse props) (reverse below) '())]
        [else
         (define p (read-prop (first lines)))
         (cond [(not p) (loop (rest lines) props below)]
               [(string=? (prop-name p) "BEGIN")
                (define-values (its-props its-below left) (read (rest lines)))
                (loop left props (cons (list (string-upcase (string-trim (prop-value p))) its-props its-below) below))]
               [(string=? (prop-name p) "END") (values (reverse props) (reverse below) (rest lines))]
               [else (loop (rest lines) (cons p props) below)])])))
  (define-values (_props below _left) (read (lines-of text)))
  below)
(define (get props name) (findf (lambda (p) (string=? (prop-name p) name)) props))
(define (value props name [default #f]) (let ([p (get props name)]) (if p (prop-value p) default)))
(define (plain s) (string-trim (regexp-replace* #px"\\\\(.)" s (lambda (_ c) (if (member c '("n" "N")) " " c)))))

;; ---- moments ----------------------------------------------------------------------------------------

;; day: a number. minute: #f for a whole day. zone: 'utc, 'floating for the reader's own, or a zone.
(struct moment (day minute zone) #:transparent)
(struct zone (parts))        ; of a VTIMEZONE: (list start-day start-minute offset-before offset rule), offsets in minutes
(define (read-moment p zones)
  (define m (regexp-match #px"^(\\d{4})(\\d{2})(\\d{2})(?:T(\\d{2})(\\d{2})\\d{2}(Z?))?$" (string-trim (prop-value p))))
  (define-values (y mo d) (if m (apply values (map string->number (take (cdr m) 3))) (values 0 0 0)))
  (and m (<= 1 mo 12) (<= 1 d (days-in y mo))
       (let ([h (and (fifth m) (string->number (fifth m)))] [mi (and (sixth m) (string->number (sixth m)))])
         (and (or (not h) (and (< h 24) (< mi 60)))
              (moment (civil->number y mo d) (and h (+ (* 60 h) mi))
                      (cond [(equal? (seventh m) "Z") 'utc] [(assoc "TZID" (prop-params p)) => (lambda (z) (hash-ref zones (cdr z) 'floating))] [else 'floating]))))))
(define (read-moments p zones)
  (filter values (for/list ([one (in-list (string-split (prop-value p) ","))]) (read-moment (prop (prop-name p) (prop-params p) one) zones))))
(define (offset-of s) (let ([m (regexp-match #px"^([+-])(\\d{2})(\\d{2})" (string-trim s))]) (and m (* (if (string=? (second m) "-") -1 1) (+ (* 60 (string->number (third m))) (string->number (fourth m)))))))
(define (zones-of below)
  (for/hash ([c (in-list below)] #:when (and (string=? (first c) "VTIMEZONE") (value (second c) "TZID")))
    (values (string-replace (value (second c) "TZID") "\"" "")
            (zone (filter values
                          (for/list ([part (in-list (third c))])
                            (define props (second part))
                            (define start (let ([p (get props "DTSTART")]) (and p (read-moment p (hash)))))
                            (define-values (before after) (values (offset-of (value props "TZOFFSETFROM" "")) (offset-of (value props "TZOFFSETTO" ""))))
                            (and start before after (list (moment-day start) (or (moment-minute start) 0) before after (let ([r (value props "RRULE")]) (and r (read-rule r)))))))))))
;; How far the zone's clocks are before UTC when they show this.
(define (offset-at z day minute)
  (define (onset part)       ; the last time that it began, by then
    (define-values (start at _before _after rule) (apply values part))
    (define-values (y _m _d) (number->civil day))
    (define-values (sy sm sd) (number->civil start))
    ;; a rule for each year is as good from two years ago, and zones begin in 1601
    (define from (if (and rule (eq? 'YEARLY (rule-freq rule)) (not (rule-count rule)) (= 1 (rule-interval rule)) (> (- y 2) sy)) (civil->number (- y 2) sm (min sd (days-in (- y 2) sm))) start))
    (define all (if rule (occurrences rule from day (lambda (_) #t)) (list start)))
    (for/last ([d (in-list all)] #:when (or (< d day) (and (= d day) (<= at minute)))) (+ (* 1440 d) at)))
  (define begun (filter car (map (lambda (p) (cons (onset p) p)) (zone-parts z))))
  (cond [(pair? begun) (fifth (argmax car begun))]
        [(pair? (zone-parts z)) (third (first (zone-parts z)))]
        [else 0]))
;; In minutes since 1970, UTC; one of the reader's own zone as if that were UTC, which is good for what is compared with its like.
(define (utc-minutes m [day (moment-day m)])
  (define at (+ (* 1440 day) (or (moment-minute m) 0)))
  (if (zone? (moment-zone m)) (- at (offset-at (moment-zone m) day (or (moment-minute m) 0))) at))

;; ---- rules ------------------------------------------------------------------------------------------

;; days: (cons nth weekday), nth 0 for each. month-days, months, positions: numbers. until: a moment or #f.
(struct rule (freq interval count until days month-days months positions week-start))
(define weekday-names '("MO" "TU" "WE" "TH" "FR" "SA" "SU"))
(define (read-rule s)
  (define parts (for*/hash ([p (in-list (string-split (string-upcase (string-trim s)) ";"))] [kv (in-value (string-split p "="))] #:when (= 2 (length kv))) (values (first kv) (second kv))))
  (define (numbers name) (filter exact-integer? (map string->number (string-split (hash-ref parts name "") ","))))
  (define freq (string->symbol (hash-ref parts "FREQ" "")))
  (define interval (or (string->number (hash-ref parts "INTERVAL" "1")) 1))
  (and (memq freq '(DAILY WEEKLY MONTHLY YEARLY)) (exact-positive-integer? interval)
       (rule freq interval (let ([c (string->number (hash-ref parts "COUNT" ""))]) (and (exact-positive-integer? c) c))
             (let ([u (hash-ref parts "UNTIL" #f)]) (and u (read-moment (prop "UNTIL" '() u) (hash))))
             (for*/list ([d (in-list (string-split (hash-ref parts "BYDAY" "") ","))] [m (in-value (regexp-match #px"^([+-]?\\d{1,2})?(MO|TU|WE|TH|FR|SA|SU)$" d))] #:when m)
               (cons (if (second m) (string->number (string-trim (second m) "+" #:right? #f)) 0) (index-of weekday-names (third m))))
             (numbers "BYMONTHDAY") (numbers "BYMONTH") (numbers "BYSETPOS") (or (index-of weekday-names (hash-ref parts "WKST" "MO")) 0))))

(define most-steps 40000)
;; The days on which it falls, from its start to `to`, in order. before-end?: whether a day is not past its UNTIL.
(define (occurrences r start to before-end?)
  (define-values (sy sm sd) (number->civil start))
  (define every (rule-interval r))
  (define (month-ok? n) (or (null? (rule-months r)) (let-values ([(_y m _d) (number->civil n)]) (memv m (rule-months r)))))
  (define (weekday-ok? n) (or (null? (rule-days r)) (memv (weekday n) (map cdr (rule-days r)))))
  (define (in-month y m)
    (define-values (first-one n) (values (civil->number y m 1) (days-in y m)))
    (define all (range first-one (+ first-one n)))
    (define by-number (and (pair? (rule-month-days r)) (for/list ([k (in-list (rule-month-days r))] #:when (<= 1 (abs k) n)) (if (positive? k) (+ first-one k -1) (+ first-one n k)))))
    (define by-weekday
      (and (pair? (rule-days r))
           (append* (for/list ([d (in-list (rule-days r))])
                      (define those (filter (lambda (x) (= (weekday x) (cdr d))) all))
                      (define nth (car d))
                      (cond [(zero? nth) those] [(<= (abs nth) (length those)) (list (list-ref those (if (positive? nth) (sub1 nth) (+ (length those) nth))))] [else '()])))))
    (sort (cond [(and by-number by-weekday) (filter (lambda (x) (memv x by-weekday)) by-number)] [(or by-number by-weekday)] [(<= sd n) (list (+ first-one sd -1))] [else '()]) <))
  (define (at-positions days)
    (define n (length days))
    (if (null? (rule-positions r)) days
        (sort (for/list ([p (in-list (rule-positions r))] #:when (<= 1 (abs p) n)) (list-ref days (if (positive? p) (sub1 p) (+ n p)))) <)))
  (define (period k)         ; the days of its k-th period, and the first day of that
    (case (rule-freq r)
      [(DAILY) (let ([d (+ start (* k every))]) (values (if (and (month-ok? d) (weekday-ok? d) (or (null? (rule-month-days r)) (memv d (let-values ([(y m _d) (number->civil d)]) (in-month y m))))) (list d) '()) d))]
      [(WEEKLY) (define monday (+ (- start (modulo (- (weekday start) (rule-week-start r)) 7)) (* 7 k every)))
                (values (filter month-ok? (if (null? (rule-days r)) (list (+ start (* 7 k every))) (filter weekday-ok? (range monday (+ monday 7))))) monday)]
      [(MONTHLY) (define-values (y m) (let ([n (+ (* 12 sy) (sub1 sm) (* k every))]) (values (quotient n 12) (add1 (remainder n 12)))))
                 (values (filter month-ok? (in-month y m)) (civil->number y m 1))]
      [else (define y (+ sy (* k every)))
            (values (append-map (lambda (m) (in-month y m)) (filter (lambda (m) (<= 1 m 12)) (sort (if (null? (rule-months r)) (list sm) (rule-months r)) <))) (civil->number y 1 1))]))
  (let loop ([k 0] [found '()] [n 0])
    (define-values (days begins) (period k))
    (cond
      [(or (> begins to) (> k most-steps)) (reverse found)]
      [else
       (define its (filter (lambda (d) (>= d start)) (at-positions days)))
       (define allowed (if (rule-count r) (take its (min (length its) (- (rule-count r) n))) its))
       (define going (takef allowed (lambda (d) (and (<= d to) (before-end? d)))))
       (define all (append (reverse going) found))
       (if (or (< (length going) (length its)) (and (rule-count r) (>= (+ n (length going)) (rule-count r)))) (reverse all) (loop (add1 k) all (+ n (length going))))])))

;; ---- reading ----------------------------------------------------------------------------------------

(struct event (title day time end-day end-time where) #:transparent)
(define most-events 5000)      ; of the days that were asked for

(define (duration-of s)        ; in minutes, or #f
  (define m (regexp-match #px"^([+-]?)P(?:(\\d+)W)?(?:(\\d+)D)?(?:T(?:(\\d+)H)?(?:(\\d+)M)?(?:\\d+S)?)?$" (string-trim s)))
  (and m (not (string=? (second m) "-")) (for/sum ([n (in-list (cddr m))] [minutes (in-list '(10080 1440 60 1))]) (* minutes (if n (string->number n) 0)))))

(define (calendar-events text #:from from #:to to #:local local)
  (define-values (first-day last-day) (values (day->number from) (day->number to)))
  (define all (let ([top (components text)]) (append* top (map third (filter (lambda (c) (string=? (first c) "VCALENDAR")) top)))))
  (define below (filter list? all))
  (define zones (zones-of below))
  (define events (for/list ([c (in-list below)] #:when (string=? (first c) "VEVENT")) (second c)))
  ;; those that stand for one of a row at another time: uid -> what they replace
  (define replaced
    (for*/fold ([all (hash)]) ([e (in-list events)] [p (in-value (get e "RECURRENCE-ID"))] #:when p [m (in-value (read-moment p zones))] #:when m)
      (hash-update all (value e "UID" "") (lambda (its) (cons m its)) '())))
  (define (here m day)         ; where the reader is: a day and a minute
    (cond [(or (not (moment-minute m)) (eq? 'floating (moment-zone m))) (values day (moment-minute m))]
          [else (local (* 60 (utc-minutes m day)))]))
  (define (events-of e)
    (define start (let ([p (get e "DTSTART")]) (and p (read-moment p zones))))
    (cond
      [(or (not start) (string=? (string-upcase (string-trim (value e "STATUS" ""))) "CANCELLED")) '()]
      [else
       (define end (let ([p (get e "DTEND")]) (and p (read-moment p zones))))
       (define whole? (not (moment-minute start)))
       ;; the end of whole days is the day after the last
       (define minutes (max 0 (cond [end (- (utc-minutes end) (utc-minutes start))] [(duration-of (value e "DURATION" "")) => values] [whole? 1440] [else 0])))
       (define r (let ([s (value e "RRULE")]) (and s (not (get e "RECURRENCE-ID")) (read-rule s))))
       ;; the end of a rule is in UTC also when its times are the reader's own
       (define last-moment
         (let ([u (and r (rule-until r))])
           (cond [(not u) #f]
                 [(and (eq? 'utc (moment-zone u)) (eq? 'floating (moment-zone start))) (let-values ([(day minute) (local (* 60 (utc-minutes u)))]) (+ (* 1440 day) minute))]
                 [else (utc-minutes u)])))
       (define (before-end? d) (let ([u (and r (rule-until r))]) (or (not u) (if (and (moment-minute u) (moment-minute start)) (<= (utc-minutes start d) last-moment) (<= d (moment-day u))))))
       (define left-out
         (for/list ([m (in-list (append (if (get e "RECURRENCE-ID") '() (hash-ref replaced (value e "UID" "") '())) (append-map (lambda (p) (if (string=? (prop-name p) "EXDATE") (read-moments p zones) '())) e)))])
           (if (moment-minute m) (utc-minutes m) (list (moment-day m)))))
       (define long (add1 (quotient minutes 1440)))
       (define days (remove-duplicates (append (if r (occurrences r (moment-day start) (add1 last-day) before-end?) (list (moment-day start)))
                                               (append-map (lambda (p) (if (string=? (prop-name p) "RDATE") (map moment-day (read-moments p zones)) '())) e))))
       (for*/list ([d (in-list days)] #:when (>= (+ d long 1) first-day) #:unless (or (member (list d) left-out) (and (not whole?) (member (utc-minutes start d) left-out)))
                   [its (in-value (let-values ([(day minute) (here start d)])
                                    (define ends (+ (* 1440 day) (or minute 0) minutes))
                                    (define-values (end-day end-minute)
                                      (cond [whole? (values (sub1 (max (add1 day) (quotient ends 1440))) #f)]
                                            ;; what ends at midnight is not on the next day
                                            [(and (positive? minutes) (zero? (modulo ends 1440))) (values (sub1 (quotient ends 1440)) 1440)]
                                            [else (values (floor (/ ends 1440)) (modulo ends 1440))]))
                                    (list day minute end-day end-minute)))]
                   #:when (and (<= (first its) last-day) (>= (third its) first-day)))
         (event (let ([t (plain (value e "SUMMARY" ""))]) (if (string=? t "") "(no title)" t)) (number->day (first its)) (second its) (number->day (third its)) (fourth its) (plain (value e "LOCATION" ""))))]))
  (define found
    (for/fold ([found '()] [n 0] #:result found) ([e (in-list events)] #:break (> n most-events))
      (define its (with-handlers ([exn:fail? (lambda (_) '())]) (events-of e)))
      (values (append its found) (+ n (length its)))))
  (sort found (lambda (a b)
                (define (key e) (list (event-day e) (or (event-time e) -1) (event-title e)))
                (let ([a (key a)] [b (key b)])
                  (cond [(not (string=? (first a) (first b))) (string<? (first a) (first b))] [(not (= (second a) (second b))) (< (second a) (second b))] [else (string<? (third a) (third b))])))))

;; ---- writing ----------------------------------------------------------------------------------------

(struct dated-entry (uid title day time end-time rule note) #:transparent)

(define (escaped s) (regexp-replace* #px"[\r\n]+" (regexp-replace* #px"[\\\\;,]" s (lambda (c) (string-append "\\" c))) "\\\\n"))
;; A line has at most 75 bytes; the next begins with a space.
(define (folded line)
  (define-values (lines last-one _bytes)
    (for/fold ([lines '()] [now '()] [bytes 0]) ([c (in-string line)])
      (define n (char-utf-8-length c))
      (if (> (+ bytes n) 74) (values (cons (list->string (reverse now)) lines) (list c #\space) (add1 n)) (values lines (cons c now) (+ bytes n)))))
  (string-join (reverse (cons (list->string (reverse last-one)) lines)) "\r\n"))
(define (compact day) (string-replace day "-" ""))
(define (clock minutes) (format "~a~a00" (pad (quotient minutes 60) 2) (pad (remainder minutes 60) 2)))

(define (calendar-text entries #:stamp stamp)
  (define stamped (format "~aT~aZ" (compact (number->day (quotient stamp 86400))) (clock (quotient (remainder stamp 86400) 60))))
  (define lines
    (append
     '("BEGIN:VCALENDAR" "VERSION:2.0" "PRODID:-//Rackmac//Notes//EN" "CALSCALE:GREGORIAN")
     (append*
      (for/list ([e (in-list entries)])
        (define day (compact (dated-entry-day e)))
        (define next (compact (number->day (add1 (day->number (dated-entry-day e))))))
        (append
         (list "BEGIN:VEVENT" (string-append "UID:" (escaped (dated-entry-uid e))) (string-append "DTSTAMP:" stamped))
         (cond
           [(not (dated-entry-time e)) (list (string-append "DTSTART;VALUE=DATE:" day) (string-append "DTEND;VALUE=DATE:" next) "TRANSP:TRANSPARENT")]
           [else
            (cons (format "DTSTART:~aT~a" day (clock (dated-entry-time e)))
                  (cond [(not (dated-entry-end-time e)) '()]
                        ;; until 01:00 of a meeting that starts at 23:00 is on the next day
                        [else (list (format "DTEND:~aT~a" (if (> (dated-entry-end-time e) (dated-entry-time e)) day next) (clock (dated-entry-end-time e))))]))])
         (if (dated-entry-rule e) (list (string-append "RRULE:" (dated-entry-rule e))) '())
         (list (string-append "SUMMARY:" (escaped (dated-entry-title e))))
         (if (string=? (dated-entry-note e) "") '() (list (string-append "DESCRIPTION:" (escaped (dated-entry-note e)))))
         (list "END:VEVENT"))))
     '("END:VCALENDAR")))
  (string-append (string-join (map folded lines) "\r\n") "\r\n"))
