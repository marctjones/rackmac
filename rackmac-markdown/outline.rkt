#lang racket/base
;; The outline grammar (docs/OUTLINE-FORMAT.md, rackmac #764): what a task line, a heading's fields and a
;; note's workflow mean, written once. Markdown (CommonMark + GFM) decides what is a heading or a list item;
;; this module reads the one source line that starts each, and nothing else.
;;
;; The rule it exists for: no setting and no extension changes what a file means. Nothing here reads a
;; parameter, a registry or a file; the workflow comes from the note itself (a section's
;; `{workflow="..."}`, then front matter's `workflow:`, then `builtin-workflow`).
;;
;; A line splits into contiguous pieces, so writing a parsed line gives back its bytes (a property test
;; checks this for any text):
;;
;;   prefix        quote markers, indent, list marker, `[ ]` box, or a heading's `##`, with the space after
;;   keyword gap   a workflow keyword (`TODO`, `WAITING`) and the space after it, when the line has one
;;   title         the words that are not fields
;;   fields        the trailing run of field words (decision 6), each with the space before it
;;   braces        `{key=value ...}` at the very end (decision 1), with the space before it
;;   trailing      a heading's closing `#`s and the spaces at the end of the line
;;
;; Pure and GUI-free (tools/gui-free.rkt says "free"): Racket's base libraries and this library's own block
;; parser, which `outline-items` uses to find the headings and list items of a whole note.
(require racket/contract/base racket/list racket/string racket/match
         (only-in "ast.rkt" heading-keywords date-keywords document-children block-start
                  heading? list-item? list-item-children list-block? list-block-children
                  block-quote? block-quote-children front-matter? front-matter-fields all-extensions)
         (only-in "blocks.rkt" parse-blocks))

;; ---- data ----------------------------------------------------------------------------------------------

;; A workflow: four groups of keywords in fixed order (decision 3). `open` and `done` hold at least one.
(struct workflow (open in-progress done cancelled) #:transparent)
;; kind: 'open 'in-progress 'done 'cancelled
(define kind/c (or/c 'open 'in-progress 'done 'cancelled))

;; A repeat (`every ...`). unit: 'day 'week 'month 'quarter 'year 'weekday (Monday to Friday) or a weekday
;; symbol ('monday ... 'sunday, then `n` is 1). from-done?: count from the day it was completed, not from
;; its date. until: "YYYY-MM-DD" or #f.
(struct repeat (n unit from-done? until) #:transparent)
;; A duration: `n` units, unit 'minute 'hour 'day 'week (warn uses day and week).
(struct duration (parts) #:transparent) ; parts: (listof (cons n unit)), as written
;; A reference in `after`: kind 'id (`^draft`) or 'link (`[[Lease#Budget]]`), target as written.
(struct task-ref (kind target) #:transparent)

;; One field of the trailing run. name: 'due 'start 'on 'at 'done 'created 'warn 'every 'estimate 'after
;; 'person 'tag 'priority 'id. value: per name (see `field-value/c`). lead: the space before it. raw: its
;; text in the line.
(struct field (name value lead raw) #:transparent)

;; Braces at the end of a line: lead (the space before `{`), raw (`{...}`), pairs ((key . value) ...).
(struct braces (lead raw pairs) #:transparent)

;; One heading or list item of a note, as `outline-items` finds it. line: 1-based; pos: the offset of the
;; line's start in the note's text. workflow: the one that applies (section, note, built-in). tags,
;; people: inherited from the note's front matter `tags:` and the headings above (decision 12), not the
;; item's own. sections: the titles of the headings above, outermost first.
(struct outline-item (line pos item workflow tags people sections) #:transparent)

;; A parsed line. form: 'heading 'checkbox 'bullet or #f (any other line: all of it is the title).
;; level: a heading's level, else #f. box: a checkbox's kind, else #f. keyword: the workflow keyword, or #f.
(struct item-line (prefix form level box keyword keyword-gap title fields braces trailing) #:transparent)

(define date-rx #px"^(\\d{4})-(\\d{2})-(\\d{2})$")
(define time-rx #px"^([01]\\d|2[0-3]):([0-5]\\d)$")
(define date/c (and/c string? (lambda (s) (and (parse-date s) #t))))
(define field-name/c
  (or/c 'due 'start 'on 'at 'done 'created 'warn 'every 'estimate 'after 'person 'tag 'priority 'id))

(provide
 (struct-out workflow) (struct-out repeat) (struct-out duration) (struct-out task-ref)
 (struct-out field) (struct-out braces) (struct-out item-line) (struct-out outline-item)
 kind/c date/c field-name/c
 (contract-out
  [builtin-workflow workflow?]
  [parse-workflow (-> string? (or/c workflow? #f))]
  [workflow->string (-> workflow? string?)]
  [workflow-keywords (-> workflow? (listof string?))]
  [workflow-kind (-> workflow? string? (or/c kind/c #f))]
  [workflow-first (-> workflow? kind/c (or/c string? #f))]
  [field-words (listof string?)]
  [parse-item-line (->* (string?) (#:workflow workflow?) item-line?)]
  [item-line->string (-> item-line? string?)]
  [item-line-task? (-> item-line? boolean?)]
  [item-line-kind (-> item-line? workflow? (or/c kind/c #f))]
  [item-line-mismatch? (-> item-line? workflow? boolean?)]
  [item-line-field (-> item-line? field-name/c (or/c field? #f))]
  [item-line-field-value (-> item-line? field-name/c any/c)]
  [item-line-fields-named (-> item-line? field-name/c (listof field?))]
  [item-line-brace-ref (-> item-line? string? (or/c string? #f))]
  [item-line-title-text (-> item-line? string?)]
  [field->text (-> field-name/c any/c string?)]
  [set-item-field (-> item-line? field-name/c any/c item-line?)]
  [remove-item-field (-> item-line? field-name/c item-line?)]
  [add-item-field (-> item-line? field-name/c any/c item-line?)]
  [set-item-box (-> item-line? kind/c item-line?)]
  [set-item-keyword (-> item-line? (or/c string? #f) item-line?)]
  [mid-line-fields (-> item-line? (listof (cons/c exact-nonnegative-integer? string?)))]
  [parse-date (-> string? (or/c (list/c exact-integer? exact-integer? exact-integer?) #f))]
  [date-add-days (-> date/c exact-integer? date/c)]
  [date-add-months (-> date/c exact-integer? date/c)]
  [date-weekday (-> date/c (integer-in 0 6))]
  [date-diff (-> date/c date/c exact-integer?)]
  [next-repeat-date (-> repeat? date/c date/c (or/c date/c #f))]
  [duration-minutes (-> duration? exact-nonnegative-integer?)]
  [duration-days (-> duration? exact-nonnegative-integer?)]
  [note-workflow (-> (listof (cons/c string? any/c)) workflow?)]
  [outline-items (-> string? (listof outline-item?))]
  [outline-tasks (-> string? (listof outline-item?))]
  [transition-item-line (-> item-line? workflow? kind/c date/c (values item-line? boolean?))]
  [change-task-state (-> string? exact-positive-integer? kind/c date/c (or/c task-change? #f))]))
(provide task-change? task-change-line task-change-old task-change-new task-change-kind task-change-keyword
         task-change-title task-change-id task-change-repeated?)

;; ---- workflows -------------------------------------------------------------------------------------------

(define builtin-workflow (workflow '("TODO") '("DOING") '("DONE") '("CANCELLED")))

(define keyword-rx #px"^[A-Z][A-Z0-9_-]*$")

;; "TODO WAITING | DOING | DONE | CANCELLED": four groups separated by `|`, each a run of upper-case
;; keywords; open and done hold one at least, no keyword twice. Anything else: #f.
(define (parse-workflow s)
  (define groups (map (lambda (g) (string-split (string-trim g))) (string-split s "|" #:trim? #f)))
  (define all (append* groups))
  (and (= (length groups) 4)
       (andmap (lambda (k) (regexp-match? keyword-rx k)) all)
       (not (check-duplicates all))
       (pair? (first groups)) (pair? (third groups))
       (apply workflow groups)))

(define (workflow->string w)
  (string-join (map (lambda (g) (string-join g " "))
                    (list (workflow-open w) (workflow-in-progress w) (workflow-done w) (workflow-cancelled w)))
               " | "))

(define (workflow-keywords w)
  (append (workflow-open w) (workflow-in-progress w) (workflow-done w) (workflow-cancelled w)))

(define (workflow-group w kind)
  (case kind
    [(open) (workflow-open w)] [(in-progress) (workflow-in-progress w)]
    [(done) (workflow-done w)] [(cancelled) (workflow-cancelled w)]))

(define (workflow-kind w k)
  (for/first ([kind (in-list '(open in-progress done cancelled))] #:when (member k (workflow-group w kind)))
    kind))

;; The first keyword of a kind: the one a state change writes.
(define (workflow-first w kind)
  (define g (workflow-group w kind))
  (and (pair? g) (car g)))

;; ---- dates (proleptic Gregorian, no clock, no time zone) ----------------------------------------------------

(define (leap? y) (and (zero? (modulo y 4)) (or (not (zero? (modulo y 100))) (zero? (modulo y 400)))))
(define (days-in-month y m)
  (case m [(4 6 9 11) 30] [(2) (if (leap? y) 29 28)] [else 31]))

;; "YYYY-MM-DD" naming a real day: (list y m d), else #f.
(define (parse-date s)
  (match (regexp-match date-rx s)
    [(list _ ys ms ds)
     (define y (string->number ys)) (define m (string->number ms)) (define d (string->number ds))
     (and (<= 1 m 12) (<= 1 d (days-in-month y m)) (list y m d))]
    [_ #f]))

(define (pad2 n) (if (< n 10) (format "0~a" n) (number->string n)))
(define (ymd->string y m d) (format "~a-~a-~a" (if (< y 1000) (~r4 y) y) (pad2 m) (pad2 d)))
(define (~r4 y) (string-append (make-string (- 4 (string-length (number->string y))) #\0) (number->string y)))

;; Days since 1970-01-01 (Howard Hinnant's days_from_civil), and back.
(define (days-from-civil y m d)
  (define y* (if (<= m 2) (sub1 y) y))
  (define era (floor (/ y* 400)))
  (define yoe (- y* (* era 400)))
  (define doy (+ (quotient (+ (* 153 (+ m (if (> m 2) -3 9))) 2) 5) (sub1 d)))
  (define doe (+ (* yoe 365) (quotient yoe 4) (- (quotient yoe 100)) doy))
  (+ (* era 146097) doe -719468))
(define (civil-from-days z0)
  (define z (+ z0 719468))
  (define era (floor (/ z 146097)))
  (define doe (- z (* era 146097)))
  (define yoe (quotient (- doe (quotient doe 1460) (- (quotient doe 36524)) (quotient doe 146096)) 365))
  (define doy (- doe (+ (* 365 yoe) (quotient yoe 4) (- (quotient yoe 100)))))
  (define mp (quotient (+ (* 5 doy) 2) 153))
  (define d (add1 (- doy (quotient (+ (* 153 mp) 2) 5))))
  (define m (if (< mp 10) (+ mp 3) (- mp 9)))
  (list (+ yoe (* era 400) (if (<= m 2) 1 0)) m d))

(define (date->days s) (apply days-from-civil (parse-date s)))
(define (days->date n) (apply ymd->string (civil-from-days n)))
(define (date-add-days s n) (days->date (+ (date->days s) n)))
(define (date-diff a b) (- (date->days b) (date->days a)))
;; 0 = Sunday ... 6 = Saturday
(define (date-weekday s) (modulo (+ 4 (date->days s)) 7))

;; `n` months on. A day past the new month's end becomes its last day; the last day of a month stays the
;; last day (so a repeat on 2027-01-31 goes to 02-28, then 03-31).
(define (date-add-months s n)
  (match-define (list y m d) (parse-date s))
  (define total (+ (* y 12) (sub1 m) n))
  (define y* (floor (/ total 12))) (define m* (add1 (- total (* y* 12))))
  (define last* (days-in-month y* m*))
  (ymd->string y* m* (if (= d (days-in-month y m)) last* (min d last*))))

;; ---- field words ---------------------------------------------------------------------------------------

;; The bare field words, closed at version 1 (decision 1); English only (decision 17).
(define field-words '("due" "start" "on" "at" "done" "created" "warn" "every" "estimate" "after"))
(define weekday-names '("sunday" "monday" "tuesday" "wednesday" "thursday" "friday" "saturday"))

;; A word: (list start end text). `[[...]]` is one word with its spaces, so a link can follow `after` or
;; `@`.
(define (split-words s from)
  (define n (string-length s))
  (let loop ([i from] [acc '()])
    (define start (let skip ([i i]) (if (and (< i n) (memv (string-ref s i) '(#\space #\tab))) (skip (add1 i)) i)))
    (cond
      [(>= start n) (reverse acc)]
      [else
       (define end
         (let scan ([j start])
           (cond [(>= j n) j]
                 [(memv (string-ref s j) '(#\space #\tab)) j]
                 [(and (< (add1 j) n) (char=? (string-ref s j) #\[) (char=? (string-ref s (add1 j)) #\[))
                  (define close (let find ([k (+ j 2)])
                                  (cond [(>= (add1 k) n) #f]
                                        [(and (char=? (string-ref s k) #\]) (char=? (string-ref s (add1 k)) #\])) (+ k 2)]
                                        [else (find (add1 k))])))
                  (if close (scan close) (scan (add1 j)))]
                 [else (scan (add1 j))])))
       (loop end (cons (list start end (substring s start end)) acc))])))

(define (unit-of s)
  (cond [(member s '("day" "days")) 'day] [(member s '("week" "weeks")) 'week]
        [(member s '("month" "months")) 'month] [(member s '("quarter" "quarters")) 'quarter]
        [(member s '("year" "years")) 'year] [else #f]))

(define (parse-duration s units)
  (define parts (regexp-match* #px"(\\d+)([mhdw])" s #:match-select cdr))
  (and (regexp-match? #px"^(\\d+[mhdw])+$" s)
       (let ([ps (for/list ([p (in-list parts)])
                   (cons (string->number (car p))
                         (case (cadr p) [("m") 'minute] [("h") 'hour] [("d") 'day] [("w") 'week])))])
         (and (andmap (lambda (p) (memq (cdr p) units)) ps)
              (not (check-duplicates (map cdr ps)))
              (positive? (for/sum ([p (in-list ps)]) (car p)))
              (duration ps)))))

;; Estimates count working time: a day is 8 hours, a week 5 days (docs/OUTLINE-FORMAT.md, Estimates).
(define (duration-minutes d)
  (for/sum ([p (in-list (duration-parts d))])
    (* (car p) (case (cdr p) [(minute) 1] [(hour) 60] [(day) 480] [(week) 2400]))))
;; Warnings count calendar days.
(define (duration-days d)
  (for/sum ([p (in-list (duration-parts d))])
    (* (car p) (case (cdr p) [(day) 1] [(week) 7] [else 0]))))

(define name-char "(?:\\p{L}|\\p{N}|[_'-])")
(define person-rx (pregexp (string-append "^@(?:(\\p{L}" name-char "*(?:\\." name-char "+)*)|\\[\\[([^]\\[|#]+)\\]\\])$")))
(define tag-rx #px"^#(\\p{L}(?:\\p{L}|\\p{N}|[_/-])*)$")
(define id-rx #px"^\\^([A-Za-z0-9][A-Za-z0-9-]*)$")
(define link-rx #px"^\\[\\[([^\\[\\]|]+)\\]\\]$")

;; The field that starts at words[i], as (cons field next-i), or #f. `ws` is a vector of words; `s` the line.
(define (field-at s ws i prev-end)
  (define n (vector-length ws))
  (define (w k) (and (< k n) (third (vector-ref ws k))))
  (define (make name value last)
    (define start (first (vector-ref ws i)))
    (cons (field name value (substring s prev-end start) (substring s start (second (vector-ref ws last))))
          (add1 last)))
  (define word (w i))
  (cond
    [(member word '("due" "start" "on" "done" "created"))
     (define v (w (add1 i)))
     (and v (parse-date v) (make (string->symbol word) v (add1 i)))]
    [(equal? word "at")
     (define v (w (add1 i)))
     (and v (let ([m (regexp-match #px"^([0-9:]+)(?:-([0-9:]+))?$" v)])
              (and m (regexp-match? time-rx (cadr m)) (or (not (caddr m)) (and (regexp-match? time-rx (caddr m))
                                                                               (string<? (cadr m) (caddr m))))
                   (make 'at v (add1 i)))))]
    [(equal? word "warn")
     (define v (w (add1 i)))
     (define d (and v (parse-duration v '(day week))))
     (and d (make 'warn d (add1 i)))]
    [(equal? word "estimate")
     (define v (w (add1 i)))
     (define d (and v (parse-duration v '(minute hour day week))))
     (and d (make 'estimate d (add1 i)))]
    [(equal? word "after")
     (define v (w (add1 i)))
     (cond [(and v (regexp-match id-rx v)) => (lambda (m) (make 'after (task-ref 'id (cadr m)) (add1 i)))]
           [(and v (regexp-match link-rx v)) => (lambda (m) (make 'after (task-ref 'link (cadr m)) (add1 i)))]
           [else #f])]
    [(equal? word "every") (every-at ws i make w)]
    [(and word (regexp-match person-rx word))
     => (lambda (m) (make 'person (or (cadr m) (caddr m)) i))]
    [(and word (regexp-match tag-rx word)) => (lambda (m) (make 'tag (cadr m) i))]
    [(and word (regexp-match #px"^!([1-5])$" word)) => (lambda (m) (make 'priority (string->number (cadr m)) i))]
    [(and word (regexp-match id-rx word)) => (lambda (m) (make 'id (cadr m) i))]
    [else #f]))

;; every day | every weekday | every monday | every week | every 2 weeks ..., then `from done`, then
;; `until DATE`.
(define (every-at ws i make w)
  (define a (w (add1 i)))
  (define-values (n unit last)
    (cond
      [(not a) (values #f #f #f)]
      [(equal? a "weekday") (values 1 'weekday (add1 i))]
      [(member a weekday-names) (values 1 (string->symbol a) (add1 i))]
      [(and (unit-of a) (member a '("day" "week" "month" "quarter" "year"))) (values 1 (unit-of a) (add1 i))]
      [(and (regexp-match? #px"^[1-9]\\d{0,3}$" a) (w (+ i 2)) (unit-of (w (+ i 2)))
            (> (string->number a) 1) (regexp-match? #px"s$" (w (+ i 2))))
       (values (string->number a) (unit-of (w (+ i 2))) (+ i 2))]
      [else (values #f #f #f)]))
  (and n
       (let*-values ([(from-done? last) (if (and (equal? (w (add1 last)) "from") (equal? (w (+ last 2)) "done"))
                                            (values #t (+ last 2)) (values #f last))]
                     [(until last) (if (and (equal? (w (add1 last)) "until") (w (+ last 2)) (parse-date (w (+ last 2))))
                                       (values (w (+ last 2)) (+ last 2)) (values #f last))])
         (make 'every (repeat n unit from-done? until) last))))

;; The single-valued fields: a second one stops the run (the earlier stays prose).
(define single-fields '(due start on at done created warn every estimate priority id))

;; The fields words[i..] make, all of them, or #f.
(define (run-from s ws i prev-end)
  (let loop ([i i] [prev-end prev-end] [acc '()] [seen '()])
    (cond
      [(= i (vector-length ws)) (reverse acc)]
      [(field-at s ws i prev-end)
       => (lambda (r)
            (define f (car r))
            (define name (field-name f))
            (and (not (and (memq name single-fields) (memq name seen)))
                 (loop (cdr r) (second (vector-ref ws (sub1 (cdr r)))) (cons f acc) (cons name seen))))]
      [else #f])))

;; ---- braces ----------------------------------------------------------------------------------------------

(define brace-key-rx #px"^[A-Za-z][A-Za-z0-9_.-]*$")

;; `{key=value key="a b"}` at the end of `body` (before `end`): (values start pairs), or (values #f #f).
;; The rightmost `{` whose text up to the final `}` reads as pairs (a quoted value may hold braces).
(define (braces-at body end)
  (cond
    [(and (> end 0) (char=? (string-ref body (sub1 end)) #\}))
     (let find ([k (- end 2)])
       (cond [(< k 0) (values #f #f)]
             [(char=? (string-ref body k) #\{)
              (define pairs (parse-brace-pairs (substring body (add1 k) (sub1 end))))
              (if (and pairs (pair? pairs)) (values k pairs) (find (sub1 k)))]
             [else (find (sub1 k))]))]
    [else (values #f #f)]))

(define (parse-brace-pairs s)
  (let loop ([i 0] [acc '()])
    (define m (regexp-match-positions #px"^\\s*([A-Za-z][A-Za-z0-9_.-]*)=(?:\"((?:[^\"\\\\]|\\\\.)*)\"|([^\\s\"{}=]+))" s i))
    (cond
      [(regexp-match? #px"^\\s*$" s i) (reverse acc)]
      [(and m (= (caar m) i))
       (define key (substring s (car (second m)) (cdr (second m))))
       (define val (if (third m)
                       (regexp-replace* #px"\\\\(.)" (substring s (car (third m)) (cdr (third m))) "\\1")
                       (substring s (car (fourth m)) (cdr (fourth m)))))
       (and (or (= (cdar m) (string-length s)) (char-whitespace? (string-ref s (cdar m))))
            (not (assoc key acc))
            (loop (cdar m) (cons (cons key val) acc)))]
      [else #f])))

(define (brace-value->text v)
  (if (regexp-match? #px"^[^\\s\"{}=\\\\]+$" v) v
      (string-append "\"" (regexp-replace* #px"([\"\\\\])" v "\\\\\\1") "\"")))
(define (pairs->raw pairs)
  (string-append "{" (string-join (for/list ([p (in-list pairs)]) (string-append (car p) "=" (brace-value->text (cdr p)))) " ") "}"))

;; ---- lines ----------------------------------------------------------------------------------------------

(define quote-prefix-rx "(?:[ ]{0,3}>[ ]?)*")
(define checkbox-rx (pregexp (string-append "^(" quote-prefix-rx "[ \t]*(?:[-*+]|\\d{1,9}[.)])[ \t]+\\[([ xX/-])\\](?:[ \t]+|$))")))
(define bullet-rx (pregexp (string-append "^(" quote-prefix-rx "[ \t]*(?:[-*+]|\\d{1,9}[.)])(?:[ \t]+|$))")))
(define heading-rx (pregexp (string-append "^(" quote-prefix-rx "[ ]{0,3}(#{1,6})(?:[ \t]+|$))")))

(define (box-kind c) (case c [(#\space) 'open] [(#\/) 'in-progress] [(#\-) 'cancelled] [else 'done]))
(define (kind-box k) (case k [(open) " "] [(in-progress) "/"] [(done) "x"] [(cancelled) "-"]))

;; The longest run is searched among the last `max-run-words` words, so a long paragraph costs no more.
(define max-run-words 64)

(define (parse-item-line s #:workflow [wf builtin-workflow])
  (define-values (prefix form level box)
    (cond
      [(regexp-match checkbox-rx s) => (lambda (m) (values (cadr m) 'checkbox #f (box-kind (string-ref (caddr m) 0))))]
      [(regexp-match heading-rx s) => (lambda (m) (values (cadr m) 'heading (string-length (caddr m)) #f))]
      [(regexp-match bullet-rx s) => (lambda (m) (values (cadr m) 'bullet #f #f))]
      [else (values "" #f #f #f)]))
  (cond
    [(not form) (item-line "" #f #f #f #f "" s '() #f "")]
    [else
     (define p (string-length prefix))
     ;; trailing: spaces, and a heading's closing sequence ` ##`
     (define trail-start
       (let* ([e (let back ([e (string-length s)]) (if (and (> e p) (memv (string-ref s (sub1 e)) '(#\space #\tab))) (back (sub1 e)) e))]
              [e (if (eq? form 'heading)
                     (let* ([h (let back ([k e]) (if (and (> k p) (char=? (string-ref s (sub1 k)) #\#)) (back (sub1 k)) k))])
                       (cond [(= h p) h] ; the content is all hashes
                             [(and (< h e) (memv (string-ref s (sub1 h)) '(#\space #\tab)))
                              (let back ([k h]) (if (and (> k p) (memv (string-ref s (sub1 k)) '(#\space #\tab))) (back (sub1 k)) k))]
                             [else e]))
                     e)])
         e))
     (define trailing (substring s trail-start))
     ;; keyword: on a checkbox or a heading only
     (define-values (keyword gap kw-end)
       (match (and (memq form '(checkbox heading)) (regexp-match-positions #px"^([A-Z][A-Z0-9_-]*)(?:[ \t]+|$)" s p))
         [(list (cons ks ke) (cons k1 k2))
          #:when (and (<= ke trail-start) (member (substring s k1 k2) (workflow-keywords wf)))
          (values (substring s k1 k2) (substring s k2 ke) ke)]
         [_ (values #f "" p)]))
     ;; braces at the end
     (define-values (brace-start pairs) (braces-at (substring s 0 trail-start) trail-start))
     (define brace-ok? (and brace-start (> brace-start kw-end)))
     (define body-end (if brace-ok?
                          (let back ([k brace-start]) (if (and (> k kw-end) (memv (string-ref s (sub1 k)) '(#\space #\tab))) (back (sub1 k)) k))
                          trail-start))
     (define br (and brace-ok? (braces (substring s body-end brace-start) (substring s brace-start trail-start) pairs)))
     ;; the trailing run of fields: the longest that leaves the title one word at least
     (define body (substring s 0 body-end))
     (define words (list->vector (split-words body kw-end)))
     (define n (vector-length words))
     (define run-start
       (for/first ([i (in-range (max 1 (- n max-run-words)) (add1 n))]
                   #:when (run-from body words i (if (= i n) body-end (second (vector-ref words (sub1 i))))))
         i))
     (define title-end (if (and run-start (< run-start n)) (second (vector-ref words (sub1 run-start))) body-end))
     (define fields (if (and run-start (< run-start n)) (run-from body words run-start title-end) '()))
     (item-line prefix form level box keyword gap (substring s kw-end title-end) fields br trailing)]))

(define (item-line->string l)
  (string-append (item-line-prefix l)
                 (or (item-line-keyword l) "") (item-line-keyword-gap l)
                 (item-line-title l)
                 (apply string-append (for/list ([f (in-list (item-line-fields l))]) (string-append (field-lead f) (field-raw f))))
                 (let ([b (item-line-braces l)]) (if b (string-append (braces-lead b) (braces-raw b)) ""))
                 (item-line-trailing l)))

;; A task: a checkbox, or a heading with a workflow keyword.
(define (item-line-task? l)
  (or (eq? (item-line-form l) 'checkbox) (and (eq? (item-line-form l) 'heading) (item-line-keyword l) #t)))

;; The task's kind: a checkbox's box gives it (decision 2); a heading's keyword does.
(define (item-line-kind l wf)
  (case (item-line-form l)
    [(checkbox) (item-line-box l)]
    [(heading) (and (item-line-keyword l) (workflow-kind wf (item-line-keyword l)))]
    [else #f]))

;; A checkbox whose keyword belongs to another kind than its box (`- [x] WAITING ...`).
(define (item-line-mismatch? l wf)
  (and (eq? (item-line-form l) 'checkbox) (item-line-keyword l)
       (not (eq? (workflow-kind wf (item-line-keyword l)) (item-line-box l)))))

(define (item-line-fields-named l name) (filter (lambda (f) (eq? (field-name f) name)) (item-line-fields l)))
(define (item-line-field l name) (findf (lambda (f) (eq? (field-name f) name)) (item-line-fields l)))
(define (item-line-field-value l name) (let ([f (item-line-field l name)]) (and f (field-value f))))
(define (item-line-brace-ref l key)
  (define b (item-line-braces l))
  (and b (let ([p (assoc key (braces-pairs b))]) (and p (cdr p)))))
(define (item-line-title-text l) (string-normalize-spaces (string-trim (item-line-title l))))

;; ---- writing fields --------------------------------------------------------------------------------------

(define (duration->text d)
  (apply string-append (for/list ([p (in-list (duration-parts d))])
                         (format "~a~a" (car p) (case (cdr p) [(minute) "m"] [(hour) "h"] [(day) "d"] [(week) "w"])))))

(define (repeat->text r)
  (string-append
   (match r
     [(repeat 1 (or 'day 'week 'month 'quarter 'year 'weekday) _ _) (symbol->string (repeat-unit r))]
     [(repeat 1 u _ _) #:when (member (symbol->string u) weekday-names) (symbol->string u)]
     [(repeat n u _ _) (format "~a ~as" n u)])
   (if (repeat-from-done? r) " from done" "")
   (if (repeat-until r) (string-append " until " (repeat-until r)) "")))

;; The canonical text of a field.
(define (field->text name v)
  (case name
    [(due start on done created) (string-append (symbol->string name) " " v)]
    [(at) (string-append "at " v)]
    [(warn estimate) (string-append (symbol->string name) " " (duration->text v))]
    [(every) (string-append "every " (repeat->text v))]
    [(after) (string-append "after " (if (eq? (task-ref-kind v) 'id) (string-append "^" (task-ref-target v))
                                         (string-append "[[" (task-ref-target v) "]]")))]
    [(person) (if (regexp-match? person-rx (string-append "@" v)) (string-append "@" v) (string-append "@[[" v "]]"))]
    [(tag) (string-append "#" v)]
    [(priority) (format "!~a" v)]
    [(id) (string-append "^" v)]))

(define (with-fields l fields) (struct-copy item-line l [fields fields]))

;; The line with `name` set to `v`: its first such field rewritten in place, else the field added at the
;; end of the run. Only that field's text changes.
(define (set-item-field l name v)
  (define raw (field->text name v))
  (define fs (item-line-fields l))
  (define i (index-where fs (lambda (f) (eq? (field-name f) name))))
  (if i
      (with-fields l (list-set fs i (struct-copy field (list-ref fs i) [value v] [raw raw])))
      (add-item-field l name v)))

;; The line with one more field at the end of the run (a second tag or person, say).
(define (add-item-field l name v)
  (define title (item-line-title l))
  ;; a title without a word cannot end where a run starts; a line with no title gets the field as title
  (define lead (if (or (pair? (item-line-fields l)) (regexp-match? #px"\\S$" title)) " " ""))
  (with-fields l (append (item-line-fields l) (list (field name v lead (field->text name v))))))

;; The line without any field named `name`.
(define (remove-item-field l name)
  (with-fields l (filter (lambda (f) (not (eq? (field-name f) name))) (item-line-fields l))))

(define (set-item-box l kind)
  (cond
    [(eq? (item-line-form l) 'checkbox)
     (define p (item-line-prefix l))
     (define i (let find ([k (sub1 (string-length p))]) (if (char=? (string-ref p k) #\]) (sub1 k) (find (sub1 k)))))
     (struct-copy item-line l [prefix (string-append (substring p 0 i) (kind-box kind) (substring p (add1 i)))] [box kind])]
    [else l]))

(define (set-item-keyword l kw)
  (cond
    [(not (memq (item-line-form l) '(checkbox heading))) l]
    [(not kw) (struct-copy item-line l [keyword #f] [keyword-gap ""])]
    [(item-line-keyword l) (struct-copy item-line l [keyword kw])]
    [else (struct-copy item-line l [keyword kw] [keyword-gap " "])]))

;; Field words in the title, where they are prose (decision 6): (pos . word) for each that would parse
;; as a field, pos an offset into the line. For the hint that offers to move them to the end.
(define (mid-line-fields l)
  (define start (+ (string-length (item-line-prefix l)) (string-length (or (item-line-keyword l) ""))
                   (string-length (item-line-keyword-gap l))))
  (define title (item-line-title l))
  (define ws (list->vector (split-words title 0)))
  (for/list ([i (in-range (vector-length ws))]
             #:when (let ([r (field-at title ws i (first (vector-ref ws i)))])
                      (and r (not (memq (field-name (car r)) '(tag person id))))))
    (cons (+ start (first (vector-ref ws i))) (third (vector-ref ws i)))))

;; ---- repeats ---------------------------------------------------------------------------------------------

;; The next date for a repeat whose current date is `base`, completed on `today`: the first date on the
;; cadence after today (so a task three weeks late comes back once, not three times); with `from done`,
;; one interval after today. #f when that passes `until`.
(define (next-repeat-date r base today)
  (define (step d)
    (match (repeat-unit r)
      ['day (date-add-days d (repeat-n r))]
      ['week (date-add-days d (* 7 (repeat-n r)))]
      ['month (date-add-months d (repeat-n r))]
      ['quarter (date-add-months d (* 3 (repeat-n r)))]
      ['year (date-add-months d (* 12 (repeat-n r)))]
      ['weekday (let next ([d (date-add-days d 1)]) (if (memv (date-weekday d) '(0 6)) (next (date-add-days d 1)) d))]
      [wd (define target (index-of weekday-names (symbol->string wd)))
          (date-add-days d (let ([k (modulo (- target (date-weekday d)) 7)]) (if (zero? k) 7 k)))]))
  (define next
    (if (repeat-from-done? r)
        (step today)
        (let loop ([d (step base)]) (if (string<=? d today) (loop (step d)) d))))
  (and (or (not (repeat-until r)) (string<=? next (repeat-until r))) next))

;; ---- state changes (docs/OUTLINE-FORMAT.md, sections 4, 5 and 8) ----------------------------------------------

;; The line moved to `kind` on `today`. A checkbox's box changes; a keyword (a heading's, or one after a box)
;; becomes the first keyword of that kind in the workflow, or goes when the kind has none. Done and cancelled
;; write `done TODAY`; open and in progress drop `done`. Completing a repeating task (decision 4) instead
;; advances its dates on the same line and leaves it open; the second value says so.
(define (transition-item-line l wf kind today)
  (define r (item-line-field-value l 'every))
  (define base (or (item-line-field-value l 'due) (item-line-field-value l 'on) (item-line-field-value l 'start)))
  (define next (and r (eq? kind 'done) (next-repeat-date r (or base today) today)))
  (cond
    [next
     (define shift (date-diff (or base today) next))
     (define moved
       (for/fold ([l l]) ([name (in-list '(due on start))])
         (define d (item-line-field-value l name))
         (if d (set-item-field l name (date-add-days d shift)) l)))
     (define dated (if base moved (set-item-field moved 'due next)))
     (values (set-kind (remove-item-field dated 'done) wf 'open) #t)]
    [else
     (define l2 (set-kind l wf kind))
     (values (if (memq kind '(done cancelled)) (set-item-field l2 'done today) (remove-item-field l2 'done)) #f)]))

(define (set-kind l wf kind)
  (define kw (item-line-keyword l))
  (define first-kw (workflow-first wf kind))
  (define l2 (set-item-box l kind))
  (cond
    [(eq? (item-line-form l) 'heading) (if first-kw (set-item-keyword l2 first-kw) l2)]
    [(and kw (equal? (workflow-kind wf kw) kind)) l2]
    [kw (set-item-keyword l2 first-kw)]
    [else l2]))

;; What `change-task-state` did: line (1-based), the old and new line text, the new kind, its keyword, the
;; task's title and id, and whether a repeat advanced instead.
(struct task-change (line old new kind keyword title id repeated?) #:transparent)

;; The task on line `line` of the note `text` moved to `kind`, with the workflow that applies there; #f
;; when that line starts no task.
(define (change-task-state text line kind today)
  (define item (for/first ([i (in-list (outline-items text))] #:when (= (outline-item-line i) line)) i))
  (and item (item-line-task? (outline-item-item item))
       (let*-values ([(l) (outline-item-item item)]
                     [(wf) (outline-item-workflow item)]
                     [(l2 repeated?) (transition-item-line l wf kind today)])
         (task-change line (item-line->string l) (item-line->string l2) (if repeated? 'done kind)
                      (or (item-line-keyword l2) (and repeated? (workflow-first wf 'done)))
                      (item-line-title-text l) (item-line-field-value l 'id) repeated?))))

;; ---- a whole note ------------------------------------------------------------------------------------------

;; The note's workflow from its front matter fields: `workflow:` when it reads, else the built-in one.
(define (note-workflow fields)
  (define v (let ([p (assoc "workflow" fields)]) (and p (cdr p))))
  (or (and (string? v) (parse-workflow v)) builtin-workflow))

;; Every heading and list item of the note `text`, in order, each with the line that starts it parsed.
;; Markdown decides what is a heading or a list item (so nothing in a code block counts); the parse
;; is fixed, whatever the app's settings: no keyword list and no date words are read from parameters.
(define (outline-items text)
  (define doc (parameterize ([heading-keywords '()] [date-keywords '()])
                (parse-blocks text #:extensions all-extensions)))
  (define kids (document-children doc))
  (define fields (or (for/or ([b (in-list kids)]) (and (front-matter? b) (front-matter-fields b))) '()))
  (define note-wf (note-workflow fields))
  (define note-tags
    (let ([v (let ([p (assoc "tags" fields)]) (and p (cdr p)))])
      (for/list ([t (in-list (cond [(string? v) (string-split v #px"[,\\s]+")] [(list? v) v] [else '()]))]
                 #:unless (string=? (string-trim t) ""))
        (regexp-replace #rx"^#" (string-trim t) ""))))
  ;; line starts, for offsets and line numbers
  (define starts (list->vector (cons 0 (for/list ([m (in-list (regexp-match-positions* #rx"\n" text))]) (cdr m)))))
  (define (line-index pos)
    (let search ([lo 0] [hi (sub1 (vector-length starts))])
      (if (>= lo hi) lo
          (let ([mid (quotient (+ lo hi 1) 2)]) (if (<= (vector-ref starts mid) pos) (search mid hi) (search lo (sub1 mid)))))))
  (define (line-at pos)
    (define i (line-index pos))
    (define s (vector-ref starts i))
    (define e (if (< (add1 i) (vector-length starts)) (sub1 (vector-ref starts (add1 i))) (string-length text)))
    (values (add1 i) s (regexp-replace #rx"\r$" (substring text s e) "")))
  ;; headings in force: (list level item-line workflow), innermost first
  (define stack '())
  (define (section-workflow)
    (or (for/or ([h (in-list stack)]) (third h)) note-wf))
  (define (inherited name)
    (remove-duplicates
     (append* (for/list ([h (in-list (reverse stack))])
                (map field-value (item-line-fields-named (second h) name))))))
  (define out '())
  (define (item! b)
    (define-values (line s str) (line-at (block-start b)))
    (define wf (section-workflow))
    (define l (parse-item-line str #:workflow wf))
    (set! out (cons (outline-item line s l wf (remove-duplicates (append note-tags (inherited 'tag))) (inherited 'person)
                                  (reverse (map (lambda (h) (item-line-title-text (second h))) stack)))
                    out))
    l)
  (let walk ([bs kids])
    (for ([b (in-list bs)])
      (cond
        [(heading? b)
         (define-values (line s str) (line-at (block-start b)))
         ;; the heading's own workflow field decides how its own keyword reads, too
         (define pre (parse-item-line str #:workflow (section-workflow)))
         (define own (let ([w (item-line-brace-ref pre "workflow")]) (and w (parse-workflow w))))
         (define level (or (item-line-level pre) 1))
         (set! stack (filter (lambda (h) (< (first h) level)) stack))
         (define l (item! b))
         (define l* (if own (parse-item-line str #:workflow own) l))
         (when own (set! out (cons (struct-copy outline-item (car out) [item l*] [workflow own]) (cdr out))))
         (set! stack (cons (list level l* own) stack))]
        [(list-item? b) (item! b) (walk (list-item-children b))]
        [(list-block? b) (walk (list-block-children b))]
        [(block-quote? b) (walk (block-quote-children b))]
        [else (void)])))
  (reverse out))

;; The tasks among `outline-items`: checkboxes, and headings with a keyword.
(define (outline-tasks text)
  (filter (lambda (i) (item-line-task? (outline-item-item i))) (outline-items text)))
