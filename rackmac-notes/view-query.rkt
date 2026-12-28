#lang racket/base
;; Views: a question about tasks, notes, sections or the time spent in a small language of English words (docs/OUTLINE-FORMAT.md, section 14), and its answer.
;;
;;   tasks where due before next monday and not done
;;   group by note
;;
;; Nothing here reads a file: the records are given, and records.rkt makes them of notes. Conditions are the expressions of the formulas under tables
;; (expression.rkt), worked out by the same engine.
(require racket/contract/base racket/list racket/string
         (only-in "../rackmac-sheets/functions.rkt" result-of) (only-in "../rackmac-sheets/values.rkt" book place zone zone-left) "expression.rkt")
(provide
 (contract-out
  [struct day ([number exact-integer?])]                     ; a field's value that is a day; the others are numbers, strings, booleans, lists of strings, and #f
  ;; kind: 'task, 'note, 'section or 'time, what was spent on one thing on one day, or 'template, which is never found: the names of its fields can be asked for before a note has them. fields: name in small letters -> value. id: a task's, or #f. source: whatever the caller wants back.
  [struct record ([kind (or/c 'task 'note 'section 'time 'template)] [fields (hash/c string? any/c)] [id (or/c #f string?)] [source any/c])]
  ;; cells: a value for each column. days: for a calendar and a timeline, the numbers of its first and its last day, or #f when it has none.
  [struct row ([record record?] [cells list?] [days (or/c #f (cons/c exact-integer? exact-integer?))])]
  ;; name: the value that they share, or #f when the view does not group. totals: as an answer's, of the group alone.
  [struct group ([name any/c] [rows (listof row?)] [totals (or/c #f list?)])]
  ;; found: how many there are, of which a limit may show fewer. totals: a number or #f for each column, or #f when none was asked for.
  [struct answer ([kind (or/c 'task 'note 'section 'time)] [layout (or/c 'list 'table 'board 'calendar 'timeline 'habits)] [columns (listof string?)] [grouped-by (or/c #f string?)] [groups (listof group?)]
                  [found exact-nonnegative-integer?] [totals (or/c #f list?)])]
  ;; today: "2027-01-08". me: the person's name in notes, without @. this: the title of the note that the view is in. function: as for formula-results.
  ;; Raises exn:fail:user, with words for the person, for what cannot be read.
  [ask-view (->* (string? (listof record?) #:today string? #:me string? #:this (or/c #f string?)) (#:function (-> string? (or/c #f procedure?))) answer?)]
  [value-words (-> any/c string?)]))

(struct day (number) #:transparent)
(struct record (kind fields id source))
(struct row (record cells days))
(struct group (name rows totals))
(struct answer (kind layout columns grouped-by groups found totals))

(define (refuse . words) (raise-user-error (apply format words)))

;; ---- the clauses ------------------------------------------------------------------------------------

(define kinds '(("tasks" . task) ("notes" . note) ("sections" . section) ("time" . time)))
(define clause-start #px"(?i:(?<![\\w.])(where|group\\s+by|sort\\s+by|limit|show(?:\\s+as)?|total)(?!\\w)|(?<![\\w.])(order):)")

;; What a text in quotes says starts no clause.
(define (without-quoted s) (regexp-replace* #px"\"[^\"]*\"" s (lambda (q) (make-string (string-length q) #\"))))
(define (clauses-of text)
  (define s (string-normalize-spaces text))
  (define starts (regexp-match-positions* clause-start (without-quoted s)))
  (define (tidy part) (string-trim (string-trim part) #px"\\s*,\\s*" #:left? #f))
  (define said
    (for/list ([p (in-list starts)] [next (in-list (append (map car (if (pair? starts) (rest starts) '())) (list (string-length s))))])
      (define word (string-downcase (substring s (car p) (cdr p))))
      (cons (string-normalize-spaces (regexp-replace #rx" as$|:$" word "")) (tidy (substring s (cdr p) next)))))
  (define twice (check-duplicates (map car said)))
  (when twice (refuse "\u201C~a\u201D is there twice." twice))
  (values (string-downcase (tidy (substring s 0 (if (pair? starts) (caar starts) (string-length s))))) said))

(define (named list-of-names said)
  (or (findf (lambda (n) (string-ci=? n said)) list-of-names) (refuse "There is no field named \u201C~a\u201D here." said)))
(define (commas s) (filter (lambda (w) (not (string=? w ""))) (map string-trim (string-split s ","))))

;; ---- conditions -------------------------------------------------------------------------------------

;; Priorities by their words, more for what matters more.
(define priorities '(("highest" . 5) ("high" . 4) ("medium" . 3) ("low" . 2) ("lowest" . 1)))
(define predicates '("open" "in progress" "done" "cancelled" "overdue" "blocked" "ready"))
(define reserved '("today" "tomorrow" "yesterday" "next" "last" "yes" "no" "true" "false" "not" "and" "or"))

;; What the names in a condition are. A single word right after `is` or `contains` is the text it is, note.type is Project, also when a field of some other note has that name:
;; else the answer would hang on what other notes have. After = it is the field, when there is one.
(define ((names-of fields) s i)
  (define (match-here rx) (regexp-match rx s i))
  (define after-is? (regexp-match? #px"(?i:\\bis|\\bis\\s+not|\\bcontains|=|<>)\\s*$" (substring s 0 i)))
  (define after-word? (regexp-match? #px"(?i:\\bis|\\bis\\s+not|\\bcontains)\\s*$" (substring s 0 i)))
  (define (a-word? f) (regexp-match? #px"^\\p{L}(?:\\p{L}|\\p{N}|[_-])*$" f))
  (cond
    [(match-here #px"^#((?:\\p{L}|\\p{N}|[_/-])+)") => (lambda (m) (cons (list 'tagged (second m)) (+ i (string-length (first m)))))]
    [(match-here #px"^@(?:\\[\\[([^]]+)\\]\\]|((?:\\p{L}|\\p{N}|[_.-])+))") => (lambda (m) (cons (list 'person (or (second m) (third m))) (+ i (string-length (first m)))))]
    [(name-at (append (list (cons "me" '(me)) (cons "this" '(this)))
                      (for/list ([p (in-list predicates)] #:when (or (member p fields) after-is?)) (cons p (list 'is p)))
                      (if after-is? (for/list ([p (in-list priorities)]) (cons (car p) (list 'priority (cdr p) (car p)))) '())
                      (for/list ([f (in-list fields)] #:unless (or (member f predicates) (and after-word? (a-word? f)))) (cons f (list 'field f))))
              s i)]
    [(name-at (map (lambda (p) (cons (car p) (list 'priority (cdr p) (car p)))) priorities) s i)]
    [(and after-is? (match-here #px"^\\p{L}(?:\\p{L}|\\p{N}|[_-])*(?![\\w(])"))
     => (lambda (m) (and (not (member (string-downcase (first m)) reserved)) (cons (string->immutable-string (first m)) (+ i (string-length (first m))))))]
    [else #f]))

(define (field? t) (and (pair? t) (eq? (first t) 'field)))
(define (text-of t)
  (cond [(string? t) t] [(and (pair? t) (memq (first t) '(tagged person))) (second t)] [(and (pair? t) (eq? (first t) 'priority)) (third t)] [(and (pair? t) (eq? (first t) 'is)) (second t)] [else #f]))
;; lists?: whether a field has lists of texts.
(define (condition-of tree lists? me this)
  (define (has name what) (list 'has name (string-foldcase what)))
  (define (truth t)          ; where yes or no is wanted
    (cond [(field? t) (list 'call "NOT" (list 'call "ISBLANK" t))]
          [(and (pair? t) (eq? (first t) 'tagged)) (has "tag" (second t))]
          [(and (pair? t) (eq? (first t) 'person)) (has "person" (second t))]
          [(equal? t '(me)) (has "person" me)]
          [(and (pair? t) (eq? (first t) 'call) (member (second t) '("AND" "OR" "NOT"))) (list* 'call (second t) (map truth (cddr t)))]
          [else (plain t)]))
  (define (plain t)
    (cond
      [(not (pair? t)) t]
      [else
       (case (first t)
         [(= <>)
          (define-values (a b) (values (second t) (third t)))
          (define same
            (cond [(and (field? a) (lists? (second a))) (has (second a) (if (equal? b '(me)) me (or (text-of b) (refuse "What ~a is compared with has to be a word." (second a)))))]
                  [(and (equal? a '(field "state")) (text-of b)) (list 'is (text-of b))]
                  [(and (equal? a '(field "priority")) (text-of b)) (list '= a (cdr (or (assoc (string-downcase (text-of b)) priorities) (refuse "There is no priority named \u201C~a\u201D." (text-of b)))))]
                  [(and (field? a) (equal? b '(this))) (list '= a (or this (refuse "This note has no name yet.")))]
                  [(and (field? a) (equal? b '(me))) (list '= a me)]
                  [(and (pair? b) (eq? (first b) 'is)) (list '= (plain a) (second b))]
                  [else (list '= (plain a) (plain b))]))
          (if (eq? (first t) '=) same (list 'call "NOT" same))]
         ;; what is not there is not before a day, nor after it
         [(< <= > >=) (define there (for/list ([x (in-list (rest t))] #:when (field? x)) (truth x)))
                      (define its (cons (first t) (map plain (rest t))))
                      (if (null? there) its (list* 'call "AND" (append there (list its))))]
         [(call) (define all (cddr t))
                 (if (and (equal? (second t) "ISNUMBER") (pair? all) (pair? (first all)) (equal? (take (first all) (min 2 (length (first all)))) '(call "SEARCH"))
                          (field? (fourth (first all))) (lists? (second (fourth (first all)))))
                     (has (second (fourth (first all))) (or (text-of (third (first all))) ""))       ; tag contains home
                     (list* 'call (second t) (if (member (second t) '("AND" "OR" "NOT")) (map truth all) (map plain all))))]
         [(priority) (second t)]
         [(tagged person me) (truth t)]
         [(this) (or this (refuse "This note has no name yet."))]
         [(field is) t]
         [else (cons (first t) (map plain (rest t)))])]))
  (truth tree))

(define (yes? v) (cond [(eq? v 'TRUE) #t] [(real? v) (not (zero? v))] [(string? v) (not (string=? v ""))] [else #f]))
(define (engine-value name v)
  (cond [(and (string=? name "priority") (assoc v priorities)) => cdr]
        [(day? v) (day-number v)] [(string? v) (string->immutable-string v)] [(eq? v #t) 'TRUE] [(list? v) (and (pair? v) (string->immutable-string (string-join v ", ")))] [else v]))

(define ((tester condition today function) r)
  (define fields (record-fields r))
  (define names (list->vector (hash-keys fields)))
  (define (value-at _sheet _row column) (and (< column (vector-length names)) (engine-value (vector-ref names column) (hash-ref fields (vector-ref names column)))))
  (define (nothing . _) #f)
  (define a-book
    (book value-at (lambda (z proc) (let ([v (value-at #f 0 (zone-left z))]) (when v (proc 0 0 v)))) (lambda (_) 1) nothing nothing (lambda (_n p) (values #f p)) (lambda (_) (vector)) (lambda (_) '())
          nothing (make-hash) #f (iso->number today)))
  (define (result t) (result-of t (place 'view 0 0 0 0) a-book))
  (define (with-values t)
    (cond [(not (pair? t)) t]
          [else (case (first t)
                  [(field) (define c (or (for/first ([n (in-vector names)] [i (in-naturals)] #:when (string=? n (second t))) i) (vector-length names)))       ; past the last: nothing is there
                           (zone 'view 0 c 0 c)]
                  [(is) (if (hash-ref fields (string-downcase (second t)) #f) 'TRUE 'FALSE)]
                  [(has) (if (member (third t) (map string-foldcase (let ([v (hash-ref fields (second t) #f)]) (cond [(list? v) v] [(string? v) (list v)] [else '()])))) 'TRUE 'FALSE)]
                  [else (cons (first t) (map with-values (rest t)))])]))
  (define tree
    (with-functions (with-values condition)
                    (lambda (name trees)
                      (define f (or (function (string-downcase name)) (refuse "There is no function named ~a." (string-downcase name))))
                      (define v (apply f (map result trees)))
                      (cond [(eq? v #t) 'TRUE] [(not v) 'FALSE] [(string? v) (string->immutable-string v)] [else v]))))
  (define v (result tree))
  (when (eq? v '?) (refuse "The condition cannot be worked out."))
  (yes? v))

;; ---- the answer -------------------------------------------------------------------------------------

(define (field-of r name) (hash-ref (record-fields r) name #f))
(define (blank? v) (or (not v) (null? v) (equal? v "")))
(define state-names '("in progress" "open" "done" "cancelled"))
;; An order between any two values: days and numbers before words. What matters more, and the state that is nearer to hand, comes first.
(define (key-of name v)
  (cond [(string=? name "priority") (- (cdr (or (assoc v priorities) '("" . 0))))]
        [(string=? name "state") (or (index-of state-names v) 9)]
        [(day? v) (day-number v)] [(eq? v #t) 0] [(list? v) (string-foldcase (string-join v ", "))] [(string? v) (string-foldcase v)] [else v]))
(define (before? a b) (cond [(and (real? a) (real? b)) (< a b)] [(real? a) #t] [(real? b) #f] [else (string<? a b)]))
(define ((sooner? keys) a b)      ; keys: (cons name down?); what has no value is last either way
  (let next ([keys keys])
    (cond
      [(null? keys) #f]
      [else
       (define name (car (first keys)))
       (define-values (va vb) (values (field-of a name) (field-of b name)))
       (cond
         [(and (blank? va) (blank? vb)) (next (rest keys))]
         [(blank? va) #f] [(blank? vb) #t]
         [else (define-values (ka kb) (values (key-of name va) (key-of name vb)))
               (cond [(before? ka kb) (not (cdr (first keys)))] [(before? kb ka) (cdr (first keys))] [else (next (rest keys))])])])))

(define defaults
  (hasheq 'task '(("title" "due" "note") ("due" "priority")) 'note '(("title" "folder" "modified") ("title")) 'section '(("title" "note") ("note")) 'time '(("title" "note" "day" "hours") ("day" "times"))))

(define (ask-view text records #:today today #:me me #:this this #:function [function (lambda (_) #f)])
  (when (> (string-length text) 4000) (refuse "This view is too long."))
  (define-values (what said) (clauses-of text))
  (define kind (cond [(assoc what kinds) => cdr] [else (refuse "A view starts with tasks, notes, sections or time, such as: tasks where not done")]))
  (define (clause name) (let ([c (assoc name said)]) (and c (if (string=? (cdr c) "") (refuse "Something is missing after \u201C~a\u201D." name) (cdr c)))))
  (define mine (filter (lambda (r) (eq? (record-kind r) kind)) records))
  (define values-of (for*/fold ([all (hash)]) ([r (in-list mine)] [(n v) (in-hash (record-fields r))]) (if (hash-ref all n #f) all (hash-set all n v))))
  (define of-templates
    (for*/list ([r (in-list records)] #:when (eq? (record-kind r) 'template) [n (in-hash-keys (record-fields r))]) (if (eq? kind 'note) n (string-append "note." n))))
  (define fields (sort (remove-duplicates (append (known-fields kind) (hash-keys values-of) of-templates)) string<?))
  (define (lists? name) (or (member name '("tag" "person")) (pair? (hash-ref values-of name #f))))

  (define condition (let ([w (clause "where")]) (and w (condition-of (read-expression w (names-of fields)) lists? me this))))
  (define keys
    (let ([s (clause "sort by")])
      (if s
          (for/list ([k (in-list (commas s))])
            (define m (regexp-match #px"^(.*?)(?:\\s+(?i:(descending|desc|down)|ascending|asc|up))?$" k))
            (cons (named fields (second m)) (and (third m) #t)))
          (map (lambda (n) (cons n #f)) (second (hash-ref defaults kind))))))
  (define grouped-by (let ([g (clause "group by")]) (and g (named fields g))))
  (define limit (let ([l (clause "limit")]) (and l (let ([n (string->number l 10)]) (if (exact-positive-integer? n) n (refuse "A limit is a number, such as: limit 20"))))))
  (define-values (layout by columns)
    (let* ([m (regexp-match #px"^(\\S+)(?:\\s+(?i:by)\\s+(.*?))?(?:\\s+(?i:with)\\s+(.*))?$" (or (clause "show") "list"))])
      (define its (and m (assoc (string-downcase (second m)) '(("list" . list) ("table" . table) ("board" . board) ("calendar" . calendar) ("timeline" . timeline) ("habits" . habits)))))
      (unless its (refuse "A view can show as list, table, board, calendar, timeline or habits."))
      (when (and (third m) (not (memq (cdr its) '(calendar timeline)))) (refuse "Only a calendar and a timeline are shown by a day, such as: show as calendar by due"))
      (values (cdr its) (and (third m) (named fields (third m))) (if (fourth m) (map (lambda (c) (named fields c)) (commas (fourth m))) (first (hash-ref defaults kind))))))
  (when (and (eq? layout 'calendar) grouped-by) (refuse "A calendar has its days for groups. Leave out: group by ~a" grouped-by))
  (when (and (eq? layout 'board) (not grouped-by)) (refuse "A board needs to know its columns, such as: group by state"))
  (define summed (let ([t (clause "total")]) (and t (map (lambda (c) (named fields c)) (commas t)))))
  (define order
    (let ([o (clause "order")]) (if o (for/list ([w (in-list (string-split o))]) (if (regexp-match? #rx"^\\^." w) (substring w 1) (refuse "After order: come the names of tasks, such as ^call-bob"))) '())))

  (when (and (eq? layout 'habits) (not (eq? kind 'task))) (refuse "Habits are tasks that repeat, such as: tasks where #health show as habits"))
  (define asked-of (if (eq? layout 'habits) (filter (lambda (r) (field-of r "every")) mine) mine))
  (define found (let ([its (if condition (filter (tester condition today function) asked-of) asked-of)]) (sort its (sooner? keys))))
  (define ordered
    (if (null? order) found
        (let-values ([(first-ones others) (partition (lambda (r) (member (record-id r) order)) found)])
          (append (sort first-ones < #:key (lambda (r) (index-of order (record-id r)))) others))))
  (define shown (if (and limit (> (length ordered) limit)) (take ordered limit) ordered))
  (define (as-row r) (row r (map (lambda (c) (field-of r c)) columns) (days-of r)))
  ;; The day that something happens comes before the one that it is due, and a note's own date before the one that its file was changed.
  (define (days-of r)
    (define (first-day names) (for/or ([n (in-list names)]) (let ([v (field-of r n)]) (and (day? v) (day-number v)))))
    (define one (and (memq layout '(calendar timeline)) (first-day (if by (list by) '("on" "due" "date" "modified" "day")))))
    (cond [(or by (eq? layout 'calendar)) (and one (cons one one))]
          [(eq? layout 'timeline)
           (define-values (from to) (values (first-day '("start")) (first-day '("due" "end" "on" "date"))))
           (cond [(and from to) (cons (min from to) (max from to))] [(or from to) => (lambda (d) (cons d d))] [else #f])]
          [else #f]))
  (define (sums its)
    (and summed (for/list ([c (in-list columns)]) (and (member c summed) (for/sum ([r (in-list its)]) (let ([v (field-of r c)]) (if (real? v) v 0)))))))
  ;; a sum is of all that were found, also of those past the limit
  (define (groups-of r) (let ([v (field-of r grouped-by)]) (cond [(blank? v) '(#f)] [(list? v) v] [else (list v)])))
  (define (in-groups)
    (define all
      (for*/fold ([all (hash)]) ([r (in-list shown)] [v (in-list (groups-of r))])
        (hash-update all v (lambda (its) (cons r its)) '())))
    (define-values (none some) (partition not (hash-keys all)))
    (for/list ([v (in-list (append (sort some (lambda (a b) (before? (key-of grouped-by a) (key-of grouped-by b)))) none))])
      (group v (map as-row (reverse (hash-ref all v))) (sums (filter (lambda (r) (member v (groups-of r))) found)))))
  (answer kind layout columns grouped-by (cond [grouped-by (in-groups)] [(null? shown) '()] [else (list (group #f (map as-row shown) #f))]) (length found) (sums found)))

(define (known-fields kind)
  (case kind
    [(task) (append predicates '("title" "note" "folder" "heading" "state" "keyword" "due" "start" "on" "at" "closed" "created" "every" "estimate" "priority" "tag" "person" "id" "waits for" "done days"))]
    [(note) '("title" "folder" "modified" "tag" "open tasks" "done tasks" "overdue tasks" "estimate" "type")]
    [(time) '("title" "note" "folder" "day" "hours" "times" "month" "this week" "last week" "this month" "last month")]
    [else '("title" "note" "folder" "level" "tag" "person" "open tasks" "done tasks" "overdue tasks" "estimate")]))

(define (value-words v)
  (cond [(blank? v) ""] [(day? v) (number->iso (day-number v))] [(eq? v #t) "yes"] [(list? v) (string-join v ", ")] [(string? v) v]
        [(integer? v) (number->string (inexact->exact v))] [else (let ([s (number->string (/ (round (* 100 (exact->inexact v))) 100))]) (regexp-replace #rx"[.]0$" s ""))]))
