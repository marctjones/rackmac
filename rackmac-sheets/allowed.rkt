#lang racket/base
;; What an Excel file allows in a cell (data validation): a list of values, or numbers, dates and texts of some size. Here are its rules as the file has them, and
;; whether a value keeps one. What a rule's formulas come to, the workbook works out (workbook.rkt).
(require racket/contract/base racket/list racket/string "formula.rkt" "scan.rkt" "sheet-xml.rkt" (only-in "values.rkt" zone?))
(define index/c exact-nonnegative-integer?)
(define range/c (list/c index/c index/c index/c index/c))      ; top left bottom right
(provide
 (contract-out
  ;; one, two: its formulas, or #f. style: of its answer to a value that it does not allow, or #f for none. title, words: of that answer, "" for none of its own.
  ;; prompt: what it says at the cell, or #f. picks?: whether a list may be chosen from.
  [struct rule ([ranges (non-empty-listof range/c)] [type (or/c 'whole 'decimal 'list 'date 'time 'textLength 'custom)] [operator string?] [one (or/c #f string?)] [two (or/c #f string?)]
                [style (or/c #f 'stop 'warning 'information)] [title string?] [words string?] [prompt (or/c #f string?)] [picks? boolean?])]
  [read-rules (-> bytes? (listof rule?))]                                    ; those in what follows the cells of a worksheet
  [rule-at (-> (listof rule?) index/c index/c (or/c #f rule?))]
  [rule-shift (-> rule? index/c index/c (values exact-integer? exact-integer?))]      ; how far a cell is from the one that the formulas are written for
  [written-list (-> rule? (or/c #f (listof string?)))]                       ; the values of a list that stand in the rule itself
  ;; Whether it allows a value, which shows as this text. result: a formula -> its value, '? for unknown. listed: gives the values of its list, or '?.
  ;; What is not known is allowed.
  [allows? (-> rule? any/c string? (-> string? any/c) (-> (or/c '? list?)) boolean?)]
  [answer-of (-> rule? string?)]))      ; its own words, or ours

(struct rule (ranges type operator one two style title words prompt picks?) #:transparent)
(define rule-rx #px#"(?s:<((?:[^:<> /]+:)?dataValidation)(?=[\\s/>])[^>]*(?:(?<=/)>|>.*?</\\1>))")
(define (text b) (unescaped (bytes->string/utf-8 b #\?)))

(define kept (make-weak-hasheq))      ; the bytes stay the same while only cells change
(define (read-rules bs)
  (hash-ref! kept bs (lambda () (if (regexp-match? #rx#"dataValidation" bs) (filter values (for/list ([e (in-list (regexp-match* rule-rx bs))]) (read-rule e))) '()))))
(define (read-rule e)
  (define (its name) (attribute-of e name))
  (define (on? name) (member (its name) '("1" "true")))
  (define (inside name)
    (define m (regexp-match (byte-pregexp (bytes-append #"(?s:<((?:[^:<> /]+:)?" name #")(?:\\s[^>]*)?>(.*?)</\\1>)")) e))
    (and m (let ([s (string-trim (text (regexp-replace* #rx#"<[^>]*>" (caddr m) #"")))]) (and (not (string=? s "")) (string->immutable-string s)))))
  (define ranges (filter-map range-in (string-split (or (its #"sqref") (inside #"sqref") ""))))
  (define type (let ([t (its #"type")]) (and t (member t '("whole" "decimal" "list" "date" "time" "textLength" "custom")) (string->symbol t))))
  (define says? (on? #"showInputMessage"))
  (define prompt (and says? (string-join (filter non-empty-string? (list (or (its #"promptTitle") "") (or (its #"prompt") ""))) ": ")))
  ;; one that allows everything may still say something
  (and (pair? ranges) (or type (and prompt (non-empty-string? prompt)))
       (rule ranges (or type 'custom) (or (its #"operator") "between") (if type (inside #"formula1") "TRUE") (inside #"formula2")
             (and (on? #"showErrorMessage") (case (its #"errorStyle") [("warning") 'warning] [("information") 'information] [else 'stop]))
             (or (its #"errorTitle") "") (or (its #"error") "") (and prompt (non-empty-string? prompt) (string->immutable-string prompt))
             (and (eq? type 'list) (not (on? #"showDropDown"))))))      ; that attribute hides it, whatever its name says
(define (range-in s)
  (define m (regexp-match #px"^[$]?([A-Za-z]{0,3})[$]?([0-9]*)(?::[$]?([A-Za-z]{0,3})[$]?([0-9]*))?$" s))
  (define (column b other) (cond [(and b (not (string=? b ""))) (letters->column (string-upcase b))] [else other]))
  (define (row b other) (cond [(and b (not (string=? b "")) (positive? (string->number b))) (sub1 (string->number b))] [else other]))
  (and m (let ([left (column (cadr m) 0)] [top (row (caddr m) 0)])
           (list top left (if (cadddr m) (max top (row (list-ref m 4) 1048575)) top) (if (cadddr m) (max left (column (cadddr m) 16383)) left)))))

(define (rule-at rules r c) (findf (lambda (one) (for/or ([a (in-list (rule-ranges one))]) (and (<= (first a) r (third a)) (<= (second a) c (fourth a))))) rules))
(define (rule-shift one r c) (define a (first (rule-ranges one))) (values (- r (first a)) (- c (second a))))
(define (written-list one)
  (define m (and (eq? (rule-type one) 'list) (rule-one one) (regexp-match #px"^\"((?:[^\"]|\"\")*)\"$" (rule-one one))))
  (and m (for/list ([s (in-list (string-split (string-replace (cadr m) "\"\"" "\"") "," #:trim? #f))] #:unless (string=? (string-trim s) "")) (string->immutable-string (string-trim s)))))

(define (allows? one v shown result listed)
  (define (compared n)
    (define a (and (rule-one one) (result (rule-one one))))
    (define b (and (rule-two one) (result (rule-two one))))
    (case (rule-operator one)
      [("between" "notBetween")
       (or (not (real? a)) (not (real? b)) (let ([in? (<= (min a b) n (max a b))]) (if (string=? (rule-operator one) "between") in? (not in?))))]
      [else
       (or (not (real? a))
           (case (rule-operator one)
             [("equal") (= n a)] [("notEqual") (not (= n a))] [("lessThan") (< n a)] [("lessThanOrEqual") (<= n a)] [("greaterThan") (> n a)] [("greaterThanOrEqual") (>= n a)] [else #t]))]))
  (cond
    [(or (not v) (eq? v '?)) #t]
    [else
     (case (rule-type one)
       [(list)
        (define written (written-list one))
        (if written
            (and (or (member (if (string? v) (string-trim v) shown) written) (and (real? v) (for/or ([w (in-list written)]) (equal-number? (string->number w 10) v)))) #t)
            (let ([all (listed)])
              (or (eq? all '?) (for/or ([a (in-list all)]) (if (and (string? a) (string? v)) (string-ci=? (string-trim a) (string-trim v)) (or (equal? a v) (equal-number? a v)))))))]
       [(whole) (and (real? v) (integer? v) (compared v))]
       [(decimal date time) (and (real? v) (compared v))]
       [(textLength) (compared (string-length (if (string? v) v shown)))]
       [else (let ([now (if (rule-one one) (result (rule-one one)) '?)]) (not (or (eq? now 'FALSE) (and (real? now) (zero? now)) (and (symbol? now) (not (memq now '(TRUE ?)))))))])]))
(define (equal-number? a b) (and (real? a) (real? b) (= a b)))

(define (answer-of one)
  (define own (string-join (filter non-empty-string? (list (rule-title one) (rule-words one))) ": "))
  (define (plain s) (and s (string->number s) s))
  (define-values (a b) (values (plain (rule-one one)) (plain (rule-two one))))
  (define size
    (case (rule-operator one)
      [("between") (and a b (format " from ~a to ~a" a b))] [("notBetween") (and a b (format " that is not from ~a to ~a" a b))]
      [("equal") (and a (format " that is ~a" a))] [("notEqual") (and a (format " other than ~a" a))]
      [("lessThan") (and a (format " less than ~a" a))] [("lessThanOrEqual") (and a (format " of ~a at most" a))]
      [("greaterThan") (and a (format " more than ~a" a))] [("greaterThanOrEqual") (and a (format " of ~a at least" a))] [else #f]))
  (define (sized what) (string-append "This cell takes only " what (or size " of the size that the file says") "."))
  (cond
    [(non-empty-string? own) own]
    [else
     (case (rule-type one)
       [(list) "This cell takes only the values of its list."]
       [(whole) (sized "a whole number")] [(decimal) (sized "a number")] [(textLength) (sized "a text with a length")]
       [(date) "This cell takes only some dates."] [(time) "This cell takes only some times."]
       [else "The file does not allow this value here."])]))
