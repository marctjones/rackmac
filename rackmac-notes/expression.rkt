#lang racket/base
;; The expressions that formulas under tables and views share (docs/OUTLINE-FORMAT.md, section 13): numbers, days, texts, names, functions and comparisons in
;; words. What is read is the tree that rackmac-sheets/functions.rkt works out, so a function means the same in a note as in a workbook.
;;
;; Reading calls nothing and looks nothing up but the names that it is given. There is no way from here to Racket's reader or to eval.
(require racket/contract/base racket/list racket/string
         (only-in "../rackmac-sheets/number-format.rkt" date->day day->date) (only-in "../rackmac-sheets/functions.rkt" function-takes) (only-in "../rackmac-markdown/outline.rkt" parse-date))
(provide
 (contract-out
  ;; names: gives what stands at a place of the text and where it ends, (cons tree end), or #f. It is asked before anything but numbers, days and texts.
  ;; Raises exn:fail:user, with words for the person.
  [read-expression (->* (string?) ((-> string? exact-nonnegative-integer? (or/c #f (cons/c any/c exact-positive-integer?)))) any/c)]
  ;; The longest of the names that stands at the place as whole words, small letters and capitals being the same: the pair of it, and where it ends.
  [name-at (-> (listof (cons/c string? any/c)) string? exact-nonnegative-integer? (or/c #f (cons/c any/c exact-positive-integer?)))]
  [iso->number (-> string? exact-integer?)]                 ; of "2027-01-08", in the calendar of workbooks
  [number->iso (-> exact-nonnegative-integer? string?)]     ; the other way round
  ;; The tree with each call of a function that the engine does not have in the place of what `call` gives for its name and its trees.
  [with-functions (-> any/c (-> string? list? any/c) any/c)]))

(define (iso->number s) (let ([d (parse-date s)]) (date->day (first d) (second d) (third d) #f)))
(define (number->iso n)
  (define-values (y m d) (day->date n #f))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (format "~a-~a-~a" y (two m) (two d)))

(define (word-char? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)))
(define (ends-word? s i) (or (>= i (string-length s)) (not (word-char? (string-ref s i))) (and (> i 0) (not (word-char? (string-ref s (sub1 i)))))))
(define (name-at names s i)
  (define (here? name)
    (define end (+ i (string-length name)))
    (and (> (string-length name) 0) (<= end (string-length s)) (string-ci=? name (substring s i end)) (ends-word? s end)))
  (define its (filter (lambda (n) (here? (car n))) names))
  (and (pair? its) (let ([n (argmax (lambda (n) (string-length (car n))) its)]) (cons (cdr n) (+ i (string-length (car n)))))))

(define weekdays '("sunday" "monday" "tuesday" "wednesday" "thursday" "friday" "saturday"))
(define now '(call "TODAY"))
(define most-deep 100)

(define (read-expression s [names (lambda (_s _i) #f)])
  (define n (string-length s))
  (define at 0)
  (define deep 0)
  (define (skip!) (let loop () (when (and (< at n) (char-whitespace? (string-ref s at))) (set! at (add1 at)) (loop))))
  (define (left) (let ([w (string-trim (substring s (min at n)))]) (if (> (string-length w) 30) (string-append (substring w 0 30) "\u2026") w)))
  (define (refuse) (raise-user-error (if (string=? (left) "") "Something is missing at the end." (format "\u201C~a\u201D is not understood here." (left)))))
  ;; Takes these characters, or these words with any blanks between them, when they are next.
  (define (sign? text) (skip!) (and (<= (+ at (string-length text)) n) (string=? text (substring s at (+ at (string-length text)))) (set! at (+ at (string-length text))) #t))
  (define (take? rx) (skip!) (let ([m (regexp-match-positions rx s at)]) (and m (begin (set! at (cdar m)) #t))))
  (define (matched rx) (skip!) (let ([m (regexp-match rx s at)]) (and m (begin (set! at (+ at (string-length (car m)))) m))))

  (define (either)
    (let more ([a (both)]) (if (take? #px"^(?i:or)\\b") (more (list 'call "OR" a (both))) a)))
  (define (both)
    (let more ([a (negation)]) (if (take? #px"^(?i:and)\\b") (more (list 'call "AND" a (negation))) a)))
  (define (negation)
    (cond [(take? #px"^(?i:not)\\b(?!\\s*[(].*[)]\\s*[-+*/&])") (deeper (lambda () (list 'call "NOT" (negation))))] [else (comparison)]))
  (define (comparison)
    (define a (joined))
    (define op
      (cond [(take? #px"^(?i:is\\s+not)\\b") '<>] [(take? #px"^(?i:on\\s+or\\s+before)\\b") '<=] [(take? #px"^(?i:on\\s+or\\s+after)\\b") '>=]
            [(take? #px"^(?i:is)\\b") '=] [(take? #px"^(?i:before)\\b") '<] [(take? #px"^(?i:after)\\b") '>] [(take? #px"^(?i:contains)\\b") 'contains]
            [(sign? "<=") '<=] [(sign? ">=") '>=] [(or (sign? "<>") (sign? "!=")) '<>] [(sign? "=") '=] [(sign? "<") '<] [(sign? ">") '>] [else #f]))
    (cond [(not op) a]
          [(eq? op 'contains) (list 'call "ISNUMBER" (list 'call "SEARCH" (joined) a))]
          [else (list op a (joined))]))
  (define (joined) (let more ([a (sum)]) (if (sign? "&") (more (list '& a (sum))) a)))
  (define (sum)
    (let more ([a (product)]) (cond [(sign? "+") (more (list '+ a (product)))] [(sign? "-") (more (list '- a (product)))] [else a])))
  (define (product)
    (let more ([a (signed)]) (cond [(sign? "*") (more (list '* a (signed)))] [(sign? "/") (more (list '/ a (signed)))] [else a])))
  ;; -2^2 is -4 here, as people write it
  (define (signed) (if (sign? "-") (deeper (lambda () (list 'negated (signed)))) (raised)))
  (define (raised) (let ([a (one)]) (if (sign? "^") (list '^ a (deeper signed)) a)))
  (define (deeper f)
    (set! deep (add1 deep))
    (when (> deep most-deep) (raise-user-error "This is nested too deeply."))
    (begin0 (f) (set! deep (sub1 deep))))
  (define (one)
    (skip!)
    (define day (regexp-match #px"^\\d{4}-\\d{2}-\\d{2}(?!\\d)" s at))
    (cond
      [day (unless (parse-date (car day)) (raise-user-error (format "~a is no day." (car day))))
           (set! at (+ at 10))
           (iso->number (car day))]
      [(matched #px"^(\\d+(?:[.]\\d+)?|[.]\\d+)(?!\\w|[.,]\\d)")
       => (lambda (m)
            (define number (string->number (if (regexp-match? #rx"^[.]" (car m)) (string-append "0" (car m)) (car m)) 10))
            (cond [(take? #px"^(?i:days?)\\b") number] [(take? #px"^(?i:weeks?)\\b") (* 7 number)] [(sign? "%") (list 'percent number)] [else number]))]
      [(regexp-match? #px"^[0-9.]" s at) (raise-user-error (format "\u201C~a\u201D: a number here has a point for its decimals and nothing between the thousands." (left)))]
      [(matched #px"^\"((?:[^\"]|\"\")*)\"") => (lambda (m) (string->immutable-string (string-replace (cadr m) "\"\"" "\"")))]
      [(sign? "(") (deeper (lambda () (begin0 (either) (unless (sign? ")") (raise-user-error "A bracket is not closed.")))))]
      [(let ([f (function-here)] [found (names s at)]) (and found (not (and f (= (cdr found) (+ at (string-length f))))) found)) => (lambda (found) (set! at (cdr found)) (car found))]
      [(function-here) => (lambda (name) (set! at (+ at (string-length name))) (sign? "(") (deeper (lambda () (list* 'call (string-upcase name) (arguments)))))]
      [(take? #px"^(?i:today)\\b") now]
      [(take? #px"^(?i:tomorrow)\\b") (list '+ now 1)]
      [(take? #px"^(?i:yesterday)\\b") (list '- now 1)]
      [(take? #px"^(?i:next\\s+week)\\b") (list '+ now 7)]
      [(take? #px"^(?i:last\\s+week)\\b") (list '- now 7)]
      [(take? #px"^(?i:next\\s+month)\\b") (list 'call "EDATE" now 1)]
      [(take? #px"^(?i:last\\s+month)\\b") (list 'call "EDATE" now -1)]
      ;; the first one after today
      [(matched #px"^(?i:next\\s+(sunday|monday|tuesday|wednesday|thursday|friday|saturday))\\b")
       => (lambda (m) (define wanted (add1 (index-of weekdays (string-downcase (cadr m)))))
            (list '+ (list '+ now 1) (list 'call "MOD" (list '- (list '- wanted (list 'call "WEEKDAY" now)) 1) 7)))]
      [(take? #px"^(?i:yes|true)\\b") 'TRUE]
      [(take? #px"^(?i:no|false)\\b") 'FALSE]
      [else (refuse)]))
  (define (function-here) (let ([m (regexp-match #px"^([A-Za-z][A-Za-z0-9_-]*(?:[.][A-Za-z]+)?)(?=[(])" s at)]) (and m (cadr m))))
  (define (arguments)
    (if (sign? ")") '()
        (let more ([out (list (either))])
          (cond [(or (sign? ",") (sign? ";")) (more (cons (either) out))] [(sign? ")") (reverse out)] [else (if (string=? (left) "") (raise-user-error "A bracket is not closed.") (refuse))]))))
  (when (> n 2000) (raise-user-error "This is too long."))
  (begin0 (either) (skip!) (when (< at n) (refuse))))

(define (with-functions tree call)
  (let walk ([t tree])
    (cond [(not (pair? t)) t]
          [(eq? (car t) 'call) (define all (map walk (cddr t))) (if (function-takes (cadr t)) (list* 'call (cadr t) all) (call (cadr t) all))]
          [else (cons (car t) (map walk (cdr t)))])))
