#lang rackmac/part
;; Which headings a search finds, in the way that Org writes one: `+work-later`, `boss|urgent`, `PRIORITY="A"`, `DEADLINE<="<+1w>"`, `EFFORT>2/WAIT|NEXT`. What cannot be read so is said, not guessed.
(require racket/list racket/string "agenda.rkt" "dates.rkt")
(provide read-match)

;; -> a procedure from an entry to whether it is found, or a text that says why the words are no search. today: a number. now: "14:05".
(define (read-match words today now)
  (let/ec give-up
    (define (no why) (give-up why))
    (define-values (about states) (split-at-slash (string-trim words)))
    (define by-tags (if (string=? about "") #f (any-of (map (lambda (t) (read-terms t (lambda (s) (read-condition s today now no)) no)) (split-bars about no)))))
    (define by-state
      (cond [(not states) #f]
            [else
             (define open-only? (string-prefix? states "!"))
             (define rest-of-it (string-trim (if open-only? (substring states 1) states)))
             (define its (if (string=? rest-of-it "") #f (any-of (map (lambda (t) (read-terms t (read-state no) no)) (split-bars rest-of-it no)))))
             (lambda (e) (and (or (not open-only?) (and (entry-state e) (not (entry-done? e)))) (or (not its) (its e))))]))
    (unless (or by-tags by-state) (no "Type what to look for, such as a tag."))
    (lambda (e) (and (or (not by-tags) (by-tags e)) (or (not by-state) (by-state e)) #t))))
(define ((any-of all) e) (ormap (lambda (p) (p e)) all))

;; Where a character stands that is in no quotes and no braces.
(define (outside s char)
  (let loop ([i 0] [closing #f] [found '()])
    (cond [(= i (string-length s)) (reverse found)]
          [else (define c (string-ref s i))
                (cond [closing (loop (add1 i) (if (char=? c closing) #f closing) found)]
                      [(char=? c #\") (loop (add1 i) #\" found)]
                      [(char=? c #\{) (loop (add1 i) #\} found)]
                      [else (loop (add1 i) #f (if (char=? c char) (cons i found) found))])])))
(define (split-at-slash s)
  (define at (outside s #\/))
  (if (null? at) (values s #f) (values (string-trim (substring s 0 (first at))) (string-trim (regexp-replace #rx"^/" (substring s (add1 (first at))) "")))))
(define (split-bars s no)
  (define at (outside s #\|))
  (for/list ([from (in-list (cons 0 (map add1 at)))] [to (in-list (append at (list (string-length s))))])
    (define its (string-trim (substring s from to)))
    (when (string=? its "") (no "There is nothing on one side of a \u201C|\u201D."))
    its))

(define term-rx
  (pregexp (string-append "^[ \t]*&?[ \t]*([-+]?)(?:\\{([^}]*)\\}"
                          "|((?:\\p{L}|\\p{N}|_|\\\\-)+)[ \t]*(<>|!=|/=|<=|>=|==|=|<|>)[ \t]*(\\{[^}]*\\}|\"[^\"]*\"|[-+]?(?:\\d+(?:\\.\\d*)?|\\.\\d+)(?:[eE][-+]?\\d+)?)"
                          "|((?:\\p{L}|\\p{N}|[_@#%])+))")))
;; read: what stands in one term -> a procedure of an entry. All of them have to be so.
(define (read-terms s read no)
  (define all
    (let loop ([s s])
      (cond [(string=? (string-trim s) "") '()]
            [else
             (define m (regexp-match term-rx s))
             (unless m (no (format "\u201C~a\u201D cannot be read. Write a tag, as in +work-later, or a property, as in PRIORITY=\"A\"." (string-trim s))))
             (define its (read (rest (rest m))))
             (cons (if (string=? (second m) "-") (lambda (e) (not (its e))) its) (loop (substring s (string-length (first m)))))])))
  (lambda (e) (andmap (lambda (p) (p e)) all)))
(define ((read-state no) parts)
  (define-values (pattern name _op _value word) (apply values parts))
  (define rx (and pattern (as-regexp pattern no)))
  (lambda (e) (let ([state (or (entry-state e) "")]) (if rx (regexp-match? rx state) (string=? state (or word name))))))

(define (read-condition parts today now no)
  (define-values (pattern name op value tag) (apply values parts))
  (cond
    [pattern (define rx (as-regexp pattern no)) (lambda (e) (ormap (lambda (t) (regexp-match? rx t)) (entry-tags e)))]
    [tag (lambda (e) (and (member tag (entry-tags e)) #t))]
    [else
     (define key (string-upcase (string-replace name "\\-" "-")))
     (define (its e) (value-of e key))
     (cond
       [(regexp-match #px"^\\{(.*)\\}$" value)
        => (lambda (m)
             (define rx (as-regexp (second m) no))
             (unless (member op '("=" "==" "<>" "!=" "/=")) (no (format "A pattern in braces goes with = or <>, not with ~a." op)))
             (if (member op '("=" "==")) (lambda (e) (regexp-match? rx (or (its e) ""))) (lambda (e) (not (regexp-match? rx (or (its e) ""))))))]
       [(regexp-match #px"^\"[<[](.*)[]>]\"$" value)
        => (lambda (m)
             (define wanted (or (moment-in (second m) today now) (no (format "\u201C~a\u201D is no day. Write one as in \"<2027-01-08>\", \"<today>\" or \"<+1w>\"." (second m)))))
             (define compare (comparing op = < >))
             (lambda (e) (let ([v (moment-in (or (its e) "") today now)]) (and v (compare v wanted)))))]
       [(string-prefix? value "\"")
        (define wanted (substring value 1 (sub1 (string-length value))))
        (define compare (comparing op string=? string<? string>?))
        (lambda (e) (compare (or (its e) "") wanted))]
       [else
        (define wanted (number-in value))
        (define compare (comparing op = < >))
        (lambda (e) (compare (number-in (or (its e) "")) wanted))])]))
(define (comparing op same? less? more?)
  (cond [(member op '("=" "==")) same?] [(member op '("<>" "!=" "/=")) (lambda (a b) (not (same? a b)))] [(string=? op "<") less?] [(string=? op ">") more?]
        [(string=? op "<=") (lambda (a b) (not (more? a b)))] [else (lambda (a b) (not (less? a b)))]))
(define (number-in s) (let ([m (regexp-match #px"^[ \t]*([-+]?(?:\\d+(?:\\.\\d*)?|\\.\\d+)(?:[eE][-+]?\\d{1,3})?)" s)]) (or (and m (string->number (string-append "#e" (string-trim (second m) "+" #:right? #f)))) 0)))

(define (value-of e key)
  (define (planned word) (cond [(assoc word (entry-planned e)) => cdr] [else #f]))
  (define (stamp active?) (for/first ([t (in-list (entry-stamps e))] #:when (eq? (car t) active?)) (cdr t)))
  (cond [(member key '("DEADLINE" "SCHEDULED" "CLOSED")) (planned key)]
        [(string=? key "TODO") (entry-state e)]
        [(string=? key "PRIORITY") (or (entry-priority e) "B")]
        [(string=? key "LEVEL") (number->string (entry-level e))]
        [(string=? key "ITEM") (entry-title e)]
        [(string=? key "CATEGORY") (entry-category e)]
        [(string=? key "TAGS") (tag-words (entry-own-tags e))]
        [(string=? key "ALLTAGS") (tag-words (entry-tags e))]
        [(string=? key "TIMESTAMP") (stamp #t)]
        [(string=? key "TIMESTAMP_IA") (stamp #f)]
        [else (cond [(assoc key (entry-properties e)) => cdr] [else #f])]))
(define (tag-words tags) (if (null? tags) #f (string-append ":" (string-join tags ":") ":")))

;; "2027-01-08 Fri 10:00", "today", "now", "tomorrow", "yesterday" or "+1w" -> minutes, or #f
(define (moment-in s today now)
  (define (at day time) (+ (* 1440 day) (if time (minutes time) 0)))
  (cond
    [(regexp-match #px"^[<[]?(\\d{4}-\\d\\d-\\d\\d)(?:[^]>0-9]*?[ ](\\d{1,2}:\\d\\d))?" s) => (lambda (m) (at (day-number (second m)) (third m)))]
    [(string=? s "now") (at today now)]
    [(string=? s "today") (at today #f)]
    [(string=? s "tomorrow") (at (add1 today) #f)]
    [(string=? s "yesterday") (at (sub1 today) #f)]
    [(regexp-match #px"^([-+]\\d{1,4})([hdwmy])$" s)
     => (lambda (m)
          (define n (string->number (string-trim (second m) "+" #:right? #f)))
          (case (third m)
            [("h") (+ (at today now) (* 60 n))] [("d") (at (+ today n) #f)] [("w") (at (+ today (* 7 n)) #f)]
            [else (let* ([parts (day-parts (day-of today))] [all (+ (* 12 (first parts)) (sub1 (second parts)) (* n (if (string=? (third m) "m") 1 12)))]) (at (days (quotient all 12) (add1 (remainder all 12)) (third parts)) #f))]))]
    [else #f]))

;; A pattern as Emacs writes one, where ( ) | { } stand for themselves unless a \ is before them.
(define (as-regexp pattern [no (lambda (why) (error why))])
  (define ours (regexp-replace* #px"\\\\([(){}|])|([(){}|])|\\\\(.)" pattern (lambda (_all special plain other) (cond [special special] [plain (string-append "\\" plain)] [else (string-append "\\" other)]))))
  (with-handlers ([exn:fail? (lambda (_) (no (format "The pattern {~a} cannot be read." pattern)))]) (pregexp (string-append "(?i:" ours ")"))))
