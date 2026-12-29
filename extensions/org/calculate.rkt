#lang rackmac/part
;; What a formula of an Org table comes to. The formulas are those of Emacs's calculator, or the part of them that people use in tables; one that is Emacs Lisp is
;; not run. Written from the manual and from what Emacs answers (EMACS.md).
(require racket/list racket/math racket/string "dates.rkt" "numbers.rkt")
(provide text->day read-expression expression-value value->text cell-value (struct-out refused) (struct-out no-value) (struct-out modes) (struct-out ref) (struct-out span) read-row read-column)

;; Raised: a formula cannot be used at all. words: why, for the person. One that only has no value for one cell raises a no-value.
(struct refused (words))
(define (refuse . parts) (raise (refused (apply format parts))))
(define (none . parts) (raise (no-value (apply format parts))))

;; empty: what an empty cell is by itself, 'zero or 'nan. keep-empty?: whether empty cells count in a range. numbers?: words count as 0.
;; time: #f, "T", "U" or "t". digits: how many a number is reckoned with. show: as number->text takes it. pattern: such as "%.2f", or #f.
(struct modes (keep-empty? numbers? time digits show pattern))

;; ------------------------------------------------------------------------------------------------ reading a formula

;; An expression is a value, a ref, a range, (list 'remote table ref-or-range), (list 'quoted part ...), (list 'call name argument ...) or (list 'vector item ...).
;; row, column: as (list base offset), where base is 'here, 'top, 'bottom or (list 'rule n) with n a number, or 'before for the nearest rule above; column also a name. #f: the one of the cell.
(struct ref (row column) #:transparent)
(struct span (from to) #:transparent)

(define row-rx "(?:[-+]?\\d+|[-+]?I+(?:[-+]\\d+)?|<+|>+)")
(define column-rx "(?:[-+]?\\d+|<+|>+|[A-Za-z_][A-Za-z0-9_]*)")
(define ref-rx (pregexp (string-append "^(?:@(" row-rx ")(?:\\$(" column-rx "))?|\\$(" column-rx "))")))
(define second-rx (pregexp (string-append "^[.][.](?:@?(" row-rx "))?(?:\\$(" column-rx "))?")))
(define (signed s) (string->number (string-trim s "+" #:right? #f)))
(define (read-row s)
  (define rule (regexp-match #px"^([-+]?)(I+)([-+]\\d+)?$" s))
  (cond [(not s) #f]
        [rule (list (list 'rule (cond [(string=? (second rule) "") (string-length (third rule))] [(string=? (second rule) "-") (list 'before (string-length (third rule)))] [else (list 'after (string-length (third rule)))]))
                    (if (fourth rule) (signed (fourth rule)) 0))]
        [else (read-place s)]))
(define (read-column s) (cond [(not s) #f] [(regexp-match? #px"^[A-Za-z_]" s) s] [else (read-place s)]))
(define (read-place s)
  (define c (string-ref s 0))
  (cond [(char=? c #\<) (list 'top (string-length s))]
        [(char=? c #\>) (list 'bottom (- 1 (string-length s)))]
        [(memv c '(#\+ #\-)) (list 'here (signed s))]
        [(string->number s) => (lambda (n) (if (zero? n) (list 'here 0) (list 'top n)))]))

(define binary                         ; how close each binds what is beside it: left, right
  (hash "^" '(201 . 200) "*" '(195 . 196) "/" '(190 . 191) "%" '(190 . 191) "\\" '(190 . 191) "+" '(180 . 181) "-" '(180 . 181)
        "<" '(160 . 161) ">" '(160 . 161) "<=" '(160 . 161) ">=" '(160 . 161) "==" '(160 . 161) "=" '(160 . 161) "!=" '(160 . 161)
        "&&" '(110 . 111) "||" '(100 . 101) "?" '(91 . 90)))
(define operator-rx #px"^(?:<=|>=|==|!=|&&|\\|\\||[-+*/%\\\\^<>=?])")

(define (read-expression s)
  (define n (string-length s))
  (define (skip i) (if (and (< i n) (char-whitespace? (string-ref s i))) (skip (add1 i)) i))
  (define (at? i c) (and (< i n) (char=? (string-ref s i) c)))
  (define (bad) (refuse "\u201C~a\u201D is no formula that Rackmac can read." (string-trim s)))
  (define (match rx i) (regexp-match rx s i))
  (define (expect i c) (if (at? i c) (add1 i) (bad)))
  ;; -> the expression that begins at i and binds at least as close as `least`, and where it ends
  (define (expression i least)
    (define-values (left after) (operand (skip i)))
    (more left after least))
  (define (more left end least)
    (define i (skip end))
    (define op (cond [(match operator-rx i) => car] [else #f]))
    (cond
      [(and (at? i #\!) (not (equal? op "!="))) (more `(call "fact" ,left) (add1 i) least)]
      [(and (equal? op "%") (or (= (skip (add1 i)) n) (memv (string-ref s (skip (add1 i))) '(#\) #\, #\] #\* #\/)))) (more `(call "%%" ,left) (add1 i) least)]
      [op (define its (hash-ref binary op))
          (cond [(< (car its) least) (values left i)]
                [(string=? op "?")
                 (define-values (yes after) (expression (+ i 1) 0))
                 (define-values (no end) (expression (expect (skip after) #\:) (cdr its)))
                 (more `(call "if" ,left ,yes ,no) end least)]
                [else (define-values (right after) (expression (+ i (string-length op)) (cdr its)))
                      (more `(call ,op ,left ,right) after least)])]
      ;; two things side by side are multiplied
      [(and (< i n) (not (memv (string-ref s i) '(#\) #\, #\] #\:)))) (if (< 195 least) (values left i) (let-values ([(right after) (expression i 196)]) (more `(call "*" ,left ,right) after least)))]
      [else (values left i)]))
  (define (operand i)
    (define c (if (< i n) (string-ref s i) (bad)))
    (cond
      [(char=? c #\() (define-values (its after) (expression (add1 i) 0)) (values its (expect (skip after) #\)))]
      [(char=? c #\-) (define-values (its after) (expression (add1 i) 197)) (values `(call "neg" ,its) after)]
      [(char=? c #\+) (expression (add1 i) 197)]
      [(char=? c #\!) (define-values (its after) (expression (add1 i) 197)) (values `(call "lnot" ,its) after)]
      [(char=? c #\") (define m (match #px"^\"((?:[^\"\\\\]|\\\\.)*)\"" i))
                      (if m (values `(quoted ,@(quoted-parts (regexp-replace* #px"\\\\(.)" (second m) "\\1"))) (+ i (string-length (car m)))) (bad))]
      [(match #px"^[<[]\\d{4}-\\d\\d-\\d\\d[^]>]*[]>]" i) => (lambda (m) (values (or (text->day (car m)) (bad)) (+ i (string-length (car m)))))]
      [(char=? c #\[) (define-values (items after) (arguments (add1 i) #\])) (values `(vector ,@items) after)]
      [(memv c '(#\@ #\$)) (reference i)]
      [(match #px"^(?:\\d+[.]?\\d*|[.]\\d+)(?:[eE][-+]?\\d+)?" i) => (lambda (m) (when (regexp-match? #px"^[#:]\\d" s (+ i (string-length (car m)))) (bad)) (values (text->number (car m)) (+ i (string-length (car m)))))]
      [(match #px"^(\\p{L}(?:\\p{L}|\\p{N}|_)*)([ \t]*[(])?" i)
       => (lambda (m)
            (define after (+ i (string-length (car m))))
            (define name (second m))
            (cond [(and (third m) (string=? name "remote")) (remote after)]
                  [(and (third m) (string=? name "now")) (values '(now) (expect (skip after) #\)))]
                  [(third m) (unless (known-function? name) (refuse "Rackmac does not know the function \u201C~a\u201D." name))
                             (define-values (all end) (arguments after #\)))
                             (values `(call ,name ,@all) end)]
                  [else (values name after)]))]
      [else (bad)]))
  (define (arguments i close)
    (let loop ([i (skip i)] [all '()])
      (cond [(at? i close) (values (reverse all) (add1 i))]
            [else (define-values (its after) (expression i 0))
                  (define next (skip after))
                  (if (at? next #\,) (loop (skip (add1 next)) (cons its all)) (values (reverse (cons its all)) (expect next close)))])))
  (define (reference i)
    (define m (or (match ref-rx i) (bad)))
    (define end (+ i (string-length (car m))))
    (define from (ref (read-row* (second m)) (read-column (or (third m) (fourth m)))))
    (define more (match second-rx end))
    (cond [(and more (or (second more) (third more)))
           (values (span from (ref (if (second more) (read-row* (second more)) (ref-row from)) (read-column (third more)))) (+ end (string-length (car more))))]
          [else (values from end)]))
  (define (remote i)
    (define m (or (match #px"^[ \t]*([^,()]+?)[ \t]*,[ \t]*(?=[@$])" i) (bad)))
    (define-values (its after) (reference (+ i (string-length (car m)))))
    (values `(remote ,(string-trim (second m) "\"") ,its) (expect (skip after) #\))))
  (define-values (its end) (expression 0 0))
  (if (= (skip end) n) its (bad)))
(define (read-row* s) (and s (read-row s)))
(define (quoted-parts s)               ; words, and the refs among them
  (let loop ([i 0] [from 0] [parts '()])
    (define m (and (< i (string-length s)) (memv (string-ref s i) '(#\@ #\$)) (regexp-match ref-rx s i)))
    (cond [(= i (string-length s)) (reverse (cons (substring s from) parts))]
          [m (loop (+ i (string-length (car m))) (+ i (string-length (car m))) (list* (ref (read-row* (second m)) (read-column (or (third m) (fourth m)))) (substring s from i) parts))]
          [else (loop (add1 i) from parts)])))

;; ------------------------------------------------------------------------------------------------ values

;; A value is a number (numbers.rkt), a text, a day, a list of values, 'nan for what an empty cell is when that counts, or (void) for one that is left out of a range.
(struct day (n) #:transparent)         ; days from 1970-01-01, with a fraction for the time
(define (text->day s)
  (define m (regexp-match #px"^[<[](\\d{4}-\\d\\d-\\d\\d)(?:[ ]+[^]>\\d ]+)?(?:[ ]+(\\d{1,2}):(\\d\\d))?[]>]$" s))
  (define n (and m (day-number (second m))))
  (and m (string=? (day-of n) (second m)) (day (+ n (if (third m) (/ (+ (* 60 (string->number (third m))) (string->number (fourth m))) 1440) 0)))))
(define (day->text d)
  (define whole (floor (day-n d)))
  (define minute (min 1439 (inexact->exact (round (* 1440 (- (day-n d) whole))))))
  (string-append "[" (named (day-of whole)) (if (= (day-n d) whole) "" (format " ~a:~a" (two (quotient minute 60)) (two (remainder minute 60)))) "]"))

;; What a cell says, as a value. alone?: it is not in a range.
(define (cell-value s m alone?)
  (define text (string-trim s))
  (define time (and (modes-time m) (regexp-match #px"^(-?)(\\d+):([0-5]\\d)(?::([0-5]\\d))?$" text)))
  (cond
    [(string=? text "") (cond [(modes-numbers? m) (if (or alone? (modes-keep-empty? m)) 0 (void))] [(modes-keep-empty? m) 'nan] [alone? 0] [else (void)])]
    [time (define seconds (+ (* 3600 (string->number (third time))) (* 60 (string->number (fourth time))) (if (fifth time) (string->number (fifth time)) 0)))
          (if (string=? (second time) "-") (- seconds) seconds)]
    [(and (modes-numbers? m) (regexp-match #px"^([-+]?\\d+)[.]$" text)) => (lambda (its) (text->number (second its)))]
    [(text->number text)]
    [(modes-numbers? m) (or (text->number (string-trim (car (regexp-match #px"^[-+]?\\d*(?:[.]\\d+)?(?:[eE][-+]?\\d+)?" text)) "+" #:right? #f)) 0)]
    [(regexp-match #px"^([-+]?[0-9.]+)[ ]?%$" text) => (lambda (its) (let ([x (text->number (second its))]) (if x (make (/ (value-of x) 100) #t) text)))]
    [(text->day text)]
    [else text]))

(define (value->text v m)
  (define s
    (cond [(number v) (if (modes-time m) (time->text (value-of v) (modes-time m)) (number->text v (modes-show m) (modes-digits m)))]
          [(string? v) v]
          [(day? v) (day->text v)]
          [(list? v) (string-append "[" (string-join (map (lambda (x) (value->text x m)) v) ", ") "]")]
          [(void? v) ""]
          [else "nan"]))
  (if (modes-pattern m) (formatted (modes-pattern m) s) s))
(define (time->text q how)
  (define all (inexact->exact (truncate (abs q))))
  (define sign (if (negative? q) "-" ""))
  (cond [(string=? how "t") (formatted "%.2f" (number->text (make (/ q 3600) #t)))]
        [else (define words (format "~a:~a" (two (quotient all 3600)) (two (quotient (remainder all 3600) 60))))
              (string-append sign words (if (string=? how "T") (string-append ":" (two (remainder all 60))) ""))]))

;; ------------------------------------------------------------------------------------------------ calculating

;; look: is given a ref, a range or (list 'remote …), and gives its value, a range's as a list.
(define (expression-value e m look)
  (define (of e) (expression-value e m look))
  (cond
    [(string? e) (if (string=? e "pi") (make pi #t) e)]
    [(or (ref? e) (span? e)) (look e)]
    [(pair? e)
     (case (first e)
       [(remote now) (look e)]
       [(vector) (map of (rest e))]
       [(quoted) (string-append* (for/list ([p (in-list (rest e))]) (if (string? p) p (value->text (let ([v (look p)]) (if (and (equal? v 0) (not (modes-keep-empty? m))) (or (look (list 'words p)) v) v)) (plain-modes m)))))]
       [else (called (second e) (cddr e) of m)])]
    [else e]))
(define (plain-modes m) (modes (modes-keep-empty? m) (modes-numbers? m) #f (modes-digits m) #f #f))

(define (yes? v) (cond [(number v) (not (zero? (value-of v)))] [else (none "\u201C~a\u201D is neither true nor false" (said v))]))
(define (truth b) (if b 1 0))
(define (said v) (value->text v (modes #f #f #f 12 #f #f)))
(define (called name arguments of m)
  (define (count-is? . all) (unless (memv (length arguments) all) (refuse "\u201C~a\u201D is given ~a values here, which is not how many it takes." name (length arguments))))
  (case name
    ;; only what is asked for is looked at
    [("if") (count-is? 3) (define its (of (first arguments))) (if (eq? its 'nan) 'nan (of ((if (yes? its) second third) arguments)))]
    [("&&") (truth (and (yes? (of (first arguments))) (yes? (of (second arguments)))))]
    [("||") (truth (or (yes? (of (first arguments))) (yes? (of (second arguments)))))]
    [else
     (define values (map of arguments))
     (define its (hash-ref functions name))
     (when (first its) (unless (memv (length arguments) (first its)) (count-is?)))
     (cond [(and (second its) (memq 'nan (flatten values))) 'nan]
           [else ((third its) values (lambda (q fraction?) (make q fraction? (modes-digits m))))])]))
(define (known-function? name) (or (member name '("if")) (hash-has-key? functions name)))

(define (a-number v)
  (cond [(number v) v] [(day? v) (none "a date stands where a number should")] [(list? v) (none "several cells stand where one number should")] [else (none "\u201C~a\u201D is no number" (said v))]))
(define (whole v) (let ([x (a-number v)]) (if (integer? (value-of x)) (value-of x) (none "\u201C~a\u201D is no whole number" (said x)))))
(define (all-numbers values) (map a-number (filter (lambda (v) (not (void? v))) (flatten values))))
(define (fraction? . values) (ormap dec? values))
(define (plain x) (exact->inexact (value-of x)))

;; For each: how many values it takes, or #f for any number, whether an empty cell makes the answer empty, and what it does: it is given the values, and what makes a number.
;; A part has atan, but not asin and acos.
(define (arc-sine x) (if (<= -1 x 1) (atan x (sqrt (- 1 (* x x)))) +nan.0))
(define (arc-cosine x) (if (<= -1 x 1) (atan (sqrt (- 1 (* x x))) x) +nan.0))
(define functions
  (let ()
    (define (one f) (list '(1) #t (lambda (vs num) (f (a-number (first vs)) num))))
    (define (two-of f) (list '(2) #t (lambda (vs num) (f (first vs) (second vs) num))))
    (define (many f) (list #f #t (lambda (vs num) (f (all-numbers vs) num))))
    (define (known x) (if (and (real? x) (rational? x)) x (none "there is no such number")))
    (define (real f) (one (lambda (x num) (num (known (f (plain x))) #t))))       ; one that is worked out as a computer does
    (define (tidy f) (one (lambda (x num) (let* ([v (known (f (plain x)))] [n (num v #t)]) (if (and (exact-integer? x) (integer? (dec-q n)) (< (abs v) 1e12)) (dec-q n) n)))))
    (define (calculate f) (two-of (lambda (a b num) (let ([x (a-number a)] [y (a-number b)]) (num (f (value-of x) (value-of y)) (fraction? x y))))))
    (define (ratio x y num) (if (zero? (value-of y)) (none "nothing can be divided by 0") (num (/ (value-of x) (value-of y)) (fraction? x y))))
    (define (compared rx) (two-of (lambda (a b _num) (truth (if (and (day? a) (day? b)) (rx (day-n a) (day-n b)) (rx (value-of (a-number a)) (value-of (a-number b))))))))
    (define (same? a b) (cond [(and (number a) (number b)) (= (value-of a) (value-of b))] [else (equal? a b)]))
    (define (rounds f) (list '(1 2) #t (lambda (vs num)
                                         (define-values (x places) (values (a-number (first vs)) (if (pair? (rest vs)) (whole (second vs)) 0)))
                                         (define scale (expt 10 (if (<= -30 places 30) places (none "that many digits cannot be"))))
                                         (cond [(exact-integer? x) (if (negative? places) (/ (f (* x scale)) scale) x)]
                                               [else (define r (/ (f (* (value-of x) scale)) scale)) (num r (not (integer? r)))]))))
    (define (extreme f) (many (lambda (xs _num) (if (null? xs) (none "there is no number to choose from") (for/fold ([best (first xs)]) ([x (in-list (rest xs))]) (if (f (value-of x) (value-of best)) x best))))))
    (define (sum xs) (apply + (map value-of xs)))
    (define (dec-in? xs) (ormap dec? xs))
    (define (mean xs num) (if (null? xs) (none "there is no number to take the mean of") (num (/ (sum xs) (length xs)) (dec-in? xs))))
    (define ((spread root? all?) xs num)
      (define n (length xs))
      (when (< n (if all? 1 2)) (none "there are too few numbers"))
      (define middle (/ (sum xs) n))
      (define v (/ (for/sum ([x (in-list xs)]) (expt (- (value-of x) middle) 2)) (if all? n (sub1 n))))
      (define exact? (and (integer? v) (integer? middle) (not (dec-in? xs))))
      (if root? (root (if exact? v (num v #t)) num) (num v (not exact?))))
    (define (root x num)
      (define q (value-of x))
      (when (negative? q) (none "a number below 0 has no root here"))
      (define r (sqrt q))
      (if (exact? r) (num r (dec? x)) (num r #t)))
    (define (power a b num)
      (define-values (x y) (values (a-number a) (a-number b)))
      (define-values (p q) (values (value-of x) (value-of y)))
      (cond [(and (zero? p) (negative? q)) (none "nothing can be divided by 0")]
            [(and (integer? q) (<= (abs q) 4096)) (num (expt p (inexact->exact q)) (fraction? x y))]
            [(negative? p) (none "there is no such number")]
            [else (num (known (expt (exact->inexact p) (exact->inexact q))) #t)]))
    (define (degrees f) (lambda (x) (f (* x (/ pi 180)))))
    (define (in-degrees f) (lambda (x) (* (f x) (/ 180 pi))))
    (define (angled f)                   ; whole for the angles where it is
      (one (lambda (x num) (num (known (rounded-to (inexact->exact (known ((degrees f) (plain x)))) 13)) #t))))
    (define (part-of-day n) (lambda (vs _num) (let ([v (first vs)]) (if (day? v) (n (floor (day-n v))) (none "\u201C~a\u201D is no date" (said v))))))
    (define (factorial n) (if (<= 0 n 1000) (for/product ([i (in-range 1 (add1 n))]) i) (none "that number is too large")))
    (define (ordered xs) (sort xs < #:key value-of))
    (define comparisons (list "<" < ">" > "<=" <= ">=" >=))
    (hash
     "+" (two-of (lambda (a b num) (cond [(and (day? a) (day? b)) (none "two dates cannot be added")] [(day? a) (day (+ (day-n a) (value-of (a-number b))))] [(day? b) (day (+ (day-n b) (value-of (a-number a))))]
                                         [else (let ([x (a-number a)] [y (a-number b)]) (num (+ (value-of x) (value-of y)) (fraction? x y)))])))
     "-" (two-of (lambda (a b num) (cond [(and (day? a) (day? b)) (let ([n (- (day-n a) (day-n b))]) (num n (not (integer? n))))] [(day? a) (day (- (day-n a) (value-of (a-number b))))]
                                         [else (let ([x (a-number a)] [y (a-number b)]) (num (- (value-of x) (value-of y)) (fraction? x y)))])))
     "*" (calculate *)
     "/" (two-of (lambda (a b num) (ratio (a-number a) (a-number b) num)))
     "\\" (two-of (lambda (a b num) (num (floor (value-of (ratio (a-number a) (a-number b) num))) #f)))
     "idiv" (two-of (lambda (a b num) (num (floor (value-of (ratio (a-number a) (a-number b) num))) #f)))
     "%" (two-of (lambda (a b num) (let ([x (a-number a)] [y (a-number b)]) (if (zero? (value-of y)) x (num (- (value-of x) (* (value-of y) (floor (/ (value-of x) (value-of y))))) (fraction? x y))))))
     "mod" (two-of (lambda (a b num) (let ([x (a-number a)] [y (a-number b)]) (if (zero? (value-of y)) x (num (- (value-of x) (* (value-of y) (floor (/ (value-of x) (value-of y))))) (fraction? x y))))))
     "%%" (one (lambda (x num) (num (/ (value-of x) 100) (or (dec? x) (not (integer? (/ (value-of x) 100)))))))
     "^" (two-of power)
     "neg" (one (lambda (x num) (num (- (value-of x)) (dec? x))))
     "<" (compared <) ">" (compared >) "<=" (compared <=) ">=" (compared >=)
     ;; an empty cell can be asked for: "$1" == "nan"
     "==" (list '(2) #f (lambda (vs _num) (truth (same? (first vs) (second vs))))) "=" (list '(2) #f (lambda (vs _num) (truth (same? (first vs) (second vs)))))
     "!=" (list '(2) #f (lambda (vs _num) (truth (not (same? (first vs) (second vs))))))
     "lnot" (list '(1) #t (lambda (vs _num) (truth (not (yes? (first vs))))))
     "string" (list '(1) #f (lambda (vs _num) (if (string? (first vs)) (first vs) (said (first vs)))))
     "typeof" (list '(1) #f (lambda (vs _num) (let ([v (first vs)]) (cond [(exact-integer? v) 1] [(dec? v) 3] [(day? v) 6] [(eq? v 'nan) 12] [(list? v) 101] [else 100]))))
     "abs" (one (lambda (x num) (num (abs (value-of x)) (dec? x))))
     "sign" (one (lambda (x _num) (let ([q (value-of x)]) (cond [(zero? q) 0] [(negative? q) -1] [else 1]))))
     "sqrt" (one root) "round" (rounds (lambda (q) (rounded-to q 0))) "floor" (rounds floor) "ceil" (rounds ceiling) "trunc" (rounds truncate)
     "exp" (tidy exp) "ln" (one (lambda (x num) (cond [(<= (value-of x) 0) (none "there is no such number")] [(eqv? x 1) 0] [else (num (log (plain x)) #t)])))
     "log10" (tidy (lambda (x) (if (<= x 0) +nan.0 (/ (log x) (log 10)))))
     "log" (list '(1 2) #t (lambda (vs num)
                             (define-values (x base) (values (a-number (first vs)) (and (pair? (rest vs)) (a-number (second vs)))))
                             (when (or (<= (value-of x) 0) (and base (or (<= (value-of base) 0) (= (value-of base) 1)))) (none "there is no such number"))
                             (define n (num (/ (log (plain x)) (if base (log (plain base)) 1)) #t))
                             (if (and base (exact-integer? x) (exact-integer? base) (integer? (dec-q n))) (dec-q n) n)))
     "sin" (angled sin) "cos" (angled cos) "tan" (angled tan)
     "arcsin" (real (in-degrees arc-sine)) "arccos" (real (in-degrees arc-cosine)) "arctan" (tidy (in-degrees atan))
     "arctan2" (two-of (lambda (a b num) (if (and (zero? (value-of (a-number a))) (zero? (value-of (a-number b)))) (none "there is no such number") (num (* (atan (plain a) (plain b)) (/ 180 pi)) #t))))
     "hypot" (two-of (lambda (a b num) (let ([x (a-number a)] [y (a-number b)]) (root (num (+ (expt (value-of x) 2) (expt (value-of y) 2)) (fraction? x y)) num))))
     "fact" (one (lambda (x _num) (factorial (whole x))))
     "choose" (two-of (lambda (a b _num) (let ([n (whole a)] [k (whole b)]) (if (<= 0 k n) (/ (factorial n) (* (factorial k) (factorial (- n k)))) 0))))
     "gcd" (two-of (lambda (a b _num) (gcd (whole a) (whole b)))) "lcm" (two-of (lambda (a b _num) (lcm (whole a) (whole b))))
     "min" (extreme <) "max" (extreme >) "vmin" (extreme <) "vmax" (extreme >)
     "vsum" (many (lambda (xs num) (num (sum xs) (dec-in? xs)))) "vprod" (many (lambda (xs num) (num (apply * (map value-of xs)) (dec-in? xs))))
     "vmean" (many mean)
     "vmedian" (many (lambda (xs num)
                       (define n (length xs))
                       (when (zero? n) (none "there is no number to take the median of"))
                       (define all (ordered xs))
                       (if (odd? n) (list-ref all (quotient n 2)) (mean (list (list-ref all (sub1 (quotient n 2))) (list-ref all (quotient n 2))) num))))
     "vsdev" (many (spread #t #f)) "vpsdev" (many (spread #t #t)) "vvar" (many (spread #f #f)) "vpvar" (many (spread #f #t))
     "vcount" (list #f #f (lambda (vs _num) (length (filter (lambda (v) (not (void? v))) (flatten vs))))) "vlen" (list #f #f (lambda (vs _num) (length (filter (lambda (v) (not (void? v))) (flatten vs)))))
     "sort" (list '(1) #t (lambda (vs _num) (ordered (all-numbers vs)))) "rev" (list '(1) #t (lambda (vs _num) (reverse (flatten vs))))
     "date" (list '(1 3) #t (lambda (vs num)
                              (cond [(pair? (rest vs)) (let ([its (map whole vs)]) (define n (apply days its)) (if (and (<= 1 (second its) 12) (<= 1 (third its) 31)) (day n) (none "there is no such day")))]
                                    [(day? (first vs)) (num (+ (day-n (first vs)) 719163) #f)]
                                    [else (day (- (value-of (a-number (first vs))) 719163))])))
     "year" (list '(1) #t (part-of-day (lambda (n) (first (day-parts (day-of n)))))) "month" (list '(1) #t (part-of-day (lambda (n) (second (day-parts (day-of n))))))
     "day" (list '(1) #t (part-of-day (lambda (n) (third (day-parts (day-of n)))))) "weekday" (list '(1) #t (part-of-day (lambda (n) (modulo (+ n 4) 7)))))))
