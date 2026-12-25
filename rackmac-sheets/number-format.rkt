#lang racket/base
;; Excel's number formats (ECMA-376, 18.8.31): a number, a date or a text as a cell shows it. Pure.
;;
;; A format has up to four sections, for positive, negative, zero and text, or with conditions of their own. Names of months and days are
;; English, and the separators those of the United States, as the format's own characters are.
(require racket/contract/base racket/list racket/match racket/math racket/string)
(provide
 (contract-out
  [number-format? (-> any/c boolean?)]
  [parse-number-format (-> string? number-format?)]            ; one that makes no sense shows numbers as General does
  [number-format-code (-> number-format? string?)]             ; as it is written
  [built-in-number (-> string? (or/c #f exact-nonnegative-integer?))]      ; the id below 164 of a code that means the same everywhere, or #f
  [built-in-format (-> exact-nonnegative-integer? string?)]    ; the code of an id below 164
  [general-format number-format?]
  [date-and-time-format number-format?]
  [code-with-decimals (-> string? (or/c 1 -1) exact-nonnegative-integer? string?)]      ; one decimal more or less, for General than so many; the same for dates, fractions and texts
  [date-format? (-> number-format? boolean?)]
  [day-first? (-> number-format? boolean?)]                    ; whether it shows the day before the month
  [percent-format? (-> number-format? boolean?)]
  [text-format? (-> number-format? boolean?)]                  ; one that shows what is typed as it is, @
  ;; The text, and the colour that the section asks for, as "#rrggbb", or #f.
  [format-number (->* (number-format? real?) (#:date1904? boolean?) (values string? (or/c #f string?)))]
  [format-text (-> number-format? string? (values string? (or/c #f string?)))]
  [day->date (-> exact-nonnegative-integer? boolean? (values exact-integer? exact-integer? exact-integer?))]      ; year, month and day of a date's number; since 1904?
  [date->day (-> exact-integer? exact-integer? exact-integer? boolean? exact-integer?)]                         ; a month or a day too many goes on into the next
  [general-text (-> real? exact-positive-integer? string?)]))  ; with so many significant digits

;; for: 'date 'fraction 'number 'general 'text. test: a procedure of a number, or #f.
(struct section (for test color tokens) #:transparent)
(struct number-format (code sections text))      ; text: the section for a text, or #f

;; ---- reading a format -------------------------------------------------------------------------------

;; A token: a string to show; (digit #\0), #\# or #\?; 'point 'comma 'percent 'slash 'general 'text; (exponent signed?); (date letter count);
;; (elapsed letter count); (half full?), for AM and PM.
(struct digit (kind) #:transparent)
(struct exponent (signed?) #:transparent)
(struct date (letter count) #:transparent)
(struct elapsed (letter count) #:transparent)
(struct half (full?) #:transparent)

(define (split-sections code)
  (define n (string-length code))
  (let next ([i 0] [from 0] [found '()])
    (cond
      [(>= i n) (reverse (cons (substring code (min from n) n) found))]
      [else
       (case (string-ref code i)
         [(#\;) (next (add1 i) (add1 i) (cons (substring code from i) found))]
         [(#\\ #\_ #\*) (next (+ i 2) from found)]
         [(#\") (next (add1 (end-of code (add1 i) #\")) from found)]
         [(#\[) (next (add1 (end-of code (add1 i) #\])) from found)]
         [else (next (add1 i) from found)])])))
(define (end-of s i c) (let to ([i i]) (if (or (>= i (string-length s)) (char=? (string-ref s i) c)) i (to (add1 i)))))

(define colors
  (hash "black" "#000000" "blue" "#0000ff" "cyan" "#00ffff" "green" "#00a000" "magenta" "#ff00ff" "red" "#ff0000" "white" "#ffffff" "yellow" "#ffff00"))

(define (parse-section code)
  (define n (string-length code))
  (define (at i) (and (< i n) (string-ref code i)))
  (define (run-end i c) (let to ([i i]) (if (and (< i n) (char-ci=? (string-ref code i) c)) (to (add1 i)) i)))
  (let next ([i 0] [tokens '()] [color #f] [test #f])
    (define (on i . more) (next i (append more tokens) color test))
    (define c (at i))
    (cond
      [(not c) (make-section (reverse tokens) color test)]
      [(regexp-match #px"^(?i:general)" code i) (on (+ i 7) 'general)]
      [(regexp-match #px"^(?i:am/pm)" code i) (on (+ i 5) (half #t))]
      [(regexp-match #px"^(?i:a/p)" code i) (on (+ i 3) (half #f))]
      [(regexp-match #px"^[eE]([-+])" code i) => (lambda (m) (on (+ i 2) (exponent (string=? (cadr m) "+"))))]
      [else
       (case c
         [(#\0 #\# #\?) (on (add1 i) (digit c))]
         [(#\.) (on (add1 i) 'point)]
         [(#\,) (on (add1 i) 'comma)]
         [(#\%) (on (add1 i) 'percent)]
         [(#\/) (on (add1 i) 'slash)]
         [(#\@) (on (add1 i) 'text)]
         [(#\") (define end (end-of code (add1 i) #\"))
                (on (add1 end) (substring code (add1 i) (min end n)))]
         [(#\\) (on (+ i 2) (if (at (add1 i)) (string (at (add1 i))) ""))]
         [(#\_) (on (+ i 2) " ")]                       ; as wide as the next character
         [(#\*) (on (+ i 2))]                           ; fills the cell with the next character
         [(#\y #\Y #\m #\M #\d #\D #\h #\H #\s #\S)
          (define end (run-end i c))
          (on end (date (char-downcase c) (- end i)))]
         [(#\[)
          (define end (end-of code (add1 i) #\]))
          (define inside (substring code (add1 i) (min end n)))
          (define after (min n (add1 end)))
          (match inside
            [(pregexp #px"^(?i:h+|m+|s+)$") (on after (elapsed (char-downcase (string-ref inside 0)) (string-length inside)))]
            [(pregexp #px"^\\$([^-]*)" (list _ symbol)) (on after symbol)]
            [(pregexp #px"^(<=|>=|<>|<|>|=)\\s*(-?[0-9.]+)$" (list _ relation (app string->number (? real? limit))))
             (next after tokens color (condition relation limit))]
            [_ (next after tokens (hash-ref colors (string-downcase inside) color) test)])]
         [else (on (add1 i) (string c))])])))
(define ((condition relation limit) v)
  (case relation [("<") (< v limit)] [("<=") (<= v limit)] [(">") (> v limit)] [(">=") (>= v limit)] [("=") (= v limit)] [else (not (= v limit))]))

(define (make-section tokens color test)
  (define (any? p) (ormap p tokens))
  (section (cond [(any? (lambda (t) (or (date? t) (elapsed? t) (half? t)))) 'date]
                 [(memq 'text tokens) 'text]
                 [(memq 'general tokens) 'general]
                 [(and (memq 'slash tokens) (any? digit?)) 'fraction]
                 [else 'number])
           test color tokens))

(define (parse-number-format code) (if (string-ci=? code "General") general-format (parsed-format code)))
(define (parsed-format code)
  (define sections (map parse-section (take-up-to 4 (split-sections code))))
  (define its-text (or (and (= (length sections) 4) (fourth sections)) (and (eq? (section-for (last sections)) 'text) (last sections))))
  (define for-numbers (if its-text (remq its-text sections) sections))
  (number-format (string->immutable-string code) (if (null? for-numbers) (list (parse-section "General")) for-numbers) its-text))
(define (take-up-to n l) (if (> (length l) n) (take l n) l))
;; Of each section the first digits count, outside of what is quoted, in brackets or after a \\ or _ or *.
(define most-decimals 15)
(define (code-with-decimals code by shown)
  (define skipped "\"[^\"]*\"|\\[[^]]*\\]|\\\\.|_.|[*].")
  (define piece (pregexp (string-append "^(?:" skipped ")")))
  (define digits #px"^[#?,]*0[0#?,]*(?:[.][0#?]*)?|^#[#?,]*(?:[.][0#?]*)?")
  (define (changed run)
    (define m (regexp-match #px"^([^.]*)(?:[.](.*))?$" run))
    (define now (or (caddr m) ""))
    (define its (cond [(= by 1) (if (< (string-length now) most-decimals) (string-append now "0") now)] [(string=? now "") ""] [else (substring now 0 (sub1 (string-length now)))]))
    (string-append (cadr m) (if (string=? its "") "" ".") its))
  (define (section s)
    (let next ([i 0])
      (cond [(>= i (string-length s)) s]
            [(regexp-match piece s i) => (lambda (m) (next (+ i (string-length (car m)))))]
            [(regexp-match digits s i) => (lambda (m) (string-append (substring s 0 i) (changed (car m)) (substring s (+ i (string-length (car m))))))]
            [else (next (add1 i))])))
  (define plain (regexp-replace* (pregexp skipped) code ""))
  (cond
    [(string-ci=? code "General") (let ([n (max 0 (min most-decimals (+ shown by)))]) (if (zero? n) "0" (string-append "0." (make-string n #\0))))]
    [(or (date-format? (parse-number-format code)) (regexp-match? #rx"[/@]" plain)) code]
    [else (string-join (map section (regexp-match* (pregexp (string-append "(?:" skipped "|[^;])+")) code)) ";")]))
(define (date-format? f) (eq? (section-for (first (number-format-sections f))) 'date))

(define (day-first? f)
  (define letters (for/list ([t (in-list (section-tokens (first (number-format-sections f))))] #:when (date? t)) (char-downcase (date-letter t))))
  (define-values (d m) (values (index-of letters #\d) (index-of letters #\m)))
  (and d m (< d m)))
(define (percent-format? f) (let ([s (first (number-format-sections f))]) (and (eq? (section-for s) 'number) (memq 'percent (section-tokens s)) #t)))
(define (text-format? f) (and (number-format-text f) (equal? (number-format-sections f) (list (parse-section "General")))))

(define general-format (parsed-format "General"))
(define date-and-time-format (parse-number-format "yyyy-mm-dd hh:mm:ss"))

;; Those that a file names only by number. What is not listed is Asian or not defined.
(define built-ins
  (hasheqv 0 "General" 1 "0" 2 "0.00" 3 "#,##0" 4 "#,##0.00" 5 "$#,##0;-$#,##0" 6 "$#,##0;[Red]-$#,##0" 7 "$#,##0.00;-$#,##0.00"
           8 "$#,##0.00;[Red]-$#,##0.00" 9 "0%" 10 "0.00%" 11 "0.00E+00" 12 "# ?/?" 13 "# ??/??" 14 "m/d/yyyy" 15 "d-mmm-yy" 16 "d-mmm" 17 "mmm-yy"
           18 "h:mm AM/PM" 19 "h:mm:ss AM/PM" 20 "h:mm" 21 "h:mm:ss" 22 "m/d/yyyy h:mm" 37 "#,##0 ;(#,##0)" 38 "#,##0 ;[Red](#,##0)"
           39 "#,##0.00;(#,##0.00)" 40 "#,##0.00;[Red](#,##0.00)" 41 "_(* #,##0_);_(* (#,##0);_(* \"-\"_);_(@_)"
           42 "_($* #,##0_);_($* (#,##0);_($* \"-\"_);_(@_)" 43 "_(* #,##0.00_);_(* (#,##0.00);_(* \"-\"??_);_(@_)"
           44 "_($* #,##0.00_);_($* (#,##0.00);_($* \"-\"??_);_(@_)" 45 "mm:ss" 46 "[h]:mm:ss" 47 "mm:ss.0" 48 "##0.0E+0" 49 "@"))
(define (built-in-format id) (hash-ref built-ins id "General"))
;; Those with a currency follow the computer's own, so a file that means dollars says so with a code.
(define numbers-of-codes (for/hash ([(id code) (in-hash built-ins)] #:unless (regexp-match? #rx"[$]" code)) (values code id)))
(define (built-in-number code) (hash-ref numbers-of-codes code #f))

;; ---- showing ----------------------------------------------------------------------------------------

(define (format-text f s)
  (define its (number-format-text f))
  (if its
      (values (string-append* (for/list ([t (in-list (section-tokens its))]) (cond [(eq? t 'text) s] [(string? t) t] [else ""]))) (section-color its))
      (values s #f)))

(define (format-number f v #:date1904? [date1904? #f])
  (cond
    [(and (eq? f general-format)) (values (general v) #f)]
    [(or (nan? (real->double-flonum v)) (infinite? (real->double-flonum v))) (values "#NUM!" #f)]
    [else
     (define-values (s negative?) (section-of f v))         ; negative?: the section says itself that the number is
     (define x (exactly (if negative? (abs v) v)))
     (define text
       (case (section-for s)
         [(general) (string-append* (for/list ([t (in-list (section-tokens s))]) (cond [(eq? t 'general) (general x)] [(string? t) t] [else ""])))]
         [(date) (date-text (section-tokens s) x date1904?)]
         [(fraction) (signed x (lambda (x) (fraction-text (section-tokens s) x)))]
         [else (if (ormap digit? (section-tokens s))
                   (signed x (lambda (x) (number-text (section-tokens s) x)))
                   (string-append* (map literal (section-tokens s))))]))
     (values text (section-color s))]))
(define (signed x show) (if (negative? x) (string-append "-" (show (- x))) (show x)))
;; The number that its shortest digits say, so that 1.005 is rounded up as a person expects.
(define (exactly v) (if (exact? v) v (string->number (number->string v) 10 'read 'decimal-as-exact)))

(define general-section (parse-section "General"))
(define (section-of f v)
  (define all (number-format-sections f))
  (define n (length all))
  (cond
    [(ormap section-test all)
     (define s (or (for/first ([s (in-list all)] #:when (or (not (section-test s)) ((section-test s) v))) s)
                   ;; a number that the only section is not for is shown as if there were no format
                   (if (= n 1) general-section (last all))))
     (values s (and (negative? v) (> n 1) (not (eq? s (first all)))))]
    [(and (negative? v) (> n 1)) (values (second all) #t)]
    [(and (zero? v) (> n 2)) (values (third all) #f)]
    [else (values (first all) #f)]))

(define (literal t)
  (cond [(string? t) t]
        [else (case t [(percent) "%"] [(slash) "/"] [(point) "."] [(comma) ","] [else ""])]))

;; ---- General ----------------------------------------------------------------------------------------

;; As a cell shows it: at most eleven characters or so.
(define (general v)
  (cond [(and (integer? v) (< (abs v) 100000000000)) (number->string (inexact->exact v))]
        [else (define e (magnitude (abs (exactly v))))
              (cond [(<= -4 e -1) (general-text v (+ 10 e))]
                    [(<= 0 e 10) (general-text v 10)]
                    [else (general-text v 6)])]))
(define (general-text v digits)
  (define x (exactly v))
  (define e (if (zero? x) 0 (magnitude (abs x))))
  (signed x (lambda (x)
              (cond [(zero? x) "0"]
                    [(<= -5 e (max 10 (add1 digits))) (without-zeros (fixed x (max 0 (- digits e 1))))]
                    [else
                     (define shown (without-zeros (fixed (/ x (expt 10 e)) (sub1 digits))))
                     (define up? (string=? shown "10"))       ; 9.9999999 rounded
                     (string-append (if up? "1" shown) (exponent-text (if up? (add1 e) e) #t 2))]))))
(define (exponent-text e signed? digits)
  (string-append "E" (cond [(negative? e) "-"] [signed? "+"] [else ""]) (padded (abs e) digits)))
;; The power of ten that x, above 0 and exact, begins at.
(define (magnitude x)
  (define guess (let ([size (- (integer-length (numerator x)) (integer-length (denominator x)))]) (exact-floor (* size 0.30102999566398120))))
  (let settle ([e guess])
    (cond [(< x (expt 10 e)) (settle (sub1 e))]
          [(>= x (expt 10 (add1 e))) (settle (add1 e))]
          [else e])))
;; x, exact and not negative, with so many decimals; a half goes up.
(define (fixed x places)
  (define scaled (floor (+ (* x (expt 10 places)) 1/2)))
  (define-values (whole rest) (quotient/remainder scaled (expt 10 places)))
  (if (zero? places) (number->string whole) (string-append (number->string whole) "." (padded rest places))))
(define (padded n width)
  (define s (number->string n))
  (if (< (string-length s) width) (string-append (make-string (- width (string-length s)) #\0) s) s))
(define (without-zeros s) (if (string-contains? s ".") (string-trim (string-trim s "0" #:left? #f #:repeat? #t) "." #:left? #f) s))

;; ---- numbers ----------------------------------------------------------------------------------------

;; x: exact, not negative.
(define (number-text tokens x)
  (define-values (mantissa power) (splitf-at tokens (lambda (t) (not (exponent? t)))))
  (define-values (before from-point) (splitf-at mantissa (lambda (t) (not (eq? t 'point)))))
  (define after (if (pair? from-point) (cdr from-point) '()))
  (define places (count digit? after))
  (define-values (whole-part thousands grouped?) (read-commas before))
  (define-values (decimal-part more-thousands _grouped?) (read-commas after))
  (define scaled (/ (* x (expt 100 (count (lambda (t) (eq? t 'percent)) tokens))) (expt 1000 (+ thousands more-thousands))))
  (define wide (max 1 (count digit? whole-part)))
  ;; with an exponent, the places before the point say in which steps it goes
  (define e
    (cond [(or (null? power) (zero? scaled)) 0]
          [else (define e (* wide (floor (/ (magnitude scaled) wide))))
                (if (>= (rounded (/ scaled (expt 10 e)) places) (expt 10 wide)) (+ e wide) e)]))
  (define value (rounded (/ scaled (expt 10 e)) places))
  (define whole (floor value))
  (string-append
   (whole-text whole-part (if (zero? whole) "" (number->string whole)) grouped?)
   (if (pair? from-point) (string-append "." (decimals-text decimal-part (if (zero? places) "" (padded (* (- value whole) (expt 10 places)) places)))) "")
   (if (pair? power)
       (string-append (exponent-text e (exponent-signed? (car power)) (max 1 (count digit? (cdr power)))) (string-append* (map literal (filter-not digit? (cdr power)))))
       "")))
(define (rounded x places) (/ (floor (+ (* x (expt 10 places)) 1/2)) (expt 10 places)))

;; Without its commas: one between two digits asks for groups of three, and one after the last digit divides by a thousand.
(define (read-commas tokens)
  (define last-digit (for/last ([t (in-list tokens)] [i (in-naturals)] #:when (digit? t)) i))
  (define first-digit (for/first ([t (in-list tokens)] [i (in-naturals)] #:when (digit? t)) i))
  (define (what i) (cond [(not last-digit) 'literal] [(< first-digit i last-digit) 'group] [(> i last-digit) 'scale] [else 'literal]))
  (define commas (for/list ([t (in-list tokens)] [i (in-naturals)] #:when (eq? t 'comma)) (what i)))
  (values (for/list ([t (in-list tokens)] [i (in-naturals)] #:unless (and (eq? t 'comma) (not (eq? (what i) 'literal)))) t)
          (count (lambda (w) (eq? w 'scale)) commas)
          (and (memq 'group commas) #t)))

;; The digits go in their places from the right, and the first place takes all that are left.
(define (whole-text tokens digits grouped?)
  (define places (count digit? tokens))
  (define (with-comma text shown) (if (and grouped? (positive? shown) (zero? (remainder shown 3))) (string-append text ",") text))
  (cond
    [(zero? places) (string-append (string-append* (map literal tokens)) digits)]
    [else
     (define-values (out _left _shown _place)
       (for/fold ([out '()] [left (string-length digits)] [shown 0] [place 1]) ([t (in-list (reverse tokens))])
         (cond
           [(not (digit? t)) (values (cons (literal t) out) left shown place)]
           [(and (= place places) (positive? left))
            (define-values (all _n)
              (for/fold ([all out] [n shown]) ([i (in-range (sub1 left) -1 -1)]) (values (cons (with-comma (string (string-ref digits i)) n) all) (add1 n))))
            (values all 0 shown (add1 place))]
           [(positive? left) (values (cons (with-comma (string (string-ref digits (sub1 left))) shown) out) (sub1 left) (add1 shown) (add1 place))]
           [else
            (define filler (case (digit-kind t) [(#\0) (with-comma "0" shown)] [(#\?) "\u2007"] [else ""]))
            (values (cons filler out) 0 (add1 shown) (add1 place))])))
     (string-append* out)]))

;; Zeros at the end show only where the format has a 0 there or further on.
(define (decimals-text tokens digits)
  (define kept (let from-end ([n (string-length digits)]) (if (and (positive? n) (char=? (string-ref digits (sub1 n)) #\0)) (from-end (sub1 n)) n)))
  (define needed (max kept (for/fold ([n 0] [i 0] #:result n) ([t (in-list tokens)] #:when (digit? t)) (values (if (eqv? (digit-kind t) #\0) (add1 i) n) (add1 i)))))
  (define-values (out _i)
    (for/fold ([out '()] [i 0]) ([t (in-list tokens)])
      (cond [(not (digit? t)) (values (cons (literal t) out) i)]
            [(< i needed) (values (cons (string (string-ref digits i)) out) (add1 i))]
            [else (values (if (eqv? (digit-kind t) #\?) (cons "\u2007" out) out) (add1 i))])))
  (string-append* (reverse out)))

;; ---- fractions --------------------------------------------------------------------------------------

(define (fraction-text tokens x)
  (define-values (before from-slash) (splitf-at tokens (lambda (t) (not (eq? t 'slash)))))
  (define after (cdr from-slash))
  (define top (count digit? (takef-right before digit?)))
  (define whole? (> (count digit? before) top))
  (define lead (string-append* (map literal (takef before (lambda (t) (not (digit? t)))))))
  (define said (string->number (string-append* (filter string? (takef after (lambda (t) (or (digit? t) (and (string? t) (regexp-match? #px"^[0-9]$" t)))))))))
  (define tail (string-append* (map literal (dropf after (lambda (t) (or (digit? t) (and (string? t) (regexp-match? #px"^[0-9]$" t))))))))
  (define whole (if whole? (floor x) 0))
  (define rest (- x whole))
  (define near
    (cond [(and said (positive? said)) (cons (rounded (* rest said) 0) said)]
          [else (define r (nearest rest (sub1 (expt 10 (max 1 (min 3 (count digit? after))))))) (cons (numerator r) (denominator r))]))
  (define one? (and whole? (= (car near) (cdr near))))
  (define shown-whole (if one? (add1 whole) whole))
  (string-append lead
                 (cond [(and whole? (or one? (zero? (car near)))) (number->string shown-whole)]
                       [(and whole? (positive? whole)) (format "~a ~a/~a" whole (car near) (cdr near))]
                       [else (format "~a/~a" (car near) (cdr near))])
                 tail))
(define (nearest x most)
  (for/fold ([best 0]) ([d (in-inclusive-range 1 most)])
    #:break (= best x)
    (define candidate (/ (rounded (* x d) 0) d))
    (if (< (abs (- candidate x)) (abs (- best x))) candidate best)))

;; ---- dates and times --------------------------------------------------------------------------------

(define months '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
(define days '#("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))
(define last-day 2958466)      ; the first after the year 9999

(define (date-text tokens x date1904?)
  (define settled (say-minutes tokens))
  (define places (second-places settled))
  (define units (expt 10 places))
  (define total (floor (+ (* x 86400 units) 1/2)))
  (define-values (day in-day) (quotient/remainder (max 0 total) (* 86400 units)))
  (cond
    [(or (negative? x) (>= day last-day)) "########"]
    [else
     (define seconds (quotient in-day units))
     (define-values (hour minute second) (values (quotient seconds 3600) (remainder (quotient seconds 60) 60) (remainder seconds 60)))
     (define-values (year month day-of-month) (civil day date1904?))
     (define weekday (remainder (+ day (if date1904? 5 6)) 7))
     (define twelve? (ormap half? settled))
     (define all-seconds (quotient total units))
     (define (at-least n width) (padded n (min width 9)))
     (let next ([tokens settled] [out '()])
       (match tokens
         ['() (string-append* (reverse out))]
         [(list* 'point (? digit?) _)       ; parts of a second
          (define-values (its rest) (splitf-at (cdr tokens) digit?))
          (next rest (cons (string-append "." (substring (padded (remainder in-day units) places) 0 (min places (length its)))) out))]
         [(cons t rest)
          (next rest
                (cons (match t
                        [(date #\y n) (if (<= n 2) (padded (remainder year 100) 2) (padded year 4))]
                        [(date #\m n) (define name (vector-ref months (sub1 month)))
                                      (case n [(1 2) (padded month n)] [(3) (substring name 0 3)] [(5) (substring name 0 1)] [else name])]
                        [(date #\d n) (define name (vector-ref days weekday))
                                      (case n [(1 2) (padded day-of-month n)] [(3) (substring name 0 3)] [else name])]
                        [(date #\h n) (at-least (if twelve? (add1 (modulo (sub1 hour) 12)) hour) (min n 2))]
                        [(date #\i n) (at-least minute (min n 2))]
                        [(date #\s n) (at-least second (min n 2))]
                        [(elapsed #\h n) (at-least (quotient all-seconds 3600) n)]
                        [(elapsed #\m n) (at-least (quotient all-seconds 60) n)]
                        [(elapsed #\s n) (at-least all-seconds n)]
                        [(half full?) (if full? (if (< hour 12) "AM" "PM") (if (< hour 12) "A" "P"))]
                        [(digit kind) (string kind)]
                        [_ (literal t)])
                      out))]))]))

;; An m next to hours or seconds means minutes: they get the letter i here.
(define (say-minutes tokens)
  (define (its-letter t) (cond [(date? t) (date-letter t)] [(elapsed? t) (elapsed-letter t)] [else #f]))
  (let next ([tokens tokens] [before #f])
    (match tokens
      ['() '()]
      [(cons (date #\m n) rest)
       #:when (and (<= n 2) (or (eqv? before #\h) (eqv? (ormap its-letter rest) #\s)))
       (cons (date #\i n) (next rest #\i))]
      [(cons t rest) (cons t (next rest (or (its-letter t) before)))])))
(define (second-places tokens)
  (let next ([tokens tokens] [seconds? #f])
    (match tokens
      ['() 0]
      [(list* 'point (? digit?) _) #:when seconds? (min 3 (length (takef (cdr tokens) digit?)))]
      [(cons t rest) (next rest (or seconds? (and (date? t) (eqv? (date-letter t) #\s)) (and (elapsed? t) (eqv? (elapsed-letter t) #\s))))])))

;; Year, month and day of a day's number. Excel's calendar of 1900 has a 29 February that never was, as Lotus had, and a day 0.
(define (civil day date1904?)
  (cond [date1904? (from-epoch (- day 24107))]
        [(= day 60) (values 1900 2 29)]
        [(zero? day) (values 1900 1 0)]
        [else (from-epoch (- day (if (< day 60) 25568 25569)))]))
;; Back from it. A month after the twelfth is one of the next year, and so on.
(define (date->day year month day date1904?)
  (define-values (y m) (let ([all (+ (* 12 year) (sub1 month))]) (values (floor (/ all 12)) (add1 (modulo all 12)))))
  (define epoch (+ (to-epoch y m) (sub1 day)))
  (cond [date1904? (+ epoch 24107)] [(>= (+ epoch 25569) 61) (+ epoch 25569)] [else (+ epoch 25568)]))
(define (day->date day date1904?) (civil day date1904?))
(define (to-epoch year month)      ; of the month's first day
  (define y (if (<= month 2) (sub1 year) year))
  (define era (floor (/ y 400)))
  (define of-era (- y (* era 400)))
  (define of-year (quotient (+ (* 153 (if (> month 2) (- month 3) (+ month 9))) 2) 5))
  (+ (* era 146097) (* of-era 365) (quotient of-era 4) (- (quotient of-era 100)) of-year -719468))
;; From days since 1970-01-01, in eras of 400 years that begin in March.
(define (from-epoch days)
  (define z (+ days 719468))
  (define era (floor (/ z 146097)))
  (define of-era (- z (* era 146097)))
  (define year-of-era (quotient (- of-era (quotient of-era 1460) (- (quotient of-era 36524)) (quotient of-era 146096)) 365))
  (define of-year (- of-era (- (+ (* 365 year-of-era) (quotient year-of-era 4)) (quotient year-of-era 100))))
  (define shifted (quotient (+ (* 5 of-year) 2) 153))
  (define month (if (< shifted 10) (+ shifted 3) (- shifted 9)))
  (values (+ year-of-era (* era 400) (if (<= month 2) 1 0)) month (add1 (- of-year (quotient (+ (* 153 shifted) 2) 5)))))
