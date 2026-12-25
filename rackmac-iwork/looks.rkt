#lang racket/base
;; What the three programs say in the same way of how something looks: styles, which take after others, colours, and how a number or a date is written.
(require racket/contract/base racket/list racket/string "main.rkt")
(provide (contract-out
          ;; The messages in a field of a style and of those that it takes after, itself first. number: of the style's object.
          [style-parts (-> iwork? (or/c #f exact-nonnegative-integer?) exact-positive-integer? (listof message?))]
          [style-name (-> iwork? (or/c #f exact-nonnegative-integer?) string?)]         ; its own, or that of the nearest one that has a name; "" for none
          [said (-> (listof message?) (-> message? any/c) any/c)]                       ; by the first that says something, #f for none
          [yes? (-> (listof message?) exact-positive-integer? any/c)]                   ; whether the first that says something in that field says yes
          [color-of (-> message? (or/c #f string?))]                                    ; of a TSP.Color
          [letters-of (-> (listof message?) (listof (cons/c symbol? any/c)))]           ; font, size, color, bold and so on, by their character properties
          [number-code (-> message? any/c (or/c #f real?) string?)]                     ; Excel's, for a format, a custom one or #f, and the number that it is for
          [date-code (-> string? string?)]))

;; A style is a message whose field 1 is what all kinds of style have; a paragraph's holds that one deeper than others do not.
(define (style-parts k number field)
  (let loop ([n number] [left 50])
    (define m (object k n))
    (if (and n (positive? left) (object-type k n))
        (let ([more (loop (reference-in (message-in m 1) 3) (sub1 left))]) (if (has? m field) (cons (message-in m field) more) more))
        '())))
(define (style-name k number)
  (let loop ([n number] [left 50])
    (define its (message-in (object k n) 1))
    (cond [(or (not n) (zero? left)) ""]
          [(string-in its 1) => values]
          [else (loop (reference-in its 3) (sub1 left))])))
(define (said parts ask) (for/or ([p (in-list parts)]) (ask p)))
(define (yes? parts field) (for/first ([p (in-list parts)] #:when (has? p field)) (true-in? p field)))

(define (color-of c)
  (define (part field) (max 0.0 (min 1.0 (float-in c field 0.0))))
  (define (hex . xs) (apply string-append "#" (for/list ([x (in-list xs)]) (define n (inexact->exact (round (* 255 x)))) (string-append (if (< n 16) "0" "") (number->string n 16)))))
  (and (> (float-in c 6 1.0) 0.05)
       (case (number-in c 1)
         [(1) (hex (part 3) (part 4) (part 5))]
         [(2) (let ([light (- 1.0 (part 10))]) (hex (* light (- 1.0 (part 7))) (* light (- 1.0 (part 8))) (* light (- 1.0 (part 9)))))]
         [(3) (hex (part 11) (part 11) (part 11))]
         [else #f])))

(define (letters-of parts)
  (define (one-of field usual) (let ([n (said parts (lambda (p) (number-in p field)))]) (and n (not (= n usual)) n)))
  (define font (said parts (lambda (p) (string-in p 5))))
  (filter cdr
          (list (cons 'bold (and (or (yes? parts 1) (and font (regexp-match? #rx"-.*(Bold|Heavy|Black)" font))) #t))
                (cons 'italic (and (or (yes? parts 2) (and font (regexp-match? #rx"-.*(Italic|Oblique|It$)" font))) #t))
                (cons 'size (said parts (lambda (p) (let ([n (float-in p 3)]) (and n (> n 0) n)))))
                (cons 'font (and font (family font)))
                (cons 'color (for/first ([p (in-list parts)] #:when (or (has? p 7) (true-in? p 6))) (and (has? p 7) (color-of (message-in p 7)))))
                (cons 'highlight (for/first ([p (in-list parts)] #:when (or (has? p 26) (true-in? p 25))) (and (has? p 26) (color-of (message-in p 26)))))
                (cons 'underline (and (one-of 11 0) #t))
                (cons 'strike (and (one-of 12 0) #t))
                (cons 'script (case (one-of 10 0) [(1) 'super] [(2) 'sub] [else #f]))
                (cons 'caps (case (one-of 13 0) [(1) 'all] [(2) 'small] [else #f])))))
;; The family of a font, of which the file has the name of one member: HelveticaNeue-Bold.
(define (family font)
  (define name (car (string-split (string-append font "-") "-" #:trim? #f)))
  (string-trim (regexp-replaces name '([#px"(PSMT|MT|PS)$" ""] [#px"([a-z])([A-Z])" "\\1 \\2"]))))

;; ---- numbers ----------------------------------------------------------------------------------------

(define signs (hash "USD" "$" "EUR" "€" "GBP" "£" "JPY" "¥" "CNY" "¥" "INR" "₹" "KRW" "₩" "ILS" "₪" "VND" "₫" "THB" "฿" "NGN" "₦" "PHP" "₱" "UAH" "₴" "TRY" "₺" "RUB" "₽"
                    "CAD" "CA$" "AUD" "A$" "NZD" "NZ$" "MXN" "MX$" "BRL" "R$" "HKD" "HK$" "TWD" "NT$"))
(define (sign-of code) (hash-ref signs code (lambda () (string-append code " "))))
(define (quoted s) (string-append "\"" (string-replace s "\"" "") "\""))
(define by-itself 253)          ; as many decimals as the number has

(define (number-code f custom n)
  (define kind (number-in f 1 0))
  (define (decimals usual times)
    (define said (number-in f 2 usual))
    (cond [(< said 31) said]
          [(= kind 257) 2]
          [(not n) 0]
          [else (let ([x (abs (* times (inexact->exact n)))]) (or (for/first ([d 10] #:when (< (abs (- (* x (expt 10 d)) (round (* x (expt 10 d))))) 1/1000000)) d) 10))]))
  (define (after d) (if (zero? d) "" (string-append "." (make-string d #\0))))
  (define (whole d) (string-append (if (true-in? f 5) "#,##0" "0") (after d)))
  (define (signed code)      ; how a number below zero shows
    (case (number-in f 4 0) [(1) (string-append code ";[Red]" code)] [(2) (string-append code ";(" code ")")] [(3) (string-append code ";[Red](" code ")")] [else code]))
  (case kind
    [(256) (if (and (>= (number-in f 2 by-itself) 31) (not (true-in? f 5)) (memv (number-in f 4 0) '(0))) "General" (signed (whole (decimals by-itself 1))))]
    [(257) (define code (string-in f 3 ""))
           (signed (string-append (quoted (sign-of code)) (whole (decimals 2 1))))]
    [(258) (signed (string-append (whole (decimals by-itself 100)) "%"))]
    [(259) (string-append "0" (after (decimals by-itself 1)) "E+00")]
    [(260) "@"]
    [(261) (date-code (string-in f 14 "M/d/yyyy"))]
    [(262) (define said (signed-in f 11 0))
           (define digits (- (if (>= said #x80000000) (- said #x100000000) said)))
           (string-append "# " (if (<= 1 digits 3) (string-append (make-string digits #\?) "/" (make-string digits #\?)) (if (<= 2 (- digits) 999) (format "??/~a" (- digits)) "???/???")))]
    [(268) (duration-code f)]
    [(270 272 274)
     (define its (and custom (message-in custom 3)))
     (define pattern (and its (string-in its 18)))
     (cond [(not pattern) (if (= kind 272) (date-code "M/d/yyyy") "General")]
           [(= kind 272) (date-code pattern)]
           [else (number-pattern (string-replace pattern "\u00A4" (sign-of (string-in its 3 "USD"))))])]
    [else "General"]))
;; A pattern of the Unicode standard for numbers, whose words stand between single quotes.
(define (number-pattern s)
  (string-append*
   (for/list ([p (in-list (regexp-match* #px"'[^']*'|[#0?,.%E+;-]+|[^'#0?,.%E+;-]+|." s))])
     (cond [(regexp-match? #rx"^'" p) (quoted (string-replace p "'" ""))] [(regexp-match? #px"^[#0?,.%E+;-]+$" p) p] [else (quoted p)]))))
(define (duration-code f)
  (define smallest (number-in f 16 16))
  (define words? (> (number-in f 7 0) 0))
  (cond [words? (string-append "[h]\"h\"" (if (>= smallest 8) " m\"m\"" "") (if (>= smallest 16) " s\"s\"" ""))]
        [else (string-append "[h]" (if (>= smallest 8) ":mm" "") (if (>= smallest 16) ":ss" "") (if (>= smallest 32) ".000" ""))]))

;; From the patterns of the Unicode standard, where M is a month and m a minute.
(define (date-code s)
  (string-append*
   (for/list ([p (in-list (regexp-match* #px"'[^']*'|([A-Za-z])\\1*|[^A-Za-z']+|." s))])
     (define n (string-length p))
     (define (times most ch) (make-string (min n most) ch))
     (case (string-ref p 0)
       [(#\y #\Y #\u) (if (= n 2) "yy" "yyyy")]
       [(#\M #\L) (times 5 #\m)]
       [(#\d) (times 2 #\d)]
       [(#\E #\e #\c) (if (>= n 4) "dddd" "ddd")]
       [(#\h #\H #\k #\K) (times 2 #\h)]
       [(#\m) (times 2 #\m)]
       [(#\s) (times 2 #\s)]
       [(#\S) (times 3 #\0)]
       [(#\a #\b #\B) "AM/PM"]
       [(#\') (case n [(1) ""] [(2) "\"'\""] [else (quoted (substring p 1 (sub1 n)))])]
       [else (cond [(regexp-match? #px"^[A-Za-z]" p) ""] [(regexp-match? #px"^[ /.,:-]+$" p) p] [else (quoted p)])]))))
