#lang racket/base
;; How a number, a date or a time shows (part 3, 16.29), as the code that rackmac-sheets/number-format.rkt reads: Excel's.
(require racket/contract/base racket/list racket/string "../rackmac-docx/xml.rkt" "styles.rkt")
(provide (contract-out [data-style-code (-> styles? string? string?)]))      ; of a style's name; "General" for one that is not there

(define names '(number:number-style number:currency-style number:percentage-style number:date-style number:time-style number:boolean-style number:text-style))
(define (style-of st name) (for/or ([n (in-list names)]) (style-named st n name)))

(define (data-style-code st name)
  (define e (style-of st name))
  (cond
    [(not e) "General"]
    [else
     ;; A style says for which values another holds. What is left of the numbers is its own, but for a text style, whose own is for texts.
     (define others
       (for*/list ([m (in-list (x-elements e))] #:when (eq? (x-name m) 'style:map)
                   [test (in-value (regexp-match #px"^\\s*value\\(\\)\\s*(<=|>=|!=|<|>|=)\\s*(-?[0-9]{1,15}(?:[.][0-9]{1,15})?)\\s*$" (x-attr m 'style:condition "")))]
                   [other (in-value (style-of st (x-attr m 'style:apply-style-name "")))]
                   #:when (and test other))
         (list (cadr test) (string->number (caddr test)) (own-code other))))
     (define own (own-code e))
     (define tests (for/list ([o (in-list others)]) (cons (car o) (cadr o))))
     (cond
       [(null? others) own]
       ;; the order that Excel's sections have without a condition: positive, negative, zero and text
       [(member tests '(((">=" . 0)) ((">" . 0) ("<" . 0)) ((">" . 0) ("<" . 0) ("=" . 0)))) (string-join (append (map third others) (list own)) ";")]
       [else (string-join (append (for/list ([o (in-list (if (> (length others) 2) (take others 2) others))])
                                    (format "[~a~a]~a" (if (string=? (first o) "!=") "<>" (first o)) (second o) (third o)))
                                  (list own))
                          ";")])]))

(define color-names (hash "#000000" "Black" "#0000ff" "Blue" "#00ffff" "Cyan" "#00ff00" "Green" "#ff00ff" "Magenta" "#ff0000" "Red" "#ffffff" "White" "#ffff00" "Yellow"))
(define most-digits 30)
(define (digits s usual) (count-of s usual most-digits))
(define (own-code e)
  (define kind (x-name e))
  (define (long? k) (equal? (x-attr k 'number:style) "long"))
  (define pieces
    (for/list ([k (in-list (x-elements e))])
      (case (x-name k)
        [(style:text-properties) (let ([c (hash-ref color-names (or (color-of (x-attr k 'fo:color)) "") #f)]) (if c (string-append "[" c "]") ""))]
        [(number:text) (quoted (x-text k) (eq? kind 'number:percentage-style))]
        [(number:currency-symbol) (let ([s (x-text k)]) (quoted (if (string=? s "") "$" s) #f))]
        [(number:text-content) "@"]
        [(number:number) (number-code k)]
        [(number:scientific-number)
         (string-append (whole-code (digits (x-attr k 'number:min-integer-digits) 1) #f) (decimals-code k)
                        "E+" (make-string (max 1 (digits (x-attr k 'number:min-exponent-digits) 2)) #\0))]
        [(number:fraction)
         (define below (x-attr k 'number:denominator-value))
         (string-append (if (x-attr k 'number:min-integer-digits) "# " "") (make-string (max 1 (digits (x-attr k 'number:min-numerator-digits) 1)) #\?) "/"
                        (if (and below (regexp-match? #px"^[1-9][0-9]{0,8}$" below)) below (make-string (max 1 (digits (x-attr k 'number:min-denominator-digits) 1)) #\?)))]
        [(number:day) (if (long? k) "dd" "d")]
        [(number:month) (if (equal? (x-attr k 'number:textual) "true") (if (long? k) "mmmm" "mmm") (if (long? k) "mm" "m"))]
        [(number:year) (if (long? k) "yyyy" "yy")]
        [(number:day-of-week) (if (long? k) "dddd" "ddd")]
        [(number:hours) (define h (if (long? k) "hh" "h")) (if (equal? (x-attr e 'number:truncate-on-overflow) "false") (string-append "[" h "]") h)]
        [(number:minutes) (if (long? k) "mm" "m")]
        [(number:seconds) (string-append (if (long? k) "ss" "s") (let ([n (min 3 (digits (x-attr k 'number:decimal-places) 0))]) (if (zero? n) "" (string-append "." (make-string n #\0)))))]
        [(number:am-pm) "AM/PM"]
        [else ""])))
  (define code (string-append* pieces))
  (if (string=? code "") "General" code))

(define (number-code k)
  (define whole (digits (x-attr k 'number:min-integer-digits) 1))
  (define grouped? (equal? (x-attr k 'number:grouping) "true"))
  (define factor (x-attr k 'number:display-factor))
  (define thousands (if (and factor (regexp-match? #px"^1(000){1,5}$" factor)) (make-string (quotient (sub1 (string-length factor)) 3) #\,) ""))
  (cond
    [(or (x-attr k 'number:decimal-places) grouped? (> whole 1) (not (string=? thousands ""))) (string-append (whole-code whole grouped?) (decimals-code k) thousands)]
    [else "General"]))
(define (whole-code whole grouped?)
  (cond [grouped? (string-append "#,##" (if (zero? whole) "#" (make-string whole #\0)))]
        [(zero? whole) "#"]
        [else (make-string whole #\0)]))
(define (decimals-code k)
  (define all (digits (x-attr k 'number:decimal-places) 0))
  (define least (min all (digits (x-attr k 'number:min-decimal-places) all)))
  (if (zero? all) "" (string-append "." (make-string least #\0) (make-string (- all least) #\#))))

(define (quoted s percent?)
  (cond [(string=? s "") ""]
        [(regexp-match? #px"^[-: /.,()]$" s) (if (member s '("." "," "/")) (string-append "\\" s) s)]
        [(and percent? (string-contains? s "%")) (string-join (for/list ([part (in-list (string-split s "%" #:trim? #f))]) (quoted part #f)) "%")]
        [else (string-append "\"" (string-replace s "\"" "") "\"")]))
