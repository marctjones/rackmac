#lang racket/base
;; Excel's number formats. What is expected is what Excel shows for the same format, from its documentation and not from a run of Excel.
(require rackunit "../number-format.rkt")

(define (shown code n #:date1904? [date1904? #f])
  (define-values (text _color) (format-number (parse-number-format code) n #:date1904? date1904?))
  text)
(define-syntax-rule (check-shown [code n text] ...) (begin (check-equal? (shown code n) text) ...))

(test-case "numbers"
  (check-shown ["0" 3.7 "4"] ["0.00" 3 "3.00"] ["#,##0" 1234567 "1,234,567"] ["#,##0.00" -1234.5 "-1,234.50"]
               ["0%" 0.25 "25%"] ["0.0%" 0.1234 "12.3%"] ["0.00E+00" 12345 "1.23E+04"] ["000" 7 "007"] ["#,##0," 1234567 "1,235"]))
(test-case "sections and colours"
  (check-shown ["0.00;(0.00)" -2 "(2.00)"] ["0;-0;\"none\"" 0 "none"] ["\"$\"#,##0" 1500 "$1,500"])
  (define-values (_text color) (format-number (parse-number-format "0;[Red]-0") -5))
  (check-equal? color "#ff0000"))
(test-case "a number that the only section is not for shows as without a format"
  (check-shown ["[<10]0\" low\"" 9 "9 low"] ["[<10]0\" low\"" 10 "10"] ["[<10]0\" low\"" 12.5 "12.5"] ["[>-10]0\" up\"" -11 "-11"]))
(test-case "dates and times"
  (check-shown ["yyyy-mm-dd" 45292 "2024-01-01"] ["d mmm yyyy" 45351 "29 Feb 2024"] ["h:mm" 0.5 "12:00"] ["h:mm AM/PM" 0.75 "6:00 PM"]
               ["mm:ss" 0.0007523148148148148 "01:05"] ["[h]:mm" 1.5 "36:00"])
  (check-equal? (shown "yyyy-mm-dd" 43830 #:date1904? #t) "2024-01-01")
  (check-true (date-format? (parse-number-format (built-in-format 14))))
  (check-false (date-format? general-format)))
(test-case "general, fractions and texts"
  (check-shown ["General" 1234.5 "1234.5"] ["General" 5 "5"] ["# ?/?" 1.5 "1 1/2"])
  (define-values (text _color) (format-text (parse-number-format "0;0;0;\"<\"@\">\"") "x"))
  (check-equal? text "<x>"))

(test-case "one decimal more or less"
  (define (more code [shown 0]) (code-with-decimals code 1 shown))
  (define (fewer code [shown 0]) (code-with-decimals code -1 shown))
  (check-equal? (map more '("0" "0.00" "#,##0" "0%" "\"$\"#,##0.00" "0.00;[Red](0.00)" "0.00E+00" "\"v1.0 \"0" "_(* #,##0.00_);_(* \\(#,##0.00\\)")) 
                '("0.0" "0.000" "#,##0.0" "0.0%" "\"$\"#,##0.000" "0.000;[Red](0.000)" "0.000E+00" "\"v1.0 \"0.0" "_(* #,##0.000_);_(* \\(#,##0.000\\)"))
  (check-equal? (map fewer '("0" "0.0" "0.00%" "#,##0.00" "0.0;\"none\"")) '("0" "0" "0.0%" "#,##0.0" "0;\"none\""))
  (check-equal? (list (more "General" 2) (fewer "General" 2) (fewer "General" 1) (fewer "General")) '("0.000" "0.0" "0" "0"))
  (for ([code '("yyyy-mm-dd" "# ?/?" "@" "h:mm")]) (check-equal? (more code) code)))
