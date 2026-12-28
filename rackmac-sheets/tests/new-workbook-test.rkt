#lang racket/base
;; New .xlsx files from sheets, and the columns of a CSV file with their kinds.
(require rackunit racket/list racket/string "../main.rkt" (only-in "../formula.rkt" spread) "same-sheets.rkt")
(define looks (vector plain-look (struct-copy look plain-look [format (parse-number-format "$#,##0.00")] [bold? #t] [fill "#ffee00"]) (struct-copy look plain-look [format (parse-number-format "yyyy-mm-dd")] [wrap? #t] [size 2])))
(define (sheet-of name . rows)      ; each cell a value, or (list value style formula)
  (make-sheet name (for/vector ([r rows] [i (in-naturals)]) (line i (for/vector ([v r] [c (in-naturals)] #:when v) (if (pair? v) (cell c (first v) (second v) (third v)) (cell c v 0 #f)))))
              (length rows) (apply max 0 (map length rows)) looks))
(define (texts s) (for/list ([r (sheet-rows s)]) (for/list ([c (sheet-columns s)]) (cell-text s r c))))
(define (values-of s) (for/list ([r (sheet-rows s)]) (for/list ([c (sheet-columns s)]) (let ([x (cell-at s r c)]) (and x (cell-value x))))))
(define (made . sheets) (let-values ([(file words) (new-workbook sheets)]) (values (read-sheets (open-workbook file)) words)))

(test-case "values, looks and formulas are written, and what Excel would not know is there as its value"
  (define a (sheet-of "Goods" (list "Tea & <cup>" 3.5 'TRUE '|#DIV/0!| 46380) (list " two  spaces" (list 1234.5 1 #f) (list 46380 2 #f) (list 7 0 "SUM(B1,E1)") (list "x" 0 "\"a\"&\"b\""))))
  (check-equal? (check-same-in-xlsx (list a)) "")
  (define-values (all words)
    (made (sheet-of "One" (list (list 1 0 "RATE_NOW*2") (list 2 0 "Two!A1") (list 3 0 "Hidden!A1") (list 4 0 "ORG.LIBREOFFICE.THING(1)") (list 5 0 "COM.MICROSOFT.CONCAT(1,2)") (list '|#Err!| 0 #f) (list '? 0 "[1]X!A1")))
          (sheet-of "Two" (list 8))))
  (check-equal? (texts (first all)) '(("1" "2" "3" "4" "5" "#VALUE!" "#N/A")))
  (check-equal? (map (lambda (c) (cell-content (first all) 0 c)) '(0 1 2 3 4)) '("1" "=Two!A1" "3" "4" "=_xlfn.CONCAT(1,2)"))
  (check-equal? words "4 formulas are there as their values, since they use names or other things that cannot be taken along.")
  ;; it can be changed as any other
  (define-values (file _words) (new-workbook (list a)))
  (check-equal? (cell-text (first (read-sheets (workbook-changed (open-workbook file) "Goods" '(cells ((0 1 "10")))))) 1 3) "46390"))

(test-case "a formula that fills several cells is written once"
  (define its (spread "A1:A2*2" "B1:B2"))
  (define-values (all words) (made (sheet-of "S" (list 1 (list 2 0 its)) (list 3 (list 6 0 its)))))
  (check-equal? (list (cell-content (first all) 0 1) (cell-text (first all) 1 1) words) '("=A1:A2*2" "6" "")))

(test-case "hidden rows and columns stay where they are, with the formulas about them"
  (define a (with-hidden (sheet-of "S" (list "a" "b" "c") (list 1 2 3) (list 4 5 (list 5 0 "A2+A3"))) '(1) '(1)))
  (define-values (all _words) (made a))
  (check-equal? (texts (first all)) '(("a" "c") ("4" "5")))
  (check-equal? (list (sheet-hidden-rows (first all)) (sheet-hidden-columns (first all)) (cell-content (first all) 1 1)) '(#(1) #(1) "=A2+A3")))

(test-case "sheets get names that Excel takes, and formulas follow"
  (define long "Costs \u2013 a table with a name that goes on")
  (define-values (all words) (made (sheet-of long (list 1)) (sheet-of "a/b" (list (list 1 0 (string-append "'" long "'!A1")))) (sheet-of "A B" (list 2)) (sheet-of "" (list 3))))
  (check-equal? (map sheet-name all) (list (substring long 0 31) "a b" "A B 2" "Sheet4"))
  (check-equal? (cell-content (second all) 0 0) (string-append "='" (substring long 0 31) "'!A1"))
  (check-equal? words ""))

(test-case "what no .xlsx file holds"
  (check-exn #rx"at most" (lambda () (new-workbook (list (make-sheet "S" (vector) 1048577 1 looks)))))
  (define-values (all words) (made (sheet-of "S" (list (make-string 40000 #\a) +inf.0 "a\u0001b"))))
  (check-equal? (string-length (cell-text (first all) 0 0)) 32767)
  (check-equal? (cdr (first (texts (first all)))) '("#NUM!" "a\u0001b"))
  (check-regexp-match #rx"^1 long text is cut off" words))

;; ---- CSV --------------------------------------------------------------------------------------------

(define (typed text [kinds (hasheqv)])
  (define-values (s words) (with-typed-columns (with-kinds (csv->sheet text #:name "T") kinds)))
  (define-values (all _words) (made s))
  (values (first all) words))
(define (column text [kinds (hasheqv)]) (let-values ([(s _words) (typed text kinds)]) (list (map car (values-of s)) (map car (texts s)))))
(define (rows . all) (string-join (map (lambda (t) (string-append "\"" t "\"")) all) "\n"))

(test-case "a column of codes stays as it is written"
  (for ([its '(("Id" "007" "12" "13") ("Id" "1" "2" "3E5") ("Phone" "+4712345" "4712345") ("Card" "1234567890123456" "5") ("Phone" "47 1234 5678" "5"))])
    (check-equal? (column (apply rows its)) (list its its)))
  (define-values (s _words) (typed (rows "Id" "007" "12")))
  (check-equal? (number-format-code (look-format (look-at s 2 0 (cell-at s 2 0)))) "@")
  (check-equal? (column (rows "007" "1" "2")) '(("007" "1" "2") ("007" "1" "2")) "without a heading too"))

(test-case "numbers are numbers, and look as they did"
  (check-equal? (column (rows "Price" "3.50" "12.00" "-1.25")) '(("Price" 3.5 12 -1.25) ("Price" "3.50" "12.00" "-1.25")))
  (check-equal? (column (rows "Price" "3.5" "12" "n/a" "4")) '(("Price" 3.5 12 "n/a" 4) ("Price" "3.5" "12" "n/a" "4")))
  (check-equal? (column (rows "Part" "12.3%" "5%")) '(("Part" 0.123 0.05) ("Part" "12.3%" "5.0%")))
  (check-equal? (column (rows "Pay" "$1,200.50" "$3.00")) '(("Pay" 1200.5 3) ("Pay" "$1,200.50" "$3.00")))
  (check-equal? (column (rows "2024" "2025" "2026")) '((2024 2025 2026) ("2024" "2025" "2026")))
  (check-equal? (column (rows "Model" "A4" "B5" "12")) '(("Model" "A4" "B5" "12") ("Model" "A4" "B5" "12"))))

(test-case "a comma is before the decimals when some number of the table says so"
  (check-equal? (first (column (rows "Preis" "1.234,50" "2,5" "1.234" "7,125"))) '("Preis" 1234.5 2.5 1234 7.125))
  (check-equal? (first (column (rows "Price" "1,234" "2.5"))) '("Price" 1234 2.5)))

(test-case "dates are dates in the order that they are written in"
  (check-equal? (column (rows "Day" "2026-12-24" "2026-01-02")) '(("Day" 46380 46024) ("Day" "2026-12-24" "2026-01-02")))
  (check-equal? (column (rows "Day" "24.12.2026" "02.01.2026")) '(("Day" 46380 46024) ("Day" "24.12.2026" "02.01.2026")))
  (check-equal? (column (rows "Day" "12/24/2026 6:00 PM" "1/2/2026 12:00 AM")) '(("Day" 46380.75 46024) ("Day" "12/24/2026 18:00" "1/2/2026 00:00")))
  (define zones (list "Day" "2026-12-24T10:00:00Z" "2026-12-25T10:00:00Z"))
  (check-equal? (first (column (apply rows zones))) zones "a time zone would be lost")
  (check-equal? (first (column (rows "Day" "2026-02-30" "2026-02-01"))) '("Day" "2026-02-30" "2026-02-01"))
  (define-values (_s words) (typed (rows "Day" "3/4/2026" "5/6/2026")))
  (check-regexp-match #rx"^The dates in column A are read with the month first[.]" words)
  (define-values (_t clear) (typed (rows "Day" "3/4/2026" "5/16/2026")))
  (check-equal? clear ""))

(test-case "the kinds that a person gave come first"
  (check-equal? (first (column (rows "Id" "007" "12") (hasheqv 0 'number))) '("Id" 7 12))
  (check-equal? (first (column (rows "Id" "1" "12") (hasheqv 0 'text))) '("Id" "1" "12"))
  (define-values (s words) (typed (rows "Day" "3/4/2026" "none") (hasheqv 0 'dmy)))
  (check-equal? (list (map car (values-of s)) words) (list (list "Day" (date->day 2026 4 3 #f) "none") "")))

(test-case "a formula in a CSV file stays words"
  (check-equal? (column (rows "=1+1" "@SUM(A1)")) '(("=1+1" "@SUM(A1)") ("=1+1" "@SUM(A1)"))))

(test-case "a number may begin with its decimal point"
  (check-equal? (car (column (rows "Rate" ".5" "1.25"))) '("Rate" 0.5 1.25))
  (check-equal? (car (column (rows "Rate" ".500" "1,5"))) '("Rate" 0.5 1.5)))
