#lang racket/base
;; Formulas in pieces, moved, and worked out. What each should give is what Excel's own documentation says of the function, or is worked out by hand.
(require rackunit racket/list "../calculate.rkt" "../formula.rkt" "../parse-formula.rkt" "../references.rkt" "../sheet.rkt")

;; A sheet of rows of values; a string that begins with = is a formula, whose value of before is 'old.
(define (sheet-of name rows)
  (define lines
    (for/vector ([row (in-list rows)] [r (in-naturals)])
      (line r (for/vector ([v (in-list row)] [c (in-naturals)] #:when v)
                (if (and (string? v) (regexp-match? #rx"^=" v)) (cell c 'old 0 (substring v 1)) (cell c v 0 #f))))))
  (sheet name lines (length rows) (apply max 1 (map length rows)) (vector plain-look) (hasheqv) (hasheqv) 72 24 (hasheqv) (hasheqv) 1048576 16384 0 0 (vector) (vector) no-merges #f '() '() (hasheqv) '() '() #f))
(define data
  (sheet-of "Data"
            '(("Name" "City" "Price" "Count")
              ("Tea" "Oslo" 3.5 10)
              ("Cup" "Rome" 12 2)
              ("Bun" "Oslo" 2 7)
              ("Jam" #f 4.25 #f))))
(define (all-of sheets changed #:names [names (hash)] #:tables [tables '()] #:hidden [hidden (make-vector (length sheets) (vector))] #:filtered [filtered '()])
  (recalculated #:sheets (list->vector sheets) #:changed changed #:names names #:tables tables #:hidden hidden #:filtered (lambda (_) filtered) #:date1904? #f #:today 46380.5))
;; A formula in A1 of a sheet of its own.
(define (gives formula #:names [names (hash)] #:tables [tables '()] #:row [row 0])
  (define its (append (make-list row '(#f)) (list (list (string-append "=" formula)))))
  (cadddr (car (all-of (list (sheet-of "Sums" its) data) (list (list 0 row 0)) #:names names #:tables tables))))
(define-syntax-rule (check-gives (formula value) ...)
  (begin (let ([got (gives formula)] [wanted value]) (if (and (real? got) (real? wanted)) (check-= got wanted 1e-9 formula) (check-equal? got wanted formula))) ...))

(test-case "a formula in pieces is the formula again"
  (for ([f (in-list '("SUM(A1:B2)*2" "'My sheet'!$A$1&\" A1 \"" "Table1[[#This Row],[a'[b]]]+1" "IF(A1>=1,\"a\"\"b\",Sheet2!C:C)" "LOG10(5)+TAX2020x" "[1]Other!A1 + 3:4" "{1,2;3,4}" "é+A1.5"))])
    (check-equal? (pieces->formula (formula-pieces f)) f)))
(test-case "copied and moved"
  (check-equal? (formula-shifted "A1+$A1+A$1+$A$1+LOG10(B2)" 1 1) "B2+$A2+B$1+$A$1+LOG10(C3)")
  (check-equal? (formula-shifted "A1+B2" -1 0) "#REF!+B1")
  (define (inserted at n) (lambda (first last) (cons (if (>= first at) (+ first n) first) (if (>= last at) (+ last n) last))))
  (check-equal? (formula-after "SUM(A1:A9)+Data!A5+\"A5\"" "Data" #f 'row (inserted 3 2)) "SUM(A1:A9)+Data!A7+\"A5\"")
  (check-equal? (formula-after "SUM(A1:A9)+data!B$5+C:C" "Data" #t 'row (inserted 3 2)) "SUM(A1:A11)+data!B$7+C:C")
  (check-equal? (formula-after "A1+B1" "Data" #t 'column (lambda (first _last) (and (> first 0) (cons 0 0)))) "#REF!+A1"))

(test-case "arithmetic, in the order that a spreadsheet has"
  (check-gives ("1+2*3" 7) ("-2^2" 4) ("2^3^2" 64) ("10%*50" 5) ("1/0" '|#DIV/0!|) ("\"3\"+1" 4) ("\"a\"+1" '|#VALUE!|) ("\"a\"&1.5&TRUE" "a1.5TRUE")
               ("0.1+0.2=0.3" 'TRUE) ("\"a\"=\"A\"" 'TRUE) ("\"a\">5" 'TRUE) ("Z9=0" 'TRUE) ("Z9=\"\"" 'TRUE) ("Z9" 0) ("#N/A" '|#N/A|)))
(test-case "sums, averages and counts"
  (check-gives ("SUM(Data!C2:C5)" 21.75) ("SUM(Data!C:C)" 21.75) ("AVERAGE(Data!D2:D5)" 19/3) ("COUNT(Data!A1:D5)" 7) ("COUNTA(Data!B1:B5)" 4) ("COUNTBLANK(Data!B1:B6)" 2)
               ("MIN(Data!C2:C5)" 2) ("MAX(Data!C2:C5,20)" 20) ("MEDIAN(Data!C2:C5)" 3.875) ("AVERAGE(Data!A1:A5)" '|#DIV/0!|) ("SUM(\"3\",TRUE)" 4)
               ("STDEV(2,4,4,4,5,5,7,9)" 2.138089935299395) ("LARGE(Data!C2:C5,2)" 4.25) ("SMALL(Data!C2:C5,1)" 2) ("RANK(Data!C3,Data!C2:C5)" 1)
               ("SUMPRODUCT(Data!C2:C4,Data!D2:D4)" 73) ("SUMPRODUCT((Data!B2:B5=\"Oslo\")*Data!C2:C5)" 5.5) ("SUBTOTAL(9,Data!C2:C5)" 21.75)))
(test-case "conditions"
  (check-gives ("SUMIF(Data!B2:B5,\"oslo\",Data!C2:C5)" 5.5) ("SUMIF(Data!C2:C5,\">3\")" 19.75) ("COUNTIF(Data!A2:A5,\"?u*\")" 2) ("COUNTIF(Data!B2:B5,\"<>Oslo\")" 2) ("COUNTIF(Data!B2:B5,\"\")" 1)
               ("SUMIFS(Data!D2:D5,Data!B2:B5,\"Oslo\",Data!C2:C5,\">=3\")" 10) ("AVERAGEIF(Data!B2:B5,\"Oslo\",Data!D2:D5)" 8.5) ("COUNTIFS(Data!B2:B5,\"Oslo\",Data!D2:D5,\"<8\")" 1)
               ("IF(Data!C2>3,\"yes\",1/0)" "yes") ("IF(FALSE,1)" 'FALSE) ("IFS(FALSE,1,TRUE,2)" 2) ("AND(TRUE,1)" 'TRUE) ("OR(FALSE,0)" 'FALSE) ("NOT(0)" 'TRUE) ("IFERROR(1/0,\"none\")" "none")
               ("IFNA(1/0,2)" '|#DIV/0!|) ("SWITCH(2,1,\"a\",2,\"b\",\"c\")" "b") ("CHOOSE(2,\"a\",\"b\")" "b") ("ISERROR(1/0)" 'TRUE) ("ISBLANK(Data!B5)" 'TRUE)))
(test-case "looking up"
  (check-gives ("VLOOKUP(\"cup\",Data!A2:D5,3,FALSE)" 12) ("VLOOKUP(\"none\",Data!A2:D5,3,FALSE)" '|#N/A|) ("VLOOKUP(5,{1,\"a\";4,\"b\";6,\"c\"},2)" "b") ("VLOOKUP(\"Cup\",Data!A2:B5,3,0)" '|#REF!|)
               ("INDEX(Data!C2:C5,MATCH(\"Bun\",Data!A2:A5,0))" 2) ("MATCH(\"J*\",Data!A1:A5,0)" 5) ("HLOOKUP(\"Price\",Data!A1:D5,3,FALSE)" 12) ("XLOOKUP(\"Tea\",Data!A2:A5,Data!B2:B5)" "Oslo")
               ("XLOOKUP(\"No\",Data!A2:A5,Data!B2:B5,\"-\")" "-") ("ROWS(Data!A2:A5)" 4) ("ROW(Data!A7)" 7) ("COLUMN()" 1) ("LOOKUP(5,{1,4,6},{10,40,60})" 40)))
(test-case "rounding, texts and dates"
  (check-gives ("ROUND(2.675,2)" 2.68) ("ROUND(-2.5,0)" -3) ("ROUND(1234,-2)" 1200) ("ROUNDUP(3.01,0)" 4) ("ROUNDDOWN(-3.9,0)" -3) ("INT(-1.5)" -2) ("MOD(-3,2)" 1) ("SQRT(-1)" '|#NUM!|) ("CEILING(2.1,0.5)" 2.5)
               ("LEFT(\"Rackmac\",4)" "Rack") ("MID(\"Rackmac\",5,9)" "mac") ("RIGHT(\"Rackmac\",3)" "mac") ("TRIM(\"  a   b \")" "a b") ("PROPER(\"o'neil SMITH\")" "O'Neil Smith") ("SUBSTITUTE(\"a-b-c\",\"-\",\"+\",2)" "a-b+c")
               ("FIND(\"b\",\"abab\",3)" 4) ("SEARCH(\"B?c\",\"abdc\")" 2) ("FIND(\"z\",\"a\")" '|#VALUE!|) ("LEN(\"abc\")" 3) ("TEXTJOIN(\", \",TRUE,Data!B2:B5)" "Oslo, Rome, Oslo") ("TEXT(1234.5,\"#,##0.00\")" "1,234.50")
               ("DATE(2026,12,24)" 46380) ("DATE(1900,3,1)" 61) ("DATE(2026,14,1)" 46419) ("YEAR(46380)" 2026) ("MONTH(46380)" 12) ("DAY(46380)" 24) ("WEEKDAY(46380)" 5) ("WEEKDAY(46380,2)" 4) ("EOMONTH(46380,2)" 46446) ("EDATE(DATE(2026,1,31),1)" 46081)
               ("TODAY()" 46380) ("HOUR(0.75)" 18) ("NETWORKDAYS(DATE(2026,12,21),DATE(2026,12,28))" 6) ("TEXT(DATE(2026,12,24),\"yyyy-mm-dd\")" "2026-12-24")
               ("PMT(0.08/12,10,10000)" -1037.0320893591636) ("FV(0.06/12,10,-200,-500,1)" 2581.403374060129)))
(test-case "names, and the words of a table"
  (define names (hash (cons "prices" #f) "Data!$C$2:$C$5" (cons "twice" #f) "Data!$C$3*2"))
  (check-equal? (gives "SUM(Prices)" #:names names) 21.75)
  (check-equal? (gives "Twice" #:names names) 24)
  (define tables (list (table "Goods" 1 0 0 4 3 '("Name" "City" "Price" "Count") #f)))
  (check-equal? (gives "SUM(Goods[Price])" #:tables tables) 21.75)
  (check-equal? (gives "COUNTA(goods[#Headers])" #:tables tables) 4)
  (check-equal? (gives "SUM(Goods[[Price]:[Count]])" #:tables tables) 40.75))
(test-case "what is not known here is marked, and so is what hangs on it"
  (check-gives ("NOSUCH(1)" '?) ("IFERROR(NOSUCH(1),0)" '?) ("[1]Other!A1" '?) ("SUM(A2:B3" '?) ("INDIRECT(\"A2\")" '?) ("A1+1" '?))
  (check-equal? (all-of (list (sheet-of "S" '((1 "=NOSUCH(A1)" "=B1+1" "=E1" 5)))) '((0 0 0))) '((0 0 1 ?) (0 0 2 ?))))
(test-case "only what hangs on a changed cell is worked out"
  (define s (sheet-of "S" '((1 2) ("=A1+1" "=B1+1") ("=SUM(A1:A2)" #f) ("=SUM(A3:B3)" #f))))
  (check-equal? (all-of (list s) '((0 0 0))) '((0 1 0 2) (0 2 0 3) (0 3 0 3)))
  (define chain (sheet-of "S" (cons '(1) (for/list ([i (in-range 1 3000)]) (list (format "=A~a+1" i))))))
  (check-equal? (last (all-of (list chain) '((0 0 0)))) '(0 2999 0 3000)))
(test-case "what somebody types is checked"
  (check-false (formula-problem "SUM(A1:A3)*2"))
  (for ([f (in-list '("" "SUM(A1" "1+" "\"a" "A1 A2" "(1"))]) (check-pred string? (formula-problem f) f)))
