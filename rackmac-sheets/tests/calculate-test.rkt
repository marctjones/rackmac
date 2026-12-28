#lang racket/base
;; Formulas in pieces, moved, and worked out. What each should give is what Excel's own documentation says of the function, or is worked out by hand.
(require rackunit racket/list "../calculate.rkt" "../formula.rkt" "../parse-formula.rkt" "../references.rkt" "../sheet.rkt")

;; A sheet of rows of values; a string that begins with = is a formula, whose value of before is 'old.
(define (sheet-of name rows)
  (define lines
    (for/vector ([row (in-list rows)] [r (in-naturals)])
      (line r (for/vector ([v (in-list row)] [c (in-naturals)] #:when v)
                (if (and (string? v) (regexp-match? #rx"^=" v)) (cell c 'old 0 (substring v 1)) (cell c v 0 #f))))))
  (make-sheet name lines (length rows) (apply max 1 (map length rows)) (vector plain-look) #:most-rows 1048576 #:most-columns 16384))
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
(test-case "rounding to a multiple, and parts of a number"
  (check-gives ("ABS(-2)" 2) ("SIGN(10)" 1) ("SIGN(4-4)" 0) ("SIGN(-0.00001)" -1) ("TRUNC(8.9)" 8) ("TRUNC(-8.9)" -8) ("TRUNC(0.45)" 0) ("TRUNC(-3.14159,2)" -3.14)
               ("MROUND(10,3)" 9) ("MROUND(-10,-3)" -9) ("MROUND(1.3,0.2)" 1.4) ("MROUND(5,-2)" '|#NUM!|) ("FLOOR(3.7,2)" 2) ("FLOOR(-2.5,-2)" -2)
               ("FLOOR(2.5,-2)" '|#NUM!|) ("FLOOR(1.58,0.1)" 1.5) ("FLOOR(0.234,0.01)" 0.23) ("FLOOR(1,0)" '|#DIV/0!|) ("QUOTIENT(5,2)" 2) ("QUOTIENT(4.5,3.1)" 1)
               ("QUOTIENT(-10,3)" -3) ("QUOTIENT(1,0)" '|#DIV/0!|) ("EVEN(1.5)" 2) ("EVEN(3)" 4) ("EVEN(2)" 2) ("EVEN(-1)" -2) ("EVEN(0)" 0)))
(test-case "powers and logarithms"
  (check-gives ("PI()" 3.141592653589793) ("POWER(5,2)" 25) ("ROUND(POWER(98.6,3.2),5)" 2401077.22207) ("POWER(4,5/4)" 5.656854249492381) ("POWER(-8,0.5)" '|#NUM!|)
               ("POWER(0,-1)" '|#DIV/0!|) ("EXP(1)" 2.718281828459045) ("EXP(2)" 7.38905609893065) ("LN(86)" 4.454347296253507) ("LN(EXP(3))" 3) ("LN(0)" '|#NUM!|)
               ("LOG10(86)" 1.9344984512435677) ("LOG10(10)" 1) ("LOG10(100000)" 5) ("LOG10(-1)" '|#NUM!|) ("LOG(10)" 1) ("LOG(8,2)" 3)
               ("LOG(86,2.7182818)" 4.454347342888286) ("LOG(5,1)" '|#DIV/0!|) ("LOG(5,0)" '|#NUM!|)))
(test-case "how far numbers lie apart, and their product"
  (check-gives ("PRODUCT(5,15,30)" 2250) ("PRODUCT(Data!C2:C4,2)" 168) ("PRODUCT(Data!A2:C4)" 84)
               ("STDEV.S(1345,1301,1368,1322,1310,1370,1318,1350,1303,1299)" 27.463915719843495)
               ("STDEV.P(1345,1301,1368,1322,1310,1370,1318,1350,1303,1299)" 26.054558142482477)
               ("STDEVP(1345,1301,1368,1322,1310,1370,1318,1350,1303,1299)" 26.054558142482477) ("VAR(1345,1301,1368,1322,1310,1370,1318,1350,1303,1299)" 754.2666666666667)
               ("VAR.S(1345,1301,1368,1322,1310,1370,1318,1350,1303,1299)" 754.2666666666667) ("VAR.P(1345,1301,1368,1322,1310,1370,1318,1350,1303,1299)" 678.84)
               ("VARP(1345,1301,1368,1322,1310,1370,1318,1350,1303,1299)" 678.84) ("STDEV.S(5)" '|#DIV/0!|) ("VAR.S(5)" '|#DIV/0!|) ("STDEV.P(5)" 0)
               ("VAR.P(Data!A2:A5)" '|#DIV/0!|)))
(test-case "what kind of value it is, and an error is one"
  (check-gives ("ISERR(1/0)" 'TRUE) ("ISERR(NA())" 'FALSE) ("ISERR(1)" 'FALSE) ("ISNA(NA())" 'TRUE) ("ISNA(1/0)" 'FALSE) ("ISNA(1)" 'FALSE) ("NA()" '|#N/A|)
               ("ISNUMBER(4)" 'TRUE) ("ISNUMBER(\"19\")" 'FALSE) ("ISNUMBER(NA())" 'FALSE) ("ISNUMBER(SEARCH(\"z\",Data!A2))" 'FALSE)
               ("ISNUMBER(SEARCH(\"e\",Data!A2))" 'TRUE) ("ISTEXT(\"a\")" 'TRUE) ("ISTEXT(4)" 'FALSE) ("ISTEXT(1/0)" 'FALSE) ("ISNONTEXT(\"a\")" 'FALSE)
               ("ISNONTEXT(4)" 'TRUE) ("ISNONTEXT(Data!B5)" 'TRUE) ("ISNONTEXT(1/0)" 'TRUE) ("ISLOGICAL(TRUE)" 'TRUE) ("ISLOGICAL(\"TRUE\")" 'FALSE)
               ("ISLOGICAL(1/0)" 'FALSE) ("ISBLANK(1/0)" 'FALSE) ("ISBLANK(\"\")" 'FALSE) ("IF(ISNUMBER(MATCH(\"Pie\",Data!A2:A5,0)),\"in\",\"out\")" "out")
               ("ISNUMBER(NOSUCH(1))" '?) ("TRUE()" 'TRUE) ("FALSE()" 'FALSE) ("N(7)" 7) ("N(\"7\")" 0) ("N(TRUE)" 1) ("N(1/0)" '|#DIV/0!|)
               ("T(\"Rainfall\")" "Rainfall") ("T(19)" "") ("T(TRUE)" "")))
(test-case "one text from others"
  (check-gives ("UPPER(\"total\")" "TOTAL") ("LOWER(\"E. E. Cummings\")" "e. e. cummings") ("EXACT(\"word\",\"word\")" 'TRUE) ("EXACT(\"Word\",\"word\")" 'FALSE)
               ("EXACT(\"w ord\",\"word\")" 'FALSE) ("REPT(\"*-\",3)" "*-*-*-") ("REPT(\"-\",10)" "----------") ("REPT(\"a\",0)" "") ("REPT(\"a\",-1)" '|#VALUE!|)
               ("REPLACE(\"abcdefghijk\",6,5,\"*\")" "abcde*k") ("REPLACE(\"2009\",3,2,\"10\")" "2010") ("REPLACE(\"123456\",1,3,\"@\")" "@456")
               ("REPLACE(\"abc\",9,1,\"d\")" "abcd") ("REPLACE(\"abc\",0,1,\"x\")" '|#VALUE!|) ("REPLACE(\"abc\",1,-1,\"x\")" '|#VALUE!|)
               ("CONCATENATE(\"Stream \",\"brook trout\",\" \",32)" "Stream brook trout 32") ("CONCATENATE(Data!A2,\", \",Data!B2)" "Tea, Oslo")
               ("CONCATENATE(\"a\",1/0)" '|#DIV/0!|)))
(test-case "a text as a number, and a character as one"
  (check-gives ("VALUE(\"$1,000\")" 1000) ("VALUE(\" 12.5 \")" 12.5) ("VALUE(\"25%\")" 0.25) ("VALUE(\"16:48:00\")-VALUE(\"12:00:00\")" 0.2)
               ("VALUE(\"4:48 PM\")" 0.7) ("VALUE(\"12:00 AM\")" 0) ("VALUE(\"13:00 PM\")" '|#VALUE!|) ("VALUE(\"ten\")" '|#VALUE!|) ("CHAR(65)" "A") ("CHAR(33)" "!")
               ("CODE(\"A\")" 65) ("CODE(\"!x\")" 33) ("CODE(\"\")" '|#VALUE!|) ("CHAR(200)" '?)))
(test-case "times and working days"
  (check-gives ("TIME(12,0,0)" 0.5) ("TIME(16,48,10)" 60490/86400) ("TIME(27,0,0)" 0.125) ("TIME(0,750,0)" 750/1440) ("TIME(-1,0,0)" '|#NUM!|) ("MINUTE(0.78125)" 45)
               ("MINUTE(TIME(12,45,0))" 45) ("SECOND(TIME(4,48,18))" 18) ("SECOND(TIME(4,48,0))" 0) ("DAYS(DATE(2021,3,15),DATE(2021,2,1))" 42)
               ("DAYS(DATE(2021,1,1),DATE(2021,12,31))" -364) ("NOW()" 46380.5) ("WORKDAY(DATE(2008,10,1),151)=DATE(2009,4,30)" 'TRUE)
               ("WORKDAY(DATE(2026,12,24),-3)=DATE(2026,12,21)" 'TRUE) ("WORKDAY(DATE(2026,12,24),1,DATE(2026,12,25))=DATE(2026,12,28)" 'TRUE)))
(test-case "money over time"
  (check-gives ("ROUND(PV(0.08/12,12*20,500,,0),6)" -59777.145851) ("ROUND(PV(0.08/12,12*20,500,0,1),6)" -60175.660157) ("PV(0,10,-5)" 50) ("PV(0.1,2,0,-121)" 100)
               ("NPV(0.1,-10000,3000,4200,6800)" 1188.4434123352212) ("NPV(0.08,8000,9200,10000,12000,14500)-40000" 1922.061554932363)))
(test-case "the place in an order, the least and most where something holds, and one of several"
  (check-gives ("RANK.EQ(7,{7;3.5;3.5;1;2},1)" 5) ("RANK.EQ(2,{7;3.5;3.5;1;2})" 4) ("RANK.EQ(3.5,{7;3.5;3.5;1;2},1)" 3) ("RANK.EQ(9,{7;1})" '|#N/A|)
               ("MINIFS(Data!C2:C5,Data!B2:B5,\"Oslo\")" 2) ("MAXIFS(Data!C2:C5,Data!B2:B5,\"Oslo\")" 3.5)
               ("MAXIFS(Data!C2:C5,Data!B2:B5,\"Oslo\",Data!D2:D5,\"<8\")" 2) ("MINIFS(Data!C2:C5,Data!B2:B5,\"Bergen\")" 0)
               ("MAXIFS(Data!C2:C5,Data!B2:B4,\"Oslo\")" '|#VALUE!|) ("COLUMNS(Data!C1:E4)" 3) ("COLUMNS({1,2,3;4,5,6})" 3) ("XOR(3>0,2<9)" 'FALSE)
               ("XOR(3>12,4>6)" 'FALSE) ("XOR(TRUE,FALSE)" 'TRUE) ("XOR(TRUE,TRUE,TRUE)" 'TRUE) ("XOR(\"a\")" '|#VALUE!|)))
(test-case "every cell of a range by itself in SUMPRODUCT, and no number where that is not known"
  (check-gives ("SUMPRODUCT(ABS(Data!C2:C5))" 21.75) ("SUMPRODUCT(LEN(Data!A2:A5))" 12) ("SUMPRODUCT(--ISNUMBER(SEARCH(\"u\",Data!A2:A5)))" 2)
               ("SUMPRODUCT(ISNUMBER(SEARCH(\"u\",Data!A2:A5))*Data!C2:C5)" 14) ("SUMPRODUCT(--ISERROR(1/Data!D2:D5))" 1) ("SUMPRODUCT(--ISBLANK(Data!B2:B5))" 1)
               ("SUMPRODUCT((ROW(Data!A2:A5)>3)*Data!C2:C5)" 6.25) ("SUMPRODUCT(COLUMN(Data!A1:D1))" 10) ("SUMPRODUCT(MAX((Data!B2:B5=\"Oslo\")*Data!C2:C5))" 3.5)
               ("SUMPRODUCT(IF(Data!C2:C5>3,1,0))" 3) ("SUMPRODUCT(--ISNUMBER(FILTER(Data!C2:C5,Data!C2:C5>3)))" '?))
  ;; in a row that the range has too, where it was taken for the cell in that row
  (check-equal? (gives "SUMPRODUCT(ABS(Data!C2:C5))" #:row 2) 21.75))
(test-case "names, and the words of a table"
  (define names (hash (cons "prices" #f) "Data!$C$2:$C$5" (cons "twice" #f) "Data!$C$3*2"))
  (check-equal? (gives "SUM(Prices)" #:names names) 21.75)
  (check-equal? (gives "Twice" #:names names) 24)
  (define tables (list (table "Goods" 1 0 0 4 3 '("Name" "City" "Price" "Count") #f #t)))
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

;; The one cell of an array formula.
(define (array-gives formula)
  (define its (make-sheet "Sums" (vector (line 0 (vector (cell 0 'old 0 (spread formula "A1"))))) 1 1 (vector plain-look) #:most-rows 1048576 #:most-columns 16384))
  (fourth (car (all-of (list its data) (list (list 0 0 0))))))
(define-syntax-rule (check-array-gives (formula value) ...) (begin (check-equal? (array-gives formula) value formula) ...))
(test-case "an array formula with one result"
  (check-array-gives ("SUM(IF(Data!B2:B5=\"Oslo\",Data!D2:D5))" 17) ("SUM(IF(Data!B2:B5=\"Oslo\",Data!D2:D5,1/0))" '|#DIV/0!|) ("MIN(IF(Data!C2:C5>3,Data!D2:D5))" 0)
                     ("INDEX(Data!A2:A5,MATCH(1,(Data!B2:B5=\"Oslo\")*(Data!C2:C5<3),0))" "Bun") ("INDEX(Data!A2:A5,SMALL(IF(Data!B2:B5=\"Oslo\",ROW(Data!A2:A5)-1),2))" "Bun")
                     ("SUM(IFERROR(Data!C2:C5/Data!D2:D5,0))" (+ 0.35 6 (/ 2.0 7))) ("TEXTJOIN(\",\",,IF(Data!B2:B5=\"Oslo\",Data!A2:A5,\"\"))" "Tea,Bun")
                     ("XLOOKUP(1,(Data!B2:B5=\"Oslo\")*(Data!D2:D5=7),Data!A2:A5)" "Bun") ("Data!C2:C5*2" 7) ("AND(Data!C2:C5>1)" 'TRUE)))
(test-case "a cell with another array formula of one result is worked out from the new one"
  (define its (make-sheet "Sums" (vector (line 0 (vector (cell 0 'old 0 (spread "SUM(Data!D2:D3*1)" "A1")) (cell 1 'old 0 (spread "A1*{1;1}" "B1:B2")) (cell 2 'old 0 (spread "A1+1" "C1")))))
                          2 3 (vector plain-look) #:most-rows 1048576 #:most-columns 16384))
  (check-equal? (sort (map cddr (all-of (list its data) '((1 1 3)))) < #:key car) '((0 12) (1 ?) (1 ?) (2 13))))
(test-case "a function of one value is asked for each in a range"
  (check-gives ("SUMPRODUCT(1/COUNTIF(Data!C2:C5,Data!C2:C5))" 4) ("SUMPRODUCT(COUNTIF(Data!B2:B5,{\"Oslo\",\"Rome\"}))" 3) ("SUMPRODUCT(SUMIFS(Data!C2:C5,Data!B2:B5,{\"Oslo\",\"Rome\"}))" 17.5)
               ("SUMPRODUCT(LARGE(Data!C2:C5,{1,2}))" 16.25) ("SUMPRODUCT((MONTH(46380+Data!C2:C5)=12)*1)" 3) ("SUMPRODUCT((Data!B2:B5=TRANSPOSE({\"Oslo\",\"Rome\"}))*1)" '|#N/A|)
               ("SUMPRODUCT((Data!B2:B5=TRANSPOSE({\"Oslo\";\"Rome\"}))*1)" 3)))
(test-case "LOOKUP and INDEX work out an array without being told"
  (check-gives ("LOOKUP(2,1/(Data!B2:B5=\"Oslo\"),Data!A2:A5)" "Bun") ("INDEX(Data!A2:A5,MATCH(TRUE,INDEX(Data!D2:D5<5,),0))" "Cup") ("LOOKUP(5,{1,\"a\";4,\"b\";6,\"c\"})" "b")
               ("LOOKUP(5,{1,4,6;\"a\",\"b\",\"c\"})" "b")))
(test-case "XLOOKUP takes the nearest when asked to"
  (check-gives ("XLOOKUP(5,Data!C2:C5,Data!A2:A5,\"-\",-1)" "Jam") ("XLOOKUP(5,Data!C2:C5,Data!A2:A5,\"-\",1)" "Cup") ("XLOOKUP(1,Data!C2:C5,Data!A2:A5,\"-\",-1)" "-")
               ("XLOOKUP(2,Data!C2:C5,Data!A2:A5,\"-\",1)" "Bun")))
(test-case "weeks and spans of days"
  (check-gives ("WEEKNUM(DATE(2012,3,9))" 10) ("WEEKNUM(DATE(2012,3,9),2)" 11) ("WEEKNUM(DATE(2021,1,3),21)" 53) ("ISOWEEKNUM(DATE(2012,3,9))" 10) ("ISOWEEKNUM(DATE(2024,12,30))" 1)
               ("WEEKDAY(DATE(2008,2,14),11)" 4) ("WEEKDAY(DATE(2008,2,14),17)" 5) ("WEEKDAY(DATE(2008,2,14),16)" 6) ("WEEKDAY(1,4)" '|#NUM!|)
               ("DATEDIF(DATE(2001,1,1),DATE(2003,1,1),\"Y\")" 2) ("DATEDIF(DATE(2001,6,1),DATE(2002,8,15),\"D\")" 440) ("DATEDIF(DATE(2024,1,31),DATE(2024,3,30),\"m\")" 1)
               ("DATEDIF(DATE(2020,5,10),DATE(2022,3,9),\"ym\")" 9) ("DATEDIF(2,1,\"d\")" '|#NUM!|) ("DATEDIF(1,2,\"md\")" '?)))
(test-case "a text that Excel may read as a day gives no number and no error, as that hangs on the country"
  (check-gives ("EOMONTH(\"1Dec2016\",0)" '?) ("\"Jan 24\"+1" '?) ("TEXT(\"16/01/26 00:53\",\"mmm\")" '?) ("TEXT(\"12\",\"0.0\")" "12.0") ("TEXT(\"a\",\"0.0\")" "a") ("\"Tea\"+1" '|#VALUE!|)))
(test-case "an error as a condition is a value like another"
  (check-gives ("SUMIFS(Data!C2:C5,Data!D2:D5,\"<\"&1/0)" 0) ("COUNTIF(Data!C2:C5,NA())" 0) ("SUMIF(1/0,1)" '|#DIV/0!|)))
