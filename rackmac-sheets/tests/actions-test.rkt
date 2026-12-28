#lang racket/base
;; What a person does to a sheet as it shows, as changes of the file.
(require rackunit racket/list "../main.rkt")

(define (after text change) (edited text (csv-edits text change)))
(define text "Name,Price,City\nTea,9,Oslo\ncup,12,Rome\nBun,,Oslo\nTea,9,Oslo\n")
(define s (csv->sheet text))
(define all (table-around s 1 1))
(define body (area 1 0 4 2))

(test-case "a table, and its headings"
  (check-equal? all (area 0 0 4 2))
  (check-true (has-headings? s all))
  (check-false (has-headings? s body))
  (check-equal? (table-around (csv->sheet "a,b,,x\n1,2,,y\n,,,\n5,6,,z\n") 0 0) (area 0 0 1 1)))

(test-case "typing, clearing, filling"
  (check-equal? (typed s (area 1 1 2 1) "9") '(cells ((2 1 "9"))))
  (check-false (typed s (area 1 1 1 1) "9"))
  (check-equal? (cleared s (area 2 0 3 9)) '(cells ((2 0 "") (2 1 "") (2 2 "") (3 0 "") (3 2 ""))))
  (check-equal? (after text (filled s (area 1 1 3 1) 'down)) "Name,Price,City\nTea,9,Oslo\ncup,9,Rome\nBun,9,Oslo\nTea,9,Oslo\n")
  (check-equal? (filled s (area 2 1 2 1) 'down) '(copies ((2 1 1 1))))
  (check-equal? (filled s (area 1 0 1 1) 'right) '(copies ((1 1 1 0))))
  (check-false (filled s (area 0 0 0 0) 'down)))

(test-case "sorting: numbers before words, an empty cell last, the headings stay"
  (check-equal? (after text (sorted s body '((1 . #f)))) "Name,Price,City\nTea,9,Oslo\nTea,9,Oslo\ncup,12,Rome\nBun,,Oslo\n")
  (check-equal? (after text (sorted s body '((1 . #t)))) "Name,Price,City\ncup,12,Rome\nTea,9,Oslo\nTea,9,Oslo\nBun,,Oslo\n")
  (check-equal? (after text (sorted s body '((2 . #f) (0 . #f)))) "Name,Price,City\nBun,,Oslo\nTea,9,Oslo\nTea,9,Oslo\ncup,12,Rome\n")
  (check-false (sorted (csv->sheet "1\n2\n") (area 0 0 1 0) '((0 . #f))))
  (check-equal? (after "3/4/2026\n13/1/2026\n" (sorted (csv->sheet "3/4/2026\n13/1/2026\n") (area 0 0 1 0) '((0 . #f)))) "13/1/2026\n3/4/2026\n"))

(test-case "an empty column needs no heading; one with something in it does"
  (define (headings? text) (let ([s (csv->sheet text)]) (has-headings? s (area 0 0 (sub1 (sheet-rows s)) (sub1 (sheet-columns s))))))
  (check-true (headings? "a,,b\n1,,2\n"))
  (check-false (headings? "a,,b\n1,3,2\n"))
  (check-false (headings? ",\n1,2\n")))

(test-case "a column is compared as the kind that it was given"
  (define (in-order text kind) (let ([s (with-kinds (csv->sheet text) (if kind (hasheqv 0 kind) (hasheqv)))]) (let ([change (sorted s (area 0 0 2 0) '((0 . #f)))]) (if change (after text change) text))))
  (check-equal? (in-order "9\n10\n007\n" #f) "007\n9\n10\n")
  (check-equal? (in-order "9\n10\n007\n" 'text) "007\n10\n9\n")
  (define days "3/4/2026\n1/5/2026\n2/3/2026\n")
  (check-equal? (in-order days #f) "1/5/2026\n2/3/2026\n3/4/2026\n" "the month first")
  (check-equal? (in-order days 'dmy) "2/3/2026\n3/4/2026\n1/5/2026\n")
  (check-equal? (in-order "2026\n1/5/2026\nnever\n" 'number) "2026\n1/5/2026\nnever\n" "what is no number comes after them")
  (define codes (csv->sheet "code\n7\n007\n"))
  (define (left s) (sheet-rows (filtered s 1 (list (condition 0 'is "7")))))
  (check-equal? (left codes) 3)
  (check-equal? (left (with-kinds codes (hasheqv 0 'text))) 2)
  (check-equal? (cell-align codes (cell-at codes 1 0)) 'end)
  (define given (with-kinds codes (hasheqv 0 'text)))
  (check-equal? (cell-align given (cell-at given 1 0)) 'start))

(test-case "rows that are there twice"
  (check-equal? (repeated-rows s body) '(4))
  (check-equal? (repeated-rows s (area 1 2 4 2)) '(3 4)))

(test-case "a filter, and what is done to the rows that show"
  (define away (rows-without s body (list (condition 2 'is "oslo"))))
  (check-equal? away '(2))
  (define shown (without-rows s away))
  (check-equal? (sheet-rows shown) 4)
  (check-equal? (cell-text shown 2 0) "Bun")
  (check-equal? (row-number shown 2) 3)
  (check-equal? (rows-deleted shown (area 1 0 2 0)) '(delete-rows ((1 . 1) (3 . 3))))
  (check-equal? (after text (sorted shown (area 1 0 3 2) '((0 . #f)))) "Name,Price,City\nBun,,Oslo\ncup,12,Rome\nTea,9,Oslo\nTea,9,Oslo\n")
  (check-equal? (rows-without s body (list (condition 1 'more "9"))) '(1 3 4))
  (check-equal? (rows-without s body (list (condition 1 'less "10") (condition 0 'contains "t"))) '(2 3))
  (check-equal? (rows-without s body (list (condition 1 'empty ""))) '(1 2 4)))

(test-case "pasting"
  (check-equal? (clipboard-cells "a\t\"b \"\"x\"\"\"\r\n\"two\nlines\"\t\n") '(("a" "b \"x\"") ("two\nlines" "")))
  (check-equal? (clipboard-cells "5\" pipe\tx") '(("5\" pipe" "x")))
  (check-equal? (pasted s (area 4 2 4 2) '(("a" "b") ("c"))) '(cells ((4 2 "a") (4 3 "b") (5 2 "c"))))
  (check-equal? (pasted s (area 1 0 2 1) '(("x"))) '(cells ((1 0 "x") (1 1 "x") (2 0 "x") (2 1 "x")))))

(test-case "Replace All in some cells"
  (define-values (change count) (replaced s (area 0 2 4 2) "OSLO" "Bergen"))
  (check-equal? count 3)
  (check-equal? change '(cells ((1 2 "Bergen") (3 2 "Bergen") (4 2 "Bergen"))))
  (define-values (none no) (replaced s all "te" "x" #:whole? #t))
  (check-equal? (list none no) '(#f 0)))

(test-case "a column split, and columns merged"
  (define names "Name,Age\nAnn Lee,3\nBo,4\n")
  (check-equal? (after names (column-split (csv->sheet names) 0 " " "Name")) "Name,Name 2,Age\nAnn,Lee,3\nBo,,4\n")
  (check-equal? (after "a,b,c\n1,,3\n" (columns-merged (csv->sheet "a,b,c\n1,,3\n") (area 0 0 1 2) " ")) "a b c\n1 3\n"))

(test-case "cells that changed, in the sheet as it was read"
  (define now (with-cells s (hasheqv 1 (hasheqv 1 (cell 1 "10" 1 #f) 5 (cell 5 "new" 0 #f)) 3 (hasheqv 0 #f 2 #f) 9 (hasheqv 0 (cell 0 "last" 0 #f)))))
  (check-equal? (cell-text now 1 1) "10")
  (check-equal? (cell-text now 1 5) "new")
  (check-equal? (cell-text now 1 2) "Oslo")
  (check-false (cell-at now 3 0))
  (check-equal? (cell-text now 9 0) "last")
  (check-equal? (list (sheet-rows now) (sheet-columns now)) '(10 6)))

(test-case "numbers and days as people write them"
  (for ([(s n) (in-hash (hash "1,200.50" 1200.5 "1.200,50" 1200.5 "1,200" 1200 "3,5" 3.5 "(3)" -3 "$5" 5 "12%" 12/100 "-1e3" -1000.0 "1 234" 1234 ".5" 0.5 "-.5" -0.5 "$.50" 0.5 ".5%" 0.005 ",5" 0.5))])
    (check-equal? (written-number s) n s))
  (for ([s '("12 Main Street" "" "1,2,3" "A1" "2026-12-24" "." ".a" ".5.3" ".5,3" ",500")]) (check-false (written-number s) s))
  (check-equal? (day-order '("2026-01-02")) 'ymd)
  (check-equal? (day-order '("1/2/2026" "13/2/2026")) 'dmy)
  (check-equal? (day-order '("1/2/2026" "1/13/2026")) 'mdy)
  (check-equal? (day-order '("1.2.2026")) 'dmy)
  (check-false (day-order '("1/2/2026" "soon")))
  (check-true (< (written-day "31.12.2025" 'dmy) (written-day "1.1.2026" 'dmy))))
