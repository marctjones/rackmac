#lang racket/base
;; Numbers files, made here by hand as docs/IWORK.md describes them. None is from Numbers.
(require rackunit racket/list racket/string "../numbers.rkt" (except-in "../../rackmac-sheets/main.rkt" cell) "build.rkt")
(define (double x) (real->floating-point-bytes x 8 #f))
;; A number in sixteen bytes: digits times ten to a power.
(define (decimal digits power [minus? #f])
  (define high (+ power #x1820))
  (define b (make-bytes 16))
  (for ([i 14]) (bytes-set! b i (bitwise-and 255 (arithmetic-shift digits (* -8 i)))))
  (bytes-set! b 14 (+ (* 2 (remainder high 128)) (bitwise-and 1 (arithmetic-shift digits -112))))
  (bytes-set! b 15 (+ (if minus? 128 0) (quotient high 128)))
  b)
(define (texts s) (for/list ([r (sheet-rows s)]) (for/list ([c (sheet-columns s)]) (cell-text s r c))))
(define (says s rx) (ormap (lambda (n) (regexp-match? rx n)) (sheet-notes s)))
(define red '((1 1) (3 1.0) (4 0.0) (5 0.0)))

(define strings '(4 ((1 1) (3 "Item")) ((1 2) (3 "One & two\nlines"))))
(define formats
  `(22 ((1 1) (6 ((1 257) (2 2) (3 "EUR") (4 2) (5 1)))) ((1 2) (6 ((1 261) (14 "EEEE, d MMMM yyyy 'at' HH:mm")))) ((1 3) (6 ((1 258) (2 1))))
       ((1 4) (6 ((1 268) (7 1) (15 4) (16 16)))) ((1 5) (6 ((1 262) (11 4294967293)))) ((1 6) (6 ((1 256) (2 253) (5 1)))) ((1 7) (6 ((1 270) (41 ((1 5) (2 6))))))))
(define styles '(5 ((1 1) (4 ((1 90)))) ((1 2) (4 ((1 91))))))
(define (merged top left bottom right)
  (define node `((1 67) (40 ((3 ((1 ,left) (2 ,right))) (4 ((1 ,top) (2 ,bottom)))))))
  (define formula `((1 ((1 ,node)))))
  `(47 ((2 ((3 ((2 ,formula))))))))
(define first-table
  (table 10 "Costs" 4 5
         `((0 (0 . ,(cell 3 3 1)) (1 . ,(cell 3 3 2)) (4 . ,(cell 3 3 1 5 1 6 2)))
           (1 (0 . ,(cell 2 0 (decimal 12345 -1 #t))) (1 . ,(cell 10 0 (decimal 1234567 -2 #t) 14 1)) (2 . ,(cell 5 2 (double 86400.0) 15 2)) (3 . ,(cell 2 1 (double 0.125) 13 3)) (4 . ,(cell 7 1 (double 5430.0) 16 4)))
           (2 (0 . ,(cell 6 1 (double 1.0))) (1 . ,(cell 6 1 (double 0.0))) (2 . ,(cell 8)) (3 . ,(cell 2 0 (decimal 5 -1) 13 5 9 3)) (4 . ,(cell 9 4 1)))
           (3 (0 . ,(cell 2 0 (decimal 12345678 -4) 13 6)) (1 . ,(cell 2 0 (decimal 25 -1) 13 7)) (2 . ,(cell 77 5 1)) (3 . ,(cell 2 1 (double 0.5) 13 5)) (4 . ,(cell 2 0 (decimal 1 0) 19 1))))
         #:lists (list strings formats styles '(17 ((1 1) (9 ((1 95))))))
         #:more `((9 1) (12 #t) (19 ((1 92))) ,(merged 0 1 0 3))
         #:store '((2 ((1 96))))))
(define looks
  `((90 6004 ((1 ((1 "own"))) (11 ((1 ((1 ,red))) (3 1) (8 1))))) (91 2022 ((1 ((3 ((1 93))))) (12 ((1 2)))))
    (92 6004 ((11 ((1 ((1 ((1 3) (11 0.5))))))))) (93 2022 ((11 ((1 1) (3 20.0) (5 "HelveticaNeue-Italic") (7 ,red) (11 1)))))
    (95 6218 ((1 ((1 97))))) (97 2001 ((3 "Rich \uFFFCwords"))) (96 6006 ((2 ((1 1) (2 200.0) (3 0)) ((1 3) (2 0.0) (3 1)))))
    (98 11007 ((1 ((1 5) (2 6))) (2 ((1 "Millions") (3 ((1 270) (18 "'about '#,##0.0"))))))) ))

(test-case "cells of every kind, as Numbers shows them"
  (define file (numbers-file '(("Plan" 10)) (append first-table looks) #:root '((8 ((12 ((1 98))))))))
  (check-equal? (check-numbers file) (void))
  (define ss (read-numbers file))
  (define s (first ss))
  (check-equal? (map sheet-name ss) '("Plan"))
  (check-equal? (texts s)       ; the fourth column is hidden
                '(("Item" "One & two\nlines" "" "Item")
                  ("-1234.5" "(€12,345.67)" "Tuesday, 2 January 2001 at 00:00" "1h 30m 30s")
                  ("TRUE" "FALSE" "#ERROR!" "Rich words")
                  ("1,234.5678" "about 2.5" "" "1")))
  (define (look r c) (look-at s r c (cell-at s r c)))
  (check-equal? (let ([l (look 0 3)]) (list (look-italic? l) (look-bold? l) (look-underline? l) (look-size l) (look-color l) (look-fill l) (look-align l) (look-vertical l) (look-wrap? l)))
                '(#t #t #t 2.0 "#ff0000" "#ff0000" center center #t))
  (check-equal? (look-fill (look 0 0)) "#808080" "a header's own")
  (check-equal? (look-fill (look 3 2)) "#ff0000" "an empty cell with a colour")
  (check-equal? (for/list ([m (merges-in (sheet-merges s) 0 0 9 9)]) (list (merge-top m) (merge-left m) (merge-bottom m) (merge-right m))) '((0 1 0 2)))
  (check-equal? (list (sheet-frozen-rows s) (hash-ref (sheet-widths s) 1)) '(1 284))
  (check-true (and (says s #rx"formulas") (says s #rx"Comments") (says s #rx"a kind that Rackmac does not know") #t)))

(test-case "several tables of a sheet, and what stands beside them"
  (define objects
    (append (table 10 "Same" 1 1 `((0 (0 . ,(cell 2 1 (double 1.0)))))) (table 100 "Same" 300 1 `((0 (0 . ,(cell 2 1 (double 2.0)))) (299 (0 . ,(cell 2 1 (double 3.0))))) #:wide? #f)
            '((200 5021 ()) (201 2011 ((2 ((1 202))))) (202 2001 ((3 "Read this"))) (203 3005 ()) (204 3008 ((2 ((1 100)) ((1 203))))))))
  (define ss (read-numbers (numbers-file '(("Plan" 10 200 201 204) ("Other" 200)) objects)))
  (check-equal? (map sheet-name ss) '("Plan – Same" "Plan – Same 2"))
  (check-equal? (list (cell-text (second ss) 0 0) (cell-text (second ss) 299 0)) '("2" "3"))
  (check-true (and (says (first ss) #rx"charts") (says (first ss) #rx"Read this") (says (first ss) #rx"pictures") (says (first ss) #rx"Other") #t))
  (check-exn #rx"no tables" (lambda () (read-numbers (numbers-file '(("Other" 200)) objects)))))

(test-case "large, empty, old and damaged files"
  (check-equal? (map sheet-name (read-numbers (empty-numbers-bytes))) '("Sheet 1"))
  (define many (numbers-file '(("Big" 10)) (table 10 "T" 1000 3 (for/list ([r 1000]) (cons r (for/list ([c 3]) (cons c (cell 2 1 (double (+ 0.0 r))))))))))
  (define s (first (read-numbers many #:most-cells 100)))
  (check-equal? (for/sum ([l (sheet-lines s)]) (vector-length (line-cells l))) 100)
  (check-true (says s #rx"too large"))
  (random-seed 11)
  (for ([_ 400])
    (define b (numbers-file '(("Plan" 10)) (append first-table looks) #:damage (some-damage 6)))
    (define read (with-handlers ([exn:fail:user? (lambda (_) '())]) (read-numbers b)))
    (check-true (for/and ([s read] #:when (< (* (sheet-rows s) (sheet-columns s)) 10000)) (pair? (cons s (texts s)))))))
