#lang racket/base
;; Changes of a sheet as edits of a CSV text: what else is in the text stays as it was written.
(require rackunit rackcheck racket/list racket/string "../main.rkt")

(define (after text change) (edited text (csv-edits text change)))
(define (texts s) (for/list ([r (in-range (sheet-rows s))]) (for/list ([c (in-range (sheet-columns s))]) (cell-text s r c))))

(define prices "Name,Price\r\n\"Tea, green\",3.50\r\nCup,12\r\n")

(test-case "a cell is changed where it stands, and nothing else"
  (check-equal? (csv-edits prices '(cells ((2 1 "13")))) (list (list (string-length "Name,Price\r\n\"Tea, green\",3.50\r\nCup,") (- (string-length prices) 2) "13")))
  (check-equal? (after prices '(cells ((1 0 "Tea")))) "Name,Price\r\n\"Tea\",3.50\r\nCup,12\r\n" "one in quotes keeps them")
  (check-equal? (after prices '(cells ((2 0 "say \"hi\"") (0 1 "a\nb")))) "Name,\"a\nb\"\r\n\"Tea, green\",3.50\r\n\"say \"\"hi\"\"\",12\r\n")
  (check-equal? (csv-edits prices '(cells ((2 1 "12")))) '())
  (check-equal? (after "a\nb\n" '(cells ((0 0 "x;y")))) "\"x;y\"\nb\n" "what could be taken for the separator is in quotes"))

(test-case "a cell outside the rows that are there"
  (check-equal? (after "a,b,c\n1\n" '(cells ((1 2 "3")))) "a,b,c\n1,,3\n")
  (check-equal? (after "a,b\n1,2" '(cells ((3 1 "x")))) "a,b\n1,2\n\n,x")
  (check-equal? (after "a,b\r\n" '(cells ((1 0 "x")))) "a,b\r\nx\r\n")
  (check-equal? (after "" '(cells ((0 0 "x")))) "x\n")
  (check-equal? (after "\"a\",\"b\"\n" '(cells ((1 1 "x")))) "\"a\",\"b\"\n,\"x\"\n")
  (check-equal? (after "a,b\n" '(cells ((5 5 "")))) "a,b\n")
  (check-equal? (after "a,\"open" '(cells ((1 0 "x")))) "a,\"open\"\nx"))

(test-case "rows"
  (check-equal? (after prices '(insert-rows 1 2)) "Name,Price\r\n,\r\n,\r\n\"Tea, green\",3.50\r\nCup,12\r\n")
  (check-equal? (after "a,b\n1,2" '(insert-rows 2 1)) "a,b\n1,2\n,")
  (check-equal? (after prices '(delete-rows ((1 . 1)))) "Name,Price\r\nCup,12\r\n")
  (check-equal? (after "a\nb\nc" '(delete-rows ((0 . 0) (2 . 2)))) "b")
  (check-equal? (after "a\nb" '(delete-rows ((0 . 1)))) "")
  (check-equal? (after "a\nb\r\nc" '(order-rows 0 #(2 0 1) 0 #f)) "c\na\nb"))

(test-case "columns"
  (check-equal? (after "a,b\n1\n\n3,4\n" '(insert-columns 1 1)) "a,,b\n1\n\n3,,4\n")
  (check-equal? (after "a,b\n1\n" '(insert-columns 2 1)) "a,b,\n1\n")
  (check-equal? (after "a,b,c\n1,2\n4\n" '(delete-columns 1 2)) "a\n1\n4\n")
  (check-equal? (after "a,b,c\n1,2,3\n" '(delete-columns 0 0)) "b,c\n2,3\n")
  (check-equal? (after "a,b,c\n1,2\n\n" '(move-columns 0 0 3)) "b,c,a\n2,,1\n\n")
  (check-equal? (after "a,\"b,x\",c\n" '(move-columns 2 2 0)) "c,a,\"b,x\"\n"))

(test-case "one change after another is one edit"
  (define edits (csv-edits "a,b\nc d,e\n" '(all (insert-columns 1 1) (cells ((1 0 "c") (1 1 "d"))))))
  (check-equal? (length edits) 1)
  (check-equal? (edited "a,b\nc d,e\n" edits) "a,,b\nc,d,e\n"))

;; ---- against a table as lists -------------------------------------------------------------------------

(define gen:field (gen:choice (gen:const "") (gen:const "x") (gen:const "7") (gen:const "a,b") (gen:const "say \"no\"") (gen:const "two\nlines")))
(define gen:table                            ; at least two columns and rows, all as long, so that every row can be seen again
  (gen:bind (gen:tuple (gen:integer-in 2 5) (gen:integer-in 2 5))
            (lambda (size) (gen:tuple (gen:const (first size)) (gen:const (second size)) (gen:vector #:max-length 25 gen:field)))))
(define (field-text s) (if (regexp-match? #rx"[,\"\n]" s) (string-append "\"" (string-replace s "\"" "\"\"") "\"") s))
(define (the-rows t)
  (define its (third t))
  (for/list ([r (in-range (first t))])
    (for/list ([c (in-range (second t))])
      (define i (+ c (* r (second t))))
      (cond [(and (zero? r)) (format "h~a" c)] [(< i (vector-length its)) (vector-ref its i)] [else "."]))))
(define (write-table rows break end?)
  (string-append (string-join (for/list ([r (in-list rows)]) (string-join (map field-text r) ",")) break) (if end? break "")))
(define (spliced l at n new) (append (take l at) new (drop l (+ at n))))

(check-property
 (make-config #:tests 300)
 (property edits-are-the-change ([t gen:table] [i (gen:integer-in 0 4)] [j (gen:integer-in 0 4)] [k (gen:integer-in 0 4)] [what (gen:integer-in 0 6)] [crlf? gen:boolean] [end? gen:boolean] [s gen:field])
   (define rows (the-rows t))
   (define-values (high wide) (values (first t) (second t)))
   (define-values (r c) (values (remainder i high) (remainder j wide)))
   (define text (write-table rows (if crlf? "\r\n" "\n") end?))
   (define-values (change now)
     (case what
       [(0) (values (list 'cells (list (list r c s))) (list-set rows r (list-set (list-ref rows r) c s)))]
       [(1) (values (list 'insert-rows (add1 r) 2) (spliced rows (add1 r) 0 (list (make-list wide "") (make-list wide ""))))]
       [(2) (if (zero? r) (values '(cells ()) rows) (values (list 'delete-rows (list (cons r r))) (spliced rows r 1 '())))]
       [(3) (values (list 'insert-columns c 1) (map (lambda (row) (spliced row c 0 '(""))) rows))]
       [(4) (values (list 'delete-columns c c) (map (lambda (row) (spliced row c 1 '())) rows))]
       [(5) (define before (remainder k (add1 wide)))
            (define order (vector->list (columns-moved wide c c before)))
            (values (list 'move-columns c c before) (map (lambda (row) (map (lambda (c) (list-ref row c)) order)) rows))]
       [else (define order (append (take (range high) 1) (reverse (cdr (range high)))))
             (values (list 'order-rows 0 (list->vector order) 0 #f) (map (lambda (r) (list-ref rows r)) order))]))
   (define result (after text change))
   (check-equal? (regexp-match? #rx"\r?\n$" result) (or end? (and (member "" (last now)) (regexp-match? #rx"\n$" result))))
   ;; two columns at least, or the separator could not be told
   (when (> (length (car now)) 1) (check-equal? (texts (csv->sheet result)) now))))
