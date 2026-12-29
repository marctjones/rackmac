#lang racket/base
;; The sheets of a workbook as a language model reads them, and the cells that it names as a change (docs/ASSISTANT.md): a line for each cell with something in it,
;; "B3: =SUM(B1:B2) (shows 300)", by the names that the file gives them.
(require racket/contract/base racket/list racket/string (only-in "../rackmac-kernel/window.rkt" kernels-own) "../rackmac-sheets/main.rkt" (only-in "../rackmac-sheets/formula.rkt" column->letters letters->column))
(provide
 (contract-out
  [sheets-in-words (-> (listof sheet?) string?)]
  ;; The cells of the sheet of this name, or of the only one for #f, each (cons "B3" what-is-typed) and "" to empty it: (list name change), or why not, in words.
  [cells-by-name (-> (listof sheet?) (or/c #f string?) (listof (cons/c string? string?)) (or/c string? (list/c string? change/c)))]))

;; All of it, also the rows and columns that do not show: who changes a sheet has to know what is there.
(define (all-of s) (or (sheet-whole s) s))
(define sheets-in-words
  (kernels-own
   (lambda (sheets)
     (string->immutable-string (string-join (for/list ([s (in-list sheets)]) (sheet-in-words s)) "\n\n")))))
(define (sheet-in-words s)
  (define all (all-of s))
  (define-values (rows columns) (values (away (sheet-hidden-rows s)) (away (sheet-hidden-columns s))))
  (define lines
    (for*/list ([l (in-vector (sheet-lines all))] [c (in-vector (line-cells l))] #:when (or (cell-value c) (cell-formula c)))
      (define-values (row column) (values (line-row l) (cell-column c)))
      (define-values (content shown) (values (text-to-edit all row column) (cell-text all row column)))
      (string-append (column->letters column) (number->string (add1 row)) ": " (one-line content)
                     (if (or (string=? content shown) (string=? shown "")) "" (string-append " (shows " (one-line shown) ")"))
                     (if (or (hash-ref rows row #f) (hash-ref columns column #f)) " (hidden)" ""))))
  (string-join (cons (format "Sheet ~s~a" (sheet-name s) (if (null? lines) ", empty" "")) lines) "\n"))
(define (away numbers) (for/hasheqv ([n (in-vector numbers)]) (values n #t)))
(define (one-line s) (regexp-replace* #rx"\r?\n" s " \u21b5 "))

(define cells-by-name
  (kernels-own
   (lambda (sheets name cells)
     (define s (if name (findf (lambda (s) (string-ci=? (sheet-name s) name)) sheets) (and (pair? sheets) (null? (rest sheets)) (first sheets))))
     (define places (for/list ([c (in-list cells)]) (place-of (car c))))
     (cond
       [(not s) (format "~a The sheets are: ~a." (if name "There is no such sheet." "Say which sheet.") (string-join (map (lambda (s) (format "~s" (sheet-name s))) sheets) ", "))]
       [(index-of places #f) => (lambda (i) (format "This is no cell: ~s. A cell is named as B3 is." (car (list-ref cells i))))]
       [(check-duplicates places) "One cell is there more than once."]
       [else (list (string->immutable-string (sheet-name s))
                   (list 'cells (for/list ([p (in-list places)] [c (in-list cells)]) (list (car p) (cdr p) (string->immutable-string (cdr c))))))]))))
;; "B3" -> its row and column from 0, or #f. No file has more than 1,048,576 rows and 16,384 columns.
(define (place-of name)
  (define m (regexp-match #px"^([A-Za-z]{1,3})([1-9][0-9]{0,6})$" (string-trim name)))
  (define p (and m (cons (sub1 (string->number (third m))) (letters->column (string-upcase (second m))))))
  (and p (< (car p) 1048576) (< (cdr p) 16384) p))
