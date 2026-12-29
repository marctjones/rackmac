#lang racket/base
;; What a grid asks of a part is asked of it once: `kept-while` and `cell-by-block` (blocks.rkt).
(require "../../rackmac-shell/tests/isolated.rkt" rackunit racket/match
         (only-in "../../rally/rally/main.rkt" call-now signal-set!)
         (only-in "../../rally/rally/grid.rkt" grid-source-cell grid-source-column-label grid-source-presents grid-source-rows)
         "../../rackmac-kernel/main.rkt" "../../rackmac-shell/tests/support.rkt")
(start-shell!)

;; The part's grid says for a cell the signal's value, the row and the column, and counts how often it is asked for one.
(define part
  (load-approved!
   (part-folder 'counted-cells '((needs (view elements))) '(require rackmac/elements) '(provide start)
                '(define said (signal "a"))
                '(define asked 0)
                '(define row-asked 0)
                '(define source
                   (grid-source #:revision said
                                #:rows (kept-while said (lambda (its) (set! row-asked (add1 row-asked)) (string-length its)))
                                #:columns (lambda () 1000)
                                #:column-label (kept-while said (lambda (its c) (format "~a~a" its c)))
                                #:cell (cell-by-block said (lambda (its r c)
                                                             (set! asked (add1 asked))
                                                             (when (= r 500) (error "no such row"))
                                                             (format "~a ~a ~a" its r c)))
                                #:presents (cell-by-block said (lambda (_its _r _c) (lambda () (error "of the part"))))))
                '(define (start grants) (list said source (lambda () (list asked row-asked)))))))
(match-define (list said source counted) (part-started part))
(define (cell r c) (call-now (lambda () (grid-source-cell source r c))))

(test-case "each cell gives what the part says of it, and the part is asked for a block at once"
  (for* ([r (in-list '(0 7 8 100))] [c (in-list '(0 3 4 50))]) (check-equal? (cell r c) (format "a ~a ~a" r c)))
  (define before (car (counted)))
  (for* ([r (in-range 8)] [c (in-range 4)]) (check-equal? (cell r c) (format "a ~a ~a" r c)))
  (check-equal? (car (counted)) before "nothing in a block that was read is asked again"))

(test-case "what is asked for no cell is kept too, for each argument"
  (check-equal? (for/list ([_ 5]) (call-now (lambda () (grid-source-rows source)))) '(1 1 1 1 1))
  (check-equal? (cadr (counted)) 1)
  (check-equal? (for/list ([c '(0 1 0)]) (call-now (lambda () (grid-source-column-label source c)))) '("a0" "a1" "a0")))

(test-case "another value of the signal is asked about anew"
  (call-now (lambda () (signal-set! said "long")))
  (check-equal? (cell 7 3) "long 7 3")
  (check-equal? (call-now (lambda () (grid-source-rows source))) 4)
  (check-equal? (call-now (lambda () (grid-source-column-label source 0))) "long0"))

(test-case "one that fails gives nothing, and is counted as the part's; the others go on"
  (check-exn #rx"no such row" (lambda () (cell 500 0)))
  (check-equal? (cell 0 0) "long 0 0"))

(test-case "a procedure that a cell gives still runs as the part"
  (define given (call-now (lambda () (grid-source-presents source 0 0))))
  (check-true (procedure? given))
  (check-exn exn:fail:kernel? (lambda () (call-now given))))

(test-case "a part that has ended is not asked"
  (void (cell 0 0))
  (end-part! part)
  (check-exn exn:fail? (lambda () (cell 900 0))))
