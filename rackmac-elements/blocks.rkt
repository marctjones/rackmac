#lang racket/base
;; What a grid asks of a part again and again, asked of the part once. Each call into a part costs more than what most of these answers take (its
;; limits, its clock, its settings), and for a page of a sheet the grid asks thousands of times: how many rows there are, and each cell's text, place and look.
(require racket/contract/base (only-in "../rally/rally/main.rkt" signal-peek signal?) "handed.rkt")
(provide (contract-out
          ;; For the #:rows, #:columns, #:row-label, #:column-label and #:merges of a grid-source: proc is given the signal's value, and the row, column or
          ;; range where there is one. What it gives is kept while the signal has that value.
          [kept-while (-> signal? (or/c (procedure-arity-includes/c 1) (procedure-arity-includes/c 2)) procedure?)]
          ;; For its #:cell, #:align, #:editable? and #:cell-style: the same with the value, a row and a column. The part is asked for a block of cells at a
          ;; time, so also for some beside those that show, and past the last row or column.
          [cell-by-block (-> signal? (procedure-arity-includes/c 3) procedure?)]))

(define-values (block-rows block-columns) (values 8 4))
(define-values (most-blocks most-answers) (values 256 4096))

;; (answer-for key ask) -> what ask gave for this key and the signal's value, when it was first wanted since the signal has that value.
(define (answers-while revision most)
  (define answers (make-hash))
  (define now #f)                     ; a box with the value that they were given for
  (lambda (key ask)
    (define its (signal-peek revision))
    (unless (and now (eq? (unbox now) its))
      (hash-clear! answers)
      (set! now (box its)))
    (hash-ref answers key
              (lambda ()
                (define answer (ask its))
                (when (>= (hash-count answers) most) (hash-clear! answers))
                (hash-set! answers key answer)
                answer))))

(define (kept-while revision proc)
  (define answer-for (answers-while revision most-answers))
  (define ask (hand proc))
  (rallys-keeper
   (if (procedure-arity-includes? proc 1)
       (lambda () (answer-for #f ask))
       (lambda (x) (answer-for x (lambda (its) (ask its x)))))))

(define (cell-by-block revision proc)
  (define block-for (answers-while revision most-blocks))
  ;; It runs as the part, and gives a list, so that what is in it is handed over on the way out.
  (define read
    (hand (lambda (its top left)
            (for*/list ([r (in-range top (+ top block-rows))] [c (in-range left (+ left block-columns))]) (proc its r c)))))
  (rallys-keeper
   (lambda (r c)
     (define-values (row in-row) (quotient/remainder r block-rows))
     (define-values (column in-column) (quotient/remainder c block-columns))
     (define block (block-for (cons row column) (lambda (its) (list->vector (read its (* row block-rows) (* column block-columns))))))
     (vector-ref block (+ (* in-row block-columns) in-column)))))
