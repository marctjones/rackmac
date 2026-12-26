#lang racket/base
;; What rows and columns put in and taken away make of a table with merged cells, worked out from a grid of letters alone, to hold the word processor's
;; tables against. A letter stands for a cell, in each place that it covers; _ is an empty cell, and - a place where the row has none.
(require racket/list (only-in "../../rackmac-kernel/part/text.rkt" document-text rope->string text-table-at text-table-cell-break text-table-cell-from text-table-cell-properties text-table-cell-ref text-table-column-count
                               text-table-rows))
(provide grid-of grid-after line-commands letters-of letter-place)

;; That of the first table of a document, whose cells begin with their letters.
(define (grid-of document)
  (define text (rope->string (document-text document)))
  (define t (for/or ([i (in-range (string-length text))]) (text-table-at document i)))
  (for/list ([row (in-range (length (text-table-rows t)))])
    (for/list ([column (in-range (text-table-column-count t))])
      (define cell (text-table-cell-ref t row column))
      (cond [(eq? (hash-ref (text-table-cell-properties cell) 'word-no-cell #f) 'none) '-]
            [(= (text-table-cell-from cell) (text-table-cell-break cell)) '_]
            [else (string->symbol (substring text (text-table-cell-from cell) (add1 (text-table-cell-from cell))))]))))

(define (letter? v) (not (memq v '(_ -))))
(define (letters-of grid) (remove-duplicates (filter letter? (append* grid))))
;; Where the line begins that is this letter and nothing else.
(define (letter-place text letter) (caar (regexp-match-positions (format "\n~a\n" letter) (string-append "\n" text))))

;; A new line before line k is like line n beside it: a cell on both sides goes through it.
(define (with-line grid k n)
  (define new
    (for/list ([like (in-list (list-ref grid n))] [i (in-naturals)])
      (define before (and (< 0 k (length grid)) (list-ref (list-ref grid (sub1 k)) i)))
      (cond [(and before (letter? before) (eq? before (list-ref (list-ref grid k) i))) before] [(eq? like '-) '-] [else '_])))
  (append (take grid k) (list new) (drop grid k)))
(define (turned grid) (apply map list grid))

;; What the command makes of the grid when the caret is in the cell of this letter.
(define (grid-after grid command letter)
  (define its (for/list ([line (in-list grid)] [i (in-naturals)] #:when (memq letter line)) i))
  (case command
    [(wordprocessor-row-above) (with-line grid (first its) (first its))]
    [(wordprocessor-row-below) (with-line grid (add1 (last its)) (last its))]
    [(wordprocessor-delete-row) (for/list ([line (in-list grid)] [i (in-naturals)] #:unless (memv i its)) line)]
    [else (turned (grid-after (turned grid) (cdr (assq command as-rows)) letter))]))
(define as-rows '((wordprocessor-column-left . wordprocessor-row-above) (wordprocessor-column-right . wordprocessor-row-below) (wordprocessor-delete-column . wordprocessor-delete-row)))
(define line-commands (append (map cdr as-rows) (map car as-rows)))
