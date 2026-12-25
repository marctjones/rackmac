#lang racket/base
;; What a person does to a sheet, as data: the same for a CSV text and a sheet of a workbook. Rows and columns are the file's, from 0, and count the
;; hidden ones; those of a change that follows another in an all are those after it.
(require racket/contract/base racket/list racket/match (only-in racket/string non-empty-string?) (only-in "file-filter.rkt" key/c))
(define index/c exact-nonnegative-integer?)
(define range/c (cons/c index/c index/c))      ; the first and the last
;; A bold one or not; a fill, "#rrggbb" or none; the code of a number format; the side that it stands at; whether long words go on in more lines;
;; or one decimal more or less, and how many a number without a format of its own shows now.
(define looks/c (or/c (list/c 'bold boolean?) (list/c 'fill (or/c #f #px"^#[0-9a-fA-F]{6}$")) (list/c 'format string?) (list/c 'align (or/c 'left 'center 'right)) (list/c 'wrap boolean?) (list/c 'decimals (or/c 1 -1) index/c)))
(define change/c
  (or/c (list/c 'cells (listof (list/c index/c index/c string?)))                ; row column what is typed; "" empties a cell
        (list/c 'copies (listof (list/c index/c index/c index/c index/c)))       ; row column, and the row and column of the cell that is copied there
        (list/c 'insert-rows index/c exact-positive-integer?)                    ; before a row, how many
        (list/c 'delete-rows (non-empty-listof range/c))                         ; in order, and apart
        (list/c 'insert-columns index/c exact-positive-integer?)
        (list/c 'delete-columns index/c index/c)                                 ; the first and the last
        ;; from a row on, the rows that stand there now in their new order; and of which columns, from the first to the last or with #f to the end.
        ;; A CSV text moves whole rows
        (list/c 'order-rows index/c (vectorof index/c #:flat? #t) index/c (or/c #f index/c))
        (list/c 'move-columns index/c index/c index/c)                           ; the first and the last, and before which they go
        ;; a workbook only: the look of all cells of some ranges, each its top left bottom right; and a new sheet at the end, whatever sheet the change is for
        (list/c 'look (non-empty-listof (list/c index/c index/c index/c index/c)) looks/c)
        (list/c 'add-sheet string?)
        (list/c 'rename-sheet string?)                                           ; the sheet that the change is for
        (list/c 'delete-sheet)
        (list/c 'copy-sheet string?)                                             ; the name of the copy, which stands after it
        (list/c 'move-sheet (or/c -1 1))                                         ; past the next sheet that shows, to the left or to the right
        (list/c 'widths (non-empty-listof (cons/c index/c (>/c 0))))             ; a workbook only: columns and their widths in pixels
        ;; a workbook only, too: a chart of some rows, the first and the last. The row of the headings or #f, the column of the words along the axis or #f,
        ;; and the columns of the numbers; and a chart taken away, by its id
        (list/c 'add-chart (or/c 'column 'bar 'line 'pie) (or/c #f index/c) range/c (or/c #f index/c) (non-empty-listof index/c))
        (list/c 'delete-chart index/c)
        (list/c 'freeze index/c)                                                 ; a workbook only: how many rows stay at the top
        (list/c 'merge (list/c index/c index/c index/c index/c))                 ; a workbook only: top left bottom right become one cell
        (list/c 'unmerge (list/c index/c index/c index/c index/c))               ; all merged cells there
        (list/c 'hide-rows (non-empty-listof range/c))                           ; a workbook only
        (list/c 'hide-columns (non-empty-listof range/c))
        ;; a workbook only: the filter of the file, of an Excel table or with #f of the sheet: top left bottom right, the first row being the headings', and for
        ;; each column that has one the keys of the cells that show (file-filter.rkt)
        (list/c 'filter (or/c #f string?) index/c index/c index/c index/c (listof (cons/c index/c (listof key/c))))
        (list/c 'show-hidden)                                                    ; all rows and columns of the sheet
        (list/c 'comment index/c index/c string? non-empty-string? string?)      ; a workbook only: row column, who says what, and when, as 2026-12-24T09:30:00.00
        (list/c 'delete-comment index/c index/c)                                 ; a workbook only: all that is said at a cell
        (list/c 'on string? (recursive-contract change/c #:flat))                ; a workbook only: a change of the sheet of this name, whatever sheet the whole is for
        (cons/c 'all (listof (recursive-contract change/c #:flat)))))            ; one after the other
(provide
 change/c looks/c
 (contract-out
  [ranges-of (-> (listof index/c) (listof range/c))]                             ; numbers in any order, as ranges in order and apart
  [columns-moved (-> index/c index/c index/c index/c (vectorof index/c))]))      ; how many there are, first, last, before -> which stands at each place now

(define (ranges-of numbers)
  (for/fold ([done '()] #:result (reverse done)) ([n (in-list (sort numbers <))])
    (match done
      [(cons (cons _ (== n)) _) done]
      [(cons (cons first (== (sub1 n))) before) (cons (cons first n) before)]
      [_ (cons (cons n n) done)])))

(define (columns-moved count first last before)
  (define moving (range first (add1 last)))
  (define (staying from to) (for/list ([c (in-range from to)] #:unless (<= first c last)) c))
  (list->vector (append (staying 0 before) moving (staying before count))))
