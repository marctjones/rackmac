#lang rackmac/part
;; The Table menu of a .docx document: a new table, its rows and columns, and merged cells (table-changes.rkt).
(require racket/list rackmac/documents rackmac/shell rackmac/text "format.rkt" "table-changes.rkt" "tracked.rkt" "typing.rkt")
(provide add-table-commands!)

;; new?: whether there are commands for a new table and for merging cells.
(define (add-table-commands! here #:new? [new? #t])
  (register! 'menu 'wordprocessor-table (menu-title "T&able" 28) #:scope here)
  ;; tracked: what makes the change while changes are tracked, and takes who makes it and when too
  (define (add! name title help label change tracked group order)
    (add-command! here name title help
                  (lambda (ctx)
                    (define-values (document selection) (values (context-value ctx) (context-selection ctx)))
                    (when (tracking? document) (need-record! document))
                    (commit-structure! ctx label
                      (if (tracking? document) (tracked document selection (stamp ctx)) (change document selection))))
                  #f group order #:menu 'wordprocessor-table))
  (when new?
    (add-command! here 'wordprocessor-insert-table "Insert &Table\u2026" "Puts a new, empty table by the paragraph that the caret is in." insert-table! #f 10 10 #:menu 'wordprocessor-table
                  #:arguments (list (make-argument 'columns number-type #:prompt "Number of columns" #:default (lambda (_ctx) 3))
                                    (make-argument 'rows number-type #:prompt "Number of rows" #:default (lambda (_ctx) 3)))))
  (add! 'wordprocessor-row-above "Insert Row &Above" "Puts an empty row above this one." "Insert Row" (lambda (d s) (row-inserted d s #f)) (lambda (d s state) (row-inserted d s #f state)) 20 10)
  (add! 'wordprocessor-row-below "Insert Row &Below" "Puts an empty row below this one." "Insert Row" (lambda (d s) (row-inserted d s #t)) (lambda (d s state) (row-inserted d s #t state)) 20 20)
  (add! 'wordprocessor-column-left "Insert Column &Left" "Puts an empty column left of this one." "Insert Column" (lambda (d s) (column-inserted d s #f)) (lambda (d s state) (column-inserted d s #f state)) 20 30)
  (add! 'wordprocessor-column-right "Insert Column &Right" "Puts an empty column right of this one." "Insert Column" (lambda (d s) (column-inserted d s #t)) (lambda (d s state) (column-inserted d s #t state)) 20 40)
  (add! 'wordprocessor-delete-row "Delete Ro&w" "Takes away the selected rows, with what is in them." "Delete Row" rows-deleted rows-struck 30 10)
  (add! 'wordprocessor-delete-column "Delete &Column" "Takes away the selected columns, with what is in them." "Delete Column" columns-deleted columns-struck 30 20)
  (add! 'wordprocessor-delete-table "&Delete Table" "Takes away the table that the caret is in, with what is in it." "Delete Table" table-deleted table-struck 30 30)
  (when new?
    (define (not-tracked _document _selection _state) (error "Merging and splitting cells cannot be tracked. Turn off Track Changes to do it."))
    (add! 'wordprocessor-merge-cells "&Merge Cells" "Makes one cell of the selected ones, with the words of all of them." "Merge Cells" cells-merged not-tracked 40 10)
    (add! 'wordprocessor-split-cell "&Split Merged Cell" "Makes a merged cell several cells again. Its words stay in the first." "Split Merged Cell" cell-split not-tracked 40 20)))

(define-values (most-columns most-rows) (values 63 500))      ; 63 is what Word can have
(define (insert-table! ctx columns rows)
  (define (count n most what) (unless (and (exact-integer? n) (<= 1 n most)) (error (format "A new table can have 1 to ~a ~a." most what))))
  (count columns most-columns "columns")
  (count rows most-rows "rows")
  (define document (context-value ctx))
  (when (tracking? document) (need-record! document))
  (define at (first (context-selection ctx)))
  (when (and (< at (rope-length (document-text document))) (table-here? document at)) (error "A table cannot be put in a table here."))
  ;; below the last paragraph is still that one
  (define end (or (paragraph-end document at) (and (> at 0) (paragraph-end document (sub1 at)))))
  (unless (changeable? document end) (error "A table cannot be put here."))
  (define text (document-text document))
  (define start (rope-line->offset text (rope-offset->line text (first (breaks-of document end)))))
  (commit-structure! ctx "Insert Table" (table-inserted document start end (= at start) rows columns (and (tracking? document) (stamp ctx)))))
