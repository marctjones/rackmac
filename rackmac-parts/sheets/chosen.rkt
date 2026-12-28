#lang rackmac/part
;; The cells that are selected in a table: what Copy and the menus take of them.
(require rackmac/elements rackmac/sheets rackmac/shell)
(provide cells-chosen chosen-cells selection-in selection-sheet selection-area selection-active selection-text selection-html)

;; active: the cell that has the ring, as (row . column).
(struct selected-cells (sheet area active))
(define-values (selection-sheet selection-area selection-active) (values selected-cells-sheet selected-cells-area selected-cells-active))

;; What is selected in a sheet's grid, or #f.
(define (cells-chosen s grid)
  (define range (grid-view-selected-range grid))
  (and range (selected-cells s (area (grid-range-top range) (grid-range-left range) (grid-range-bottom range) (grid-range-right range)) (grid-view-active-cell grid))))
(define (selection-text x) (area-text (selected-cells-sheet x) (selected-cells-area x)))
(define (selection-html x) (area-html (selected-cells-sheet x) (selected-cells-area x)))

;; For the window. Its text is made only when somebody wants it, such as Copy.
(define (chosen-cells x)
  (chosen-value (lambda () (area-name (selected-cells-sheet x) (selected-cells-area x))) (lambda () (selection-text x)) x))
;; Those that a command is run on, or #f.
(define (selection-in ctx) (chosen-value-in ctx selected-cells?))
