#lang rackmac/part
;; What a person does to a table: the Table menu, and what the Edit menu has more for one. Every change is made by change-sheet or by commit!, as one step
;; of undo. What needs the table itself, such as its filter, the pane does while it has the keyboard (table.rkt).
(require racket/list rackmac/documents rackmac/sheets rackmac/shell)
(provide add-sheet-commands!)

;; commit!: (ctx name change label) makes a change of the sheet of that name in the document.
(define (add-sheet-commands! here commit!)
  ;; what is typed, cleared or pasted in the table
  (register! 'command 'change-sheet
             (make-command 'change-sheet (lambda (ctx change label) (commit! ctx (car change) (cadr change) label)) #:title "Change Cells" #:help "Changes the table as it was typed or pasted."
                           #:arguments (list (make-argument 'change value-type) (make-argument 'label string-type)))
             #:scope here)
  (register! 'menu 'sheet-table (menu-title "T&able" 27) #:scope here)

  ;; change: (sheet area) -> a change, or #f for nothing to do
  (define (add! name title help label change menu group order #:keys [keys #f])
    (define (run ctx)
      (define chosen (selection-in (context-subject ctx)))
      (define made (change (selection-sheet chosen) (selection-area chosen) (selection-active chosen)))
      (when made (commit! ctx (sheet-name (selection-sheet chosen)) made label)))
    (add-command! name title help run menu group order keys))
  (define (add-command! name title help run menu group order keys)
    (register! 'command name (make-command name run #:title title #:help help #:applies (lambda (ctx) (and (selection-in (context-subject ctx)) #t))) #:scope here)
    (register! 'menu-item name (menu-item name menu group order) #:scope here)
    (when keys (register! 'key-binding (key-chord keys) (invocation-template name '()) #:scope here)))
  ;; the pane has its own way of doing these
  (define (add-of-pane! name title help menu group order #:keys [keys #f])
    (add-command! name title help (lambda (_ctx) (error "Click in the table first.")) menu group order keys))

  (add! 'sheet-fill-down "Fill &Down" "Copies the first selected row into the ones below it." "Fill Down" (lambda (s a _) (filled s a 'down)) 'edit 40 10 #:keys "Mod+D")
  (add! 'sheet-fill-right "Fill Ri&ght" "Copies the first selected column into the ones to its right." "Fill Right" (lambda (s a _) (filled s a 'right)) 'edit 40 20 #:keys "Mod+R")
  (add! 'sheet-clear "Clear Co&ntents" "Empties the selected cells." "Clear" (lambda (s a _) (cleared s a)) 'edit 40 30)

  (add! 'sheet-row-above "Insert Row &Above" "Puts as many empty rows above the selected ones." "Insert Row" (lambda (s a _) (rows-inserted s a #f)) 'sheet-table 10 10)
  (add! 'sheet-row-below "Insert Row &Below" "Puts as many empty rows below the selected ones." "Insert Row" (lambda (s a _) (rows-inserted s a #t)) 'sheet-table 10 20)
  (add! 'sheet-column-left "Insert Column &Left" "Puts as many empty columns left of the selected ones." "Insert Column" (lambda (s a _) (columns-inserted s a #f)) 'sheet-table 10 30)
  (add! 'sheet-column-right "Insert Column &Right" "Puts as many empty columns right of the selected ones." "Insert Column" (lambda (s a _) (columns-inserted s a #t)) 'sheet-table 10 40)
  (add! 'sheet-delete-rows "Delete Ro&ws" "Takes away the selected rows, with what is in them." "Delete Rows" (lambda (s a _) (rows-deleted s a)) 'sheet-table 20 10)
  (add! 'sheet-delete-columns "Delete &Columns" "Takes away the selected columns, with what is in them." "Delete Columns" (lambda (s a _) (columns-deleted s a)) 'sheet-table 20 20)

  (add! 'sheet-sort-up "&Sort A to Z" "Puts the rows in order by the chosen column, the smallest first." "Sort" (sort-by #f) 'sheet-table 30 10)
  (add! 'sheet-sort-down "Sort &Z to A" "Puts the rows in order by the chosen column, the largest first." "Sort" (sort-by #t) 'sheet-table 30 20)
  (add-of-pane! 'sheet-sort "Sort by Se&veral Columns\u2026" "Puts the rows in order by one column, and then by others." 'sheet-table 30 30)
  (add-of-pane! 'sheet-filter "&Filter\u2026" "Shows only the rows that meet conditions." 'sheet-table 40 10)
  (add-of-pane! 'sheet-clear-filter "Clear F&ilter" "Shows all rows again." 'sheet-table 40 20)
  (add-of-pane! 'sheet-repeated-rows "Remove D&uplicate Rows" "Takes away the rows that are the same as one above them, and says how many." 'sheet-table 50 10)
  (add-of-pane! 'sheet-split "Spli&t Column\u2026" "Puts the pieces of each text in the chosen column into columns of their own." 'sheet-table 50 20)
  (add! 'sheet-merge "&Join Columns" "Puts the texts of the selected columns into the first of them, with a space between them." "Join Columns" (lambda (s a _) (columns-merged s a " ")) 'sheet-table 50 30)

  (for ([name (in-list '(sheet-row-above sheet-row-below sheet-column-left sheet-column-right sheet-delete-rows sheet-delete-columns sheet-clear sheet-sort-up sheet-sort-down))]
        [place (in-naturals)])
    (register! 'menu-item (string->symbol (format "~a-here" name)) (menu-item name 'context (+ 30 (quotient place 2)) place) #:scope here))
  (register! 'toolbar-item 'sheet-sort-up (toolbar-item 'sheet-sort-up 'arrow-sort 30 10) #:scope here)
  (register! 'toolbar-item 'sheet-filter (toolbar-item 'sheet-filter 'filter 30 20) #:scope here))

(define ((sort-by down?) s a active)
  (define-values (rows _headings?) (rows-to-order s a active))
  (sorted s rows (list (cons (cdr active) down?))))
