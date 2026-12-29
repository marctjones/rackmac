#lang rackmac/part
;; What a person does to a table: the Table menu, and what the Edit menu has more for one. Every change is made by change-sheet or by commit!, as one step
;; of undo. What needs the table itself, such as its filter, the pane does while it has the keyboard (table.rkt).
(require racket/list racket/string rackmac/documents rackmac/old-office rackmac/sheets rackmac/shell "chosen.rkt")
(provide add-sheet-commands! add-workbook-commands! add-reading-commands! add-save-as-csv! add-search! add-words! open-xlsx!)

;; commit!: (ctx name change label) makes a change of the sheet of that name in the document. kinds?: whether a person can say what the texts of a column
;; are, as in a CSV file, where nothing else says it.
(define (add-sheet-commands! here commit! #:kinds? [kinds? #f])
  ;; what is typed, cleared or pasted in the table
  (register! 'command 'change-sheet
             (make-command 'change-sheet (lambda (ctx change label) (commit! ctx (car change) (cadr change) label)) #:title "Change Cells" #:help "Changes the table as it was typed or pasted."
                           #:arguments (list (make-argument 'change value-type) (make-argument 'label string-type)))
             #:scope here)
  (add-reading-commands! here)

  ;; change: (sheet area) -> a change, or #f for nothing to do
  (define (add! name title help label change menu group order #:keys [keys #f])
    (define (run ctx)
      (define chosen (selection-in ctx))
      (define made (change (selection-sheet chosen) (selection-area chosen) (selection-active chosen)))
      (when made (commit! ctx (sheet-name (selection-sheet chosen)) made label)))
    (add-command! name title help run menu group order keys))
  (define (add-command! name title help run menu group order keys)
    (register! 'command name (make-command name run #:title title #:help help #:applies (lambda (ctx) (and (selection-in ctx) #t))) #:scope here)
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
  (add-of-pane! 'sheet-repeated-rows "Remove D&uplicate Rows" "Takes away the rows that are the same as one above them, and says how many." 'sheet-table 50 10)
  (add-of-pane! 'sheet-split "Spli&t Column\u2026" "Puts the pieces of each text in the chosen column into columns of their own." 'sheet-table 50 20)
  (when kinds?
    (add-of-pane! 'sheet-kind "&Kind of Column\u2026" "Says whether the chosen column has text, numbers or dates, for sorting and the filter." 'sheet-table 50 40))
  (add! 'sheet-merge "&Join Columns" "Puts the texts of the selected columns into the first of them, with a space between them." "Join Columns" (lambda (s a _) (columns-merged s a " ")) 'sheet-table 50 30)

  (for ([name (in-list '(sheet-row-above sheet-row-below sheet-column-left sheet-column-right sheet-delete-rows sheet-delete-columns sheet-clear sheet-sort-up sheet-sort-down))]
        [place (in-naturals)])
    (register! 'menu-item (string->symbol (format "~a-here" name)) (menu-item name 'context (+ 30 (quotient place 2)) place) #:scope here))
  (register! 'toolbar-item 'sheet-sort-up (toolbar-item 'sheet-sort-up 'arrow-sort 30 10) #:scope here))

;; sheets-of: gives the sheets of a document's value, or #f while they are still to be read.
(define (add-search! here name sheets-of)
  (register! 'searched-places name
             (lambda (record look!)
               (define sheets (sheets-of (document-record-value record)))
               (and sheets (sheets-look-through sheets look!) #t))
             #:scope here #:doc "The cells of the tables."))

;; read: gives the sheets of a document's value, however long it takes, or a string that says why there are none.
(define (add-words! here name read)
  (register! 'words-to-read name (lambda (record) (let ([sheets (read (document-record-value record))]) (and (list? sheets) (sheets-in-words sheets)))) #:scope here #:doc "All cells, by name."))

;; What changes nothing, so a table that can only be read has it too: the filter, and saving the rows that it shows.
(define (add-reading-commands! here)
  (define (chosen? ctx) (and (selection-in ctx) #t))
  (define (add! name title help run order #:arguments [arguments '()])
    (register! 'command name (make-command name run #:title title #:help help #:arguments arguments #:applies chosen?) #:scope here)
    (register! 'menu-item name (menu-item name 'sheet-table 40 order) #:scope here))
  (define (of-pane _ctx) (error "Click in the table first."))      ; the pane has its own way of doing these
  (register! 'menu 'sheet-table (menu-title "T&able" 27) #:scope here)
  (add! 'sheet-filter "&Filter\u2026" "Shows only the rows that meet conditions." of-pane 10)
  (add! 'sheet-clear-filter "Clear F&ilter" "Shows all rows again." of-pane 20)
  (add! 'sheet-save-shown "Save S&hown Rows As\u2026" "Saves the rows that the filter shows as a new CSV file."
        (lambda (ctx file) (file-write! file (sheet->csv-bytes (selection-sheet (selection-in ctx))))) 30
        #:arguments (list (make-argument 'file file-to-write-type)))
  (register! 'toolbar-item 'sheet-filter (toolbar-item 'sheet-filter 'filter 30 20) #:scope here))

;; sheets-of: a document's value -> its sheets, or #f while they are still to be read.
(define (add-save-as-csv! here sheets-of)
  (register! 'command 'sheet-save-csv
             (make-command 'sheet-save-csv
                           (lambda (ctx file)
                             (define made (sheet->csv (or (sheets-of (context-value ctx)) (error "The file is still being read.")) (sheet-name (selection-sheet (selection-in ctx)))))
                             (when (string? made) (error made))
                             (file-write! file (first made))
                             (tell-what-is-left! (second made)))
                           #:title "Save Sheet as CS&V\u2026" #:help "Saves the values of this sheet as a new CSV file, and says what such a file cannot have."
                           #:arguments (list (make-argument 'file file-to-write-type)) #:applies (lambda (ctx) (and (selection-in ctx) #t)))
             #:scope here)
  (register! 'menu-item 'sheet-save-csv (menu-item 'sheet-save-csv 'sheet-table 40 40) #:scope here))

;; Opens a new .xlsx file, as csv->xlsx and sheets->xlsx give one, beside the one that it is from.
(define (open-xlsx! ctx made)
  (when (string? made) (error made))
  (run-named-command 'open-copy ctx (copy-name ctx ".xlsx") (first made))
  (tell-what-is-left! (second made)))
;; words: "" for nothing.
(define (tell-what-is-left! words) (unless (string=? words "") (tell-person! words)))

;; What only a workbook has: looks, and more sheets.
(define (add-workbook-commands! here commit!)
  (register! 'menu 'sheet-format (menu-title "F&ormat" 25) #:scope here)
  ;; the pane has the bar for it
  (register! 'command 'sheet-filter-values
             (make-command 'sheet-filter-values (lambda (_ctx) (error "Click in the table first.")) #:title "Filter by &Values\u2026"
                           #:help "Shows only the rows with the values that you choose. The file keeps this filter, so Excel has it too." #:applies (lambda (ctx) (and (selection-in ctx) #t)))
             #:scope here)
  (register! 'menu-item 'sheet-filter-values (menu-item 'sheet-filter-values 'sheet-table 40 5) #:scope here)
  (define (add! name title help run applies menu group order #:keys [keys #f] #:arguments [arguments '()])
    (register! 'command name (make-command name run #:title title #:help help #:arguments arguments #:applies applies) #:scope here)
    (register! 'menu-item name (menu-item name menu group order) #:scope here)
    (when keys (register! 'key-binding (key-chord keys) (invocation-template name '()) #:scope here)))
  (define (add-look! name title help label its group order #:keys [keys #f])      ; its: of the sheet and the chosen cell
    (define (run ctx)
      (define chosen (selection-in ctx))
      (define s (selection-sheet chosen))
      (commit! ctx (sheet-name s) (with-look s (selection-area chosen) (its s (selection-active chosen))) label))
    (add! name title help run (lambda (ctx) (and (selection-in ctx) #t)) 'sheet-format group order #:keys keys))
  (define ((always . its) _s _active) its)
  (add-look! 'sheet-bold "&Bold" "Makes the selected cells bold, or no longer bold." "Bold" (lambda (s at) (list 'bold (not (sheet-cell-bold? s (car at) (cdr at))))) 10 10 #:keys "Mod+B")
  (add-look! 'sheet-fill-yellow "Fill &Yellow" "Puts yellow behind the selected cells." "Fill Yellow" (always 'fill "#fff2a8") 20 10)
  (add-look! 'sheet-fill-green "Fill &Green" "Puts green behind the selected cells." "Fill Green" (always 'fill "#c6e7c8") 20 20)
  (add-look! 'sheet-fill-red "Fill &Red" "Puts red behind the selected cells." "Fill Red" (always 'fill "#f6c7c3") 20 30)
  (add-look! 'sheet-fill-none "&No Fill" "Takes the color behind the selected cells away." "No Fill" (always 'fill #f) 20 40)
  (add-look! 'sheet-as-number "Show as N&umber" "Shows the numbers as 1,234.50." "Number Format" (always 'format "#,##0.00") 30 10)
  (add-look! 'sheet-as-money "Show as &Dollars" "Shows the numbers as $1,234.50." "Number Format" (always 'format "\"$\"#,##0.00") 30 20)
  (add-look! 'sheet-as-percent "Show as &Percent" "Shows 0.15 as 15%." "Number Format" (always 'format "0%") 30 30)
  (add-look! 'sheet-as-date "Show as D&ate" "Shows the numbers of days as dates, such as 2026-12-24." "Number Format" (always 'format "yyyy-mm-dd") 30 40)
  (add-look! 'sheet-as-general "Show as It &Is" "Shows the numbers without a format." "Number Format" (always 'format "General") 30 50)
  (register! 'toolbar-item 'sheet-bold (toolbar-item 'sheet-bold 'text-bold 30 5) #:scope here)
  (add-look! 'sheet-align-left "Align &Left" "Puts what the selected cells show at the left." "Align" (always 'align 'left) 40 10)
  (add-look! 'sheet-align-center "Align &Center" "Puts what the selected cells show in the middle." "Align" (always 'align 'center) 40 20)
  (add-look! 'sheet-align-right "Align Rig&ht" "Puts what the selected cells show at the right." "Align" (always 'align 'right) 40 30)
  (add-look! 'sheet-wrap "&Wrap Text" "Shows long texts of the selected cells in more lines, or again in one." "Wrap Text" (lambda (s at) (list 'wrap (not (sheet-cell-wraps? s (car at) (cdr at))))) 40 40)
  (define ((decimals by) s at) (list 'decimals by (sheet-cell-decimals s (car at) (cdr at))))
  (add-look! 'sheet-more-decimals "&More Decimals" "Shows one more digit after the decimal point." "Decimals" (decimals 1) 30 60)
  (add-look! 'sheet-fewer-decimals "&Fewer Decimals" "Shows one digit less after the decimal point. The number stays as it is." "Decimals" (decimals -1) 30 70)
  (add! 'sheet-sum "Insert Su&m" "Adds up the numbers above the chosen cell, or left of it, or the selected ones."
        (lambda (ctx)
          (define chosen (selection-in ctx))
          (define s (selection-sheet chosen))
          (define change (summed s (selection-area chosen) (selection-active chosen)))
          (unless change (error "Click in the empty cell below some numbers, or right of them."))
          (commit! ctx (sheet-name s) change "Insert Sum"))
        (lambda (ctx) (and (selection-in ctx) #t)) 'sheet-table 50 5)
  (add! 'sheet-new "&New Sheet\u2026" "Adds an empty sheet after the others."
        (lambda (ctx name) (commit! ctx "" (list 'add-sheet name) "New Sheet")) (lambda (_ctx) #t) 'sheet-sheets 10 10
        #:arguments (list (make-argument 'name string-type #:prompt "Name of the sheet")))

  (define (chosen? ctx) (and (selection-in ctx) #t))
  (define (its-sheet ctx) (sheet-name (selection-sheet (selection-in ctx))))
  (add! 'sheet-rename "&Rename Sheet\u2026" "Gives the sheet another name, in the formulas that use it too."
        (lambda (ctx name) (commit! ctx (its-sheet ctx) (list 'rename-sheet name) "Rename Sheet")) chosen? 'sheet-sheets 10 20
        #:arguments (list (make-argument 'name string-type #:prompt "New name of the sheet")))
  (add! 'sheet-delete "&Delete Sheet" "Takes the sheet away, with all that is on it." (lambda (ctx) (commit! ctx (its-sheet ctx) '(delete-sheet) "Delete Sheet")) chosen? 'sheet-sheets 10 50)

  (add! 'sheet-freeze "&Freeze Headings" "Keeps the rows down to the table's headings in view while the rest scrolls, or lets them scroll again."
        (lambda (ctx)
          (define chosen (selection-in ctx))
          (define s (selection-sheet chosen))
          (define where (table-at s (car (selection-active chosen)) (cdr (selection-active chosen))))
          (define count (cond [(positive? (sheet-frozen-rows s)) 0]
                              [(and (has-headings? s where) (< (row-number s (area-top where)) most-frozen)) (add1 (row-number s (area-top where)))]
                              [else 1]))
          (commit! ctx (sheet-name s) (list 'freeze count) (if (zero? count) "Unfreeze Headings" "Freeze Headings")))
        chosen? 'sheet-sheets 20 40)

  (add! 'sheet-copy "C&opy Sheet\u2026" "Puts a second sheet like this one after it, with its charts and comments."
        (lambda (ctx name) (commit! ctx (its-sheet ctx) (list 'copy-sheet name) "Copy Sheet")) chosen? 'sheet-sheets 10 25
        #:arguments (list (make-argument 'name string-type #:prompt "Name of the copy" #:default (lambda (ctx) (name-of-copy (its-sheet ctx))))))

  ;; the values that the file allows in the chosen cell, as they show
  (define (listed ctx)
    (define chosen (selection-in ctx))
    (if chosen (map car (sheet-cell-choices (selection-sheet chosen) (car (selection-active chosen)) (cdr (selection-active chosen)))) '()))
  (define (typed-for choices shown) (let ([its (assoc shown choices)]) (if its (cdr its) shown)))
  (define (listed? ctx) (let ([chosen (selection-in ctx)]) (and chosen (sheet-cell-list? (selection-sheet chosen) (car (selection-active chosen)) (cdr (selection-active chosen))))))
  (add! 'sheet-choose "C&hoose from List\u2026" "Puts one of the values in the chosen cell that the file allows there."
        (lambda (ctx value)
          (define chosen (selection-in ctx))
          (define at (selection-active chosen))
          (commit! ctx (its-sheet ctx) (typed (selection-sheet chosen) (area (car at) (cdr at) (car at) (cdr at)) (typed-for (sheet-cell-choices (selection-sheet chosen) (car at) (cdr at)) value)) "Choose"))
        listed? 'edit 40 40 #:keys "Mod+Alt+L" #:arguments (list (make-argument 'value (one-of-type "value" listed) #:prompt "Value")))
  ;; as in Excel
  (register! 'key-binding (key-chord "Alt+Down") (invocation-template 'sheet-choose '()) #:scope here)
  (add! 'sheet-comment "New Co&mment or Answer\u2026" "Says something at the chosen cell, or answers what is said there."
        (lambda (ctx typed)
          (define chosen (selection-in ctx))
          (define words (string-trim typed))
          (when (string=? words "") (error "A comment needs some words."))
          (define author (string-trim (context-setting ctx 'author.name)))
          (define at (selection-active chosen))
          (commit! ctx (its-sheet ctx) (comment-said (selection-sheet chosen) (car at) (cdr at) (if (string=? author "") "Author" author) words) "Comment"))
        chosen? 'sheet-sheets 30 5 #:keys "Mod+Alt+M" #:arguments (list (make-argument 'words string-type #:prompt "Comment")))
  (define (add-comment! name title help run order) (add! name title help run chosen? 'sheet-sheets 30 order))
  (add-comment! 'sheet-next-comment "Ne&xt Comment" "Goes to the next cell with a comment, which shows above the table." (lambda (_ctx) (error "Click in the table first.")) 10)
  (add-comment! 'sheet-delete-comment "Dele&te Comment" "Takes away all that is said at the chosen cell."
                (lambda (ctx)
                  (define chosen (selection-in ctx))
                  (define-values (s row column) (values (selection-sheet chosen) (car (selection-active chosen)) (cdr (selection-active chosen))))
                  (when (null? (sheet-cell-comments s row column)) (error "This cell has no comment."))
                  (commit! ctx (sheet-name s) (list 'delete-comment (row-number s row) (column-number s column)) "Delete Comment"))
                20)

  (register! 'menu 'sheet-sheets (menu-title "&Sheet" 29) #:scope here)
  (define ((moved by) ctx) (commit! ctx (its-sheet ctx) (list 'move-sheet by) "Move Sheet"))
  (add! 'sheet-move-left "Move Sheet &Left" "Puts the sheet before the one at its left." (moved -1) chosen? 'sheet-sheets 10 30)
  (add! 'sheet-move-right "Move Sheet Ri&ght" "Puts the sheet after the one at its right." (moved 1) chosen? 'sheet-sheets 10 40)

  ;; change: (sheet area) -> a change
  (define (add-of-area! name title help label change menu group order)
    (add! name title help
          (lambda (ctx)
            (define chosen (selection-in ctx))
            (commit! ctx (its-sheet ctx) (change (selection-sheet chosen) (selection-area chosen)) label))
          chosen? menu group order))
  (add-of-area! 'sheet-merge-cells "Merge C&ells" "Makes the selected cells one large cell, as for a heading over several columns." "Merge Cells" cells-to-merge 'sheet-format 50 10)
  (add-of-area! 'sheet-unmerge-cells "&Unmerge Cells" "Makes a merged cell several cells again." "Unmerge Cells" cells-to-unmerge 'sheet-format 50 20)
  (add-of-area! 'sheet-hide-rows "&Hide Rows" "Hides the selected rows. They stay in the file, and formulas still use them." "Hide Rows" rows-to-hide 'sheet-sheets 20 10)
  (add-of-area! 'sheet-hide-columns "Hide &Columns" "Hides the selected columns. They stay in the file, and formulas still use them." "Hide Columns" columns-to-hide 'sheet-sheets 20 20)
  (add! 'sheet-show-hidden "Sho&w Hidden Rows and Columns" "Shows all rows and columns of the sheet again." (lambda (ctx) (commit! ctx (its-sheet ctx) '(show-hidden) "Show Hidden")) chosen? 'sheet-sheets 20 30)

  (register! 'menu 'sheet-chart (menu-title "&Chart" 28) #:scope here)
  (define (add-chart! name title kind help order)
    (define (run ctx)
      (define chosen (selection-in ctx))
      (define s (selection-sheet chosen))
      (define change (charted s (selection-area chosen) (selection-active chosen) kind))
      (unless change (error "There are no numbers here to draw. Click in a table that has some, or select its cells."))
      (commit! ctx (sheet-name s) change "Insert Chart"))
    (add! name title help run (lambda (ctx) (and (selection-in ctx) #t)) 'sheet-chart 10 order))
  (add-chart! 'sheet-chart-columns "Insert &Column Chart" 'column "Draws the numbers of the table, or of the selected cells, as columns." 10)
  (add-chart! 'sheet-chart-bars "Insert &Bar Chart" 'bar "Draws the numbers as bars from left to right, which leaves room for long names." 20)
  (add-chart! 'sheet-chart-line "Insert &Line Chart" 'line "Draws the numbers as lines, as for months or years." 30)
  (add-chart! 'sheet-chart-pie "Insert &Pie Chart" 'pie "Draws the chosen column as parts of a whole." 40))

;; "Prices (2)", and "Prices (3)" of that one. A sheet's name has at most 31 characters.
(define (name-of-copy name)
  (define m (regexp-match #px"^(.*) [(]([0-9]{1,3})[)]$" name))
  (define end (format " (~a)" (if m (add1 (string->number (third m))) 2)))
  (define stem (if m (second m) name))
  (string-append (substring stem 0 (min (string-length stem) (- 31 (string-length end)))) end))
(define most-frozen 30)      ; rows, as a table needs room to scroll
(define ((sort-by down?) s a active)
  (define-values (rows _headings?) (rows-to-order s a active))
  (sorted s rows (list (cons (cdr active) down?))))
