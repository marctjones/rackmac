#lang racket/base
;; CSV and TSV files as a Language (docs/TABULAR-MODE-DESIGN.md §3.3 and §5, tab-codec and tab-grid), on Track 0's
;; codec (DESIGN.md §1, Shared foundations item 2): a `.csv`, `.tsv` or `.tab` file opens in a grid, not as text.
;; The codec's load half reads the bytes into the table model (table-codec.rkt) and attaches a table-document%
;; to the tab, which then shows the grid (frame.rkt, document-view.rkt, table-view.rkt); its save half writes
;; the model back, byte for byte where nothing changed.
;;
;; Three files stay text, each with its reason in the status line: a file with a NUL byte (binary, read-only,
;; as for every binary file), a file whose quote never closes (editable text, so it can be fixed), and an
;; Excel workbook named .csv (a zip: read-only, with a sentence). The tab's own text% holds the table's
;; tab-separated projection as derived, locked text, so what still reads a buffer (word count, the Library's
;; index) sees the cells' words; nothing edits it.
;;
;; The Table menu is this Language's: it is on the bar only while a table is the active document, and a
;; table has no Format menu (md-format.rkt scopes Format to documents with formatting). The commands run
;; table/ops.rkt operations through the document, one undo step each; the keys are the ones the grid does not
;; take itself (Alt-Up, Alt-Down move rows, as Move Line and Move Section do).
(require racket/class racket/file racket/list racket/string
         "mode.rkt" "document-view.rkt" "table-document.rkt" "table-view.rkt" "table-codec.rkt"
         "hook.rkt" "command.rkt" "keymap.rkt" "editor.rkt" "status.rkt" "frame.rkt"
         "fileio.rkt" "table/model.rkt"
         "text-engine/csv-structure.rkt"   ; registers this Language's structure provider (D5b part 1, #557)
         (only-in "document-kind.rkt" table-document?))
(provide table-keymap table-too-large? table-edit-limit)

;; Larger than this (bytes) the grid opens read-only (§3.3 proposed 256 MB; tab-bench sets the real number).
(define table-edit-limit (make-parameter (* 256 1024 1024)))
(define (table-too-large? bs) (> (bytes-length bs) (table-edit-limit)))

;; Alt-Up and Alt-Down move the selected rows, as Move Line and Move Section do elsewhere: bound by name in this
;; Language's keymap, as the Docling Language binds its own, so they never clash with the global ones.
(define table-keymap (make-keymap/pairs 'table-mode (list (cons "Alt-Up" 'grid-move-rows-up)
                                                          (cons "Alt-Down" 'grid-move-rows-down))))

(define workbook-sentence "This file is an Excel workbook named .csv, so it is shown read-only. Open it in Excel, or save it from there as CSV.")

;; ---- the codec ----------------------------------------------------------------------------------

(define (table-load! b bs)
  (send b local-set! 'table-bytes bs)           ; what Save writes back when no table could be made of the file
  (detach-document! b)
  (cond
    [(and (>= (bytes-length bs) 4) (equal? (subbytes bs 0 4) #"PK\3\4"))
     (show-as-text! b bs (lambda (b) (send b set-read-only! workbook-sentence)))]
    [else
     (define l (open-table-bytes bs (send b get-path)))
     (send b local-set! 'encoding (loaded-enc l))
     (case (if (and (eq? (loaded-kind l) 'table) (zero? (table-nrows (loaded-table l)))) 'empty (loaded-kind l))
       [(empty) (show-as-text! b bs (lambda (b) (void)))]      ; nothing to put in a grid: type it as text
       [(binary) (show-as-text! b bs (lambda (b) (send b set-read-only! (loaded-note l))))]
       [(unclosed-quote)
        (show-as-text! b bs (lambda (b) (void)))
        (send b local-set! 'file-note (loaded-note l))
        (message "~a" (loaded-note l))]
       [else
        (define t (loaded-table l))
        (send b local-set! 'eol (table-meta-ref t 'eol "\n"))
        (send b local-set! 'file-note (loaded-note l))
        (define d (new table-document% [tab b] [table t] [enc (loaded-enc l)]))
        (send b set-read-only! (and (table-too-large? bs)
                                    "This file is too large to edit in Rackmac. Sort, find and copy still work."))
        (send b call-with-write-access (lambda () (send b erase)))
        (attach-document! b d)
        (send d mirror-to-tab!)
        (send b lock #t)])]))             ; the tab's text is derived: never typed into, read-only or not

;; The file as text in the tab (the line endings kept in the tab's `eol`, as for any text file).
(define (show-as-text! b bs after)
  (define-values (text enc eol note) (decode-file bs))
  (send b local-set! 'encoding enc)
  (send b local-set! 'eol eol)
  (send b call-with-write-access
        (lambda () (send b erase) (send b insert text 0) (send b set-position 0)))
  (send b lock #f)
  (after b))

(define (table-save b)
  (define d (table-document-of b))
  (cond
    [d (send d file-bytes)]
    [else
     ;; a file shown as text (a quote that never closes, a workbook): the text as it was read, as any text file
     (if (send b read-only-reason)
         (send b local-ref 'table-bytes #"")
         (encode-text (send b document-text) (send b local-ref 'encoding 'utf-8) (send b local-ref 'eol "\n")))]))

;; After a save the file on disk is what Rackmac wrote: the document is saved and its table says so.
(add-hook! 'after-save
           (lambda (b)
             (define d (table-document-of b))
             (when d (send d note-saved!))))
;; A tab marked modified from outside (a restore from a backup, recovery.rkt) makes its document say so too.
(add-hook! 'buffer-modified-changed
           (lambda (b)
             (define d (table-document-of b))
             (when (and d (send b is-modified?)) (send d mark-modified-by-tab!))))

;; ---- the Table menu -------------------------------------------------------------------------------

(define (the-table) (and (table-document?) (table-document-of (current-buffer))))
(define (editable-table?) (let ([d (the-table)]) (and d (not (send d read-only-reason)) #t)))

(define-command (grid-insert-row-above)
  #:title "Insert Row Above" #:menu "Table" #:menu-order 10 #:aliases ("insert row above" "add row above" "new row above")
  #:help "Insert a row above the selected rows." #:when editable-table?
  (send (the-table) insert-rows! 'above))
(define-command (grid-insert-row-below)
  #:title "Insert Row Below" #:menu "Table" #:menu-order 11 #:aliases ("insert row below" "add row" "new row below")
  #:help "Insert a row below the selected rows." #:when editable-table?
  (send (the-table) insert-rows! 'below))
(define-command (grid-delete-rows)
  #:title "Delete Rows" #:menu "Table" #:menu-order 12 #:aliases ("delete row" "remove row" "delete rows")
  #:help "Delete the selected rows." #:when editable-table?
  (send (the-table) delete-rows!))
(define-command (grid-move-rows-up)
  #:title "Move Rows Up" #:menu "Table" #:menu-order 13 #:aliases ("move row up" "move rows up")
  #:help "Move the selected rows up one." #:when editable-table?
  (send (the-table) move-rows! 'up))
(define-command (grid-move-rows-down)
  #:title "Move Rows Down" #:menu "Table" #:menu-order 14 #:aliases ("move row down" "move rows down")
  #:help "Move the selected rows down one." #:when editable-table?
  (send (the-table) move-rows! 'down))

(define-command (grid-insert-column-left)
  #:title "Insert Column Left" #:menu "Table" #:menu-order 20 #:aliases ("insert column left" "add column left" "new column left")
  #:help "Insert a column to the left of the selected columns." #:when editable-table?
  (send (the-table) insert-columns! 'left))
(define-command (grid-insert-column-right)
  #:title "Insert Column Right" #:menu "Table" #:menu-order 21 #:aliases ("insert column right" "add column" "new column right")
  #:help "Insert a column to the right of the selected columns." #:when editable-table?
  (send (the-table) insert-columns! 'right))
(define-command (grid-delete-columns)
  #:title "Delete Columns" #:menu "Table" #:menu-order 22 #:aliases ("delete column" "remove column" "delete columns")
  #:help "Delete the selected columns." #:when editable-table?
  (send (the-table) delete-columns!))
(define-command (grid-move-column-left)
  #:title "Move Column Left" #:menu "Table" #:menu-order 23 #:aliases ("move column left")
  #:help "Move the selected columns left one." #:when editable-table?
  (send (the-table) move-columns! 'left))
(define-command (grid-move-column-right)
  #:title "Move Column Right" #:menu "Table" #:menu-order 24 #:aliases ("move column right")
  #:help "Move the selected columns right one." #:when editable-table?
  (send (the-table) move-columns! 'right))

(define-command (grid-sort-ascending)
  #:title "Sort A to Z" #:menu "Table" #:menu-order 30 #:aliases ("sort column ascending" "sort a to z" "sort rows ascending")
  #:help "Sort the rows by the active column, smallest first; the header row stays on top." #:when editable-table?
  (send (the-table) sort-by-column! #t))
(define-command (grid-sort-descending)
  #:title "Sort Z to A" #:menu "Table" #:menu-order 31 #:aliases ("sort column descending" "sort z to a" "sort rows descending")
  #:help "Sort the rows by the active column, largest first; the header row stays on top." #:when editable-table?
  (send (the-table) sort-by-column! #f))

(define-command (grid-first-row-is-header)
  #:title "First Row Is Header" #:menu "Table" #:menu-order 40 #:aliases ("header row" "first row is header" "toggle header row")
  #:help "Treat the first row as column names: shown in bold, and kept on top when sorting."
  #:when editable-table?
  #:checked (lambda () (let ([d (the-table)]) (and d (send d header-row-on?))))
  (let ([d (the-table)]) (send d set-header-row! (not (send d header-row-on?)))))

(define-command (grid-clear-contents)
  #:title "Clear Contents" #:menu "Table" #:menu-order 50 #:aliases ("clear cells" "clear contents" "empty cells")
  #:help "Empty the selected cells, leaving the rows and columns." #:when editable-table?
  (send (the-table) clear-selection!))

(register-menu-scope! "Table" table-document?)

;; ---- the status bar -------------------------------------------------------------------------------

(add-status-segment! 'table-size
  (lambda ()
    (define d (and (table-document?) (the-table)))
    (and d (let ([n (send d selection-count)])
             (if (> n 1)
                 (format "~a cells selected" n)
                 (format "~a rows · ~a columns" (send d nrows) (send d ncols))))))
  #:hint "The size of the table, or how many cells are selected" #:priority 15)

;; ---- the Language ---------------------------------------------------------------------------------

(define-mode table-mode
  #:label "Table"
  #:parent 'text-mode
  #:files '("*.csv" "*.tsv" "*.tab")
  #:keymap table-keymap
  #:codec (codec table-load! table-save)
  #:doc "A CSV or TSV file, shown as a grid of cells. Typing in a cell, Return, Tab and the arrow keys edit and move as in a spreadsheet; Save writes back only the cells you changed, byte for byte.")
