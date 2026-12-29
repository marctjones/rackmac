#lang racket/base
;; `(require rackmac/sheets)` in a part, which takes no grant: CSV and .xlsx files as sheets, what changes one, and the words of its cells. It is given data
;; and gives data. It has no window, and reads and writes no file. How sheets look and what a person does with them is in the sheets part
;; (rackmac-parts/sheets), and what draws their charts and pictures in drawings.rkt.
(require racket/contract/base (only-in racket/string non-empty-string?) (only-in "../rackmac-sheets/changes.rkt" change/c) (only-in "../rackmac-sheets/encoding.rkt" bytes->text text->bytes) (only-in "../rackmac-kernel/part/text.rkt" rope?) "late.rkt"
         (only-in "look.rkt" text-scale) (only-in "restrictions.rkt"))      ; whose setting is there from the start
;; What does the work is loaded when the first table needs it (late.rkt).
(require-late "sheets-work.rkt" sheet? sheet-name sheet-notes sheet-charts sheet-pictures placed-chart? placed-chart-id placed-chart-chart placed-chart-height
              placed-picture? placed-picture-picture placed-picture-width placed-picture-height placed-picture-crop placed-picture-words workbook? workbook-names
              chart? chart-words sheets-in-words cells-by-name read-csv-sheet read-workbook-sheets workbook-sheets-now bytes->workbook workbook-held workbook-restriction workbook->bytes
              change-workbook workbook-moved empty-workbook sheets-look-through sheet-empty? sheet-merged? sheet-drawings drawing-missing drawing-place sheet-place-name
              sheet-cell-wraps? sheet-cell-decimals sheet-cell-comments comment-said sheet-cell-list? sheet-cell-prompt sheet-change-answer sheet-cell-choices
              sheet-comment-after sheet-comment-count sheet-cell-bold? sheet-cell-content area-name area-text area-html sheet->csv-bytes csv->xlsx sheets->xlsx
              sheet->csv csv-sheet-now csv-change csv-changed! sheet-search typed cleared with-look rows-inserted rows-deleted columns-inserted columns-deleted
              columns-put filled table-at rows-to-order has-headings? sorted repeated-rows rows-gone pasted clipboard-cells replaced column-split columns-merged
              filtered with-kinds charted summed totals cells-to-merge cells-to-unmerge choices-at filter-chosen filters-cleared rows-to-hide columns-to-hide area
              area? area-top area-left area-bottom area-right condition condition? condition-column condition-test condition-words filter-choices?
              filter-choices-heading filter-choices-keys filter-counts row-number column-number sheet-rows sheet-columns sheet-frozen-rows sheet-frozen-columns
              sheet-grid-lines? cell-text sheet-width sheet-widths sheet-height sheet-heights sheet-hidden-columns sheet-looks sheet-lines sheet-merges
              sheet-most-rows sheet-most-columns visible-index cell-at cell-align cell-value cell-shown cell-fitted cell-column look-at look-fill look-color
              look-size look-bold? look-italic? look-underline? look-strike? look-wrap? look-vertical look-font look-borders border-side border-color border-kind
              borders-at merges-in merge-top merge-left merge-bottom merge-right text-to-edit line-row line-cells)
(define index/c exact-nonnegative-integer?)
(define converted/c (or/c string? (list/c bytes? string?)))
(provide
 bytes->text text->bytes sheet? sheet-name sheet-notes sheet-charts sheet-pictures placed-chart? placed-chart-id placed-chart-chart placed-chart-height placed-picture? placed-picture-picture placed-picture-width placed-picture-height placed-picture-crop placed-picture-words workbook? workbook-names
 chart? chart-words sheets-in-words cells-by-name
 (contract-out
  ;; Both take their time, on another processor: for a derived or start-work. A string says why it cannot be shown.
  [read-csv-sheet (-> rope? (or/c string? sheet?))]
  [read-workbook-sheets (-> workbook? (or/c string? (listof sheet?)))]
  [workbook-sheets-now (-> workbook? (or/c #f (listof sheet?)))]      ; when they were read
  [bytes->workbook (-> bytes? (or/c string? workbook?))]      ; quick; or why it cannot be opened
  [workbook-restriction (-> workbook? (or/c #f (list/c string? boolean?)))]      ; what its author asks of others, and whether that is to read it only
  [workbook-held (-> workbook? (or/c #f (list/c string? boolean?)))]      ; why it opens to be read, and whether it can be changed all the same
  [workbook->bytes (-> workbook? (or/c string? bytes?))]      ; or why it cannot be saved
  ;; The workbook after a change of the sheet with this name, or a string that says why it cannot be made. Its sheets are read then.
  [change-workbook (-> workbook? string? change/c (or/c string? workbook?))]
  [workbook-moved (-> workbook? workbook? workbook? (or/c #f workbook?))]      ; see rackmac-sheets/workbook.rkt
  [empty-workbook (-> workbook?)]
  ;; Calls (look! place name text) for each cell with something in it. place: the sheet's name and the cell's row and column, as the file counts them.
  [sheets-look-through (-> (listof sheet?) procedure? void?)]
  [sheet-empty? (-> sheet? boolean?)]                         ; no cell has anything in it
  [sheet-merged? (-> sheet? boolean?)]                        ; some of its cells are merged
  [sheet-drawings (-> sheet? (listof (or/c placed-chart? placed-picture?)))]        ; both, as one comes on them from the top
  [drawing-missing (-> (or/c placed-chart? placed-picture?) (or/c #f string?))]     ; why it is not shown, or #f
  [drawing-place (-> sheet? (or/c placed-chart? placed-picture?) string?)]          ; the cell that it begins in
  [sheet-place-name (-> sheet? index/c index/c string?)]      ; "B3", as the file counts
  [sheet-cell-wraps? (-> sheet? index/c index/c boolean?)]
  [sheet-cell-decimals (-> sheet? index/c index/c index/c)]   ; how many a number shows, 0 for all else
  [sheet-cell-comments (-> sheet? index/c index/c (listof string?))]       ; what is said at a cell, each with who says it
  [comment-said (-> sheet? index/c index/c string? non-empty-string? change/c)]    ; at a cell, by whom: a new comment, or an answer to the one there; as of now
  ;; what the file allows in a cell: whether it has a list to choose from; what the file says there, or #f; and after a change of cells, what it answers to
  ;; what it lets pass but does not like
  [sheet-cell-list? (-> sheet? index/c index/c boolean?)]
  [sheet-cell-prompt (-> sheet? index/c index/c (or/c #f string?))]
  [sheet-change-answer (-> sheet? change/c (or/c #f string?))]
  [sheet-cell-choices (-> sheet? index/c index/c (listof (cons/c string? string?)))]      ; the values of that list, each as it shows and as it is typed
  [sheet-comment-after (-> sheet? (or/c #f (cons/c index/c index/c)) (or/c #f (cons/c index/c index/c)))]      ; the next cell with a comment, and from the last one the first
  [sheet-comment-count (-> sheet? index/c)]                   ; of cells that have some
  [sheet-cell-bold? (-> sheet? index/c index/c boolean?)]
  [sheet-cell-content (-> sheet? index/c index/c string?)]    ; the formula, or the whole value
  [area-name (-> sheet? area? string?)]                       ; "B3:C5"
  [area-text (-> sheet? area? string?)]                       ; the cells that show, for the clipboard
  [area-html (-> sheet? area? string?)]
  [sheet->csv-bytes (-> sheet? bytes?)]                       ; the cells that show, for a new file
  ;; To another kind of file: (list its-bytes what-to-say), the second in words for the person or ""; or a string that says why not. They take their time.
  [csv->xlsx (-> rope? (or/c #f sheet?) string? converted/c)]        ; given a sheet with the kinds of its columns, and a name for the new one
  [sheets->xlsx (-> bytes? (listof sheet?) converted/c)]             ; given the file that they are from
  [sheet->csv (-> (listof sheet?) string? converted/c)]               ; the one with this name, with what is hidden or filtered out
  ;; A text's table: as it was read, or read at once when it is short; #f for a long one that is still to be read.
  [csv-sheet-now (-> rope? (or/c #f sheet?))]
  [csv-change (->* (rope? change/c) (#:tabs? boolean?) list?)]  ; the edits of the text that make the change; tabs?: whether the file's name says tab
  [csv-changed! (-> rope? rope? change/c any)]                ; the first text became the second one by it: the table is then known sooner
  ;; See search in rackmac-sheets/sheet.rkt.
  [sheet-search (->* (sheet? string? #:from (cons/c index/c exact-integer?)) (#:case? boolean? #:whole? boolean? #:column (or/c #f index/c) #:back? boolean?)
                     (or/c #f (cons/c index/c index/c) (vector/c index/c index/c)))]))

;; ---- actions ----------------------------------------------------------------------------------------

;; Those of rackmac-sheets/actions.rkt.
(provide change/c typed cleared with-look rows-inserted rows-deleted columns-inserted columns-deleted columns-put filled table-at rows-to-order has-headings?
         sorted repeated-rows rows-gone pasted clipboard-cells replaced column-split columns-merged filtered with-kinds charted summed totals cells-to-merge
         cells-to-unmerge choices-at filter-chosen filters-cleared rows-to-hide columns-to-hide area area? area-top area-left area-bottom area-right condition
         condition? condition-column condition-test condition-words filter-choices? filter-choices-heading filter-choices-keys filter-counts row-number
         column-number sheet-rows sheet-columns sheet-frozen-rows sheet-frozen-columns sheet-grid-lines? cell-text sheet-width sheet-widths sheet-height
         sheet-heights sheet-hidden-columns sheet-looks sheet-lines sheet-merges sheet-most-rows sheet-most-columns visible-index cell-at cell-align cell-value
         cell-shown cell-fitted cell-column look-at look-fill look-color look-size look-bold? look-italic? look-underline? look-strike? look-wrap?
         look-vertical look-font look-borders border-side border-color border-kind borders-at merges-in merge-top merge-left merge-bottom merge-right
         text-to-edit line-row line-cells)
;; How much larger than usual the system wants the window's text, a signal: the rows and columns of a sheet are as much larger.
(provide text-scale)
