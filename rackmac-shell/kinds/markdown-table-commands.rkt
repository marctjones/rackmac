#lang racket/base
;; The Table menu of a note: a new table, and its rows and columns. They change the note's text, as what is typed in a cell does (markdown-table.rkt),
;; so they work in Source too. For a table that stands alone, not one in a list or a quote.
(require racket/list racket/string
         (only-in "../../rally/rally/editor.rkt" rope-length rope-ref-string sel-range-from selection-cursor selection-main)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: "../../rackmac-markdown/main.rkt") "../../rackmac-markdown/tables.rkt"
         (only-in "../commands.rkt" edit-document! read-only-document?) "../menus.rkt" "../workspace.rkt" "markdown-parse.rkt")

(define here (in-kind 'markdown))
(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record))))
(define (caret ctx) (sel-range-from (selection-main (or (view-state-selection (view-of (context-workspace ctx) (context-view ctx))) (selection-cursor 0)))))
(define (table-here ctx)
  (define at (caret ctx))
  (findf (lambda (b) (and (md:table? b) (<= (md:block-start b) at (md:block-end b)))) (md:document-children (parsed (context-value ctx)))))
(define (in-table? ctx) (and (in-note? ctx) (table-here ctx) #t))

;; The edits, with the caret at the place in the new text.
(define (change! ctx edits at label)
  (edit-document! ctx edits #:label label)
  (when at (select! ctx at)))
(define (select! ctx at)
  (define view (context-view ctx))
  (arrange! (view-change view (with-view (view-of (context-workspace ctx) view) #:selection (selection-cursor at)))))

;; change: (grid alignments row column) -> (values grid alignments row column), the caret's cell being the last two; a grid of #f takes the table away.
(define (change-table! ctx label change)
  (define t (table-here ctx))
  (define doc (parsed (context-value ctx)))
  (define grid (table-grid t))
  (define place (or (table-position->place t (caret ctx)) '(0 0 0)))
  (define-values (new alignments row column) (change grid (md:table-alignments t) (first place) (second place)))
  (cond
    [new
     (define edits (for/list ([e (in-list (table-grid-edits doc t new #:alignments alignments))]) (list (md:edit-start e) (md:edit-end e) (md:edit-text e))))
     (edit-document! ctx edits #:label label)
     ;; its cells are elsewhere now, and a tree of the table alone says where
     (define from (md:block-start t))
     (define lines
       (for/fold ([lines (rope-ref-string (document-text (context-value ctx)) from (md:block-end t))]) ([e (in-list (sort edits > #:key first))])
         (string-append (substring lines 0 (- (first e) from)) (third e) (substring lines (- (second e) from)))))
     (define its (findf md:table? (md:document-children (md:parse-document lines #:extensions md:all-extensions))))
     (when its (select! ctx (+ from (table-place->position its row column 0))))]
    [else (change! ctx (list (list (md:block-start t) (md:block-end t) "")) (md:block-start t) label)]))

(define (insert-at l n v) (append (take l n) (list v) (drop l n)))
(define (remove-at l n) (append (take l n) (drop l (add1 n))))
(define ((row-inserted more) grid alignments row column)
  (values (insert-at grid (+ row more) (map (lambda (_) "") (first grid))) alignments (+ row more) column))
(define ((column-inserted more) grid alignments row column)
  (values (for/list ([r (in-list grid)]) (insert-at r (+ column more) "")) (insert-at alignments (+ column more) #f) row (+ column more)))
(define (row-deleted grid alignments row column)
  (define left (remove-at grid row))
  (values (and (pair? left) left) alignments (min row (max 0 (sub1 (length left)))) column))
(define (column-deleted grid alignments row column)
  (define left (remove-at alignments column))
  (values (and (pair? left) (for/list ([r (in-list grid)]) (remove-at r column))) left row (min column (max 0 (sub1 (length left))))))
(define ((column-aligned way) grid alignments row column)
  (values grid (append (take alignments column) (list way) (drop alignments (add1 column))) row column))

;; ---- the commands -----------------------------------------------------------------------------------

(void (register! 'menu 'note-table (menu-title "T&able" 28) #:scope here))
(define-syntax-rule (define-table-command (name argument ...) group order applies title help body)
  (begin
    (define-command (name argument ...) #:title title #:help help #:applies applies #:scope here body)
    (void (register! 'menu-item 'name (menu-item 'name 'note-table group order) #:scope here))))

(define-values (most-columns most-rows) (values 60 500))
(define-table-command (insert-table [columns number-type #:prompt "Number of columns" #:default (lambda (_) 3)]
                                    [rows number-type #:prompt "Number of rows" #:default (lambda (_) 3)])
  10 10 in-note? "Insert &Table\u2026" "Puts a new, empty table below the paragraph that the caret is in."
  (let ()
    (define (count n most what) (unless (and (exact-integer? n) (<= 1 n most)) (error (format "A new table can have 1 to ~a ~a." most what))))
    (count columns most-columns "columns")
    (count rows most-rows "rows")
    (define text (document-text (context-value ctx)))
    (define at (caret ctx))
    ;; below the block of the note that the caret is in, or on an empty line where it is
    (define block (findf (lambda (b) (and (<= (md:block-start b) at (md:block-end b)))) (md:document-children (parsed (context-value ctx)))))
    (define place (if block (md:block-end block) at))
    (define before (rope-ref-string text (max 0 (- place 4)) place))
    (define after (rope-ref-string text place (min (rope-length text) (+ place 4))))
    (define break (if (regexp-match? #rx"\r\n" (rope-ref-string text 0 (min 2000 (rope-length text)))) "\r\n" "\n"))
    (define (breaks n) (string-append* (make-list n break)))
    (define lead (cond [(= place 0) ""] [(regexp-match? #px"\n[ \t]*\r?\n$" before) ""] [(regexp-match? #rx"\n$" before) (breaks 1)] [else (breaks 2)]))
    (define trail (cond [(regexp-match? #px"^\r?\n[ \t]*\r?\n" after) ""] [(regexp-match? #px"^\r?\n" after) (breaks 1)] [else (breaks 2)]))
    (define table (new-table (make-list rows (make-list columns "")) #:line-break break))
    (change! ctx (list (list place place (string-append lead table trail))) (+ place (string-length lead) 3) "Insert Table")))

(define-table-command (table-row-above) 20 10 in-table? "Insert Row &Above" "Puts an empty row above this one."
  (change-table! ctx "Insert Row" (row-inserted 0)))
(define-table-command (table-row-below) 20 20 in-table? "Insert Row &Below" "Puts an empty row below this one."
  (change-table! ctx "Insert Row" (row-inserted 1)))
(define-table-command (table-column-left) 20 30 in-table? "Insert Column &Left" "Puts an empty column left of this one."
  (change-table! ctx "Insert Column" (column-inserted 0)))
(define-table-command (table-column-right) 20 40 in-table? "Insert Column &Right" "Puts an empty column right of this one."
  (change-table! ctx "Insert Column" (column-inserted 1)))
(define-table-command (table-align-left) 25 10 in-table? "Align Colu&mn Left" "Puts the words of this column at its left."
  (change-table! ctx "Align Column" (column-aligned 'left)))
(define-table-command (table-align-center) 25 20 in-table? "&Center Column" "Puts the words of this column in its middle."
  (change-table! ctx "Align Column" (column-aligned 'center)))
(define-table-command (table-align-right) 25 30 in-table? "Align Column Ri&ght" "Puts the words of this column at its right, as for numbers."
  (change-table! ctx "Align Column" (column-aligned 'right)))
(define-table-command (table-delete-row) 30 10 in-table? "Delete Ro&w" "Takes away this row, with what is in it."
  (change-table! ctx "Delete Row" row-deleted))
(define-table-command (table-delete-column) 30 20 in-table? "Delete Col&umn" "Takes away this column, with what is in it."
  (change-table! ctx "Delete Column" column-deleted))
(define-table-command (table-delete) 30 30 in-table? "&Delete Table" "Takes away the table that the caret is in, with what is in it."
  (change-table! ctx "Delete Table" (lambda (_grid alignments row column) (values #f alignments row column))))
