#lang rackmac/part
;; The Table menu of a note: a new table, its rows and columns, and charts of it. They change the note's text, as what is typed in a cell does,
;; so they work in Source too. A table in a list or a quote is changed as one that stands alone is.
(require racket/list racket/string rackmac/editor rackmac/elements rackmac/markdown rackmac/shell rackmac/text "editing.rkt")
(provide add-table-commands!)

(define (table-here ctx)
  (define at (caret-in ctx))
  (findf (lambda (b) (and (md:table? b) (<= (md:block-start b) at (md:block-end b)))) (blocks-of ctx)))
(define (blocks-of ctx) (blocks-in (md:document-children (tree-in ctx))))
;; Whether the commands show as ones that can be chosen. The menu bar asks that at every key, so nothing is parsed for it: the look says where the shown
;; tables are, and in any other a line has a bar. Where that is wrong the command says that there is no table.
(define (in-table? ctx) (and (in-writable-note? ctx) (or (stands-here? ctx 'table) (string-contains? (line-round (document-text (context-value ctx)) (caret-in ctx)) "|"))))
(define (at-chart? ctx) (and (in-writable-note? ctx) (stands-here? ctx 'chart)))
(define (stands-here? ctx what)
  (define look (context-derived ctx 'markdown-look))
  (define at (caret-in ctx))
  (and (decoration-set? look)
       (for/or ([d (in-list (decorations-in look (max 0 (sub1 at)) (add1 at)))] #:when (<= (decoration-from d) at (decoration-to d)))
         (define spec (and (eq? (decoration-kind d) 'replace) (decoration-spec d)))
         (define shown (if (shown-as? spec) (shown-as-content spec) spec))
         (define key (and (inline-view? shown) (inputs-key (inline-view-inputs shown))))
         (and (pair? key) (eq? (first key) what)))))
;; As much of the line round a place as is near it.
(define (line-round text at)
  (define-values (from to) (values (max 0 (- at 500)) (min (rope-length text) (+ at 500))))
  (string-append (last (regexp-split #rx"\n" (rope-ref-string text from at))) (first (regexp-split #rx"\n" (rope-ref-string text at to)))))

;; change: (grid alignments row column) -> (values grid alignments row column), the caret's cell being the last two; a grid of #f takes the table away.
(define ((table-changed label change) ctx)
  (define t (or (table-here ctx) (error "There is no table here.")))
  (define-values (from to) (values (md:block-start t) (md:block-end t)))
  (define lines (substring (string-in ctx) from to))
  (define its (or (lines->table-source lines) (error "There is no table here.")))
  (define grid (table-grid (table-source-table its)))
  (define place (or (table-position->place (table-source-table its) (table-source-in its (- (caret-in ctx) from))) '(0 0 0)))
  (define-values (new alignments row column) (change grid (md:table-alignments (table-source-table its)) (first place) (second place)))
  (cond
    [new
     (define edits (table-source-edits its new #:alignments alignments))
     ;; its cells are elsewhere now, and the new lines alone say where
     (define after (lines->table-source (md:apply-edits lines edits)))
     (change! ctx (for/list ([e (in-list edits)]) (list (+ from (md:edit-start e)) (+ from (md:edit-end e)) (md:edit-text e))) #:label label
              #:caret (and after (+ from (table-source-out after (table-place->position (table-source-table after) row column 0)))))]
    [else (change! ctx (list (list from to "")) #:label label #:caret from)]))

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
(define (table-deleted _grid alignments row column) (values #f alignments row column))

(define-values (most-columns most-rows) (values 60 500))
(define (insert-table ctx columns rows)
  (define (count n most what) (unless (and (exact-integer? n) (<= 1 n most)) (error (format "A new table can have 1 to ~a ~a." most what))))
  (count columns most-columns "columns")
  (count rows most-rows "rows")
  (put-below! ctx (lambda (break) (new-table (make-list rows (make-list columns "")) #:line-break break)) 3 "Insert Table"))

;; ---- charts ------------------------------------------------------------------------------------------

(define chart-kinds '(("Columns" . "column") ("Bars that lie" . "bar") ("Lines" . "line") ("Pie" . "pie") ("Scattered points" . "scatter")))      ; as a person reads them, and in the note
(define (chart-here ctx)
  (define at (caret-in ctx))
  (findf (lambda (b) (and (chart-block? b) (<= (md:block-start b) at (md:block-end b)))) (blocks-of ctx)))
(define (table-above-caret? ctx) (let ([at (caret-in ctx)]) (for/or ([b (in-list (blocks-of ctx))]) (and (md:table? b) (<= (md:block-start b) at)))))

;; The line of the chart's block that says this gets another value, or is put in as the first.
(define (set-in-chart! ctx b name value)
  (define text (string-in ctx))
  (define found
    (for/or ([l (in-list (md:code-block-lines b))])
      (and (regexp-match? (pregexp (string-append "^\\s*(?i:" name ")\\s*:")) (substring text (first l) (second l))) l)))
  (define line (string-append name ": " value))
  (define opened (md:token-start (findf (lambda (t) (eq? (md:token-role t) 'fence)) (md:block-tokens b))))
  (define first-end (+ opened (car (first (regexp-match-positions #rx"\r?\n" (substring text opened (md:block-end b)))))))
  (change! ctx (list (if found (list (first found) (second found) line) (list first-end first-end (string-append "\n" line)))) #:label "Chart"))

(define (title-now ctx)
  (define b (chart-here ctx))
  (define found (and b (assoc "title" (chart-settings (string-in ctx) b))))
  (and found (cdr found)))
(define (insert-chart ctx title)
  (define kind (cdr (assoc title chart-kinds)))
  (define its (chart-here ctx))
  (cond
    [its (set-in-chart! ctx its "kind" kind)]
    [(not (table-above-caret? ctx)) (error "A chart is drawn from the table above it, and there is none.")]
    [else (put-below! ctx (lambda (break) (string-join (list "```chart" (string-append "kind: " kind) "```") break)) #f "Chart")]))
(define (chart-title ctx title)
  (set-in-chart! ctx (or (chart-here ctx) (error "There is no chart here.")) "title" (string-normalize-spaces title)))

(define (insert-diagram ctx)
  (put-below! ctx (lambda (break) (string-join '("```mermaid" "flowchart TD" "  A[First step] --> B{Good?}" "  B -- yes --> C[Next step]" "  B -- no --> A" "```") break)) #f "Diagram"))

;; ---- the commands -----------------------------------------------------------------------------------

(define (add-table-commands!)
  (register! 'menu 'note-table (menu-title "T&able" 28) #:scope here)
  (define (add! name title help group order proc #:applies [applies in-writable-note?] #:arguments [arguments '()])
    (add-command! name title help proc #:in (list 'note-table group order) #:applies applies #:arguments arguments))
  (define (add-change! name title help group order label change) (add! name title help group order (table-changed label change) #:applies in-table?))

  (add! 'insert-table "Insert &Table\u2026" "Puts a new, empty table below the paragraph that the caret is in." 10 10 insert-table
        #:arguments (list (make-argument 'columns number-type #:prompt "Number of columns" #:default (lambda (_ctx) 3))
                          (make-argument 'rows number-type #:prompt "Number of rows" #:default (lambda (_ctx) 3))))
  (add! 'insert-chart "C&hart\u2026" "Draws a chart of the table that the caret is in or below, or makes the chart here one of another kind." 10 20 insert-chart
        #:arguments (list (make-argument 'kind (one-of-type "kind of chart" (map car chart-kinds)) #:prompt "Kind of chart")))
  (add! 'chart-title "Chart T&itle\u2026" "Gives the chart here a title, which stands above it." 10 30 chart-title
        #:applies at-chart? #:arguments (list (make-argument 'title string-type #:prompt "Title of the chart" #:default title-now)))
  (add! 'insert-diagram "&Diagram" "Puts a small diagram of boxes and arrows here. Its words and links are changed in Show Markdown Source." 10 40 insert-diagram)

  (add-change! 'table-row-above "Insert Row &Above" "Puts an empty row above this one." 20 10 "Insert Row" (row-inserted 0))
  (add-change! 'table-row-below "Insert Row &Below" "Puts an empty row below this one." 20 20 "Insert Row" (row-inserted 1))
  (add-change! 'table-column-left "Insert Column &Left" "Puts an empty column left of this one." 20 30 "Insert Column" (column-inserted 0))
  (add-change! 'table-column-right "Insert Column &Right" "Puts an empty column right of this one." 20 40 "Insert Column" (column-inserted 1))
  (add-change! 'table-align-left "Align Colu&mn Left" "Puts the words of this column at its left." 25 10 "Align Column" (column-aligned 'left))
  (add-change! 'table-align-center "&Center Column" "Puts the words of this column in its middle." 25 20 "Align Column" (column-aligned 'center))
  (add-change! 'table-align-right "Align Column Ri&ght" "Puts the words of this column at its right, as for numbers." 25 30 "Align Column" (column-aligned 'right))
  (add-change! 'table-delete-row "Delete Ro&w" "Takes away this row, with what is in it." 30 10 "Delete Row" row-deleted)
  (add-change! 'table-delete-column "Delete Col&umn" "Takes away this column, with what is in it." 30 20 "Delete Column" column-deleted)
  (add-change! 'table-delete "&Delete Table" "Takes away the table that the caret is in, with what is in it." 30 30 "Delete Table" table-deleted))
