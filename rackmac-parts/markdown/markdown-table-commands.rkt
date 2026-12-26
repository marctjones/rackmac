#lang rackmac/part
;; The Table menu of a note: a new table, its rows and columns, and charts of it. They change the note's text, as what is typed in a cell does (markdown-table.rkt),
;; so they work in Source too. For a table that stands alone, not one in a list or a quote.
(require racket/list racket/match racket/string rackmac/editor rackmac/elements rackmac/shell rackmac/text
         (prefix-in md: rackmac/markdown)
         (only-in rackmac/markdown table-grid table-grid-edits table-position->place table-place->position new-table)
         (only-in "markdown-chart.rkt" chart-block? chart-settings chart-kind-names)
         (only-in "markdown-look.rkt" look-at)
         "markdown-parse.rkt" "note.rkt")
(provide put-below! add-markdown-table-commands!)

(define here (in-kind 'markdown))
(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record))))
(define (caret ctx) (sel-range-from (selection-main (or (view-state-selection (view-of (signal-peek workspace-signal) (context-view ctx))) (selection-cursor 0)))))
(define (table-here ctx)
  (define at (caret ctx))
  (findf (lambda (b) (and (md:table? b) (<= (md:block-start b) at (md:block-end b)))) (md:document-children (parsed (context-value ctx)))))
;; Whether the commands show as ones that can be chosen. The menu bar asks that at every key, so nothing is parsed for it: the look says where the shown
;; tables are, and in any other a line has a bar. Where that is wrong the command says that there is no table.
(define (in-table? ctx)
  (and (in-note? ctx)
       (or (stands-here? ctx 'table) (let-values ([(line _from) (line-round (document-text (context-value ctx)) (caret ctx))]) (string-contains? line "|")))))
(define (stands-here? ctx what)
  (for/or ([d (in-list (look-at (context-record ctx) (caret ctx)))])
    (match (and (eq? (decoration-kind d) 'replace) (let ([spec (decoration-spec d)]) (if (shown-as? spec) (shown-as-content spec) spec)))
      [(? inline-view? v) (match (inputs-key (inline-view-inputs v)) [(list (== what) _) #t] [_ #f])]
      [_ #f])))
;; As much of the line round a place as is near it.
(define (line-round text at)
  (define-values (from to) (values (max 0 (- at 500)) (min (rope-length text) (+ at 500))))
  (define-values (before after) (values (rope-ref-string text from at) (rope-ref-string text at to)))
  (define start (last (regexp-split #rx"\n" before)))
  (values (string-append start (first (regexp-split #rx"\n" after))) (- at (string-length start))))

;; The edits, with the caret at the place in the new text.
(define (change! ctx edits at label)
  (edit-note! ctx edits #:label label)
  (when at (select! ctx at)))
(define (select! ctx at)
  (define view (context-view ctx))
  (arrange! (view-change view (with-view (view-of (signal-peek workspace-signal) view) #:selection (selection-cursor at)))))

;; change: (grid alignments row column) -> (values grid alignments row column), the caret's cell being the last two; a grid of #f takes the table away.
(define (change-table! ctx label change)
  (define t (or (table-here ctx) (error "There is no table here.")))
  (define doc (parsed (context-value ctx)))
  (define grid (table-grid t))
  (define place (or (table-position->place t (caret ctx)) '(0 0 0)))
  (define-values (new alignments row column) (change grid (md:table-alignments t) (first place) (second place)))
  (cond
    [new
     (define edits (for/list ([e (in-list (table-grid-edits doc t new #:alignments alignments))]) (list (md:edit-start e) (md:edit-end e) (md:edit-text e))))
     (edit-note! ctx edits #:label label)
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

;; Below the block of the note that the caret is in, or on an empty line where it is, with an empty line around. made: is given the note's line break.
;; within: where in it the caret goes, or #f for after it.
(define (put-below! ctx made within label)
  (define text (document-text (context-value ctx)))
  (define at (caret ctx))
  (define block (findf (lambda (b) (<= (md:block-start b) at (md:block-end b))) (md:document-children (parsed (context-value ctx)))))
  (define place (if block (md:block-end block) at))
  (define before (rope-ref-string text (max 0 (- place 4)) place))
  (define after (rope-ref-string text place (min (rope-length text) (+ place 4))))
  (define break (if (regexp-match? #rx"\r\n" (rope-ref-string text 0 (min 2000 (rope-length text)))) "\r\n" "\n"))
  (define (breaks n) (string-append* (make-list n break)))
  (define lead (cond [(= place 0) ""] [(regexp-match? #px"\n[ \t]*\r?\n$" before) ""] [(regexp-match? #rx"\n$" before) (breaks 1)] [else (breaks 2)]))
  (define trail (cond [(regexp-match? #px"^\r?\n[ \t]*\r?\n" after) ""] [(regexp-match? #px"^\r?\n" after) (breaks 1)] [else (breaks 2)]))
  (define new (made break))
  (change! ctx (list (list place place (string-append lead new trail))) (+ place (string-length lead) (or within (string-length new))) label))

;; ---- charts (markdown-chart.rkt) ----------------------------------------------------------------------

(define chart-kind-type (one-of-type "kind of chart" chart-kind-names))

;; ---- the commands -----------------------------------------------------------------------------------

(define (add-markdown-table-commands!)
(void (register! 'menu 'note-table (menu-title "T&able" 28) #:scope here))
(define-syntax-rule (define-table-command (name argument ...) group order applies title help body)
  (begin
    (define (name ctx argument ...)
  body)
(register! 'command 'name
           (make-command 'name name #:title title #:help help
                         #:applies applies #:arguments '() #:repeatable? #t)
           #:scope here #:doc help)
    (void (register! 'menu-item 'name (menu-item 'name 'note-table group order) #:scope here))))

(define-values (most-columns most-rows) (values 60 500))
(define (insert-table ctx columns rows)
  (define (count n most what) (unless (and (exact-integer? n) (<= 1 n most)) (error (format "A new table can have 1 to ~a ~a." most what))))
  (count columns most-columns "columns")
  (count rows most-rows "rows")
  (put-below! ctx (lambda (break) (new-table (make-list rows (make-list columns "")) #:line-break break)) 3 "Insert Table"))
(register! 'command 'insert-table
           (make-command 'insert-table insert-table #:title "Insert &Table\u2026" #:help "Puts a new, empty table below the paragraph that the caret is in."
                         #:applies in-note?
                         #:arguments (list (make-argument 'columns number-type #:prompt "Number of columns" #:default (lambda (_) 3))
                                           (make-argument 'rows number-type #:prompt "Number of rows" #:default (lambda (_) 3)))
                         #:repeatable? #t)
           #:scope here #:doc "Puts a new, empty table below the paragraph that the caret is in.")
(void (register! 'menu-item 'insert-table (menu-item 'insert-table 'note-table 10 10) #:scope here))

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

(define (blocks-of ctx) (md:document-children (parsed (context-value ctx))))
(define (chart-here ctx)
  (define at (caret ctx))
  (findf (lambda (b) (and (chart-block? b) (<= (md:block-start b) at (md:block-end b)))) (blocks-of ctx)))
(define (table-above ctx) (let ([at (caret ctx)]) (for/or ([b (in-list (blocks-of ctx))]) (and (md:table? b) (<= (md:block-start b) at)))))

;; The line of the chart's block that says this gets another value, or is put in as the first.
(define (set-in-chart! ctx b name value)
  (define text (document-text (context-value ctx)))
  (define found
    (for/or ([l (in-list (md:code-block-lines b))])
      (and (regexp-match? (pregexp (string-append "^\\s*(?i:" name ")\\s*:")) (rope-ref-string text (first l) (second l))) l)))
  (define line (string-append name ": " value))
  (define opened (md:token-start (findf (lambda (t) (eq? (md:token-role t) 'fence)) (md:block-tokens b))))
  (define first-end (+ opened (caar (regexp-match-positions #rx"\r?\n" (rope-ref-string text opened (md:block-end b))))))
  (edit-note! ctx (list (if found (list (first found) (second found) line) (list first-end first-end (string-append "\n" line)))) #:label "Chart"))

(define (title-now ctx)
  (define b (chart-here ctx))
  (define found (and b (assoc "title" (chart-settings (md:document-text (parsed (context-value ctx))) b))))
  (and found (cdr found)))

(define (insert-chart ctx kind)
  (let ([its (chart-here ctx)])
    (cond
      [its (set-in-chart! ctx its "kind" kind)]
      [(not (table-above ctx)) (error "A chart is drawn from the table above it, and there is none.")]
      [else (put-below! ctx (lambda (break) (string-join (list "```chart" (string-append "kind: " kind) "```") break)) #f "Chart")])))
(register! 'command 'insert-chart
           (make-command 'insert-chart insert-chart #:title "C&hart\u2026" #:help "Draws a chart of the table that the caret is in or below, or makes the chart here one of another kind."
                         #:applies in-note? #:arguments (list (make-argument 'kind chart-kind-type #:prompt "Kind of chart")) #:repeatable? #t)
           #:scope here #:doc "Draws a chart of the table that the caret is in or below, or makes the chart here one of another kind.")
(void (register! 'menu-item 'insert-chart (menu-item 'insert-chart 'note-table 10 20) #:scope here))
(define (chart-title ctx title)
  (set-in-chart! ctx (or (chart-here ctx) (error "There is no chart here.")) "title" (string-trim (regexp-replace* #px"\\s+" title " "))))
(register! 'command 'chart-title
           (make-command 'chart-title chart-title #:title "Chart T&itle\u2026" #:help "Gives the chart here a title, which stands above it."
                         #:applies (lambda (ctx) (and (in-note? ctx) (stands-here? ctx 'chart)))
                         #:arguments (list (make-argument 'title string-type #:prompt "Title of the chart" #:default title-now)) #:repeatable? #t)
           #:scope here #:doc "Gives the chart here a title, which stands above it.")
(void (register! 'menu-item 'chart-title (menu-item 'chart-title 'note-table 10 30) #:scope here))

;; ---- diagrams (markdown-diagram.rkt) ------------------------------------------------------------------

(define-table-command (insert-diagram)
  10 40 in-note? "&Diagram" "Puts a small diagram of boxes and arrows here. Its words and links are changed in Show Markdown Source."
  (put-below! ctx (lambda (break) (string-join '("```mermaid" "flowchart TD" "  A[First step] --> B{Good?}" "  B -- yes --> C[Next step]" "  B -- no --> A" "```") break)) #f "Diagram"))
(void))
