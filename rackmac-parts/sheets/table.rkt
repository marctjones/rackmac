#lang rackmac/part
;; Sheets in a pane: a line with the whole content of the chosen cell, the table with its charts and pictures beside it, and the sheets' tabs below. Bars above it are for
;; finding, sorting and the filter. The pane stays as it is while cells change, so that the table keeps its place and the keyboard.
(require racket/list racket/match racket/string rackmac/elements rackmac/sheets rackmac/shell "bars.rkt" "chosen.rkt" "drawings.rkt" "find.rkt" "grid.rkt")
(provide table-view)

;; now: gives the sheets of a document's value, a list, or #f while they are still to be read. name: under which what was computed from the document is, such as
;; a string that says why there are none. adds?: whether a row is added by typing in a line after the last. to-read?: whether nothing can be changed.
(define (table-view p now name #:adds? [adds? #f] #:to-read? [to-read? #f])
  (element-view "Table" (lambda () (table p now name adds? to-read?))))

;; What there is to show. sheets: with current? #f they are those of before a change, until the new ones are read.
(struct shown-now (sheets current?) #:transparent)

(define (table p sheets-of name adds? to-read?)
  (define before #f)
  (define read
    (signal-map (lambda (value all)
                  (define sheets (sheets-of value))
                  (define computed (and all (hash-ref all name #f)))
                  (cond [sheets (set! before sheets) (shown-now sheets #t)]
                        [(string? computed) computed]
                        [before (shown-now before #f)]
                        [else #f]))
                (document-pane-value p) (document-pane-derived p)))
  (define places (make-hash))         ; the name of a sheet -> its chosen cell, for when the pane is made again
  (define shown (signal 0))           ; each pane has its own, as the one of before still follows its sheets for a moment
  (define names #f)
  ;; to where the person was when the file was closed, as far as it is still there
  (define (go-back! sheets)
    (match ((document-pane-place-left p))
      [(list (? string? name) row column)
       (define i (index-where sheets (lambda (s) (equal? (sheet-name s) name))))
       (when i
         (define cell (and row column (cell-numbered (list-ref sheets i) row column)))
         (when cell (hash-set! places name cell))
         (set! shown (signal i)))]
      [_ (void)]))
  ;; made again only when there are other sheets than before, or one has its first chart or picture
  (signal-view #:grow 1 (signal-map (lambda (r) (if (shown-now? r) (map (lambda (s) (list (sheet-name s) (null? (sheet-drawings s)) (only-charts? s))) (shown-now-sheets r)) r)) read)
               (lambda (now)
                 (cond [(not now) (said-instead "Reading the file\u2026")]
                       [(string? now) (said-instead now)]
                       [else
                        (define its (map car now))
                        (define (new? n) (not (member n names)))
                        (unless names (go-back! (shown-now-sheets (signal-peek read))))
                        (define before (and names (< (signal-peek shown) (length names)) (list-ref names (signal-peek shown))))
                        (set! shown (signal (cond [(and names (> (length its) (length names))) (or (index-where its new?) 0)]                    ; the new one
                                                  [(and names (equal? (sort its string<?) (sort names string<?)) (index-of its before)) => values]      ; the same in another order
                                                  [else (signal-peek shown)])))
                        ;; its first cell is chosen, so that the menus work on it at once
                        (when names (for ([n (in-list its)] #:when (new? n)) (hash-ref! places n '(0 . 0))))
                        (set! names its)
                        (sheets-pane p read shown places adds? to-read?)]))))
;; "B7", "B7, a formula", or "B3 to C5 selected".
(define (heard-words s cell chosen)
  (define area (and chosen (selection-area chosen)))
  (cond [(not cell) ""]
        [(and area (not (and (= (area-top area) (area-bottom area)) (= (area-left area) (area-right area))))) (string-append (string-replace (area-name s area) ":" " to ") " selected")]
        [else
         (define name (sheet-place-name s (car cell) (cdr cell)))
         (if (string-prefix? (sheet-cell-content s (car cell) (cdr cell)) "=") (string-append name ", a formula") name)]))
(define (said-instead words) (column #:grow 1 #:padding 24 (text words #:wrap? #t #:live 'polite)))

;; first: the first row that it is about, as the file counts; the ones above are headings and always show. pickeds: see bars.rkt.
(struct filtering (first pickeds) #:transparent)

(define (sheets-pane p read shown places adds? to-read?)
  (define sheets (signal-map (lambda (r) (if (shown-now? r) (shown-now-sheets r) '())) read))
  (define current? (signal-map (lambda (r) (and (shown-now? r) (shown-now-current? r))) read))
  (define changes? (if to-read? (signal #f) current?))
  (define count (length (signal-peek sheets)))
  (when (>= (signal-peek shown) count) (signal-set! shown 0))
  (define filters (signal (hasheqv)))       ; the number of a sheet -> its filtering
  (define kinds (signal (hasheqv)))         ; the number of a sheet -> the kinds that were given to its columns, by heading or, without headings, by number
  (define said (signal ""))
  (define place (signal ""))
  (define heard (signal ""))         ; which cells are selected, for who hears the table: an empty cell says nothing of itself
  (define content (signal ""))
  (define added-up (signal ""))      ; of several selected cells
  (define comments (signal ""))      ; at the chosen cell
  (define prompt (signal ""))        ; what the file says at it
  (define listed? (signal #f))       ; whether it has a list to choose from

  ;; Each sheet as its table has it: without the rows that its filter leaves out. The last one stands for a sheet that is just gone.
  (define last-ones (make-hasheqv))
  (define whole
    (for/list ([i (in-range count)])
      (signal-map (lambda (all) (when (< i (length all)) (hash-set! last-ones i (list-ref all i))) (hash-ref last-ones i)) sheets)))
  (define showing (for/list ([s (in-list whole)] [i (in-naturals)]) (signal-map (lambda (s all kinds) (without-filtered (with-given-kinds s (hash-ref kinds i #f)) (hash-ref all i #f))) s filters kinds)))
  ;; the cells that the assistant's last request changed: a list of (list sheet's-name row column), as they are in the file
  (define marked
    (signal-map (lambda (all)
                  (define its (and all (hash-ref all 'assistant-changes #f)))
                  (for/fold ([by-sheet (hash)]) ([m (in-list (if (list? its) its '()))])
                    (hash-update by-sheet (first m) (lambda (cells) (hash-set cells (cons (second m) (third m)) #t)) (hash))))
                (document-pane-derived p)))
  (define (number) (signal-peek shown))
  (define (whole-now) (signal-peek (list-ref whole (number))))
  (define (sheet-now) (signal-peek (list-ref showing (number))))
  (define grids (make-hasheqv))       ; made when their sheet is first chosen, and kept
  (define finishers (make-hasheqv))   ; for each of them, what puts into the file what is not there yet
  (define (grid-now) (grid-of (number)))

  ;; ---- changes: made by the command change-sheet, for the sheet that shows
  (define (change! change label)
    (define answer (and change ((document-pane-run! p) 'change-sheet (list (sheet-name (sheet-now)) change) label)))
    ;; after the ring has moved on, which empties the line
    (cond [(string? answer) (call-soon (lambda () (signal-set! said answer)))]
          [change (call-soon (lambda () (let ([words (sheet-change-answer (whole-now) change)]) (when words (signal-set! said words)))))])
    (set! last-answer answer)
    answer)
  ;; what became of the last change: 'done, 'running, why it was refused, or #f when there was nothing to change
  (define last-answer #f)
  (define (finish-typing!)
    (set! last-answer #f)
    (for ([finish! (in-list (hash-values finishers))]) (finish!))
    (and (memq last-answer '(#f done)) #t))
  (define (grid-of i)
    (or (hash-ref grids i #f)
        (let* ([now (list-ref showing i)] [s (signal-peek now)])
          (define-values (grid finish!)
            (sheet-grid now #:name (if (string=? (sheet-name s) "") "Table" (sheet-name s)) #:on-select tell! #:changes? changes? #:marked (signal-map (lambda (s all) (hash-ref all (sheet-name s) (hash))) now marked)
                        #:on-type (lambda (where text) (change! (typed (sheet-now) where text) "Typing"))
                        #:on-clear (lambda (where) (change! (cleared (sheet-now) where) "Clear"))
                        #:on-add (and adds? (lambda (c text) (let ([r (sheet-rows (whole-now))]) (change! (typed (whole-now) (area r c r c) text) "New Row"))))
                        #:on-move (lambda (first last before) (change! (columns-put (sheet-now) first last before) "Move Columns") #t)
                        #:on-width (and (not adds?) (lambda (column width) (not (string? (change! (list 'widths (list (cons column width))) "Column Width")))))
                        #:column-menu column-menu
                        #:on-copy (lambda () (let ([chosen (cells-chosen (sheet-now) (grid-now))]) (when chosen (copy! chosen))))
                        #:on-cut cut!))
          (hash-set! finishers i finish!)
          (hash-set! grids i grid)
          ((document-pane-attach! p) grid)
          (define before (hash-ref places (sheet-name s) #f))
          (when before (call-soon (lambda () (sheet-grid-go! grid (car before) (cdr before)))))
          grid)))
  (define (go-to! i r c)
    (hash-set! places (sheet-name (signal-peek (list-ref showing i))) (cons r c))      ; where a table begins that is made only now
    (unless (= i (number)) (signal-set! asking #f) (signal-set! shown i))
    (sheet-grid-go! (grid-of i) r c))
  (define (paste! text)
    (define chosen (cells-chosen (sheet-now) (grid-now)))
    (when (and chosen (signal-peek changes?)) (change! (pasted (sheet-now) (selection-area chosen) (clipboard-cells text)) "Paste")))
  (define (copy! chosen) (set-clipboard! (clip (as-text (selection-text chosen)) (as-html (selection-html chosen)))))
  (define (cut!)
    (define chosen (cells-chosen (sheet-now) (grid-now)))
    (when (and chosen (signal-peek changes?))
      (copy! chosen)
      (change! (cleared (sheet-now) (selection-area chosen)) "Cut")))

  ;; ---- the bar for sorting, the filter or splitting, one at a time
  (define asking (signal #f))         ; what makes the bar's element, or #f
  (define (close-bar!) (signal-set! asking #f) (focus! (grid-now)))
  (define (with-table ask)            ; ask: is given the sheet as it shows, the area with the headings and the chosen column's place in it
    (define cell (or (sheet-grid-cell (grid-now)) '(0 . 0)))
    (define s (sheet-now))
    (define where (table-at s (car cell) (cdr cell)))
    (ask s where (max 0 (min (- (area-right where) (area-left where)) (- (cdr cell) (area-left where))))))
  (define (ask-sort!)
    (with-table
     (lambda (s where at)
       (define names (column-names s where))
       (signal-set! asking
                    (lambda ()
                      (sort-bar names at
                                (lambda (keys)
                                  (define now (sheet-now))
                                  (define chosen (cells-chosen now (grid-now)))
                                  (define-values (rows _headings?) (rows-to-order now (if chosen (selection-area chosen) where) (cons (area-top where) (area-left where))))
                                  (change! (sorted now rows (for/list ([k (in-list keys)]) (cons (+ (area-left where) (car k)) (cdr k)))) "Sort"))
                                close-bar!))))))
  (define (ask-filter!)
    (with-table
     (lambda (s where at)
       (define i (number))
       (define headings? (has-headings? s where))
       (define before (hash-ref (signal-peek filters) i #f))
       (define first-row (if before (filtering-first before) (row-number s (+ (area-top where) (if headings? 1 0)))))
       (define left (area-left where))
       (define (in-file p) (picked (column-number s (+ left (picked-column p))) (picked-test p) (picked-words p)))
       (define (in-bar p) (picked (max 0 (- (picked-column p) (column-number s left))) (picked-test p) (picked-words p)))
       (define now (if before (map in-bar (filtering-pickeds before)) (list (picked at 'contains ""))))
       (signal-set! asking
                    (lambda ()
                      (filter-bar (column-names s where) now
                                  (lambda (its) (signal-update! filters (lambda (all) (if (null? its) (hash-remove all i) (hash-set all i (filtering first-row (map in-file its)))))))
                                  counted close-bar!))))))
  ;; The file's own filter, which is a change of the file.
  (define its-own? (and (not adds?) (not to-read?)))
  (define (ask-values!)
    (define cell (or (sheet-grid-cell (grid-now)) '(0 . 0)))
    (define s (sheet-now))
    (define choices (and (signal-peek changes?) (choices-at s (car cell) (cdr cell))))
    (cond
      [choices
       (define letters (column-letters (column-number s (cdr cell))))
       (define heading (filter-choices-heading choices))
       (signal-set! asking
                    (lambda ()
                      (values-bar (if (string=? heading "") (string-append "column " letters) heading) (filter-choices-keys choices)
                                  (lambda (keys)
                                    ;; asked anew when the sheet has changed meanwhile, as other values may be there
                                    (cond [(not (eq? s (sheet-now))) (ask-values!) (signal-set! said "The sheet has changed. Choose the values again.")]
                                          [(string? (change! (filter-chosen choices keys) "Filter")) (void)]
                                          [else (close-bar!)]))
                                  close-bar!)))]
      [else (signal-set! said "There are no rows here to filter.")]))
  (define counted
    (signal-map (lambda (i filters all)
                  (define f (hash-ref filters i #f))
                  (define own (and (< i (length all)) (filter-counts (list-ref all i))))
                  (cond [(and (not f) own) (format "~a of ~a rows" (car own) (cdr own))]
                        [(not f) ""]
                        [else
                         (define rows (- (sheet-rows (signal-peek (list-ref whole i))) (filtering-first f)))
                         (format "~a of ~a rows" (max 0 (- (sheet-rows (signal-peek (list-ref showing i))) (filtering-first f))) (max 0 rows))]))
                shown filters sheets))
  (define (clear-filter!)
    (signal-update! filters (lambda (all) (hash-remove all (number))))
    (signal-set! asking #f)
    (define own (and its-own? (filters-cleared (sheet-now))))
    (when own (change! own "Clear Filter")))
  (define (ask-split!)
    (define cell (sheet-grid-cell (grid-now)))
    (when cell
      (define name (string-append "column " (column-letters (column-number (sheet-now) (cdr cell)))))
      (signal-set! asking
                   (lambda ()
                     (split-bar name
                                (lambda (separator)
                                  (define s (whole-now))
                                  (define where (table-at s 0 0))
                                  (define heading (and (has-headings? s where) (cell-text s 0 (cdr cell))))
                                  (change! (column-split s (cdr cell) separator heading) "Split Column"))
                                close-bar!)))))
  (define (ask-kind!)
    (define cell (sheet-grid-cell (grid-now)))
    (when cell
      (define i (number))
      (define key (kind-key (whole-now) (cdr cell)))
      (define its (hash-ref (signal-peek kinds) i (hash)))
      (signal-set! asking
                   (lambda ()
                     (kind-bar (string-append "column " (column-letters (cdr cell))) (kind-in its (whole-now) (cdr cell))
                               (lambda (kind) (signal-update! kinds (lambda (all) (hash-update all i (lambda (its) (if kind (hash-set its key kind) (hash-remove (hash-remove its (cell-text (whole-now) 0 (cdr cell))) (cdr cell)))) (hash)))))
                               close-bar!)))))
  (define (remove-repeated!)
    (define s (sheet-now))
    (define chosen (cells-chosen s (grid-now)))
    (when chosen
      (define-values (rows _headings?) (rows-to-order s (selection-area chosen) (selection-active chosen)))
      (define gone (repeated-rows s rows))
      (unless (null? gone) (change! (rows-gone gone) "Remove Duplicate Rows"))
      (signal-set! said (case (length gone) [(0) "No row is there twice."] [(1) "1 duplicate row was removed."] [else (format "~a duplicate rows were removed." (length gone))]))))
  (define (column-menu c)
    (define (run name)
      (lambda ()
        (define chosen (cells-chosen (sheet-now) (grid-now)))
        (unless (and chosen (<= (area-left (selection-area chosen)) c (area-right (selection-area chosen))))
          (sheet-grid-go! (grid-now) (if chosen (car (selection-active chosen)) 0) c))
        ((document-pane-run! p) name)))
    (define (at-column! ask) (sheet-grid-go! (grid-now) (car (or (sheet-grid-cell (grid-now)) '(0 . 0))) c) (ask))
    (define filter-it (action 'filter "Filter\u2026" #:run (lambda () (at-column! ask-filter!))))
    (define by-values (if its-own? (list (action 'filter-values "Filter by Values\u2026" #:run (lambda () (at-column! ask-values!)))) '()))
    (if to-read?
        (list filter-it)
        (list* (action 'sort-up "Sort A to Z" #:run (run 'sheet-sort-up))
              (action 'sort-down "Sort Z to A" #:run (run 'sheet-sort-down))
              (append by-values (list filter-it
              menu-separator
              (action 'insert-left "Insert Column Left" #:run (run 'sheet-column-left))
              (action 'insert-right "Insert Column Right" #:run (run 'sheet-column-right))
              (action 'delete "Delete Column" #:run (run 'sheet-delete-columns)))))))

  (define (delete-chart! p) (change! (list 'delete-chart (placed-chart-id p)) "Delete Chart"))
  ;; The table, and the sheet's charts and pictures at its right; a sheet that is only charts has no table. Pictures alone, such as a logo, take less of the room.
  (define panes (make-hasheqv))
  (define charts? (signal #t))
  (define (pane-of i)
    (or (hash-ref panes i #f)
        (let* ([s (signal-peek (list-ref whole i))] [drawings (sheet-drawings s)]
               [its (signal-view #:grow 1 (signal-map sheet-drawings (list-ref showing i)) (lambda (drawings) (drawings-pane (signal-peek (list-ref showing i)) drawings delete-chart!)))]
               [made (cond [(null? drawings) (grid-of i)]
                           [(only-charts? s) its]
                           [else (row #:grow 1 #:align 'stretch
                                      (column #:grow (if (null? (sheet-charts s)) 6 3) #:align 'stretch (grid-of i))
                                      (column #:grow 2 #:align 'stretch #:visible? charts? its))])])
          (hash-set! panes i made)
          made)))

  ;; Says what is chosen in the sheet that shows: here, and to the window for Copy and the menus. While a change is still being read nothing is chosen, as
  ;; it would be changed at the places of before.
  (define (tell!)
    (define s (sheet-now))
    (define grid (grid-now))
    (define cell (sheet-grid-cell grid))
    (when cell (hash-set! places (sheet-name s) cell))
    (signal-set! place (if cell (sheet-place-name s (car cell) (cdr cell)) ""))
    (signal-set! content (if cell (one-line (sheet-cell-content s (car cell) (cdr cell))) ""))
    (signal-set! comments (if cell (string-join (sheet-cell-comments s (car cell) (cdr cell)) "\n") ""))
    (signal-set! prompt (or (and cell (sheet-cell-prompt s (car cell) (cdr cell))) ""))
    (signal-set! listed? (and cell (signal-peek changes?) (sheet-cell-list? s (car cell) (cdr cell))))
    (define chosen (cells-chosen s grid))
    (define its (and chosen (totals s (selection-area chosen))))
    (signal-set! heard (heard-words s cell chosen))
    (signal-set! added-up (cond [(or (not its) (zero? (car its))) ""]
                                [(zero? (cadr its)) (format "Count: ~a" (car its))]
                                [else (format "Sum: ~a   Average: ~a   Count: ~a" (caddr its) (cadddr its) (car its))]))
    (signal-set! said "")
    (when (signal-peek current?) ((document-pane-keep-place! p) (list (sheet-name s) (and cell (row-number s (car cell))) (and cell (column-number s (cdr cell))))))
    ((document-pane-chosen! p) (and (signal-peek current?) chosen (chosen-cells chosen))))

  (define (next-comment!)
    (define next (sheet-comment-after (sheet-now) (sheet-grid-cell (grid-now))))
    (cond [next (sheet-grid-go! (grid-now) (car next) (cdr next)) (focus! (grid-now))]
          [else (signal-set! said "There are no comments on this sheet.")]))
  (define commented (signal-map (lambda (i all) (if (< i (length all)) (sheet-comment-count (list-ref all i)) 0)) shown sheets))
  (define find (make-finder (lambda () (map signal-peek showing)) number go-to! grid-now change! #:replaces? (not to-read?)))
  (define notes (signal-map (lambda (i all) (if (< i (length all)) (string-join (sheet-notes (list-ref all i)) " ") "")) shown sheets))
  (define pane
    (column #:grow 1 #:align 'stretch
            (finder-bar find)
            (signal-view asking (lambda (make) (if make (make) (row))))
            (row #:padding 6 #:gap 8 #:align 'center
                 (text place #:width 72 #:name heard #:live 'polite)
                 (text content #:grow 1 #:tooltip (signal-map (lambda (s) (if (string=? s "") #f s)) content))
                 (button "Choose\u2026" #:action (lambda () ((document-pane-run! p) 'sheet-choose)) #:visible? listed? #:tooltip "Shows the values that the file allows in this cell")
                 (text said #:live 'polite)
                 (text added-up #:foreground 'text-2)
                 (text counted #:foreground 'text-2)
                 (button (signal-map (lambda (n) (if (= n 1) "1 Comment" (format "~a Comments" n))) commented) #:action next-comment! #:visible? (signal-map positive? commented)
                         #:tooltip "Goes to the next cell with a comment")
                 (button (signal-map (lambda (on? i all) (string-append (if on? "Hide " "Show ") (if (< i (length all)) (drawings-words (list-ref all i)) "Charts"))) charts? shown sheets) #:action (lambda () (signal-set! charts? (not (signal-peek charts?))))
                         #:visible? (signal-map (lambda (i all) (and (< i (length all)) (let ([s (list-ref all i)]) (and (pair? (sheet-drawings s)) (not (only-charts? s)))))) shown sheets)))
            (column #:visible? (signal-map (lambda (s) (not (string=? s ""))) prompt) #:padding 6 (text prompt #:wrap? #t #:live 'polite))
            (column #:visible? (signal-map (lambda (s) (not (string=? s ""))) comments) #:padding 6 (text comments #:wrap? #t #:live 'polite))
            (column #:visible? (signal-map (lambda (s) (not (string=? s ""))) notes) #:padding 6 (text notes #:wrap? #t))
            (signal-view #:grow 1 shown pane-of)
            (if (> count 1)
                (tabs (for/list ([s (in-list (signal-peek sheets))]) (tab (sheet-name s) (lambda () (row))))
                      #:selected shown #:on-change (lambda (i) (signal-set! asking #f) (signal-set! shown i)) #:name "Sheets")
                (row))))
  ;; place: as sheets-look-through names it
  (define (go-to-place! place)
    (define-values (name row column) (apply values place))
    (define i (index-where showing (lambda (s) (string=? (sheet-name (signal-peek s)) name))))
    (when i
      (define s (signal-peek (list-ref showing i)))
      (define cell (and row column (cell-numbered s row column)))
      (focus! (grid-now))      ; the table of another sheet takes the keyboard from it, once it is in the window
      (cond [cell (go-to! i (car cell) (cdr cell))]
            [(not row) (signal-set! shown i)]       ; kept of a sheet without cells
            [else (signal-set! shown i) (call-soon (lambda () (signal-set! said "That cell does not show. It may be hidden, or left out by the filter.")))])))
  (while-attached! pane
    (lambda ()
      ((document-pane-goes! p) go-to-place!)
      ((document-pane-commands! p)
       (hasheq 'finish-typing finish-typing! 'find-in-text (finder-show! find) 'find-next (finder-next! find) 'find-previous (finder-previous! find) 'copy (lambda () (let ([chosen (cells-chosen (sheet-now) (grid-now))]) (when chosen (copy! chosen)))) 'cut cut! 'paste paste!
               'sheet-sort ask-sort! 'sheet-filter ask-filter! 'sheet-filter-values ask-values! 'sheet-clear-filter clear-filter! 'sheet-split ask-split! 'sheet-kind ask-kind! 'sheet-repeated-rows remove-repeated! 'sheet-next-comment next-comment!))
      (tell!)
      (define stops (for/list ([s (in-list (list* shown current? showing))]) (signal-observe! s (lambda (_) (tell!)))))
      (lambda () (for ([stop (in-list stops)]) (stop)))))
  pane)

;; Under its heading a kind stays with a column that moves; without headings it stays with the place.
(define (kind-key s column) (if (has-headings? s (table-at s 0 0)) (cell-text s 0 column) column))
(define (kind-in its s column) (or (hash-ref its (cell-text s 0 column) #f) (hash-ref its column #f)))
(define (with-given-kinds s its)
  (if (and its (positive? (hash-count its)))
      (with-kinds s (for/fold ([kinds (hasheqv)]) ([c (in-range (sheet-columns s))]) (let ([kind (kind-in its s c)]) (if kind (hash-set kinds c kind) kinds))))
      s))
(define (without-filtered s f)
  (if f
      (filtered s (filtering-first f) (for/list ([p (in-list (filtering-pickeds f))]) (condition (picked-column p) (picked-test p) (picked-words p))))
      s))

;; The cell that has these numbers in the file, as the sheet has it now, or #f where it does not show.
(define (cell-numbered s row column)
  (define r (for/first ([r (in-range (sheet-rows s))] #:when (= (row-number s r) row)) r))
  (define c (for/first ([c (in-range (sheet-columns s))] #:when (= (column-number s c) column)) c))
  (and r c (cons r c)))
(define (only-charts? s) (and (sheet-empty? s) (pair? (sheet-charts s)) (null? (sheet-pictures s))))
(define (drawings-words s) (cond [(null? (sheet-pictures s)) "Charts"] [(null? (sheet-charts s)) "Pictures"] [else "Charts and Pictures"]))
;; Each under the name of the cell that it begins in. A chart that fills its sheet has all the room.
(define (drawings-pane s drawings delete!)
  (define alone? (and (only-charts? s) (null? (cdr drawings))))
  (define (shown p height)
    (cond [(drawing-missing p) => (lambda (why) (text why #:wrap? #t))]
          [(placed-picture? p) (sheet-picture p #:height height)]
          [else (chart-picture p #:height height)]))
  (if alone?
      (column #:grow 1 #:align 'stretch #:padding 12 (shown (car drawings) #f))
      (scroll-area #:grow 1
                   (apply column #:align 'stretch #:padding 12 #:gap 12
                          (for/list ([p (in-list drawings)])
                            (define name (string-append (if (placed-picture? p) "Picture at " "Chart at ") (drawing-place s p)))
                            (column #:align 'stretch #:gap 4
                                    (row #:align 'center
                                         (text name #:grow 1)
                                         (if (and (placed-chart? p) (placed-chart-id p)) (icon-button 'delete #:name (string-append "Delete " name) #:action (lambda () (delete! p))) (row)))
                                    (shown p 420)))))))

(define longest 2000)     ; characters of a cell in the line above the table
(define (one-line s) (string-replace (if (> (string-length s) longest) (string-append (substring s 0 longest) "\u2026") s) "\n" " "))
