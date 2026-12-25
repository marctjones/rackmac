#lang racket/base
;; `(require rackmac/sheets)` in a part with (view elements): CSV and .xlsx files as sheets, and the grid that shows one. Nothing here reads or
;; writes a file. The grid is made here and not by the part, since it asks for every cell that it draws.
(require racket/contract/base racket/list (only-in racket/string non-empty-string? string-join)
         (only-in "../rally/rally/main.rkt" call-after call-soon canvas cell-edit-range cell-edit-text cell-style computed grid-range-bottom grid-range-left grid-range-right grid-range-top grid-source grid-view
                  grid-view-active-cell grid-view-editing? grid-view-scroll-to! grid-view-selected-range grid-view-select! grid-range grid-view?
                  signal signal-map signal-observe! signal-peek signal-ref signal-set! signal-update! signal? while-attached!)
         (only-in "../rally/rally/draw.rkt" draw-image-scaled! fill-rect! gfx-backing-scale)
         (only-in "../rally/rally/element.rkt" draw-text! invalidate! key-event-key shortcut?) (only-in "../rally/rally/editor.rkt" text-style)
         (except-in "../rackmac-sheets/main.rkt" cell-style sheet->csv) (only-in "../rackmac-sheets/main.rkt" [sheet->csv csv:sheet->csv]) (only-in "../rackmac-sheets/formula.rkt" column->letters)
         (only-in "../rackmac-elements/handed.rkt" provide-handed) "../rackmac-kernel/presentation.rkt" (only-in "../rackmac-kernel/presentation-type.rkt" define-presentation-type) (only-in "../rackmac-kernel/command.rkt" context-subject) "../rackmac-kernel/presented.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" rope->string rope-length rope?)
         (only-in "../rackmac-kernel/value.rkt" make-message) (only-in "../rackmac-kernel/window.rkt" kernels-own) "chart-paint.rkt" "elsewhere.rkt" "slide-pictures.rkt" "workspace.rkt")
(define index/c exact-nonnegative-integer?)
(define converted/c (or/c string? (list/c bytes? string?)))
(provide
 bytes->text text->bytes sheet? sheet-name sheet-notes sheet-charts sheet-pictures placed-chart? placed-chart-id placed-picture? workbook? workbook-names
 (contract-out
  ;; Both take their time, on another processor: for a derived or start-work. A string says why it cannot be shown.
  [read-csv-sheet (-> rope? (or/c string? sheet?))]
  [read-workbook-sheets (-> workbook? (or/c string? (listof sheet?)))]
  [workbook-sheets-now (-> workbook? (or/c #f (listof sheet?)))]      ; when they were read
  [bytes->workbook (-> bytes? (or/c string? workbook?))]      ; quick; or why it cannot be opened
  [workbook->bytes (-> workbook? (or/c string? bytes?))]      ; or why it cannot be saved
  ;; The workbook after a change of the sheet with this name, or a string that says why it cannot be made. Its sheets are read then.
  [change-workbook (-> workbook? string? change/c (or/c string? workbook?))]
  [empty-workbook (-> workbook?)]
  [sheet-grid-cell (-> grid-view? (or/c #f (cons/c index/c index/c)))]
  ;; Calls (look! place name text) for each cell with something in it. place: the sheet's name and the cell's row and column, as the file counts them.
  [sheets-look-through (-> (listof sheet?) procedure? void?)]
  [sheet-empty? (-> sheet? boolean?)]                         ; no cell has anything in it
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
  [allowed-value-type any/c]                                  ; of the list of the chosen cell, for a command's argument
  [allowed-value-typed (-> allowed-value? string?)]           ; what is typed for it
  [sheet-comment-after (-> sheet? (or/c #f (cons/c index/c index/c)) (or/c #f (cons/c index/c index/c)))]      ; the next cell with a comment, and from the last one the first
  [sheet-comment-count (-> sheet? index/c)]                   ; of cells that have some
  [sheet-cell-bold? (-> sheet? index/c index/c boolean?)]
  [sheet-cell-content (-> sheet? index/c index/c string?)]    ; the formula, or the whole value
  [sheet-selection (-> sheet? grid-view? any/c)]              ; what is selected, as a value whose text is the cells'; #f for nothing
  [selection-text (-> selected-cells? string?)]
  [selection-html (-> selected-cells? string?)]
  [selection-in (-> any/c any/c)]                             ; the one of these that a command's context-subject has, or #f
  [sheet->csv-bytes (-> sheet? bytes?)]                       ; the cells that show, for a new file
  ;; To another kind of file: (list its-bytes what-to-say), the second in words for the person or ""; or a string that says why not. They take their time.
  [csv->xlsx (-> rope? (or/c #f sheet?) string? converted/c)]        ; given a sheet with the kinds of its columns, and a name for the new one
  [sheets->xlsx (-> bytes? (listof sheet?) converted/c)]             ; given the file that they are from
  [sheet->csv (-> (listof sheet?) string? converted/c)]               ; the one with this name, with what is hidden or filtered out
  [say-what-is-left! (-> string? any)]                                ; in the line of messages, unless there is nothing to say
  [selection-sheet (-> selected-cells? sheet?)]
  [selection-area (-> selected-cells? area?)]
  [selection-active (-> selected-cells? (cons/c index/c index/c))]     ; the cell that has the ring
  ;; A text's table: as it was read, or read at once when it is short; #f for a long one that is still to be read.
  [csv-sheet-now (-> rope? (or/c #f sheet?))]
  [csv-change (-> rope? change/c list?)]                      ; the edits of the text that make the change
  [csv-changed! (-> rope? rope? change/c any)]                ; the first text became the second one by it: the table is then known sooner
  ;; See search in rackmac-sheets/sheet.rkt.
  [sheet-search (->* (sheet? string? #:from (cons/c index/c exact-integer?)) (#:case? boolean? #:whole? boolean? #:column (or/c #f index/c) #:back? boolean?)
                     (or/c #f (cons/c index/c index/c) (vector/c index/c index/c)))]))

;; ---- reading ----------------------------------------------------------------------------------------

;; The tables of the texts that were read, for as long as somebody has the text. The sheets of a workbook are kept in rackmac-sheets/workbook.rkt.
(define tables (make-weak-hasheq))
(define (keep-table! text s) (hash-set! tables text (make-ephemeron text s)) s)
(define (kept-table text) (let ([e (hash-ref tables text #f)]) (and e (ephemeron-value e))))
(define (table-of text) (or (kept-table text) (keep-table! text (csv->sheet (rope->string text)))))
(define read-csv-sheet (kernels-own (lambda (text) (elsewhere 'read-csv (lambda () (table-of text))))))
(define read-at-once 200000)      ; characters
(define csv-sheet-now (kernels-own (lambda (text) (or (kept-table text) (and (<= (rope-length text) read-at-once) (table-of text))))))
(define csv-change (kernels-own (lambda (text change) (csv-edits (rope->string text) change))))
(define csv-changed!
  (kernels-own (lambda (old new change)
                 (define before (and (> (rope-length new) read-at-once) (kept-table old)))
                 (define after (and before (eq? (car change) 'cells) (typed-in-csv before (cadr change))))
                 (when after (keep-table! new after)))))
(define read-workbook-sheets (kernels-own (lambda (w) (elsewhere 'read-workbook (lambda () (read-sheets w))))))
(define workbook-sheets-now (kernels-own (lambda (w) (and (workbook-ready? w) (read-sheets w)))))
(define change-workbook
  (kernels-own
   (lambda (w name change)
     (elsewhere 'change-workbook
                (lambda ()
                  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:user? e))))
                                   (lambda (e) (log-warning "rackmac: a workbook was not changed: ~a" (exn-message e)) "Rackmac cannot make this change. The file is as it was.")])
                    (define now (workbook-changed w name change))
                    (void (read-sheets now))
                    now))))))

(define (bytes->workbook bytes)
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a workbook was not read: ~a" (exn-message e))
                               "This file cannot be read. It is damaged, or it is not a .xlsx file.")])
    (open-workbook bytes)))
(define workbook->bytes
  (kernels-own (lambda (w)
                 (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a workbook was not written: ~a" (exn-message e)) "Rackmac cannot write this .xlsx file. The one on the disk is as it was.")])
                   (workbook-bytes w)))))
(define (empty-workbook) (open-workbook (empty-workbook-bytes)))

;; ---- the grid ---------------------------------------------------------------------------------------

;; now: a signal of the sheet, so that the grid stays, with its place and the keyboard, when something in it changes. changes?: a signal, whether
;; something can be changed. typed!, cleared! and moved! are given places that show, sized! a column and its width once it stays, and says whether
;; that became a change; menu gives a column's actions.
(define (sheet-grid now #:name name #:on-select on-select #:changes? changes? #:on-type typed! #:on-clear cleared! #:on-add added! #:on-move moved! #:on-width [sized! #f] #:column-menu menu)
  (define first-one (signal-peek now))
  (define widths (signal (hasheqv)))  ; those that the person made, by the column's number in the file: a box with each
  (define (sized c w)
    (define its (box w))
    (define column (column-number (signal-peek now) c))
    (define (last-one?) (eq? (hash-ref (signal-peek widths) column #f) its))
    (define (forget!) (when (last-one?) (signal-update! widths (lambda (all) (hash-remove all column)))))
    (signal-update! widths (lambda (all) (hash-set all column its)))
    ;; while the edge is dragged there is one after the other. One that goes into the file is the sheet's own as soon as there is a sheet that has it
    (when sized!
      (call-after 300 (lambda ()
                        (when (last-one?)
                          (define before (signal-peek now))
                          (cond [(not (and (signal-peek changes?) (sized! column w))) (forget!)]
                                [(eq? (signal-peek now) before) (letrec ([stop (signal-observe! now (lambda (_) (stop) (forget!)))]) (void))]
                                [else (forget!)]))))))
  (define (area-of range) (area (grid-range-top range) (grid-range-left range) (grid-range-bottom range) (grid-range-right range)))
  (define (pressed e)
    (and (shortcut? e) (not (grid-view-editing? grid))
         (case (key-event-key e) [(#\c) (do-in-focus! 'copy)] [(#\x) (do-in-focus! 'cut)] [(#\v) (do-in-focus! 'paste)] [else #f])))
  (define grid
    (grid-view #:source (source-of now changes?) #:name name #:grow 1 #:empty "Nothing in it"
               #:frozen-rows (signal-map sheet-frozen-rows now) #:frozen-columns (signal-map columns-held now)
               #:copy #f                 ; the workspace's, which knows formulas and looks
               #:column-width (sheet-width first-one)
               #:column-widths (computed (lambda ()
                                           (define s (signal-ref now))
                                           (for/fold ([all (sheet-widths s)]) ([(c its) (in-hash (signal-ref widths))] #:unless (memv c (vector->list (sheet-hidden-columns s))))
                                             (hash-set all (visible-index (sheet-hidden-columns s) c) (unbox its)))))
               #:on-column-resize sized
               #:row-height (signal-map (lambda (s)
                                          (define-values (heights usual wrapped) (values (sheet-heights s) (sheet-height s) (rows-that-wrap s)))
                                          (if (and (hash-empty? heights) (hash-empty? wrapped)) usual (lambda (r) (or (hash-ref heights r #f) (hash-ref wrapped r #f) usual))))
                                        now)
               #:on-key pressed
               #:on-edit (lambda (e) (typed! (area-of (cell-edit-range e)) (cell-edit-text e)))
               #:on-clear (lambda (range) (when (signal-peek changes?) (cleared! (area-of range))))
               #:on-row-add (and added! (lambda (c text) (added! c text)))
               #:on-column-move (lambda (first last before) (and (signal-peek changes?) (moved! first last before)))
               #:column-menu menu
               #:on-select (lambda (_selection) (on-select))))
  ;; whether a cell can be changed is told to assistive technology, and is no part of the source's revision
  (while-attached! grid
    (lambda ()
      (invalidate! grid '(accessibility))
      (signal-observe! changes? (lambda (_) (invalidate! grid '(accessibility))))))
  grid)
;; How many of the first columns stay while the others scroll: those that the file has frozen, as long as they leave room for the others.
(define most-held 600)       ; pixels
(define (columns-held s)
  (for/fold ([n 0] [wide 0] #:result n) ([c (in-range (sheet-frozen-columns s))])
    (define now (+ wide (hash-ref (sheet-widths s) c (sheet-width s))))
    #:break (> now most-held)
    (values (add1 n) now)))
(define (sheet-grid-go! grid row column)
  (grid-view-select! grid (list 'cell row column))
  (grid-view-scroll-to! grid row column))
(define (sheet-grid-cell grid) (grid-view-active-cell grid))

;; On white where the chart does not say, as in Excel, in a dark window too.
(define (chart-picture p #:height height)
  (define c (placed-chart-chart p))
  (define (draw g w h _look)
    ;; what cannot be drawn is left out, and the rest of the window stays
    (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a chart was not drawn: ~a" (exn-message e)))])
      (when (chart? c) (paint-chart! g c 0 0 w h #:unit pixels-a-point #:ground "#ffffff"))))
  (if height
      (canvas draw #:height (min height (placed-chart-height p)) #:name (chart-words c))
      (canvas draw #:grow 1 #:name (chart-words c))))

;; In its own shape and no larger than in the file, on white as in the word processor. Decoded once it shows, away from the window's thread.
(define (sheet-picture p #:height most)
  (define pictures (make-slide-pictures (hash 'it (placed-picture-picture p))))
  (define-values (wide high) (values (placed-picture-width p) (placed-picture-height p)))
  (define (draw g w h look)
    (define k (min 1 (/ w wide) (/ h high)))
    (define-values (its-w its-h) (values (* k wide) (* k high)))
    (when (positive? k)
      (define-values (picture done?) (slide-picture! pictures 'it (* its-w (gfx-backing-scale g))))
      (cond [picture (fill-rect! g "#ffffff" 0 0 its-w its-h) (draw-image-scaled! g picture 0 0 its-w its-h)]
            [done? (draw-text! g w h "This picture cannot be shown." look)])))
  (define words (placed-picture-words p))
  (define el (canvas draw #:height (min most high) #:name (if (string=? words "") "Picture" words)))
  (while-attached! el
    (lambda ()
      (slide-pictures-wanted! pictures el '(it))
      (slide-pictures-listen! pictures el (lambda () (invalidate! el '(paint))))))
  el)

;; A sheet of Excel's goes on past its last cell; shown are at least so many.
(define-values (least-rows least-columns more-rows) (values 100 26 50))
(define (source-of now changes?)
  (define-syntax-rule (with s body ...) (let ([s (signal-peek now)]) body ...))
  (define styles (make-hash))         ; (cons look colour) -> its cell-style or #f
  (define asked #f)                   ; the looks that were asked about last, and whether they are plain: the first bold cell can come at any time
  (define (plain-now? s)
    (unless (and asked (eq? (car asked) (sheet-looks s))) (set! asked (cons (sheet-looks s) (plain? s))))
    (cdr asked))
  (grid-source #:revision now
               #:rows (lambda () (with s (max (sheet-rows s) (min (max least-rows (+ (sheet-rows s) more-rows)) (sheet-most-rows s)))))
               ;; an empty file has a column to type in
               #:columns (lambda () (with s (max 1 (sheet-columns s) (min (max least-columns (add1 (sheet-columns s))) (sheet-most-columns s)))))
               #:cell (lambda (r c) (with s (cell-text s r c)))
               #:cell-edit-text (lambda (r c) (with s (text-to-edit s r c)))
               #:column-label (lambda (c) (with s (column->letters (column-number s c))))
               #:row-label (lambda (r) (with s (number->string (add1 (row-number s r)))))
               #:align (lambda (r c) (with s (cell-align s (cell-at s r c))))
               #:editable? (lambda (_r _c) (signal-peek changes?))
               #:cell-style (lambda (r c)
                              (define s (signal-peek now))
                              (cond
                                [(plain-now? s) #f]
                                [else
                                 (define found (cell-at s r c))
                                 (define l (look-at s r c found))
                                 (define-values (_text color) (if (real? (and found (cell-value found))) (cell-shown s found) (values #f #f)))
                                 (hash-ref! styles (cons l color) (lambda () (style-of l color)))]))
               #:merges (lambda (range)
                          (with s
                            (if (eq? (sheet-merges s) no-merges)
                                '()
                                (for/list ([m (in-list (merges-in (sheet-merges s) (grid-range-top range) (grid-range-left range) (grid-range-bottom range)
                                                                  (grid-range-right range)))])
                                  (grid-range (merge-top m) (merge-left m) (merge-bottom m) (merge-right m))))))))

;; The rows whose texts go on in more lines are as high as those are, unless the file has a height for them.
(define (rows-that-wrap s)
  (if (for/or ([l (in-vector (sheet-looks s))]) (look-wrap? l))
      (for*/hasheqv ([l (in-vector (sheet-lines s))] #:when (for/or ([c (in-vector (line-cells l))]) (and (cell-value c) (look-wrap? (look-at s (line-row l) (cell-column c) c)))))
        (values (line-row l) 'content))
      (hasheqv)))
;; No cell has a look of its own, as in a CSV file.
(define (plain? s) (not (for/or ([l (in-vector (sheet-looks s))]) (and (style-of l #f) #t))))

;; #f for a look that is only a number format. A colour that the number asks for wins. On a fill without one the ink is black or white, since
;; the window's own may be either.
(define (style-of l number-color)
  (define fill (look-fill l))
  (define color (or number-color (look-color l) (and fill (if (light? fill) "#000000" "#ffffff"))))
  (define size (and (look-size l) (max 1/4 (min 8 (look-size l)))))
  (and (or color fill size (look-bold? l) (look-italic? l) (look-underline? l) (look-strike? l) (look-wrap? l) (not (eq? (look-vertical l) 'bottom)))
       (cell-style #:text (text-style #:color color #:weight (and (look-bold? l) 'bold) #:slant (and (look-italic? l) 'italic)
                                      #:underline (and (look-underline? l) 'line) #:strike (and (look-strike? l) 'line) #:size size)
                   #:fill fill #:wrap? (look-wrap? l) #:vertical-align (look-vertical l))))
(define (light? color)
  (define (channel i) (string->number (substring color i (+ i 2)) 16))
  (> (+ (* 299 (channel 1)) (* 587 (channel 3)) (* 114 (channel 5))) 140000))

;; ---- charts and pictures ----------------------------------------------------------------------------

(define (sheet-empty? s) (zero? (sheet-rows s)))
(define (row-of p) (if (placed-chart? p) (placed-chart-row p) (placed-picture-row p)))
(define (column-of p) (if (placed-chart? p) (placed-chart-column p) (placed-picture-column p)))
(define (sheet-drawings s)
  (sort (append (sheet-charts s) (sheet-pictures s)) (lambda (a b) (or (< (row-of a) (row-of b)) (and (= (row-of a) (row-of b)) (< (column-of a) (column-of b)))))))
(define (drawing-missing p) (let ([its (if (placed-chart? p) (placed-chart-chart p) (placed-picture-picture p))]) (and (string? its) its)))
(define (drawing-place s p) (sheet-place-name s (row-of p) (column-of p)))
(define pixels-a-point 4/3)

;; ---- a cell, and what is selected -------------------------------------------------------------------

(define (sheet-place-name s r c) (string-append (column->letters (column-number s c)) (number->string (add1 (row-number s r)))))
(define sheets-look-through
  (kernels-own
   (lambda (sheets look!)
     (define several? (and (pair? sheets) (pair? (cdr sheets))))
     (for ([s (in-list sheets)] #:unless (or (zero? (sheet-rows s)) (zero? (sheet-columns s))))
       (for-cells s 0 0 (sub1 (sheet-rows s)) (sub1 (sheet-columns s))
                  (lambda (r cell)
                    (define c (cell-column cell))
                    (define-values (text _color) (cell-shown s cell))
                    (unless (string=? text "")
                      (define name (sheet-place-name s r c))
                      (look! (list (sheet-name s) (row-number s r) (column-number s c)) (if several? (string-append (sheet-name s) " " name) name) text))))))))
(define (sheet-cell-content s r c) (cell-content s r c))
(define (sheet-cell-wraps? s r c) (look-wrap? (look-at s r c (cell-at s r c))))
(define (sheet-cell-decimals s r c)
  (define found (cell-at s r c))
  (define m (and found (real? (cell-value found)) (not (date-format? (look-format (look-at s r c found)))) (regexp-match #px"[.]([0-9]+)[^0-9]*$" (cell-text s r c))))
  (if m (string-length (cadr m)) 0))
(define (sheet-cell-comments s r c)
  (for/list ([its (in-list (comments-at s r c))]) (string-append "Comment" (if (string=? (comment-author its) "") "" (string-append " by " (comment-author its))) ": " (comment-text its))))
;; Kernel's own, since a list may be worked out from many cells.
(define (of-rulebook s get r c [none #f]) (if (sheet-rulebook s) ((get (sheet-rulebook s)) (row-number s r) (column-number s c)) none))
(define (sheet-cell-list? s r c) (of-rulebook s rulebook-lists? r c))
(define (sheet-cell-prompt s r c) (of-rulebook s rulebook-prompt r c))
(define sheet-change-answer
  (kernels-own (lambda (s change)
                 (and (sheet-rulebook s) (eq? (car change) 'cells) (= (length (cadr change)) 1)
                      ((rulebook-broken (sheet-rulebook s)) (first (first (cadr change))) (second (first (cadr change))))))))
(struct allowed-value (shown typed)
  #:transparent
  #:methods gen:presentable
  [(define (present-title a) (allowed-value-shown a))
   (define (present-text a) (allowed-value-shown a))])
(define allowed-values
  (kernels-own (lambda (ctx)
                 (define chosen (selection-in (context-subject ctx)))
                 (define at (and chosen (selected-cells-active chosen)))
                 (if at (for/list ([v (in-list (of-rulebook (selected-cells-sheet chosen) rulebook-choices (car at) (cdr at) '()))]) (apply allowed-value v)) '()))))
(define-presentation-type allowed-value
  #:contract allowed-value? #:noun "value" #:examples (list (allowed-value "Tea" "Tea"))
  #:candidates (lambda (ctx) (allowed-values ctx))
  #:doc "One of the values that a .xlsx file allows in the chosen cell.")
(define (comment-said s r c author words)
  (define d (seconds->date (current-seconds) #f))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (list 'comment (row-number s r) (column-number s c) author words
        (format "~a-~a-~aT~a:~a:~a.00" (date-year d) (two (date-month d)) (two (date-day d)) (two (date-hour d)) (two (date-minute d)) (two (date-second d)))))
(define (sheet-comment-count s) (length (comment-places s)))
(define (sheet-comment-after s place)
  (define all (comment-places s))
  (define (after? p) (or (> (car p) (car place)) (and (= (car p) (car place)) (> (cdr p) (cdr place)))))
  (and (pair? all) (or (and place (findf after? all)) (first all))))
(define (sheet-cell-bold? s r c) (look-bold? (look-at s r c (cell-at s r c))))

;; Its text is made only when somebody wants it, such as Copy.
(struct selected-cells (sheet area active)
  #:methods gen:presentable
  [(define (present-title x)
     (define (name r c) (sheet-place-name (selected-cells-sheet x) r c))
     (define a (selected-cells-area x))
     (define-values (first last) (values (name (area-top a) (area-left a)) (name (area-bottom a) (area-right a))))
     (if (string=? first last) first (string-append first ":" last)))
   (define (present-text x)
     (define a (selected-cells-area x))
     (range-text (selected-cells-sheet x) (area-top a) (area-left a) (area-bottom a) (area-right a)))])
(define (sheet-selection s grid)
  (define range (grid-view-selected-range grid))
  (and range (selected-cells s (area (grid-range-top range) (grid-range-left range) (grid-range-bottom range) (grid-range-right range)) (grid-view-active-cell grid))))
(define (selection-text x) (present-text x))
(define selection-html
  (kernels-own (lambda (x)
                 (define a (selected-cells-area x))
                 (range-html (selected-cells-sheet x) (area-top a) (area-left a) (area-bottom a) (area-right a)))))
;; With the mark that tells Excel that it is UTF-8.
(define (csv-bytes s) (string->bytes/utf-8 (string-append "\uFEFF" (csv:sheet->csv s))))
(define sheet->csv-bytes (kernels-own csv-bytes))
(define (new-file sheets) (let-values ([(file words) (new-workbook sheets)]) (list file words)))
(define csv->xlsx
  (kernels-own (lambda (text about name)
                 (define read (or (csv-sheet-now text) (read-csv-sheet text)))
                 (if (string? read)
                     read
                     (elsewhere 'csv->xlsx
                                (lambda ()
                                  (define-values (typed words) (with-typed-columns (struct-copy sheet read [name name] [kinds (if about (sheet-kinds about) (hasheqv))])))
                                  (define made (new-file (list typed)))
                                  (list (first made) (string-join (filter non-empty-string? (list (second made) words)) " "))))))))
;; An .xls that is one of today's files under the old name is the copy itself.
(define sheets->xlsx
  (kernels-own (lambda (bytes sheets)
                 (elsewhere 'sheets->xlsx
                            (lambda () (if (with-handlers ([exn:fail? (lambda (_e) #f)]) (open-workbook bytes)) (list bytes "") (new-file sheets)))))))
(define sheet->csv
  (kernels-own (lambda (sheets name)
                 (define s (findf (lambda (s) (string=? (sheet-name s) name)) sheets))
                 (if s (elsewhere 'sheet->csv (lambda () (list (csv-bytes (or (sheet-whole s) s)) (not-in-csv s (sub1 (length sheets)))))) "This sheet is no longer there."))))
(define (not-in-csv s others)
  (define all (or (sheet-whole s) s))
  (define-values (formulas unknown)
    (for*/fold ([formulas 0] [unknown 0]) ([l (in-vector (sheet-lines all))] [c (in-vector (line-cells l))])
      (values (if (cell-formula c) (add1 formulas) formulas) (if (eq? (cell-value c) '?) (add1 unknown) unknown))))
  (define (some n noun) (and (positive? n) (counted n noun)))
  (define left-out
    (filter values (list "how the cells look" (some formulas "formula") (some (length (sheet-charts s)) "chart") (some (length (sheet-pictures s)) "picture") (some (length (sheet-comments s)) "comment")
                         (case others [(0) #f] [(1) "the other sheet"] [else (format "the ~a other sheets" others)]))))
  (string-append "The CSV file has the values of this sheet, as they are shown. It does not have " (string-join left-out ", " #:before-last " or ") "."
                 (if (positive? unknown) (format " ~a ? for a formula that Rackmac cannot work out." (if (= unknown 1) "1 cell has" (format "~a cells have" unknown))) "")
                 (if (sheet-whole s) (if (= (sheet-rows all) (sheet-rows s)) (if (= (sheet-columns all) (sheet-columns s)) "" " Its hidden columns are in it.") " Its hidden rows are in it.") "")))
;; After the message of what it is about, such as a file that opens.
(define (say-what-is-left! words)
  (unless (string=? words "") (call-soon (lambda () (change-workspace! (message-change (make-message words #:level 'warning)))))))
(define selection-sheet selected-cells-sheet)
(define selection-area selected-cells-area)
(define selection-active selected-cells-active)
(define (selection-in s)
  (and (subject? s)
       (for/first ([p (in-list (subject-selection s))] #:when (and (presented? p) (selected-cells? (presented-value p)))) (presented-value p))))

(define (sheet-search s words #:from from #:case? [case? #f] #:whole? [whole? #f] #:column [column #f] #:back? [back? #f])
  (search s words #:from from #:case? case? #:whole? whole? #:column column #:back? back? #:cells 5000))

;; ---- actions ----------------------------------------------------------------------------------------

;; Those of rackmac-sheets/actions.rkt, which may take longer than a part's own work.
(define-syntax-rule (provide-as-kernels (its name) ...)
  (begin (define its (kernels-own name)) ... (provide (rename-out [its name] ...))))
(provide area area? area-top area-left area-bottom area-right condition condition? condition-column condition-test condition-words change/c)
(provide-as-kernels (its-typed typed) (its-cleared cleared) (its-with-look with-look) (its-rows-inserted rows-inserted) (its-rows-deleted rows-deleted) (its-columns-inserted columns-inserted)
                    (its-columns-deleted columns-deleted) (its-columns-put columns-put) (its-filled filled) (its-table-at table-at) (its-rows-to-order rows-to-order) (its-has-headings? has-headings?)
                    (its-sorted sorted) (its-repeated-rows repeated-rows) (its-rows-gone rows-gone) (its-pasted pasted) (its-clipboard-cells clipboard-cells)
                    (its-replaced replaced) (its-column-split column-split) (its-columns-merged columns-merged) (its-filtered filtered) (its-with-kinds with-kinds) (its-charted charted) (its-summed summed) (its-totals totals)
                    (its-cells-to-merge cells-to-merge) (its-cells-to-unmerge cells-to-unmerge) (its-choices-at choices-at) (its-filter-chosen filter-chosen) (its-filters-cleared filters-cleared) (its-rows-to-hide rows-to-hide) (its-columns-to-hide columns-to-hide))
(provide filter-choices? filter-choices-heading filter-choices-keys filter-counts)
(provide row-number column-number sheet-rows sheet-columns sheet-frozen-rows cell-text)

;; (sheet-grid signal #:name string #:on-select (lambda () any) ...) -> the element. (sheet-grid-go! grid row column): selects a cell and shows it.
;; (chart-picture placed-chart #:height h) -> the element that draws it, as wide as it is made; #:height #f for all the room there is.
;; (sheet-picture placed-picture #:height h) -> the element that draws it, at most so high.
(provide-handed sheet-grid sheet-grid-go! chart-picture sheet-picture)
