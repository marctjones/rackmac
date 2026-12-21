#lang racket/base
;; A CSV or TSV file in a tab: document<%> and document-view<%> as a grid over the tab's text
;; (TEXT-ENGINE-DESIGN §4.5 and §10, question 2, owner 2026-12-13: "View over text"; the old 2026-12-13 plan §2.3, D5b).
;; No window here: the grid is made by table-grid.rkt (Rally's data grid) through `table-view-maker`, so
;; everything below (selection, every edit, undo, copy and paste, Save) runs and is tested without one.
;;
;; The text is the one truth. The document holds a rackmac-text editor-state (in a shared document, view.rkt's
;; `shared-doc`, which a text view could show too) whose text is the file's characters exactly, and whose
;; structure field holds the CSV tree (table/csv-structure.rkt: records and fields with their ranges).
;; The grid keeps no model of its own: it reads cells from the tree and the text, and every command is a list
;; of replacements on the text (table-codec.rkt) dispatched as ONE transaction, so:
;;   - Save writes the text back (byte for byte when nothing was edited; an edit changes only what it touched);
;;   - Undo and Redo are the state's history: whatever view made an edit, one Undo takes it back;
;;   - the grid redraws from a watcher on the shared document, so an undo, a redo or an edit from elsewhere
;;     repaints it and puts the active cell where the edit was.
;;
;; The selection is cells: a rectangle with an anchor and a focus (the active cell). It is kept in the state
;; too, as the text range from the first selected field's start to the last one's end, so Find and Replace
;; read positions in the text, and Undo, which puts the selection back as it was, gives the cells back.
;; `document-text` is the file's text (what word count, Find and the Library's index read).
;;
;; What is not text: whether the first row is a header (shown in bold, kept on top when sorting) is the
;; document's own flag, on when opened, and toggling it is no edit and no undo step.
(require racket/class racket/list racket/string
         (only-in "../../host.rkt" clipboard-text set-clipboard-text!)
         "../../document.rkt" "../../document-view.rkt" "../../hook.rkt" (only-in "../../editor.rkt" message)
         "../../text-lib.rkt"
         (only-in "../../text-engine/view-core.rkt" make-shared-doc shared-doc-state doc-dispatch! doc-watch!)
         (only-in "../../text-engine/structure.rkt" structure-field state-structure structure-tree
                  structure-provider-transaction)
         "csv-structure.rkt" "table-codec.rkt"
         (only-in "delimited.rkt" read-delimited tsv-dialect)
         (only-in "../../table/model.rkt" table-texts))
(provide table-document% table-view-maker table-clipboard-writer table-clipboard-reader
         table-document-of column-label cells->tsv tsv->rows)

;; (document parent) -> the view: an object answering refresh!, show-selection!, focus-grid! and
;; release!, whose get-element is the Rally element the window shows; set by table-grid.rkt.
(define table-view-maker (make-parameter #f))
;; The clipboard, through the host (rackmac/host.rkt); parameters so tests never touch the real one.
(define table-clipboard-writer (make-parameter (lambda (s time) (set-clipboard-text! s))))
(define table-clipboard-reader (make-parameter (lambda () (clipboard-text))))

;; Tab b's table document, or #f (another kind of tab, or a file shown as text).
(define (table-document-of b)
  (define d (buffer-document b))
  (and (is-a? d table-document%) d))

;; A, B, … Z, AA, AB, … as a spreadsheet names its columns.
(define (column-label i)
  (let loop ([n i] [acc '()])
    (define acc2 (cons (integer->char (+ 65 (remainder n 26))) acc))
    (if (< n 26) (list->string acc2) (loop (sub1 (quotient n 26)) acc2))))

;; Excel's clipboard text: cells joined by tabs and rows by newlines, a cell with a tab, line break or
;; quote in quotes with its quotes doubled.
(define (cells->tsv rows)
  (string-join
   (for/list ([r (in-list rows)])
     (string-join (for/list ([s (in-list r)])
                    (if (regexp-match? #rx"[\t\r\n\"]" s)
                        (string-append "\"" (string-replace s "\"" "\"\"") "\"")
                        s))
                  "\t"))
   "\n"))
;; The cells of pasted text, as a list of rows of strings; a final line break does not make an empty row.
(define (tsv->rows text)
  (define s (regexp-replace* #rx"\r\n?" text "\n"))
  (define t (if (and (positive? (string-length s)) (char=? (string-ref s (sub1 (string-length s))) #\newline))
                (substring s 0 (sub1 (string-length s)))
                s))
  (define-values (tbl problem) (read-delimited t #:dialect tsv-dialect #:header-rows 0))
  (table-texts tbl))

;; The state a file's text starts in: undo, and the structure field on the CSV provider for the file's
;; extension (a .tsv breaks a tie between delimiters toward tab).
(define (initial-state str provider)
  (define s (make-editor-state str #:extensions (list (history-extension) structure-field)))
  (apply-transaction s (structure-provider-transaction s provider)))

(define table-document%
  (class* object% (document-view<%>)
    (super-new)
    ;; tab: the buffer% this document is attached to. text: the file's characters (a string), line endings as
    ;; the file has them. enc: the file's encoding (fileio.rkt). extension: "csv", "tsv"... or #f.
    (init-field tab text [enc 'utf-8] [extension #f])
    (define provider (table-structure-provider-for-extension extension))
    (define sd (make-shared-doc (initial-state text provider) #:guard (lambda (tr) (edit-allowed?))))
    (set! text #f)                     ; the state holds it now
    (define saved-node (history-current (state-history (shared-doc-state sd))))
    (define forced-modified? #f)
    (define version 0)
    (define view #f)
    (define header? #t)
    (define own? #f)                   ; a transaction of this document's own is being dispatched
    ;; selection: the active cell (ar, ac), which typing edits and Shift-arrows keep, and the corner the
    ;; Shift-arrows move (fr, fc): Excel's and Numbers' model, and Rally's grid-selection's
    (define ar 0) (define ac 0) (define fr 0) (define fc 0)

    ;; ---- the state ----
    (define/public (get-tab) tab)
    ;; own-text: its document-text is the tab's text, which the tab's text% does not hold (buffer-caret.rkt's
    ;; buffer-text asks here: word count, a reader of an open file). Not `text`: not edited by position.
    (define/public (document-capabilities) '(own-text))
    (define/public (get-shared-doc) sd)
    (define/public (get-state) (shared-doc-state sd))
    (define (st) (shared-doc-state sd))
    (define (txt) (editor-state-text (st)))
    (define (tree) (structure-tree (state-structure (st))))
    (define style+eol #f)              ; the quoting style and line ending, read once from the file
    (define (dialect)
      (define tr (tree))
      (unless style+eol
        (define d (table-dialect-of (txt) tr))
        (set! style+eol (cons (table-dialect-style d) (table-dialect-eol d))))
      (table-dialect (csv-tree-delimiter tr) (car style+eol) (cdr style+eol)))
    ;; The position of a quote that never closes, or #f (lang-table.rkt then shows the file as text).
    (define/public (unclosed-quote-position) (csv-tree-unclosed (tree)))
    (define/public (unclosed-quote-sentence)
      (define p (unclosed-quote-position))
      (and p (unclosed-quote-note (txt) p)))
    ;; The line ending most records have (the tab's `eol`, for what reads it).
    (define/public (file-eol) (table-dialect-eol (dialect)))

    ;; ---- what the view and the commands read ----
    (define cols-tree #f) (define cols 0)
    (define/public (nrows) (csv-record-count (tree)))
    (define/public (ncols)
      (define tr (tree))
      (unless (eq? tr cols-tree) (set! cols (table-columns tr)) (set! cols-tree tr))
      cols)
    (define/public (cell-text r c) (table-cell-value (txt) (tree) r c))
    (define/public (header-row? r) (and header? (= r 0)))
    (define/public (current-view) view)
    (define (clamp-selection!)
      (define nr (max 1 (nrows))) (define nc (max 1 (ncols)))
      (define (cr r) (max 0 (min (sub1 nr) r))) (define (cc c) (max 0 (min (sub1 nc) c)))
      (set! ar (cr ar)) (set! fr (cr fr)) (set! ac (cc ac)) (set! fc (cc fc)))
    ;; the selected rectangle: (values first-row first-col last-row last-col)
    (define/public (selection-range)
      (values (min ar fr) (min ac fc) (max ar fr) (max ac fc)))
    (define/public (active-cell) (values ar ac))
    (define/public (selection-anchor) (values ar ac))
    (define/public (selection-focus) (values fr fc))
    (define/public (selection-count)
      (define-values (r0 c0 r1 c1) (selection-range))
      (* (add1 (- r1 r0)) (add1 (- c1 c0))))
    ;; Selects cell (r, c); with extend? the anchor stays and the rectangle grows to it.
    (define/public (select-cell! r c #:extend? [extend? #f])
      (set! fr r) (set! fc c)
      (unless extend? (set! ar r) (set! ac c))
      (clamp-selection!)
      (selection-changed!))
;; The selection the grid reports: the active cell (r, c) and the far corner (er, ec).
    (define/public (set-selection! r c er ec)
      (set! ar r) (set! ac c) (set! fr er) (set! fc ec)
      (clamp-selection!)
      (selection-changed!))
    ;; Selects whole rows or columns (a click on a header).
    (define/public (select-rows! a b)
      (set! ar (min a b)) (set! fr (max a b)) (set! ac 0) (set! fc (max 0 (sub1 (ncols))))
      (clamp-selection!) (selection-changed!))
    (define/public (select-columns! a b)
      (set! ac (min a b)) (set! fc (max a b)) (set! ar 0) (set! fr (max 0 (sub1 (nrows))))
      (clamp-selection!) (selection-changed!))
    (define/public (select-all)
      (set! ar 0) (set! ac 0) (set! fr (max 0 (sub1 (nrows)))) (set! fc (max 0 (sub1 (ncols))))
      (selection-changed!))
    (define (selection-changed!)
      (sync-selection!)
      (when view (send view show-selection!))
      (run-hook 'status-changed))

    ;; Cells and positions. A cell's range is its field's (quotes included); a cell past a short record's
    ;; last field is at the record's end.
    (define (cell-range r c)
      (define tr (tree))
      (cond [(>= r (csv-record-count tr)) (let ([n (text-length (txt))]) (cons n n))]
            [(< c (csv-record-field-count tr r)) (csv-field-range tr r c)]
            [else (let ([e (csv-record-end tr r)]) (cons e e))]))
    (define (cell-at pos)                 ; (values row column), or (values 0 0) in an empty text
      (define tr (tree))
      (define r (csv-record-index-at tr pos))
      (if r (values r (csv-field-index-at tr r pos)) (values 0 0)))
    ;; The state's selection: the selected cells' text, from the first one's start to the last one's end.
    (define (sync-selection!)
      (define-values (r0 c0 r1 c1) (selection-range))
      (define from (car (cell-range r0 c0)))
      (define to (max from (cdr (cell-range r1 c1))))
      (define m (selection-main (editor-state-selection (st))))
      (unless (and (= from (sel-range-from m)) (= to (sel-range-to m)))
        (own-dispatch! (make-transaction (st) #:selection (selection-single from to)))))
    ;; The cells the state's selection covers (after an undo or redo, or Find): its ends' cells.
    (define (cells-from-state!)
      (define m (selection-main (editor-state-selection (st))))
      (define from (sel-range-from m)) (define to (sel-range-to m))
      (define-values (r0 c0) (cell-at from))
      (define-values (r1 c1) (cell-at (if (> to from) (sub1 to) from)))
      (set! ar r0) (set! ac c0) (set! fr r1) (set! fc c1)
      (clamp-selection!))

    ;; ---- edits ----
    (define (own-dispatch! tr)
      (dynamic-wind (lambda () (set! own? #t)) (lambda () (doc-dispatch! sd tr)) (lambda () (set! own? #f))))
    ;; The one door for the grid's edits: `build` gets the text, the tree and the dialect and gives the
    ;; replacements (table-codec.rkt), or a string saying why not (said, nothing changes). One transaction,
    ;; one undo step. `select` then places the selection. -> #t when the text changed.
    (define/public (run-edit! build #:select [select #f])
      (cond
        [(read-only-reason) => (lambda (why) (message "~a" why) #f)]
        [else
         (define specs (build (txt) (tree) (dialect)))
         (cond
           [(string? specs) (message "~a" specs) #f]
           [(null? specs) #f]
           [else
            (sync-selection!)              ; what Undo gives back
            (define s (st))
            (define cs (changes (editor-state-length s) specs))
            (define at (changes-map-pos cs (car (car specs)) #:side 'before))
            (define new (own-dispatch! (make-transaction s #:changes cs #:selection (selection-cursor at)
                                                         #:annotations (list (cons user-event-annotation 'input)))))
            (cond
              [new (when select (select))
                   (clamp-selection!)
                   (sync-selection!)
                   (when view (send view refresh!))
                   #t]
              [else #f])])]))
    ;; After every change to the shared document, whoever made it.
    (define (on-change old new tr)
      (when (transaction-doc-changed? tr)
        (set! version (add1 version))
        (note-modified!)
        (run-hook 'text-changed tab))
      (unless own?
        (cells-from-state!)
        (when view (if (transaction-doc-changed? tr) (send view refresh!) (send view show-selection!))))
      (run-hook 'status-changed))
    (doc-watch! sd on-change)
    (define (edit-allowed?)
      (define why (read-only-reason))
      (when why (message "~a" why))
      (not why))

    (define/public (can-undo?) (history-can-undo? (state-history (st))))
    (define/public (can-redo?) (history-can-redo? (state-history (st))))
    (define/public (undo)
      (define tr (and (edit-allowed?) (undo-transaction (st))))
      (when tr (doc-dispatch! sd tr))
      (void))
    (define/public (redo)
      (define tr (and (edit-allowed?) (redo-transaction (st))))
      (when tr (doc-dispatch! sd tr))
      (void))

    ;; One cell's text (the editor committed). Nothing happens when it is unchanged.
    (define/public (set-cell-text! r c value)
      (and (not (equal? value (cell-text r c)))
           (run-edit! (lambda (t tr d) (set-cells-edit t tr d (list (list r c value)))))))
;; One text in every cell of rows r0..r1 and columns c0..c1 (the grid's Mod-Return), one undo step.
    (define/public (set-range-text! r0 c0 r1 c1 value)
      (run-edit! (lambda (t tr d)
                   (set-cells-edit t tr d (for*/list ([r (in-range r0 (add1 r1))] [c (in-range c0 (add1 c1))])
                                            (list r c value))))))
    ;; Empties the selected cells, one undo step.
    (define/public (clear-selection!)
      (define-values (r0 c0 r1 c1) (selection-range))
      (run-edit! (lambda (t tr d)
                   (set-cells-edit t tr d (for*/list ([r (in-range r0 (add1 r1))] [c (in-range c0 (add1 c1))])
                                            (list r c ""))))))

    ;; Rows. The names are the Table menu's.
    (define/public (insert-rows! where)
      (define-values (r0 c0 r1 c1) (selection-range))
      (define n (add1 (- r1 r0)))
      (define pos (if (eq? where 'above) r0 (min (nrows) (add1 r1))))
      (run-edit! (lambda (t tr d) (insert-rows-edit t tr d pos n (ncols)))
                 #:select (lambda () (set! ar pos) (set! fr (+ pos n -1)) (set! ac 0) (set! fc (max 0 (sub1 (ncols)))))))
    (define/public (delete-rows!)
      (define-values (r0 c0 r1 c1) (selection-range))
      (cond
        [(>= (- r1 r0 -1) (nrows)) (message "A table keeps at least one row.") #f]
        [else (run-edit! (lambda (t tr d) (delete-rows-edit t tr d r0 (add1 (- r1 r0))))
                         #:select (lambda () (set! fr (max 0 (min r0 (sub1 (nrows))))) (set! ar fr)))]))
    (define/public (move-rows! dir)       ; 'up or 'down
      (define-values (r0 c0 r1 c1) (selection-range))
      (define n (add1 (- r1 r0)))
      (define to (if (eq? dir 'up) (sub1 r0) (add1 r0)))
      (and (<= 0 to) (<= (+ to n) (nrows))
           (run-edit! (lambda (t tr d) (move-rows-edit t tr d r0 n to))
                      #:select (lambda () (set! ar (+ ar (- to r0))) (set! fr (+ fr (- to r0)))))))
    ;; Columns.
    (define/public (insert-columns! where)
      (define-values (r0 c0 r1 c1) (selection-range))
      (define n (add1 (- c1 c0)))
      (define pos (if (eq? where 'left) c0 (add1 c1)))
      (run-edit! (lambda (t tr d) (insert-columns-edit t tr d pos n))
                 #:select (lambda () (set! ac pos) (set! fc (+ pos n -1)) (set! ar 0) (set! fr (max 0 (sub1 (nrows)))))))
    (define/public (delete-columns!)
      (define-values (r0 c0 r1 c1) (selection-range))
      (cond
        [(>= (- c1 c0 -1) (ncols)) (message "A table keeps at least one column.") #f]
        [else (run-edit! (lambda (t tr d) (delete-columns-edit t tr d c0 (add1 (- c1 c0))))
                         #:select (lambda () (set! fc (max 0 (min c0 (sub1 (ncols))))) (set! ac fc)))]))
    (define/public (move-columns! dir)    ; 'left or 'right
      (define-values (r0 c0 r1 c1) (selection-range))
      (define n (add1 (- c1 c0)))
      (define to (if (eq? dir 'left) (sub1 c0) (add1 c0)))
      (and (<= 0 to) (<= (+ to n) (ncols))
           (run-edit! (lambda (t tr d) (move-columns-edit t tr d c0 n to))
                      #:select (lambda () (set! ac (+ ac (- to c0))) (set! fc (+ fc (- to c0)))))))
    ;; Sorts the rows below the header by the active cell's column.
    (define/public (sort-by-column! [ascending? #t])
      (define c ac)
      (run-edit! (lambda (t tr d) (sort-rows-edit t tr d (if header? 1 0) c ascending?))))
    ;; The first row as a header row, or an ordinary one: the document's flag, not the text's.
    (define/public (header-row-on?) header?)
    (define/public (set-header-row! on?)
      (set! header? (and on? #t))
      (when view (send view refresh!))
      (run-hook 'status-changed))

    ;; ---- the clipboard ----
    (define (selected-rows)
      (define-values (r0 c0 r1 c1) (selection-range))
      (for/list ([r (in-range r0 (add1 r1))])
        (for/list ([c (in-range c0 (add1 c1))]) (cell-text r c))))
    (define/public (copy [extend? #f] [time 0] [start 'start] [end 'end])
      (define t (cells->tsv (selected-rows)))
      ((table-clipboard-writer) t time)
      (run-hook 'text-copied this t))
    (define/public (cut . _)
      (copy)
      (clear-selection!))
    ;; Pastes cell text into the table from the active cell, as Excel does: a block fills the cells it
    ;; covers, and the table grows by the rows and columns it needs. One value into a selected range fills
    ;; the range. One undo step.
    (define/public (paste . _)
      (define t ((table-clipboard-reader)))
      (when (and (string? t) (not (string=? t "")))
        (paste-rows! (tsv->rows t))))
    (define/public (paste-rows! rows)
      (define-values (r0 c0 r1 c1) (selection-range))
      (define single? (and (= 1 (length rows)) (= 1 (length (car rows)))))
      (define block
        (if (and single? (> (selection-count) 1))
            (for/list ([r (in-range r0 (add1 r1))]) (for/list ([c (in-range c0 (add1 c1))]) (caar rows)))
            rows))
      (define h (length block))
      (define w (for/fold ([m 0]) ([r (in-list block)]) (max m (length r))))
      (run-edit! (lambda (t tr d)
                   (set-cells-edit t tr d (for*/list ([(row i) (in-indexed block)] [(s j) (in-indexed row)])
                                            (list (+ r0 i) (+ c0 j) s))))
                 #:select (lambda () (set! ar r0) (set! ac c0) (set! fr (+ r0 h -1)) (set! fc (+ c0 w -1)))))

    ;; ---- positions: Find and Replace, and the commands that type ----
    ;; The field holding [s, e] whole: (list row column from to), or #f.
    (define (field-holding s e)
      (define tr (tree))
      (define r (csv-record-index-at tr s))
      (and r (<= (csv-record-start tr r) s)
           (let* ([c (csv-field-index-at tr r s)] [f (csv-field-range tr r c)])
             (and (<= (car f) s) (<= e (cdr f)) (list r c (car f) (cdr f))))))
    ;; The field's text with [s, e) replaced by str, as the cell's new value.
    (define (splice-field in s e str)
      (define raw (text-ref-string (txt) (caddr in) (cadddr in)))
      (define off (caddr in))
      (csv-token-value (string-append (substring raw 0 (- s off)) str (substring raw (- e off)))))
    ;; With positions inside one field, the cell's text changes there ("Open" in "Open matter" replaced
    ;; leaves " matter"; the field is written by the quoting rules). A range across fields is an edit of the
    ;; text itself (Replace All gives the whole text back). Without positions: the active cell, or a block
    ;; pasted from the active cell.
    (define/public (insert str [start 'same] [end 'same] [scroll? #t])
      (define e (if (number? end) end start))
      (define in (and (number? start) (field-holding start e)))
      (cond
        [in (set-cell-text! (car in) (cadr in) (splice-field in start e str))]
        [(and (number? start) (number? end) (< start end))
         (run-edit! (lambda (t tr d) (replace-range-edit t start end str)))]
        [(regexp-match? #rx"[\t\r\n]" str) (paste-rows! (tsv->rows str))]
        [(> (selection-count) 1) (paste-rows! (list (list str)))]
        [else (set-cell-text! ar ac str)]))
    (define/public (delete [start 'start] [end 'back])
      (define in (and (number? start) (number? end) (field-holding start end)))
      (cond
        [in (set-cell-text! (car in) (cadr in) (splice-field in start end ""))]
        [(and (number? start) (number? end) (< start end))
         (run-edit! (lambda (t tr d) (replace-range-edit t start end "")))]
        [else (clear-selection!)]))
    ;; the find bar brackets its edits in these; each of the grid's edits is one transaction already
    (define/public (begin-edit-sequence . _) (void))
    (define/public (end-edit-sequence . _) (void))

    (define/public (document-text [start 0] [end 'eof] #:keep-positions? [keep? #f])
      (define len (text-length (txt)))
      (define e (if (eq? end 'eof) len (min end len)))
      (text-ref-string (txt) (max 0 (min start e)) e))
    (define/public (get-start-position) (sel-range-from (selection-main (editor-state-selection (st)))))
    (define/public (get-end-position) (sel-range-to (selection-main (editor-state-selection (st)))))
    ;; A match Find selected: the text from start to end selected in the state, and its cell active.
    (define/public (set-position start [end 'same] . _)
      (define len (text-length (txt)))
      (define s (max 0 (min start len)))
      (define e (if (number? end) (max s (min end len)) s))
      (define-values (r c) (cell-at s))
      (set! ar r) (set! ac c) (set! fr r) (set! fc c)
      (clamp-selection!)
      (own-dispatch! (make-transaction (st) #:selection (selection-single s e)))
      (when view (send view show-selection!))
      (run-hook 'status-changed))
    (define/public (last-position) (text-length (txt)))
    (define/public (find-string str [direction 'forward] [start 'start] [end 'eof] [get-start? #t] [case? #t])
      (define text (document-text))
      (define len (string-length text))
      (define from (if (eq? start 'start) (if (eq? direction 'forward) (get-end-position) (get-start-position)) start))
      (define hay (if case? text (string-downcase text)))
      (define needle (if case? str (string-downcase str)))
      (define n (string-length needle))
      (define to (if (eq? end 'eof) (if (eq? direction 'forward) len 0) end))
      (define hit
        (if (eq? direction 'forward)
            (for/first ([i (in-range from (add1 (- to n)))] #:when (string=? (substring hay i (+ i n)) needle)) i)
            (for/first ([i (in-range (- from n) (sub1 to) -1)] #:when (and (>= i 0) (string=? (substring hay i (+ i n)) needle))) i)))
      (and hit (if get-start? hit (+ hit n))))

    ;; ---- the file ----
    ;; What Save writes: the text, in the file's encoding, its line endings as they are. No side effect
    ;; (backups call it too).
    (define/public (file-bytes) (table-file-bytes (text->string (txt)) enc))
    (define/public (file-encoding) enc)
    ;; After a save: what is on disk is this state. The modified state is the history's position, so
    ;; undoing back to the saved step clears the tab's dot.
    (define/public (note-saved!)
      (set! saved-node (history-current (state-history (st))))
      (set! forced-modified? #f)
      (note-modified!))
    (define/public (is-modified?)
      (or forced-modified? (not (eqv? (history-current (state-history (st))) saved-node))))
    (define/public (set-modified m) (if m (set! forced-modified? #t) (note-saved!)) (note-modified!))
    (define (note-modified!)
      (when (object-method-arity-includes? tab 'modified-changed! 0)   ; the tab runs its hook
        (send tab modified-changed!))
      (run-hook 'status-changed))
    (define/public (edit-version) version)
    (define/public (read-only-reason) (send tab read-only-reason))
    (define/public (can-do-edit-operation? op [recursive? #t])
      (cond
        [(read-only-reason) (and (memq op '(copy select-all)) #t)]
        [(eq? op 'undo) (can-undo?)]
        [(eq? op 'redo) (can-redo?)]
        [else #t]))
    (define/public (take-focus!) (when view (send view focus-grid!)))

    ;; ---- document-view<%> ----
    (define/public (make-view parent)
      (define maker (table-view-maker))
      (unless maker (raise-arguments-error 'make-view "no table view is installed (table-grid.rkt)"))
      (set! view (maker this parent))
      view)
    (define/public (release-view!)
      (when view (send view release!) (set! view #f)))
    (define/public (print-document!) (void))
    ;; No headings in a grid (document-view<%>; #560).
    (define/public (document-outline) '())

    (sync-selection!)))
