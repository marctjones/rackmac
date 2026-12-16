#lang racket/base
;; A table in a tab (docs/TABULAR-MODE-DESIGN.md §2.5 and §8's tab-surface): document<%> and document-view<%>
;; over the generic table model (rackmac/table/), which owns the document (DESIGN.md §1, item 1). No Cocoa
;; here: the grid is made by table-view.rkt through `table-view-maker`, so everything below (selection,
;; every edit, undo, copy and paste, Save) runs and is tested without a window.
;;
;; The selection is cells, never offsets: a rectangle with an anchor and a focus (the active cell).
;; `document-text` is the table's tab-separated projection (one line per row), which is what word count,
;; Find and the Library's index read; positions into it are converted to cells only for Find.
;;
;; Every edit is one operation of table/ops.rkt, applied in place; applying returns its inverse, and the
;; undo log is a stack of those (§2.4). A refusal (a sort across a merged cell, say) says why and changes
;; nothing. The tab's own text is not rewritten on every edit (a million rows would make that the cost of a
;; keystroke): it is derived at load and after Save, for what reads a buffer.
(require racket/class racket/list racket/string racket/gui/base
         "document.rkt" "document-view.rkt" "hook.rkt" (only-in "editor.rkt" message)
         "table/model.rkt" "table/ops.rkt" "table/delimited.rkt" "table-codec.rkt")
(provide table-document% table-view-maker table-clipboard-writer table-clipboard-reader
         table-document-of column-label cells->tsv tsv->rows)

;; (document parent) -> the view, a panel%; set by table-view.rkt.
(define table-view-maker (make-parameter #f))
;; The clipboard, parameters so tests never touch the real one.
(define table-clipboard-writer
  (make-parameter (lambda (s time) (send the-clipboard set-clipboard-string s time))))
(define table-clipboard-reader
  (make-parameter (lambda () (send the-clipboard get-clipboard-string 0))))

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

(define table-document%
  (class* object% (document-view<%>)
    (super-new)
    ;; tab: the buffer% this document is attached to. table: the model. enc: the file's encoding (fileio.rkt).
    (init-field tab table enc)
    (define saved-version (table-version table))
    (define undo-stack '())            ; inverse operations, newest first
    (define redo-stack '())
    (define forced-modified? #f)
    (define mirroring? #f)
    (define view #f)
    ;; selection: anchor (ar, ac) and focus (fr, fc) = the active cell
    (define ar 0) (define ac 0) (define fr 0) (define fc 0)
    (define last-write #f)             ; (vector version text slice) of the latest file-bytes

    ;; ---- what the view and the commands read ----
    (define/public (get-table) table)
    (define/public (get-tab) tab)
    (define/public (nrows) (table-nrows table))
    (define/public (ncols) (table-ncols table))
    (define/public (cell-text r c) (table-cell-text table r c))
    (define/public (header-row? r) (< r (table-header-rows table)))
    (define/public (current-view) view)
    (define (clamp-selection!)
      (define nr (max 1 (table-nrows table))) (define nc (max 1 (table-ncols table)))
      (define (cr r) (max 0 (min (sub1 nr) r))) (define (cc c) (max 0 (min (sub1 nc) c)))
      (set! ar (cr ar)) (set! fr (cr fr)) (set! ac (cc ac)) (set! fc (cc fc)))
    ;; the selected rectangle: (values first-row first-col last-row last-col)
    (define/public (selection-range)
      (values (min ar fr) (min ac fc) (max ar fr) (max ac fc)))
    (define/public (active-cell) (values fr fc))
    (define/public (selection-anchor) (values ar ac))
    (define/public (selection-count)
      (define-values (r0 c0 r1 c1) (selection-range))
      (* (add1 (- r1 r0)) (add1 (- c1 c0))))
    ;; Selects cell (r, c); with extend? the anchor stays and the rectangle grows to it.
    (define/public (select-cell! r c #:extend? [extend? #f])
      (set! fr r) (set! fc c)
      (unless extend? (set! ar r) (set! ac c))
      (clamp-selection!)
      (selection-changed!))
    ;; Selects whole rows or columns (a click on a header).
    (define/public (select-rows! a b)
      (set! ar (min a b)) (set! fr (max a b)) (set! ac 0) (set! fc (max 0 (sub1 (table-ncols table))))
      (clamp-selection!) (selection-changed!))
    (define/public (select-columns! a b)
      (set! ac (min a b)) (set! fc (max a b)) (set! ar 0) (set! fr (max 0 (sub1 (table-nrows table))))
      (clamp-selection!) (selection-changed!))
    (define/public (select-all)
      (set! ar 0) (set! ac 0) (set! fr (max 0 (sub1 (table-nrows table)))) (set! fc (max 0 (sub1 (table-ncols table))))
      (selection-changed!))
    (define (selection-changed!)
      (when view (send view show-selection!))
      (run-hook 'status-changed))

    ;; ---- operations ----
    ;; The one door for edits: `build` makes the operation against the table as it is now; it may refuse
    ;; (said, nothing changes). One undo step. -> #t when the table changed.
    (define/public (run-op! build #:select [select #f])
      (cond
        [(read-only-reason) => (lambda (why) (message "~a" why) #f)]
        [else
         (define o (try-op build))
         (cond
           [(refusal? o) (message "~a" (refusal-reason o)) #f]
           [(op-empty? o) #f]
           [else
            (define-values (inverse ch) (apply-op! table o))
            (set! undo-stack (cons inverse undo-stack))
            (set! redo-stack '())
            (when select (select))
            (after-change!)
            #t])]))
    (define (after-change!)
      (clamp-selection!)
      (note-modified!)
      (when view (send view refresh!)))
    (define/public (can-undo?) (pair? undo-stack))
    (define/public (can-redo?) (pair? redo-stack))
    (define/public (undo)
      (when (pair? undo-stack)
        (define o (car undo-stack))
        (set! undo-stack (cdr undo-stack))
        (define-values (inverse ch) (apply-op! table o))
        (set! redo-stack (cons inverse redo-stack))
        (after-change!)))
    (define/public (redo)
      (when (pair? redo-stack)
        (define o (car redo-stack))
        (set! redo-stack (cdr redo-stack))
        (define-values (inverse ch) (apply-op! table o))
        (set! undo-stack (cons inverse undo-stack))
        (after-change!)))

    ;; One cell's text (the editor committed). Nothing happens when it is unchanged.
    (define/public (set-cell-text! r c text)
      (and (not (equal? text (table-cell-text table r c)))
           (run-op! (lambda () (op:set-cells table (list (list r c text)))))))
    ;; Empties the selected cells, one undo step.
    (define/public (clear-selection!)
      (define-values (r0 c0 r1 c1) (selection-range))
      (run-op! (lambda ()
                 (op:set-cells table
                               (for*/list ([r (in-range r0 (add1 r1))] [c (in-range c0 (add1 c1))]
                                           #:unless (equal? "" (table-cell-text table r c)))
                                 (list r c ""))))))

    ;; Rows. The names are the Table menu's.
    (define/public (insert-rows! where)
      (define-values (r0 c0 r1 c1) (selection-range))
      (define n (add1 (- r1 r0)))
      (define pos (if (eq? where 'above) r0 (add1 r1)))
      (run-op! (lambda () (op:insert-rows table pos n))
               #:select (lambda () (set! ar pos) (set! fr (+ pos n -1)) (set! ac 0) (set! fc (max 0 (sub1 (table-ncols table)))))))
    (define/public (delete-rows!)
      (define-values (r0 c0 r1 c1) (selection-range))
      (cond
        [(>= (- r1 r0 -1) (table-nrows table)) (message "A table keeps at least one row.") #f]
        [else (run-op! (lambda () (op:delete-rows table r0 (add1 (- r1 r0))))
                       #:select (lambda () (set! fr (min r0 (- (table-nrows table) 1))) (set! fr (max 0 fr)) (set! ar fr)))]))
    (define/public (move-rows! dir)       ; 'up or 'down
      (define-values (r0 c0 r1 c1) (selection-range))
      (define n (add1 (- r1 r0)))
      (define to (if (eq? dir 'up) (sub1 r0) (add1 r0)))
      (and (<= 0 to) (<= (+ to n) (table-nrows table))
           (run-op! (lambda () (op:move-rows table r0 n to))
                    #:select (lambda () (set! ar (+ ar (- to r0))) (set! fr (+ fr (- to r0)))))))
    ;; Columns.
    (define/public (insert-columns! where)
      (define-values (r0 c0 r1 c1) (selection-range))
      (define n (add1 (- c1 c0)))
      (define pos (if (eq? where 'left) c0 (add1 c1)))
      (run-op! (lambda () (op:insert-columns table pos n))
               #:select (lambda () (set! ac pos) (set! fc (+ pos n -1)) (set! ar 0) (set! fr (max 0 (sub1 (table-nrows table)))))))
    (define/public (delete-columns!)
      (define-values (r0 c0 r1 c1) (selection-range))
      (cond
        [(>= (- c1 c0 -1) (table-ncols table)) (message "A table keeps at least one column.") #f]
        [else (run-op! (lambda () (op:delete-columns table c0 (add1 (- c1 c0))))
                       #:select (lambda () (set! fc (max 0 (min c0 (- (table-ncols table) 1)))) (set! ac fc)))]))
    (define/public (move-columns! dir)    ; 'left or 'right
      (define-values (r0 c0 r1 c1) (selection-range))
      (define n (add1 (- c1 c0)))
      (define to (if (eq? dir 'left) (sub1 c0) (add1 c0)))
      (and (<= 0 to) (<= (+ to n) (table-ncols table))
           (run-op! (lambda () (op:move-columns table c0 n to))
                    #:select (lambda () (set! ac (+ ac (- to c0))) (set! fc (+ fc (- to c0)))))))
    ;; Sorts the rows below the header by the active cell's column; the selection follows the active column.
    (define/public (sort-by-column! [ascending? #t])
      (define c fc)
      (run-op! (lambda () (op:sort-rows table (list (list c (if ascending? 'ascending 'descending)))))))
    ;; The first row as a header row, or an ordinary one.
    (define/public (header-row-on?) (positive? (table-header-rows table)))
    (define/public (set-header-row! on?)
      (run-op! (lambda () (op:set-header-rows table (if on? (min 1 (table-nrows table)) 0)))))

    ;; ---- the clipboard ----
    (define (selected-rows)
      (define-values (r0 c0 r1 c1) (selection-range))
      (for/list ([r (in-range r0 (add1 r1))])
        (for/list ([c (in-range c0 (add1 c1))]) (table-cell-text table r c))))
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
      (define extra-rows (max 0 (- (+ r0 h) (table-nrows table))))
      (define extra-cols (max 0 (- (+ c0 w) (table-ncols table))))
      (run-op! (lambda ()
                 (op:sequence
                  table
                  (append
                   (if (> extra-cols 0) (list (lambda (t) (op:insert-columns t (table-ncols t) extra-cols))) '())
                   (if (> extra-rows 0) (list (lambda (t) (op:insert-rows t (table-nrows t) extra-rows))) '())
                   (list (lambda (t)
                           (op:set-cells t (for*/list ([(row i) (in-parallel (in-list block) (in-naturals))] [(s j) (in-parallel (in-list row) (in-naturals))]
                                                       #:unless (equal? s (table-cell-text t (+ r0 i) (+ c0 j))))
                                             (list (+ r0 i) (+ c0 j) s))))))
                  #:kind 'paste))
               #:select (lambda ()
                          (set! ar r0) (set! ac c0) (set! fr (+ r0 h -1)) (set! fc (+ c0 w -1)))))
    ;; Typing and Replace call these with an offset range of the projection. A range inside one cell edits that
    ;; cell's text only ("Open" in "Open matter" replaced leaves " matter"); anything else is the active cell(s).
    (define (range-in-cell start end)       ; (list r c from to) in the cell's own text, or #f
      (and (number? start)
           (let-values ([(r c) (offset->cell start)])
             (define off (cell-offset r c))
             (define len (string-length (table-cell-text table r c)))
             (define e (if (number? end) end start))
             (and (<= off start) (<= start e) (<= e (+ off len))
                  (list r c (- start off) (- e off))))))
    (define/public (insert str [start 'same] [end 'same] [scroll? #t])
      (define in (range-in-cell start end))
      (cond
        [in (define old (table-cell-text table (car in) (cadr in)))
            (set-cell-text! (car in) (cadr in) (string-append (substring old 0 (caddr in)) str (substring old (cadddr in))))]
        [(and (number? start) (number? end) (< start end)) (replace-range! str start end)]
        [(regexp-match? #rx"[\t\r\n]" str) (paste-rows! (tsv->rows str))]
        [(> (selection-count) 1) (paste-rows! (list (list str)))]
        [else (set-cell-text! fr fc str)]))
    ;; Replace All writes the whole projection back. When the new text still has the table's shape (as many
    ;; lines as rows, as many tab-separated fields as columns) the cells that differ are set in one operation,
    ;; one undo step; any other range across cells is refused rather than guessed at (a cell holding a tab or a
    ;; line break makes the projection ambiguous).
    (define (replace-range! str start end)
      (refresh-text!)
      (define whole? (and (= start 0) (= end (string-length text-cache))))
      (define lines (string-split str "\n" #:trim? #f))
      (define fields (for/list ([l (in-list lines)]) (string-split l "\t" #:trim? #f)))
      (cond
        [(and whole? (= (length fields) (table-nrows table)) (andmap (lambda (f) (= (length f) (table-ncols table))) fields))
         (run-op! (lambda ()
                    (op:set-cells table
                                  (for*/list ([(f r) (in-parallel (in-list fields) (in-naturals))]
                                              [(txt c) (in-parallel (in-list f) (in-naturals))]
                                              #:unless (equal? txt (table-cell-text table r c)))
                                    (list r c txt)))))]
        [else (message "That change would reach across cells, so the table was left as it is.") #f]))
    ;; the find bar brackets its edits in these; a table's edits are single operations already
    (define/public (begin-edit-sequence) (void))
    (define/public (end-edit-sequence) (void))
    (define/public (delete [start 'start] [end 'back])
      (define in (range-in-cell start end))
      (cond
        [in (define old (table-cell-text table (car in) (cadr in)))
            (set-cell-text! (car in) (cadr in) (string-append (substring old 0 (caddr in)) (substring old (cadddr in))))]
        [else (clear-selection!)]))

    ;; ---- the text the rest of the app sees ----
    (define text-cache #f) (define text-cache-version #f) (define starts #f)
    (define (refresh-text!)
      (unless (eqv? text-cache-version (table-version table))
        (define rows (table-texts table))
        (define lines (for/list ([r (in-list rows)]) (string-join r "\t")))
        (set! text-cache (string-join lines "\n"))
        (set! starts (let loop ([ls lines] [pos 0] [acc '()])
                       (if (null? ls) (list->vector (reverse acc))
                           (loop (cdr ls) (+ pos (string-length (car ls)) 1) (cons pos acc)))))
        (set! text-cache-version (table-version table))))
    (define/public (document-text [start 0] [end 'eof] #:keep-positions? [keep? #f])
      (refresh-text!)
      (substring text-cache start (if (eq? end 'eof) (string-length text-cache) end)))
    (define (cell-offset r c)
      (refresh-text!)
      (+ (vector-ref starts (min r (sub1 (vector-length starts))))
         (for/sum ([k (in-range c)]) (add1 (string-length (table-cell-text table r k))))))
    (define (offset->cell pos)
      (refresh-text!)
      (define r (let loop ([lo 0] [hi (sub1 (vector-length starts))])
                  (if (>= lo hi) lo
                      (let ([mid (quotient (+ lo hi 1) 2)])
                        (if (<= (vector-ref starts mid) pos) (loop mid hi) (loop lo (sub1 mid)))))))
      (define into (- pos (vector-ref starts r)))
      (define c (let loop ([c 0] [acc 0])
                  (define len (add1 (string-length (table-cell-text table r c))))
                  (if (and (< (add1 c) (table-ncols table)) (>= into (+ acc len))) (loop (add1 c) (+ acc len)) c)))
      (values r c))
    (define/public (get-start-position) (let-values ([(r0 c0 r1 c1) (selection-range)]) (cell-offset r0 c0)))
    (define/public (get-end-position)
      (let-values ([(r0 c0 r1 c1) (selection-range)])
        (+ (cell-offset r1 c1) (string-length (table-cell-text table r1 c1)))))
    (define/public (set-position start [end start])
      (define-values (r c) (offset->cell start))
      (select-cell! r c))
    (define/public (last-position) (refresh-text!) (string-length text-cache))
    (define/public (find-string str [direction 'forward] [start 'start] [end 'eof] [get-start? #t] [case? #t])
      (refresh-text!)
      (define len (string-length text-cache))
      (define from (if (eq? start 'start) (if (eq? direction 'forward) (get-end-position) (get-start-position)) start))
      (define hay (if case? text-cache (string-downcase text-cache)))
      (define needle (if case? str (string-downcase str)))
      (define n (string-length needle))
      (define to (if (eq? end 'eof) (if (eq? direction 'forward) len 0) end))
      (define hit
        (if (eq? direction 'forward)
            (for/first ([i (in-range from (add1 (- to n)))] #:when (string=? (substring hay i (+ i n)) needle)) i)
            (for/first ([i (in-range (- from n) (sub1 to) -1)] #:when (and (>= i 0) (string=? (substring hay i (+ i n)) needle))) i)))
      (and hit (if get-start? hit (+ hit n))))

    ;; ---- the file ----
    (define/public (file-bytes)
      (define-values (bs text slice) (table->file-bytes table enc))
      (set! last-write (vector (table-version table) text slice))
      bs)
    (define/public (save-to! p)
      (call-with-output-file p (lambda (o) (write-bytes (file-bytes) o)) #:exists 'truncate))
    ;; After a save: what is on disk is this state, and the table says it is the text it wrote, so the rows
    ;; nobody touched are written verbatim again.
    (define/public (note-saved!)
      (when (and last-write (eqv? (vector-ref last-write 0) (table-version table)))
        (rebase-table! table (vector-ref last-write 1) (vector-ref last-write 2)))
      (set! saved-version (table-version table))
      (set! forced-modified? #f)
      (mirror-to-tab!))
    (define/public (mirror-to-tab!)
      (when (object-method-arity-includes? tab 'call-with-write-access 1)
        (set! mirroring? #t)
        (send tab call-with-write-access
              (lambda () (send tab erase) (send tab insert (document-text) 0) (send tab set-position 0)))
        (when (object-method-arity-includes? tab 'set-modified 1) (send tab set-modified (is-modified?)))
        (set! mirroring? #f)))
    (define/public (mark-modified-by-tab!) (unless mirroring? (set! forced-modified? #t)))
    (define/public (is-modified?) (or forced-modified? (not (= (table-version table) saved-version))))
    (define/public (set-modified m) (when (not m) (set! saved-version (table-version table)) (set! forced-modified? #f)))
    (define (note-modified!)
      (when (object-method-arity-includes? tab 'set-modified 1)
        (set! mirroring? #t)
        (send tab set-modified (is-modified?))
        (set! mirroring? #f))
      (run-hook 'status-changed))
    (define/public (edit-version) (table-version table))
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
      (set! view (if maker (maker this parent) (new no-view% [parent parent])))
      view)
    (define/public (release-view!)
      (when view (send view release!) (set! view #f)))
    (define/public (print-document!) (void))
    ;; No headings in a grid (document-view<%>; #560).
    (define/public (document-outline) '())))

;; Without the native grid (another platform, or table-view.rkt not loaded): a sentence.
(define no-view%
  (class vertical-panel%
    (super-new [alignment '(center center)])
    (new message% [parent this] [label "Tables can be shown on macOS only for now."])
    (define/public (show-selection!) (void))
    (define/public (refresh!) (void))
    (define/public (focus-grid!) (send this focus))
    (define/public (release!) (void))))
