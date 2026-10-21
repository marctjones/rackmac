#lang racket/base
;; A Word document in a tab (docs/RICH-DOCUMENTS-DESIGN.md §4.2, rd-surface): document<%> and
;; document-view<%> over the rackmac-docx model, which owns the document (DESIGN.md §1, item 1).
;;
;; The document's text is its projection's paragraphs in order, one line each, as All Markup shows
;; them (deleted text included), joined by newlines: body paragraphs, then a table's cells row by
;; row, and a block kept verbatim (an island) as its read-only text or an empty line its label is
;; drawn in. Numbering labels are drawn, never text. So a position in the document is an offset
;; into that text, the same index the view's text storage uses, and copy, find and word count see
;; only the document's own words. Comment anchors and suggestions use (block-id . offset)
;; locators (Shared foundations item 4), converted here.
;;
;; Read-only only when Save must refuse too (Word has the file open; it could not be read): the reason
;; is the tab's (buffer%'s read-only-reason), one piece of state. Typing waits for rd-view-edit (#448):
;; `typing-refusal` says why, and `can-do-edit-operation?` turns Cut, Paste and the rest off while Undo,
;; Redo and Copy stay. The operations that do change the document today -- accepting and
;; rejecting tracked changes, and undoing them (docx-review.rkt) -- go through `apply-op!`, which takes
;; the core's new state and projects the document again (all of it: per paragraph is #448's job). The view is made by docx-view.rkt
;; through `docx-view-maker`, so this module needs no Cocoa and tests run anywhere.
(require racket/class racket/list racket/string racket/gui/base
         "document.rkt" "document-view.rkt" "hook.rkt" (only-in "editor.rkt" message)
         (only-in "docx-lib.rkt" open-docx docx->bytes docx-projection docx-report report-warnings
                  make-edit-state edit-state-docx edit-state-version exn:fail:docx-op?
                  [undo docx-undo] [redo docx-redo] edit-state-can-undo? edit-state-can-redo?
                  projection-blocks projection-comments projection-suggestions
                  para-view? para-view-id para-view-text table-view? table-view-rows
                  cell-view-blocks cell-view-grid-span cell-view-v-merge island-view? island-view-text))
(provide docx-document% (struct-out line) docx-view-maker docx-clipboard-writer docx-document-of docx-save-check)

;; One line of the document. kind: 'para, 'cell (a paragraph in a table cell) or 'island.
;; start: its offset in the document's text. pv: the para-view, or #f for an island. cell: for a
;; cell's paragraph, (vector table row column row-span column-span columns), table counting from
;; 0 in document order; else #f. island: the island-view, or #f.
(struct line (id kind start text pv cell island) #:transparent)

;; (document parent) -> the view, a panel%; set by docx-view.rkt.
(define docx-view-maker (make-parameter #f))
;; Writing the clipboard, a parameter so tests never touch the real one.
(define docx-clipboard-writer
  (make-parameter (lambda (s time) (send the-clipboard set-clipboard-string s time))))

;; (document) -> #f, or why Save must not write this document's file (read-only, Word has it open, the
;; file changed on disk); set by lang-docx.rkt, which knows the file. commands.rkt asks through the
;; document's `save-refusal` before it writes.
(define docx-save-check (make-parameter (lambda (doc) #f)))

;; Tab b's Word document, or #f (another kind of tab, or a .docx that could not be read).
(define (docx-document-of b)
  (define d (buffer-document b))
  (and (is-a? d docx-document%) d))

(define docx-document%
  (class* object% (document-view<%>)
    (super-new)
    ;; tab: the buffer% this document is attached to (its path, name and read-only reason).
    ;; model: rackmac-docx's docx.
    (init-field tab model)
    ;; The core owns the document (DESIGN.md §1, item 1): the edit state holds the model, its undo log and
    ;; anchor version. The projection and the lines below are what the view shows, derived from the
    ;; state's model by `project!`, again after every operation.
    (define state (make-edit-state model))
    (define saved-version (edit-state-version state))
    (define proj #f) (define lines '()) (define text "") (define starts (vector)) (define line-vec (vector))
    (define by-id (hash))
    (define (project! m)
      (set! proj (docx-projection m))
      (set! lines (flatten-blocks (projection-blocks proj)))
      (set! text (string-join (map line-text lines) "\n"))
      (set! starts (for/vector ([l (in-list lines)]) (line-start l)))
      (set! line-vec (list->vector lines))
      (set! by-id (for/hash ([l (in-list lines)] #:when (line-id l)) (values (line-id l) l))))
    (project! model)
    (define report (docx-report model))
    (define sel-start 0)
    (define sel-end 0)
    (define view #f)

    ;; ---- what the view, the banner and the annotation provider read ----
    (define/public (get-model) (edit-state-docx state))
    (define/public (get-edit-state) state)
    ;; The one door for the core's operations: the state they returned. The tab is marked modified when it
    ;; differs from what was last saved, which is what turns Save on.
    (define/public (set-edit-state! st)
      (set! state st)
      (when (object-method-arity-includes? tab 'set-modified 1)
        (send tab set-modified (not (= (edit-state-version state) saved-version))))
      (run-hook 'status-changed))
    ;; Applies op, `state -> (values state changes)`, a core operation, to the document: one undo step in
    ;; the core's log. When the document changed, projects it again, refreshes the view, the tab's
    ;; derived text and the panels, and returns #t; a refusal from the core is said, and changes nothing.
    (define/public (apply-op! op)
      (define-values (st ch)
        (with-handlers ([exn:fail:docx-op? (lambda (e) (message (exn-message e)) (values state #f))])
          (op state)))
      (cond
        [(eq? st state) #f]
        [else
         (set! state st)
         (reproject!)
         (set-edit-state! st)
         #t]))
    (define (reproject!)
      (project! (edit-state-docx state))
      (define len (string-length text))
      (set! sel-start (min sel-start len))
      (set! sel-end (min sel-end len))
      ;; the tab's own text is the document's, derived and locked (lang-docx.rkt)
      (when (object-method-arity-includes? tab 'call-with-write-access 1)
        (send tab call-with-write-access (lambda () (send tab erase) (send tab insert text 0))))
      (when view (send view refill!) (send view show-selection! sel-start sel-end))
      (run-hook 'docx-reprojected tab)
      (run-hook 'annotations-changed tab))
    (define/public (can-undo?) (edit-state-can-undo? state))
    (define/public (can-redo?) (edit-state-can-redo? state))
    ;; Called after a save: what is now on disk is this state.
    (define/public (note-saved!) (set! saved-version (edit-state-version state)))
    ;; Why Save must not write the file, or #f.
    (define/public (save-refusal) ((docx-save-check) this))
    (define/public (get-projection) proj)
    (define/public (get-lines) lines)
    (define/public (get-tab) tab)
    (define/public (content-report) report)
    (define/public (content-warnings) (report-warnings report))
    (define/public (last-position) (string-length text))

    ;; The line holding position pos (the one it starts, at a line's end).
    (define/public (line-at pos)
      (define n (vector-length starts))
      (and (> n 0)
           (let loop ([lo 0] [hi (sub1 n)])          ; the last line whose start <= pos
             (if (>= lo hi)
                 (vector-ref line-vec lo)
                 (let ([mid (quotient (+ lo hi 1) 2)])
                   (if (<= (vector-ref starts mid) pos) (loop mid hi) (loop lo (sub1 mid))))))))
    ;; (block-id . offset) <-> a position. An island has no block id: its locator is #f.
    (define/public (locator->position loc)
      (define l (and (pair? loc) (hash-ref by-id (car loc) #f)))
      (and l (+ (line-start l) (max 0 (min (cdr loc) (string-length (line-text l)))))))
    (define/public (position->locator pos)
      (define l (line-at pos))
      (and l (line-id l) (cons (line-id l) (min (- pos (line-start l)) (string-length (line-text l))))))
    ;; The selection as ((block-id . offset) . (block-id . offset)), or #f inside an island.
    (define/public (selection-locator)
      (define a (position->locator sel-start))
      (define b (position->locator sel-end))
      (and a b (cons a b)))

    ;; ---- document<%> ----
    (define/public (get-start-position) sel-start)
    (define/public (get-end-position) sel-end)
    (define/public (set-position start [end start])
      (define len (string-length text))
      (define s (max 0 (min start len)))
      (define e (max s (min (if (eq? end 'same) s end) len)))
      (set! sel-start s)
      (set! sel-end e)
      (when view (send view show-selection! s e))
      (run-hook 'status-changed))
    ;; Called by the view when the person moves the selection there.
    (define/public (note-selection! s e)
      (unless (and (= s sel-start) (= e sel-end))
        (set! sel-start s)
        (set! sel-end e)
        (run-hook 'status-changed)))
    (define/public (select-all) (set-position 0 (string-length text)))

    ;; Typing waits for rd-view-edit (#448): insert and delete change nothing. Undo and redo step through
    ;; the core's log, which holds what apply-op! did (accepting and rejecting changes).
    (define/public (insert . _) (void))
    (define/public (delete . _) (void))
    (define/public (undo) (apply-op! docx-undo))
    (define/public (redo) (apply-op! docx-redo))
    (define/public (cut . _) (void))
    (define/public (paste . _) (void))

    ;; As text%'s: the position of the next match of str from start toward end, or #f.
    (define/public (find-string str [direction 'forward] [start 'start] [end 'eof] [get-start? #t] [case? #t])
      (define len (string-length text))
      (define from (if (eq? start 'start) (if (eq? direction 'forward) sel-end sel-start) start))
      (define to (if (eq? end 'eof) (if (eq? direction 'forward) len 0) end))
      (define hay (if case? text (string-downcase text)))
      (define needle (if case? str (string-downcase str)))
      (define n (string-length needle))
      (define hit
        (if (eq? direction 'forward)
            (for/first ([i (in-range from (add1 (- to n)))] #:when (string=? (substring hay i (+ i n)) needle)) i)
            (for/first ([i (in-range (- from n) (sub1 to) -1)] #:when (and (>= i 0) (string=? (substring hay i (+ i n)) needle))) i)))
      (and hit (if get-start? hit (+ hit n))))

    (define/public (copy [extend? #f] [time 0] [start 'start] [end 'end])
      (define s (if (symbol? start) sel-start start))
      (define e (if (symbol? end) sel-end end))
      (when (< s e)
        (define t (document-text s e))
        ((docx-clipboard-writer) t time)
        (run-hook 'text-copied this t)))

    (define/public (document-text [start 0] [end 'eof] #:keep-positions? [keep? #f])
      (substring text start (if (eq? end 'eof) (string-length text) end)))
    (define/public (file-bytes) (docx->bytes (edit-state-docx state)))
    (define/public (save-to! p) (call-with-output-file p (lambda (o) (write-bytes (file-bytes) o)) #:exists 'truncate))
    (define/public (is-modified?) (not (= (edit-state-version state) saved-version)))
    (define/public (set-modified m) (when (not m) (note-saved!)))
    (define/public (edit-version) (edit-state-version state))
    (define/public (read-only-reason) (send tab read-only-reason))
    ;; Why typing does nothing, or #f: the read-only reason, else the one lang-docx.rkt set at load.
    (define typing-why #f)
    (define/public (set-typing-refusal! why) (set! typing-why why))
    (define/public (typing-refusal) (or (read-only-reason) typing-why))
    ;; As text%'s, for the Edit commands' #:when (commands.rkt can-edit?).
    (define/public (can-do-edit-operation? op [recursive? #t])
      (cond
        [(read-only-reason) (and (memq op '(copy select-all)) #t)]
        [(eq? op 'undo) (can-undo?)]
        [(eq? op 'redo) (can-redo?)]
        [(memq op '(copy select-all)) #t]
        [else (not (typing-refusal))]))
    (define/public (take-focus!) (when view (send view focus-text!)))

    ;; ---- document-view<%> ----
    (define/public (make-view parent)
      (define maker (docx-view-maker))
      (set! view (if maker (maker this parent) (new no-view% [parent parent])))
      view)
    (define/public (current-view) view)
    (define/public (release-view!)
      (when view (send view release!) (set! view #f)))
    (define/public (print-document!) (when view (send view print!)))))

;; Without the native view (another platform, or docx-view.rkt not loaded): a sentence.
(define no-view%
  (class vertical-panel%
    (super-new [alignment '(center center)])
    (new message% [parent this] [label "Word documents can be shown on macOS only for now."])
    (define/public (show-selection! s e) (void))
    (define/public (focus-text!) (send this focus))
    (define/public (release!) (void))
    (define/public (print!) (void))))

;; ---- lines from the projection's blocks --------------------------------------------------------

(define (flatten-blocks blocks)
  (define out '())
  (define pos 0)
  (define tables 0)
  (define (add! id kind t pv cell island)
    (set! out (cons (line id kind pos t pv cell island) out))
    (set! pos (+ pos (string-length t) 1)))
  (let walk ([bs blocks] [cell #f])
    (for ([b (in-list bs)])
      (cond
        [(para-view? b) (add! (para-view-id b) (if cell 'cell 'para) (para-view-text b) b cell #f)]
        [(island-view? b) (add! #f 'island (island-view-text b) #f cell b)]
        [(table-view? b)
         (define t tables)
         (set! tables (add1 tables))
         (define rows (table-view-rows b))
         (define columns (for/fold ([m 1]) ([r (in-list rows)]) (max m (for/sum ([c (in-list r)]) (span-of c)))))
         (for ([r (in-list rows)] [ri (in-naturals)])
           (for/fold ([col 0]) ([c (in-list r)])
             (unless (eq? (cell-view-v-merge c) 'continue)        ; covered by the cell above
               (define where (vector t ri col (row-span rows ri col) (span-of c) columns))
               (if (null? (cell-view-blocks c))
                   (add! #f 'cell "" #f where #f)
                   (walk (cell-view-blocks c) where)))
             (+ col (span-of c))))])))
  (reverse out))

(define (span-of c) (max 1 (or (cell-view-grid-span c) 1)))

;; The cell at grid column col of a row, or #f.
(define (cell-at row col)
  (let loop ([cs row] [c 0])
    (cond [(null? cs) #f]
          [(= c col) (car cs)]
          [(> c col) #f]
          [else (loop (cdr cs) (+ c (span-of (car cs))))])))

;; Rows a vertically merged cell covers: itself and each 'continue cell below it.
(define (row-span rows ri col)
  (add1 (for/sum ([r (in-list (drop rows (add1 ri)))])
          #:break (not (let ([c (cell-at r col)]) (and c (eq? (cell-view-v-merge c) 'continue))))
          1)))
