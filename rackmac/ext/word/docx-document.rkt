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
;; the core's new state and projects the document again (all of it: per paragraph is #448's job). The view is
;; made through `docx-view-maker`; there is none until the Word view is on Rally (rackmac#678), and the
;; document shows a sentence saying so. Tests run anywhere.
(require racket/class racket/list racket/string
         (only-in "../../host.rkt" call-soon clipboard-text set-clipboard-text!)
         (only-in "../../../rally/elements/text.rkt" text)
         "../../document.rkt" (only-in "../../settings.rkt" setting-ref) "../../document-view.rkt" "../../hook.rkt" (only-in "../../editor.rkt" message)
         (only-in "docx-lib.rkt" open-docx docx->bytes docx-projection docx-report report-warnings
                  make-projection-cache make-edit-state edit-state-docx edit-state-version edit-state-track exn:fail:docx-op exn:fail:docx-op?
                  [insert-text core-insert-text] [delete-range core-delete-range] [split-paragraph core-split-paragraph]
                  edit-group no-changes merge-last-undo set-tracking tracking-handlers changes-changed
                  [undo docx-undo] [redo docx-redo] edit-state-can-undo? edit-state-can-redo?
                  projection-blocks projection-comments projection-suggestions
                  para-view? para-view-id para-view-text table-view? table-view-rows
                  cell-view-blocks cell-view-grid-span cell-view-v-merge island-view? island-view-text
                  para-view-props)
         (only-in "../../text-engine/structure.rkt" structure-heading))
(provide docx-document% (struct-out line) docx-view-maker docx-clipboard-writer docx-clipboard-reader docx-document-of docx-save-check)

;; One line of the document. kind: 'para, 'cell (a paragraph in a table cell) or 'island.
;; start: its offset in the document's text. pv: the para-view, or #f for an island. cell: for a
;; cell's paragraph, (vector table row column row-span column-span columns), table counting from
;; 0 in document order; else #f. island: the island-view, or #f.
(struct line (id kind start text pv cell island) #:transparent)

;; (document parent) -> the view: an object with get-element, get-focus-element, show-selection!,
;; focus-text!, release! and print!; #f for the placeholder.
(define docx-view-maker (make-parameter #f))
;; Writing the clipboard, a parameter so tests never touch the real one.
(define docx-clipboard-writer
  (make-parameter (lambda (s time) (set-clipboard-text! s))))
(define docx-clipboard-reader
  (make-parameter (lambda () (clipboard-text))))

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
    ;; Projecting again after an edit (#448): the cache keeps each paragraph's view while the paragraph is
    ;; the same object, so what is left is deciding which lines differ. `project!` derives everything
    ;; from the model and returns the window that changed, as a vector: (os oe ne first old-end new-end),
    ;; the old text's [os, oe) became the new text's [os, ne), lines [first, old-end) became
    ;; [first, new-end); or #f when it cannot say (the first time). Lines compared are equal? on their
    ;; fields, which the cache keeps eq? for a paragraph nobody touched, so the comparison is quick.
    (define cache (make-projection-cache))
    (define (project! m)
      (define old-vec line-vec)
      (define old-text text)
      (set! proj (docx-projection m #:cache cache))
      (set! lines (flatten-blocks (projection-blocks proj)))
      (set! line-vec (list->vector lines))
      (set! text (string-join (map line-text lines) "\n"))
      (set! starts (for/vector #:length (vector-length line-vec) ([l (in-vector line-vec)]) (line-start l)))
      (set! by-id (for/hash ([l (in-list lines)] #:when (line-id l)) (values (line-id l) l)))
      (line-window old-vec line-vec old-text text))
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
      (note-modified!))
    (define (note-modified!)
      (when (object-method-arity-includes? tab 'modified-changed! 0)   ; the tab runs its hook
        (send tab modified-changed!))
      (run-hook 'status-changed))
    ;; Applies op, `state -> (values state changes)`, a core operation, to the document: one undo step in
    ;; the core's log. When the document changed, projects it again, refreshes the view and the panels, and returns #t; a refusal from the core is said, and changes nothing.
    ;; caret: a thunk giving where the caret goes, asked once the new text is known. defer?: the view's
    ;; callbacks run where nothing may wait (atomic mode), so what is not the model or the native view
    ;; (hooks, messages) is queued, in order.
    (define/public (apply-op! op #:caret [caret #f] #:defer? [defer? #f])
      (define (later thunk) (if defer? (call-soon thunk) (thunk)))
      (define-values (st ch)
        (with-handlers ([exn:fail:docx-op? (lambda (e) (let ([m (exn-message e)]) (later (lambda () (message m)))) (values state #f))])
          (op state)))
      (cond
        [(eq? st state) #f]
        [else
         (set! state st)
         (set! typing-pos #f)
         (reproject! caret later)
         (later note-modified!)
         #t]))
    ;; Only the lines that differ are derived again and given to the view
    ;; (one Accept on a 4,000-paragraph document touches a few paragraphs, not the page).
    (define (reproject! [caret #f] [later (lambda (t) (t))])
      (define w (project! (edit-state-docx state)))
      (define len (string-length text))
      (set! sel-start (min sel-start len))
      (set! sel-end (min sel-end len))
      (let ([c (and caret (caret))])        ; where the person's caret goes, in the new text
        (when c (set! sel-start (min c len)) (set! sel-end sel-start)))
      (when view (send view refill! w) (send view show-selection! sel-start sel-end))
      ;; The tab holds no text to edit, so nothing else tells the readers of its words (the word count's
      ;; cache, autosave, the annotations' watchers) that they changed: say so, as the grid does.
      (later (lambda () (run-hook 'text-changed tab)))
      (later (lambda () (run-hook 'docx-reprojected tab) (run-hook 'annotations-changed tab))))
    (define/public (can-undo?) (edit-state-can-undo? state))
    (define/public (can-redo?) (edit-state-can-redo? state))
    ;; Called after a save: what is now on disk is this state.
    (define/public (note-saved!) (set! saved-version (edit-state-version state)) (set! forced-modified? #f) (note-modified!))
    ;; A document restored from a backup is modified though its state is as fresh as the file's: the tab
    ;; says so (recovery.rkt) and lang-docx.rkt tells the document, which keeps saying so until Save.
    (define forced-modified? #f)
    ;; Why Save must not write the file, or #f.
    (define/public (save-refusal) ((docx-save-check) this))
    (define/public (get-projection) proj)
    (define/public (get-lines) lines)
    (define/public (get-line-vector) line-vec)
    (define/public (get-tab) tab)
    (define/public (content-report) report)
    (define/public (content-warnings) (report-warnings report))
    (define/public (last-position) (string-length text))

    ;; The line holding position pos (the one it starts, at a line's end).
    (define/public (line-at pos)
      (define i (line-index-at pos))
      (and i (vector-ref line-vec i)))
    (define/public (line-index-at pos)
      (define n (vector-length starts))
      (and (> n 0)
           (let loop ([lo 0] [hi (sub1 n)])          ; the last line whose start <= pos
             (if (>= lo hi)
                 lo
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
      (unless (and typing-pos (= s typing-pos) (= e typing-pos)) (set! typing-pos #f))
      (unless (and (= s sel-start) (= e sel-end))
        (set! sel-start s)
        (set! sel-end e)
        (run-hook 'status-changed)))
    (define/public (select-all) (set-position 0 (string-length text)))

;; ---- typing (rd-view-edit, #448) ----
    ;; Where the caret stands after the last typed character, so that the next one extends its undo step
    ;; (Word undoes a typed run at once); any other operation or a move of the caret ends the run.
    (define typing-pos #f)
    (define/public (set-track-changes! on?)
      (set! state (set-tracking state (and on? (tracking-handlers (lambda () (setting-ref 'author-name))))))
      (run-hook 'status-changed))
    (define/public (track-changes?) (and (edit-state-track state) #t))
    ;; The text system's own edit, [start, start+len) becoming str, as the view sees it: one undo step
    ;; (several characters of typing continue one), through the core's operations, in track mode the
    ;; tracked ones. `sel` is the caret as the view has it now. Returns #t when the document changed;
    ;; a refusal is said and changes nothing. A newline in str is Return.
    (define/public (replace-text! start len str [sel (cons sel-start sel-end)] #:defer? [defer? #f])
      (define why (typing-refusal))
      (cond
        [why (if defer? (call-soon (lambda () (message why))) (message why)) #f]
        [(or (< start 0) (< len 0) (> (+ start len) (string-length text))) #f]
        [(and (zero? len) (string=? str "")) #f]
        [else
         (define s (position->locator start))
         (define e (position->locator (+ start len)))
         (cond
           [(not (and s e))
            (if defer? (call-soon (lambda () (message "That part of the document cannot be edited."))) (message "That part of the document cannot be edited."))
            #f]
           [else (replace-locs! start len str s e sel defer?)])]))
    (define (replace-locs! start len str s e sel defer?)
      (define tracked? (and (edit-state-track state) #t))
      (define tail (- (string-length (line-text (hash-ref by-id (car e)))) (cdr e)))   ; characters after the range in its paragraph
      (define pieces (regexp-split #rx"\n" str))
      (define last-id (car e))
      (define (proc st)
        ;; the text goes in at the end of the range, then the range goes: the end's place is not moved by either
        (define-values (st1 id)
          (let loop ([st st] [loc e] [ps pieces] [first? #t])
            (cond
              [(null? ps) (values st (car loc))]
              [else
               (define-values (st* loc*)
                 (if first?
                     (values st loc)
                     (let-values ([(sp ch) (core-split-paragraph st loc)])
                       (define nid (for/first ([i (in-list (changes-changed ch))] #:unless (equal? i (car loc))) i))
                       (unless nid (raise (exn:fail:docx-op "Rackmac cannot do that edit: Return did not make a paragraph." (current-continuation-marks))))
                       (values sp (cons nid 0)))))
               (define-values (st2 ch2) (core-insert-text st* loc* (car ps)))
               (loop st2 (cons (car loc*) (+ (cdr loc*) (string-length (car ps)))) (cdr ps) #f)])))
        (set! last-id id)
        (cond
          [(> len 0) (let-values ([(st3 ch3) (core-delete-range st1 (cons s e))]) (values st3 no-changes))]
          [else (values st1 no-changes)]))
      (define typed? (and (zero? len) (= (string-length str) 1) (not (string=? str "\n"))))
      (define continues? (and typed? (eqv? typing-pos start)))
      (define backspace? (and (= (car sel) (cdr sel)) (= (cdr sel) (+ start len)) (> len 0) (string=? str "")))
      (define (caret)
        (define back (and tracked? backspace? (hash-ref by-id (car s) #f)))
        (cond
          [back (+ (line-start back) (min (cdr s) (string-length (line-text back))))]
          [else
           (define l (hash-ref by-id last-id #f))
           (and l (+ (line-start l) (max 0 (- (string-length (line-text l)) tail))))]))
      (define done? (apply-op! (lambda (st) (edit-group st proc)) #:caret caret #:defer? defer?))
      (when (and done? continues?) (set! state (merge-last-undo state)))
      (when done? (set! typing-pos (and typed? sel-end)))
      done?)
    ;; As text%'s, over the selection when no range is given.
    (define/public (insert str [start 'same] [end 'same] [scroll? #t])
      (define s (if (number? start) start sel-start))
      (define e (if (number? end) end (if (number? start) start sel-end)))
      (void (replace-text! s (max 0 (- e s)) str)))
    (define/public (delete [start 'start] [end 'back])
      (define-values (s e)
        (cond [(number? start) (values start (if (number? end) end (add1 start)))]
              [(< sel-start sel-end) (values sel-start sel-end)]
              [else (values (max 0 (sub1 sel-start)) sel-start)]))
      (void (replace-text! s (- e s) "")))
    (define/public (undo) (apply-op! docx-undo))
    (define/public (redo) (apply-op! docx-redo))
    (define/public (cut . _)
      (when (< sel-start sel-end) (send this copy) (delete sel-start sel-end)))
    (define/public (paste . _)
      (define t ((docx-clipboard-reader)))
      (when (and (string? t) (not (string=? t ""))) (insert (regexp-replace* #rx"\r\n?" t "\n"))))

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

    ;; own-text: document-text is the tab's text, and the tab's text% holds no copy (buffer-caret.rkt's
    ;; buffer-text asks it; G5).
    (define/public (document-capabilities) '(own-text))
    (define/public (document-text [start 0] [end 'eof] #:keep-positions? [keep? #f])
      (substring text start (if (eq? end 'eof) (string-length text) end)))
    (define/public (file-bytes) (docx->bytes (edit-state-docx state)))
    (define/public (is-modified?) (or forced-modified? (not (= (edit-state-version state) saved-version))))
    ;; #t is a restore from a backup (recovery.rkt): the document alone keeps the flag, so it must hold it
    ;; until Save; as the table document's.
    (define/public (set-modified m) (if m (begin (set! forced-modified? #t) (note-modified!)) (note-saved!)))
    (define/public (edit-version) (edit-state-version state))
    (define/public (read-only-reason) (send tab read-only-reason))
    ;; Why typing does nothing, or #f: the read-only reason, else the one lang-docx.rkt set at load.
    (define typing-why #f)
    (define/public (refresh-typing!) (when view (send view refresh-editable!)) (run-hook 'status-changed))
    (define/public (set-typing-refusal! why)
      (set! typing-why why)
      (when view (send view refresh-editable!)))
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
      (set! view (if maker (maker this parent) (new no-view%)))
      view)
    (define/public (current-view) view)
    (define/public (release-view!)
      (when view (send view release!) (set! view #f)))
    (define/public (print-document!) (when view (send view print!)))
    ;; Sent by core without a check (document<%>): each of this document's edits is one undo step
    ;; already (edit-group, above, groups its own), so there is nothing more to group here.
    (define/public (begin-edit-sequence . _) (void))
    (define/public (end-edit-sequence . _) (void))
    ;; Its headings (document-view<%>; #560): the paragraphs with an outline level, as Word's Navigation
    ;; pane lists them (Heading 1 is level 0 there, 1 here; a Title has none), positions in its text.
    (define/public (document-outline)
      (for*/list ([l (in-list lines)]
                  [pv (in-value (line-pv l))]
                  [lvl (in-value (and pv (hash-ref (para-view-props pv) 'outline-level #f)))]
                  #:when (and lvl (<= 0 lvl 8)))
        (structure-heading (min 6 (add1 lvl)) (line-start l) (+ (line-start l) (string-length (line-text l)))
                           (string-trim (line-text l)))))))

;; Until the Word view is on Rally (rackmac#678): a sentence, as a Rally element.
(define no-view%
  (class object%
    (super-new)
    (define el (text "Word documents can't be shown yet: the Word view is being rebuilt (rackmac#678)."))
    (define/public (get-element) el)
    (define/public (get-focus-element) el)
    ;; the document sends what a view hears (reproject!, refresh-typing!): nothing here shows it
    (define/public (refill! projection) (void))
    (define/public (refresh-editable!) (void))
    (define/public (show-selection! s e) (void))
    (define/public (focus-text!) (void))
    (define/public (release!) (void))
    (define/public (print!) (void))))

;; ---- what changed between two projections -------------------------------------------------------

(define (same-line? a b with-start?)
  (and (equal? (line-id a) (line-id b)) (eq? (line-kind a) (line-kind b))
       (or (not with-start?) (= (line-start a) (line-start b)))
       (let ([x (line-text a)] [y (line-text b)]) (or (eq? x y) (string=? x y)))
       (equal? (line-pv a) (line-pv b)) (equal? (line-cell a) (line-cell b)) (equal? (line-island a) (line-island b))))

;; The window between the old lines and the new ones: (vector os oe ne first old-end new-end) as
;; project! says, the common first and last lines left out; #f when either side has no lines.
;; When nothing follows the window the line before it is part of it, for its newline.
(define (line-window ov nv old-text new-text)
  (define on (vector-length ov))
  (define nn (vector-length nv))
  (cond
    [(or (zero? on) (zero? nn)) #f]
    [else
     (define lim (min on nn))
     (define pre0 (let loop ([i 0]) (if (and (< i lim) (same-line? (vector-ref ov i) (vector-ref nv i) #t)) (loop (add1 i)) i)))
     (cond
       [(and (= pre0 on) (= pre0 nn)) (vector 0 0 0 0 0 0)]
       [else
        (define suf (let loop ([k 0])
                      (if (and (< k (- lim pre0)) (same-line? (vector-ref ov (- on 1 k)) (vector-ref nv (- nn 1 k)) #f))
                          (loop (add1 k))
                          k)))
        (define pre (if (and (zero? suf) (> pre0 0)) (sub1 pre0) pre0))
        (define (start-at v i t) (if (< i (vector-length v)) (line-start (vector-ref v i)) (string-length t)))
        (define os (start-at ov pre old-text))
        (define oe (if (zero? suf) (string-length old-text) (start-at ov (- on suf) old-text)))
        (define ne (if (zero? suf) (string-length new-text) (start-at nv (- nn suf) new-text)))
        (vector os oe ne pre (- on suf) (- nn suf))])]))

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

;; The hooks this module runs, in the table extensions read (hardening item 2: a feature's hooks are its own).
(require (only-in "../../hook-names.rkt" declare-hook!))
(declare-hook! 'docx-reprojected '(buffer) "a .docx tab's text was rebuilt from its model" #:public? #f)
