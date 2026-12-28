#lang racket/base
;; A table of a note, shown as a table and edited in place. The look gives it as an inline-view that stands for the table's lines (markdown-look.rkt).
;;
;; The note's text is all there is of the table. What shows is a text view of its own with a rich text of the cells' words, made from those lines. What is
;; typed there is compared with them cell by cell, and only what is another changes in the note (rackmac-markdown/tables.rkt), as the same command that
;; typing is, which the window does not wait for (typing.rkt): the text here is the one that is shown. When the lines change in another way, by Undo or by a program, the cells are made again from them.
;;
;; While the keyboard is in a cell the commands act on the same place in the note's text (inside.rkt), so Bold and the others need to know nothing of this.
;; A cell's words have their marks, hidden as in the rest of the note, since the caret has to have a place on either side of them.
(require racket/contract/base racket/list racket/match racket/string
         (only-in "../rally/rally/main.rkt" call-soon computed default-text-keymap focus! signal signal-map signal-observe! signal-peek signal-ref signal-set! )
         (only-in "../rally/rally/draw.rkt" rect-h rect-y size size-h size-w text-size)
         (only-in "../rally/rally/element.rkt" constraints constraints-max-w define-element element-absolute-bounds element-ancestors element-children element-data element-look element-root-of
                  element-type? fire! inputs-key invalidate! layout-child! make-wheel-event look-properties look-ref place-child! properties property root-focused set-children! while-attached!)
         "../rally/rally/editor.rkt" (only-in "../rally/rally/text.rkt" apply-edits edit)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/tables.rkt" (only-in "../rackmac-markdown/headings.rkt" inlines->text)
         (only-in "commands.rkt" read-only-document?) "completing.rkt" "inside.rkt" "link-layer.rkt" "look.rkt" "on-paper.rkt" (only-in "menus.rkt" context-menu-for) "typing.rkt" "workspace.rkt")
(provide (contract-out
          [table-in-text-type element-type?]
          [table-in-text? (-> any/c boolean?)]
          [table-shown? (-> any/c boolean?)]               ; whether a block of a note is a table that shows as one
          ;; Where the shown table is that has this number, counted from 0, or that a place is in or at an end of. #f: there is none.
          [shown-table-range (-> document-record? (or/c (list/c 'number exact-nonnegative-integer?) (list/c 'at exact-nonnegative-integer?))
                                 (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))]))

;; A table lays out all of its rows whenever one changes. One that is larger than this shows as it is typed.
(define most-cells 1200)
(define (table-shown? b)
  (and (md:table? b) (<= (* (length (md:table-alignments b)) (add1 (length (md:table-rows b)))) most-cells)))

;; ---- where it is ------------------------------------------------------------------------------------

;; The look moves with every edit until the next one is there, so it says where the table is in the text as it is now.
(define (shown-table-range record wanted)
  (define look (hash-ref (document-record-derived record) 'markdown-look #f))
  (define (its? d)
    (define inputs (and (eq? (decoration-kind d) 'replace) (table-inputs (decoration-spec d))))
    (and inputs (case (first wanted)
                  [(number) (equal? (inputs-key inputs) (list 'table (second wanted)))]
                  [else (<= (decoration-from d) (second wanted) (decoration-to d))])))
  (and (decoration-set? look)
       (let ([d (findf its? (if (eq? (first wanted) 'at)
                                (decorations-in look (max 0 (sub1 (second wanted))) (add1 (second wanted)))
                                (decoration-set->list look)))])
         (and d (cons (decoration-from d) (decoration-to d))))))
(define (table-inputs spec)
  (define content (if (shown-as? spec) (shown-as-content spec) spec))
  (and (inline-view? content) (match (inputs-key (inline-view-inputs content)) [(list 'table _) (inline-view-inputs content)] [_ #f])))

;; ---- the cells as a rich text -----------------------------------------------------------------------

(define (state-of grid alignments widths)
  (define empty (rich-text (string->rope "") empty-property-set))
  (define-values (put-in _selection) (insert-table empty 0 (table-text grid #:column-widths widths)))
  (define-values (made _back) (change-apply put-in empty))
  (define steps
    (for*/list ([row (in-list (text-table-rows (text-table-at made 0)))] [(cell alignment) (in-parallel (text-table-row-cells row) alignments)]
                #:when (memq alignment '(center right)))
      (define at (text-table-cell-break cell))
      (property-step at (add1 at) 'align (if (eq? alignment 'center) 'center 'end))))
  (define-values (aligned _back2)
    (if (null? steps) (values made #f) (change-apply (rich-text-change (changes-empty (rope-length (rich-text-rope made))) steps) made)))
  (make-editor-state (rich-text-rope aligned) #:properties (rich-text-properties aligned) #:extensions (rich-text-extension)))
(define (table-of state) (text-table-at (state-rich-text state) 0))
(define (grid-of state)
  (define t (table-of state))
  (and t (for/list ([row (in-list (text-table-rows t))])
           (for/list ([c (in-list (text-table-row-cells row))]) (rope-ref-string (editor-state-text state) (text-table-cell-from c) (text-table-cell-to c))))))
(define (same-grid? a b)
  (and (= (length a) (length b)) (andmap (lambda (x y) (and (= (length x) (length y)) (andmap alike? x y))) a b)))
;; A blank typed at the end of a cell is not in the note until something follows it, and stays in the cell. A line break cannot stay.
(define (alike? a b) (and (same-cell? a b) (not (regexp-match? #rx"\n" a)) (not (regexp-match? #rx"\n" b))))

;; For each column how wide its longest word is and how wide its longest words in one line are: (cons least most), in the window's units.
(define (column-sizes grid font scale)
  (define (wide words head?)
    (define-values (its _h) (text-size words font))
    (+ 18 (* its scale (if head? 1.1 1))))
  (for/list ([i (in-range (length (first grid)))])
    (for/fold ([least 28] [most 28] #:result (cons (ceiling least) (ceiling most))) ([row (in-list grid)] [r (in-naturals)])
      (define words (inlines->text (cell-words-inlines (list-ref row i) 0)))
      (values (for/fold ([least least]) ([word (in-list (string-split words))]) (max least (wide word (zero? r)))) (max most (wide words (zero? r)))))))
;; The columns in this much room: as wide as they would be, and where that is too much no column narrower than its longest word, with what is left
;; shared by what each wants. One long text counts for no more than `widest`, or it would leave nothing for the others.
(define widest 360)
(define (fitted sizes room)
  (define (sum l) (apply + l))
  (define-values (least most) (values (map car sizes) (map cdr sizes)))
  (define capped (map (lambda (l m) (max l (min m widest))) least most))
  (define wanted (if (< (sum capped) room) most capped))
  (define left (- room (sum least)))
  (cond [(<= (sum most) room) most]
        [(<= left 0) least]               ; Rally makes them all narrower
        [else (define share (/ left (- (sum wanted) (sum least))))
              (map (lambda (l w) (floor (+ l (* (- w l) (min 1 share))))) least wanted)]))

;; ---- the element ------------------------------------------------------------------------------------

(define (its el key [default #f]) (hash-ref (element-data el) key default))
(define (put! el key v) (hash-set! (element-data el) key v))
(define (record-now el) (view-record (signal-peek (its el 'shown)) (its el 'view)))
;; The look does not know yet of a row that was typed at the table's end. So where the lines that were typed here last stand, the table ends with them.
(define (range-in el record)
  (define range (shown-table-range record (list 'number (property el 'number))))
  (define typed (its el 'typed))
  (define end (and range typed (+ (car range) (string-length typed))))
  (define text (document-text (document-record-value record)))
  (if (and end (< (cdr range) end) (<= end (rope-length text)) (string=? typed (rope-ref-string text (car range) end))) (cons (car range) end) range))
(define (range-now el) (let ([r (record-now el)]) (and r (range-in el r))))

(define-element table-in-text
  #:properties (append look-properties
                       (properties [number 0 #:contract exact-nonnegative-integer?]
                                   [look void #:contract procedure?]))    ; the marks of the cells: (text inlines) -> a decoration set
  #:intrinsic (lambda (el) (if (its el 'sizes) (size (+ (apply + (map cdr (its el 'sizes))) beside) 40) (size 300 40)))
  #:repaint-boundary? #t           ; and so what is left of the view of the cells below the table is cut off
  #:layout (lambda (el c) (lay-out el (constraints-max-w c))))

;; What is beside the columns in Rally's text view: its margins, and the place of its scroll bar.
(define beside 26)
(define (lay-out el most)
  (unless (its el 'followed?)
    (put! el 'followed? #t)
    (while-attached! el (lambda () (follow! el))))
  (define inner (its el 'inner))
  (cond
    [inner
     ;; Rally's text view has no height of its own that its text decides: with all the room there is it says where the text ends 
     (unless (equal? (its el 'room) (- most beside))
       (put! el 'room (- most beside))
       (if (current-paper) (fit-columns! el) (call-soon (lambda () (fit-columns! el)))))
     (define wide (min most (+ beside (apply + (or (its el 'widths) (list most))))))
     (layout-child! inner (constraints wide wide 100000 100000))
     (place-child! inner 0 0)          ; it answers only once it has a place
     (define end (text-view-position-rect inner (editor-state-length (text-view-document inner))))
     (define high (if end (ceiling (+ (rect-y end) (rect-h end) 12)) 40))      ; and the space round a line, or a scroll bar shows
     (layout-child! inner (constraints wide wide high high))
     (place-child! inner 0 0)
     ;; Rally keeps an empty line after a table. It has nothing for the person, so it is cut off.
     (size wide (if end (ceiling (+ (rect-y end) 2)) high))]
    [else (size (min most 300) 40)]))

;; Once it is in the window.
(define (follow! el)
  (define view (view-round el))
  (put! el 'view view)
  (define shown (let ([p (current-paper)]) (if p (signal (for-paper-workspace p)) shown-signal)))     ; the workspace that it reads
  (put! el 'shown shown)
  (define lines
    (signal-map (lambda (w)
                  (define record (view-record w view))
                  (define range (and record (not (memq 'markdown-source (view-state-modes (view-of w view)))) (range-in el record)))
                  (and range (cons (read-only-document? record) (rope-ref-string (document-text (document-record-value record)) (car range) (cdr range)))))
                shown #:equal? equal?))
  (define look (text-look-in view))
  (unless (its el 'inner) (make-inner! el look (signal-map (lambda (now) (and now (car now))) lines)))
  (define (again! _)
    (cond [(its el 'typing?) (void)]
          [(signal-peek lines) (show-lines! el (cdr (signal-peek lines)))]
          [else (call-soon (lambda () (unless (signal-peek lines) (give-back! el))))]))
  (again! #f)
  (define selection (signal-map (lambda (w) (let ([v (view-of w view)]) (and v (view-state-selection v)))) shown #:equal? equal?))
  (call-soon (lambda () (take-selection! el)))
  (define stops (list (hear-outside! view (lambda () (call-soon (lambda () (when (signal-peek lines) (put! el 'mirrored #f) (take-selection! el)))))) (signal-observe! lines again!) (signal-observe! selection (lambda (_) (unless (its el 'typing?) (take-selection! el)))) (signal-observe! look (lambda (_) (measure-columns! el) (invalidate! el '(measure))))))
  (lambda () (for ([stop (in-list stops)]) (stop))))

(define (make-inner! el look read-only?)
  (define state (signal (state-of '(("")) '(#f) #f)))
  (define round (marks-round el))
  (define marks (computed (lambda () (append (marks-of el (signal-ref state)) (found-of el (signal-ref state) (if round (signal-ref round) '()))))))
  (put! el 'state state)
  (define inner
    (text-view state #:name "Table" #:read-only? read-only? #:context-menu (lambda () (context-menu-for (its el 'view))) #:keymap (keymap-for el) #:decorations marks #:font (signal-map text-look-font look) #:line-spacing (signal-map text-look-line-spacing look)
               #:on-change (lambda (after _edit) (typed! el after))
               #:on-selection (lambda (_from _to) (selected! el))))
  (offer-completions! inner (its el 'view))
  (put! el 'inner inner)
  (set-children! el (list inner))
  (invalidate! el '(measure)))

;; Bold for the head, and in every cell what the look says.
(define (marks-of el state)
  (define t (table-of state))
  (cond
    [t
     (define text (rope->string (editor-state-text state)))
     (define inlines
       (append* (for*/list ([row (in-list (text-table-rows t))] [c (in-list (text-table-row-cells row))])
                  (cell-words-inlines (substring text (text-table-cell-from c) (text-table-cell-to c)) (text-table-cell-from c)))))
     (define head (first (text-table-rows t)))
     (list (decoration-set (list (style-range (text-table-row-from head) (sub1 (text-table-row-to head)) 'strong))) ((property el 'look) text inlines))]
    [else '()]))

;; What the note marks in the table's lines, such as what Find found there and what is spelled wrongly, at the same words in the cells. A mark that is not in one
;; cell shows nowhere.
(define (found-of el state sources)
  (define now (its el 'source))
  (define record (and now (pair? sources) (record-now el)))
  (define range (and record (range-in el record)))
  (define t (and range (table-of state)))
  (cond
    [t
     (define text (document-text (document-record-value record)))
     (define-values (from to) (values (car range) (min (rope-length text) (cdr range))))
     (define marks
       (for*/list ([source (in-list sources)] #:unless (eq? source (hash-ref (document-record-derived record) 'markdown-look #f))
                   [d (in-list (if (decoration-set? source) (decorations-in source from to) (source text from to)))]
                   #:when (and (eq? (decoration-kind d) 'mark) (<= from (decoration-from d)) (< (decoration-from d) (decoration-to d)) (<= (decoration-to d) to)))
         d))
     (define places (table-positions->places (table-source-table now) (for*/list ([d (in-list marks)] [p (in-list (list (decoration-from d) (decoration-to d)))]) (table-source-in now (- p from)))))
     (define rows (list->vector (map (lambda (row) (list->vector (text-table-row-cells row))) (text-table-rows t))))
     (define its-marks
       (let next ([marks marks] [places places])
         (match* (marks places)
           [((cons d more) (list* (list r c start) (list r2 c2 end) others))
            #:when (and (= r r2) (= c c2) (< start end) (< r (vector-length rows)) (< c (vector-length (vector-ref rows r))))
            (define cell (vector-ref (vector-ref rows r) c))
            (define (at n) (min (text-table-cell-to cell) (+ (text-table-cell-from cell) n)))
            (define spec (decoration-spec d))
            (if (< (at start) (at end)) (cons (style-range (at start) (at end) (styled-style spec) #:priority (styled-priority spec)) (next more others)) (next more others))]
           [((cons _ more) (list* _ _ others)) (next more others)]
           [(_ _) '()])))
     (if (null? its-marks) '() (list (decoration-set its-marks)))]
    [else '()]))

;; ---- from the note to the cells, and back -------------------------------------------------------------

(define (show-lines! el text)
  (define now (lines->table-source text))
  (when now                        ; else the note has changed so that the next look has no table here
    (put! el 'source now)
    (define grid (table-grid (table-source-table now)))
    (define alignments (md:table-alignments (table-source-table now)))
    (unless (and (equal? alignments (its el 'alignments)) (same-grid? grid (or (grid-of (signal-peek (its el 'state))) '())))
      (put! el 'alignments alignments)
      (measure! el grid)
      (signal-set! (its el 'state) (state-of grid alignments (its el 'widths)))
      (invalidate! el '(measure))
      (when (focused? el)            ; the caret goes back to its place in the new cells
        (put! el 'mirrored #f)
        (call-soon (lambda () (take-selection! el)))))))
(define (measure! el grid)
  (define scale (or (text-style-size (text-look-font (signal-peek (text-look-in (its el 'view))))) 1))
  (put! el 'sizes (column-sizes grid (look-ref (element-look el) 'font) scale))
  (put! el 'widths (fitted (its el 'sizes) (its el 'room 700))))
;; The columns follow what is typed, and the room there is.
(define (measure-columns! el)
  (define grid (grid-of (signal-peek (its el 'state))))
  (when grid
    (measure! el grid)
    (fit-columns! el)))
(define (fit-columns! el)
  (define state (signal-peek (its el 'state)))
  (define t (table-of state))
  (when (and t (its el 'sizes))
    (define widths (fitted (its el 'sizes) (its el 'room 700)))
    (put! el 'widths widths)
    (unless (equal? widths (text-table-column-widths t))
      (define at (text-table-break t))
      (define tr (rich-text-transaction state (rich-text-change (changes-empty (editor-state-length state)) (list (property-step at (add1 at) 'column-widths widths)))))
      (when tr
        (signal-set! (its el 'state) (state-dispatch state tr))
        (invalidate! el '(measure))))))

(define (typed! el after)
  (define state (its el 'state))
  (define old (signal-peek state))
  (define grid (grid-of after))
  (signal-set! state after)
  (unless (and grid (write! el grid)) (signal-set! state old))        ; it was refused
  (define range (range-now el))
  (when range (show-lines! el (rope-ref-string (document-text (document-record-value (record-now el))) (car range) (cdr range))))
  (measure-columns! el)
  (invalidate! el '(measure)))

;; Puts into the note what the cells say. Whether it is there, or is shown there until its turn comes.
(define (write! el grid)
  (define now (its el 'source))
  (define range (range-now el))
  (define view (its el 'view))
  (define edits (if (and now range) (table-source-edits now grid) '()))
  (cond
    [(not (and now range)) #f]
    [(null? edits) #t]
    [else
     (define there (for/list ([e (in-list edits)]) (list (+ (car range) (md:edit-start e)) (+ (car range) (md:edit-end e)) (md:edit-text e))))
     (define written? (dynamic-wind (lambda () (put! el 'typing? #t)) (lambda () (type-into! view there)) (lambda () (put! el 'typing? #f))))
     (when written? (put! el 'typed (apply-edits (table-source-text now) (for/list ([e (in-list edits)]) (edit (md:edit-start e) (md:edit-end e) (md:edit-text e))))))
     written?]))
(define (type-into! view edits) (and (memq (send-edits! view 'edit-text edits) '(done running)) #t))

;; ---- the caret --------------------------------------------------------------------------------------

(define (outer el) (findf text-view? (element-ancestors el)))
(define (focused? el) (let ([root (element-root-of el)]) (and root (eq? (root-focused root) (its el 'inner)))))

(define (selected! el)
  (define inner (its el 'inner))
  (define now (its el 'source))
  (define range (range-now el))
  (define state (text-view-document inner))
  (define t (table-of state))
  (when (and now range t (focused? el))
    (define main (selection-main (text-view-state-selection (text-view-state-of inner))))
    (cond
      [(>= (sel-range-from main) (text-table-to t)) (call-soon (lambda () (when (focused? el) (or (leave! el 'after) (last-cell! el)))))]
      [else
       (define grid (table-grid (table-source-table now)))
       (define (place p)
         (define c (text-table-cell-at t (min p (text-table-break t))))
         (define-values (r n) (if c (values (text-table-cell-row c) (text-table-cell-column c)) (values 0 0)))
         (define there? (and c (< r (length grid)) (< n (length (first grid)))))
         (+ (car range) (if there? (table-source-out now (table-place->position (table-source-table now) r n (min (max 0 (- p (text-table-cell-from c))) (string-length (list-ref (list-ref grid r) n))))) 0)))
       (define its-place (selection-single (place (sel-range-from main)) (place (sel-range-to main))))
       (put! el 'mirrored its-place)
       (select-inside! (its el 'view) its-place)
       (call-soon (lambda () (show-caret! el)))])))

;; The other way: what a command, Find or Undo selected in the note's text, when it is in a cell, is selected there. The keyboard comes too when the note has it.
(define (take-selection! el)
  (define record (record-now el))
  (define selection (and record (view-of (signal-peek (its el 'shown)) (its el 'view)) (view-state-selection (view-of (signal-peek (its el 'shown)) (its el 'view)))))
  (define range (and record (range-in el record)))
  (define now (its el 'source))
  (define inner (its el 'inner))
  (define t (and inner (table-of (signal-peek (its el 'state)))))
  (when (and selection range now t (not (equal? selection (its el 'mirrored))))
    (define main (selection-main selection))
    (define (there p)
      (define place (and (< (car range) p) (<= p (cdr range)) (table-position->place (table-source-table now) (table-source-in now (- p (car range))))))
      (and place
           (< (first place) (length (text-table-rows t)))
           (let ([c (text-table-cell-ref t (first place) (second place))]) (min (text-table-cell-to c) (+ (text-table-cell-from c) (third place))))))
    (define-values (from to) (values (there (sel-range-from main)) (there (sel-range-to main))))
    (when (and from to)
      (define root (element-root-of el))
      (when (and root (eq? (root-focused root) (outer el))) (focus! inner))
      (text-view-select! inner from to))))

;; The keyboard goes to the text around: before the table, or on the line after it. Typing on the line that comes right after a table's last would be
;; a row of it, so at the end of a note there may be no such line. It is made when `make?`, which a person means by Return in the last row; else,
;; since going through a note changes nothing, 'after gives #f and the caret stays.
(define (leave! el side #:make? [make? #f])
  (define text (outer el))
  (define range (range-now el))
  (define place
    (and text range
         (cond [(eq? side 'before) (car range)]
               [(line-after el (cdr range))]
               [make? (make-line-after! el (cdr range))]
               [else #f])))
  (when place
    (focus! text)
    (text-view-select! text place place))
  (and place #t))
(define (after-text el end)
  (define all (document-text (document-record-value (record-now el))))
  (rope-ref-string all end (min (rope-length all) (+ end 200))))
(define (line-after el end)
  (match (regexp-match #px"^(\r?\n[ \t>]*)(\r?\n[ \t>]*)?(.?)" (after-text el end))
    [(list _ one more next) #:when (or more (not (string=? next ""))) (+ end (string-length one) (string-length (or more "")))]
    [_ #f]))
;; In a list or a quote it is one of that too.
(define (make-line-after! el end)
  (define break (match (regexp-match #px"^\r?\n" (after-text el end)) [(list one) one] [_ ""]))
  (define at (+ end (string-length break)))
  (define before (table-source-between (its el 'source)))
  (define new (string-append (if (string=? break "") "\n" "") (string-trim before #:left? #f) "\n" before))
  (and (type-into! (its el 'view) (list (list at at new))) (+ at (string-length new))))

;; The caret has a place in the cells alone, and not after the table in their text.
(define (last-cell! el)
  (define inner (its el 'inner))
  (define row (last (text-table-rows (table-of (text-view-document inner)))))
  (define end (text-table-cell-to (last (text-table-row-cells row))))
  (text-view-select! inner end end))

;; The table is gone, or shows as its characters: the keyboard is at the selection in the text again.
;; Rally's text view brings its own caret in sight, and the note's knows nothing of the cells'.
(define (show-caret! el)
  (define text (outer el))
  (define inner (its el 'inner))
  (define caret (and text (focused? el) (text-view-position-rect inner (text-view-state-caret (text-view-state-of inner)))))
  (when caret
    (define pane (element-absolute-bounds text))
    (define top (+ (rect-y (element-absolute-bounds inner)) (rect-y caret) -8))
    (define bottom (+ top (rect-h caret) 16))
    (define too-low (- bottom (+ (rect-y pane) (rect-h pane))))
    (define too-high (- (rect-y pane) top))
    (cond [(positive? too-high) (scroll-note! el (/ (- too-high) wheel-step))]
          [(positive? too-low) (scroll-note! el (/ too-low wheel-step))])))
(define wheel-step 16)       ; pixels in one of a wheel's lines, in Rally
(define (scroll-note! el lines) (fire! (outer el) (make-wheel-event #:dy lines)))

(define (give-back! el)
  (define text (and (focused? el) (outer el)))
  (define now (view-of (signal-peek (its el 'shown)) (its el 'view)))       ; #f: it is closed
  (when (and text now)
    (define main (selection-main (or (view-state-selection now) (selection-cursor 0))))
    (focus! text)
    (text-view-select! text (sel-range-from main) (sel-range-to main))))

;; Rally's keys, but that Undo, Bold and Italic are the note's commands, Return goes to the cell below, with Shift it breaks the line in the cell, and an arrow or Escape leaves the table.
(define (keymap-for el)
  (define usual (for/hash ([(key command) (in-hash (default-text-keymap))] #:unless (memq command '(undo redo bold italic))) (values key command)))
  (define ((or-leave name side) c)
    (define s (view-context-state c))
    (define after ((hash-ref text-commands name) c))
    (define t (table-of (view-context-document c)))
    (cond
      [(or (view-context-extend? c) (not (text-view-state? after)) (not t)) after]
      [(or (equal? (text-view-state-selection after) (text-view-state-selection s)) (>= (text-view-state-caret after) (text-table-to t))
           (and (memq name '(up down)) (same-line? (text-view-state-caret after) (text-view-state-caret s))))
       (leave! el side) #t]
      [else after]))
  ;; Up in the first line, and Down in the last, go to its ends.
  (define (same-line? a b)
    (define-values (one other) (values (text-view-position-rect (its el 'inner) a) (text-view-position-rect (its el 'inner) b)))
    (and one other (= (rect-y one) (rect-y other))))
  (define (below c)
    (define s (view-context-state c))
    (define t (table-of (view-context-document c)))
    (define cell (and t (text-table-cell-at t (text-view-state-caret s))))
    (cond [(not cell) #f]
          [(= (add1 (text-table-cell-row cell)) (length (text-table-rows t))) (leave! el 'after #:make? #t) #t]
          [else (view-move s (text-table-cell-to (text-table-cell-ref t (add1 (text-table-cell-row cell)) (text-table-cell-column cell))) 'before)]))
  (for/fold ([keys usual]) ([k (in-list (list (cons 'up (or-leave 'up 'before)) (cons 'left (or-leave 'left 'before)) (cons 'down (or-leave 'down 'after))
                                              (cons 'right (or-leave 'right 'after)) (cons 'enter below) (cons '(shift enter) (lambda (c) (view-replace c "<br>")))
                                              (cons 'escape (lambda (_) (or (leave! el 'after) (leave! el 'before)) #t))))])
    (hash-set keys (car k) (cdr k))))
