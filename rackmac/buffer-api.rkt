#lang racket/base
;; The buffer functions of rackmac/api (docs/TEXT-ENGINE-DESIGN.md, Phase 0, "the seam";
;; docs/PLATFORM-DESIGN.md §9.2, M5): what an extension uses to read and change a document's text,
;; as functions over positions that never mention the engine underneath: Racket's text% (buffer.rkt),
;; or the new engine's state (rackmac/text-engine/, §8 Phase 3), which keeps the same contract, so an
;; extension that uses only these never calls a text% method with `send`.
;;
;; Positions are character offsets from 0, aligned with `buffer-string` (a decoration snip counts as
;; the source it stands for; doc-text.rkt). Lines are numbered from 1, as people number them. The
;; buffer argument is optional and defaults to the current tab's buffer. Every function takes only a
;; buffer that is text (document.rkt's `text` capability): a tab whose document a model owns (a
;; .docx, a CSV grid) holds only derived text, so these refuse it with an error that says so.
;;
;; Markers are positions that move with the text: an insertion before a marker moves it, a deletion
;; around it moves it to where the deletion was. #:side says where a marker exactly at an insertion
;; ends up: 'before stays before the new text (the default), 'after moves past it. Undo and Redo move
;; markers like any other edit. A swap of a decoration (a fold, a checkbox) is not an edit and moves
;; none. Replacing the whole text (reloading the file, restoring a backup) leaves every marker at the
;; start, or at the end for 'after. Markers are held weakly: one nothing refers to any more is dropped.
;;
;; Decorations are named sets of ranges an extension sets on a document to style its text (a wash
;; under it, an underline under it), never saved, never copied, never in undo, and mapped through
;; every edit as markers are, by the rules of a `mark` (docs/TEXT-ENGINE-DESIGN.md §4.3): text typed at
;; a range's edge is outside it, text typed inside it is inside, and a range whose text is all deleted
;; is dropped (Undo does not bring it back: the extension sets it again). Replacing the whole text
;; (a reload, a backup restored) drops every range. Setting a set again replaces it. A name an
;; extension registers (register-decoration-set!) is cleared everywhere when the extension unloads.
;;
;; These are the first exports of the API checked by contracts (racket/contract), so a wrong argument
;; is reported against the extension that passed it, not inside Rackmac.
(require racket/class racket/contract racket/string
         "buffer.rkt" "buffer-caret.rkt" "editor.rkt" "hook.rkt" "document.rkt" "document-view.rkt"
         (only-in "patch.rkt" set-patch-refused-message!)
         (only-in "text-lib.rkt" changes-map-pos)
         (only-in "owner.rkt" register-undo!)
         "extension-marks.rkt"
         (only-in "text-engine/ext-marks.rkt" ext-marks-set-effect ext-marks-clear-effect
                  state-ext-mark-ranges state-ext-mark-names state-ext-mark-style)
         (prefix-in x: "text-engine/ext-transactions.rkt")
         (prefix-in s: "text-engine/structure.rkt")
         (only-in "text-engine/structure-install.rkt" install-structure-provider!)
         (only-in "md-style.rkt" markdown-parser-document)
         (only-in "markdown-lib.rkt" parse-document all-extensions [document-text md-document-text])
         (only-in "mode.rkt" mode-local)
         (only-in "text-lib.rkt" string->text editor-state? editor-state-length editor-state-text text-ref-string
                  transaction? transaction-changes transaction-doc-changed? transaction-annotation
                  user-event-annotation changes-replacements text->string text-length
                  make-transaction transaction-effects selection-cursor add-to-history-annotation time-annotation
                  changes changes-new-length selection-main selection-single sel-range-anchor sel-range-head editor-state-selection))
(provide
 (contract-out
  [text-buffer? (-> any/c boolean?)]
  [buffer-path (->* () (any/c) (or/c path? #f))]
  [buffer-read-only-reason (->* () (any/c) (or/c string? #f))]
  [buffer-length (->* () (any/c) exact-nonnegative-integer?)]
  [buffer-substring (->* (exact-nonnegative-integer? exact-nonnegative-integer?) (any/c) string?)]
  [replace-range! (->* (exact-nonnegative-integer? exact-nonnegative-integer? string?) (any/c) boolean?)]
  [call-with-edit-group (->* ((-> any)) (any/c) any)]
  [insert-text (->* (string?) (any/c) any)]
  [replace-selection! (->* (string?) (any/c) any)]
  [delete-selection! (->* () (any/c) any)]
  [move-caret! (->* ((or/c 'left 'right 'up 'down) any/c (or/c 'simple 'word 'line 'page)) (any/c) any)]
  [goto-line! (->* (exact-integer?) (any/c) any)]
  [set-buffer-text! (->* (string?) (any/c) any)]
  [buffer-word-wrap? (->* () (any/c) boolean?)]
  [set-buffer-word-wrap! (->* (any/c) (any/c) void?)]
  [buffer-line-text (->* (exact-positive-integer?) (any/c) string?)]
  [buffer-selected-lines (->* () (any/c) (values exact-positive-integer? exact-positive-integer?))]
  [buffer-selection-start (->* () (any/c) exact-nonnegative-integer?)]
  [buffer-selection-end (->* () (any/c) exact-nonnegative-integer?)]
  [buffer-selection (->* () (any/c) (values exact-nonnegative-integer? exact-nonnegative-integer?))]
  [buffer-selection-or-false (-> any/c (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))]
  [set-buffer-selection! (->* (exact-nonnegative-integer? exact-nonnegative-integer?) (any/c) void?)]
  [buffer-line-count (->* () (any/c) exact-positive-integer?)]
  [buffer-position->line (->* (exact-nonnegative-integer?) (any/c) exact-positive-integer?)]
  [buffer-line-start (->* (exact-positive-integer?) (any/c) exact-nonnegative-integer?)]
  [buffer-line-end (->* (exact-positive-integer?) (any/c) exact-nonnegative-integer?)]
  [marker? (-> any/c boolean?)]
  [make-marker (->* (exact-nonnegative-integer?) (any/c #:side (or/c 'before 'after)) marker?)]
  [marker-position (-> marker? (or/c exact-nonnegative-integer? #f))]
  [marker-buffer (-> marker? any/c)]
  [marker-side (-> marker? (or/c 'before 'after))]
  [delete-marker! (-> marker? void?)]
  [decoration-style? (-> any/c boolean?)]
  [decoration-style (->* () (#:background (or/c symbol? #f) #:underline (or/c 'line 'wavy #f) #:color (or/c symbol? #f))
                         decoration-style?)]
  [set-buffer-decorations! (->* (symbol? (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))
                                (any/c #:style (or/c symbol? decoration-style?))
                                void?)]
  [register-decoration-set! (->* (symbol?) (#:style (or/c symbol? decoration-style?)) void?)]
  [clear-buffer-decorations! (->* (symbol?) (any/c) void?)]
  [buffer-decorations (->* (symbol?) (any/c) (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))]
  [buffer-decoration-style (->* (symbol?) (any/c) (or/c decoration-style? #f))]
  [buffer-decoration-names (->* () (any/c) (listof symbol?))]
  ;; transaction filters, listeners and state fields (below): tabs in the text engine only
  [text-engine-buffer? (-> any/c boolean?)]
  [editor-state? (-> any/c boolean?)]
  [editor-state-length (-> editor-state? exact-nonnegative-integer?)]
  [state-substring (-> editor-state? exact-nonnegative-integer? exact-nonnegative-integer? string?)]
  [transaction? (-> any/c boolean?)]
  [transaction-ranges (-> transaction? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]
  [transaction-user-event (-> transaction? (or/c symbol? #f))]
  [transaction-map-position (->* (transaction? exact-nonnegative-integer?) (#:side (or/c 'before 'after)) exact-nonnegative-integer?)]
  [rewrite-transaction (->* (editor-state? transaction? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))
                            (#:caret (or/c #f exact-nonnegative-integer?))
                            transaction?)]
  [add-transaction-filter! (->* (symbol? (-> editor-state? transaction? any/c)) (#:priority real?) void?)]
  [remove-transaction-filter! (-> symbol? void?)]
  [add-transaction-listener! (->* (symbol? (-> editor-state? editor-state? transaction? any)) (#:priority real?) void?)]
  [remove-transaction-listener! (-> symbol? void?)]
  [state-field? (-> any/c boolean?)]
  [state-field-name (-> state-field? symbol?)]
  [register-state-field! (->* (symbol? #:init any/c #:update (-> any/c transaction? editor-state? any/c)) (#:priority real?) state-field?)]
  [state-field-value (-> editor-state? state-field? any/c)]
  [buffer-field-value (->* (state-field?) (any/c) any/c)]
  [set-buffer-field-value! (->* (state-field? any/c) (any/c) void?)]
  ;; a document's structure (below; TEXT-ENGINE-DESIGN §4.5, §7; #559): both engines
  [structure? (-> any/c boolean?)]
  [state-structure (-> editor-state? structure?)]
  [buffer-structure (->* () (any/c) structure?)]
  [structure-length (-> structure? exact-nonnegative-integer?)]
  [structure-provider-name (-> (or/c structure? structure-provider?) symbol?)]
  [structure-root (-> structure? any/c)]
  [structure-node-kind (-> structure? any/c symbol?)]
  [structure-node-range (-> structure? any/c (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]
  [structure-node-children (-> structure? any/c list?)]
  [structure-at (-> structure? exact-nonnegative-integer? (non-empty-listof any/c))]
  [structure-outline (-> structure? (listof structure-heading?))]
  [buffer-outline (->* () (any/c) (listof structure-heading?))]
  [structure-heading? (-> any/c boolean?)]
  [structure-heading (-> exact-positive-integer? exact-nonnegative-integer? exact-nonnegative-integer? string? structure-heading?)]
  [structure-heading-level (-> structure-heading? exact-positive-integer?)]
  [structure-heading-from (-> structure-heading? exact-nonnegative-integer?)]
  [structure-heading-to (-> structure-heading? exact-nonnegative-integer?)]
  [structure-heading-text (-> structure-heading? string?)]
  [structure-provider? (-> any/c boolean?)]
  [make-structure-provider (->* (symbol? #:parse (-> string? any/c)
                                 #:root (-> any/c any/c)
                                 #:kind (-> any/c symbol?)
                                 #:range (-> any/c (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))
                                 #:children (-> any/c list?))
                                (#:update (or/c #f (-> any/c string? string?
                                                       (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))
                                                       any/c))
                                 #:outline (-> any/c (listof structure-heading?)))
                                structure-provider?)]
  [register-structure-provider! (-> symbol? structure-provider? void?)]
  [structure-provider-for (-> (or/c symbol? #f) structure-provider?)]
  [paragraph-structure-provider structure-provider?]
  [markdown-structure-provider structure-provider?]))

;; ---- which buffers, and the two engines ------------------------------------------------------
;; A buffer argument is a tab (a buffer%) or, as `(current-document)` gives it, its document. The
;; functions below work on a "target": the tab itself when its text is its own text% (buffer.rkt), or
;; its document when that is text in the new engine (document.rkt's text-model<%>, rackmac/text-engine/),
;; whose tab holds no copy of the text. The primitives just below are the only places that tell the
;; two apart; every function after them is written once, over these.

(define (engine-of b)
  (cond [(is-a? b text-model<%>) b]
        [(is-a? b buffer%) (text-model-document b)]
        [else #f]))
(define (tab-of x) (if (is-a? x text-model<%>) (send x get-tab) x))

;; The target for b, or an error naming `who`.
(define (check-buffer who b)
  (cond
    [(engine-of b) => values]
    [(text-buffer? b) b]
    [else
     (raise-argument-error who (if (is-a? b buffer%)
                                   "a buffer that is text (this tab's document is owned by a model, not text)"
                                   "a buffer")
                           b)]))

(define (engine? x) (is-a? x text-model<%>))
(define (len x) (if (engine? x) (send x text-length) (send x last-position)))
(define (line-count x) (if (engine? x) (send x text-line-count) (add1 (send x last-paragraph))))
(define (pos->line x pos) (if (engine? x) (send x text-position->line pos) (add1 (send x position-paragraph pos))))
(define (line-start x line) (if (engine? x) (send x text-line-start line) (send x paragraph-start-position (sub1 line))))
(define (line-end x line) (if (engine? x) (send x text-line-end line) (send x paragraph-end-position (sub1 line))))

(define (check-range who x start end)
  (define n (len x))
  (unless (<= start end n)
    (raise-arguments-error who "the range is not inside the buffer's text"
                           "start" start "end" end "buffer length" n)))

;; ---- reading ----------------------------------------------------------------------------------

(define (buffer-path [b (current-buffer)]) (send (tab-of (check-buffer 'buffer-path b)) get-path))
(define (buffer-read-only-reason [b (current-buffer)])
  (send (tab-of (check-buffer 'buffer-read-only-reason b)) read-only-reason))
(define (buffer-length [b (current-buffer)]) (len (check-buffer 'buffer-length b)))

;; The text between two positions, aligned with buffer-string.
(define (buffer-substring start end [b (current-buffer)])
  (define x (check-buffer 'buffer-substring b))
  (check-range 'buffer-substring x start end)
  (send x document-text start end #:keep-positions? #t))

;; ---- changing ---------------------------------------------------------------------------------

;; Why an edit would be refused, or #f: the document is read-only, its text is locked (derived text,
;; a page the app wrote), or its Language's edit guard (a Docling page's item heads) declines it.
;; text% would drop such an edit without a word, so the caller is told instead.
(define (edit-refused? x start end str)
  (if (engine? x)
      (send x edit-refusal)
      (or (send x read-only-reason)
          (send x is-locked?)
          (and (< start end) (not (send x can-delete? start (- end start))))
          (and (positive? (string-length str)) (not (send x can-insert? start (string-length str)))))))

;; Replaces the text from start to end with str as one undo step. #t if it was made, #f if the
;; document refused it (read-only, locked or guarded), in which case nothing changed. The selection
;; maps through the edit (a caret after the range moves with it), as text%'s positional insert does.
(define (replace-range! start end str [b (current-buffer)])
  (define x (check-buffer 'replace-range! b))
  (check-range 'replace-range! x start end)
  (cond
    [(edit-refused? x start end str) #f]
    [(engine? x)
     ;; an extension's transaction filter may refuse it: then the text is not changed. Inside an edit
     ;; group the edits are filtered together at the group's end, so here it counts as made.
     (define v (send x edit-version))
     (and (send x text-replace! start end str)
          (or (send x in-edit-group?) (and (= start end) (string=? str "")) (> (send x edit-version) v)))]
    [else
     (call-with-edit-group
      (lambda ()
        (when (< start end) (send x delete start end))
        (unless (string=? str "") (send x insert str start)))
      x)
     #t]))

;; Runs thunk; every edit it makes to b is one undo step (in the new engine, one transaction: what
;; reads the text inside it sees the edits so far, and the views hear of them once, at the end).
;; Groups nest. Returns what thunk returns.
(define (call-with-edit-group thunk [b (current-buffer)])
  (define x (check-buffer 'call-with-edit-group b))
  (send x begin-edit-sequence)
  (dynamic-wind void thunk (lambda () (send x end-edit-sequence))))

;; ---- the selection ----------------------------------------------------------------------------

(define (buffer-selection-start [b (current-buffer)]) (send (check-buffer 'buffer-selection-start b) get-start-position))
(define (buffer-selection-end [b (current-buffer)]) (send (check-buffer 'buffer-selection-end b) get-end-position))

(define (buffer-selection [b (current-buffer)])
  (define x (check-buffer 'buffer-selection b))
  (values (send x get-start-position) (send x get-end-position)))

;; Selects from start to end; start = end puts the caret there.
(define (set-buffer-selection! start end [b (current-buffer)])
  (define x (check-buffer 'set-buffer-selection! b))
  (check-range 'set-buffer-selection! x start end)
  (send x set-position start end)
  (void))

;; Types str at the caret, replacing the selection; the caret ends after it. #f-less: a document that
;; refuses the edit (read-only, locked, guarded) drops it without a word, as typing does.
(define (insert-text str [b (current-buffer)])
  (send (check-buffer 'insert-text b) insert str))
(define (replace-selection! str [b (current-buffer)])
  (send (check-buffer 'replace-selection! b) insert str))

;; Deletes the selection (what Delete does when something is selected).
(define (delete-selection! [b (current-buffer)])
  (send (check-buffer 'delete-selection! b) delete))

;; Moves the caret one `unit` toward `dir`, extending the selection when extend? is true. A caret
;; move, not an edit.
(define (move-caret! dir extend? unit [b (current-buffer)])
  (define x (check-buffer 'move-caret! b))
  (if (engine? x)
      (send x text-move-caret! dir (and extend? #t) unit)
      (send x move-position dir (and extend? #t) unit)))

;; ---- lines, numbered from 1 (a line is what ends at a line break, not a wrapped row) -----------

(define (buffer-line-count [b (current-buffer)]) (line-count (check-buffer 'buffer-line-count b)))

(define (buffer-position->line pos [b (current-buffer)])
  (define x (check-buffer 'buffer-position->line b))
  (check-range 'buffer-position->line x pos pos)
  (pos->line x pos))

(define (check-line who x line)
  (define n (line-count x))
  (unless (<= 1 line n)
    (raise-arguments-error who "no such line (lines are numbered from 1)" "line" line "lines" n)))

;; Where line `line` starts, and where it ends (before its line break).
(define (buffer-line-start line [b (current-buffer)])
  (define x (check-buffer 'buffer-line-start b))
  (check-line 'buffer-line-start x line)
  (line-start x line))

(define (buffer-line-end line [b (current-buffer)])
  (define x (check-buffer 'buffer-line-end b))
  (check-line 'buffer-line-end x line)
  (line-end x line))

;; Moves the caret to the start of line n, clamped to the lines there are.
(define (goto-line! n [b (current-buffer)])
  (define x (check-buffer 'goto-line! b))
  (send x set-position (line-start x (max 1 (min (line-count x) n)))))

;; The text of line `line`, as buffer-substring reads it.
(define (buffer-line-text line [b (current-buffer)])
  (buffer-substring (buffer-line-start line b) (buffer-line-end line b) b))

;; The first and last line the selection covers; a selection that ends at the very start of a line
;; does not count that line.
(define (buffer-selected-lines [b (current-buffer)])
  (define x (check-buffer 'buffer-selected-lines b))
  (define s (send x get-start-position))
  (define e (send x get-end-position))
  (define e* (if (and (> e s) (= e (line-start x (pos->line x e)))) (sub1 e) e))
  (values (pos->line x s) (pos->line x e*)))

;; ---- the whole text, and the view's wrapping ---------------------------------------------------

;; Makes the buffer a read-only page holding exactly str: for text the app writes (Help, a message
;; log), not for what a person edits. Not an edit: no undo step, no change report, the buffer reads as
;; unmodified, the caret at the start, and the text locked.
(define (set-buffer-text! str [b (current-buffer)])
  (define x (check-buffer 'set-buffer-text! b))
  (cond
    [(engine? x) (send x set-text! str)]
    [else
     (send x lock #f)
     (send x erase)
     (send x insert str)
     (send x set-position 0)
     (send x set-modified #f)
     (send x lock #t)]))

(define (buffer-word-wrap? [b (current-buffer)])
  (define x (check-buffer 'buffer-word-wrap? b))
  (and (if (engine? x) (send x word-wrap?) (send x auto-wrap)) #t))
(define (set-buffer-word-wrap! on? [b (current-buffer)])
  (define x (check-buffer 'set-buffer-word-wrap! b))
  (if (engine? x) (send x set-word-wrap! (and on? #t)) (send x auto-wrap (and on? #t)))
  (void))

;; ---- markers ----------------------------------------------------------------------------------
;; buffer: the tab. doc: the new engine's document the position was last mapped in, or #f for the
;; tab's own text%. In text%, 'text-edited reports each insertion and deletion (map-position below).
;; In the new engine, the document tells each change set it applies, an edit group's edits one by
;; one (text-engine/document.rkt's add-changes-watcher!), and the marker maps with changes-map-pos.
;; When the tab's text moves to another document (a reload or a backup restored builds a new one;
;; leaving the engine's Language puts the text into text%), that is a whole-text replacement: the
;; next read puts the marker at the start, or the end for 'after, as the contract says.

(struct marker ([pos #:mutable] buffer side [doc #:mutable]) #:authentic)

(define marker-tables (make-weak-hasheq))   ; tab -> (weak hasheq marker -> #t)
(define watched (make-ephemeron-hasheq))    ; engine document -> its watcher (made once; the watcher
                                            ; refers to its document, so not a weak hash, which would keep it)

(define (markers-of b) (hash-ref marker-tables b #f))

(define (watch! d)
  (unless (hash-ref watched d #f)
    (define tab (send d get-tab))
    (define (w cs)
      (define t (markers-of tab))
      (when t
        (for ([m (in-list (hash-keys t))])
          (define p (marker-pos m))
          (when (and p (eq? (marker-doc m) d))
            (set-marker-pos! m (changes-map-pos cs p #:side (marker-side m)))))))
    (hash-set! watched d w)
    (send d add-changes-watcher! w)))

(define (make-marker pos [b (current-buffer)] #:side [side 'before])
  (define x (check-buffer 'make-marker b))
  (check-range 'make-marker x pos pos)
  (define tab (tab-of x))
  (define d (and (engine? x) x))
  (when d (watch! d))
  (define m (marker pos tab side d))
  (hash-set! (or (markers-of tab) (let ([t (make-weak-hasheq)]) (hash-set! marker-tables tab t) t)) m #t)
  m)

;; #f once the marker is deleted.
(define (marker-position m)
  (define p (marker-pos m))
  (cond
    [(not p) #f]
    [else
     (define tab (marker-buffer m))
     (define d (engine-of tab))
     (unless (eq? d (marker-doc m))          ; the text moved to another document: replaced whole
       (set-marker-doc! m d)
       (when d (watch! d))
       (set-marker-pos! m (if (eq? (marker-side m) 'after) (if d (send d text-length) (send tab last-position)) 0)))
     (marker-pos m)]))
(define (delete-marker! m)
  (define t (markers-of (marker-buffer m)))
  (when t (hash-remove! t m))
  (set-marker-pos! m #f))

;; map-position (extension-marks.rkt): where a position goes through one insertion or deletion.
(add-hook! 'text-edited
           (lambda (b s old-end new-len)
             (define t (markers-of b))
             (when t
               (for ([m (in-list (hash-keys t))])
                 (define p (marker-pos m))
                 (when (and p (not (marker-doc m)))
                   (set-marker-pos! m (map-position p (marker-side m) s old-end new-len)))))))

;; ---- decorations ------------------------------------------------------------------------------
;; In the new engine a set is a `mark` decoration set in the state's extension-marks field
;; (text-engine/ext-marks.rkt), which the view draws and maps; on a text% it is kept and painted by
;; extension-marks.rkt. The style is the mark's spec, the same on both.

;; A style: how a set's ranges are drawn. #:background, a theme color's name ('line-highlight, 'match,
;; 'accent...), washes the text's background; #:underline 'line or 'wavy draws a line under it, in
;; #:color (a theme color's name, 'accent by default). With neither, a wash in 'line-highlight.
(define (decoration-style #:background [bg #f] #:underline [underline #f] #:color [color #f])
  (for/fold ([h (hasheq 'kind 'extension)])
            ([k (in-list '(background underline color))] [v (in-list (list (or bg (and (not underline) 'line-highlight)) underline color))]
             #:when v)
    (hash-set h k v)))
(define (decoration-style? v)
  (and (hash? v) (immutable? v) (hash-eq? v) (eq? (hash-ref v 'kind #f) 'extension)
       (for/and ([(k x) (in-hash v)])
         (case k
           [(kind) #t]
           [(background color) (symbol? x)]
           [(underline) (and (memq x '(line wavy)) #t)]
           [else #f]))))
(define (->style s) (if (symbol? s) (decoration-style #:background s) s))

;; Decoration set names an extension registers (register-decoration-set!): name -> default style.
;; Unloading the extension clears the set in every open tab and forgets the name.
(define registered (make-hasheq))

;; Registers decoration set `name` for the extension loading now: style is what
;; set-buffer-decorations! draws it in unless told otherwise. When the extension unloads, the set is
;; cleared in every open tab. Registering a name again replaces its style.
(define (register-decoration-set! name #:style [style (decoration-style)])
  (define old (hash-ref registered name #f))
  (hash-set! registered name (->style style))
  (register-undo! 'decorations
                  (lambda ()
                    (if old (hash-set! registered name old) (hash-remove! registered name))
                    (for ([b (in-list (all-buffers))] #:when (text-buffer? b))
                      (clear-buffer-decorations! name b))))
  (void))

;; Sets decoration set `name` on b to ranges (each (cons from to), inside the text; an empty range
;; makes no mark), drawn in style (a decoration-style, or a theme color's name for a wash), replacing
;; what the set held. Not an edit: no undo step, and the document stays unmodified. The style
;; defaults to the one the name was registered with, else a wash in 'line-highlight.
(define (set-buffer-decorations! name ranges [b (current-buffer)] #:style [style (hash-ref registered name decoration-style)])
  (define x (check-buffer 'set-buffer-decorations! b))
  (for ([r (in-list ranges)]) (check-range 'set-buffer-decorations! x (car r) (cdr r)))
  (define st (->style style))
  (if (engine? x)
      (send x dispatch-effects! (list (ext-marks-set-effect name ranges st)))
      (text%-set-marks! x name ranges st)))

;; Removes decoration set `name` from b; nothing when b has no such set.
(define (clear-buffer-decorations! name [b (current-buffer)])
  (define x (check-buffer 'clear-buffer-decorations! b))
  (if (engine? x)
      (when (memq name (state-ext-mark-names (send x current-state)))
        (send x dispatch-effects! (list (ext-marks-clear-effect name))))
      (text%-clear-marks! x name)))

;; The ranges of set `name` now, mapped through every edit since they were set, sorted; '() when
;; there is no such set.
(define (buffer-decorations name [b (current-buffer)])
  (define x (check-buffer 'buffer-decorations b))
  (if (engine? x) (state-ext-mark-ranges (send x current-state) name) (text%-mark-ranges x name)))

;; The style set `name` is drawn in, or #f when there is no such set.
(define (buffer-decoration-style name [b (current-buffer)])
  (define x (check-buffer 'buffer-decoration-style b))
  (if (engine? x) (state-ext-mark-style (send x current-state) name) (text%-mark-style x name)))

;; The names of the decoration sets b has, sorted.
(define (buffer-decoration-names [b (current-buffer)])
  (define x (check-buffer 'buffer-decoration-names b))
  (if (engine? x) (state-ext-mark-names (send x current-state)) (text%-mark-names x)))

(module+ test-internals (provide map-position))

;; ---- transaction filters, listeners and state fields (docs/TEXT-ENGINE-DESIGN.md §4.4, §7; #547) ----
;; text-engine/ext-transactions.rkt keeps them and runs them on every tab in the text engine.
;;
;; A filter is (state transaction) -> #f, or a string, to refuse the edit (the string tells the
;; person why, in the status bar), anything else to let it through. It must be pure: it may run for an
;; edit another filter then refuses, and it runs on every keystroke, within a budget (a few ms for all
;; the extensions' filters together; one over it is named in Messages). Filters see the edits a person
;; or a command makes, not Undo or Redo, and not a page the app writes or a file reloaded. A filter
;; may also rewrite the edit (#558): it returns a transaction made from the state it was given,
;; usually with rewrite-transaction; the filters after it see the rewrite, and it is what applies, so
;; the selection, markers and comment anchors map through it. A transaction made from another state is
;; reported in Messages, by the extension's name, and skipped. A listener is (old-state new-state
;; transaction) -> any, run after every committed change to the text, Undo and Redo included: the
;; only place side effects belong (logging, an index, a sidebar). A filter or listener that raises
;; is reported in Messages and skipped; the keystroke is never lost.
;;
;; A state field is a value every engine tab's state carries: #:init (a value, or a procedure of the
;; state) and #:update, (old-value transaction new-state) -> new-value, pure, run for every
;; transaction (a selection move too: return old-value when nothing concerns the field). An update
;; that raises is reported and the field keeps its value. set-buffer-field-value! sets it outright:
;; not an edit, no undo step, the document stays unmodified. Inside an edit group (call-with-edit-group)
;; it reads back at once and is set with the group's edits, at its value at the group's end; if the
;; group is refused, it is not set. Fields have no undo history: Undo takes back the text, not a
;; field's value, whether it was set inside a group or not.
;;
;; Everything registered while an extension loads is removed when it unloads, from every open tab.
;;
;; Tabs in Racket's text% (the `text-engine-plain-text` setting off, or a Language the engine does not
;; take) have no states and no transactions: their edits are text%'s, one insertion or deletion at a
;; time. So filters and listeners do not run there, and the first edit to such a tab while any are
;; registered is reported in Messages, once per tab, so a refusal is never silently not enforced; the
;; per-tab calls (buffer-field-value, set-buffer-field-value!) raise an error that says so. What
;; text% can do: the 'text-edited hook (buffer start old-end new-length) after each edit, for side
;; effects, on that engine only.

(define (text-engine-buffer? b) (and (engine-of b) #t))
(define (state-substring s from to)
  (define n (editor-state-length s))
  (unless (<= from to n)
    (raise-arguments-error 'state-substring "the range is not inside the state's text" "from" from "to" to "length" n))
  (text-ref-string (editor-state-text s) from to))

;; The replacements, each (list from to inserted), in the old text's coordinates, in order.
(define (transaction-ranges tr)
  (for/list ([r (in-list (changes-replacements (transaction-changes tr)))])
    (list (car r) (cadr r) (let ([ins (caddr r)]) (if (string? ins) ins (format "~a" ins))))))
(define (transaction-user-event tr)
  (define ev (transaction-annotation tr user-event-annotation))
  (and (symbol? ev) ev))
;; Where pos in the old text is in the new one; #:side as a marker's.
(define (transaction-map-position tr pos #:side [side 'before])
  (changes-map-pos (transaction-changes tr) pos #:side side))
;; A filter's rewrite of tr (#558): the edit s gets instead, as ranges (list from to text) in s's
;; text, in order and not overlapping. It keeps tr's kind of event, whether it goes in the undo
;; history, and its effects as they are: an effect that holds positions (Find's matches, an
;; extension's decorations or a field value set in an edit group, all for the text tr would have
;; made) is not mapped to the rewrite's text, so a filter that rewrites such an edit should leave
;; them out or make its own. The selection maps through the rewrite as text%'s positional insert
;; maps it (each end at or after an edit moves past its new text, so typing leaves the caret after
;; what was typed, and a caret elsewhere stays), or is a caret at #:caret, a position in the new text.
(define (rewrite-transaction s tr ranges #:caret [caret #f])
  (define len (editor-state-length s))
  (for/fold ([prev-to 0]) ([r (in-list ranges)])
    (unless (<= prev-to (car r) (cadr r) len)
      (raise-arguments-error 'rewrite-transaction "the ranges must be in order, inside the text and not overlapping"
                             "ranges" ranges "text length" len))
    (cadr r))
  (define cs (changes len ranges))
  (when (and caret (> caret (changes-new-length cs)))
    (raise-arguments-error 'rewrite-transaction "the caret is past the end of the new text"
                           "caret" caret "new length" (changes-new-length cs)))
  (define m (selection-main (editor-state-selection s)))
  (define (mp p) (changes-map-pos cs p #:side 'after))
  (make-transaction s #:changes cs
                    #:selection (if caret (selection-cursor caret) (selection-single (mp (sel-range-anchor m)) (mp (sel-range-head m))))
                    #:effects (transaction-effects tr)
                    #:annotations (for*/list ([a (in-list (list user-event-annotation add-to-history-annotation time-annotation))]
                                              [v (in-value (transaction-annotation tr a none))]
                                              #:unless (eq? v none))
                                    (cons a v))))
(define none (string->uninterned-symbol "none"))

(define (add-transaction-filter! name proc #:priority [priority 0]) (x:register-ext-filter! name proc #:priority priority))
(define (remove-transaction-filter! name) (x:unregister-ext-filter! name))
(define (add-transaction-listener! name proc #:priority [priority 0]) (x:register-ext-listener! name proc #:priority priority))
(define (remove-transaction-listener! name) (x:unregister-ext-listener! name))

(define (state-field? v) (x:ext-field? v))
(define (state-field-name f) (x:ext-field-name f))
(define (register-state-field! name #:init init #:update update #:priority [priority 0])
  (x:register-ext-field! name #:init init #:update update #:priority priority))
(define (state-field-value s f) (x:state-ext-field-value s f))

(define (engine-target who b)
  (define x (check-buffer who b))
  (unless (engine? x)
    (raise-arguments-error who (string-append "this tab's text is in Racket's text%, which has no editor states: state fields, "
                                              "transaction filters and listeners work only on tabs in Rackmac's own text engine "
                                              "(the text-engine-plain-text setting)")
                           "buffer" b))
  x)
(define (buffer-field-value f [b (current-buffer)])
  (x:state-ext-field-value (send (engine-target 'buffer-field-value b) current-state) f))
(define (set-buffer-field-value! f v [b (current-buffer)])
  (define x (engine-target 'set-buffer-field-value! b))
  (x:state-ext-field-value (send x current-state) f)      ; the field is registered and the state has fields
  ;; inside an edit group it is set on the group's state and the group's transaction carries it (#558)
  (send x dispatch-effects! (list (x:set-field-effect f v)))
  (void))

;; A patch refused at its edit group's end (patch.rkt's apply-edits!, #558) says so in the status bar.
(set-patch-refused-message! (lambda (s) (message "~a" s)))

;; Reports go to Messages; a refusal's reason to the status bar too, as a read-only tab's does.
(x:set-extension-reporter!
 (lambda (kind who item text)
   (if (eq? kind 'refused) (message "~a" text) (log-message "~a" text))))

;; A text% tab edited while filters or listeners are registered: said once per tab.
(define told-text% (make-weak-hasheq))
(add-hook! 'text-edited
           (lambda (b s old-end new-len)
             (when (and (or (pair? (x:ext-filter-names)) (pair? (x:ext-listener-names)))
                        (not (hash-ref told-text% b #f))
                        (not (messages-buffer? b)))
               (hash-set! told-text% b #t)
               (x:report-extension-problem!
                'unsupported "text%" b
                (format "~a: extensions' transaction filters and listeners (~a) do not run on this tab: its text is in Racket's text%, not Rackmac's own text engine."
                        (send b get-name)
                        (string-join (map symbol->string (append (x:ext-filter-names) (x:ext-listener-names))) ", "))))))

;; ---- a document's structure (docs/TEXT-ENGINE-DESIGN.md §4.5 items 5 and 7, §7; S3, #559) -----------
;; The structure of a text is the tree its Language's structure provider gives: Markdown's blocks
;; (heading, paragraph, list, list-item, block-quote, code-block, table, table-cell...), or, for a
;; Language with none, paragraphs (blank-line blocks: 'document, then 'paragraph). It is read-only:
;; the text is the truth, and the structure is always derived from it.
;;
;; buffer-structure gives a tab's structure on either engine, and the queries read it the same way:
;; - structure-root: the node of the whole text; structure-node-kind (a symbol), -range ((from . to),
;;   positions as buffer-substring counts them) and -children (in text order, inside its range).
;; - structure-at: the nodes holding a position, the innermost first and the root last. A position at
;;   a node's end counts as inside it when no sibling starts there (a caret just after a heading's
;;   last character is in the heading).
;; - structure-outline: the headings, in order, each a structure-heading (level from to text), text
;;   being the heading's plain text, markup stripped: the shape headings.rkt gives the Outline.
;;   Markdown's are its top-level headings (none inside a list or a quote); paragraphs have none.
;; - buffer-outline: the same headings for any tab, whatever it holds (TEXT-ENGINE-DESIGN §4.5 item 5;
;;   #560): a text tab's are structure-outline's of buffer-structure; a tab whose document a model owns
;;   (a .docx, an extension's provider) answers through its document-view<%>'s document-outline, from
;;   and to being offsets in that document's document-text.
;; Nodes are values of the provider's own; compare them by kind and range, not by equal?.
;;
;; On a tab in the text engine, the structure is the state's structure field: it describes that
;; state's text exactly, Undo included, and state-structure reads it from any state (a filter's or a
;; listener's). On a text% tab, which has no states, it is made when asked: Markdown's reuses the
;; parse the Formatted view keeps (markdown-parser-document) when it matches the text, else parses
;; the text again (the Source view, a tab never formatted); other Languages parse with their
;; provider. It is kept until the text or the Language's provider changes.
;;
;; An extension's Language gets a provider by register-structure-provider! (or define-mode's
;; #:structure); it applies to the open tabs at once and goes with the extension when it unloads.
;; A provider written here sees strings: #:parse (text) -> tree; #:update, if given,
;; (old-tree old-text new-text ranges) -> tree, ranges as transaction-ranges gives them (each
;; (list from to inserted), old coordinates); without it every edit parses the whole text again. Trees
;; and nodes must be immutable and #:root/#:kind/#:range/#:children/#:outline pure reads of them,
;; since they may run on another thread. Each edit costs at least a copy of the text, so such a
;; provider suits notes, not files of many megabytes.

(define (structure? v) (s:structure? v))
(define (state-structure s)
  (unless (s:state-has-structure? s)
    (raise-arguments-error 'state-structure "this state has no structure field (it is not a tab's plain-text state)" "state" s))
  (s:state-structure s))
(define (structure-length st) (text-length (s:structure-text st)))
(define (structure-provider-name v) (s:structure-provider-name (if (s:structure? v) (s:structure-provider v) v)))
(define (structure-root st) (s:structure-root st))
(define (structure-node-kind st n) (s:structure-node-kind st n))
(define (structure-node-range st n) (s:structure-node-range st n))
(define (structure-node-children st n) (s:structure-node-children st n))
(define (structure-outline st) (s:structure-outline st))
(define (structure-at st pos)
  (define n (structure-length st))
  (unless (<= pos n)
    (raise-arguments-error 'structure-at "the position is not inside the structure's text" "position" pos "length" n))
  (s:structure-at st pos))
(define (structure-heading? v) (s:structure-heading? v))
(define (structure-heading level from to text) (s:structure-heading level from to text))
(define (structure-heading-level h) (s:structure-heading-level h))
(define (structure-heading-from h) (s:structure-heading-from h))
(define (structure-heading-to h) (s:structure-heading-to h))
(define (structure-heading-text h) (s:structure-heading-text h))
(define (structure-provider? v) (s:structure-provider? v))
(define (structure-provider-for lang) (s:structure-provider-for lang))
(define paragraph-structure-provider s:paragraph-structure-provider)
(define markdown-structure-provider s:markdown-structure-provider)

;; text% tabs: tab -> (vector provider text structure), the text the structure was made from.
(define text%-structures (make-weak-hasheq))

(define (buffer-structure [b (current-buffer)])
  (define x (check-buffer 'buffer-structure b))
  (cond
    [(engine? x) (state-structure (send x current-state))]
    [else
     (define p (s:structure-provider-for (send x get-mode)))
     (define str (send x document-text #:keep-positions? #t))
     (define old (hash-ref text%-structures x #f))
     (cond
       [(and old (eq? (vector-ref old 0) p) (string=? (vector-ref old 1) str)) (vector-ref old 2)]
       [else
        (define st (if (eq? p s:markdown-structure-provider)
                       ;; the Formatted view's parse when it matches the text, else a fresh one: the
                       ;; Source view does not keep md-style.rkt's parse live, so after an edit made
                       ;; there it is stale, and a note that opened in Source never had one (#f)
                       (s:markdown-document-structure
                        (let ([cached (markdown-parser-document x)])
                          (if (and cached (string=? (md-document-text cached) str))
                              cached
                              (parse-document str #:extensions all-extensions))))
                       (s:text-structure p (string->text str))))
        (hash-set! text%-structures x (vector p str st))
        st])]))

;; Any tab's headings: a text tab's from its structure, a model's document's from the document itself.
;; A Language whose page is drawn from a model the text does not show as headings (Docling's) sets
;; the local `outline`, (tab) -> list of structure-heading, which is asked first.
(define (buffer-outline [b (current-buffer)])
  (define d (and (is-a? b buffer%) (not (engine-of b)) (not (text-buffer? b)) (buffer-document b)))
  (define lang-outline (and (is-a? b buffer%) (send b get-mode) (mode-local (send b get-mode) 'outline #f)))
  (cond
    [lang-outline (lang-outline b)]
    [(not d) (structure-outline (buffer-structure b))]       ; text, on either engine (or not a buffer: refused there)
    [(is-a? d document-view<%>)
     (define hs (send d document-outline))
     (unless (and (list? hs) (andmap s:structure-heading? hs))   ; an extension's: say whose fault
       (raise-arguments-error 'buffer-outline "a document's document-outline must give a list of structure-heading"
                              "document" d "gave" hs))
     hs]
    [else '()]))                                              ; a model with no view: nothing to outline

;; A provider over strings (above). The report of an update is the whole new text: what may look
;; different is not known to such a provider.
(define (make-structure-provider name #:parse parse #:root root #:kind kind #:range range #:children children
                                 #:update [update #f] #:outline [outline (lambda (tree) '())])
  (s:make-structure-provider
   name
   #:parse (lambda (memo t) (parse (text->string t)))
   #:update (lambda (memo old-tree old-text new-text cs)
              (define new-s (text->string new-text))
              (values (if update
                          (update old-tree (text->string old-text) new-s
                                  (for/list ([r (in-list (changes-replacements cs))])
                                    (list (car r) (cadr r) (let ([ins (caddr r)]) (if (string? ins) ins (format "~a" ins))))))
                          (parse new-s))
                      (s:full-structure-report (string-length new-s))))
   #:root root #:kind kind #:range range #:children children #:outline outline))

;; Registers p for Language lang (and its children without one of their own), for the extension
;; loading now. Open tabs in the engine switch to it now, and back when the extension unloads; a
;; text% tab reads it at its next query.
(define (register-structure-provider! lang p)
  ;; undos run newest first: this one, older, runs after the registry entry is put back
  (register-undo! 'structure-provider (lambda () (reinstall-structure-providers!)))
  (s:register-structure-provider! lang p)
  (reinstall-structure-providers!)
  (void))
(define (reinstall-structure-providers!)
  (for ([b (in-list (all-buffers))]) (install-structure-provider! b)))
