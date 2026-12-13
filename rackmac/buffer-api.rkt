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
(require racket/class racket/contract
         "buffer.rkt" "buffer-caret.rkt" "editor.rkt" "hook.rkt" "document.rkt" "document-view.rkt"
         (only-in "text-lib.rkt" changes-map-pos)
         (only-in "owner.rkt" register-undo!)
         "extension-marks.rkt"
         (only-in "text-engine/ext-marks.rkt" ext-marks-set-effect ext-marks-clear-effect
                  state-ext-mark-ranges state-ext-mark-names state-ext-mark-style))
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
  [buffer-decoration-names (->* () (any/c) (listof symbol?))]))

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
    [(engine? x) (send x text-replace! start end str)]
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
