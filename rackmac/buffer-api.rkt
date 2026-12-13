#lang racket/base
;; The buffer functions of rackmac/api (docs/TEXT-ENGINE-DESIGN.md, Phase 0, "the seam";
;; docs/PLATFORM-DESIGN.md §9.2, M5): what an extension uses to read and change a document's text,
;; as functions over positions that never mention the engine underneath. Today that engine is
;; Racket's text% (buffer.rkt); the functions are the contract a later engine must keep, so an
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
;; These are the first exports of the API checked by contracts (racket/contract), so a wrong argument
;; is reported against the extension that passed it, not inside Rackmac.
(require racket/class racket/contract
         "buffer.rkt" "editor.rkt" "hook.rkt" "document.rkt" "document-view.rkt")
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
  [delete-marker! (-> marker? void?)]))

;; ---- which buffers ----------------------------------------------------------------------------

;; A buffer these functions work on: a buffer whose document is its own text.
(define (text-buffer? b)
  (and (is-a? b buffer%) (eq? (buffer-document b) b) (document-supports? b 'text)))

(define (check-buffer who b)
  (unless (text-buffer? b)
    (raise-argument-error who (if (is-a? b buffer%)
                                  "a buffer that is text (this tab's document is owned by a model, not text)"
                                  "a buffer")
                          b))
  b)

(define (check-range who b start end)
  (define n (send b last-position))
  (unless (<= start end n)
    (raise-arguments-error who "the range is not inside the buffer's text"
                           "start" start "end" end "buffer length" n)))

;; ---- reading ----------------------------------------------------------------------------------

(define (buffer-path [b (current-buffer)]) (send (check-buffer 'buffer-path b) get-path))
(define (buffer-read-only-reason [b (current-buffer)])
  (send (check-buffer 'buffer-read-only-reason b) read-only-reason))
(define (buffer-length [b (current-buffer)]) (send (check-buffer 'buffer-length b) last-position))

;; The text between two positions, aligned with buffer-string.
(define (buffer-substring start end [b (current-buffer)])
  (check-buffer 'buffer-substring b)
  (check-range 'buffer-substring b start end)
  (send b document-text start end #:keep-positions? #t))

;; ---- changing ---------------------------------------------------------------------------------

;; Why an edit would be refused, or #f: the document is read-only, its text is locked (derived text),
;; or its Language's edit guard (a Docling page's item heads) declines it. text% would drop such an
;; edit without a word, so the caller is told instead.
(define (edit-refused? b start end str)
  (or (send b read-only-reason)
      (send b is-locked?)
      (and (< start end) (not (send b can-delete? start (- end start))))
      (and (positive? (string-length str)) (not (send b can-insert? start (string-length str))))))

;; Replaces the text from start to end with str as one undo step. #t if it was made, #f if the
;; document refused it (read-only, locked or guarded), in which case nothing changed.
(define (replace-range! start end str [b (current-buffer)])
  (check-buffer 'replace-range! b)
  (check-range 'replace-range! b start end)
  (cond
    [(edit-refused? b start end str) #f]
    [else
     (call-with-edit-group
      (lambda ()
        (when (< start end) (send b delete start end))
        (unless (string=? str "") (send b insert str start)))
      b)
     #t]))

;; Runs thunk; every edit it makes to b is one undo step. Returns what thunk returns.
(define (call-with-edit-group thunk [b (current-buffer)])
  (check-buffer 'call-with-edit-group b)
  (send b begin-edit-sequence)
  (dynamic-wind void thunk (lambda () (send b end-edit-sequence))))

;; ---- the selection ----------------------------------------------------------------------------

(define (buffer-selection-start [b (current-buffer)]) (send (check-buffer 'buffer-selection-start b) get-start-position))
(define (buffer-selection-end [b (current-buffer)]) (send (check-buffer 'buffer-selection-end b) get-end-position))

(define (buffer-selection [b (current-buffer)])
  (check-buffer 'buffer-selection b)
  (values (send b get-start-position) (send b get-end-position)))

;; Selects from start to end; start = end puts the caret there.
(define (set-buffer-selection! start end [b (current-buffer)])
  (check-buffer 'set-buffer-selection! b)
  (check-range 'set-buffer-selection! b start end)
  (send b set-position start end))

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
  (send (check-buffer 'move-caret! b) move-position dir (and extend? #t) unit))

;; ---- lines, numbered from 1 (a line is what ends at a line break, not a wrapped row) -----------

(define (buffer-line-count [b (current-buffer)])
  (add1 (send (check-buffer 'buffer-line-count b) last-paragraph)))

(define (buffer-position->line pos [b (current-buffer)])
  (check-buffer 'buffer-position->line b)
  (check-range 'buffer-position->line b pos pos)
  (add1 (send b position-paragraph pos)))

(define (check-line who b line)
  (define n (add1 (send b last-paragraph)))
  (unless (<= 1 line n)
    (raise-arguments-error who "no such line (lines are numbered from 1)" "line" line "lines" n)))

;; Where line `line` starts, and where it ends (before its line break).
(define (buffer-line-start line [b (current-buffer)])
  (check-buffer 'buffer-line-start b)
  (check-line 'buffer-line-start b line)
  (send b paragraph-start-position (sub1 line)))

(define (buffer-line-end line [b (current-buffer)])
  (check-buffer 'buffer-line-end b)
  (check-line 'buffer-line-end b line)
  (send b paragraph-end-position (sub1 line)))

;; Moves the caret to the start of line n, clamped to the lines there are.
(define (goto-line! n [b (current-buffer)])
  (check-buffer 'goto-line! b)
  (send b set-position (send b paragraph-start-position (max 0 (min (send b last-paragraph) (sub1 n))))))

;; The text of line `line`, as buffer-substring reads it.
(define (buffer-line-text line [b (current-buffer)])
  (buffer-substring (buffer-line-start line b) (buffer-line-end line b) b))

;; The first and last line the selection covers; a selection that ends at the very start of a line
;; does not count that line.
(define (buffer-selected-lines [b (current-buffer)])
  (check-buffer 'buffer-selected-lines b)
  (define s (send b get-start-position))
  (define e (send b get-end-position))
  (define e* (if (and (> e s) (= e (send b paragraph-start-position (send b position-paragraph e)))) (sub1 e) e))
  (values (add1 (send b position-paragraph s)) (add1 (send b position-paragraph e*))))

;; ---- the whole text, and the view's wrapping ---------------------------------------------------

;; Makes the buffer a read-only page holding exactly str: for text the app writes (Help, a message
;; log), not for what a person edits. Not an edit: no undo step, no change report, the buffer reads as
;; unmodified, the caret at the start, and the text locked.
(define (set-buffer-text! str [b (current-buffer)])
  (check-buffer 'set-buffer-text! b)
  (send b lock #f)
  (send b erase)
  (send b insert str)
  (send b set-position 0)
  (send b set-modified #f)
  (send b lock #t))

(define (buffer-word-wrap? [b (current-buffer)]) (and (send (check-buffer 'buffer-word-wrap? b) auto-wrap) #t))
(define (set-buffer-word-wrap! on? [b (current-buffer)])
  (send (check-buffer 'set-buffer-word-wrap! b) auto-wrap (and on? #t))
  (void))

;; ---- markers ----------------------------------------------------------------------------------

(struct marker ([pos #:mutable] buffer side) #:authentic)

(define marker-tables (make-weak-hasheq))   ; buffer -> (weak hasheq marker -> #t)

(define (markers-of b) (hash-ref marker-tables b #f))

(define (make-marker pos [b (current-buffer)] #:side [side 'before])
  (check-buffer 'make-marker b)
  (check-range 'make-marker b pos pos)
  (define m (marker pos b side))
  (hash-set! (or (markers-of b) (let ([t (make-weak-hasheq)]) (hash-set! marker-tables b t) t)) m #t)
  m)

;; #f once the marker is deleted.
(define (marker-position m) (marker-pos m))
(define (delete-marker! m)
  (define t (markers-of (marker-buffer m)))
  (when t (hash-remove! t m))
  (set-marker-pos! m #f))

;; Where a position goes when the text from s to old-end is replaced by new-len characters
;; (buffer.rkt's 'text-edited reports each insertion and each deletion this way). Pure.
(define (map-position pos side s old-end new-len)
  (cond
    [(< pos s) pos]
    [(> pos old-end) (+ pos new-len (- s old-end))]
    [(and (= pos s) (or (eq? side 'before) (< s old-end))) s]   ; at the start: stays (a deletion keeps it too)
    [(= pos old-end) (+ s new-len)]                              ; at the end: after the new text
    [else s]))                                                  ; inside what was deleted

(add-hook! 'text-edited
           (lambda (b s old-end new-len)
             (define t (markers-of b))
             (when t
               (for ([m (in-list (hash-keys t))])
                 (define p (marker-pos m))
                 (when p (set-marker-pos! m (map-position p (marker-side m) s old-end new-len)))))))

(module+ test-internals (provide map-position))
