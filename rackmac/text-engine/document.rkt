#lang racket/base
;; A plain-text document in the new engine (docs/TEXT-ENGINE-DESIGN.md §8, Phase 3; PLATFORM-DESIGN
;; §10.3): document<%> and document-view<%> over a rackmac-text editor-state, shown in the engine's
;; own view (view.rkt). The state is the one source of truth: the tab (a buffer%) holds no copy of
;; the text, only its path, Language, encoding, line endings and read-only reason.
;; What reads a tab's text reads it here, through text-model<%> (document.rkt) and buffer-caret.rkt.
;;
;; As table-document% and docx-document% do, this owns the tab's modified flag (Save, the tab's dot,
;; closing): the tab asks it, and it tells the tab when the flag may have changed. It also runs
;; 'text-changed for the tab after each edit: the word count, recovery's autosave and the status bar
;; listen there.
;;
;; The modified state is the undo tree's position: the document is unmodified exactly when the
;; history is at the step that was saved, so undoing back to it clears the dot, as text% does.
(require racket/class racket/draw (only-in racket/path path-only)
         "view-core.rkt" "layout.rkt" "ext-marks.rkt" "engine-extensions.rkt"
         (only-in "../host.rkt" call-soon)
         (only-in "mark-style.rkt" mark-kind-of mark-kind-ranges mark-kind-set-effect)
         (only-in "edit-planners.rkt" plan-edit kind-copy-filter kind-paste-filter kind-copied!)
         (only-in "state-kind.rkt" state-kind-field state-kind-effect current-state-kind)
         (only-in "live-docs.rkt" set-live-doc-runner!)
         "structure-install.rkt"            ; the structure field (structure.rkt) and its provider by Language
         (only-in "structure.rkt" state-has-structure? state-structure structure-outline)
         ;; a kind's views (Formatted / Source): the state's view, the effect that switches it, and what each
         ;; kind registered for its panes (Markdown's: md-engine-view.rkt, loaded by lang-markdown-engine.rkt)
         (only-in "note-view.rkt" state-note-view note-view-effect kind-views-ref
                  kind-views-deriver kind-views-visible-text kind-views-switched)
         (only-in "view-kinds.rkt" set-style-mono-face!)
         ;; registers extensions' filters, listeners and fields (#547); a field set inside a group (#558)
         (only-in "ext-transactions.rkt" set-field-effect set-field-effect-field state-ext-field-value
                  ext-refusals ext-last-refusal)
         (rename-in "../text-lib.rkt" [text-line-end text-line-end*] [text-line-count text-line-count*])
         "../document.rkt" "../document-view.rkt" "../hook.rkt" "../fileio.rkt"
         (only-in "../theme.rkt" prose-face mono-face font-size)
         (only-in "../ui/tokens.rkt" current-appearance set-appearance!)
         (only-in "../event-key.rkt" event->key)
         (only-in "../keymap.rkt" lookup-key)
         (only-in "../command.rkt" find-command command-enabled? run-command/safe))
(provide engine-document% engine-document-of make-engine-state engine-view-font
         engine-print-font engine-printer-dc set-printer-dc-maker! call-with-light-ink
         set-engine-message!)

;; The engine tells a person what it refused (a locked page, a read-only one) through `message`, which
;; the app owns (editor.rkt's: the Activity log and the echo line). The engine may not require the
;; editor (layers: tools/layers.rkt), so the app hands it over once with `set-engine-message!`
;; (lang-plain-text.rkt, which loads before the first tab). With no app the line goes to Racket's log.
(define engine-message
  (lambda (fmt . args)
    (log-message (current-logger) 'info 'rackmac-engine (apply format fmt args) #f)))
(define (set-engine-message! f) (set! engine-message f))
(define (message fmt . args) (apply engine-message fmt args))

;; A state with the extensions registered for plain text (engine-extensions.rkt): undo (typing within
;; 500 ms joins a step), folds (the view draws them; none are made yet), extensions' decorations, and
;; whatever a feature registered (Find's matches, spell check's misspellings). Nothing is listed here: each
;; feature registers itself, and is loaded by its own entry module (Find's by find-highlight.rkt, Spelling's
;; by spell-engine.rkt) before any state it is wanted in is made; the core's (ext-marks.rkt, layout.rkt) are
;; required above. caret: where the
;; selection starts (a backup restored, recovery.rkt), at most the text's length.
;; kind: 'plain-text, or 'markdown for a note in the engine (Settings > Experimental; Phase 4, F0):
;; plain text's extensions and Markdown's own (its Formatted styles, checkboxes, image previews).
(define (make-engine-state str #:caret [caret 0] #:kind [kind 'plain-text])
  (parameterize ([current-state-kind kind])
    (make-editor-state str #:selection (selection-cursor caret) #:extensions (kind-extensions kind))))
;; every engine state records its kind (state-kind.rkt: the key of the view's edit planners)
(define (kind-extensions kind)
  (cons state-kind-field
        (if (eq? kind 'plain-text)
            (engine-extensions 'plain-text)
            (engine-extensions kind #:with '(plain-text)))))
(set-style-mono-face! mono-face)

;; The font plain text is drawn in: the prose face at the editor's size (one point larger, as
;; "Prose" is), or the code face. Zoom changes the size (theme.rkt's set-font-size!, then
;; 'theme-changed): one font% per size, so a view asked to take the same font again does nothing.
(define view-fonts (make-hash))
(define (engine-view-font #:code? [code? #f] #:size [size (+ font-size 1)])
  (hash-ref! view-fonts (cons size code?)
             (lambda () (make-font #:size size #:face (if code? mono-face prose-face)
                                   #:family (if code? 'modern 'roman) #:size-in-pixels? #t))))

;; Printing (G1): the body at 12 pt, as Export as PDF prints a text% note (pdf-export.rkt's print
;; size, 11, plus Prose's point), whatever the screen's zoom; on paper a "pixel" is a point.
(define (engine-print-font #:code? [code? #f]) (engine-view-font #:code? code? #:size 12))

;; Runs thunk with the light appearance's ink (ui/tokens.rkt), then puts the screen's back: what is
;; printed is dark ink on paper whatever the screen shows. Only the tokens change, nothing is
;; restyled, and the drawing in thunk must not yield to the event loop (no frame is painted meanwhile).
(define (call-with-light-ink thunk)
  (define was current-appearance)
  (dynamic-wind (lambda () (set-appearance! 'light)) thunk (lambda () (set-appearance! was))))

;; The printer's dc for Print: a parameter so tests record the pages instead (a printer-dc% shows
;; the print panel at end-doc).
;; The default is the host's printer (gui-host.rkt installs racket/gui's printer-dc%).
(define printer-dc-maker
  (lambda () (raise-arguments-error 'print "this host has no printer")))
(define (set-printer-dc-maker! make) (set! printer-dc-maker make))
(define engine-printer-dc (make-parameter (lambda () (printer-dc-maker))))


(define (engine-document-of b)
  (define d (buffer-document b))
  (and (is-a? d engine-document%) d))

;; Every engine document not yet collected. When an extension registers or unregisters an engine
;; extension (engine-extensions.rkt; VIEW-API-A, docs/VIEW-API-DESIGN.md §4), each document whose kind takes
;; that kind's extensions is reconfigured to the list now (engine-extensions-changed!): its fields kept, a
;; new one started from its init, a removed one dropped; each pane keeps its own view and selection.
(define live-engine-docs (make-weak-hasheq))
(on-engine-extensions-changed!
 (lambda (k) (for ([d (in-list (hash-keys live-engine-docs))]) (send d engine-extensions-changed! k))))

(define engine-document%
  (class* object% (document-view<%> text-model<%>)
    (super-new)
    ;; tab: the buffer% this document is attached to. state: the editor-state read from the file.
    ;; wrap?: wrap at the prose measure (a note) or not at all (scrolled sideways).
    ;; kind: 'plain-text, 'markdown (a decorated view: Phase 4, F0) or 'code (decorated: its colors; E1).
    (init-field tab state [wrap? #t] [kind 'plain-text])
    (define sd (make-shared-doc state #:guard (lambda (tr) (edit-allowed?))))
    (hash-set! live-engine-docs this #t)
    ;; Not set-kind!: that one ends the undo step and gives every inactive pane the active one's
    ;; Formatted or Source. Here each pane keeps its own view and selection, and no undo boundary is
    ;; added: Undo takes back what it would have without the load.
    (define/public (engine-extensions-changed! k)
      (when (or (eq? k kind) (eq? k 'plain-text))
        (define exts (kind-extensions kind))
        (define s (state-reconfigure (shared-doc-state sd) exts))
        (when pending
          (set! group-start s)
          (set! pending (state-reconfigure pending exts)))
        (set-shared-doc-state! sd s)
        (for ([v (in-list views)])
          (unless (eq? v view)
            (define mode (hash-ref view-modes v #f))
            (send v deactivate! (or (send v get-own-selection) (editor-state-selection s))
                  (pane-deriver mode)))
          (send v kinds-changed! 'style-source))))
    ;; Work from outside the document (live-docs.rkt: a restyle or reparse of every open note) waits
    ;; for an edit group in progress to end: a transaction between the group's start and its one
    ;; transaction would break the group's commit (on-change's flush-start).
    (define after-group '())
    (set-live-doc-runner! sd (lambda (work) (if (or pending flushing) (set! after-group (append after-group (list work))) (work))))
    (define (run-after-group!)
      (unless (or pending flushing (null? after-group))
        (define ws after-group)
        (set! after-group '())
        (for ([w (in-list ws)]) (w))))
    (define saved-node (history-current (state-history state)))
    (define forced-modified? #f)
    (define version 0)
    ;; view: the active view, the one last focused (current-view); views: every view of this
    ;; document, the active one included (a split shows two: E2, TEXT-ENGINE-DESIGN §5.1).
    ;; view-modes: an inactive view's Formatted or Source (Markdown), or #f.
    (define view #f)
    (define views '())
    (define view-modes (make-hasheq))
    (define locked? #f)                ; set-text!'s read-only page: no edit applies
    ;; An edit group (begin-edit-sequence ... end-edit-sequence): the edits apply to `pending`, a
    ;; state only this document sees, so what reads the text inside the group sees them; the group's
    ;; end dispatches ONE transaction, from group-start to pending, so it is one history step and
    ;; the views and watchers hear of it once. group-changes: the change sets applied, newest first,
    ;; each as (cons change-set text-it-applied-to), so a refused group can be taken back edit by edit.
    (define group-depth 0)
    (define group-start #f)
    (define pending #f)
    (define group-changes '())
    ;; While a group's end is dispatched: (flush start applied cs committed?): the state it starts
    ;; from, its edits (as group-changes, oldest first), their composition, and whether it committed.
    ;; The group's own commit (old is start) takes it and clears it first thing, so a dispatch made by
    ;; what that commit runs ('text-changed: the find bar sets its marks; a hook makes a group) is
    ;; that dispatch's own, and a group made there has a flush of its own (#558 review).
    (struct flush (start applied cs [committed? #:mutable]))
    (define flushing #f)
    ;; why the guard refused, during a group's end (edit-allowed?)
    (define guard-why #f)
    ;; Procedures called with each change set applied to the text, in order: each edit of a group
    ;; as it is made (not the group's one transaction), each other transaction as it commits. The
    ;; seam's markers map through these (buffer-api.rkt), so they move exactly as on text%.
    (define changes-watchers '())

    ;; ---- what the view and the readers use ----
    (define/public (get-tab) tab)
    (define/public (get-shared-doc) sd)
    (define/public (get-state) (shared-doc-state sd))
    (define/public (current-view) view)
    (define/public (get-views) views)
    ;; text: the seam (buffer-api.rkt) works on it, so the features built on the seam do (§8, Phase 3
    ;; step 2).
    ;; zoom, print: View > Zoom In, Out and Actual Size, and File > Print (G1).
    (define/public (document-capabilities) '(text text-model zoom print))
    (define (st) (or pending (shared-doc-state sd)))
    (define (txt) (editor-state-text (st)))
    (define (main) (selection-main (editor-state-selection (st))))

    ;; ---- text-model<%> ----
    (define/public (text-length) (editor-state-length (st)))
    (define/public (text-selection) (let ([m (main)]) (cons (sel-range-from m) (sel-range-to m))))
    (define/public (text-position->line pos) (text-offset->line (txt) (max 0 (min pos (text-length)))))
    (define/public (text-line-start line) (text-line->offset (txt) line))
    (define/public (text-line-end line) (text-line-end* (txt) line))
    (define/public (text-line-count) (text-line-count* (txt)))
    (define/public (add-changes-watcher! proc) (set! changes-watchers (append changes-watchers (list proc))))
    (define/public (remove-changes-watcher! proc) (set! changes-watchers (remq proc changes-watchers)))
    (define (tell-changes! cs) (for ([w (in-list changes-watchers)]) (w cs)))
    ;; Whether an edit would be refused: the tab is read-only, or the text is a locked page.
    (define/public (edit-refusal) (or (read-only-reason) (and locked? "This page cannot be edited.")))
    ;; Replaces from s to e with str as one undo step (inside a group, part of the group's), the
    ;; selection mapped through it as text%'s positional insert maps it: each end at or after the
    ;; edit moves past the new text, so a range whose end is where text goes in grows to hold it
    ;; (the state's own mapping would not grow a range at its edges). #t if made.
    (define/public (text-replace! s e str)
      (cond
        [(edit-refusal) #f]
        [else
         (define cs (changes (text-length) (list (list s e str))))
         (define m (main))
         (define (mp p) (changes-map-pos cs p #:side 'after))
         (apply-tr! (make-transaction (st) #:changes cs
                                      #:selection (selection-single (mp (sel-range-anchor m)) (mp (sel-range-head m)))
                                      #:annotations (list (cons user-event-annotation 'input))))
         #t]))
    ;; Moves the caret as an arrow key does: dir 'left 'right 'up 'down, unit 'simple 'word 'line
    ;; 'page; extend? keeps the selection's anchor. Through the view when there is one (rows, pages);
    ;; without one, by characters, words and lines of the text.
    (define/public (text-move-caret! dir extend? unit)
      (cond
        [(and view (not pending))
         (define code (case dir
                        [(left right) dir]
                        [(up) (if (eq? unit 'page) 'prior 'up)]
                        [else (if (eq? unit 'page) 'next 'down)]))
         (define by (if (memq dir '(left right)) (case unit [(word) 'word] [(line) 'line] [else 'char]) 'char))
         (send view handle-key! code #:extend? extend? #:by by)
         (void)]
        [else
         (define m (main))
         (define c (sel-range-head m))
         (define t (txt))
         (define len (text-length))
         (define line (text-position->line c))
         (define (column-on l) (min (+ (text-line-start l) (- c (text-line-start line))) (text-line-end l)))
         (define target
           (case dir
             [(left) (case unit [(word) (word-boundary t c -1)] [(line) (text-line-start line)] [else (max 0 (sub1 c))])]
             [(right) (case unit [(word) (word-boundary t c 1)] [(line) (text-line-end line)] [else (min len (add1 c))])]
             [(up) (if (> line 1) (column-on (if (eq? unit 'page) (max 1 (- line 20)) (sub1 line))) 0)]
             [else (if (< line (text-line-count)) (column-on (if (eq? unit 'page) (min (text-line-count) (+ line 20)) (add1 line))) len)]))
         (apply-tr! (make-transaction (st) #:selection (if extend? (selection-single (sel-range-anchor m) target) (selection-cursor target))))]))
    ;; The word (or run of spaces or punctuation) around pos on its line, as a double click takes
    ;; it: buffer.rkt's word-bounds-at for this document.
    (define/public (word-bounds-at pos)
      (define line (text-position->line pos))
      (define ls (text-line-start line))
      (define text (document-text ls (text-line-end line)))
      (define len (string-length text))
      (cond
        [(zero? len) (values pos pos)]
        [else
         (define off (- pos ls))
         (define (class-at i)
           (and (>= i 0) (< i len)
                (let ([ch (string-ref text i)])
                  (cond [(or (char-alphabetic? ch) (char-numeric? ch) (eqv? ch #\_)) 'word]
                        [(char-whitespace? ch) 'space] [else 'punct]))))
         (define left (class-at (sub1 off)))
         (define right (class-at off))
         (define i (cond [(eq? right 'word) off] [(eq? left 'word) (sub1 off)] [right off] [else (sub1 off)]))
         (define cls (class-at i))
         (define s (let loop ([j i]) (if (eq? (class-at (sub1 j)) cls) (loop (sub1 j)) j)))
         (define e (let loop ([j i]) (if (eq? (class-at (add1 j)) cls) (loop (add1 j)) (add1 j))))
         (values (+ ls s) (+ ls e))]))
    ;; Word Wrap: at the prose measure, or not at all.
    (define/public (word-wrap?) wrap?)
    (define/public (set-word-wrap! on?)
      (set! wrap? (and on? #t))
      (for ([v (in-list views)]) (if (code?) (send v set-wrapping! #f wrap?) (send v set-wrapping! wrap? #f))))
    ;; Code (E1, kind 'code: lang-code-engine.rkt): the code face, and wrapped at the view's width or
    ;; not at all (scrolled sideways), never at the prose measure.
    (define (code?) (eq? kind 'code))
    ;; The tab changed Language to one whose documents are of another kind (Plain Text, Markdown, code:
    ;; lang-plain-text.rkt's kind hook). The document stays: its state is reconfigured to the new kind's
    ;; extensions (rackmac-text's state-reconfigure), which keeps every field both kinds have (the undo
    ;; history, the folds, Find's matches, the misspellings, extensions' decorations, the structure) and
    ;; the text and selection, and starts the new kind's own (Markdown's styles, code's colors). Not an
    ;; edit: no text changes, so no undo step, nothing modified, no 'text-changed, and the history
    ;; (changes and selections only) stays valid in either kind. The change ends the undo step typing
    ;; may still join (history-boundary-transaction), so Undo never takes back typing from both sides.
    ;; Every view stays (the scroll, a split's panes, frame.rkt's view for the document), restyled:
    ;; decorated or not, the face, the wrapping (wrap?: the new Language's), the folder for images.
    ;; An inactive pane keeps its own selection, and derives its state as the new kind's panes do
    ;; (Markdown's: its own Formatted or Source and inline markup; deactivate-view!).
    ;; Inside an edit group (begin-edit-sequence), the group stays open: its start and its pending
    ;; state are both reconfigured, and its end commits its edits on the new kind's state as usual.
    (define/public (set-kind! k #:wrap? [w? wrap?])
      (define exts (kind-extensions k))
      ;; the state records its new kind (state-kind.rkt): no change, so no undo step
      (define (kind-set s) (apply-transaction s (make-transaction s #:effects (list (effect state-kind-effect k)))))
      (define s0 (state-reconfigure (shared-doc-state sd) exts))
      (define s (kind-set (apply-transaction s0 (history-boundary-transaction s0))))
      (set! kind k)
      (set! wrap? (and w? #t))
      (when pending
        (set! group-start s)
        (set! pending (kind-set (state-reconfigure pending exts))))
      (set-shared-doc-state! sd s)
      (hash-clear! view-modes)
      (for ([v (in-list views)])
        ;; first: an inactive pane's old deriver reads the old kind's fields
        (unless (eq? v view)
          (define own (or (send v get-own-selection) (editor-state-selection s)))
          (define mode (view-mode-of s))
          (hash-set! view-modes v mode)
          (send v deactivate! own (pane-deriver mode)))
        (send v set-resource-dir! (let ([p (send tab get-path)]) (and p (path-only p))))   ; Save As moved it
        (send v set-decorated! (not (eq? kind 'plain-text)))
        (send v set-font! (view-font))
        (if (code?) (send v set-wrapping! #f wrap?) (send v set-wrapping! wrap? #f))))
    (define (view-font) (if (code?) (engine-view-font #:code? #t #:size font-size) (engine-view-font)))
    ;; seam's set-buffer-text!: the document becomes a read-only page holding exactly str. Not an
    ;; edit: no undo step (the history starts again), unmodified, the caret at the start, locked.
    (define/public (set-text! str)
      (end-group-now!)
      (define old (st))
      (define tr (make-transaction old #:changes (list (list 0 (editor-state-length old) str))
                                   #:selection (selection-cursor 0)
                                   #:annotations (list (cons add-to-history-annotation #f))))
      (set! locked? #f)
      (doc-dispatch! sd tr)
      (note-saved!)
      (note-modified!)
      (set! locked? #t))

    ;; The Activity log's next line (editor.rkt's log-message): str added at the end of a page the app
    ;; writes, as set-text! writes one: not an edit (no undo step, so a long log keeps no history; no
    ;; extension's filter sees it), the document left unmodified and as locked as it was.
    (define/public (append-text! str)
      (end-group-now!)
      (define old (st))
      (define n (editor-state-length old))
      (define was-locked? locked?)
      (set! locked? #f)
      ;; the line is no edit: the flag is checked once it is saved, not in between (on-change)
      (dynamic-wind
       (lambda () (set! appending? #t))
       (lambda ()
         (doc-dispatch! sd (make-transaction old #:changes (list (list n n str))
                                             #:annotations (list (cons add-to-history-annotation #f)))))
       (lambda () (set! locked? was-locked?) (set! appending? #f)))
      (note-saved!)
      (note-modified!))

    ;; Recovery (recovery.rkt, TEXT-ENGINE-DESIGN §8 Phase 3 item 4): what an automatic backup takes,
    ;; on the GUI thread and in O(1): the immutable text (a worker writes it out; nothing can change
    ;; it meanwhile) and the caret. Inside an edit group, the group's text so far.
    (define/public (backup-source) (values (txt) (sel-range-from (main))))
    ;; A backup put back over the text read from the file: one transaction that replaces the whole
    ;; text, with the caret where the backup had it, so one Undo returns to the file's text (as a
    ;; restore into a text% tab does). Raises if the tab refuses edits (read-only), so the backup is
    ;; kept and reported rather than dropped.
    (define/public (restore-text! str caret)
      (end-group-now!)
      (define old (shared-doc-state sd))
      (define len (string-length str))
      (unless (doc-dispatch! sd (make-transaction old #:changes (list (list 0 (editor-state-length old) str))
                                                  #:selection (selection-cursor (max 0 (min caret len)))))
        (error 'restore-text! "the document refused the backup: ~a" (edit-refusal)))
      (when view (send view show-caret!) (send view refresh)))

;; A mark kind's marks set outright (mark-style.rkt's register-mark-kind!, with #:set-effect; Find's
    ;; highlights: find-highlight.rkt sends its 'match ranges here): `mark` decorations in the kind's state
    ;; field, which the view draws and maps through each edit. Not an edit: no undo step, nothing modified, no
    ;; 'text-changed. Nothing for a kind not registered, or one this state has no field for. Inside an edit
    ;; group the ranges are for the pending text, so they are set there and the group's transaction carries
    ;; them out (below, end-group-now!).
    (define/public (set-kind-marks! name ranges)
      (define k (mark-kind-of name))
      (define set (and k (mark-kind-set-effect k)))
      (cond
        [(not (and set (kind-ranges k (st)))) (void)]
        [pending (set! pending (apply-transaction pending (make-transaction pending #:effects (list (set ranges)))))
                 (unless (memq k group-mark-kinds) (set! group-mark-kinds (cons k group-mark-kinds)))]
        [else (doc-dispatch! sd (make-transaction (st) #:effects (list (set ranges))))]))
    ;; A kind's marks as the state holds them now, mapped through every edit since they were set; '() for
    ;; a kind not registered or a state without its field.
    (define/public (kind-mark-ranges name)
      (define k (mark-kind-of name))
      (or (and k (kind-ranges k (st))) '()))
    (define (kind-ranges k s) (let ([f (mark-kind-ranges k)]) (and f (f s))))
    (define group-mark-kinds '())       ; the mark kinds set inside the group

    ;; Extensions' decoration sets (ext-marks.rkt; rackmac/buffer-api.rkt's set-buffer-decorations!):
    ;; effects that change no text, so no undo step, nothing modified, no 'text-changed. Inside an
    ;; edit group they apply to the pending state, and the group's one transaction carries the sets'
    ;; end value (end-group-now!). current-state: the state reads see, the pending one in a group.
    (define/public (current-state) (st))
    ;; An extension's field set inside the group (set-buffer-field-value!, #558) is set on the pending
    ;; state, so it reads back at once, and the group's transaction sets it to its value at the
    ;; group's end (later edits in the group may have updated it). A refused group sets nothing.
    (define/public (dispatch-effects! effects)
      (cond
        [pending (set! pending (apply-transaction pending (make-transaction pending #:effects effects)))
                 (set! group-ext-marks? #t)
                 (for ([e (in-list effects)])
                   (define f (set-field-effect-field e))
                   (when (and f (not (memq f group-fields)))
                     (set! group-fields (cons f group-fields))))]
        [else (doc-dispatch! sd (make-transaction (st) #:effects effects))])
      (void))
    (define group-ext-marks? #f)
    (define group-fields '())          ; extensions' fields set inside the group
    ;; Whether the last group to end was refused: #f, or why: the guard's reason, the refusing
    ;; extension filter's, or "" when the refuser gave none (Docling's page guard).
    ;; patch.rkt's apply-edits! reads it, so a patch refused at its group's end is not reported made.
    (define last-refusal #f)
    (define/public (group-refusal) last-refusal)

    ;; ---- after every change ----
    (define (on-change old new tr)
      (define f flushing)
      (cond
        [(and f (eq? old (flush-start f))) (set! flushing #f) (group-committed! f tr)]
        [(transaction-doc-changed? tr) (tell-changes! (transaction-changes tr))])
      (when (transaction-doc-changed? tr)
        ;; typing joined to the step that was saved changes the text but not the step: the saved
        ;; text is then no step of the history, and no undo returns to it
        (when (and (eqv? saved-node (history-current (state-history new)))
                   (eqv? (history-current (state-history old)) (history-current (state-history new))))
          (set! saved-node #f))
        (set! version (add1 version))
        (unless appending? (note-modified!))
        (run-hook 'text-changed tab))
      (run-hook 'status-changed))
    (doc-watch! sd on-change)
    ;; The group's end committed tr. The changes watchers heard of each of its edits as it was made; if
    ;; a filter rewrote it, they are told the edits' inverses, then what was committed. Here, before
    ;; 'text-changed runs, since the comment anchors are carried on it (annotations.rkt).
    (define (group-committed! f tr)
      (set-flush-committed?! f #t)
      (define done (transaction-changes tr))
      (unless (equal? done (flush-cs f))
        (untell-group! f)
        (unless (changes-empty? done) (tell-changes! done))))
    (define (untell-group! f)
      (for ([a (in-list (reverse (flush-applied f)))]) (tell-changes! (changes-invert (car a) (cdr a)))))
    (define (edit-allowed?)
      (define why (edit-refusal))
      (when why (message "~a" why) (set! guard-why why))
      (not why))

    ;; One edit from outside the view (a command, an extension): the text from s to e replaced by
    ;; str, the caret after it. One undo step.
    (define (replace! s e str #:event [event 'input])
      (define len (text-length))
      (define s* (max 0 (min s len))) (define e* (max s* (min e len)))
      (apply-tr! (make-transaction (st) #:changes (list (list s* e* str))
                                   #:selection (selection-cursor (+ s* (string-length str)))
                                   #:annotations (list (cons user-event-annotation event)))))
    (define (select! s e)
      (define len (text-length))
      (apply-tr! (make-transaction (st) #:selection (selection-single (max 0 (min s len)) (max 0 (min e len))))))

    ;; Every edit and selection change from outside the view goes here: inside a group to the
    ;; pending state (the change set told to the watchers at once), otherwise to the shared document.
    (define (apply-tr! tr)
      (cond
        [pending
         (when (and (transaction-doc-changed? tr) (edit-refusal)) (message "~a" (edit-refusal)))
         (unless (and (transaction-doc-changed? tr) (edit-refusal))
           (define before (editor-state-text pending))
           (set! pending (apply-transaction pending tr))
           (when (transaction-doc-changed? tr)
             (set! group-changes (cons (cons (transaction-changes tr) before) group-changes))
             (tell-changes! (transaction-changes tr))))]
        [else (doc-dispatch! sd tr)]))
    ;; The group's end: one transaction from where it started to where its edits left the text and
    ;; the selection. Nothing when the group changed nothing.
    ;; The changes watchers heard of each edit as it was made (above). If the transaction is refused
    ;; (the guard, a filter: Docling's page guard, an extension's), nothing changed, so they are told
    ;; each edit's inverse, newest first, and the markers and anchors go back (#558). Positions are
    ;; mapped through each change in turn, not through the composition, which merges ranges that
    ;; touch (rackmac-text/changes.rkt). If a filter rewrote it, they are told the edits' inverses,
    ;; then the change set that was committed. A position that was inside text an edit of the group
    ;; removed went to that text's edge and stays there: no change set can put it back.
    (define (end-group-now!)
      (when pending
        (set! last-refusal #f)
        (define start group-start)
        (define end pending)
        (define applied (reverse group-changes))     ; oldest first
        (define cs (changes-compose* (editor-state-length start) (map car applied)))
        (set! pending #f) (set! group-start #f) (set! group-changes '()) (set! group-depth 0)
        (define sel (editor-state-selection end))
        ;; marks set inside the group (Find's matches) are for its end's text: the transaction sets them again
        (define marks (for*/list ([k (in-list (reverse group-mark-kinds))]
                                  [r (in-value (kind-ranges k end))] #:when r)
                        ((mark-kind-set-effect k) r)))
        (set! group-mark-kinds '())
        (define ext (and group-ext-marks? (ext-marks-carry end)))   ; extensions' sets made inside it
        (set! group-ext-marks? #f)
        ;; fields set inside it, at their end values (one unregistered since is left out)
        (define fields
          (for*/list ([f (in-list (reverse group-fields))]
                      [v (in-value (with-handlers ([exn:fail? (lambda (e) e)]) (state-ext-field-value end f)))]
                      #:unless (exn? v))
            (set-field-effect f v)))
        (set! group-fields '())
        (unless (and (changes-empty? cs) (equal? sel (editor-state-selection start)) (null? marks) (not ext) (null? fields))
          (define f (flush start applied cs #f))
          (define outer flushing)                    ; a group ended by what another group's commit ran
          (set! flushing f) (set! guard-why #f)
          (define refusals (ext-refusals))
          (define new
            (dynamic-wind void
                          (lambda ()
                            (doc-dispatch! sd (make-transaction start #:changes cs #:selection sel
                                                                #:effects (append marks
                                                                                  (if ext (list ext) '())
                                                                                  fields)
                                                                #:annotations (list (cons user-event-annotation 'input)))))
                          (lambda () (set! flushing outer))))
          ;; refused: nothing changed, so the watchers are told each edit's inverse
          (unless (flush-committed? f) (untell-group! f))
          ;; refused: say so, unless the refuser already said why (the guard, an extension's filter)
          (unless new
            (define why (or guard-why (and (> (ext-refusals) refusals) (ext-last-refusal))))
            (unless why (message "~a" "The edit was refused, so nothing was changed."))
            (set! last-refusal (or why "")))
          (set! guard-why #f)
          (when view (send view refresh)))
        (run-after-group!)))

    ;; ---- document<%> ----
    (define/public (get-start-position) (sel-range-from (main)))
    (define/public (get-end-position) (sel-range-to (main)))
    (define/public (set-position s [e 'same] . _)
      (select! s (if (number? e) e s))
      (when view (send view show-caret!) (send view refresh)))
    (define/public (insert str [start 'same] [end 'same] . _)
      (define m (main))
      (define s (if (number? start) start (sel-range-from m)))
      (define e (if (number? end) end (if (number? start) start (sel-range-to m))))
      (replace! s e str)
      (void))
    (define/public (delete [start 'start] [end 'back] . _)
      (define m (main))
      (define-values (s e)
        (cond [(number? start) (values start (if (number? end) end (add1 start)))]
              [(not (sel-range-empty? m)) (values (sel-range-from m) (sel-range-to m))]
              [else (values (max 0 (sub1 (sel-range-from m))) (sel-range-from m))]))
      (replace! s e "" #:event 'delete)
      (void))
    ;; Stop (A3, #615): a mark before a command runs, and the way back to it when the command is stopped.
    ;; roll-back-to! drops an edit group left open (its edits were never committed: the watchers are told
    ;; their inverses), then undoes what the command committed, step by step, back to the mark. What it
    ;; undid stays redoable. #f when the history no longer holds the mark (it stops at the oldest step).
    (define/public (edit-mark) (history-current (state-history (shared-doc-state sd))))
    (define/public (roll-back-to! mark)
      (when pending
        (define applied (reverse group-changes))
        (define f (flush group-start applied
                         (changes-compose* (editor-state-length group-start) (map car applied)) #f))
        (set! pending #f) (set! group-start #f) (set! group-changes '()) (set! group-depth 0)
        (set! group-mark-kinds '()) (set! group-ext-marks? #f) (set! group-fields '())
        (untell-group! f)
        (when view (send view refresh)))
      (let loop ()
        (define now (history-current (state-history (shared-doc-state sd))))
        (cond [(eqv? now mark) #t]
              [(not (can-undo?)) #f]
              [else (undo)
                    (if (eqv? now (history-current (state-history (shared-doc-state sd)))) #f (loop))])))
    (define/public (can-undo?) (history-can-undo? (state-history (st))))
    (define/public (can-redo?) (history-can-redo? (state-history (st))))
    (define/public (undo)
      (end-group-now!)
      (define tr (and (edit-allowed?) (undo-transaction (st))))
      (when tr (doc-dispatch! sd tr) (after-command-move!)))
    (define/public (redo)
      (end-group-now!)
      (define tr (and (edit-allowed?) (redo-transaction (st))))
      (when tr (doc-dispatch! sd tr) (after-command-move!)))
    (define (after-command-move!) (when view (send view show-caret!) (send view refresh)))

    (define/public (copy [extend? #f] [time 0] . _)
      (define m (main))
      (unless (sel-range-empty? m)
        (define t (document-text (sel-range-from m) (sel-range-to m)))
        ;; what shows goes to the clipboard where the kind's filter says so (Formatted Markdown: md-engine-edit.rkt
        ;; keeps the Markdown)
        ((view-clipboard-writer) (or (kind-copy-filter kind (st) (sel-range-from m) (sel-range-to m)) t) time)
        (kind-copied! kind)
        (run-hook 'text-copied this t)))
    (define/public (cut [extend? #f] [time 0] . _)
      (define m (main))
      (unless (sel-range-empty? m)
        (copy extend? time)
        ;; as the view deletes a selection: only what shows (Markdown's hidden markup stays whole)
        (define plan (planned 'range (sel-range-from m) (sel-range-to m) ""))
        (cond
          [(eq? plan 'refused) (void)]
          [plan (apply-tr! (make-transaction (st) #:changes (car plan) #:selection (selection-cursor (cdr plan))
                                             #:annotations (list (cons user-event-annotation 'cut))))]
          [else (replace! (sel-range-from m) (sel-range-to m) "" #:event 'cut)])))
    ;; The kind's planners' plan for one range (edit-planners.rkt): (cons edits caret), #f, or 'refused.
    (define (planned op from to str)
      (define p (plan-edit kind (st) op (list (cons from to)) str))
      (if (pair? p) (cons (car p) (cadr p)) p))
    (define/public (paste . _)
      (define t0 ((view-clipboard-reader)))
      (define t (and (string? t0) (kind-paste-filter kind (st) t0)))
      (when (and (string? t) (not (string=? t "")))
        (define m (main))
        (define str (regexp-replace* #rx"\r\n?" t "\n"))
        ;; as typing does: over a selection in Formatted, only what shows is replaced
        (define plan (planned 'insert (sel-range-from m) (sel-range-to m) str))
        (cond
          [(eq? plan 'refused) (void)]
          [plan (apply-tr! (make-transaction (st) #:changes (car plan) #:selection (selection-cursor (cdr plan))
                                             #:annotations (list (cons user-event-annotation 'paste))))]
          [else (replace! (sel-range-from m) (sel-range-to m) str #:event 'paste)])
        (after-command-move!)))
    (define/public (select-all) (select! 0 (text-length)) (when view (send view refresh)))

    ;; As text%'s: the position of the next match of str from start toward end, or #f.
    (define/public (find-string str [direction 'forward] [start 'start] [end 'eof] [get-start? #t] [case? #t])
      (define text (document-text))
      (define len (string-length text))
      (define m (main))
      (define from (if (eq? start 'start) (if (eq? direction 'forward) (sel-range-to m) (sel-range-from m)) start))
      (define to (if (eq? end 'eof) (if (eq? direction 'forward) len 0) end))
      (define hay (if case? text (string-downcase text)))
      (define needle (if case? str (string-downcase str)))
      (define n (string-length needle))
      (define hit
        (if (eq? direction 'forward)
            (for/first ([i (in-range from (add1 (- to n)))] #:when (string=? (substring hay i (+ i n)) needle)) i)
            (for/first ([i (in-range (- from n) (sub1 to) -1)] #:when (and (>= i 0) (string=? (substring hay i (+ i n)) needle))) i)))
      (and hit (if get-start? hit (+ hit n))))

    (define/public (document-text [start 0] [end 'eof] #:keep-positions? [keep? #f])
      (define len (text-length))
      (define e (if (eq? end 'eof) len (min end len)))
      (text-ref-string (txt) (max 0 (min start e)) e))

    ;; What shows of [start, end) when it is not the text (Formatted Markdown hides its markup):
    ;; (cons string index), index the source position of each shown character and one more, end;
    ;; or #f. The find bar searches it (ui/find-bar.rkt).
    (define/public (visible-text [start 0] [end 'eof])
      (define len (text-length))
      (define e (if (eq? end 'eof) len (min end len)))
      (define kv (kind-views-ref kind))
      (and kv ((kind-views-visible-text kv) (st) (max 0 (min start e)) e)))
    ;; Replace [start, end) by str as typing over that selection would: in Formatted only what shows
    ;; goes, and the spans keep their markup. Returns the new end, after str.
    (define/public (replace-visible! start end str)
      (define plan (planned 'insert start end str))
      (cond
        [(eq? plan 'refused) end]
        [plan (apply-tr! (make-transaction (st) #:changes (car plan) #:selection (selection-cursor (cdr plan))
                                           #:annotations (list (cons user-event-annotation 'input))))
              (cdr plan)]
        [else (replace! start end str) (+ start (string-length str))]))

    ;; What Save writes: the text, encoded as the file was read (the tab's locals, fileio.rkt).
    (define/public (file-bytes)
      (encode-text (document-text) (send tab local-ref 'encoding 'utf-8) (send tab local-ref 'eol "\n")))

    (define/public (is-modified?)
      (or forced-modified? (not (eqv? (history-current (state-history (st))) saved-node))))
    (define/public (set-modified m) (if m (set! forced-modified? #t) (note-saved!)) (note-modified!))
    ;; After a save: what is on disk is this state.
    (define/public (note-saved!)
      (set! saved-node (history-current (state-history (st))))
      (set! forced-modified? #f))
    ;; The document owns the flag; the tab asks it and runs 'buffer-modified-changed when told, which is
    ;; only when the flag changed: an edit to a document already modified, or the Activity log's next line
    ;; (always unmodified), is no change (the hook rebuilt the menu bar on every log line, and a menu
    ;; predicate that failed logged its failure in a loop).
    (define reported-modified? #f)
    (define appending? #f)   ; append-text! is dispatching the Activity log's next line
    (define (note-modified!)
      (define m (is-modified?))
      (unless (eq? m reported-modified?)
        (set! reported-modified? m)
        (send tab modified-changed!)))
    (define/public (edit-version) version)
    (define/public (read-only-reason) (send tab read-only-reason))
    (define/public (typing-refusal) (read-only-reason))
    (define/public (take-focus!) (when view (send view focus)))

    ;; Edits between these are one transaction and one undo step (above); they nest.
    (define/public (begin-edit-sequence . _)
      (when (zero? group-depth)
        (set! group-start (shared-doc-state sd))
        (set! pending group-start)
        (set! group-changes '()))
      (set! group-depth (add1 group-depth)))
    (define/public (end-edit-sequence . _)
      (when (positive? group-depth)
        (set! group-depth (sub1 group-depth))
        (when (zero? group-depth) (end-group-now!))))
    (define/public (in-edit-group?) (positive? group-depth))
    ;; As text%'s, for the Edit commands' #:when (commands.rkt can-edit?).
    (define/public (can-do-edit-operation? op [recursive? #t])
      (define selected? (let ([m (main)]) (< (sel-range-from m) (sel-range-to m))))
      (cond
        [(eq? op 'select-all) #t]
        [(eq? op 'copy) selected?]                 ; as text%: Copy and Cut need a selection (G2)
        [(edit-refusal) #f]
        [(eq? op 'cut) selected?]
        [(eq? op 'undo) (can-undo?)]
        [(eq? op 'redo) (can-redo?)]
        [else #t]))

    ;; ---- document-view<%> ----
    ;; The appearance or the text size changed (zoom runs 'theme-changed): the view takes the font
    ;; at the size now, and draws its next frame whole.
    (define (retheme!) (for ([v (in-list views)]) (send v set-font! (view-font)) (send v appearance-changed!)))
    ;; A view of this document in parent. The first is the active view; another (a split's second
    ;; pane) starts inactive, with the active view's selection and Formatted or Source as its own.
    (define/public (make-view parent)
      (define v (new (text-view-class) [parent parent] [doc sd] [font (view-font)]
                     [prose? (and wrap? (not (code?)))] [wrap? (and wrap? (code?))] [on-key route-key]
                     [line-spacing (if (code?) code-line-spacing prose-line-spacing)]
                     ;; Markdown (Phase 4, F0): styles, checkboxes and image previews are drawn;
                     ;; an image's path is relative to the note's folder
                     [decorated? (not (eq? kind 'plain-text))]
                     [resource-dir (let ([p (send tab get-path)]) (and p (path-only p)))]
                     [on-activate (lambda (v) (set-active-view! v))]))
      (when (null? views) (add-hook! 'theme-changed retheme!))
      (set! views (append views (list v)))
      (cond
        [view (deactivate-view! v (shared-doc-state sd))]
        [else (set! view v)])
      ;; A caret put back before there was a view (session restore, a backup restored), or a second
      ;; pane's, is shown once the view has its size: a new view starts at the top.
      (unless (and (eq? v view) (zero? (sel-range-head (main))))
        (call-soon (lambda () (when (memq v views) (send v show-caret!) (send v refresh)))))
      v)
    ;; Every view goes (the tab closed).
    (define/public (release-view!)
      (unless (null? views)
        (remove-hook! 'theme-changed retheme!)
        (for ([v (in-list views)]) (send v detach!))
        (set! views '())
        (hash-clear! view-modes)
        (set! view #f)))
    ;; Why this document keeps one view though the engine could show several, or #f: a subclass whose
    ;; view handlers are made for one view says so (Docling's page), and the window neither gives it a
    ;; second window's view nor splits it, showing this reason instead (frame.rkt; hardening 4).
    (define/public (one-view-reason) #f)
    ;; One view goes (a split's pane closed). When it was the active one, another becomes active
    ;; first, with its own selection. Refused (#f) while an edit group is open: the switch waits for
    ;; none (set-active-view!), and the active view must not be the one released.
    (define/public (release-one-view! v)
      (and (memq v views) (not pending)
       (let ()
        (when (eq? v view)
          (define others (remq v views))
          (if (pair? others) (set-active-view! (car others)) (set! view #f)))
        (send v detach!)
        (set! views (remq v views))
        (hash-remove! view-modes v)
        (when (null? views) (remove-hook! 'theme-changed retheme!) (set! view #f))
        #t)))
    ;; v becomes the active view (focus moved into it): the view it leaves keeps the state's
    ;; selection and view as its own, and v's own go into the state, in one transaction that
    ;; changes no text (so no undo step, nothing modified, no 'text-changed). Refused inside an edit
    ;; group, whose state is pending: v stays inactive, and drops the input that asked (view.rkt).
    (define/public (set-active-view! v)
      (when (and (memq v views) (not (eq? v view)) (not pending))
        (define s (shared-doc-state sd))
        (when view (deactivate-view! view s))
        (define mode (hash-ref view-modes v #f))
        (hash-remove! view-modes v)
        (define sel (send v activate!))
        (set! view v)
        (define switch? (and mode (not (eq? mode (view-mode-of s)))))
        (doc-dispatch! sd (make-transaction s #:selection sel
                                            #:effects (if switch? (list (effect note-view-effect mode)) '())))
        ;; the tab's own record of the view follows (the kind's: Markdown's in md-engine-view.rkt), then the core's hook
        (when switch?
          (define kv (kind-views-ref kind))
          (when kv ((kind-views-switched kv) tab mode))
          (run-hook 'note-view-changed tab))))      ; frame.rkt: the status bar, the toolbar; headings.rkt
    ;; the state's view, 'formatted or 'source; #f for a state of a kind with one view (note-view.rkt)
    (define (view-mode-of s) (state-note-view s))
    (define (deactivate-view! v s)
      (define mode (view-mode-of s))
      (hash-set! view-modes v mode)
      (send v deactivate! (editor-state-selection s) (pane-deriver mode)))
    ;; What an inactive pane in view `mode` draws: its kind's deriver (Markdown's: md-engine-view.rkt), or #f
    ;; (the active one's state as it is) for no view or a kind that registered none.
    (define (pane-deriver mode)
      (define kv (and mode (kind-views-ref kind)))
      (and kv ((kind-views-deriver kv) mode)))
    ;; Draws the text on dc a page at a time (view.rkt's paint-state-pages!), each page w by h with
    ;; margin m on every side, in the print font and dark ink, as this document's view would show it:
    ;; Markdown's styles, checkboxes and pictures too. The number of pages. For Print and Export as PDF.
    (define/public (paint-pages! dc w h #:margin [m 72])
      (call-with-light-ink
       (lambda ()
         (paint-state-pages! (st) dc #:font (engine-print-font #:code? (code?)) #:width w #:height h #:margin m
                             #:decorated? (not (eq? kind 'plain-text))
                             #:resource-dir (let ([p (send tab get-path)]) (and p (path-only p)))))))
    ;; File > Print: the pages are drawn (recorded) first, then the system's print panel shows them.
    ;; The printer's page is its printable area, so a half-inch margin inside it.
    (define/public (print-document!)
      ;; at 100%: racket/gui's default page setup scales printing by 0.8 (12 pt would print at 9.6)
      (define ps (new ps-setup%))
      (send ps copy-from (current-ps-setup))
      (send ps set-scaling 1.0 1.0)            ; floats: the Cocoa printer passes them on as doubles
      (define dc (parameterize ([current-ps-setup ps]) ((engine-printer-dc))))
      (define-values (w h) (send dc get-size))
      (send dc start-doc (send tab get-name))
      (paint-pages! dc w h #:margin 36)
      (send dc end-doc))
    ;; Its headings (document-view<%>; #560): the outline of the structure its state carries (S2), '()
    ;; for a state without that field.
    (define/public (document-outline)
      (define s (st))
      (if (state-has-structure? s) (structure-outline (state-structure s)) '()))

    ;; A key the view does not take (Command, Control or Option with a key that is not a motion):
    ;; Rackmac's command for it in the tab's keymaps, run after this callback returns, as the
    ;; grid and the .docx view do. #t when it was bound.
    (define (route-key e)
      (define k (event->key e))
      (define-values (kind name) (if k (lookup-key (send tab get-keymaps) (list k)) (values #f #f)))
      (cond
        [(eq? kind 'command)
         ;; the tab that got the key runs it (buffer.rkt's run-key-command: #398, and a region's key kept
         ;; as the key by Record Actions and Repeat)
         (call-soon
          (lambda ()
            (if (object-method-arity-includes? tab 'run-key-command 2)
                (send tab run-key-command name k)
                (let ([c (find-command name)]) (when (and c (command-enabled? c)) (run-command/safe name))))))
         #t]
        [else #f]))))
