#lang racket/base
;; A buffer is a `text%` (storage, rendering, undo, selection) plus Emacs-style state:
;; name, file, major/minor modes and buffer-local variables. Keys are routed through
;; the keymap layers before text% sees them.
(require racket/class racket/gui/base racket/string racket/list racket/file
         "keymap.rkt" "mode.rkt" "hook.rkt" "input.rkt" "theme.rkt" "fileio.rkt" "platform.rkt"
         "doc-text.rkt" "paste-dispatch.rkt" "document.rkt")
(provide buffer% large-file-threshold set-plain-text-claimer! set-engine-claimer! claimed-engine-mode)

;; Which Language opens a file that would open as plain text (no Language claims it, so text-mode),
;; or #f to keep text-mode: (path -> mode name or #f). The new engine's Language sets it while its
;; preference is on (lang-plain-text.rkt; docs/TEXT-ENGINE-DESIGN.md §8, Phase 3). The Language it
;; names has a codec, which gets the file's bytes; the tab's own text% is left empty.
(define plain-text-claimer (lambda (path) #f))
(define (set-plain-text-claimer! proc) (set! plain-text-claimer proc))
;; The same for a file another Language claims without a codec of its own: (path mode -> mode name
;; or #f). Markdown in the engine sets it while its preference is on (lang-markdown-engine.rkt;
;; TEXT-ENGINE-DESIGN §8, Phase 4, F0); the code Languages too (lang-code-engine.rkt, E1). Each engine
;; Language adds its own; the first that answers wins.
(define engine-claimers '())
(define (set-engine-claimer! proc) (unless (memq proc engine-claimers) (set! engine-claimers (append engine-claimers (list proc)))))
(define (engine-claimer path mode) (for/or ([c (in-list engine-claimers)]) (c path mode)))
;; The engine Language that takes a file of Language mode0 at path, or #f: what load-path! asks, and
;; what editor.rkt's open-file! asks for a file that does not exist yet.
(define (claimed-engine-mode path mode0)
  (if (eq? mode0 'text-mode) (plain-text-claimer path) (engine-claimer path mode0)))

;; Documents longer than this many characters open without syntax coloring (it re-lexes the
;; whole document after edits, which gets slow). A parameter so tests can lower it.
(define large-file-threshold (make-parameter 500000))

;; The first line of a document's text (capped: a huge one-line file must not cost anything), used to
;; pick a Language from a `#lang` line.
(define (first-line-of text)
  (car (regexp-match #rx"^[^\r\n]*" (if (> (string-length text) 200) (substring text 0 200) text))))

;; A word/space/punctuation classifier for word-boundary detection (double-click, RM-058).
(define (word-char? ch) (or (char-alphabetic? ch) (char-numeric? ch) (eqv? ch #\_)))
(define (char-class ch) (cond [(word-char? ch) 'word] [(char-whitespace? ch) 'space] [else 'punct]))

;; A double/triple click's second and third click must land within this many milliseconds
;; of the previous one (racket/gui has no get-double-click-time; this is the OS ballpark).
(define double-click-interval 500)

;; Shown over a link while ⌘ (Ctrl) is held: the click will follow it.
(define hand-cursor (make-object cursor% 'hand))

;; buffer% is the first `document<%>` (document.rkt): a document whose text% owns it.
(define buffer%
  (class* text% (document<%>)
    (init [name "untitled"] [path #f])
    (field [buf-name name] [buf-path path] [major 'text-mode] [minors '()]
           [locals (make-hasheq)] [shown? #t] [highlight-timer #f]
           [click-pos -1] [click-time 0] [click-count 0]
           [decorating? #f] [last-caret 0] [replaying? #f] [deferred '()]
           [version 0] [read-only-why #f])
    (super-new)
    (send this set-style-list editor-style-list)
    (send this set-max-undo-history 'forever)

    ;; ---- identity --------------------------------------------------------
    (define/public (get-name) buf-name)
    (define/public (set-name! n) (set! buf-name n) (run-hook 'buffers-changed))
    (define/public (get-path) buf-path)
    (define/public (set-path! p) (set! buf-path p) (run-hook 'buffers-changed))
    (define/public (is-shown?) shown?)
    (define/public (set-shown! v) (set! shown? v) (run-hook 'buffers-changed))

    ;; ---- modes and buffer-local variables --------------------------------
    (define/public (get-mode) major)
    (define/public (get-minor-modes) minors)
    (define/public (set-mode! name)
      (define old (find-mode major))
      (when (and old (mode-on-disable old)) ((mode-on-disable old) this))
      (set! major name)
      (define new (find-mode name))
      (when (and new (mode-on-enable new)) ((mode-on-enable new) this))
      (send this auto-wrap (and (local-ref 'wrap-lines #f) #t))
      (send this set-line-spacing (local-ref 'line-spacing 1))
      (restyle-document!)
      (rehighlight!)
      (run-hook 'mode-changed this))
    ;; The Language decides the document's base style: "Prose" (serif) for text-mode and its
    ;; children, "Standard" (monospace) for code. Highlighters reset to it (highlight.rkt).
    ;; (While text% is still being constructed its own style list has no "Prose" yet.)
    (define/override (default-style-name)
      (define name (local-ref 'document-style "Standard"))
      (if (send (send this get-style-list) find-named-style name) name "Standard"))
    ;; Put the whole document back on its base style, outside undo and the modified flag.
    (define/public (restyle-document!)
      (define was-modified? (send this is-modified?))
      (send this begin-edit-sequence #f #f)
      (send this change-style (send (send this get-style-list) find-named-style (default-style-name)) 0 'end)
      (send this end-edit-sequence)
      (send this set-modified was-modified?))
    (define/public (enable-minor-mode! name)
      (unless (memq name minors)
        (set! minors (cons name minors))
        (let ([m (find-mode name)]) (when (and m (mode-on-enable m)) ((mode-on-enable m) this)))
        (run-hook 'mode-changed this)))
    (define/public (disable-minor-mode! name)
      (when (memq name minors)
        (set! minors (remq name minors))
        (let ([m (find-mode name)]) (when (and m (mode-on-disable m)) ((mode-on-disable m) this)))
        (run-hook 'mode-changed this)))
    ;; Keymap layers, highest priority first: minor modes, then the major mode chain.
    (define/public (get-keymaps)
      (append (append-map mode-keymaps minors) (mode-keymaps major) (list global-keymap)))
    (define/public (local-ref var [default #f])
      (hash-ref locals var (lambda () (mode-local major var default))))
    (define/public (local-set! var val) (hash-set! locals var val))
    ;; Drop the document's own value, so the Language's (if any) shows through again.
    (define/public (local-remove! var) (hash-remove! locals var))

    ;; ---- the document's text (#292) ----------------------------------------
    ;; What the file holds: decoration snips give their source markup and foreign snips (an
    ;; image-snip%'s ".") nothing (doc-text.rkt). With #:keep-positions? #t, for readers that
    ;; work in editor positions, each position of a foreign snip is U+FFFC instead.
    (define/public (document-text [start 0] [end 'eof] #:keep-positions? [keep? #f])
      (text-source this start end #:keep-positions? keep?))

    ;; ---- the file, backups, read-only, version (DESIGN.md §1, Shared foundations) --
    ;; What Save and Save As write (item 2). A Language whose file is not its text (a Docling
    ;; document is JSON shown as a page) supplies a codec (mode.rkt) whose save half makes the
    ;; bytes; otherwise the visible text is encoded the way the file was read.
    (define/public (file-bytes)
      (define c (mode-codec major))
      (if c
          ((codec-save c) this)
          (encode-text (document-text) (local-ref 'encoding 'utf-8) (local-ref 'eol "\n"))))
    ;; What a backup holds and how it comes back: with a codec, the bytes its save half makes,
    ;; restored through its load half; otherwise the text itself, as always. (Not the encoded
    ;; file: a Latin-1 file holding a character Latin-1 lacks cannot be saved until it is fixed,
    ;; and its backup must not fail for the same reason.)
    (define/public (backup-contents)
      (if (mode-codec major) (file-bytes) (document-text)))
    (define/public (restore-backup! contents)
      (define c (mode-codec major))
      (cond
        [(and c (bytes? contents)) ((codec-load c) this contents)]
        [else (send this begin-edit-sequence)
              (send this erase)
              (send this insert (if (bytes? contents) (bytes->string/utf-8 contents #\?) contents))
              (send this end-edit-sequence)]))

    ;; Read-only, with a reason (item 7): a binary file, a newer Docling schema, a .docx open in
    ;; Word, Review mode. One piece of state, so what shows it and what honors it agree.
    (define/public (read-only-reason) read-only-why)
    (define/public (set-read-only! reason)
      (set! read-only-why reason)
      (send this lock (and reason #t))
      (run-hook 'read-only-changed this))
    ;; Runs `thunk` with the document writable (a Language restyling or re-rendering a read-only
    ;; document), then puts the lock back as it was.
    (define/public (call-with-write-access thunk)
      (define was (send this is-locked?))
      (send this lock #f)
      (dynamic-wind void thunk (lambda () (send this lock was))))

    ;; Bumped by every change to the document's text, never by a decoration swap or by styling
    ;; (item 4): an anchor made at one version is stale at another (document.rkt).
    (define/public (edit-version) version)

    ;; What this document can do, for document.rkt's `document-supports?`: it is text, edited by
    ;; position; it draws at the app's text size (zoom) and prints itself (File > Print).
    (define/public (document-capabilities) '(text zoom print))
    ;; File > Print: text%'s own print, with the system's print panel.
    (define/public (print-document!) (send this print #t #t 'standard #f))

    ;; Focus, for `document<%>`: the canvas showing this document, if any.
    (define/public (take-focus!)
      (define c (send this get-canvas))
      (when c (send c focus)))

    ;; ---- decoration snips (#293, docs/UI-DESIGN.md §5.3) -------------------
    ;; A view swaps source characters for a source snip of the same count (a checkbox for
    ;; `[ ]`) and back. `call-as-decoration` runs such a swap outside undo and the modified
    ;; flag, and without the edit notifications (restyle, spell check, 'text-changed): the
    ;; document's text is the same before and after. During Undo or Redo it waits until the
    ;; replay is done: text% records every change made during one, even a noundomode one, onto
    ;; the *other* stack regardless (`undomode?`/`redomode?` outrank noundomode in `add-undo-rec`).
    (define/public (call-as-decoration thunk)
      (if replaying?
          (set! deferred (append deferred (list thunk)))
          (decorate! thunk)))
    ;; Undo and Redo each wrap the primitive's own replay in one more (undoable) edit sequence of
    ;; our own. The primitive's `undomode?`/`redomode?` flag is still set when ITS OWN edit
    ;; sequence ends, so a restyle released right there (our `restyle-flush` local, called from
    ;; `after-edit-sequence`) would leak a record from `with-styling` straight past its noundomode
    ;; guard (verified against gui-lib's wxme/{text,editor}.rkt: `add-undo-rec` checks `undomode?`
    ;; before `s-noundomode`). Ours is the outer sequence, so its end -- and the restyle and any
    ;; deferred decoration it releases -- lands only once the primitive has cleared its own flag.
    (define/override (undo) (replay! (lambda () (super undo))))
    (define/override (redo) (replay! (lambda () (super redo))))
    (define (replay! thunk)
      (set! replaying? #t)
      (send this begin-edit-sequence)
      (dynamic-wind void thunk
                    (lambda () (send this end-edit-sequence) (set! replaying? #f)))
      (let ([ds deferred]) (set! deferred '()) (for-each (lambda (d) (decorate! d)) ds)))
    (define (decorate! thunk)
      (define was-modified? (send this is-modified?))
      (define s (send this get-start-position))
      (define e (send this get-end-position))
      (define outer decorating?)
      (set! decorating? #t)
      (send this begin-edit-sequence #f #f)
      (dynamic-wind void thunk
                    (lambda ()
                      (send this end-edit-sequence)
                      (set! decorating? outer)
                      (send this set-position s e #f #f)
                      (unless (eq? was-modified? (send this is-modified?)) (send this set-modified was-modified?)))))
    ;; The source snip covering `pos` from inside (start < pos < end), as (values snip start), or #f.
    (define/public (source-snip-around pos)
      (define b (box 0))
      (define snip (and (< 0 pos (send this last-position)) (send this find-snip pos 'before-or-none b)))
      (if (and snip (source-snip? snip) (< (unbox b) pos (+ (unbox b) (send snip get-count))))
          (values snip (unbox b))
          (values #f #f)))
    ;; The atomic caret: text% already steps over a source snip with the arrow keys, Backspace
    ;; and clicks (its grapheme count is 1), so only positions set any other way (word motion,
    ;; find, a command) can land inside one; they are moved to its edge here, a selection
    ;; widened to cover it. So no edit can split a snip and delete part of its source.
    ;; A head snip (doc-text.rkt) starts its paragraph: the caret is never put before it, but after
    ;; it, or at the end of the paragraph before when it just moved left from the place after it
    ;; (a click or Up/Down that lands there goes after the head, like Home).
    (define (head-start? pos)
      (and (< pos (send this last-position))
           (let ([sn (send this find-snip pos 'after-or-none)])
             (and sn (is-a? sn head-snip<%>) (= (send this get-snip-position sn) pos)))))
    (define (snap-to-heads!)
      (define s (send this get-start-position))
      (define e (send this get-end-position))
      (when (head-start? s)
        (define p (if (and (= s e) (= last-caret (add1 s)) (> s 0)) (sub1 s) (add1 s)))
        (send this set-position p (max e p) #f #f)))
    (define (snap-to-snips!)
      (snap-to-heads!)
      (define s (send this get-start-position))
      (define e (send this get-end-position))
      (define-values (ss sp) (source-snip-around s))
      (define-values (es ep) (source-snip-around e))
      (define (snip-end snip p) (+ p (send snip get-count)))
      (cond
        [(and (= s e) ss)           ; a caret: to the edge on the side it was not coming from
         (define p (if (<= last-caret sp) (snip-end ss sp) sp))
         (send this set-position p p #f #f)]
        [(or ss es)
         (send this set-position (if ss sp s) (if es (snip-end es ep) e) #f #f)]
        [else (set! last-caret s)]))
    ;; A Language whose document has parts that typing must not touch (a Docling page: item heads,
    ;; the spaces between runs, tables) names a procedure in the local `edit-guard`, (document
    ;; kind start length) -> boolean, kind 'insert or 'delete. Its own rendering, undo and redo, and
    ;; decoration swaps are not asked: they are the Language and text% keeping the document whole.
    (define (edit-allowed? kind s l)
      (define g (and (not decorating?) (not replaying?) (local-ref 'edit-guard #f)))
      (or (not g) (g this kind s l)))
    (define/augment (can-insert? s l) (and (edit-allowed? 'insert s l) (inner #t can-insert? s l)))
    (define/augment (can-delete? s l) (and (edit-allowed? 'delete s l) (inner #t can-delete? s l)))
    ;; Forward Delete at a source snip's edge removes the whole snip (text% deletes one position).
    (define/override (on-default-char ev)
      (define s (send this get-start-position))
      (define snip (and (eqv? (send ev get-key-code) #\rubout) (= s (send this get-end-position))
                        (send this find-snip s 'after-or-none)))
      (if (and snip (source-snip? snip) (= s (send this get-snip-position snip)))
          (send this delete s (+ s (send snip get-count)))
          (super on-default-char ev)))
    ;; A plain click on a clickable source snip (a checkbox) runs it; the caret stays put.
    (define/public (snip-click-at! x y)
      (define pos (send this find-position x y))
      (for/or ([snip (list (send this find-snip pos 'after-or-none) (send this find-snip pos 'before-or-none))])
        (and snip (is-a? snip clickable-snip<%>)
             (let ([l (box 0.0)] [t (box 0.0)] [r (box 0.0)] [bt (box 0.0)])
               (send this get-snip-location snip l t #f)
               (send this get-snip-location snip r bt #t)
               (and (<= (unbox l) x (unbox r)) (<= (unbox t) y (unbox bt))))
             (begin (send snip click this) #t))))

    ;; ---- files -----------------------------------------------------------
    ;; The file's first bytes go to the Languages' `#:sniff` (and its name to `#:files`) before
    ;; anything decodes it (Shared foundations item 2). A Language with a codec gets the bytes
    ;; themselves: the document is set to it while empty and the codec's load half fills it, so
    ;; a zip is never locked as binary and a Docling file is never inserted as megabytes of JSON.
    ;; Every other file is decoded and inserted, and its Language chosen as always (a `#lang`
    ;; first line first); a binary one opens read-only.
    (define/public (load-path! p)
      (define bs (file->bytes p))
      (define head (subbytes bs 0 (min sniff-size (bytes-length bs))))
      ;; a `#lang` line still comes first, read from the raw head (a UTF-8 BOM skipped)
      (define head-line (first-line-of (bytes->string/utf-8 (if (and (>= (bytes-length head) 3)
                                                                      (equal? (subbytes head 0 3) #"\357\273\277"))
                                                                 (subbytes head 3)
                                                                 head)
                                                             #\?)))
      (define claimed (mode-for-path p head-line head))
      (define c (and claimed (mode-codec claimed)))
      (define-values (text enc eol note) (if c (values #f 'utf-8 "\n" #f) (decode-file bs)))
      (define mode0 (or (if c claimed (mode-for-path p (first-line-of text) head)) 'text-mode))
      ;; plain text, not binary, that another engine's Language may take (its codec reads the bytes)
      (define taken (and (not c) (not (eq? enc 'binary))
                         (let ([m (claimed-engine-mode p mode0)])
                           (and m (mode-codec m) m))))
      (define mode (or taken mode0))
      (define c* (or c (and taken (mode-codec taken))))
      (local-set! 'encoding enc)
      (local-set! 'eol eol)
      (local-set! 'file-note note)
      (set! read-only-why #f)
      (send this lock #f)
      (send this set-max-undo-history 0)
      (send this begin-edit-sequence #f)
      (send this erase)
      (when (and text (not taken)) (send this insert text))
      (send this end-edit-sequence)
      (send this set-max-undo-history 'forever)
      (send this set-position 0)
      (set! buf-path p)
      (define-values (base fname dir?) (split-path p))
      (set! buf-name (path->string fname))
      ;; a document of the new engine read the old file: it goes (its codec, if the file is still
      ;; for it, attaches a new one), so a Language change below never mistakes it for this file
      (let ([d (local-ref 'document #f)]) (when (is-a? d text-model<%>) (local-remove! 'document)))
      (set-mode! mode)
      (when c* ((codec-load c*) this bs))
      (when (eq? enc 'binary) (set-read-only! note))    ; never write a binary file back
      (send this set-modified #f))
    ;; Encodes first, so an unsavable character aborts the save before anything is written;
    ;; then writes through a temp file and a rename, so a failed save leaves the original.
    (define/public (save-to! p)
      (define bs (file-bytes))
      (safe-write-bytes! p bs)
      (set! buf-path p)
      (define-values (base fname dir?) (split-path p))
      (set! buf-name (path->string fname))
      (send this set-modified #f)
      (run-hook 'buffers-changed)
      (run-hook 'after-save this))

    ;; ---- clipboard ---------------------------------------------------------
    ;; Copy puts the document's characters on the clipboard as plain text, never text%'s own
    ;; styled snips (#334, docs/UI-DESIGN.md §2.2.1): a note's Formatted view is only styling, so
    ;; a colleague gets readable Markdown, and pasting into another document (a code file, the
    ;; other view) carries no heading sizes or fonts; the destination styles it. Decoration
    ;; snips (checkboxes) contribute their source (`document-text`). text%'s cut calls this copy.
    (define/override (copy [extend? #f] [time 0] [start 'start] [end 'end])
      (define s (if (symbol? start) (send this get-start-position) start))
      (define e (min (if (symbol? end) (send this get-end-position) end) (send this last-position)))
      (when (< s e)
        (define text (document-text s e))
        (define before (and extend? (send the-clipboard get-clipboard-string time)))
        (send the-clipboard set-clipboard-string (if before (string-append before text) text) time)
        (run-hook 'text-copied this text)))         ; #118: rackmac/clipboard-history.rkt records it

    ;; Paste asks the paste converters first (rackmac/paste-dispatch.rkt: a copied spreadsheet
    ;; range becomes a Markdown table, #416); with no answer it is text%'s plain-text paste.
    ;; text%'s paste has already removed the selection and opened an edit sequence around this,
    ;; so a converted paste is one undo step like any other.
    (define/override (do-paste start time)
      (define converted (convert-paste this start))
      (cond
        [converted
         (send this insert converted start)
         (send this set-position (+ start (string-length converted)))]
        [else (super do-paste start time)]))

    ;; ---- input -----------------------------------------------------------
    (define/override (on-char ev)
      (unless (dispatch-key-event this ev)
        (super on-char ev)))

    ;; ---- mouse: word/line selection under the pointer ---------------------
    ;; text%'s own on-default-event only ever drags a character-granularity selection: it
    ;; has no double-click-selects-word or triple-click-selects-line behavior (RM-069;
    ;; verified against gui-lib's wxme/text.rkt, which tracks no click count at all). Both
    ;; are implemented here, from the raw click position and event timestamp.
    ;;
    ;; `word-bounds-at` also backs the context menu (RM-058: right-click outside the
    ;; selection selects the word under the pointer). text%'s own find-wordbreak was tried
    ;; first, but both its 'caret and 'selection reasons give wrong answers exactly at a
    ;; word's edge (e.g. right after the last letter, or at the end of the document, where
    ;; 'selection returns an empty range) -- exactly the positions a real click lands on.
    (define/public (word-bounds-at pos)
      (define para (send this position-paragraph pos))
      (define pstart (send this paragraph-start-position para))
      (define pend (send this paragraph-end-position para))
      (define text (document-text pstart pend #:keep-positions? #t))
      (define len (string-length text))
      (cond
        [(zero? len) (values pos pos)]
        [else
         (define off (- pos pstart))
         (define (class-at i) (and (>= i 0) (< i len) (char-class (string-ref text i))))
         (define left (class-at (sub1 off)))
         (define right (class-at off))
         ;; A word character wins a boundary (clicking right at a word's edge still selects
         ;; it); otherwise prefer the character to the right, as a caret position does.
         (define i (cond [(eq? right 'word) off] [(eq? left 'word) (sub1 off)]
                         [right off] [else (sub1 off)]))
         (define cls (class-at i))
         (define s (let loop ([j i]) (if (eq? (class-at (sub1 j)) cls) (loop (sub1 j)) j)))
         (define e (let loop ([j i]) (if (eq? (class-at (add1 j)) cls) (loop (add1 j)) (add1 j))))
         (values (+ pstart s) (+ pstart e))]))

    (define/public (select-word-at! pos)
      (define-values (s e) (word-bounds-at pos))
      (send this set-position s e))

    (define/public (select-line-at! pos)
      (define p (send this position-paragraph pos))
      (send this set-position (send this paragraph-start-position p)
            (min (send this last-position) (add1 (send this paragraph-end-position p)))))

    ;; Position-based, so tests can drive it without a pixel-accurate canvas: a second click
    ;; at the same position within `double-click-interval` selects the word, a third the
    ;; line; a fourth (or a click that breaks the streak) falls back to a plain caret.
    (define/public (click-at! pos time)
      (set! click-count (if (and (= pos click-pos) (<= (- time click-time) double-click-interval))
                            (add1 click-count) 1))
      (set! click-pos pos)
      (set! click-time time)
      (case click-count
        [(2) (select-word-at! pos)]
        [(3) (select-line-at! pos)]
        [else (void)]))

    (define (event-position ev)
      (define-values (ex ey) (send this dc-location-to-editor-location (send ev get-x) (send ev get-y)))
      (send this find-position ex ey))

    (define/override (on-event ev)
      (cond
        [(and (send ev button-down? 'left) (command-click? ev) (link-click-at! (event-position ev)))
         (void)]                             ; followed a link; the caret stays where it was
        [(and (send ev button-down? 'left) (not (command-click? ev)) (not (send ev get-shift-down))
              (let-values ([(ex ey) (send this dc-location-to-editor-location (send ev get-x) (send ev get-y))])
                (snip-click-at! ex ey)))
         (void)]                             ; toggled a checkbox
        [(send ev button-down? 'left)
         (define pos (event-position ev))
         (super on-event ev)                 ; the normal single click first (caret, drag-select)
         (click-at! pos (send ev get-time-stamp))]
        [(and (send ev moving?) (or hovered-link (local-ref 'link-at #f)))   ; only where links exist
         (link-hover-at! (and (not (send ev dragging?)) (event-position ev)))
         (super on-event ev)]
        [(send ev leaving?) (link-hover-at! #f) (super on-event ev)]
        [else (super on-event ev)]))

    ;; ---- links (#338): ⌘-click follows, hover names the target -------------
    ;; A Language that has links names a procedure in the local `link-at` (document position ->
    ;; target string or #f; Markdown's is md-links.rkt). ⌘-click (Ctrl+click on Windows), Word's
    ;; convention, runs the 'follow-link hook with the target (md-links-open.rkt opens it); a
    ;; plain click only places the caret. Clickbacks (text%'s set-clickback) are not used because
    ;; they fire on a plain click. Position-based, like click-at!, so tests need no pixels.
    (define (command-click? ev) (if (mac?) (send ev get-meta-down) (send ev get-control-down)))
    (define (link-target pos)
      (define f (local-ref 'link-at #f))
      (and f pos (f this pos)))
    (define/public (link-click-at! pos)
      (define target (link-target pos))
      (and target (begin (run-hook 'follow-link this target) #t)))
    (field [hovered-link #f])
    (define/public (link-hover-at! pos)
      (define target (link-target pos))
      (unless (equal? target hovered-link)
        (set! hovered-link target)
        (run-hook 'echo (if target (format "~a  (~a to open)" target (if (mac?) "⌘-click" "Ctrl+click")) ""))))
    (define/override (adjust-cursor ev)
      (if (and (command-click? ev) (link-target (event-position ev)))
          hand-cursor
          (super adjust-cursor ev)))

    ;; RM-058: a right-click (or Ctrl-click on macOS) outside the current selection moves
    ;; the caret there and selects the word under the pointer; inside it, the selection is
    ;; left alone (so Cut/Copy from the context menu act on the whole selection). Called
    ;; from the canvas with device coordinates; `context-click-at!` takes a plain position,
    ;; for tests.
    (define/public (context-click-at! pos)
      (define s (send this get-start-position))
      (define e (send this get-end-position))
      (unless (and (> e s) (>= pos s) (<= pos e))
        (select-word-at! pos)))

    (define/public (context-click! dc-x dc-y)
      (define-values (ex ey) (send this dc-location-to-editor-location dc-x dc-y))
      (context-click-at! (send this find-position ex ey)))

    ;; ---- change notification ---------------------------------------------
    ;; Long enough that coloring is left off: measured in the tab's engine document when it has one
    ;; (its text% then holds nothing), as md-view.rkt's markdown-long-note? measures a note.
    (define/public (large?)
      (define d (local-ref 'document #f))
      (> (if (is-a? d text-model<%>) (send d text-length) (send this last-position)) (large-file-threshold)))
    (define/public (rehighlight!)
      (define h (find-highlighter major))
      (when (and h (not (large?)))
        (h this)))
    (define (schedule-highlight!)
      (unless highlight-timer
        (set! highlight-timer (new timer% [notify-callback (lambda () (rehighlight!))])))
      (send highlight-timer start 120 #t))

    ;; A Language that restyles only what an edit touched (Markdown, md-style.rkt) names its
    ;; procedures in the locals `restyle-edit` (document start old-end new-length) and
    ;; `restyle-flush` (document, when an edit sequence ends); others recolor the whole document
    ;; shortly after typing stops.
    ;; Then 'text-edited tells position-keeping listeners (spell checking, #351) what changed,
    ;; after the restyle so a Markdown note's parser already has the new text.
    (define (note-edit! s old-end new-len)
      (define f (local-ref 'restyle-edit #f))
      (if f (f this s old-end new-len) (schedule-highlight!))
      (run-hook 'text-edited this s old-end new-len))
    (define/augment (after-insert s l)
      (unless decorating? (set! version (add1 version)) (note-edit! s s l) (run-hook 'text-changed this))
      (inner (void) after-insert s l))
    (define/augment (after-delete s l)
      (unless decorating? (set! version (add1 version)) (note-edit! s (+ s l) 0) (run-hook 'text-changed this))
      (inner (void) after-delete s l))
    (define/augment (after-edit-sequence)
      (define f (local-ref 'restyle-flush #f))
      (when f (f this))
      (inner (void) after-edit-sequence))
    ;; Readable measure: a Language can set the local `measure` (characters per line); when
    ;; wrapping, lines then wrap at that width or the window edge, whichever is narrower. The
    ;; local `measure-lead` (pixels) widens it for a margin left of the text, such as a Docling
    ;; page's label gutter, so the text itself keeps its width.
    (define/public (measure-width)
      (define cols (local-ref 'measure #f))
      (define dc (send this get-dc))
      (and cols dc
           (let-values ([(w h d a) (send dc get-text-extent "0"
                                         (send (send (send this get-style-list) find-named-style (default-style-name)) get-font))])
             (+ (* cols w) (local-ref 'measure-lead 0)))))
    (define/augment (on-display-size)
      (when (send this auto-wrap)
        (define w (measure-width))
        (define cur (send this get-max-width))
        (when (and w (real? cur) (> cur w)) (send this set-max-width w)))
      (inner (void) on-display-size))

    ;; Decorations drawn over the text (spelling underlines, #351): 'paint-document listeners
    ;; draw after the text. Decorations drawn under it (find bar match highlights, #109):
    ;; 'paint-document-background listeners draw before the text, so a solid wash still leaves
    ;; the glyphs on top of it. Both get editor coordinates offset by dx/dy; painting changes
    ;; no style, no text and no undo either way.
    (define/override (on-paint before? dc left top right bottom dx dy draw-caret)
      (super on-paint before? dc left top right bottom dx dy draw-caret)
      (if before?
          (run-hook 'paint-document-background this dc left top right bottom dx dy)
          (run-hook 'paint-document this dc left top right bottom dx dy)))

    (define/augment (after-set-position)
      (unless decorating? (snap-to-snips!))
      (run-hook 'status-changed) (inner (void) after-set-position))
    ;; A decoration swap never marks the document modified. (Setting the flag and clearing it
    ;; again afterwards would not do: clearing it drops text%'s undo records that restore the
    ;; unmodified state, which breaks Redo after undoing back to the saved text.)
    (define/override (set-modified m)
      (unless decorating?
        (super set-modified m)
        (run-hook 'buffer-modified-changed this)))))
