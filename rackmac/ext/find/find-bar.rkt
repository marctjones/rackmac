#lang racket/base
;; The find/replace row(s) between the tabs and the editor, on Rackmac's own controls (ui/controls/,
;; docs/TEXT-ENGINE-DESIGN.md §8 "The chrome", step 2). Matching, stepping and Replace All are
;; delegated to the pure rackmac/search.rkt so this module only wires controls to buffer positions.
;; docs/UI-DESIGN.md section 2, section 7.4. It searches the current document (editor.rkt's
;; current-document), a document of the text engine or one a model owns (a .docx): both give their
;; visible text with positions and select a match by position. Highlight-all (find-highlight.rkt): a
;; document of the engine (text-model<%>) gets the matches as `mark` decorations in its state, which
;; its view draws (docs/TEXT-ENGINE-DESIGN.md §8, Phase 3, step 3); a .docx has none.
;;
;; The keyboard. Only the two fields take focus (the buttons and checkboxes are clicked, as on macOS
;; without Full Keyboard Access, so a click never takes the keyboard from the field), and Tab moves
;; between them. In a field, Return steps forward, Shift-Return back, Escape closes the row and the
;; document gets the keyboard back (hide-find-bar!, below). Command keys: the field's own --
;; Select All, Copy, Cut, Paste, Undo, Redo and the Command arrows -- act on the field, because the
;; menu bar has no shortcuts of its own (frame.rkt) and so gui-lib hands the key to the focused
;; canvas (§8 says how that was settled); any other Command key the field does not use is sent to
;; the document's keymap, as the Library sidebar does, so Command-F, Command-G and Command-S work
;; from the field.
;;
;; Find's half of the window (fast path §3, SHELL-CUT): the bar registers itself in the window's
;; bar list (frame.rkt's register-bar!, below the document), and Find's four commands -- Find,
;; Find and Replace, Find Next, Find Previous -- live here with it. A list with the keyboard is
;; searched instead (list-search.rkt, core), so Base's commands and Find's need each other not.
(require racket/class racket/gui/base
         "../../search.rkt" "../../editor.rkt" "find-highlight.rkt" "../../hook.rkt"
         (only-in "../../input.rkt" dispatch-key-event)
         (only-in "../../document.rkt" document-supports? text-model<%>)
         (only-in "../../frame.rkt" register-bar! main-bar set-bar-shown!)
         (only-in "../../command.rkt" define-command run-command ask-text)
         (only-in "../../document-kind.rkt" document-open? editable-document?)
         (only-in "../../projection.rkt" list-projection<%>)
         "../../list-search.rkt"
         "../../ui/controls/main.rkt" "../../ui/layout.rkt" "../../ui/status-bar.rkt")
(provide find-bar% find-field%
         show-find-bar! hide-find-bar! main-find-bar
         find! replace-current! replace-all! set-find-options!)

;; The find row's field: Return and Shift-Return (step) and Escape (close) are taken in
;; on-subwindow-char, before the field's own keys, as the native field's were; a Command key the
;; field does not use itself goes to the document's keymap, after the field has declined it (so
;; Command-V pastes here and never in the document), unless it is a Command arrow or Delete.
(define find-field%
  (class text-field-control%
    (init-field on-enter on-escape)
    (define/override (on-subwindow-char r ev)
      (case (send ev get-key-code)
        [(escape) (on-escape) #t]
        [(#\return #\newline numpad-enter) (on-enter (send ev get-shift-down)) #t]
        [else (super on-subwindow-char r ev)]))
    ;; Command-F in the field selects its text again, as Tab into it does; sent to the document,
    ;; Find would replace the query with the document's selection (the match just stepped to).
    ;; Otherwise a Command key with a character (Command-G, Command-S...) goes to the document
    ;; once the field has declined it; Command with an arrow, Home, End or Delete never does,
    ;; whether the field uses it or not (the Library sidebar's rule).
    (define/override (handle-key e)
      (define code (send e get-key-code))
      (define cmd? (send e get-meta-down))
      (cond
        [(and cmd? (eqv? code #\f) (not (send e get-alt-down)) (not (send e get-shift-down)))
         (send this on-tab-in) #t]
        [(super handle-key e) #t]
        [(and cmd? (char? code) (not (memv code '(#\backspace #\rubout #\tab #\return #\space))))
         (dispatch-key-event (current-buffer) e)]
        [else #f]))
    (super-new)))


;; Each control's canvas carries its focus ring's room (focus-margin) on every side, so the row's
;; border and spacing give back that much to keep docs/UI-DESIGN.md's 8 px between the boxes.
(define row-gap (- bar-spacing (* 2 focus-margin)))

;; The count's width: fixed, so the row does not move as the count changes.
(define count-box-w 210)

(define find-bar%
  (class vertical-panel%
    ;; Esc and Close cannot fully hide the bar themselves (that also means leaving it out of
    ;; the frame's own row list, which is frame.rkt's state); they call back into it instead.
    (init-field [on-close (lambda () (void))])
    (super-new [stretchable-height #f] [border (- bar-border focus-margin)])
    (inherit change-children)

    ;; ---- state ------------------------------------------------------------------------
    (define sel-range #f)            ; (cons start end) captured when shown; #f = no restriction
    (define matches '())             ; (listof (cons start end)) or a find-error, absolute positions
    (define current-count-text "")   ; plain text, as the count shows it, for tests
    (define repl-shown? #f)
    (define adv-shown? #f)
    ;; Whichever buffer's matches are currently painted (find-highlight.rkt, #109), so hide!
    ;; can clear the right one even if the current buffer has changed since.
    (define highlighted-buffer #f)

    ;; ---- row 1: Find -------------------------------------------------------------------
    (define row1 (new horizontal-panel% [parent this] [stretchable-height #f] [spacing row-gap]))
    (define find-field
      (new find-field% [parent row1] [label "Find"]
           [on-enter (lambda (shift?) (find! (if shift? 'backward 'forward)))]
           [on-escape (lambda () (on-close))]
           [callback (lambda (t e) (when (eq? (send e get-event-type) 'text-field) (live-search!)))]))
    (define count-msg (new bar-label-control% [parent row1] [label ""] [min-width count-box-w]))
    (define case-box (new checkbox-control% [parent row1] [label "Match case"] [takes-focus? #f]
                          [callback (lambda (b e) (options-changed!))]))
    (define word-box (new checkbox-control% [parent row1] [label "Whole word"] [takes-focus? #f]
                          [callback (lambda (b e) (options-changed!))]))
    (define advanced-btn (new button-control% [parent row1] [label "Advanced ▾"] [takes-focus? #f]
                              [callback (lambda (b e) (toggle-advanced!))]))
    (define prev-btn (new icon-button-control% [parent row1] [icon "arrow-up"] [label "Previous"] [takes-focus? #f]
                          [callback (lambda (b e) (find! 'backward))]))
    (define next-btn (new icon-button-control% [parent row1] [icon "arrow-down"] [label "Next"] [takes-focus? #f]
                          [callback (lambda (b e) (find! 'forward))]))
    (define close-btn (new icon-button-control% [parent row1] [icon "x"] [label "Close"] [takes-focus? #f]
                           [callback (lambda (b e) (on-close))]))

    ;; ---- row 2: Replace (Find and Replace only) ----------------------------------------
    (define replace-row (new horizontal-panel% [parent this] [stretchable-height #f] [spacing row-gap]))
    (define replace-field
      (new find-field% [parent replace-row] [label "Replace"]
           [on-enter (lambda (shift?) (replace-current!))]
           [on-escape (lambda () (on-close))]))
    (new button-control% [parent replace-row] [label "Replace"] [takes-focus? #f]
         [callback (lambda (b e) (replace-current!))])
    (new button-control% [parent replace-row] [label "Replace All"] [takes-focus? #f]
         [callback (lambda (b e) (replace-all!))])

    ;; ---- row 3: Advanced (Regular expression, In selection), disclosed on demand -------
    (define advanced-row (new horizontal-panel% [parent this] [stretchable-height #f] [spacing row-gap]))
    (define regex-box (new checkbox-control% [parent advanced-row] [label "Regular expression"] [takes-focus? #f]
                           [callback (lambda (b e) (options-changed!))]))
    (define selection-box (new checkbox-control% [parent advanced-row] [label "In selection"] [takes-focus? #f]
                               [callback (lambda (b e) (options-changed!))]))

    ;; ---- layout -------------------------------------------------------------------------
    (define (relayout!)
      (change-children (lambda (cs) (append (list row1)
                                             (if repl-shown? (list replace-row) '())
                                             (if adv-shown? (list advanced-row) '())))))

    (define (toggle-advanced!)
      (set! adv-shown? (not adv-shown?))
      (send advanced-btn set-label (if adv-shown? "Advanced ▴" "Advanced ▾"))
      (relayout!))

    (relayout!)   ; row2/row3 start hidden

    ;; ---- options and search scope ---------------------------------------------------------
    (define (current-options) (values (send case-box get-value) (send word-box get-value) (send regex-box get-value)))

    ;; The selection at the time the bar was opened restricts the search when "In selection"
    ;; is checked; an empty (or never-captured) selection means "no restriction". The range
    ;; is clamped to the buffer's current length: an edit (including our own Replace All) can
    ;; shrink the buffer out from under a range captured earlier.
    (define (search-scope)
      (define full (send (current-document) document-text #:keep-positions? #t))
      (define len (string-length full))
      (cond
        [(and (send selection-box get-value) sel-range)
         (define s (min (car sel-range) len))
         (define e (min (cdr sel-range) len))
         (if (> e s) (values (substring full s e) s) (values "" s))]
        [else (values full 0)]))

    ;; Where what shows is not the text (Formatted Markdown hides its markup), the search runs over
    ;; what shows, and each match is mapped back to the text: (cons string index), or #f.
    (define (visible-scope)
      (define b (current-document))
      (and (object-method-arity-includes? b 'visible-text 2)
           (let ([len (send b text-length)])
             (if (and (send selection-box get-value) sel-range)
                 (send b visible-text (min (car sel-range) len) (min (cdr sel-range) len))
                 (send b visible-text 0 len)))))
    (define (map-match idx m)
      (define a (vector-ref idx (car m)))
      (cons a (if (> (cdr m) (car m)) (add1 (vector-ref idx (sub1 (cdr m)))) a)))

    (define (recompute-matches!)
      (define vis (visible-scope))
      (define-values (text offset) (if vis (values (car vis) 0) (search-scope)))
      (define-values (case? word? regex?) (current-options))
      (define result (find-matches text (send find-field get-value) #:case? case? #:word? word? #:regex? regex?))
      (set! matches (cond [(find-error? result) result]
                          [vis (for/list ([m (in-list result)]) (map-match (cdr vis) m))]
                          [else (for/list ([m (in-list result)]) (cons (+ (car m) offset) (+ (cdr m) offset)))]))
      ;; Highlight-all (#109): every match gets painted, not just the one being stepped to; an
      ;; empty query or no matches (find-matches -> '()) clears it, same as an invalid pattern.
      ;; A different current buffer (a tab switch since the last recompute) drops its own wash
      ;; first, or it would stay painted, stale, until the bar happened to touch it again.
      (define b (current-document))
      (when (and highlighted-buffer (not (eq? highlighted-buffer b)))
        (clear-find-highlights! highlighted-buffer))
      (set! highlighted-buffer (and (document-supports? b 'text) b))
      (when highlighted-buffer
        (set-find-highlights! highlighted-buffer (if (find-error? matches) '() matches)))
      result)

    ;; ---- the count area -------------------------------------------------------------------
    ;; sev: 'error, 'accent or 'text, the count's color role.
    (define (show-count! text [sev 'text])
      (set! current-count-text text)
      (send count-msg set-role! sev)
      (send count-msg set-label text))

    (define (count-phrase n) (if (= n 1) "1 match" (format "~a matches" (format-count n))))

    ;; Shows the (possibly stale) live count after a query/option change: not a step, so it
    ;; is always "N matches", never "K of N" (that only appears from `step!` with #t).
    (define (show-live-count! result)
      (cond [(find-error? result) (show-count! (find-error-message result) 'error)]
            [(null? result) (show-count! (if (string=? (send find-field get-value) "") "" "No matches") 'error)]
            [else (show-count! (count-phrase (length result)) 'accent)]))

    ;; ---- stepping ---------------------------------------------------------------------
    ;; `mark-stepped?` distinguishes an explicit Next/Previous/Enter ("3 of 12") from typing
    ;; or an option change ("12 matches") per docs/UI-DESIGN.md section 7.4.
    (define (step! dir anchor mark-stepped?)
      (recompute-matches!)
      (cond
        [(find-error? matches) (show-count! (find-error-message matches) 'error) #f]
        [(null? matches) (show-count! (if (string=? (send find-field get-value) "") "" "No matches") 'error) #f]
        [else
         (define-values (idx wrapped?) (step-match-index matches anchor dir))
         (define m (list-ref matches idx))
         (run-hook 'reveal-range (current-document) (car m) (cdr m))   ; #300: unfold a fold the match is in
         (send (current-document) set-position (car m) (cdr m))
         (if mark-stepped?
             (show-count! (format "~a~a of ~a" (if wrapped? "Wrapped · " "") (add1 idx) (format-count (length matches))) 'accent)
             (show-count! (count-phrase (length matches)) 'accent))
         #t]))

    (define (live-search!) (step! 'forward (send (current-document) get-start-position) #f))
    (define (options-changed!) (live-search!))

    ;; Ranges are positions into the text as it was at the last recompute; an edit to the
    ;; highlighted document (typing in it, not in the find field, while the bar stays open)
    ;; makes them stale, so recompute rather than try to shift them (#109; this also keeps the
    ;; live count current). The engine's document runs 'text-changed for the tab after each edit is
    ;; committed, an edit group's once at its end. Between an edit and this, the state maps the marks
    ;; through the edit; this finds the matches the edit made or broke, and keeps the count right.
    (add-hook! 'text-changed
               (lambda (tab)
                 (define hb highlighted-buffer)
                 (when (and hb (is-a? hb text-model<%>) (eq? hb (current-document)) (eq? (send hb get-tab) tab))
                   (show-live-count! (recompute-matches!)))))

    ;; ---- public API (frame.rkt delegates find!/replace-*!/set-find-options! here) -------
    (define/public (find! dir #:from-start? [from-start? #f])
      (define b (current-document))
      (define anchor (cond [from-start? (send b get-start-position)]
                           [(eq? dir 'forward) (send b get-end-position)]
                           [else (send b get-start-position)]))
      (step! dir anchor #t))

    (define/public (replace-current!)
      (define b (current-document))
      (define query (send find-field get-value))
      (define vis? (object-method-arity-includes? b 'visible-text 2))
      (define sel (if vis?
                      (let ([v (send b visible-text (send b get-start-position) (send b get-end-position))])
                        (if v (car v) (selection-string b)))
                      (selection-string b)))
      (define-values (case? word? regex?) (current-options))
      (when (> (string-length query) 0)
        (define pat (compile-find-pattern query #:case? case? #:regex? regex?))
        (when (and (not (find-error? pat)) (not (string=? sel "")))
          (define m (regexp-match-positions pat sel))
          (when (and m (= (caar m) 0) (= (cdar m) (string-length sel)))
            (define repl-text (if regex? (regexp-replace pat sel (send replace-field get-value)) (send replace-field get-value)))
            (if vis?
                (send b replace-visible! (send b get-start-position) (send b get-end-position) repl-text)
                (send b insert repl-text (send b get-start-position) (send b get-end-position))))))
      (find! 'forward))

    (define/public (replace-all!)
      (define b (current-document))
      (define query (send find-field get-value))
      (define replacement (send replace-field get-value))
      (define-values (case? word? regex?) (current-options))
      (define vis (visible-scope))
      (define-values (text offset) (search-scope))
      (unless (string=? query "")
        (define result (replace-all-string (if vis (car vis) text) query replacement #:case? case? #:word? word? #:regex? regex?))
        (cond
          [(and vis (not (find-error? result)) (positive? (replace-result-count result)))
           ;; each match replaced as typing over it would (only what shows goes; spans keep their
           ;; markup), last first so the earlier positions stand; one undo step
           (define found (find-matches (car vis) query #:case? case? #:word? word? #:regex? regex?))
           (define pat (and regex? (compile-find-pattern query #:case? case? #:regex? #t)))
           (define len0 (send b text-length))
           (send b begin-edit-sequence)
           (for ([m (in-list (reverse found))])
             (define r (map-match (cdr vis) m))
             (define repl (if regex? (regexp-replace pat (substring (car vis) (car m) (cdr m)) replacement) replacement))
             (send b replace-visible! (car r) (cdr r) repl))
           (send b end-edit-sequence)
           (when (and (send selection-box get-value) sel-range)     ; the scope grows or shrinks by the change
             (set! sel-range (cons (car sel-range) (max (car sel-range) (+ (cdr sel-range) (- (send b text-length) len0))))))
           (message "Replaced ~a occurrence~a" (length found) (if (= (length found) 1) "" "s"))]
          [(find-error? result) (show-count! (find-error-message result) 'error)]
          [(zero? (replace-result-count result)) (message "No matches")]
          [else
           (define before (send b document-text #:keep-positions? #t))
           (send b begin-edit-sequence)
           (send b insert (replace-result-text result) offset (+ offset (string-length text)))
           (send b end-edit-sequence)
           ;; The scoped region just changed length; track its new span so a later search
           ;; (or another Replace All) still covers exactly the replaced text, not whatever
           ;; now happens to sit at the old offsets.
           (when (and (send selection-box get-value) sel-range)
             (set! sel-range (cons offset (+ offset (string-length (replace-result-text result))))))
           ;; A document can refuse the edit (a Docling page does not take a replacement across
           ;; paragraphs): say so, never "Replaced" over text that did not change.
           (if (string=? before (send b document-text #:keep-positions? #t))
               (message "Replace All is not available in this document")
               (message "Replaced ~a occurrence~a" (replace-result-count result) (if (= (replace-result-count result) 1) "" "s")))])
        (show-live-count! (recompute-matches!))))

    (define/public (set-options! query replacement case? word? regex? in-selection?)
      (send find-field set-value query)
      (when replacement (send replace-field set-value replacement))
      (send case-box set-value (and case? #t))
      (send word-box set-value (and word? #t))
      (send regex-box set-value (and regex? #t))
      (send selection-box set-value (and in-selection? #t))
      (show-live-count! (recompute-matches!)))

    (define/public (show! replace?)
      (define b (current-document))
      (define sel (selection-string b))
      (set! sel-range (and (> (string-length sel) 0) (cons (send b get-start-position) (send b get-end-position))))
      (when (and sel-range (not (regexp-match? #rx"\n" sel))) (send find-field set-value sel))
      (set! repl-shown? (and replace? #t))
      (relayout!)
      (send find-field focus)
      (send find-field on-tab-in)        ; selects the field's text, as Tab into it does
      (show-live-count! (recompute-matches!)))

    ;; Clears the match-all highlights (#109): called when the bar closes, so nothing is left
    ;; painted once there is no query to show a count for either.
    (define/public (hide!)
      (when highlighted-buffer (clear-find-highlights! highlighted-buffer))
      (set! highlighted-buffer #f))

    ;; ---- accessors for tests (docs/DEVELOPMENT.md: assert through state, not the GUI) ---
    (define/public (get-find-field) find-field)
    (define/public (get-replace-field) replace-field)
    (define/public (get-case-box) case-box)
    (define/public (get-word-box) word-box)
    (define/public (get-regex-box) regex-box)
    (define/public (get-selection-box) selection-box)
    (define/public (get-advanced-button) advanced-btn)
    (define/public (advanced-shown?) adv-shown?)
    (define/public (replace-shown?) repl-shown?)
    (define/public (count-text) current-count-text)
    (define/public (match-count) (if (find-error? matches) #f (length matches)))))

;; ---- the bar in the window -------------------------------------------------------------------
;; One per window (frame.rkt builds it in each), below the document; these act on the current
;; window's.

(register-bar! 'find (lambda (parent) (new find-bar% [parent parent] [on-close (lambda () (hide-find-bar!))]))
               #:where 'below)

(define (main-find-bar) (main-bar 'find))

(define (show-find-bar! [replace? #f])
  (send (main-find-bar) show! replace?)
  (set-bar-shown! 'find #t))

(define (hide-find-bar!)
  (define fb (main-find-bar))
  (when fb (send fb hide!))   ; clears the highlight-all wash (#109)
  (set-bar-shown! 'find #f)
  (run-hook 'focus-editor))

(define (find! dir #:from-start? [from-start? #f]) (send (main-find-bar) find! dir #:from-start? from-start?))
(define (replace-current!) (send (main-find-bar) replace-current!))
(define (replace-all!) (send (main-find-bar) replace-all!))

;; Set what the find bar searches for without the UI (tests, and recorded actions later).
(define (set-find-options! query #:replace [replacement #f] #:match-case? [case? #f]
                            #:whole-word? [word? #f] #:regex? [regex? #f] #:in-selection? [in-selection? #f])
  (send (main-find-bar) set-options! query replacement case? word? regex? in-selection?))

;; ---- Find's commands ---------------------------------------------------------------------------

;; Find in a list asks for the words (a parameter, so tests answer it).

;; A document may be editable yet refuse typing (a .docx, its `typing-refusal`); Replace types, so
;; it asks. The same test as commands.rkt's.
(define (typing-allowed?)
  (define doc (current-document))
  (not (and (object-method-arity-includes? doc 'typing-refusal 0) (send doc typing-refusal))))

(define-command (find)
  #:when (lambda () (or (and ((projection-in-focus)) #t) (document-open?)))
  #:icon "find"
  #:aliases ("search" "find in document")
  #:help "Search for text in this document."
  #:title "Find…" #:menu "Edit" #:menu-order 30 #:keys ("Mod-f")
  (define p ((projection-in-focus)))
  (cond [(not p) (show-find-bar! #f)]
        [(is-a? p list-projection<%>) (run-command 'find-in-list)]   ; which declares the text it asks for (A7)
        [else (message "This list cannot be searched.")]))
;; Find, in a list that has the keyboard (the Library's, a picker's): the text is declared, so the palette, a
;; recording and a test give it the same way. The list is read when it runs, after asking.
(define-command (find-in-list [q (ask-text "Find in list" #:describe "the text to find")])
  #:when (lambda () (is-a? ((projection-in-focus)) list-projection<%>))
  #:aliases ("search list")
  #:help "Search the list that has the keyboard."
  #:title "Find in List…" #:menu #f
  (define p ((projection-in-focus)))
  (cond [(not (is-a? p list-projection<%>)) (message "No list has the keyboard.")]
        [(search-list! p q) (void)]
        [else (message "No rows match \"~a\"." q)]))
(define-command (replace)
  #:when (lambda () (and (editable-document?) (typing-allowed?) (not ((projection-in-focus)))))
  #:icon "replace"
  #:aliases ("find and replace" "substitute")
  #:help "Find text and replace it with something else."
  #:title "Find and Replace…" #:menu "Edit" #:menu-order 31
  #:keys/mac ("Mod-Alt-f") #:keys/windows ("Ctrl-h")
  (show-find-bar! #t))
(define-command (find-next)
  #:when (lambda () (or (and ((projection-in-focus)) #t) (document-open?)))
  #:icon "arrow-down"
  #:aliases ("next match" "search again")
  #:help "Jump to the next match."
  #:title "Find Next" #:menu "Edit" #:menu-order 32 #:keys/mac ("Mod-g") #:keys/windows ("F3")
  (unless (find-in-list! 'forward) (find! 'forward)))
(define-command (find-previous)
  #:when (lambda () (or (and ((projection-in-focus)) #t) (document-open?)))
  #:icon "arrow-up"
  #:aliases ("previous match")
  #:help "Jump to the previous match."
  #:title "Find Previous" #:menu "Edit" #:menu-order 33
  #:keys/mac ("Mod-Shift-g") #:keys/windows ("Shift-F3")
  (unless (find-in-list! 'backward) (find! 'backward)))


;; The hooks this module runs, in the table extensions read (hardening item 2: a feature's hooks are its own).
(require (only-in "../../hook-names.rkt" declare-hook!))
(declare-hook! 'reveal-range '(document start end) "a range should be shown (a fold around it opened)" #:public? #f)
