#lang rackmac/part
;; Rackmac's editor: a text in a pane, and Find in it. The document is not here: the view shows what the pane's signals say, and what
;; a person does goes back through the pane (rackmac/shell).
(require rackmac/elements rackmac/editor rackmac/shell rackmac/text)
(provide start)

(define (start _grants)
  (register! 'setting 'find.patterns (make-setting-spec 'find.patterns boolean? #f #:doc "Whether Find can look for a pattern (a regular expression)." #:scopes '(everywhere)))
  (register! 'settings-item 'find.patterns
             (settings-item "Patterns in Find" "Find gets a box for patterns, also called regular expressions, such as \\d+ for any number." "Text" 40 'switch))
  (provide-service! 'editor (lambda (p) (element-view "Document" (lambda () (editor p)))))
  (add-command! 'find-in-text "&Find and Replace\u2026" "Looks for words in the text, and replaces them." "Mod+F" finder-show!)
  (add-command! 'find-next "Find &Next" "Goes to the next place with what was looked for." "Mod+G" finder-next!)
  (add-command! 'find-previous "Find Pre&vious" "Goes to the place before with what was looked for." "Mod+Shift+G" finder-previous!))

;; A command runs on the kernel's loop, and what it does here on the window's thread, after it.
(define (add-command! name title help chord its-procedure)
  (define (run ctx)
    (define view (context-view ctx))
    (define patterns? (context-setting ctx 'find.patterns))
    (call-soon (lambda () (let ([f (hash-ref finders view #f)]) (when f ((finder-offer-patterns! f) patterns?) ((its-procedure f)))))))
  (register! 'command name (make-command name run #:title title #:help help))
  (register! 'key-binding (key-chord chord) (invocation-template name '())))

;; ---- the text ---------------------------------------------------------------------------------------

;; Undo is the history part's, for every kind of document, and Bold and Italic are a kind's own commands: without commands of those
;; names in its keys the view leaves them to the menu. Paste is left to the shell, which asks the document's kind first and then has the view do it.
(define keymap
  (for/hash ([(key command) (in-hash (default-text-keymap))] #:unless (memq command '(undo redo bold italic paste))) (values key command)))
(define moves '(left right up down page-up page-down word-back word-forward row-start row-end text-start text-end
                caret-above caret-below select-next-match select-all-matches one-selection))
(define deletions '(delete-back delete-forward delete-word-back delete-word-forward delete-to-row-start))
;; The same keys for a pane, which is told of each that moved the caret or deleted something: the view does that by itself, and a recording has it from here.
(define (keymap-of p)
  (define ((telling name) c)
    (define result ((hash-ref text-commands name) c))
    (when result ((pane-key-did! p) name (view-context-extend? c)))
    result)
  (for/hash ([(key command) (in-hash keymap)])
    (values key (if (or (memq command moves) (memq command deletions)) (telling command) command))))
(define scroll-pause 200)   ; ms without scrolling before the place is recorded

(define (editor p)
  (define finding? (signal #f))
  (define search (signal (text-search "")))
  (define forget-scroll! void)
  (define view
    (text-view (pane-text p) #:grow 1 #:name "Document" #:keymap (keymap-of p)
               #:font (pane-font p) #:wrap? (pane-wrap? p) #:line-spacing (pane-line-spacing p) #:read-only? (pane-read-only? p) #:on-zoom (pane-zoom! p)
               #:decorations (computed (lambda ()
                                         (define its (signal-ref (pane-decorations p)))
                                         (if (signal-ref finding?) (append its (list (search-source (signal-ref search)))) its)))
               #:on-change (lambda (_state edit) ((pane-edit! p) (changes-replacements (transaction-changes edit))))
               #:on-selection (lambda (_from _to) ((pane-selected! p) (selected view)))
               #:on-scroll (lambda (position)
                             (forget-scroll!)
                             (set! forget-scroll! (call-after scroll-pause (lambda () ((pane-scrolled! p) position)))))))
  ;; The selection goes both ways: a command that moves it moves it here.
  (define (select! selection)
    (when (and selection (not (equal? selection (selected view)))) (text-view-set-selection! view selection)))
  (select! (signal-peek (pane-selection p)))
  (let ([place ((pane-scroll p))]) (when place (text-view-scroll-to! view place)))
  (while-attached! view (lambda () (signal-observe! (pane-selection p) select!)))
  ((pane-attach! p) view)
  (define find (make-finder p view finding? search))
  (define whole (column #:grow 1 #:align 'stretch (finder-bar find) view))
  (while-attached! whole
    (lambda ()
      (set! finders (hash-set finders (pane-view p) find))
      (lambda () (when (eq? (hash-ref finders (pane-view p) #f) find) (set! finders (hash-remove finders (pane-view p)))))))
  whole)
(define (selected view) (text-view-state-selection (text-view-state-of view)))

;; ---- Find -------------------------------------------------------------------------------------------

;; Of a view that is in the window: its bar, and what the three commands do there.
(struct finder (bar offer-patterns! show! next! previous!))
(define finders (hash))   ; the view's name -> its finder; only the window's thread changes it

(define longest-taken 200)   ; characters of a selection that Find starts with

(define (make-finder p view finding? search)
  (define query (signal ""))
  (define replacement (signal ""))
  (define-values (case? whole? pattern?) (values (signal #f) (signal #f) (signal #f)))
  (define patterns? (signal #f))   ; whether the box for them is there
  (define said (signal ""))        ; what came of the last thing done
  (define searching? (signal-map (lambda (q) (not (string=? q ""))) query))
  (define (text-now) (editor-state-text (signal-peek (pane-text p))))
  (define (chosen) (selection-main (selected view)))
  (define (look-for! q)
    (with-transaction
      (signal-set! query q)
      (signal-set! search (text-search q #:case? (signal-peek case?) #:whole-word? (signal-peek whole?) #:regexp? (signal-peek pattern?)))
      (signal-set! said "")))

  (define (set-option! option on?)
    (signal-set! option on?)
    (look-for! (signal-peek query)))
  (define (offer-patterns! on?)
    (unless (eq? on? (signal-peek patterns?))
      (signal-set! patterns? on?)
      (unless on? (set-option! pattern? #f))))
  (define (nothing-found) (if (search-error (signal-peek search)) "This pattern is not finished, or has a mistake" "No match"))

  (define (go-to! match)
    (define s (signal-peek search))
    (define all (text-now))
    (signal-set! said (cond [match (format "~a of ~a" (search-count s all #:to (cdr match)) (search-count s all))]
                            [(signal-peek searching?) (nothing-found)]
                            [else ""]))
    (when match (text-view-select! view (car match) (cdr match))))
  (define (next-from! place) (go-to! (search-next (signal-peek search) (text-now) place)))
  (define (next!) (if (signal-peek searching?) (next-from! (sel-range-to (chosen))) (show!)))
  (define (previous!)
    (if (signal-peek searching?) (go-to! (search-previous (signal-peek search) (text-now) (sel-range-from (chosen)))) (show!)))
  ;; As it is typed, the first match from where the selection starts.
  (define (typed! q)
    (look-for! q)
    (next-from! (sel-range-from (chosen))))

  (define (replace!)
    (define at (chosen))
    (define-values (from to) (values (sel-range-from at) (sel-range-to at)))
    (define change
      (and (search-match? (signal-peek search) (text-now) from to)
           (search-replacements (signal-peek search) (text-now) (signal-peek replacement) #:from from #:to to)))
    (cond [(pair? change)
           ((pane-replace! p) change)
           (next-from! (+ from (string-length (caddr (car change)))))]
          [else (next!)]))
  (define (replace-all!)
    (define changes (search-replacements (signal-peek search) (text-now) (signal-peek replacement)))
    (when (pair? changes) ((pane-replace! p) changes))
    (signal-set! said (if (null? changes) (nothing-found) (format "~a replaced" (length changes)))))

  (define (list-all!)
    (define places (search-matches (signal-peek search) (text-now)))
    (if (null? places) (signal-set! said (nothing-found)) ((pane-list! p) (signal-peek query) places)))

  (define (show!)
    (define at (chosen))
    (define-values (from to) (values (sel-range-from at) (sel-range-to at)))
    (when (< 0 (- to from) longest-taken)
      (define words (rope-ref-string (text-now) from to))
      (unless (regexp-match? #rx"\n" words) (look-for! words)))
    (signal-set! finding? #t)
    (focus! field)
    (text-field-select-all! field))
  (define (hide!)
    (signal-set! finding? #f)
    (focus! view))

  (define field
    (text-field query #:name "Find" #:placeholder "Find" #:width 200 #:on-edit typed! #:on-enter (lambda (_) (next!))))
  (define with-field
    (text-field replacement #:name "Replace with" #:placeholder "Replace with" #:width 200
                #:on-edit (lambda (s) (signal-set! replacement s)) #:on-enter (lambda (_) (replace!))))
  (define bar
    (column #:visible? finding? #:padding 6 #:gap 6 #:align 'stretch #:keys (hash 'escape hide!)
            ;; rows that go on below, since a pane may be narrow
            (wrap-row #:gap 6
                      field
                      (icon-button 'chevron-up #:name "Previous" #:enabled? searching? #:action previous!)
                      (icon-button 'chevron-down #:name "Next" #:enabled? searching? #:action next!)
                      (checkbox "Match case" #:checked? case?
                                #:on-change (lambda (on?) (set-option! case? on?)))
                      (checkbox "Whole words" #:checked? whole? #:on-change (lambda (on?) (set-option! whole? on?)))
                      (checkbox "Pattern" #:checked? pattern? #:visible? patterns? #:on-change (lambda (on?) (set-option! pattern? on?))
                                #:tooltip "\\d+ is any number, ^To: a line that starts with To:, and (cat|dog) either word. In the replacement, \\1 is what the first ( ) found.")
                      (button "List All" #:enabled? searching? #:action list-all!)
                      (text said #:live 'polite)
                      (icon-button 'dismiss #:name "Close Find" #:action hide!))
            (wrap-row #:gap 6 #:visible? (signal-map not (pane-read-only? p))
                      with-field
                      (button "Replace" #:enabled? searching? #:action replace!)
                      ;; short, so that the bar fits a small window
                      (button "All" #:name "Replace All" #:tooltip "Replace All" #:enabled? searching? #:action replace-all!))))
  (finder bar offer-patterns! show! next! previous!))
