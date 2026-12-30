#lang rackmac/part
;; Rackmac's editor: a text in a pane, and Find in it. The document is not here: the view shows what the pane's signals say, and what
;; a person does goes back through the pane (rackmac/shell).
(require rackmac/elements rackmac/editor rackmac/shell rackmac/text racket/list)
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
;; names in its keys the view leaves them to the menu. So is a page break, which a file has its own way to say. Copy, Cut and Paste are left to the shell, which asks the document's kind first and then has the view do it.
;; An earlier copy is the clipboard history's. A signal, since the person can choose Emacs's keys.
(define keymap
  (computed (lambda ()
              (for/hash ([(key command) (in-hash (default-text-keymap))] #:unless (memq command '(undo redo bold italic copy cut paste paste-earlier page-break)))
                (values key command)))))
(define moves '(left right up down page-up page-down word-back word-forward row-start row-end text-start text-end
                caret-above caret-below select-next-match select-all-matches one-selection))
(define deletions '(delete-back delete-forward delete-word-back delete-word-forward delete-to-row-start cut-to-line-end))
;; Emacs's keys for some of these do a little more, which a recording has no use for.
(define told-as (hasheq 'cancel 'one-selection 'cut-word-back 'delete-word-back 'cut-word-forward 'delete-word-forward))
;; The same keys for a pane, which is told of each that moved the caret or deleted something: the view does that by itself, and a recording has it from here.
(define (keymap-of p)
  (define ((telling name) c)
    (define result ((hash-ref text-commands name) c))
    (when result ((pane-key-did! p) (hash-ref told-as name name) (view-context-extend? c)))
    result)
  (for/hash ([(key command) (in-hash (signal-ref keymap))])
    (values key (if (or (memq command moves) (memq command deletions) (hash-ref told-as command #f)) (telling command) command))))
;; What a kind of document has a key type goes first (typing-keys.rkt in the shell). Where that is #f, the key does what it does in any text.
(define (with-typing-keys usual its)
  (for/fold ([all usual]) ([(key types) (in-hash its)])
    (define other (let ([command (hash-ref usual key #f)]) (if (symbol? command) (hash-ref text-commands command) command)))
    (hash-set all key (if other (lambda (c) (or (types c) (other c))) types))))
(define scroll-pause 200)   ; ms without scrolling before the place is recorded

(define (editor p)
  (define own-keys (computed (lambda () (keymap-of p))))
  (define finding? (signal #f))
  (define search (signal (text-search "")))
  (define marks (signal no-marks #:equal? eq?))      ; a signal: the finder's marks, once there is one
  (define forget-scroll! void)
  (define view
    (text-view (pane-text p) #:grow 1 #:name "Document" #:style-class (signal-map (lambda (pages) (and pages 'on-paper)) (pane-pages p)) #:keymap (signal-map with-typing-keys own-keys (pane-keys p))
               #:font (pane-font p) #:wrap? (pane-wrap? p) #:line-spacing (pane-line-spacing p) #:paragraph-space (pane-paragraph-space p) #:pages (pane-pages p) #:zoom (pane-zoom p) #:gutter (pane-gutter p) #:on-pages (lambda (count) ((pane-counted! p) count)) #:on-margin (lambda (inner) ((pane-margin! p) inner)) #:read-only? (pane-read-only? p) #:on-zoom (pane-zoom! p)
               #:decorations (computed (lambda ()
                                         (define its (signal-ref (pane-decorations p)))
                                         (if (signal-ref finding?) (append its (list (signal-ref (signal-ref marks)))) its)))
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
  (signal-set! marks (finder-marks find))
  (define whole (column #:grow 1 #:align 'stretch (finder-bar find) view))
  (define shown-marks (computed (lambda () (and (signal-ref finding?) (signal-ref (signal-ref marks)))) #:equal? eq?))
  (while-attached! whole
    (lambda ()
      (define stop-telling (signal-observe! shown-marks (pane-found! p)))
      (set! finders (hash-set finders (pane-view p) find))
      (define stop-following (signal-observe! (pane-text p) (finder-text-changed! find)))
      (lambda ()
        (stop-following)
        (stop-telling)
        ((pane-found! p) #f)
        ((finder-end! find))
        (when (eq? (hash-ref finders (pane-view p) #f) find) (set! finders (hash-remove finders (pane-view p)))))))
  whole)
(define (selected view) (text-view-state-selection (text-view-state-of view)))

;; Before there is a finder.
(define no-marks (signal empty-decoration-set))

;; ---- Find -------------------------------------------------------------------------------------------

;; Of a view that is in the window: its bar, and what the three commands do there.
(struct finder (bar marks text-changed! offer-patterns! show! next! previous! end!))
(define finders (hash))   ; the view's name -> its finder; only the window's thread changes it

;; search: a text-search. with: what replaces it. hits: every place of it in the text.
(struct looked-for (search text with hits))

(define longest-taken 200)   ; characters of a selection that Find starts with

(define (make-finder p view finding? search)
  (define query (signal ""))
  (define replacement (signal ""))
  (define-values (case? whole? pattern?) (values (signal #f) (signal #f) (signal #f)))
  (define patterns? (signal #f))   ; whether the box for them is there
  (define looked (signal #f #:equal? eq?))     ; the last looked-for
  (define looking? (signal #f))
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

  ;; What is looked for is found all at once, and a pattern by a task, since it can take longer than anybody waits. k: is given the places, each
  ;; (list from to words), with the words that Replace puts there; at once, unless it is a pattern that was not looked for in this text yet.
  (define end-search! void)
  (define (stop-looking!)
    (end-search!)
    (set! end-search! void)
    (signal-set! looking? #f))
  (define (look! k)
    (define-values (s t with) (values (signal-peek search) (text-now) (signal-peek replacement)))
    (define had (signal-peek looked))
    (define (keep! hits)
      (signal-set! looked (looked-for s t with hits))
      (k hits))
    (stop-looking!)
    (cond
      [(and had (eq? (looked-for-search had) s) (eq? (looked-for-text had) t) (string=? (looked-for-with had) with)) (k (looked-for-hits had))]
      [(signal-peek pattern?)
       (signal-set! looking? #t)
       (set! end-search!
             ((pane-find-apart! p) s t with
              (lambda (answer)
                (signal-set! looking? #f)
                (cond [(eq? answer 'stopped) (signal-set! said "Stopped")]
                      [(eq? answer 'late) (signal-set! said "This pattern takes too long here")]
                      [(eq? t (text-now)) (keep! answer)]
                      [else (look! k)]))))]        ; the text changed meanwhile
      [else (keep! (search-replacements s t with))]))
  ;; A pattern's marks are from what was found, and go with the text they were found in.
  (define marks
    (computed (lambda ()
                (define had (signal-ref looked))
                (cond [(not (signal-ref pattern?)) (search-source (signal-ref search))]
                      [(and had (eq? (looked-for-search had) (signal-ref search)) (eq? (looked-for-text had) (editor-state-text (signal-ref (pane-text p)))))
                       (decoration-set (for/list ([h (in-list (looked-for-hits had))]) (style-range (first h) (second h) 'match #:priority 1)))]
                      [else empty-decoration-set]))))
  ;; So they are looked for again once the text stays as it is for a moment.
  (define forget-change! void)
  (define (text-changed! _state)
    (forget-change!)
    (when (and (signal-peek finding?) (signal-peek pattern?) (signal-peek searching?) (not (signal-peek looking?)))
      (set! forget-change! (call-after 300 (lambda () (when (and (signal-peek finding?) (not (signal-peek looking?))) (look! void)))))))

  ;; choose: is given the places, and says which of them to select.
  (define (go-to! choose)
    (look! (lambda (hits)
             (define hit (and (pair? hits) (choose hits)))
             (signal-set! said (cond [hit (format "~a of ~a" (add1 (index-of hits hit eq?)) (length hits))]
                                     [(signal-peek searching?) (nothing-found)]
                                     [else ""]))
             (when hit (text-view-select! view (first hit) (second hit))))))
  (define (next-from! place) (go-to! (lambda (hits) (or (findf (lambda (h) (>= (first h) place)) hits) (first hits)))))
  (define (next!) (if (signal-peek searching?) (next-from! (sel-range-to (chosen))) (show!)))
  (define (previous!)
    (define place (sel-range-from (chosen)))
    (if (signal-peek searching?) (go-to! (lambda (hits) (or (findf (lambda (h) (<= (second h) place)) (reverse hits)) (last hits)))) (show!)))
  ;; As it is typed, the first match from where the selection starts.
  (define (typed! q)
    (look-for! q)
    (next-from! (sel-range-from (chosen))))

  (define (replace!)
    (look! (lambda (hits)
             (define-values (from to) (values (sel-range-from (chosen)) (sel-range-to (chosen))))
             (define hit (findf (lambda (h) (and (= (first h) from) (= (second h) to))) hits))
             (cond [hit ((pane-replace! p) (list hit))
                        (next-from! (+ from (string-length (third hit))))]
                   [else (next!)]))))
  (define (replace-all!)
    (look! (lambda (hits)
             (when (pair? hits) ((pane-replace! p) hits))
             (signal-set! said (if (null? hits) (nothing-found) (format "~a replaced" (length hits)))))))

  (define (list-all!)
    (look! (lambda (hits)
             (if (null? hits)
                 (signal-set! said (nothing-found))
                 ((pane-list! p) (signal-peek query) (for/list ([h (in-list hits)]) (cons (first h) (second h))))))))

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
    (stop-looking!)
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
                      (button "Stop" #:visible? looking? #:action (lambda () (stop-looking!) (signal-set! said "Stopped")))
                      (icon-button 'dismiss #:name "Close Find" #:action hide!))
            (wrap-row #:gap 6 #:visible? (signal-map not (pane-read-only? p))
                      with-field
                      (button "Replace" #:enabled? searching? #:action replace!)
                      ;; short, so that the bar fits a small window
                      (button "All" #:name "Replace All" #:tooltip "Replace All" #:enabled? searching? #:action replace-all!))))
  (finder bar marks text-changed! offer-patterns! show! next! previous! stop-looking!))
