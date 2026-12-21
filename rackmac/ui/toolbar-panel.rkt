#lang racket/base
;; The toolbar row: Rackmac's own toolbar-button-control%s (ui/controls), built from the toolbar
;; registry for the current tab: its Language, whether a document is showing (the start screen is
;; not one) and whether it is read-only (toolbar.rkt says which items each of those keeps). Buttons
;; dim when their command's #:when says it does not apply; hovering shows the command and its
;; shortcut in a tooltip and the status bar.
;;
;; The look of a macOS toolbar (Pages, TextEdit, Word): every button the same size, a borderless icon
;; whose bezel shows under the pointer (AppKit's toolbar bezel), a tooltip and an accessibility label
;; with its name; buttons of one group close together, groups apart; the document's own group (Format,
;; Paragraph, Track Changes, Run) between two flexible spaces, as Pages centres its Insert group; the
;; Command Palette at the right end, an icon like the rest. racket/gui sizes a bitmap button from its
;; own padding; Rackmac's buttons are 30 x 28 canvases drawn through gfx.rkt, take no keyboard focus, and
;; get their tooltip and accessibility label from the view that backs the canvas (`style-button!`).
;;
;; Overflow (docs/UI-DESIGN.md §3, progressive disclosure): the row never makes the window wider than
;; the person made it. The buttons that do not fit, from the end of the row back, go into a More button's
;; menu, as the Office ribbon and Pages fold theirs; the end-aligned items (Command Palette) always show.
;; The panel reports a small minimum width, and refits when its width changes.
(require racket/class racket/gui/base racket/list racket/string
         ffi/unsafe ffi/unsafe/objc ffi/unsafe/atomic 
         "../toolbar.rkt" "../command.rkt" "../hook.rkt" "../platform.rkt" "icons.rkt" "layout.rkt"
         "context-menu.rkt" "definition-menu.rkt" "controls/main.rkt" "controls/popup-pool.rkt")
(provide toolbar-panel% toolbar-hint)

(define (toolbar-hint name)
  (define c (find-command name))
  (define s (command-shortcut name))
  (if c (if s (format "~a (~a)" (command-title c) s) (command-title c)) ""))

;; ---- the buttons' look ---------------------------------------------------------------------------
;; A toolbar button is a toolbar-button-control% (30 x 28, bezel only under the pointer). The tooltip and
;; the accessibility label are set on the NSView behind its canvas on macOS; elsewhere they are absent.
(define button-width toolbar-button-width)
(define item-gap 2)          ; between buttons of one group
(define group-gap 14)        ; between groups
(define (ns-string s) (tell (objc_lookUpClass "NSString") stringWithUTF8String: #:type _string s))
(define (style-button! b tooltip name)
  (when (mac?)
    (with-handlers ([exn:fail? void])
      (define ns (send b get-handle))
      (start-atomic)
      (tellv ns setToolTip: (ns-string tooltip))
      (tellv ns setAccessibilityLabel: (ns-string name))
      (end-atomic)))
  (send b set-label name))

(define toolbar-panel%
  (class horizontal-panel%
    (init-field [mode-getter (lambda () 'text-mode)]
                ;; #f while no document is showing (frame.rkt: the start screen is up)
                [document-getter (lambda () #t)]
                ;; #t while the tab is read-only: the buttons that change the document go
                [read-only-getter (lambda () #f)])
    (super-new [stretchable-height #f] [border grid])
    ;; A row is an inner panel swapped in whole: spacer panes cannot be removed from a panel one by one,
    ;; but a whole panel can be. Each row built is kept, by what it shows (row-key), and swapped in again
    ;; when the same buttons are wanted: every button is a canvas, a native window, and on Windows racket/gui
    ;; never destroys one that is dropped, so a toolbar rebuilt on every switch of tab leaked about 30 USER
    ;; handles a switch (#757). The rows are few: one per Language and width that fits, and per checked state.
    (define row #f)
    (define rows (make-hash))               ; row-key -> (vector row buttons button-items popups shown-checked more-button)
    (define buttons (make-hasheq))          ; toolbar button -> command name
    (define button-items (make-hasheq))     ; button -> its toolbar-item (for Show Definition)
    (define shown-mode #f)
    (define shown-document? 'unset)
    (define shown-signature #f)             ; what the row was built for (ensure-mode! compares)
    (define widths (make-hasheq))           ; command name -> its button's width, measured when built
    (define more-width 0)
    (define more-button #f)
    (define shown-groups '())               ; the groups the row was last built from
    (define shown-limit 0)                  ; how many of the items before the end ones it shows
    (define overflow '())                   ; the toolbar-items in the More menu, in row order
    (define last-width #f)

    (define/public (button-commands)        ; in display order, for tests and overflow
      (if row (for/list ([b (send row get-children)] #:when (hash-ref buttons b #f)) (hash-ref buttons b)) '()))
    (define/public (button-for name)
      (for/first ([(b n) (in-hash buttons)] #:when (eq? n name)) b))
    (define/public (overflow-commands)      ; the commands in the More menu, in row order (tests)
      (map toolbar-item-command overflow))
    (define/public (get-more-button) more-button)
    (define/public (refit-now!) (refit!))      ; tests: the window is never shown, so no size event comes

    ;; `tile` overrides the letter tile a plain command would otherwise get from its own title
    ;; (colliding titles, e.g. "Bold" and "Bulleted List" both start with B, #336/#332), and
    ;; always wins over the command's own #:icon: a command can need a real icon for #:menu
    ;; (icons-test.rkt) while its toolbar button still shows a plain letter, as Bold and Italic
    ;; do (decision #332).
    ;; #333: while a command's #:checked state is on, its button shows #:checked-title and
    ;; #:checked-icon instead (the button's glyph is swapped).
    (define shown-checked (make-hasheq))     ; button -> the checked state its label shows
    (define (icon-name-for c on?) (or (and on? (command-checked-icon c)) (command-icon c)))
    (define (title-for c on?) (or (and on? (command-checked-title c)) (command-title c)))
    (define (glyph-for c on? tile)              ; an icon name, or the letter of a tile: the title is its tooltip
      (cond [tile tile]
            [(let ([n (icon-name-for c on?)]) (and n (icon-name? n) n))]
            [else (substring (command-title c) 0 1)]))

    ;; A toolbar item can name several other commands instead of running one itself (#336's
    ;; Heading button: Heading 1-3, Body Text; Export: Word, PDF): its click opens a popup-menu%
    ;; below the button (ui/context-menu.rkt, the same one the editor's right-click menu uses)
    ;; rather than running `name`, which then serves only as the button's title, hover hint and
    ;; #:when. Picking an item runs its command through run-command/safe, as a plain button
    ;; does, and hands the keyboard back to the document. The menu pops up on the window, below
    ;; the button, as the tab strip's menu does (frame.rkt), once the click has been handled,
    ;; and stays referenced here: `popup-menu` may return while the menu is still up.
    (define popups (make-hasheq))            ; command name -> its popup's command names
    (define shown-popup #f)
    (define/public (popup-for name)          ; a fresh popup-menu% for the button, or #f
      (define entries (hash-ref popups name #f))
      (and entries
           (build-popup-menu
            (list (for/list ([n (in-list entries)] #:when (find-command n))
                    (cons (command-menu-label n)
                          (and (command-enabled? (find-command n))
                               (lambda () (run-command/safe n) (run-hook 'focus-editor)))))))))
    (define (make-button it end?)
      (define name (toolbar-item-command it))
      (define c (find-command name))
      (and c
           (let* ([popup (toolbar-item-items it)]
                  [on? (and (not popup) (command-checked? c))]
                  [b (new toolbar-button-control% [parent row] [glyph (glyph-for c on? (toolbar-item-label it))]
                          [callback (lambda (btn e)
                                      (cond
                                        [popup
                                         (queue-callback
                                          (lambda ()
                                            (define top (send btn get-top-level-window))
                                            (define-values (sx sy) (send btn client->screen 0 (send btn get-height)))
                                            (define-values (x y) (send top screen->client sx sy))
                                            (set! shown-popup (popup-for name))
                                            (popup-menu-at! top shown-popup x y)))]
                                        [else (run-command/safe name) (run-hook 'focus-editor)]))])])
             (style-button! b (toolbar-hint name) (string-trim (title-for c on?) "…"))
             (when popup (hash-set! popups name popup))
             (hash-set! buttons b name)
             (hash-set! button-items b it)
             (hash-set! shown-checked b (cons on? end?))
             b)))

    ;; Rebuild the buttons for `mode` (Language items appear and disappear with it): every button is
    ;; built once to measure it, then the row is built again with only those that fit, if some do not.
    (define/public (rebuild! [mode (mode-getter)] [document? (and (document-getter) #t)])
      (set! shown-mode mode)
      (set! shown-document? document?)
      (set! shown-groups (items-now mode document?))
      (set! shown-signature (signature-of shown-groups))
      (build-row! #f)
      (for ([(b name) (in-hash buttons)])
        (hash-set! widths name (send b min-width)))
      (when (and more-button (zero? more-width))
        (set! more-width (send more-button min-width)))
      (refit! #t))

    ;; The appearance changed: the icons are drawn in the new label colour, so the kept rows go (a few native
    ;; windows per theme change, which is rare; #757) and the row is built again.
    (define/public (restyle!)
      (hash-clear! rows)
      (rebuild!))

    ;; The items before the end-aligned ones, in row order, and the end ones.
    (define (leading-items) (append* (filter (lambda (g) (not (toolbar-item-end? (car g)))) shown-groups)))
    (define (end-items) (append* (filter (lambda (g) (toolbar-item-end? (car g))) shown-groups)))

    ;; The row's width showing the first k leading items (and More, when that is not all of them).
    (define (row-width k)
      (define n (length (leading-items)))
      (define kids                          ; widths of the row's children, in order
        (append
         (for/fold ([acc '()] [group #f] #:result (reverse acc)) ([it (in-list (leading-items))] [i (in-range k)])
           (define w (hash-ref widths (toolbar-item-command it) 0))
           (values (if (and group (not (eq? group (toolbar-item-group it)))) (list* w group-gap acc) (cons w acc))
                   (toolbar-item-group it)))
         (if (< k n) (list group-gap (max more-width 1)) '())
         (if (pair? (end-items)) (cons 0 (map (lambda (it) (hash-ref widths (toolbar-item-command it) 0)) (end-items))) '())))
      (+ (apply + kids) (* item-gap (max 0 (sub1 (length kids)))) (* 2 grid)))

    ;; How many leading items fit in width w: all of them when the panel has no width yet.
    (define (fit-count w)
      (define n (length (leading-items)))
      (if (or (not w) (<= w 1))
          n
          (or (for/first ([k (in-range n -1 -1)] #:when (<= (row-width k) w)) k) 0)))

    ;; Rebuilds the row when the number that fits has changed (or always, with force?).
    (define (refit! [force? #f])
      (define k (fit-count (send this get-width)))
      (when (or force? (not (= k shown-limit)))
        (build-row! k)
        (refresh-enabled!)))

    ;; Builds the row from shown-groups: the first `limit` leading items (#f: all), More with the rest,
    ;; then the end items.
    ;; What a row shows: which items, how many before More, and each button's look and checked state.
    (define (row-key leading k)
      (list k (zero? more-width)
            (for/list ([it (in-list (append leading (end-items)))])
              (define name (toolbar-item-command it))
              (define c (find-command name))
              (define on? (and c (not (toolbar-item-items it)) (command-checked? c) #t))
              (list name (toolbar-item-group it) (and (toolbar-item-mode it) #t) (toolbar-item-end? it)
                    (toolbar-item-items it) on?
                    (and c (glyph-for c on? (toolbar-item-label it))) (and c (title-for c on?)) (toolbar-hint name)))))

    (define (build-row! limit)
      (define leading (leading-items))
      (define k (or limit (length leading)))
      (set! shown-limit k)
      (set! overflow (if (< k (length leading)) (list-tail leading k) '()))
      (define key (row-key leading k))
      (define kept (hash-ref rows key #f))
      (cond
        [kept
         (set! row (vector-ref kept 0))
         (set! buttons (vector-ref kept 1))
         (set! button-items (vector-ref kept 2))
         (set! popups (vector-ref kept 3))
         (set! shown-checked (vector-ref kept 4))
         (set! more-button (vector-ref kept 5))
         (send this change-children (lambda (cs) (list row)))]
        [else
         (set! buttons (make-hasheq))
         (set! button-items (make-hasheq))
         (set! popups (make-hasheq))
         (set! shown-checked (make-hasheq))
         (build-new-row! leading k)
         (hash-set! rows key (vector row buttons button-items popups shown-checked more-button))]))

    (define (build-new-row! leading k)
      (define new-row (new horizontal-panel% [parent this] [style '(deleted)] [spacing item-gap]
                           [alignment '(left center)] [stretchable-height #f]))
      (set! row new-row)
      ;; between groups a fixed gap; before the document's own group (the first with a Language) a
      ;; flexible one, so it sits between the file and edit tools and the palette, as Pages' Insert does
      (for/fold ([group #f] [flexed? #f]) ([it (in-list leading)] [i (in-range k)])
        (define flex? (and group (not flexed?) (toolbar-item-mode it) (not (eq? group (toolbar-item-group it)))))
        (when (and group (not (eq? group (toolbar-item-group it))))
          (new pane% [parent row] [min-width group-gap] [stretchable-width (and flex? #t)]))
        (make-button it #f)
        (values (toolbar-item-group it) (or flexed? flex?)))
      (set! more-button
            (and (or (pair? overflow) (zero? more-width))       ; built once unasked, to measure it
                 (let ([b (make-more-button)])
                   (unless (pair? overflow) (send row delete-child b))
                   b)))
      (when (pair? (end-items))
        (new pane% [parent row] [stretchable-width #t])         ; push to the right
        (for ([it (in-list (end-items))]) (make-button it #t)))
      (send this change-children (lambda (cs) (list new-row))))

    ;; More: a menu of the items that do not fit, each popup item's choices in a group of its own.
    (define (make-more-button)
      (when (pair? overflow) (new pane% [parent row] [min-width group-gap] [stretchable-width #f]))
      (define b
       (new toolbar-button-control% [parent row] [glyph "more"]
           [callback (lambda (btn e)
                       (queue-callback
                        (lambda ()
                          (define top (send btn get-top-level-window))
                          (define-values (sx sy) (send btn client->screen 0 (send btn get-height)))
                          (define-values (x y) (send top screen->client sx sy))
                          (set! shown-popup (more-menu))
                          (popup-menu-at! top shown-popup x y))))]))
      (style-button! b "More tools" "More tools")
      b)
    (define/public (more-menu)
      (build-popup-menu
       (let loop ([its overflow] [plain '()] [acc '()] [group #f])
         (define (flush) (if (pair? plain) (cons (reverse plain) acc) acc))
         (cond
           [(null? its) (reverse (flush))]
           [else
            (define it (car its))
            (define names (filter find-command (or (toolbar-item-items it) (list (toolbar-item-command it)))))
            (cond
              [(toolbar-item-items it) (loop (cdr its) '() (cons names (flush)) #f)]
              [(and group (not (eq? group (toolbar-item-group it))))
               (loop (cdr its) names (flush) (toolbar-item-group it))]
              [else (loop (cdr its) (append (reverse names) plain) acc (toolbar-item-group it))])]))))

    ;; The window may be narrower than every button: the row reports only what it needs with all but
    ;; the first group folded into More, so the toolbar never sets the window's minimum width.
    (define/override (container-size info)
      (define-values (w h) (super container-size info))
      (values (if (pair? shown-groups) (min w (row-width (min 1 (length (leading-items))))) w) h))
    (define/override (on-size w h)
      (super on-size w h)
      (unless (eqv? w last-width)
        (set! last-width w)
        (queue-callback (lambda () (refit!)) #f)))

    ;; The groups for the tab now, and what identifies them: the commands, and each one's look.
    (define (items-now mode document?)
      (toolbar-items-for mode #:document? document? #:read-only? (and document? (read-only-getter) #t)))
    (define (signature-of groups) (map (lambda (g) (map toolbar-item-command g)) groups))

    ;; Rebuilds when what the tab should show has changed: its Language, the start screen, read-only,
    ;; a group's scope (Run where code runs). Cheap when nothing did: the registry is a short list.
    (define/public (ensure-mode! [mode (mode-getter)])
      (define document? (and (document-getter) #t))
      (unless (and (eq? mode shown-mode) (eq? document? shown-document?)
                   (equal? (signature-of (items-now mode document?)) shown-signature))
        (rebuild! mode document?)))

    (define/public (refresh-enabled!)
      (define stale? #f)
      (for ([(b name) (in-hash buttons)])
        (define c (find-command name))
        (define on? (and c (command-enabled? c)))
        (unless (eq? on? (send b is-enabled?)) (send b enable on?))
        (when (and c (command-checked c)
                   (not (eq? (command-checked? c) (car (hash-ref shown-checked b (cons #f #f))))))
          (set! stale? #t)))
      ;; A checked state flipped: rebuild the row rather than relabel in place, because
      ;; the glyph is fixed when a button is made. rebuild!
      ;; records the new states, so this settles in one pass.
      (when stale? (rebuild! shown-mode shown-document?)))

    ;; For tests: the label state a command's button shows (#t checked, #f not, or no button).
    (define/public (button-shows-checked? name)
      (define b (button-for name))
      (and b (car (hash-ref shown-checked b (cons #f #f)))))

    ;; Hover hint: the command and its shortcut in the status bar (there is no tooltip API).
    ;; Hover shows the hint; a right-click offers Remove from Toolbar (written to <config>/toolbar.rkt,
    ;; rackmac/toolbar-file.rkt) and Show Definition, of the command the button runs (what a person
    ;; asking "where is this?" wants), else of the line that put it on the toolbar.
    (define/public (button-menu name [it #f])
      (define m (or (definition-menu (list (cons 'command name)
                                           (cons 'toolbar-item (cons name (and it (toolbar-item-mode it))))))
                    (fresh-popup-menu)))
      (define remove! (toolbar-remove-handler))
      (when remove!
        (new menu-item% [parent m] [label "Remove from Toolbar"]
             [callback (lambda (item e) (remove! name))]))
      (and (pair? (send m get-items)) m))
    (define/override (on-subwindow-event receiver e)
      (define name (hash-ref buttons receiver #f))
      (when (and more-button (eq? receiver more-button))
        (case (send e get-event-type)
          [(enter) (run-hook 'echo "More tools")]
          [(leave) (run-hook 'echo "")]
          [else (void)]))
      (when name
        (case (send e get-event-type)
          [(enter) (run-hook 'echo (toolbar-hint name))]
          [(leave) (run-hook 'echo "")]
          [else (void)]))
      (cond
        [(and name (send e button-down? 'right))
         (define it (hash-ref button-items receiver #f))
         (define-values (sx sy) (send receiver client->screen (send e get-x) (send e get-y)))
         (define-values (x y) (send this screen->client sx sy))
         (define m (button-menu name it))
         (when m ((definition-popup-shower) this m x y))
         #t]
        [else (super on-subwindow-event receiver e)]))))
