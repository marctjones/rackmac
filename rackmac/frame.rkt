#lang racket/base
;; The main window: tab bar, editor canvas, find/replace bar and status bar, plus the
;; menu bar generated from command metadata. Key handling lives in buffer%/input.rkt;
;; menus deliberately carry no shortcuts of their own, so a key never fires twice.
;; A tab whose document has a view of its own (document-view.rkt: a .docx) shows that view in
;; the canvas's place; the view handles its own keys and menus reach it as for any document.
(require racket/class racket/gui/base racket/list racket/string
         "editor.rkt" "command.rkt" "keymap.rkt" "hook.rkt" "theme.rkt" "platform.rkt" "owner.rkt"
         "document-view.rkt" "document-kind.rkt"
         "external-change.rkt" "ui/change-banner.rkt"
         "ui/layout.rkt" "ui/toolbar-panel.rkt" "ui/status-bar.rkt" "ui/context-menu.rkt" "ui/find-bar.rkt")
(provide make-main-frame set-file-drop-handler! show-find-bar! hide-find-bar!
         find! replace-current! replace-all! focus-editor! main-frame main-canvas main-tabs
         set-find-options! main-find-bar tab-strip-style editor-menu-popper set-editor-menu-popper!
         main-toolbar toolbar-shown? set-toolbar-shown! main-status-bar
         menu-for-title menu-item-for refresh-menu-enabled! tab-context-menu-groups
         register-submenu! register-menu-group-scope! register-menu-scope!
         register-start-screen! main-start-panel start-screen-shown? show-start-screen!
         register-sidebar! main-sidebar main-body sidebar-shown? set-sidebar-shown!
         register-right-slot! main-right-slot right-slot-shown? set-right-slot-shown!
         main-document-view main-change-banner
         split-view! close-pane! main-panes)

(define frame #f)
(define (main-frame) frame)
(define (main-canvas) canvas)
(define (main-tabs) tabs)
(define toolbar #f)
(define (main-toolbar) toolbar)

;; The window's rows, top to bottom. Every show/hide goes through here.
(define show-toolbar? #t)
(define show-find? #f)
(define (toolbar-shown?) show-toolbar?)
(define (set-toolbar-shown! on?) (set! show-toolbar? (and on? #t)) (layout-rows!))
(define (layout-rows!)
  (send frame change-children
        (lambda (cs) (append (if show-toolbar? (list toolbar) '())
                             (if (and change-banner show-change-banner?) (list change-banner) '())
                             (list body)
                             (if show-find? (list find-bar) '()) (list status-bar))))
  ;; #273: the middle row is `body`, a horizontal panel: the Library sidebar (when there is one
  ;; and it is shown) beside the document area (the tabs, or the start screen).
  (send body change-children
        (lambda (cs) (append (if (and sidebar show-sidebar?) (list sidebar) '())
                             (list (if show-start-screen? start-panel tabs))
                             (if (right-slot-shown?) (list right-slot) '())))))

;; ---- Library sidebar (#273 lib-sidebar) -------------------------------------
;; Built by rackmac/library/sidebar.rkt through `register-sidebar!` (a builder, like the start
;; screen's): frame.rkt only places it left of the document area and shows or hides it. The
;; builder returns the panel and whether it starts shown (the persisted setting lives there).
(define body #f)
(define (main-body) body)
(define sidebar #f)
(define (main-sidebar) sidebar)
(define sidebar-builder #f)
(define (register-sidebar! builder) (set! sidebar-builder builder))
(define show-sidebar? #f)
(define (sidebar-shown?) (and sidebar show-sidebar?))
(define (set-sidebar-shown! on?)
  (set! show-sidebar? (and on? #t))
  (when frame
    (layout-rows!)
    (send start-panel refresh)))   ; the start screen lists Recent only while the sidebar is hidden

;; ---- right-hand slot (DESIGN.md §1, Shared foundations item 6) ----------------
;; Built by rackmac/panels.rkt through `register-right-slot!`, the same way as the sidebar (the
;; builder returns the panel and whether it starts shown): frame.rkt only places it right of the
;; document area and shows or hides it. What it holds (registered panels: comments today, the
;; assistant later) is decided there.
(define right-slot #f)
(define (main-right-slot) right-slot)
(define right-slot-builder #f)
(define (register-right-slot! builder) (set! right-slot-builder builder))
(define show-right-slot? #f)
(define (right-slot-shown?) (and right-slot show-right-slot? #t))
(define (set-right-slot-shown! on?)
  (set! show-right-slot? (and on? #t))
  (when frame (layout-rows!)))
(define menu-bar #f)
;; #80: the row that says the current document's file changed, was deleted or renamed.
(define change-banner #f)
(define (main-change-banner) change-banner)
(define show-change-banner? #f)
(define (refresh-change-banner!)
  (when (and frame change-banner)
    (define b (current-buffer))
    (define on? (and (not (placeholder-buffer? b)) (send change-banner show-for! b)))
    (unless (eq? on? show-change-banner?)
      (set! show-change-banner? on?)
      (layout-rows!))
    (refresh-tabs!)))
;; What each button does; Compare and the two Save buttons are ordinary commands.
(define (change-banner-action! b act)
  (case act
    [(reload) (reload-from-disk! b)]
    [(keep-mine) (keep-mine! b)]
    [(follow-rename) (follow-rename! b)]
    [(compare) (run-command/safe 'compare-with-disk)]
    [(save) (run-command/safe 'save)]
    [(save-as) (run-command/safe 'save-as)])
  (refresh-change-banner!)
  (focus-editor!))
(define tabs #f)
(define canvas #f)
(define status-bar #f)
(define (main-status-bar) status-bar)
(define find-bar #f)
(define (main-find-bar) find-bar)
(define tab-buffers '())
(define syncing? #f)

;; With the start screen showing, focus goes to its default control (its own New Note button)
;; instead of the hidden canvas -- otherwise every shortcut (⌘N, ⌘O, ⌘,...) would need a click
;; first, since key events dispatch through the focused editor canvas (see the header comment)
;; and a detached canvas never receives them.
(define (focus-editor!)
  (cond [(and show-start-screen? start-panel) (send start-panel focus-default!)]
        [shown-view (send (current-document) take-focus!)]
        [canvas (send canvas focus)]))

;; The fallback when no feature module has called register-start-screen! (isolated tests that
;; require frame.rkt alone): a plain panel with the same focus-default! contract the real one
;; (rackmac/library/start-screen.rkt) provides.
(define trivial-start-panel%
  (class vertical-panel% (super-new) (define/public (focus-default!) (send this focus))))

;; ---- start screen (#277 start-view) ---------------------------------------
;; A painted surface that takes the tabs/canvas's spot when there is no document open, built by
;; rackmac/library/start-screen.rkt (which owns New Note/Add Folder/Recent/Get Started --
;; frame.rkt only decides when to show it). `register-start-screen!` is called once,
;; like register-submenu!, but a builder rather than a registry: there is exactly one start
;; screen. A test that never requires that module gets an empty placeholder instead, so
;; existing frame tests are unaffected.
(define start-panel #f)
(define (main-start-panel) start-panel)
(define start-screen-builder #f)
(define (register-start-screen! builder) (set! start-screen-builder builder))

(define show-start-screen? #f)
;; Set by the `show-start-screen` command below; stays #t (even with documents open) until a
;; document actually becomes current again, per document -- see the current-buffer-changed
;; handler in make-main-frame, the only place that clears it.
(define forced-start-screen? #f)
(define (start-screen-shown?) show-start-screen?)

;; Called from a command (rackmac/library/start-screen.rkt's `show-start-screen`) to bring the
;; screen back on demand. Sets the flags directly rather than going through
;; recompute-start-screen! below, which would see the still-current real document and
;; immediately clear the force.
(define (show-start-screen!)
  (when frame
    (set! forced-start-screen? #t)
    (set! show-start-screen? #t)
    (layout-rows!)
    (start-screen-chrome!)
    (rebuild-menus!)         ; the menus follow what is showing: with no document, Format goes
    (run-hook 'focus-editor)))

;; Recomputes visibility from the current flags; called on 'buffers-changed (so the screen
;; comes back once the last document closes) and, after clearing the force, on
;; 'current-buffer-changed (so it leaves once a document opens). The focus-editor hook runs
;; last, after every other current-buffer-changed handler (including the one that focuses the
;; canvas unconditionally), so this always has the final say on where focus actually lands.
(define (recompute-start-screen!)
  (when frame
    (set! show-start-screen? (or forced-start-screen? (no-document-open?)))
    (layout-rows!)
    (start-screen-chrome!)
    (rebuild-menus!)
    (run-hook 'focus-editor)))

;; The toolbar and status bar follow the start screen: with it showing there is no document to
;; act on, so the toolbar leaves off document tools and the status bar its document segments
;; (both read `show-start-screen?` through the getters make-main-frame gives them).
(define (start-screen-chrome!)
  (when toolbar (send toolbar ensure-mode!))
  (when status-bar (send status-bar refresh)))

;; ---- window --------------------------------------------------------------

;; The tab strip's styles: close boxes, drag to reorder, a "+" button, same look on both OSes.
(define tab-strip-style '(no-border flat-portable can-reorder can-close new-button))

;; RM-071: Close, Close Others, Close Tabs to the Right, Copy Path, Reveal in Finder/Explorer.
;; All are ordinary commands that act on (current-buffer); the tab strip makes the
;; right-clicked tab current first, the same way on-close-request already does above.
(define (tab-context-menu-groups)
  (list '(close-tab close-other-tabs close-tabs-to-right) '(copy-tab-path reveal-in-file-manager)))

;; The tab strip: a tab's close box closes that document (asking to save), "+" makes a new
;; one, and dragging reorders the documents.
(define document-tabs%
  (class tab-panel%
    (super-new)
    (define/override (on-close-request i)
      (when (< i (length tab-buffers))
        (set-current-buffer! (list-ref tab-buffers i))
        (run-command/safe 'close-tab)))
    (define/override (on-new-request) (run-command/safe 'new-note))   ; #276: "+" makes a note
    ;; `former` lists, for each tab position after the drag, the position it had before.
    (define/augment (on-reorder former)
      (set-tab-order! (for/list ([i (in-list former)]) (list-ref tab-buffers i))))
    ;; Right-click (Ctrl-click on macOS) opens the tab context menu. tab-panel% has no
    ;; per-tab hit test exposed to Racket (the flat-portable strip's own hit-testing is
    ;; native code, not in gui-lib's mrpanel.rkt), and on-subwindow-event runs before the
    ;; click can change which tab is selected, so this necessarily uses the tab selected
    ;; when the click arrives; right-clicking a tab other than the active one is a known
    ;; limitation (issue #71). `receiver` is only ever `this` for a click on the strip
    ;; itself, never on the editor canvas nested below it, so no extra guard is needed for
    ;; that.
    (define/override (on-subwindow-event receiver e)
      (when (and (eq? receiver this) (context-click-event? e))
        (define i (send this get-selection))
        (when (and i (< i (length tab-buffers)))
          (set-current-buffer! (list-ref tab-buffers i))
          (define menu (build-popup-menu (tab-context-menu-groups)))
          (send this popup-menu menu (send e get-x) (send e get-y))))
      (super on-subwindow-event receiver e))))

;; The link-on-drop hook (#411): (buffer path position) -> boolean. Set from rackmac/library/, which
;; this module cannot require.
(define file-drop-handler #f)
(define (set-file-drop-handler! f) (set! file-drop-handler f))

;; Where the pointer is over the editor canvas, as a position in its document; #f off the canvas.
(define (drop-position)
  (define ed (send canvas get-editor))
  (define-values (mx my) (get-current-mouse-state*))
  (and ed mx
       (let-values ([(cx cy) (send canvas screen->client mx my)]
                    [(cw ch) (send canvas get-client-size)])
         (and (<= 0 cx cw) (<= 0 cy ch) (send canvas is-shown?)
              (let-values ([(ex ey) (send canvas dc-location-to-editor-location cx cy)])
                (send ed find-position ex ey))))))
(define (get-current-mouse-state*)
  (define-values (p mods) (get-current-mouse-state))
  (if p (values (send p get-x) (send p get-y)) (values #f #f)))

(define main-frame%
  (class frame%
    (super-new)
    (send this accept-drop-files #t)
    ;; Closing goes through the `quit` command so unsaved buffers are handled in one place.
    (define/augment (can-close?) (run-command/safe 'quit) #f)
    ;; #411: a file dropped on the open note's editor canvas may become a link there instead (the
    ;; handler, registered by rackmac/library/drop-link.rkt, returns #t when it inserted one);
    ;; anywhere else -- the tabs, the start screen -- it opens, as ever.
    (define/override (on-drop-file path)
      (unless (and file-drop-handler canvas (not (no-document-open?))
                   (let-values ([(pos) (drop-position)])
                     (and pos (file-drop-handler (current-buffer) path pos))))
        (set-current-buffer! (open-file! path))))
    ;; #254: the system appearance may have changed while we were in the background.
    (define/override (on-activate on?)
      (super on-activate on?)
      (when on? (run-hook 'window-activated)))))

;; RM-056/057/058: right-click (Ctrl-click on macOS) builds a popup-menu% from the context
;; registry for the editor's current Language, moving the caret and selecting the word
;; under the pointer first when the click lands outside the current selection. This
;; intercepts the event itself (no `super`) so text%'s own click handling never collapses
;; the selection before the check above runs.
;; How the editor's right-click menu is shown: (canvas menu x y) -> any. Tests replace it, so
;; nothing pops up in them. A plain variable, as text-engine/view.rkt's context handler is.
(define popper (lambda (canvas menu x y) (send canvas popup-menu menu x y)))
(define (editor-menu-popper) popper)
(define (set-editor-menu-popper! f) (set! popper f))

(define context-canvas%
  (class editor-canvas%
    (super-new)
    (define/override (on-focus on?) (super on-focus on?) (run-hook 'keyboard-focus-changed))
    ;; Prose documents sit centered at their measure, like a page (docs/UI-DESIGN.md 1.4):
    ;; the insets grow with the window instead of every paragraph getting margins. Code
    ;; documents keep the normal insets, and so does a document whose `center-measure` local
    ;; is #f (the Markdown Source view, md-view.rkt: wrapped at its measure, not centered).
    (define/public (fit-measure!)
      (define ed (send this get-editor))
      (define measure (and ed (send ed auto-wrap) (send ed local-ref 'center-measure #t)
                           (send ed measure-width)))
      (define-values (cw ch) (send this get-client-size))
      (define x (lead-inset cw measure 0))
      (define y (if measure prose-inset-y editor-inset-y))
      (unless (= x (send this horizontal-inset)) (send this horizontal-inset x))
      (unless (= y (send this vertical-inset)) (send this vertical-inset y)))
    (define/override (on-size w h) (super on-size w h) (fit-measure!))
    (define/override (on-event ev)
      (define ed (send this get-editor))
      (cond
        [(and ed (context-click-event? ev))
         (send ed context-click! (send ev get-x) (send ev get-y))
         ;; Popped up after this event is handled, not inside it: popped up from inside the
         ;; right-click's own on-event, macOS tracked the menu but never showed it (found live,
         ;; 2026-12-13, here and on the engine's view).
         (define-values (x y) (values (send ev get-x) (send ev get-y)))
         (define menu (build-popup-menu (editor-menu-groups (send ed get-mode) ed)))
         (queue-callback (lambda () ((editor-menu-popper) this menu x y)) #f)]
        [else (super on-event ev)]))))

(define (make-main-frame)
  (set! frame (new main-frame% [label "Rackmac"] [width 1100] [height 760]))
  (set-ui-parent! frame)
  (set! menu-bar (new menu-bar% [parent frame]))
  (set-start-screen-probe! (lambda () show-start-screen?))   ; document-kind.rkt: the start screen is not a document
  (set! toolbar (new toolbar-panel% [parent frame] [mode-getter (lambda () (send (current-buffer) get-mode))]
                     [document-getter (lambda () (not show-start-screen?))]
                     [read-only-getter document-read-only?]))
  ;; Browser-style document tabs: close boxes, drag to reorder, and a "+" button, drawn the
  ;; same way on macOS and Windows ('flat-portable).
  (set! change-banner (new change-banner% [parent frame] [on-action change-banner-action!]))
  (send frame change-children (lambda (cs) (remq change-banner cs)))   ; hidden until a file changes
  (set! body (new horizontal-panel% [parent frame] [spacing 0] [border 0]))
  (set! tabs (new document-tabs% [parent body] [choices '("untitled")]
                  [style tab-strip-style]
                  [callback (lambda (tp e)
                              (unless syncing?
                                (define i (send tp get-selection))
                                (when (and i (< i (length tab-buffers)))
                                  (set-current-buffer! (list-ref tab-buffers i)))))]))
  (set! canvas (new context-canvas% [parent tabs] [style '(auto-hscroll)]
                    [horizontal-inset editor-inset-x] [vertical-inset editor-inset-y]))
  (set! find-bar (new find-bar% [parent frame] [on-close (lambda () (hide-find-bar!))]))
  (send frame change-children (lambda (cs) (remq find-bar cs)))   ; hidden until Find
  (set! start-panel (if start-screen-builder (start-screen-builder body)
                        (new trivial-start-panel% [parent body])))     ; no start-screen module loaded
  (when sidebar-builder
    (define-values (panel shown?) (sidebar-builder body))
    (set! sidebar panel)
    (set! show-sidebar? (and shown? #t)))
  (when right-slot-builder
    (define-values (panel shown?) (right-slot-builder body))
    (set! right-slot panel)
    (set! show-right-slot? (and shown? #t)))
  (build-status-bar!)

  (add-hook! 'buffers-changed refresh-tabs!)
  (add-hook! 'buffers-changed release-closed-views!)
  (add-hook! 'buffers-changed recompute-start-screen!)
  (add-hook! 'current-buffer-changed
             (lambda (b)
               (when (and (send b is-shown?) (not (placeholder-buffer? b))) (set! forced-start-screen? #f))
               (recompute-start-screen!)))
  (add-hook! 'external-change-changed (lambda (b) (refresh-change-banner!)))
  (add-hook! 'current-buffer-changed (lambda (b) (refresh-change-banner!)))
  (add-hook! 'buffer-modified-changed (lambda (b) (refresh-tabs!) (send status-bar refresh)))
  (add-hook! 'current-buffer-changed (lambda (b) (show-buffer! b) (refresh-tabs!) (send status-bar refresh)))
  (add-hook! 'status-changed (lambda () (send status-bar refresh)))
  (add-hook! 'mode-changed (lambda (b) (send canvas fit-measure!) (send status-bar refresh)))
  (add-hook! 'markdown-view-changed (lambda (b) (send canvas fit-measure!) (send status-bar refresh)))   ; #269
  (add-hook! 'status-segments-changed (lambda () (send status-bar refresh)))
  ;; An edit that leaves the caret where it was (e.g. Replace All at position 0) fires
  ;; 'text-changed but not 'status-changed; the word count still needs a repaint.
  (add-hook! 'text-changed (lambda (b) (send status-bar refresh)))
  (add-hook! 'echo (lambda (s) (send status-bar set-message! s) (send status-bar refresh)))
  (add-hook! 'command-registered (lambda (n) (rebuild-menus!)))
  ;; #335: a top menu can come and go with the current document's Language ("Format" for
  ;; prose); rebuilding on every switch is what a mode-scoped menu costs, same as the toolbar. The
  ;; start screen coming or going rebuilds too (recompute-start-screen!, hooked above, which runs on
  ;; every switch of tab). Which items are lit is not decided here but each time a menu opens
  ;; (demand-callback), so only the shape of the bar -- its menus and kind-scoped groups -- needs
  ;; these hooks. A toggle that changes the kind's view (Formatted/Source, Reading/Structure/JSON)
  ;; or a tab turning read-only runs one of them, or a command (after-command); a window coming back
  ;; to the front checks too, in case a file changed under it. Focus moving into a list changes no
  ;; shape (Save, Copy and Find are re-asked at the next open), so it has no hook.
  (add-hook! 'mode-changed (lambda (b) (when (eq? b (current-buffer)) (rebuild-menus!))))
  (for ([h '(after-command markdown-view-changed read-only-changed window-activated)])
    (add-hook! h (lambda _ (refresh-menu-shape!))))
  (add-hook! 'focus-editor focus-editor!)
  (add-hook! 'theme-changed
             (lambda () (send canvas set-canvas-background (canvas-background))
                        (send canvas fit-measure!)          ; zoom changes the measure
                        (send canvas refresh)
                        (send status-bar refresh)))

  (add-hook! 'toolbar-changed (lambda () (send toolbar rebuild!)))
  ;; the toolbar's icons are drawn in the label colour of the appearance they were made in
  (add-hook! 'theme-changed (lambda () (send toolbar rebuild!)))
  ;; The toolbar follows the tab as the menus do (docs/UI-DESIGN.md §2.10.1), at the same moments: a
  ;; view toggle or a command (after-command), a tab turning read-only, the window coming back; and its
  ;; buttons are re-asked when the keyboard moves between the document and a list.
  (for ([h '(after-command markdown-view-changed read-only-changed window-activated)])
    (add-hook! h (lambda _ (send toolbar ensure-mode!))))
  (add-hook! 'keyboard-focus-changed (lambda _ (send toolbar refresh-enabled!)))
  (add-hook! 'current-buffer-changed (lambda (b) (send toolbar ensure-mode! (send b get-mode))))
  (add-hook! 'mode-changed (lambda (b) (when (eq? b (current-buffer)) (send toolbar ensure-mode! (send b get-mode)))))
  (for ([h '(after-command status-changed buffer-modified-changed current-buffer-changed
            read-only-changed markdown-view-changed window-activated)])
    (add-hook! h (lambda _ (send toolbar refresh-enabled!))))

  (send toolbar rebuild!)
  (refresh-tabs!)
  (show-buffer! (current-buffer))
  (recompute-start-screen!)
  (rebuild-menus!)
  frame)

(define (show-buffer! b)
  ;; PROBE (wave 3, K): a tab is no editor; the canvas shows only the start screen's background
  (define doc (buffer-document b))
  (define view (and (is-a? doc document-view<%>) (view-for! b doc)))
  (set! shown-view view)
  (define split (hash-ref splits doc #f))
  (send tabs change-children (lambda (cs) (list (or (and split (car split)) view canvas))))
  (update-title!)
  (cond [view (send doc take-focus!)]
        [else (send canvas fit-measure!)
              (send canvas set-canvas-background (canvas-background))
              (send canvas focus)]))

;; ---- document views -----------------------------------------------------------
;; One view per document, made the first time its tab shows and kept while the tab is open (a
;; native view is costly to rebuild on every tab switch); released when the tab closes, since
;; hiding frees nothing native (docs/spikes/docx-view.md, item 7).
(define views (make-hasheq))          ; document -> (cons buffer view)
(define shown-view #f)
(define (main-document-view) shown-view)
(define (view-for! b doc)
  (cdr (or (hash-ref views doc #f)
           (let ([v (cons b (send doc make-view tabs))])
             (hash-set! views doc v)
             v))))
(define (release-closed-views!)
  (define open (all-buffers))
  (for ([(doc b+v) (in-hash (hash-copy views))])
    (unless (and (memq (car b+v) open) (eq? (buffer-document (car b+v)) doc))
      (hash-remove! views doc)
      (define was-shown? (eq? shown-view (cdr b+v)))
      (define split (hash-ref splits doc #f))
      (hash-remove! splits doc)
      (send tabs change-children (lambda (cs) (remq (cdr b+v) (if split (remq (car split) cs) cs))))
      (send doc release-view!)
      ;; a reloaded tab has a new document: show its view in place of the old one
      (when was-shown? (set! shown-view #f) (show-buffer! (current-buffer))))))

;; ---- splits (E2, TEXT-ENGINE-DESIGN §5.1) --------------------------------------
;; View > Split shows the current document twice, one pane above the other, in a panel that takes
;; the view's place; each pane is a view of the same document, with its own caret, selection,
;; scroll and Formatted or Source (the document keeps which is active: the one last clicked, typed
;; in or focused, text-engine/document.rkt). View > Close Pane closes the focused pane and leaves
;; the other. The tab strip shows the document once. Only a document that keeps several views
;; splits (the engine's); a Docling page is refused, its edit guard and Backspace handler being
;; made for one view. splits: document -> (cons panel second-view), the first view staying the
;; one `views` holds until it is closed.
(define splits (make-hasheq))
(define (splittable-document? [doc (current-document)])
  (and (not show-start-screen?) (not (no-document-open?))
       (object? doc) (object-method-arity-includes? doc 'set-active-view! 1)
       (object-method-arity-includes? doc 'release-one-view! 1)))
(define (current-split) (hash-ref splits (current-document) #f))
;; The views the window shows for the current document, top to bottom: one, or two when split.
(define (main-panes)
  (define split (current-split))
  (cond [split (send (car split) get-children)]
        [shown-view (list shown-view)]
        [else '()]))

(define (split-view!)
  (define b (current-buffer))
  (define doc (buffer-document b))
  (cond
    [(docling-page? b) (message "A Docling page can't be split.")]
    [(or (not (splittable-document? doc)) (hash-ref splits doc #f) (not shown-view)) (void)]
    [else
     (define v1 shown-view)
     (define box (new vertical-panel% [parent tabs] [spacing 2] [border 0]))
     (send v1 reparent box)
     (define v2 (send doc make-view box))
     (hash-set! splits doc (cons box v2))
     (send tabs change-children (lambda (cs) (list box)))
     (send doc take-focus!)                   ; reparented, the focused pane keeps the keyboard
     (run-hook 'status-changed)]))

;; Closes the focused pane (the document's active view); the other stays, with its own caret.
(define (close-pane!)
  (define b (current-buffer))
  (define doc (buffer-document b))
  (define split (hash-ref splits doc #f))
  (cond
    [(not split) (void)]
    [(send doc in-edit-group?) (message "A pane can't be closed while an edit is under way.")]
    [else
     (define box (car split))
     (define closing (send doc current-view))
     (define keep (for/first ([v (in-list (send box get-children))] #:unless (eq? v closing)) v))
     (send doc release-one-view! closing)
     (hash-remove! splits doc)
     (send keep reparent tabs)
     (hash-set! views doc (cons b keep))
     (set! shown-view keep)
     (send tabs change-children (lambda (cs) (list keep)))
     (send doc take-focus!)
     (run-hook 'status-changed)]))

(define-command (split-view)
  #:when (lambda () (and (splittable-document?) (not (current-split))))
  #:icon "duplicate"
  #:aliases ("split window" "split pane" "two panes")
  #:help "Show this document twice, one pane above the other, each with its own place in it."
  #:title "Split" #:menu "View" #:menu-order 35
  (split-view!))

(define-command (close-pane)
  #:when (lambda () (and (current-split) (not (send (current-document) in-edit-group?))))
  #:icon "close"
  #:aliases ("unsplit" "remove split")
  #:help "Close the pane you are in and keep the other."
  #:title "Close Pane" #:menu "View" #:menu-order 36
  (close-pane!))

(define (tab-label b)
  (define note (buffer-disk-note b))   ; "deleted"/"renamed": the file is not where it was (#81)
  (string-append (if (send b is-modified?) "• " "") (send b get-name) (if note (format " (~a)" note) "")))

(define (refresh-tabs!)
  (when tabs
    (define bs (visible-buffers))
    (set! tab-buffers bs)
    (set! syncing? #t)
    (send tabs set (map tab-label bs))
    (define i (index-of bs (current-buffer)))
    (when i (send tabs set-selection i))
    (set! syncing? #f)
    (update-title!)))

(define (update-title!)
  (when frame
    (define b (current-buffer))
    (send frame set-label
          (if (placeholder-buffer? b)
              "Rackmac"
              (format "~a~a — Rackmac" (if (send b is-modified?) "• " "") (send b get-name))))))

;; ---- status bar ----------------------------------------------------------
;; The widget itself lives in ui/status-bar.rkt (pure layout and drawing, so it can be
;; tested on a bitmap-dc%); this just makes one and wires the hooks above.

(define (build-status-bar!)
  (set! status-bar (new status-bar% [parent frame] [document-getter (lambda () (not show-start-screen?))])))

;; ---- menus (generated from command metadata) -----------------------------

;; "Format" (#335, docs/UI-DESIGN.md §2.3) sits between Edit and View, but only while it would
;; hold something usable: unlike the other fixed menus, every one of its commands is
;; `#:when`-scoped to prose documents, so `title-applies?` below drops it for a Racket document.
;; "Paragraph" is the Docling Language's (lang-docling.rkt): title-applies? hides it in every other document.
(define menu-titles '("File" "Edit" "Format" "Paragraph" "Table" "View" "Tools" "Help"))
;; docs/UI-DESIGN.md §2.10, rule 1: these are always on the bar, whatever the tab; an item that does
;; not apply is dimmed, never removed. Every other title (Format, Paragraph, an extension's) belongs
;; to a kind of document and is on the bar only while it would hold something usable.
(define always-menus '("File" "Edit" "View" "Tools" "Help"))

;; A group inside an always-present menu that belongs to one kind of document (a .docx's Track
;; Changes in Review, say) is hidden, separator included, while `applies?` is false. A group is the
;; tens digit of #:menu-order. Without a scope a group is always there, with its items dimmed or
;; lit by their #:when. Undoable, like every registry here, so an extension's group leaves with it.
(define group-scopes (make-hash))     ; (cons title group) -> thunk
(define (register-menu-group-scope! title group applies?)
  (define key (cons title group))
  (define old (hash-ref group-scopes key #f))
  (hash-set! group-scopes key applies?)
  (register-undo! 'menu-group-scope
                  (lambda ()
                    (if old (hash-set! group-scopes key old) (hash-remove! group-scopes key))
                    (rebuild-menus!)))
  (rebuild-menus!))

;; A whole top menu that belongs to a kind of document: on the bar while `applies?` is true, even
;; when every item is dimmed (a read-only note keeps its Format menu), and off it otherwise. A menu
;; with no scope is on the bar while any of its items is usable (Paragraph, an extension's menu).
(define menu-scopes (make-hash))      ; title -> thunk
(define (register-menu-scope! title applies?)
  (define old (hash-ref menu-scopes title #f))
  (hash-set! menu-scopes title applies?)
  (register-undo! 'menu-scope
                  (lambda ()
                    (if old (hash-set! menu-scopes title old) (hash-remove! menu-scopes title))
                    (rebuild-menus!)))
  (rebuild-menus!))
(define (group-applies? title group)
  (define applies? (hash-ref group-scopes (cons title group) #f))
  (or (not applies?) (and (applies?) #t)))

;; What decides the shape of the bar, for refresh-menu-shape!: the tab's kind and view, whether it is
;; read-only, and where each kind-scoped group stands.
(define (menu-shape)
  (list (kind-signature)
        (for/list ([t (in-list (sort (hash-keys menu-scopes) string<?))]) (list t (and ((hash-ref menu-scopes t)) #t)))
        (for/list ([k (in-list (sort (hash-keys group-scopes) string<? #:key (lambda (k) (format "~a/~a" (car k) (cdr k)))))])
          (list k (group-applies? (car k) (cdr k))))))
(define built-shape #f)
(define (refresh-menu-shape!)
  (when (and menu-bar (not (equal? (menu-shape) built-shape)))
    (rebuild-menus!)))

;; RM-065: menu items enable and disable from #:when. menu% has no per-item enabled hook,
;; so each top menu's demand-callback (run right before it opens) walks its own items and
;; sets them from command-enabled?. menu-item-for and menu-for-title let tests trigger that
;; the same way the GUI does: (send (menu-for-title "Edit") on-demand), then is-enabled?.
(define menu-items (make-hasheq))     ; command name -> menu-item%
(define menu-objects (make-hash))     ; title string -> menu% (top-level menus AND submenus)
(define (menu-item-for name) (hash-ref menu-items name #f))
(define (menu-for-title title) (hash-ref menu-objects title #f))

(define (refresh-menu-enabled!)
  (for ([(name item) (in-hash menu-items)])
    (define c (find-command name))
    (send item enable (and c (command-enabled? c)))
    (when (and c (command-checked c) (is-a? item checkable-menu-item%))   ; #333
      (send item check (command-checked? c)))))

;; A submenu (File > Open Recent, #275) is a menu item that opens a nested menu% instead of
;; running a command. `populate!` is called with that menu% right before it opens (its own
;; demand-callback, same mechanism as the top-level menus above) and is expected to add its
;; items fresh each time -- "rebuilt from the store on demand" -- so it is never built once and
;; left stale. Registered once by the feature that owns it (e.g. rackmac/library/open-recent.rkt)
;; and, like every other registry here, undoable so an extension's own submenu unloads with it.
(struct submenu-spec (title parent order populate! eager?))
(define submenus (make-hash))         ; title -> submenu-spec

;; eager?: also fill it when the menu bar is built, so it is never empty when reached without its demand
;; callback (Accessibility, VoiceOver, a script), as View > Editor Theme was. Only for a populate! that is
;; quick and has no side effects: New from Template's seeds the templates folder, so it stays on demand.
(define (register-submenu! title #:menu parent #:menu-order order #:eager? [eager? #f] populate!)
  (define old (hash-ref submenus title #f))
  (hash-set! submenus title (submenu-spec title parent order populate! eager?))
  (register-undo! 'submenu
                  (lambda ()
                    (if old (hash-set! submenus title old) (hash-remove! submenus title))
                    (rebuild-menus!)))
  (rebuild-menus!))

(define (populate-submenu! m spec)
  (for ([i (send m get-items)]) (send i delete))
  ((submenu-spec-populate! spec) m))

;; A row is either a command% (from the ordinary command registry) or a submenu-spec; both
;; carry a menu-order, so the two interleave and group into separators exactly the same way.
(define (row-order r) (if (command? r) (command-menu-order r) (submenu-spec-order r)))

;; File, Edit, View, Tools and Help are always on the bar (always-menus above). Any other top menu
;; shows only while it would hold something usable now: at least one command whose #:when passes
;; (or none at all, since a menu with no #:when is always usable), or a submenu (which has no #:when
;; of its own -- its contents decide their own state when it opens). That is how "Format"
;; (menu-titles above) disappears for a document that is not prose, and "Paragraph" for one that is
;; not a Docling page.
(define (title-applies? title with-menu)
  (or (and (member title always-menus) #t) (kind-menu-applies? title with-menu)))
(define (kind-menu-applies? title with-menu)
  (define scope (hash-ref menu-scopes title #f))
  (if scope
      (and (scope) #t)
      (any-command-usable? title with-menu)))
(define (any-command-usable? title with-menu)
  (define cmds (filter (lambda (c) (equal? (command-menu c) title)) with-menu))
  (define subs (filter (lambda (s) (equal? (submenu-spec-parent s) title)) (hash-values submenus)))
  (or (pair? subs) (for/or ([c (in-list cmds)]) (command-enabled? c))))

(define (rebuild-menus!)
  (when menu-bar
    (set! built-shape (menu-shape))
    (for ([m (send menu-bar get-items)]) (send m delete))
    (hash-clear! menu-items)
    (hash-clear! menu-objects)
    (define with-menu (filter command-menu (all-commands)))
    (define sub-parents (map submenu-spec-parent (hash-values submenus)))
    (define known (append menu-titles
                          (remove-duplicates
                           (filter (lambda (t) (not (member t menu-titles)))
                                   (append (map command-menu with-menu) sub-parents)))))
    (define titles (filter (lambda (t) (title-applies? t with-menu)) known))
    (for ([title (in-list titles)])
      (define cmds (filter (lambda (c) (equal? (command-menu c) title)) with-menu))
      (define subs (filter (lambda (s) (equal? (submenu-spec-parent s) title)) (hash-values submenus)))
      (define rows (sort (filter (lambda (r) (group-applies? title (quotient (row-order r) 10)))
                                 (append cmds subs))
                         < #:key row-order))
      (unless (null? rows)
        (define m (new menu% [label title] [parent menu-bar]
                       [demand-callback (lambda (menu) (refresh-menu-enabled!))]))
        (hash-set! menu-objects title m)
        (for/fold ([prev #f]) ([r (in-list rows)])
          (define group (quotient (row-order r) 10))
          (when (and prev (not (= group prev))) (new separator-menu-item% [parent m]))
          (cond
            [(command? r)
             ;; A command with an on/off state (#:checked, #333) gets a checkable item.
             (define item (new (if (command-checked r) checkable-menu-item% menu-item%)
                               [label (command-menu-label (command-name r))] [parent m]
                               [callback (lambda (i e) (run-command/safe (command-name r)))]))
             (hash-set! menu-items (command-name r) item)]
            [else
             (define sm (new menu% [label (submenu-spec-title r)] [parent m]
                             [demand-callback (lambda (menu) (populate-submenu! menu r))]))
             (when (submenu-spec-eager? r) (populate-submenu! sm r))   ; see register-submenu!
             (hash-set! menu-objects (submenu-spec-title r) sm)])
          group)))))

;; ---- find / replace bar ----------------------------------------------------------
;; The widget and its matching logic live in ui/find-bar.rkt and the pure search.rkt (moved
;; out per docs/UI-DESIGN.md section 5.2); these delegate so callers (commands.rkt, tests)
;; keep using the same names.

(define (show-find-bar! [replace? #f])
  (send find-bar show! replace?)
  (set! show-find? #t)
  (layout-rows!))

(define (hide-find-bar!)
  (when find-bar (send find-bar hide!))   ; clears the highlight-all wash (#109)
  (set! show-find? #f)
  (layout-rows!)
  (run-hook 'focus-editor))

(define (find! dir #:from-start? [from-start? #f]) (send find-bar find! dir #:from-start? from-start?))
(define (replace-current!) (send find-bar replace-current!))
(define (replace-all!) (send find-bar replace-all!))

;; Set what the find bar searches for without the UI (tests, and recorded actions later).
(define (set-find-options! query #:replace [replacement #f] #:match-case? [case? #f]
                            #:whole-word? [word? #f] #:regex? [regex? #f] #:in-selection? [in-selection? #f])
  (send find-bar set-options! query replacement case? word? regex? in-selection?))
