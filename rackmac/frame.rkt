#lang racket/base
;; The main window: tab bar, the current document's view, the bars features register above and below
;; it (register-bar!: Find's, the file-change banner) and the status bar, plus the
;; menu bar generated from command metadata. Key handling lives in input.rkt; menus deliberately
;; carry no shortcuts of their own, so a key never fires twice. Every tab's document has a view of its
;; own (document-view.rkt), shown in the tab panel; the view handles its own keys and menus reach it
;; as for any document. A blank canvas stands in only when there is none.
(require racket/class racket/gui/base racket/list racket/string
         "editor.rkt" "command.rkt" "keymap.rkt" "hook.rkt" "menu-registry.rkt" "menu-model.rkt" "theme.rkt" "platform.rkt" "owner.rkt"
         "document-view.rkt" "document-kind.rkt" (only-in "input.rkt" dispatch-key-event)
         (only-in "saving.rkt" confirm-close-buffer? quit-app!)
         "ui/layout.rkt" "ui/toolbar-panel.rkt" "ui/status-bar.rkt" "ui/context-menu.rkt")
(provide make-main-frame set-file-drop-handler!
         focus-editor! main-frame main-canvas main-tabs
         tab-strip-style editor-menu-popper set-editor-menu-popper!
         register-bar! unregister-bar! main-bar bar-shown? set-bar-shown! registered-bars
         register-tab-note! refresh-tabs!
         main-toolbar toolbar-shown? set-toolbar-shown! main-status-bar
         menu-for-title menu-item-for refresh-menu-enabled! tab-context-menu-groups
         register-submenu! register-menu-group-scope! register-menu-scope!
         register-start-screen! main-start-panel start-screen-shown? show-start-screen!
         register-sidebar! main-sidebar main-body sidebar-shown? set-sidebar-shown!
         register-right-slot! main-right-slot right-slot-shown? set-right-slot-shown!
         main-document-view
         split-view! close-pane! main-panes set-drop-pointer! select-main-frame! close-main-frame!)

(define frame #f)
(define (main-frame) frame)
(define (main-canvas) canvas)
(define (main-tabs) tabs)
(define toolbar #f)
(define (main-toolbar) toolbar)

;; The window's rows, top to bottom. Every show/hide goes through here.
(define show-toolbar? #t)
(define (toolbar-shown?) show-toolbar?)
(define (set-toolbar-shown! on?) (set! show-toolbar? (and on? #t)) (layout-rows!))
(define (layout-rows!)
  (send frame change-children
        (lambda (cs) (append (if show-toolbar? (list toolbar) '())
                             (shown-bars 'above)
                             (list body)
                             (shown-bars 'below) (list status-bar))))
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
;; One slot (rule 8): a second registration replaces the first. Registered while an extension loads, it
;; goes back to what it was when the extension unloads (owner.rkt), unless something replaced it since.
(define (register-sidebar! builder)
  (define old sidebar-builder)
  (set! sidebar-builder builder)
  (register-undo! 'sidebar (lambda () (when (eq? sidebar-builder builder) (set! sidebar-builder old)))))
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

;; ---- bars: rows above and below the document (fast path, §2 rule 8) -------------------------
;; A list, not a single slot: Find's bar (below), the file-change banner (above) and later Word's
;; banner each register one. `builder` makes the bar's panel in a window (parent: the frame) and is
;; run once per window, as the sidebar's is; a bar registered when windows exist is built into each.
;; The bar starts hidden; its owner shows it with set-bar-shown!. `refresh`, when given, runs as the
;; tab or the window changes (the banner says what is true of the tab now). Registered while an
;; extension loads, a bar goes when it unloads (owner.rkt).
(struct bar-spec (key builder where order refresh))
(define bar-specs '())                 ; ordered by `order`, then by when registered
(define bars (make-hasheq))            ; this window's: key -> panel
(define shown (make-hasheq))           ; this window's: key -> #t while shown
(define (registered-bars) (map bar-spec-key bar-specs))
(define (register-bar! key builder #:where [where 'above] #:order [order 50] #:refresh [refresh #f])
  (unless (memq where '(above below)) (raise-argument-error 'register-bar! "(or/c 'above 'below)" where))
  (unregister-bar! key)
  (define spec (bar-spec key builder where order refresh))
  (set! bar-specs (sort (append bar-specs (list spec)) < #:key bar-spec-order))
  (for ([w (in-list (window-bars))]) (build-bar! (car w) (cdr w) spec))
  (when frame (layout-rows!))
  (register-undo! 'bar (lambda () (unregister-bar! key))))
(define (unregister-bar! key)
  (when (findf (lambda (s) (eq? (bar-spec-key s) key)) bar-specs)
    (set! bar-specs (filter (lambda (s) (not (eq? (bar-spec-key s) key))) bar-specs))
    (for ([w (in-list (window-bars))])
      (define p (hash-ref (cdr w) key #f))
      (when p
        (hash-remove! (cdr w) key)
        (send (car w) change-children (lambda (cs) (remq p cs)))))
    (hash-remove! shown key)
    (for ([w (in-list (other-windows))]) (hash-remove! (hash-ref w 'shown) key))
    (when frame (layout-rows!))))
;; Every open window's frame and bar table, the current one's first.
(define (window-bars)
  (append (if frame (list (cons frame bars)) '())
          (for/list ([w (in-list (other-windows))]) (cons (hash-ref w 'frame) (hash-ref w 'bars)))))
(define (build-bar! fr tbl spec)
  (define p ((bar-spec-builder spec) fr))
  (hash-set! tbl (bar-spec-key spec) p)
  (send fr change-children (lambda (cs) (remq p cs))))   ; hidden until its owner shows it
(define (main-bar key) (hash-ref bars key #f))
(define (bar-shown? key) (and (main-bar key) (hash-ref shown key #f)))
(define (set-bar-shown! key on?)
  (define on (and on? (main-bar key) #t))
  (unless (eq? on (hash-ref shown key #f))
    (if on (hash-set! shown key #t) (hash-remove! shown key))
    (when frame (layout-rows!))))
(define (shown-bars where)
  (for*/list ([s (in-list bar-specs)]
              #:when (eq? (bar-spec-where s) where)
              [p (in-value (hash-ref bars (bar-spec-key s) #f))]
              #:when (and p (hash-ref shown (bar-spec-key s) #f)))
    p))
(define (refresh-bars!)
  (for ([s (in-list bar-specs)] #:when (bar-spec-refresh s)) ((bar-spec-refresh s))))

;; ---- what a tab's label adds after the name ------------------------------------------------
;; Each note function takes a buffer and returns a word or #f; the first word wins ("deleted",
;; "renamed": external-change.rkt's, #81). Undone when the extension that added it unloads.
(define tab-notes '())
(define (register-tab-note! f)
  (set! tab-notes (append tab-notes (list f)))
  (register-undo! 'tab-note (lambda () (set! tab-notes (remq f tab-notes)) (refresh-tabs!))))

(define tabs #f)
(define canvas #f)
(define status-bar #f)
(define (main-status-bar) status-bar)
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
(define (register-start-screen! builder)        ; one slot, with owner undo, like register-sidebar!
  (define old start-screen-builder)
  (set! start-screen-builder builder)
  (register-undo! 'start-screen
                  (lambda () (when (eq? start-screen-builder builder) (set! start-screen-builder old)))))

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
        ;; Core: closing a tab asks to save whatever Base's commands are present.
        (let ([b (current-buffer)]) (when (confirm-close-buffer? b) (kill-buffer! b)))))
    (define/override (on-new-request)   ; #276: "+" makes a note (nothing, with the command absent)
      (when (find-command 'new-note) (run-command/safe 'new-note)))
    ;; A click on tab i (the strip's callback): the person's focus move. It arrives through the event
    ;; loop, so it is outside any command that waits (install-event-dispatcher!).
    (define/public (select-tab! i)
      (when (and i (< i (length tab-buffers)))
        (set-current-buffer! (list-ref tab-buffers i))))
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
(define (set-file-drop-handler! f)              ; one slot, with owner undo, like register-sidebar!
  (define old file-drop-handler)
  (set! file-drop-handler f)
  (register-undo! 'file-drop (lambda () (when (eq? file-drop-handler f) (set! file-drop-handler old)))))

;; What the three single slots hold, for tests (tests/frame-slots-test.rkt). Not public.
(module+ for-test
  (provide slot-values)
  (define (slot-values) (list sidebar-builder start-screen-builder file-drop-handler)))

;; Where the pointer is, on the screen, when a file is dropped: (-> (values x y)), #f each when it is not
;; known. Tests replace it, as nothing moves a pointer in them.
(define (system-pointer)
  (define-values (p mods) (get-current-mouse-state))
  (if p (values (send p get-x) (send p get-y)) (values #f #f)))
(define drop-pointer system-pointer)
(define (set-drop-pointer! f) (set! drop-pointer (or f system-pointer)))

;; The pane under the pointer (one of two when split) that answers `position-at` (the engine's view),
;; and the position there: (values view position), or (values #f #f).
(define (drop-target)
  (define-values (sx sy) (drop-pointer))
  (define hit
    (and sx
         (for/or ([v (in-list (main-panes))])
           (and (object-method-arity-includes? v 'position-at 2) (send v is-shown?)
                (let-values ([(cx cy) (send v screen->client sx sy)]
                             [(cw ch) (send v get-client-size)])
                  (and (<= 0 cx (sub1 cw)) (<= 0 cy (sub1 ch))
                       (cons v (send v position-at cx cy))))))))
  (if hit (values (car hit) (cdr hit)) (values #f #f)))

;; A file dropped on the current note's view becomes a link where it lands, when the handler takes it
;; (#t). The pane it lands on is made the active one first, so the link goes there and the caret
;; follows it; when the handler declines, the pane that was active is again.
(define (link-dropped! path)
  (define-values (v pos) (drop-target))
  (and v
       (let* ([b (current-buffer)]
              [doc (buffer-document b)]
              [prev (and (object-method-arity-includes? doc 'set-active-view! 1) (send doc current-view))]
              [switch? (and prev (not (eq? prev v)))])
         (when switch? (send doc set-active-view! v))
         (or (file-drop-handler b path pos)
             (begin (when switch? (send doc set-active-view! prev)) #f)))))

(define main-frame%
  (class frame%
    (super-new)
    (send this accept-drop-files #t)
    ;; Closing the last window goes through `quit-app!` (saving.rkt) so unsaved buffers are handled in one
    ;; place; closing one of several closes that window alone (the tabs stay open in the others).
    (define/augment (can-close?)
      (if (pair? (remq (window-of this) windows)) (close-main-frame! this) (quit-app!))
      #f)
    ;; #411: a file dropped on the open note's editor canvas may become a link there instead (the
    ;; handler, registered by rackmac/library/drop-link.rkt, returns #t when it inserted one);
    ;; anywhere else -- the tabs, the start screen -- it opens, as ever.
    ;; A drop does not bring its window forward (a drag from Finder), so it is made current first; on
    ;; the start screen there is no note to link in, whatever is behind it.
    (define/override (on-drop-file path)
      (select-main-frame! this)
      (unless (and file-drop-handler canvas (not show-start-screen?) (not (no-document-open?))
                   (link-dropped! path))
        (set-current-buffer! (open-file! path))))
    ;; #254: the system appearance may have changed while we were in the background.
    (define/override (on-activate on?)
      (super on-activate on?)
      (when on? (select-main-frame! this) (run-hook 'window-activated)))))

;; How a view's right-click menu is shown: (canvas menu x y) -> any. Tests replace it, so nothing
;; pops up in them. A plain variable, as text-engine/view.rkt's context handler is.
(define popper (lambda (canvas menu x y) (send canvas popup-menu menu x y)))
(define (editor-menu-popper) popper)
(define (set-editor-menu-popper! f) (set! popper f))

;; What the tab panel shows when the current document has no view: a blank surface that passes keys to
;; the keymaps, so the global shortcuts still work (wave 3, K: it was the old editor's canvas).
(define blank-canvas%
  (class canvas%
    (super-new)
    (define/override (on-focus on?) (super on-focus on?) (run-hook 'keyboard-focus-changed))
    (define/override (on-char ev) (dispatch-key-event (current-buffer) ev))))

(define (make-main-frame)
  (begin-window!)
  (set! frame (new main-frame% [label "Rackmac"] [width 1100] [height 760]))
  (set-ui-parent! frame)
  (set! menu-bar (new menu-bar% [parent frame]))
  (set-start-screen-probe! (lambda () show-start-screen?))   ; document-kind.rkt: the start screen is not a document
  (set! toolbar (new toolbar-panel% [parent frame] [mode-getter (lambda () (send (current-buffer) get-mode))]
                     [document-getter (lambda () (not show-start-screen?))]
                     [read-only-getter document-read-only?]))
  ;; Browser-style document tabs: close boxes, drag to reorder, and a "+" button, drawn the
  ;; same way on macOS and Windows ('flat-portable).
  (set! body (new horizontal-panel% [parent frame] [spacing 0] [border 0]))
  (set! tabs (new document-tabs% [parent body] [choices '("untitled")]
                  [style tab-strip-style]
                  [callback (lambda (tp e) (unless syncing? (send tp select-tab! (send tp get-selection))))]))
  (set! canvas (new blank-canvas% [parent tabs]))
  (for ([s (in-list bar-specs)]) (build-bar! frame bars s))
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
  (end-window!)

  ;; Once, for every window: each acts on the current one (the module's variables).
  (unless hooks-added?
    (set! hooks-added? #t)
    (install-event-dispatcher!)
    (add-chrome-hook! 'buffers-changed refresh-tabs!)
    (add-chrome-hook! 'buffers-changed release-closed-views!)
    (add-chrome-hook! 'buffers-changed recompute-start-screen!)
    (add-chrome-hook! 'current-buffer-changed
               (lambda (b)
                 (when (and (send b is-shown?) (not (placeholder-buffer? b))) (set! forced-start-screen? #f))
                 (recompute-start-screen!)))
    (add-chrome-hook! 'current-buffer-changed (lambda (b) (refresh-bars!)))
    (add-chrome-hook! 'buffer-modified-changed (lambda (b) (refresh-tabs!) (send status-bar refresh)))
    (add-chrome-hook! 'current-buffer-changed (lambda (b) (show-buffer! b) (refresh-tabs!) (send status-bar refresh)))
    (add-chrome-hook! 'status-changed (lambda () (send status-bar refresh)))
    (add-chrome-hook! 'mode-changed (lambda (b) (send status-bar refresh)))
    (add-chrome-hook! 'note-view-changed (lambda (b) (send status-bar refresh)))   ; #269
    (add-chrome-hook! 'status-segments-changed (lambda () (send status-bar refresh)))
    ;; An edit that leaves the caret where it was (e.g. Replace All at position 0) fires
    ;; 'text-changed but not 'status-changed; the word count still needs a repaint.
    (add-chrome-hook! 'text-changed (lambda (b) (send status-bar refresh)))
    (add-chrome-hook! 'echo (lambda (s) (send status-bar set-message! s) (send status-bar refresh)))
    (add-chrome-hook! 'command-registered (lambda (n) (rebuild-menus!)))
    ;; #335: a top menu can come and go with the current document's Language ("Format" for
    ;; prose); rebuilding on every switch is what a mode-scoped menu costs, same as the toolbar. The
    ;; start screen coming or going rebuilds too (recompute-start-screen!, hooked above, which runs on
    ;; every switch of tab). Which items are lit is not decided here but each time a menu opens
    ;; (demand-callback), so only the shape of the bar -- its menus and kind-scoped groups -- needs
    ;; these hooks. A toggle that changes the kind's view (Formatted/Source, Reading/Structure/JSON)
    ;; or a tab turning read-only runs one of them, or a command (after-command); a window coming back
    ;; to the front checks too, in case a file changed under it. Focus moving into a list changes no
    ;; shape (Save, Copy and Find are re-asked at the next open), so it has no hook.
    (add-chrome-hook! 'mode-changed (lambda (b) (when (eq? b (current-buffer)) (rebuild-menus!))))
    (for ([h '(after-command note-view-changed read-only-changed window-activated)])
      (add-chrome-hook! h (lambda _ (refresh-menu-shape!))))
    (add-chrome-hook! 'focus-editor focus-editor!)
    ;; every window's, the ones in the background too
    (add-chrome-hook! 'theme-changed
               (lambda () (for ([c (in-list (each-window 'canvas))])
                            (send c set-canvas-background (canvas-background))
                            (send c refresh))
                          (for ([sb (in-list (each-window 'status-bar))]) (send sb refresh))))

    ;; While the loader holds the menus (a load or a reload), the toolbar waits too and is rebuilt once at the end with
    ;; them (rebuild-menus!): every row it builds is kept (ui/toolbar-panel.rkt, #757), so it must not build one for
    ;; each registration on the way.
    (add-chrome-hook! 'toolbar-changed (lambda () (if (menus-held?)
                                                     (begin (set! toolbars-pending? #t) (defer-menus-rebuild!))
                                                     (rebuild-toolbars!))))
    ;; the toolbar's icons are drawn in the label colour of the appearance they were made in
    (add-chrome-hook! 'theme-changed (lambda () (for ([t (in-list (each-window 'toolbar))]) (send t restyle!))))
    ;; The toolbar follows the tab as the menus do (docs/UI-DESIGN.md §2.10.1), at the same moments: a
    ;; view toggle or a command (after-command), a tab turning read-only, the window coming back; and its
    ;; buttons are re-asked when the keyboard moves between the document and a list.
    (for ([h '(after-command note-view-changed read-only-changed window-activated)])
      (add-chrome-hook! h (lambda _ (send toolbar ensure-mode!))))
    (add-chrome-hook! 'keyboard-focus-changed (lambda _ (send toolbar refresh-enabled!)))
    (add-chrome-hook! 'current-buffer-changed (lambda (b) (send toolbar ensure-mode! (send b get-mode))))
    (add-chrome-hook! 'mode-changed (lambda (b) (when (eq? b (current-buffer)) (send toolbar ensure-mode! (send b get-mode)))))
    (for ([h '(after-command status-changed buffer-modified-changed current-buffer-changed
              read-only-changed note-view-changed window-activated)])
      (add-chrome-hook! h (lambda _ (send toolbar refresh-enabled!)))))

  (send toolbar rebuild!)
  (refresh-tabs!)
  (show-buffer! (current-buffer))
  (recompute-start-screen!)
  (rebuild-menus!)
  frame)

;; ---- the person, not the command (CONTEXT, docs/COMMAND-CONTEXT-DESIGN.md) ---------------------
;; Everything the event loop dispatches runs outside any command (command.rkt's call-outside-command):
;; a tab click, the close box, a drop, a window coming forward, a key, a timer or a callback that
;; arrives while a command waits on a dialog or a yield moves the focus, not that command's tab, and a
;; command it starts is a top-level one. Installed once, with the first window; the handler that was
;; there before still dispatches.
(define dispatcher-installed? #f)
(define (install-event-dispatcher!)
  (unless dispatcher-installed?
    (set! dispatcher-installed? #t)
    (define prior (event-dispatch-handler))
    (event-dispatch-handler (lambda (es) (call-outside-command (lambda () (prior es)))))))

;; The window's chrome (the tab strip, the shown tab, the title, the banner, the status bar, the
;; toolbar, the menus' shape) shows the focused tab, also when a command that is running fires the
;; hook (after-command; a current-buffer-changed or mode-changed its body causes) after the person
;; moved focus while it waited.
(define (add-chrome-hook! name f)
  (add-hook! name (lambda args (call-outside-command (lambda () (apply f args))))))

(define (show-buffer! b)
  (define doc (buffer-document b))
  (define view (and (is-a? doc document-view<%>) (view-for! b doc)))
  (set! shown-view view)
  (define split (hash-ref splits doc #f))
  (send tabs change-children (lambda (cs) (list (or (and split (car split)) view canvas))))
  (update-title!)
  ;; with several windows, the document's active view may be another window's: this one's takes over
  (when (and view (object-method-arity-includes? doc 'set-active-view! 1)
             (not (memq (send doc current-view) (if split (send (car split) get-children) (list view)))))
    (send doc set-active-view! view))
  (cond [view (send doc take-focus!)]
        [else (send canvas set-canvas-background (canvas-background))
              (send canvas focus)]))

;; ---- document views -----------------------------------------------------------
;; One view per document and window, made the first time its tab shows there and kept while the tab
;; is open (a native view is costly to rebuild on every tab switch); released when the tab or the
;; window closes, since hiding frees nothing native (docs/spikes/docx-view.md, item 7). A document
;; that keeps several views (the engine's) has one in each window that shows it; one that keeps a
;; single view (a table, a .docx, a panel) moves it to the window that shows it.
(define views (make-hasheq))          ; document -> (cons buffer view), the current window's
(define shown-view #f)
(define (main-document-view) shown-view)
(define (multi-view? doc) (object-method-arity-includes? doc 'release-one-view! 1))
(define (view-for! b doc)
  (cdr (or (hash-ref views doc #f)
           (begin
             ;; a Docling page's edit guard and Backspace handler are made for one view (as for splits)
             (unless (and (multi-view? doc) (not (docling-page? b))) (take-only-view! doc))
             (let ([v (cons b (send doc make-view tabs))])
               (hash-set! views doc v)
               v)))))
;; A single-view document about to be shown here: the other windows let its view go.
(define (take-only-view! doc)
  (for ([w (in-list (other-windows))])
    (define had (hash-ref (hash-ref w 'views) doc #f))
    (when had (drop-view! w doc (cdr had)))))
;; Window w (a record, below) lets doc's view v go: out of its panel and its tables, and released
;; unless release? is #f (the tab closed: the caller releases every view at once). Returns whether w
;; was showing it; a window not current then shows its blank canvas.
(define (drop-view! w doc v #:release? [release? #t])
  (define split (hash-ref (hash-ref w 'splits) doc #f))
  (hash-remove! (hash-ref w 'views) doc)
  (hash-remove! (hash-ref w 'splits) doc)
  (define gone (if split (list v (car split)) (list v)))
  (send (hash-ref w 'tabs) change-children (lambda (cs) (filter (lambda (c) (not (memq c gone))) cs)))
  (when release?
    (release-one! doc v)
    (when split (release-one! doc (cdr split))))
  (define was-shown? (and (memq (hash-ref w 'shown-view) (if split (cons (cdr split) gone) gone)) #t))
  (when was-shown?
    (hash-set! w 'shown-view #f)
    (unless (eq? w current-window)
      (send (hash-ref w 'tabs) change-children (lambda (cs) (list (hash-ref w 'canvas))))))
  was-shown?)
(define (release-one! doc v)
  (cond
    [(multi-view? doc)
     ;; refused while an edit group is open: the view goes once it closes
     (unless (send doc release-one-view! v)
       (when (memq v (send doc get-views))
         (queue-callback (lambda () (release-one! doc v)) #f)))]
    [(or (not (object-method-arity-includes? doc 'current-view 0)) (eq? (send doc current-view) v))
     (send doc release-view!)]))
(define (release-closed-views!)
  (when current-window
    (define open (all-buffers))
    (save-window! current-window)
    (define closed (make-hasheq))
    (define reshow?
      (for*/fold ([reshow? #f]) ([w (in-list windows)]
                                 [(doc b+v) (in-hash (hash-copy (hash-ref w 'views)))])
        (cond
          [(and (memq (car b+v) open) (eq? (buffer-document (car b+v)) doc)) reshow?]
          [else (hash-set! closed doc #t)
                (or (and (drop-view! w doc (cdr b+v) #:release? #f) (eq? w current-window)) reshow?)])))
    ;; the document is gone from every window: all its views go at once
    (for ([doc (in-hash-keys closed)]) (send doc release-view!))
    (load-window! current-window)
    ;; a reloaded tab has a new document: show its view in place of the old one
    (when reshow? (show-buffer! (current-buffer)))))

;; ---- main windows ----------------------------------------------------------------
;; Each main window has its own widgets, views and splits. The module's variables hold the current
;; window's (the one made or brought forward last); the others' wait in their records (hasheq: a
;; variable's name -> its value), and select-main-frame! swaps them in, which a window's activation
;; runs. The app makes one window; tests make several.
(define-syntax-rule (define-window-state save! load! id ...)
  (begin (define (save! w) (hash-set! w 'id id) ...)
         (define (load! w) (set! id (hash-ref w 'id)) ...)))
(define-window-state save-window! load-window!
  frame menu-bar toolbar show-toolbar? body sidebar show-sidebar? right-slot show-right-slot?
  bars shown tabs canvas status-bar tab-buffers start-panel
  show-start-screen? forced-start-screen? views shown-view splits built-shape menu-items menu-objects)
(define windows '())          ; the open windows' records, the current one first
(define current-window #f)
(define hooks-added? #f)
(define (window-of f) (for/first ([w (in-list windows)] #:when (eq? (hash-ref w 'frame) f)) w))
(define (other-windows) (remq current-window windows))
;; A widget of every open window, the current one's first: key names its variable (canvas, toolbar...).
(define (each-window key)
  (filter values (cons (hash-ref (window-state-now) key) (for/list ([w (in-list (other-windows))]) (hash-ref w key)))))
(define (window-state-now) (define w (make-hasheq)) (save-window! w) w)

;; Before make-main-frame builds a window: the current one is put away, and the new one starts with
;; nothing of its own. After: its record is made, and it is the current window.
(define (begin-window!)
  (when current-window (save-window! current-window))
  (set! views (make-hasheq)) (set! splits (make-hasheq)) (set! shown-view #f)
  (set! menu-items (make-hasheq)) (set! menu-objects (make-hash)) (set! built-shape #f)
  (set! tab-buffers '()) (set! bars (make-hasheq)) (set! shown (make-hasheq))
  (set! show-start-screen? #f) (set! forced-start-screen? #f)
  (set! sidebar #f) (set! show-sidebar? #f) (set! right-slot #f) (set! show-right-slot? #f))
(define (end-window!)
  (define w (make-hasheq))
  (save-window! w)
  (set! windows (cons w windows))
  (set! current-window w))

;; Window f becomes the current one: its own views show the current tab, and its tab strip, menus,
;; toolbar and status bar catch up.
(define (select-main-frame! f)
  (define w (window-of f))
  (when (and w (not (eq? w current-window)))
    (when current-window (save-window! current-window))
    (enter-window! w)))
(define (enter-window! w)
  (set! windows (cons w (remq w windows)))
  (set! current-window w)
  (load-window! w)
  (set-ui-parent! frame)
  (refresh-tabs!)
  (show-buffer! (current-buffer))
  (refresh-bars!)
  (recompute-start-screen!)
  (send toolbar ensure-mode!)
  (send status-bar refresh)
  (run-hook 'main-window-changed))

;; Window f closes: its views are released (another window's of the same tab stay), it is hidden, and
;; when it was the current one the window before it becomes current. The tabs stay open.
(define (close-main-frame! f)
  (define w (window-of f))
  (when w
    (define was-current? (eq? w current-window))
    (when was-current? (save-window! w))
    (for ([(doc b+v) (in-hash (hash-copy (hash-ref w 'views)))])
      (drop-view! w doc (cdr b+v)))
    (set! windows (remq w windows))
    (send f show #f)
    (when was-current?
      (set! current-window #f)
      (if (pair? windows)
          (enter-window! (car windows))
          (load-window! w)))))   ; no window left: the variables keep the closed one's, with no views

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
     ;; the pane last used here (the document's active view may be another window's)
     (define closing (let ([cv (send doc current-view)]) (if (memq cv (send box get-children)) cv (cdr split))))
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
  (define note (for/or ([f (in-list tab-notes)]) (f b)))   ; "deleted"/"renamed" (#81): register-tab-note!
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
;; `#:when`-scoped to prose documents, so the menu model (menu-model.rkt) drops it for a Racket document.
;; "Paragraph" is the Docling Language's (lang-docling.rkt): the menu model hides it in every other document.
(define menu-titles '("File" "Edit" "Format" "Paragraph" "Table" "View" "Tools" "Help"))
;; docs/UI-DESIGN.md §2.10, rule 1: these are always on the bar, whatever the tab; an item that does
;; not apply is dimmed, never removed. Every other title (Format, Paragraph, an extension's) belongs
;; to a kind of document and is on the bar only while it would hold something usable.
(define always-menus '("File" "Edit" "View" "Tools" "Help"))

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
;; What decides the shape of the bar, for refresh-menu-shape!: the tab's kind and view, whether it is
;; read-only, and where each kind-scoped group stands.
(define (menu-shape)
  (list (kind-signature)
        (for/list ([t (in-list (sort (hash-keys menu-scopes) string<?))]) (list t (and ((hash-ref menu-scopes t)) #t)))
        (for/list ([k (in-list (sort (group-scope-keys) string<? #:key (lambda (k) (format "~a/~a" (car k) (cdr k)))))])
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

(define (populate-submenu! m spec)
  (for ([i (send m get-items)]) (send i delete))
  ((submenu-spec-populate! spec) m))

;; File, Edit, View, Tools and Help are always on the bar (always-menus above). Any other top menu
;; shows only while it would hold something usable now: at least one command whose #:when passes
;; (or none at all, since a menu with no #:when is always usable), or a submenu (which has no #:when
;; of its own -- its contents decide their own state when it opens). That is how "Format"
;; (menu-titles above) disappears for a document that is not prose, and "Paragraph" for one that is
;; not a Docling page. menu-model.rkt decides it; commands and submenus interleave by menu-order and
;; group into separators by its tens digit.

;; The registries (menu-registry.rkt) say when the bar must be drawn again.
(set-menus-changed-handler! (lambda () (rebuild-menus!)))

;; The bar now, as menu-model.rkt's tree: from the command registry, the submenus, and which menus and groups
;; apply to the current tab.
(define (current-menu-model)
  (menu-model
   #:commands (for/list ([c (in-list (all-commands))] #:when (command-menu c))
                (define checkable? (and (command-checked c) #t))
                (list (command-name c) (command-menu c) (command-menu-order c) (command-menu-label (command-name c))
                      checkable? (command-enabled? c) (and checkable? (command-checked? c) #t)))
   #:submenus (for/list ([s (in-list (submenu-specs))])
                (list (submenu-spec-title s) (submenu-spec-parent s) (submenu-spec-order s)))
   #:order menu-titles #:always always-menus
   #:menu-scope (lambda (t) (let ([scope (hash-ref menu-scopes t #f)]) (if scope (and (scope) #t) 'none)))
   #:group-applies? group-applies?))

;; Applying the model to a window's racket/gui bar. Each top menu and each submenu is one menu% for the life of
;; the window, made the first time it is wanted: a menu that leaves the bar is deleted (detached) and restored
;; later, never made again. On Windows racket/gui never destroys a menu it removes (RemoveMenu, not
;; DestroyMenu), so a bar rebuilt from scratch leaked every menu's USER handle each time, and a reload of every
;; built-in once reached the 10,000-handle limit and crashed (tests/menu-model-test.rkt, the Windows handle check
;; in CI). Plain items and separators hold no handle of their own; a menu whose rows changed has them made again.
(struct bar-state (menus submenus [shown #:mutable] signatures items) #:transparent)
;; menus: id -> menu%; submenus: (cons menu-id submenu-id) -> menu%; shown: top-menu ids in bar order;
;; signatures: menu id -> its rows' signature as built; items: menu id -> (listof (cons command-name menu-item%))
(define bar-states (make-weak-hasheq))   ; menu-bar% -> bar-state
(define (state-for bar)
  (hash-ref! bar-states bar (lambda () (bar-state (make-hash) (make-hash) '() (make-hash) (make-hash)))))

(define toolbars-pending? #f)   ; a toolbar change came while the menus were held
(define (rebuild-toolbars!) (for ([t (in-list (each-window 'toolbar))]) (send t rebuild!)))
(define (rebuild-menus!)
  (when (and menu-bar (menus-held?)) (defer-menus-rebuild!))   ; the loader applies the model once when it is done
  (when (and toolbars-pending? (not (menus-held?)))
    (set! toolbars-pending? #f)
    (rebuild-toolbars!))
  (when (and menu-bar (not (menus-held?)))
    (set! built-shape (menu-shape))
    (apply-menu-model! menu-bar (current-menu-model))))

(define (apply-menu-model! bar model)
  (define st (state-for bar))
  (define want (map menu-node-id model))
  (define shown (bar-state-shown st))
  ;; the bar's order: keep the longest prefix that already matches; detach the rest, then attach in order
  (define keep (let loop ([a shown] [b want] [n 0])
                 (if (and (pair? a) (pair? b) (equal? (car a) (car b))) (loop (cdr a) (cdr b) (add1 n)) n)))
  (for ([id (in-list (list-tail shown keep))])
    (send (hash-ref (bar-state-menus st) id) delete))
  (for ([node (in-list model)] [i (in-naturals)])
    (define id (menu-node-id node))
    (define m (hash-ref (bar-state-menus st) id #f))
    (cond
      [(< i keep) (void)]
      [m (send m restore)]
      [else (hash-set! (bar-state-menus st) id
                       (new menu% [label (menu-node-label node)] [parent bar]
                            [demand-callback (lambda (menu) (refresh-menu-enabled!))]))])
    (fill-menu! st node))
  (set-bar-state-shown! st want)
  ;; what tests and the enabled pass read: the items and menus on the bar now
  (hash-clear! menu-items)
  (hash-clear! menu-objects)
  (for ([node (in-list model)])
    (define id (menu-node-id node))
    (hash-set! menu-objects (menu-node-label node) (hash-ref (bar-state-menus st) id))
    (for ([n+i (in-list (hash-ref (bar-state-items st) id '()))]) (hash-set! menu-items (car n+i) (cdr n+i)))
    (for ([r (in-list (menu-node-rows node))] #:when (submenu-node? r))
      (hash-set! menu-objects (submenu-node-label r) (hash-ref (bar-state-submenus st) (cons id (submenu-node-id r)))))))

;; A menu's rows, made again only when they changed (a command came or went, a label or a group's scope).
(define (fill-menu! st node)
  (define id (menu-node-id node))
  (define sig (menu-model-signature (list node)))
  (unless (equal? sig (hash-ref (bar-state-signatures st) id #f))
    (define m (hash-ref (bar-state-menus st) id))
    (for ([i (in-list (send m get-items))]) (send i delete))   ; a submenu among them is detached, kept for restore
    (define items
      (for/fold ([acc '()]) ([r (in-list (menu-node-rows node))])
        (cond
          [(item-node? r)
           (define name (item-node-id r))
           ;; A command with an on/off state (#:checked, #333) gets a checkable item.
           (define item (new (if (item-node-checkable? r) checkable-menu-item% menu-item%)
                             [label (item-node-label r)] [parent m]
                             [callback (lambda (i e) (run-command/safe name))]))
           (cons (cons name item) acc)]
          [(submenu-node? r)
           (define key (cons id (submenu-node-id r)))
           (define title (submenu-node-label r))
           (define sm (hash-ref (bar-state-submenus st) key #f))
           (cond
             [sm (send sm restore)]
             [else
              (define new-sm (new menu% [label title] [parent m]
                                  [demand-callback (lambda (menu)
                                                     (define spec (findf (lambda (s) (equal? (submenu-spec-title s) title))
                                                                         (submenu-specs)))
                                                     (when spec (populate-submenu! menu spec)))]))
              (hash-set! (bar-state-submenus st) key new-sm)])
           (define spec (findf (lambda (s) (equal? (submenu-spec-title s) title)) (submenu-specs)))
           (when (and spec (submenu-spec-eager? spec))   ; see register-submenu!
             (populate-submenu! (hash-ref (bar-state-submenus st) key) spec))
           acc]
          [else (new separator-menu-item% [parent m]) acc])))
    (hash-set! (bar-state-items st) id (reverse items))
    (hash-set! (bar-state-signatures st) id sig)))
