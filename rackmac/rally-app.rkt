#lang racket/base
;; The app's window shell, on Rally: one window holding the current document's view (the engine view,
;; text-engine/view-rally.rkt, for text, or a document-view<%>'s own Rally element, a table's grid), the
;; Library's sidebar beside it (sidebar-slot.rkt) and a status line, and the menu bar built from the command
;; and submenu registries. The document area follows the current document, and shows the start screen
;; (start-slot.rkt) when nothing is open. app.rkt's main loads the built-ins and the person's files and
;; opens it. No module it requires reaches racket/gui (tests/gui-free-test.rkt).
;;
;;   RALLY_HOST=cocoa racket rackmac/rally-app.rkt [FILE]      the window alone, for the Mac's GUI checks
;;   racket main.rkt [FILE ...]                                 the app
;;
;; RACKMAC_CHECK_DUMP=path: after every command and when the window closes, the document's text and
;; its Markdown view (formatted or source) are written there, for checks that drive the app from
;; outside (the Mac's GUI checks).
(require "rally-host.rkt"   ; first: the Rally view class and appearance, before any document opens
         (only-in "host.rkt" set-host-window! call-soon)
         "rally-bars.rkt" (only-in "window-bars.rkt" set-current-bars-window! tab-note)
         racket/class racket/list racket/file racket/string racket/contract/base
         (only-in "../rally/host/window.rkt" open-window window-root window-closed? set-menu-bar! set-window-title!
                  wait-for-windows system-appearance set-app-name! window-set-fullscreen!)
         (only-in "window-shell.rkt" window-shell set-window-shell!)
         "../rally/menu-bar.rkt"
         (only-in "../rally/layout.rkt" column row)
         (only-in "../rally/elements/split-pane.rkt" split-pane)
         (only-in "../rally/elements/signal-view.rkt" signal-view)
         (only-in "sidebar-slot.rkt" sidebar-pane sidebar-width sidebar-resized! set-sidebar-shell!)
         (only-in "start-slot.rkt" start-screen-pane start-screen-shown? start-screen-signal
                  start-screen-focus-target show-start-screen! hide-start-screen!)
         (only-in "../rally/elements/text.rkt" text)
         (only-in "../rally/signal.rkt" signal signal-ref signal-set! signal-map)
         (only-in "../rally/root.rkt" root-focus!)
         (only-in "../rally/theme/default.rkt" light-theme dark-theme)
         "text-engine/view-core.rkt" "text-engine/view-rally.rkt"
         (only-in "text-engine/document.rkt" engine-document-of)
         (only-in "document-view.rkt" document-view<%> buffer-document)
         "menu-model.rkt"
         (only-in "menu-registry.rkt" menu-scope group-applies? set-menus-changed-handler! menus-held?
                  defer-menus-rebuild! submenu-specs submenu-spec-title submenu-spec-parent
                  submenu-spec-order submenu-spec-entries submenu-spec-eager? menu-entry-label
                  menu-entry-action menu-entry-enabled? menu-entry-checked?)
         (only-in "text-lib.rkt" editor-state-text text->string)
         (only-in "appearance.rkt" refresh-appearance! appearance-detector)
         "editor.rkt" "command.rkt" "keymap.rkt" "hook.rkt" "theme.rkt"
         (only-in "builtin-extensions.rkt" builtin-compile-deps)
         (only-in "eval.rkt" load-builtin-extensions! failed-builtin-extensions))
(provide (contract-out
          [open-rally-app (->* ((or/c #f path-string?)) (#:width real? #:height real? #:launch-points? boolean?
                                                          #:load-extensions? boolean?) any)]
          [rally-app-menu-bar (-> menu-bar*?)]
          [current-menu-model (-> (listof menu-node?))]
          [rally-app-dump (-> string?)]
          [load-app-extensions! (-> any)]
          [run-rally-app! (-> any)]
          [main (-> (or/c #f path-string?) any)]))

(set-app-name! "Rackmac")   ; the menu bar's application menu and the Dock, before the first window

;; Every built-in extension, through the loader (RACKMAC_BUILTINS still applies).
;; Never instantiated: makes `raco make rackmac/rally-app.rkt` compile them all (the loader loads them
;; dynamically). Generated: a new ext/x.rkt or ext/x/main.rkt needs no edit here.
(builtin-compile-deps)
(define loaded? #f)
(define (load-app-extensions!)
  (unless loaded?
    (set! loaded? #t)
    (load-builtin-extensions!)
    ;; the features' launch point: file-change detection, autosave recovery
    (run-launch-point! 'launch-enable)
    ;; a failure leaves the app without that extension's commands: say so where the person launching it looks
    (for ([f (in-list (failed-builtin-extensions))])
      (eprintf "rackmac: the ~a extension did not load: ~a\n" (car f) (cadr f)))))

;; ---- the menu bar, from the command registry ------------------------------------------------------

;; A command's first single-key binding as a menu shortcut: '(meta #\s) for Mod-s on macOS.
(define (shortcut-of name)
  (define seq (for/first ([ks (in-list (keymap-keys-for global-keymap name))] #:when (= 1 (length ks))) ks))
  (define k (and seq (car seq)))
  (and k
       (let ([base (key-base k)])
         (append (for/list ([m (in-list (key-mods k))])
                   (case m [(cmd) 'meta] [(ctrl) 'control] [(alt) 'alt] [(shift) 'shift] [else m]))
                 (list (case base [(pageup) 'page-up] [(pagedown) 'page-down] [else base]))))))

(define (label-of c)
  (if (and (command-checked c) (command-checked-title c) (command-checked? c))
      (command-checked-title c)
      (command-title c)))

;; The bar is menu-model.rkt's tree, the same one the racket/gui frame applied: the menus in bar order, the
;; scoped ones (Table) only for their kind of document, kind-scoped groups, a separator between groups. An
;; eager submenu's entries stand inline at the submenu's place, set off by separators, until Rally's bar has
;; submenus (rally#79, rackmac#820); a submenu that is not eager is left off.
(define menu-titles '("File" "Edit" "Format" "Paragraph" "Table" "View" "Tools" "Help"))
(define always-menus '("File" "Edit" "View" "Tools" "Help"))

(define (current-menu-model)
  (menu-model
   #:commands (for/list ([c (in-list (all-commands))] #:when (command-menu c))
                (define checkable? (and (command-checked c) #t))
                (list (command-name c) (command-menu c) (or (command-menu-order c) 99) (label-of c)
                      checkable? (command-enabled? c) (and checkable? (command-checked? c) #t)))
   #:submenus (for/list ([s (in-list (submenu-specs))])
                (list (submenu-spec-title s) (submenu-spec-parent s) (submenu-spec-order s)))
   #:order menu-titles #:always always-menus
   #:menu-scope (lambda (t) (let ([scope (menu-scope t)]) (if scope (and (scope) #t) 'none)))
   #:group-applies? group-applies?))

(define (command-item node)
  (define name (item-node-id node))
  (menu-command (item-node-label node)
                (lambda () (run-command/safe name))
                #:shortcut (shortcut-of name)
                #:enabled? (item-node-enabled? node)
                #:checked? (item-node-checked? node)))
(define (entry-item e)
  (if (eq? e 'separator)
      menu-separator
      (menu-command (menu-entry-label e) (menu-entry-action e)
                    #:enabled? (menu-entry-enabled? e) #:checked? (menu-entry-checked? e))))
(define (submenu-items title)
  (define spec (for/first ([s (in-list (submenu-specs))] #:when (equal? (submenu-spec-title s) title)) s))
  (if (and spec (submenu-spec-eager? spec)) (map entry-item ((submenu-spec-entries spec))) '()))

(define (rally-app-menu-bar)
  (apply menu-bar
         (for*/list ([m (in-list (current-menu-model))]
                     [items (in-value (append*
                                       (for/list ([r (in-list (menu-node-rows m))])
                                         (cond [(item-node? r) (list (command-item r))]
                                               [(submenu-node? r) (submenu-items (submenu-node-label r))]
                                               [else (list menu-separator)]))))]
                     #:when (pair? items))
           (apply bar-menu (menu-node-label m) items))))

;; ---- the check dump --------------------------------------------------------------------------------

;; The commands that are on (checked) now, by name: a view's mode (Markdown source is
;; toggle-markdown-view) without the core naming any feature.
(define (checked-commands)
  (sort (for/list ([c (in-list (all-commands))] #:when (and (command-enabled? c) (command-checked? c)))
          (symbol->string (command-name c)))
        string<?))

(define (rally-app-dump)
  (define b (current-buffer))
  (string-append
   "checked: " (string-join (checked-commands) " ") "\n"
   "modified: " (if (send b is-modified?) "yes" "no") "\n"
   "text:\n" (buffer-text b)))

(define (buffer-text b)
  (define d (engine-document-of b))
  (define doc (buffer-document b))
  (cond [d (text->string (editor-state-text (send d get-state)))]
        [doc (send doc document-text)]
        [else ""]))

(define (write-dump!)
  (define p (getenv "RACKMAC_CHECK_DUMP"))
  (when (and p (not (string=? p "")))
    (call-with-output-file p #:exists 'truncate (lambda (out) (void (write-string (rally-app-dump) out))))))

;; ---- the window -------------------------------------------------------------------------------------

(define (status-of b)
  (define note (tab-note b))   ; "deleted", "renamed" (#81)
  (string-append (send b get-name) (if note (format " (~a)" note) "") (if (send b is-modified?) " — edited" "")))

;; What the document area shows for a tab: the element, the one that takes the keyboard, and what to run
;; when the system appearance changes. The engine's view for text; a document-view<%>'s object answers
;; get-element and get-focus-element (a table's grid); anything else, a line saying it does not open here.
(struct shown-view (element focus appearance-changed! release!))
(define (view-kind b)
  (define doc (buffer-document b))
  (cond [(engine-document-of b) 'engine]
        [(and doc (is-a? doc document-view<%>)) 'document-view]
        [else #f]))
(define (make-shown-view b)
  (case (view-kind b)
    [(engine)
     (define doc (engine-document-of b))
     (define view (send doc make-view #f))
     (define el (text-view-element view #:grow 1))
     (shown-view el el (lambda () (send view appearance-changed!)) (lambda () (send doc release-one-view! view)))]
    [(document-view)
     (define doc (buffer-document b))
     ;; #f: a view Rally cannot draw yet (a described panel view, an api provider's: rackmac#774)
     (define view (send doc make-view #f))
     (if view
         (shown-view (send view get-element) (send view get-focus-element) void (lambda () (send doc release-view!)))
         (not-here b))]
    [else (not-here b)]))
(define (not-here b)
  (define el (text (format "~a does not open here yet." (send b get-name))))
  (shown-view el el void void))

;; Opens file in a new window (made when missing), and returns the window. With no file, the window shows
;; the start screen (start-slot.rkt) until a document is opened. #:launch-points? #t (main only, as in
;; app.rkt: tests run no launch point, so no index, watcher or timer starts in a test) runs the launch
;; points around loading the extensions and opening the file: the Library's index, folder watching and
;; recent files start there, and its "skip the start screen" setting reads launch-documents-opened.
(define (open-rally-app file #:width [w 760] #:height [h 560] #:launch-points? [launch-points? #f]
                        #:load-extensions? [load-extensions? #t])
  ;; As app.rkt: the built-ins load first, then launch-enable ("the built-ins have loaded"); run before them, a
  ;; launch hook declares modules the loader then cannot attach (Markdown and Tables failed to load).
  (when load-extensions? (load-app-extensions!))   ; #f: a test's window, with only what the test loaded
  (when launch-points? (run-launch-point! 'launch-before-extensions))
  (define b
    (cond
      [file
       (define p (path->complete-path file))
       (unless (file-exists? p) (call-with-output-file p void))
       (define b (open-file! p))
       (set-current-buffer! b)
       (unless (view-kind b)
         (raise-arguments-error 'open-rally-app "the file opened in no view Rally can show" "file" p))
       b]
      [else (current-buffer)]))
  (when launch-points?
    (run-launch-point! 'launch-documents-opened (if file (list file) '()))
    (set-launch-finished!))
  ;; nothing named and nothing reopened: the start screen, if a feature registered one
  (when (and (not file) (eq? b (current-buffer))) (show-start-screen!))
  ;; The document area shows the current document: each document's view is made the first time it is
  ;; current and kept, with its scroll and selection, while another is shown (the Library opens others).
  ;; Views are kept per document, not per tab: a reload gives the tab a new document, and the area then
  ;; shows a view of that one.
  (define current (signal b))
  (define views (make-hasheq))      ; the tab's document (its engine document, or the tab) -> a shown-view
  ;; tab -> the key of its view, made now if it is new
  (define (view-key b) (or (engine-document-of b) (buffer-document b) b))
  (define (shown-of b)
    (define key (view-key b))
    (hash-ref! views key (lambda () (make-shown-view b)))
    key)
  (define current-doc (signal (shown-of b)))
  (define (view-of key) (hash-ref views key))
  (define (current-focus-element) (shown-view-focus (view-of (signal-ref current-doc))))
  (define (editor) (if (start-screen-shown?) (or (start-screen-focus-target) (current-focus-element))
                       (current-focus-element)))
  ;; the start screen (start-slot.rkt), when a feature registered one, in place of the document while shown
  (define shown (signal-map (lambda (start? d) (if (and start? (start-screen-pane)) 'start d))
                            (start-screen-signal) current-doc))
  ;; views holds each element, so the signal-view keeps none of its own (#:keep? would hold every one for good)
  (define documents (signal-view shown (lambda (v) (if (eq? v 'start) (start-screen-pane) (shown-view-element (view-of v))))
                                 #:grow 1))
  (define status (signal (status-of b)))
  ;; the bars features register above and below the document: the file-change banner, Find
  (define-values (bars above below)
    (rally-window-bars #:refresh-tabs (lambda () (signal-set! status (status-of (signal-ref current))))))
  (set-current-bars-window! bars)
  ;; the left-hand side panel (the Library's sidebar), when a feature registered one: sidebar-slot.rkt
  (define side (sidebar-pane))
  (define document-column (column above documents below #:grow 1))
  (define body (if side
                   (split-pane side document-column #:grow 1 #:position (sidebar-width) #:min 160 #:max 480
                               #:on-change sidebar-resized!)
                   document-column))
  (define tree (column body
                       ;; the status line, inset from the window's edge and rounded corners
                       (row #:padding 10 (text status))))
  (define win (open-window tree #:title (send b get-name) #:width w #:height h
                           #:theme (if (eq? (current-theme-name) 'dark) dark-theme light-theme)
                           ;; the system's appearance changed: the Editor Theme setting decides (System follows it;
                           ;; Light and Dark do not), as on activation (appearance.rkt)
                           #:follow-appearance (lambda (mode)
                                                 (parameterize ([appearance-detector (lambda () mode)])
                                                   (refresh-appearance!))
                                                 (for ([v (in-hash-values views)]) ((shown-view-appearance-changed! v)))
                                                 (if (eq? (current-theme-name) 'dark) dark-theme light-theme))
                           ;; back in front: a file may have changed on disk meanwhile (external-change.rkt)
                           #:on-activate (lambda (on?) (when on? (run-hook 'window-activated)))))
  (set-host-window! win)   ; the save panel and alerts attach to it
  ;; View > Toggle Full Screen; no toolbar row yet (#836), so View > Show Toolbar stays dimmed
  (define full-screen? #f)
  (set-window-shell! (window-shell #f #f (lambda () full-screen?)
                                   (lambda (on?) (set! full-screen? on?) (window-set-fullscreen! win on?))))
  (define (focus! el) (unless (window-closed? win) (root-focus! (window-root win) el)))
  (set-sidebar-shell! #:focus focus!)
  (focus! (editor))
  ;; The document area follows the current tab at once, so the tab has its view as soon as it is current
  ;; the person's focus, not a running command's tab (after-command runs inside the command): a tab clicked
  ;; while the command waited stays shown
  (define (show-current!)
    (define now (focused-buffer))
    (when (and now (not (eq? now (signal-ref current))))
      (hide-start-screen!)          ; a document became current: show it
      (signal-set! current now)
      (set-window-title! win (send now get-name)))
    (when (and now (not (eq? (shown-of now) (signal-ref current-doc))))
      (signal-set! current-doc (shown-of now))   ; another tab, or the same tab reloaded
      (focus! (editor))))
  (define (refresh!)
    (show-current!)
    (signal-set! status (status-of (signal-ref current)))
    (set-menu-bar! (rally-app-menu-bar))
    (write-dump!))
  ;; The status line, the menu bar and the check dump: once a turn of the host's loop, however many commands
  ;; ran in it (rebuilding the menu bar took some 2 ms, on every keystroke's command)
  (define refresh-pending? #f)
  (define (request-refresh!)
    (unless refresh-pending?
      (set! refresh-pending? #t)
      (call-soon (lambda () (set! refresh-pending? #f) (refresh!)))))
  ;; the check dump follows each command and each typed character at once (a check reads it right after its
  ;; key); the bar is rebuilt once a turn
  (add-hook! 'after-command (lambda _ (show-current!) (write-dump!) (request-refresh!)))
  (add-hook! 'text-changed (lambda _ (write-dump!)))
  (add-hook! 'buffer-modified-changed (lambda _ (request-refresh!)))
  ;; a registry change outside a command (a built-in loaded after the first frame, a submenu's entries): the
  ;; bar follows, once the loader lets go of the menus
  (set-menus-changed-handler! (lambda () (if (menus-held?) (defer-menus-rebuild!) (request-refresh!))))
  ;; a tab made current, even the one behind a start screen brought back over it (Mod-1): the tab shows
  (add-hook! 'current-buffer-changed (lambda (b) (when b (hide-start-screen!)) (show-current!) (request-refresh!)))
  (add-hook! 'after-reload (lambda _ (show-current!) (request-refresh!)))
  (add-hook! 'focus-editor (lambda () (focus! (editor))))
  ;; A view whose document no tab has now lets it go, except the one shown (the last tab closed)
  (define (release-gone-views!)
    (define live (map view-key (all-buffers)))
    (for ([(key v) (in-hash (hash-copy views))]
          #:unless (memq key live)
          #:unless (eq? key (signal-ref current-doc)))
      (hash-remove! views key)
      ((shown-view-release! v))))
  ;; the tabs changed: a document attached to a tab shows (a reload); with no tab left nothing is made current here
  ;; (current-buffer would make the placeholder tab, itself a change of the tabs)
  (add-hook! 'buffers-changed (lambda _ (when (pair? (visible-buffers)) (show-current!)) (release-gone-views!)))
  (add-hook! 'after-reload (lambda _ (release-gone-views!)))
  (refresh!)
  win)

;; Runs the windows until the last one closes, then writes the check dump once more.
(define (run-rally-app!)
  (wait-for-windows)
  (write-dump!))

;; The window on one file, for the Mac's GUI checks; the app itself is app.rkt's main.
(define (main file)
  (open-rally-app file #:launch-points? #t)
  (run-rally-app!))

(module+ main
  (define args (current-command-line-arguments))
  (unless (<= (vector-length args) 1)
    (raise-user-error 'rackmac "usage: RALLY_HOST=cocoa racket rackmac/rally-app.rkt [FILE]"))
  (main (and (= 1 (vector-length args)) (vector-ref args 0))))
