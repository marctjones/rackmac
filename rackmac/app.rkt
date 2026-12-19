#lang racket/base
;; Application startup.
(require "no-front.rkt"                  ; first: RACKMAC_NO_FRONT must act before racket/gui loads
         racket/class racket/gui/base
         "commands.rkt" "toolbar-defaults.rkt" "status-defaults.rkt" "context-defaults.rkt"
         "command.rkt" "editor.rkt" "frame.rkt" "eval.rkt" "theme.rkt" "hook.rkt"
         "library/recents.rkt"
         "library/open-recent.rkt"
         "library/folders.rkt"
         "library/new-note.rkt"
         "library/start-screen.rkt"
         "library/sidebar.rkt"           ; #273: the Library sidebar and View > Show Library
         "library/watch.rkt"             ; #303: external changes to Library folders, live
         "library/index.rkt"             ; #302: SQLite index of every Library file, kept current
         "appearance.rkt"
         "office.rkt"
         "recovery.rkt"
         "compare.rkt"                   ; #82: Compare with Disk, the banner's Compare… button
         "session.rkt"                   ; #89: reopen the tabs and cursors of the last session
         "external-change.rkt"           ; #79-#81: a file changed, deleted or renamed behind an open document
         "ui/find-bar.rkt"               ; Find: the find bar below the document and Find's four commands
         "clipboard-history.rkt"          ; #118: records every Copy/Cut, off until enabled below
         "ui/settings-dialog.rkt"
         "tools-menu.rkt"
         "insert-date.rkt"
         "md-view.rkt"
         "md-view-commands.rkt"
         "md-links-open.rkt"
         "pdf-export.rkt"                ; #279: File > Export as PDF…
         ;; feature modules: one per line, so parallel work doesn't collide here
         "spell.rkt"
         "md-format.rkt"
         "md-lists.rkt"
         "md-toolbar.rkt"
         "outline-structure.rkt"         ; #299: Promote/Demote heading, Move Section Up/Down
         "md-fold.rkt"                   ; #300: Collapse/Expand Section (fold snip)
         "templates.rkt"                 ; #353: File > New from Template, Tools > Edit Templates
         "record-actions.rkt"            ; #121: Tools > Start Recording, Stop Recording
         "selection-tools.rkt"           ; #125-#129: Change Case, Sort Lines, Swap, Wrap, Trim
         "paste-table.rkt"               ; #416: a copied spreadsheet range pastes as a Markdown table
         "md-tables.rkt"                 ; #343, #414, #415: pipe-table alignment, editing, sort
         "lang-scribble.rkt"             ; #419: Scribble as a Language (.scrbl or a #lang scribble line)
         "lang-docling.rkt"              ; Docling documents (JSON) shown as pages; read-only for now
         "lang-table.rkt"                ; CSV and TSV files in a grid
         "lang-plain-text.rkt"           ; plain text in the new text engine, behind a setting (Phase 3)
         "lang-markdown-engine.rkt"      ; Markdown in the new text engine (on by default)
         "lang-code-engine.rkt"          ; code files in the new text engine (on by default; E1)
         "lang-docx.rkt"                 ; Word documents (.docx) in a native view; read-only for now
         "publish-settings.rkt"          ; #424: output folder, preview target, refresh, build outside Library
         "scribble-preview.rkt"          ; #420: Preview builds a .scrbl to HTML in a sandboxed process
         "lang-pollen.rkt" "pollen-server.rkt"   ; #428: Pollen, only if installed: Language, Get Pollen, Start/Stop Server
         "annotation-panel.rkt"          ; Shared foundations item 6: the Comments panel in the right-hand slot
         "show-definition.rkt"           ; right-click > Show Definition opens where a thing was defined
         "projection-commands.rkt"       ; Open as Document, for the lists that are not documents
         "read-only-status.rkt"          ; the status bar's Read-only indicator, with the reason
         "shortcuts-file.rkt"            ; <config>/shortcuts.rkt, #lang rackmac/keymap
         "toolbar-file.rkt"              ; <config>/toolbar.rkt, #lang rackmac/toolbar; Add to Toolbar…
         "saved-searches.rkt"            ; Saved Searches…, a note of searches in the Library
         "library/drop-link.rkt"         ; #411: a file dropped into a note becomes a link
         "library/search-ui.rkt"         ; #306: Search Library… (⇧⌘F)
         "smoke.rkt"                     ; #286: RACKMAC_SMOKE=1 checks startup and exits, window unshown
         )
(provide main launch-documents!)

;; Every built-in extension (rackmac/ext/), required here only so `raco make` of the app compiles them; never
;; instantiated (the loader loads them, eval.rkt). Generated: a new ext/x.rkt or ext/x/main.rkt needs no edit here.
(require (only-in "builtin-extensions.rkt" builtin-compile-deps))
(builtin-compile-deps)

(define (main args)
  ;; Built-ins first (fast-path §3, GATE): the frame reads the sidebar, start-screen and menu-popper slots they fill.
  ;; Then the launch points, the window, the person's files and the documents (launch-documents!).
  (load-builtin-extensions!)
  (run-hook 'launch-enable)          ; rule 5: a moved feature's enable; the direct calls below go as each moves
  (enable-recent-tracking!)          ; #274: recents.rktd, off until a real run asks for it
  (enable-markdown-view-memory!)     ; #269: each note's view, remembered in recents.rktd
  (enable-autosave-recovery!)        ; #75: the autosave timer, off until a real run asks for it
  (enable-session-saving!)           ; #89: the open documents, written as tabs change and at quit
  (enable-external-change-detection!) ; #79: compare each file's stamp when the window comes to the front
  (enable-clipboard-history!)        ; #118: off until a real run asks for it
  (enable-spell-checking!)           ; #351: the system spell checker; tests use a fake one
  (enable-library-watching!)         ; #303: a watcher thread per Library folder, following the setting
  (enable-library-index!)            ; #302: opens (or rebuilds) the index, then a startup pass in a thread
  ;; Cmd+Q on macOS and Finder "Open With" arrive through these handlers.
  (application-quit-handler (lambda () (run-command/safe 'quit)))
  (application-file-handler (lambda (p) (set-current-buffer! (open-file! p))))
  ;; The application menu's About Rackmac and Settings… (⌘,; macOS shows racket/gui's
  ;; "Preferences..." under that name): racket/gui greys both out until a handler is set.
  (application-about-handler (lambda () (run-command/safe 'about)))
  (application-preferences-handler (lambda () (run-command/safe 'open-settings)))
  (define f (make-main-frame))
  (launch-documents! args #:launch-points? #t)
  (when (smoke-requested?) (exit (if (run-smoke! f args) 0 1)))
  (send f show #t)
  (focus-editor!)                    ; focus set while the window was hidden does not stick
  (refresh-appearance!)              ; #254: the system appearance is only reliable once the app is up
  (yield 'wait))

;; The person's customizations, then the documents (#:launch-points? #t from main only: tests run no launch point,
;; so no timer, watcher or spell checker starts in a test). Extensions load first, so a file whose Language
;; an extension defines (a document provider's, PLATFORM-DESIGN §10.3) opens in it when named at
;; launch, recovered or restored from the last session; before, those opened as plain text.
(define (launch-documents! args #:launch-points? [launch-points? #f])
  (when launch-points? (run-hook 'launch-before-extensions))
  (load-shortcuts-file!)             ; the person's shortcuts, before init.rkt's bind-key! (code wins)
  (load-toolbar-layout!)             ; the person's toolbar: buttons added and hidden
  (load-init!)                       ; built-in extensions, init.rkt and ext/*.rkt
  (for ([a (in-list args)]) (set-current-buffer! (open-file! a)))
  (recover-on-launch!)               ; #77: offer back anything a previous crash left behind
  (restore-session-on-launch! args)  ; #89: the last session's tabs and cursors (not when files were named)
  ;; Between restore and skip: whichever of Safety (recover, restore) and Library (skip) moves first, the order
  ;; stays recover, restore, skip (Safety's rank is lower, so its handler runs first on this point).
  (when launch-points? (run-hook 'launch-documents-opened args) (set-launch-finished!))
  (maybe-skip-start-screen!))        ; #277: honors "skip the start screen" if nothing opened above

;; Installed launch (#285): `racket -l- rackmac/app [file ...]`. From a checkout, `racket main.rkt`.
(module+ main
  (main (vector->list (current-command-line-arguments))))
