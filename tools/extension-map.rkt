#lang racket/base
;; The fast path's extension map (docs/FAST-PATH-PLAN-2026-12-19.md §1; the Feature moves lanes' file lists, lead fp):
;; every module of rackmac/ outside ext/ either moves (`extension-map`: to which extension) or stays (`core-modules`,
;; F8's list). tests/migration-test.rkt and tools/api-backlog.rkt read both; nothing else keeps a copy.
;;
;; Paths are relative to rackmac/, as they are today. When a feature moves (tools/move-feature.rkt), its rows here stay:
;; a row whose file is no longer outside ext/ simply counts nothing (F1 falls). A new core module needs a line in
;; `core-modules` (migration-test fails on a module in neither list); a module that stops existing has its line deleted.
(provide extension-map core-modules module-destination moving-modules)

;; (extension file ...): where each module goes. "tests/" is not an extension: the file leaves rackmac/ for tests/.
(define extension-map
  '(("base" "commands.rkt" "toolbar-defaults.rkt" "status-defaults.rkt" "context-defaults.rkt" "shortcuts-file.rkt"
            "toolbar-file.rkt" "projection-commands.rkt" "read-only-status.rkt")
    ("session-and-file-changes" "session.rkt" "compare.rkt" "external-change.rkt" "ui/change-banner.rkt")
    ("library" "library/api.rkt" "library/drop-link.rkt" "library/folders.rkt" "library/heading-keywords.rkt" "library/index-api.rkt" "library/index-facts.rkt"
               "library/index.rkt" "library/linked-from.rkt" "library/new-note.rkt" "library/open-recent.rkt"
               "library/outline.rkt" "library/recents.rkt" "library/search-ui.rkt" "library/search.rkt"
               "library/sidebar.rkt" "library/start-screen.rkt" "library/watch.rkt" "library/wiki-ui.rkt"
               "library/wiki.rkt" "saved-searches.rkt" "ui/outline.rkt" "ui/start-screen.rkt" "ui/sidebar.rkt")
    ("code-languages" "code/colorers.rkt" "code/colors.rkt" "code/worker.rkt" "highlight.rkt" "lang-code-engine.rkt")
    ("markdown" "md-fold.rkt" "md-format.rkt" "md-links-open.rkt" "md-lists.rkt" "md-tables.rkt" "md-toolbar.rkt"
                "md-view-commands.rkt" "md-view.rkt" "outline-structure.rkt" "lang-markdown-engine.rkt"
                "text-engine/md-engine-edit.rkt" "text-engine/md-engine-folds.rkt" "text-engine/md-engine-inline.rkt"
                "md-spell-mask.rkt"
                "text-engine/md-engine-styles.rkt" "text-engine/md-engine-view.rkt" "md-structure.rkt")
    ("find" "find-highlight.rkt" "text-engine/find-marks.rkt" "ui/find-bar.rkt")
    ("spelling" "spell-checker.rkt" "spell-engine.rkt" "spell-mac.rkt" "spell.rkt" "text-engine/spell-marks.rkt"
                "text-engine/spell-worker.rkt")
    ("tables" "lang-table.rkt" "paste-table.rkt" "table-codec.rkt" "table-document.rkt" "table-view.rkt"
              "table/csv-structure.rkt")
    ("docling" "docling-document.rkt" "docling-edit.rkt" "docling-kinds.rkt" "docling-kv.rkt" "docling-open.rkt"
               "docling-page.rkt" "docling-picture.rkt" "docling-source-page.rkt" "docling-table.rkt"
               "docling-view.rkt" "lang-docling.rkt")
    ("word" "docx-banner.rkt" "docx-comments.rkt" "docx-document.rkt" "docx-format.rkt" "docx-render.rkt"
            "docx-review.rkt" "docx-theme.rkt" "docx-view.rkt" "lang-docx.rkt")
    ("comments" "annotation-panel.rkt")
    ("text-tools" "selection-tools.rkt" "record-actions.rkt" "tools-menu.rkt")
    ("clipboard-history" "clipboard-history.rkt")
    ("templates" "templates.rkt" "insert-date.rkt")
    ("export" "office.rkt" "pandoc.rkt" "pdf-export.rkt")
    ("publishing" "lang-pollen.rkt" "lang-scribble.rkt" "pollen-detect.rkt" "pollen-server.rkt" "preview-sanitize.rkt"
                  "publish-settings.rkt" "scribble-build.rkt" "scribble-preview.rkt" "scribble-worker.rkt")))

;; F8: the core, one module a line (what stays outside ext/ when the migration is done), each with a one-phrase
;; reason (decisions §10: what every document needs whatever its format, plus what must work with every extension left
;; out). "leaves by F9" marks a format's module still here until its move. A new line brings its reason; reasons only,
;; never reorder (other sessions delete lines).
(define core-modules
  '("annotations.rkt"                     ; the comment model every document kind shares
    "api.rkt"                             ; the public API extensions and init files require
    "app.rkt"                             ; the app's launch: window, launch points, loader
    "appearance.rkt"                      ; light or dark, for every window
    "backup-restorers.rkt"                ; recovery: restores a backup into its Language (crash recovery is core, §10)
    "basic-document.rkt"                  ; the document provider base every kind builds on
    "buffer-api.rkt"                      ; the tab/document seam the API and extensions use
    "buffer-caret.rkt"                    ; the seam's low part: text and caret of any tab
    "buffer.rkt"                          ; a tab: name, file, Language, document
    "builtin-extensions.rkt"              ; the loader: finds the built-in extensions
    "cheatsheet.rkt"                      ; the shortcut table, from the command registry
    "command.rkt"                         ; the command registry every menu and key goes through
    "context-menu.rkt"                    ; the right-click registry (no GUI)
    "date-text.rkt"                       ; today's date as text, for the core and any extension
    "definition-site.rkt"                 ; where each command, setting and key was defined
    "doc-style.rkt"                       ; the document style sheet (Word's page setting leaves: hardening item 5)
    "docling/check.rkt"                   ; leaves by F9 when its format goes: Docling (§10)
    "docling/floats.rkt"                  ; leaves by F9 when its format goes: Docling (§10)
    "docling/format.rkt"                  ; leaves by F9 when its format goes: Docling (§10)
    "docling/json.rkt"                    ; leaves by F9 when its format goes: Docling (§10)
    "docling/markers.rkt"                 ; leaves by F9 when its format goes: Docling (§10)
    "docling/model.rkt"                   ; leaves by F9 when its format goes: Docling (§10)
    "docling/structure.rkt"               ; leaves by F9 when its format goes: Docling (§10)
    "docling/sync.rkt"                    ; leaves by F9 when its format goes: Docling (§10)
    "document-headings.rkt"               ; leaves by F9 when its format goes: Markdown out of the core (to rackmac-markdown/)
    "document-kind.rkt"                   ; what the active tab is, for the menus (registry: hardening item 1)
    "document-view.rkt"                   ; documents shown in a view of their own
    "document.rkt"                        ; the names every document kind shares
    "docx-lib.rkt"                        ; leaves by F9 when its format goes: Word (§10)
    "editor.rkt"                          ; global editor state: tabs, current tab, echo area
    "eval.rkt"                            ; the loader and live evaluation
    "loader-info.rkt"                     ; the loader's safe reads and actions for core code (eval.rkt is private)
    "saving.rkt"                          ; save and the quit sequence every window needs, with any extension left out (Base's cut)
    "event-key.rkt"                       ; a GUI key event as a normalized key
    "extension-budget.rkt"                ; says which extension is slow or failed
    "fileio.rkt"                          ; file bytes to text and back, lossless
    "frame.rkt"                           ; the main window
    "fuzzy.rkt"                           ; fuzzy matching for the picker
    "headings.rkt"                        ; the outline's heading providers (Markdown's parse leaves with Markdown out of the core)
    "hook-names.rkt"                      ; the core's hooks and their arguments (feature hooks leave: hardening item 2)
    "hook.rkt"                            ; named hooks and launch points
    "info.rkt"                            ; the package: makes rackmac/ the collection
    "inline-format.rkt"                   ; Bold, Italic, Link for any Language that names the local
    "input.rkt"                           ; key events to commands
    "keymap.rkt"                          ; keys and keymaps
    "keymap/lang/reader.rkt"              ; reader for #lang rackmac/keymap (the shortcuts file)
    "keymap/language.rkt"                 ; the shortcuts file's language
    "keymap/shape.rkt"                    ; one entry of the shortcuts file
    "lang-plain-text.rkt"                 ; plain text: the Language every file can open in
    "lang/rackmac.rkt"                    ; #lang rackmac, the extension language
    "lang/reader.rkt"                     ; reader for #lang rackmac
    "list-search.rkt"                     ; finding in a list that is not a document
    "markdown-api.rkt"                    ; leaves by F9 when its format goes: Markdown out of the core (becomes ext/markdown's api.rkt)
    "markdown-lib.rkt"                    ; leaves by F9 when its format goes: Markdown out of the core (deleted in its part 2)
    "md-doc.rkt"                          ; leaves by F9 when its format goes: Markdown out of the core (to ext/markdown/)
    "md-heading-state.rkt"                ; leaves by F9 when its format goes: Markdown out of the core (split; parse to rackmac-markdown/)
    "md-links.rkt"                        ; leaves by F9 when its format goes: Markdown out of the core (to rackmac-markdown/)
    "md-outline.rkt"                      ; leaves by F9 when its format goes: Markdown out of the core (to ext/markdown/)
    "md-table-model.rkt"                  ; leaves by F9 when its format goes: Markdown out of the core (to ext/markdown/)
    "menu-registry.rkt"                   ; the menu bar's registries (no GUI)
    "mode.rkt"                            ; major and minor modes
    "modes.rkt"                           ; the built-in modes (racket-mode leaves with Code languages)
    "no-front.rkt"                        ; never take keyboard focus in tests and smokes
    "note-source.rkt"                     ; where the notes a command can ask for come from
    "owner.rkt"                           ; extension bookkeeping: what each one registered, for unload
    "panel.rkt"                           ; panel descriptions
    "panels.rkt"                          ; the window's right-hand slot
    "paste-dispatch.rkt"                  ; paste converters for rich clipboard contents
    "pasteboard.rkt"                      ; reads the system clipboard's rich kinds
    "patch.rkt"                           ; the one patch library
    "picker.rkt"                          ; the one picker: palette, quick open, switchers
    "platform.rkt"                        ; platform detection and the config folder
    "projection.rkt"                      ; lists that are not documents
    "quick-open.rkt"                      ; Quick Open's project search (approved core, lead fp2)
    "recovery.rkt"                        ; crash recovery: backups written, kept and offered (core by the owner, §10)
    "search.rkt"                          ; find/replace matching, shared by Find and the Library
    "services-api.rkt"                    ; the shared services extensions use
    "settings.rkt"                        ; the one settings system
    "settings/grammar.rkt"                ; the settings file's grammar
    "settings/lang/reader.rkt"            ; reader for #lang rackmac/settings
    "settings/language.rkt"               ; the settings file's language
    "settings/shape.rkt"                  ; one entry of the settings file
    "show-definition.rkt"                 ; Show Definition for commands, settings and keys
    "smoke-registry.rkt"                  ; the smoke checks extensions add
    "smoke.rkt"                           ; the startup smoke test
    "status.rkt"                          ; the status-bar registry (no GUI)
    "store.rkt"                           ; corruption-safe preference files
    "table/delimited.rkt"                 ; CSV and TSV on the table model (goes to Tables when F8's final numbers are set)
    "table/docling.rkt"                   ; leaves by F9 when its format goes: Docling (to ext/docling/model/)
    "table/formats.rkt"                   ; the table format registry
    "table/markdown.rkt"                  ; pipe tables on the table model (goes to Markdown when F8's final numbers are set)
    "table/model.rkt"                     ; the generic table model
    "table/ops.rkt"                       ; operations on a table
    "text-api.rkt"                        ; the text model's public library
    "text-engine/caret-stops.rkt"         ; where the caret may stop past hidden text
    "text-engine/dirty-regions.rkt"            ; generic dirty-range helper shared by spell marks and code colors
    "text-engine/document.rkt"            ; the engine document every Language uses
    "text-engine/edit-planners.rkt"       ; the view's edit slots, by document kind
    "text-engine/engine-extensions.rkt"   ; the registry of engine extensions
    "text-engine/ext-marks.rkt"           ; extensions' decorations as marks
    "text-engine/ext-transactions.rkt"    ; extensions' transaction filters and fields
    "text-engine/layout.rkt"              ; the engine's layout
    "text-engine/line-decorations.rkt"    ; decorations kept line by line
    "text-engine/link-openers.rkt"        ; who opens a followed link
    "text-engine/live-docs.rkt"           ; every shared document still open
    "text-engine/mark-style.rkt"          ; how the view draws a mark
    "text-engine/note-view.rkt"           ; which view a note shows in
    "text-engine/role-styles.rkt"         ; the style words for roles
    "text-engine/state-kind.rkt"          ; which kind of engine document a state is
    "text-engine/structure-install.rkt"   ; installs a Language's structure provider
    "text-engine/structure.rkt"           ; a document's structure field (Markdown's provider leaves with Markdown out of the core)
    "text-engine/style-sources.rkt"       ; the view's change notifier and style sources
    "text-engine/view-kinds.rkt"          ; what the view draws for an unknown decoration
    "text-engine/view.rkt"                ; the engine's view
    "text-first.rkt"                      ; reading and patching text-first files
    "text-lib.rkt"                        ; the rackmac-text library, found for the app
    "theme.rkt"                           ; colors, faces and size
    "toolbar.rkt"                         ; the toolbar registry (no GUI)
    "toolbar/lang/reader.rkt"             ; reader for #lang rackmac/toolbar
    "toolbar/language.rkt"                ; the toolbar file's language
    "toolbar/shape.rkt"                   ; one entry of the toolbar file
    "ui/bench-list.rkt"                   ; the painted list
    "ui/bench-table.rkt"                  ; the painted table
    "ui/context-menu.rkt"                 ; builds right-click menus
    "ui/controls/bar.rkt"                 ; Rackmac's own controls (custom controls, 2026-12-13)
    "ui/controls/control.rkt"             ; Rackmac's own controls (custom controls, 2026-12-13)
    "ui/controls/field-model.rkt"         ; Rackmac's own controls (custom controls, 2026-12-13)
    "ui/controls/group.rkt"               ; Rackmac's own controls (custom controls, 2026-12-13)
    "ui/controls/list.rkt"                ; Rackmac's own controls (custom controls, 2026-12-13)
    "ui/controls/look.rkt"                ; Rackmac's own controls (custom controls, 2026-12-13)
    "ui/controls/main.rkt"                ; Rackmac's own controls (custom controls, 2026-12-13)
    "ui/controls/simple.rkt"              ; Rackmac's own controls (custom controls, 2026-12-13)
    "ui/controls/text-block.rkt"          ; Rackmac's own controls (custom controls, 2026-12-13)
    "ui/controls/text-field.rkt"          ; Rackmac's own controls (custom controls, 2026-12-13)
    "ui/controls/toolbar-button.rkt"      ; Rackmac's own controls (custom controls, 2026-12-13)
    "ui/definition-menu.rkt"              ; the Show Definition item
    "ui/gfx.rkt"                          ; the drawing layer
    "ui/icons.rkt"                        ; the line icons
    "ui/layout.rkt"                       ; layout metrics
    "ui/palette.rkt"                      ; the command palette and cheat sheet
    "ui/panel-view.rkt"                   ; draws panel descriptions
    "ui/projection-copy.rkt"              ; Copy from a list that is not a document
    "ui/settings-dialog.rkt"              ; the Settings dialog
    "ui/status-bar.rkt"                   ; the status bar
    "ui/tokens.rkt"                       ; design tokens
    "ui/toolbar-panel.rkt"                ; the toolbar row
    "version.rkt"))                       ; the public API's version

;; Every module named in the map, with its extension: (list file extension).
(define (moving-modules)
  (for*/list ([row (in-list extension-map)] [f (in-list (cdr row))]) (list f (car row))))

;; 'core, an extension's name, "tests/", or #f (in neither list), for a path relative to rackmac/.
(define (module-destination rel)
  (cond
    [(member rel core-modules) 'core]
    [(assoc rel (moving-modules)) => cadr]
    [else #f]))
