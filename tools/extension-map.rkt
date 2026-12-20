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

;; F8: the core, one module a line (what stays outside ext/ when the migration is done).
(define core-modules
  '("annotations.rkt"
    "api.rkt"
    "app.rkt"
    "appearance.rkt"
    "backup-restorers.rkt"
    "basic-document.rkt"
    "buffer-api.rkt"
    "buffer-caret.rkt"
    "buffer.rkt"
    "builtin-extensions.rkt"
    "cheatsheet.rkt"
    "command.rkt"
    "context-menu.rkt"
    "date-text.rkt"
    "definition-site.rkt"
    "doc-style.rkt"
    "docling/check.rkt"
    "docling/floats.rkt"
    "docling/format.rkt"
    "docling/json.rkt"
    "docling/markers.rkt"
    "docling/model.rkt"
    "docling/structure.rkt"
    "docling/sync.rkt"
    "document-headings.rkt"
    "document-kind.rkt"
    "document-view.rkt"
    "document.rkt"
    "docx-lib.rkt"
    "editor.rkt"
    "eval.rkt"
    "loader-info.rkt"
    "saving.rkt"
    "event-key.rkt"
    "extension-budget.rkt"
    "fileio.rkt"
    "frame.rkt"
    "fuzzy.rkt"
    "headings.rkt"
    "hook-names.rkt"
    "hook.rkt"
    "info.rkt"
    "inline-format.rkt"
    "input.rkt"
    "keymap.rkt"
    "keymap/lang/reader.rkt"
    "keymap/language.rkt"
    "keymap/shape.rkt"
    "lang-plain-text.rkt"
    "lang/rackmac.rkt"
    "lang/reader.rkt"
    "list-search.rkt"
    "markdown-api.rkt"
    "markdown-lib.rkt"
    "md-doc.rkt"
    "md-heading-state.rkt"
    "md-links.rkt"
    "md-outline.rkt"
    "md-table-model.rkt"
    "menu-registry.rkt"
    "mode.rkt"
    "modes.rkt"
    "no-front.rkt"
    "note-source.rkt"
    "owner.rkt"
    "panel.rkt"
    "panels.rkt"
    "paste-dispatch.rkt"
    "pasteboard.rkt"
    "patch.rkt"
    "picker.rkt"
    "platform.rkt"
    "projection.rkt"
    "quick-open.rkt"
    "recovery-worker.rkt"
    "recovery.rkt"
    "search.rkt"
    "services-api.rkt"
    "settings.rkt"
    "settings/grammar.rkt"
    "settings/lang/reader.rkt"
    "settings/language.rkt"
    "settings/shape.rkt"
    "show-definition.rkt"
    "smoke-registry.rkt"
    "smoke.rkt"
    "status.rkt"
    "store.rkt"
    "table/delimited.rkt"
    "table/docling.rkt"
    "table/formats.rkt"
    "table/markdown.rkt"
    "table/model.rkt"
    "table/ops.rkt"
    "text-api.rkt"
    "text-engine/caret-stops.rkt"
    "text-engine/dirty-regions.rkt"            ; generic dirty-range helper shared by spell marks and code colors
    "text-engine/document.rkt"
    "text-engine/edit-planners.rkt"
    "text-engine/engine-extensions.rkt"
    "text-engine/ext-marks.rkt"
    "text-engine/ext-transactions.rkt"
    "text-engine/layout.rkt"
    "text-engine/line-decorations.rkt"
    "text-engine/link-openers.rkt"
    "text-engine/live-docs.rkt"
    "text-engine/mark-style.rkt"
    "text-engine/note-view.rkt"
    "text-engine/role-styles.rkt"
    "text-engine/state-kind.rkt"
    "text-engine/structure-install.rkt"
    "text-engine/structure.rkt"
    "text-engine/style-sources.rkt"
    "text-engine/view-kinds.rkt"
    "text-engine/view.rkt"
    "text-first.rkt"
    "text-lib.rkt"
    "theme.rkt"
    "toolbar.rkt"
    "toolbar/lang/reader.rkt"
    "toolbar/language.rkt"
    "toolbar/shape.rkt"
    "ui/bench-list.rkt"
    "ui/bench-table.rkt"
    "ui/context-menu.rkt"
    "ui/controls/bar.rkt"
    "ui/controls/control.rkt"
    "ui/controls/field-model.rkt"
    "ui/controls/group.rkt"
    "ui/controls/list.rkt"
    "ui/controls/look.rkt"
    "ui/controls/main.rkt"
    "ui/controls/simple.rkt"
    "ui/controls/text-block.rkt"
    "ui/controls/text-field.rkt"
    "ui/controls/toolbar-button.rkt"
    "ui/definition-menu.rkt"
    "ui/gfx.rkt"
    "ui/icons.rkt"
    "ui/layout.rkt"
    "ui/palette.rkt"
    "ui/panel-view.rkt"
    "ui/projection-copy.rkt"
    "ui/settings-dialog.rkt"
    "ui/status-bar.rkt"
    "ui/tokens.rkt"
    "ui/toolbar-panel.rkt"
    "version.rkt"))

;; Every module named in the map, with its extension: (list file extension).
(define (moving-modules)
  (for*/list ([row (in-list extension-map)] [f (in-list (cdr row))]) (list f (car row))))

;; 'core, an extension's name, "tests/", or #f (in neither list), for a path relative to rackmac/.
(define (module-destination rel)
  (cond
    [(member rel core-modules) 'core]
    [(assoc rel (moving-modules)) => cadr]
    [else #f]))
