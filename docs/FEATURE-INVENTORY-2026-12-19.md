# Wave 7 · INVENTORY: what each core feature takes from the core (2026-12-19)

Read-only survey for wave 9 ("Everything, after Markdown"). Snapshot: local `main` at `9549192`. Nothing in the repo was
edited; the scratch tools and data are in `wave7-inventory-scripts/` next to this file (`README.txt` says how they run; `feat.py` defines
the feature rows; they ran on a copy of `rackmac*/`, `tools/` and `main.rkt`, so nothing was compiled in the checkout). The stock `tools/api-backlog.rkt`, run on
that copy, gives **R1 = 53** (Markdown 18, Docling 18, Word 8, Languages 9) and 61 feature modules: it reproduces the lead's
number, so my copy is the same code.

## 0. The four findings that matter most

1. **Wave 7 itself has outside edges the plan does not name (I grepped the current plan and all of `lead-w7-order.md`).**
   Next move first: **MD-1 moves `md-engine-inline.rkt` into `ext/`, and `lang-plain-text.rkt` (core, every tab's root
   Language) requires it for `set-all-buffers!`.** Likewise `md-links-open.rkt` (MD-1) requires `library/wiki-ui.rkt` for
   `follow-wiki!` (not on `api.rkt`; `library-index-resolve-wiki` is, but the opening and the "ask when two notes match" are in
   `wiki-ui`), so MD-1 needs that function public before it can be written against `rackmac/api` alone. For MD-2/MD-3:
   `status-defaults.rkt` and `templates.rkt` take `markdown-view-label` and `set-markdown-view!` from `md-view.rkt`;
   `docling-page.rkt` takes 12 style-vocabulary names (`fx`, `plain-fx`, `fx->text-style`, `apply-role` …) from
   `md-engine-styles.rkt`; `md-view.rkt` takes `find-recent`, `recent-entry-view`, `set-recent-view!` from `library/recents.rkt`;
   `md-format`, `md-fold`, `md-view-commands` require `document-kind.rkt`; `lang-markdown-engine.rkt` requires `recovery.rkt`
   (`register-backup-restorer!`) and `lang-plain-text.rkt`; `app.rkt` takes `enable-markdown-view-memory!` from `md-view.rkt`
   (a launch step: wave 7's own case of finding 4); `md-table-model.rkt`, which MD-LIB makes public, requires `table/ops.rkt` and
   `table/markdown.rkt` (so the Tables library cannot be refused or moved without it). `tools/layers.rkt` forbids "nothing
   requires a built-in extension", so each edge into a *moving* Markdown module (§6, first table) must be broken in wave 7, and
   each edge from a moving module into another feature (§6, second table) needs its target public first. The plan names the
   `text-engine/document.rkt` requires and the `md-view` edge between MD-2 and MD-3, nothing else. **`outline-structure.rkt`
   (157 lines, Promote/Demote heading, Move Section) is in no wave 7 row**; I would put it in MD-2 and give MD-3 the style
   vocabulary.
2. **A small service set unblocks most small features, and it is not on any wave 7 piece.** 54 private identifiers in eight
   pure or shell modules (`platform.rkt` 4, `editor.rkt` 10, `mode.rkt` 12, `command.rkt` 12, `fileio.rkt` 4, `keymap.rkt` 7,
   `hook.rkt` 1, `owner.rkt` 4) are taken by 6 to 12 of the 19 feature blocks (Markdown's included) each (`mac?`: 8 blocks, `report-error!`: 7,
   `run-command/safe`: 6, `mode-chain`/`mode-name`: 6, `config-dir`: 6, `engine-document-of`: 6, `register-undo!`: 5). One S piece
   in MD-LIB's mould ("SERVICES") precedes everything else.
3. **The inverse edges are the real blocker for the engine-bound features.** Find, Spelling, Compare/file-change, Clipboard,
   Show Definition and the document kinds are not only *using* the core; the core *requires them*: `text-engine/document.rkt`
   requires `find-marks.rkt` and `spell-marks.rkt` (and has a `set-find-marks!` method), `view.rkt` requires `spell-marks.rkt`
   and special-cases the `'match` and `'spelling` mark kinds (`view.rkt:451`), `frame.rkt` requires `ui/find-bar.rkt`,
   `external-change.rkt` and `ui/change-banner.rkt`, `commands.rkt` requires `paste-dispatch.rkt` and `show-definition.rkt`,
   `app.rkt` requires all of them, and the chrome (`ui/settings-dialog`, `status-bar`, `toolbar-panel`) requires
   `show-definition`/`definition-menu`. Moving such a feature means turning the core's call into a registry (the REGIONS
   pattern: one slot becomes a list with an `owner.rkt` undo). The single slots to convert: `register-sidebar!`,
   `register-start-screen!`, `set-file-drop-handler!`, `set-editor-menu-popper!`, `set-start-screen-probe!`, and the engine's
   Language registry in `lang-plain-text.rkt` (`register-engine-language!`, `engine-load!`, `engine-new-tab!`, `engine-restore!`,
   `engine-save`), which `lang-code-engine`, `lang-docling` and `lang-table` all call.
4. **Launch.** Every feature is a static `require` of `app.rkt`, so all of it loads on every launch today; `app.rkt`'s `main`
   also calls nine `enable-*!` functions (spell, Library watch and index, session, autosave, external change, clipboard,
   recents) *before* `launch-documents!` runs `load-init!`. An extension therefore needs a launch hook (or must enable itself
   at load). Rough in-process instantiate times on a compiled copy put Word apart (about 60 ms, the Cocoa `ffi/unsafe/objc`
   path) from Docling (8), Tables (5) and Publishing (12); Library, Find, Spelling and Markdown were **not** measurable this way (their modules
   are already in `frame.rkt`'s, `api.rkt`'s or `text-engine/document.rkt`'s closure); the machine was loaded (the baseline swung 2.3 to 3.7 s) so treat that as
   a pointer for MD-1's proper measurement, not a number. If the owner's 50 ms budget binds, the features worth loading on
   demand (by file kind or command) are Word, Docling and Publishing; that needs a lazy-extension mechanism no piece has.

Also: **#584 can close** (§4). The **Assistant has no code** (`docs/ASSISTANT-DESIGN.md` is a proposal for E21; no module
exists; `library/search.rkt` and `library/wiki.rkt` say its tools will call them), so there is nothing to move: its needs are
met by keeping the Library functions public. **Matters-like services are already extensions** (`ext/matters.rkt` 251,
`ext/tags.rkt` 52).

## 1. Which modules are features

`layer-of` puts 104 modules in `features` and 38 in `formats` (141 under `rackmac/` plus `main.rkt`), 25,795 lines. R1's
tool counts 61 of them. Feature code also sits in other layers: `pure` (`docling/*`, `table/*`, `library/index-facts`,
`md-outline`, `md-table-model`, `date-text`), `engine` (`text-engine/find-marks`, `spell-marks`, `spell-worker`, the four
`md-engine-*`), `shell` (`annotations.rkt`, the Comments model). Counting those too, **149 modules / 28,944 lines belong to
a feature**; 129 modules / 24,843 lines to a non-Markdown one. Today's ratchet R1 sees none of Library, Find, Spelling,
Comments, Tables (beyond four files), Export, Recovery, Publishing, Templates, Clipboard, Text tools. **Wave 9 should add a
wider ratchet** (call it R1w: feature modules of the rows below outside `ext/`; 129 today; a library made public, as MD-LIB does for Markdown, stops counting, as in R1) or R1 cannot fall while those move.

Not features (app plumbing; they stay, and why): `main.rkt`, `app.rkt` (startup, requires everything; loses requires as
features move), `frame.rkt` (the window: tabs, rows, menu bar), `eval.rkt`, `api.rkt`, `lang/*` (the boundary itself),
`hook-names.rkt`, `no-front.rkt`, `smoke.rkt`, `panels.rkt` (right-hand slot), `context-menu.rkt` and `ui/context-menu.rkt`
(registry and popup), `ui/status-bar`, `ui/toolbar-panel`, `ui/panel-view`, `ui/bench-table`, `ui/settings-dialog`,
`ui/palette` (generic chrome drawn from registries), `appearance.rkt` (OS theme following; could be an S extension, but it
only drives the theme token set). **Libraries, not features:** `doc-style.rkt` (the style sheet shared by Word, Docling and
Markdown). **Not plumbing, but not a named feature either, so they go last:** `commands.rkt` (1,198 lines, 74
`define-command`s: the base File/Edit/View commands; 70 private ids from 24 modules; splits into `ext/` files by theme),
`status-defaults.rkt`, `toolbar-defaults.rkt`, `context-defaults.rkt` (default chrome registered through the public API:
already extension-shaped; their blockers are `document-kind` and `md-view`). The full list is in Appendix A.

Markdown (wave 7) is one block, listed once with its piece (so it is not a wave 9 row): `md-*` and `markdown-lib.rkt`,
`text-engine/md-engine-{inline,folds,styles,view,edit}`, and `outline-structure.rkt` (20 modules, 4,101 lines; `lang-markdown-engine.rkt` 59, MD-2's, is counted in the plain-text Languages row); MD-LIB takes
`md-doc`, `md-links`, `md-heading-state`, `md-outline`, `md-table-model`, `markdown-lib`; MD-1 `md-engine-inline`,
`md-links-open`; MD-2 `md-lists`, `md-format`, `md-tables`, `md-toolbar`, `md-view-commands`, `lang-markdown-engine`; MD-3
`md-engine-folds/-styles/-view/-edit`, `md-fold`, `md-view`; **no piece: `outline-structure.rkt`**.

## 2. The table (one row per feature)

"Takes" = distinct identifiers the feature's modules take from a private core module that `api.rkt` does not export, by
`uses-of` over all of its modules: `core ids / core modules required`; `lib` = ids from `text-lib.rkt`, `markdown-lib.rkt`,
`docx-lib.rkt`; `pub` = ids it takes that `api.rkt` already exports. "After wave 7" = core ids / lib ids that no Markdown
module also takes, i.e. what is left once VIEW-API, TEXT-API, MD-LIB and REGIONS export what Markdown takes (this assumes
those pieces export exactly Markdown's set, as their rows say). **The column over-credits wave 7 for the service names**: it
subtracts `mac?`, `windows?`, `current-document`, `large-file-threshold`, `register-menu-scope!` and similar, which Markdown's modules
take but which no wave 7 piece exports. Either MD-2 needs that slice of SERVICES and MENUS first, or read the column as an upper
bound on what wave 7 leaves out. "Hot" = code on the keystroke path; "Launch" = loaded by
`app.rkt`'s static requires (all are, unless noted). Sizes: S = under about 400 lines and few inbound edges; M = up to 1,500
or engine-bound; L = over 2,000 or a native view.

| # | Feature | Modules / lines | Takes (core ids / modules; lib; pub) | After wave 7 (core / lib) | What the API still lacks | Wave 7 piece that helps | Hot | Size | Order |
|---|---|---|---|---|---|---|---|---|---|
| 1 | **Publishing** (Scribble, Pollen) | 9 / 1,804 | 8 / 4; 0; 29 | 7 / 0 | `owner.rkt`'s `make-extension`, `unload-extension!`, `current-extension` (Pollen is a separate optional extension); `register-undo!`; `make-keymap/pairs`; `mode-chain`, `mode-name`; `report-error!`; `library-folder-paths` (Library) | none (SERVICES) | no | S–M | 1 |
| 2 | **Clipboard and paste** (clipboard history, paste converters, pasteboard) | 3 / 162 | 3 / 3; 0; 3 | 2 / 0 | `report-error!`, `register-undo!`, `mac?`; inverse: `commands.rkt` requires `paste-dispatch` for `convert-paste`, `paste-table` (Tables) registers converters and reads the pasteboard: make the converter registry and `pasteboard-*` public | none | paste only | S | 2 |
| 3 | **Export** (Word via pandoc, PDF) | 3 / 333 | 5 / 5; 0; 16 | 3 / 0 | `engine-document-of`, `buffer-text`, `token`, `prose-face`, `mac?`; `text-document?` kind predicate; Library's `wiki-export-text` | **H5** (export registry; it owns these files) | no | S after H5 | 3 |
| 4 | **Text tools** (selection tools, Record Actions, Show Definition, cheat sheet, Tools menu) | 6 / 713 | 19 / 7; 5 (direct `rackmac-markdown`); 45 | 19 / 0 | command internals (`command-menu`, `-label`, `-order`, `command-name`, `command-wraps`, `default-key-strings`, `extending-selection?`, `set-command-recorder!`), `definition-site`/`definition-opener`, `register-submenu!`; inverse: settings dialog, status bar, toolbar and `commands.rkt` call `show-definition`/`definition-menu` (a hook or registry) | none (WRAP/Repeat landed the recorder) | no | S for selection tools and Record Actions; M for Show Definition | 4 (S parts), 12 (Show Definition) |
| 5 | **Templates and dates** | 3 / 325 | 7 / 5; 0; 16 | 5 / 0 | `config-dir`, `mac?`, `windows?`, `launch!` (from `commands.rkt`), `register-submenu!`, `report-error!`; Library's `selected-library-folder`, `sanitize-note-filename`, `confirm-add-folder-first?`; `md-view`'s `set-markdown-view!` (a Markdown edge) | none | no | S | 5 (after the Library twin) |
| 6 | **Comments** (panel; model stays) | 2 / 751 | 18 / 9; 1; 17 | 18 / 0 | the model (`annotations.rkt`: `make-annotation`, providers, `register-annotation-provider!`, anchors) as a public module; `map-position`, `edit` (`patch.rkt`); `panel-view-for`, `row`, `tree-view` (`panel.rkt`); `safe-write-bytes!`; `date-time-string` (Templates) | none; panel API exists (H1) | yes: `text-changed` maps anchors | S–M | 6 |
| 7 | **Code Languages** | 5 / 779 | 17 / 9; 29; 5 | 9 / 3 | `register-tab-engine!`, `set-engine-claimer!`, the engine-Language registry (`register-engine-language!`, `engine-load!` …), `engine-document-of`, `doc-dispatch!`, `shared-doc-state`, `register-engine-extension!`, `register-style-source!`, `text-style`; `register-backup-restorer!` (Recovery) | VIEW-API (extension, style source), TEXT-API (the 29); colorer API done (#584) | yes: per-edit colorer request + worker | M | 7 |
| 8 | **Spelling** | 6 / 905 | 16 / 11; 40; 14 | 10 / 2 | `add-context-provider!`, `register-submenu!`, `command-checked`, `command-menu-label`, `mode-chain`, `large-file-threshold`, `messages-buffer?`, `hidden-at` (caret stops), `engine-document-of`, `doc-dispatch!`, `shared-doc-state`; inverse: `document.rkt` and `view.rkt` require `spell-marks`; the view special-cases `'spelling` (a public `decoration-style #:underline 'wavy` already exists, so it can become an ordinary extension decoration set) | VIEW-API, TEXT-API (the 40) | yes: `text-changed` schedule, marks map every edit | M | 8 |
| 9 | **Tables and CSV** | 11 / 3,870 | 20 / 9; 27; 26 | 15 / 13 | `structure-*` (`structure-field`, `structure-provider-transaction`, `full-structure-report` …), `make-shared-doc`, `doc-watch!`, `doc-dispatch!`, `decode-file`/`encode-text`, `register-menu-scope!`, `mode-chain`; the native grid (`table-view.rkt`, NSTableView through ffi); Docling's `table/docling.rkt` edge; `paste-dispatch`/`pasteboard` (row 2) | VIEW-API partially | yes in CSV tabs: structure reparse per edit | M–L | 9 |
| 10 | **Never lose work** (recovery, session, `external-change`) | 3 / 732 | 24 / 12; 3; 18 | 24 / 1 | `visible-buffers`, `generated-tab-mode`, `claimed-engine-language/ancestors`, `find-buffer-by-path`, `mode-for-path`, `store-ref/set!`, `config-dir`, `safe-write-bytes!`, controls and dialog layout (`dialog-border`, `dialog-spacing`), `enable-no-front!`; **`register-backup-restorer!` is called by four Language modules**, so it must be public first; launch hooks (`recover-on-launch!`, `restore-session-on-launch!`) | none | `text-changed` marks dirty; autosave timer | M | 10 |
| 11 | **Compare and file-change** | 3 / 348 | 11 / 6; 0; 9 | 11 / 0 | a "bar" slot above the document for banners (frame.rkt's `main-change-banner`); controls (`button-control%`, `bar-label-control%`), `bar-border`, `bar-spacing`; `reload-buffer!`, `placeholder-buffer?`, `messages-buffer?`, `buffer-text`, `decode-file`; inverse: `frame.rkt` requires `external-change` and `change-banner`, `app.rkt` `enable-external-change-detection!` | none | `text-changed` (cheap) | M | 11 |
| 12 | **Find and Replace** | 4 / 548 | 13 / 6; 17; 6 | 11 / 1 | the find bar's host slot and controls (6 control ids, `bar-*`), `current-document`, `text-model<%>`, `document-supports?`, `dispatch-key-event`; a public **mark kind** for matches (the view draws `'match` with a "current match" rule); `set-find-marks!` on the engine document; inverse: `frame.rkt` requires `find-bar%` and exports `find!`, `replace-current!`, `replace-all!`, `show-find-bar!`; `document.rkt` requires `find-marks` | VIEW-API (extension, marks), REGIONS no; **CURSORS owns `ui/find-bar.rkt`** | yes: marks map every edit while a search is active | M | 13 (after CURSORS) |
| 13 | **Library** (folders, index, sidebar, start screen, search, wiki links, recents, new note, drop link, Linked From, Outline panel, Saved Searches) | 21 / 4,621 | 95 / 25; 42; 95 | 84 / 9 | panels already partly public; missing: `register-sidebar!`, `register-start-screen!`, `set-sidebar-shown!`, `main-sidebar`, `set-file-drop-handler!`, `register-submenu!`, `ui/layout` (18 constants), `ui/gfx` (11), `panel.rkt` internals (17), headings (`buffer-headings`, `headings-provider-for`), `build-popup-menu`, `store`, `fuzzy-filter*`, `find-buffer-by-path`, `no-document-open?`, controls (4), `launch!`, `reveal-argv`; inverse: `api.rkt` re-exports `library/index-api`, `app.rkt` calls four of its functions (`enable-library-index!`, `enable-library-watching!`, `enable-recent-tracking!`, `maybe-skip-start-screen!`), `ui/bench-table` requires `ui/sidebar`, Templates, Export, Publishing, Markdown's `md-view` and `md-links-open` require `recents`, `folders`, `wiki-ui` | none (MD-LIB gives `markdown-lib`) | light: `wiki-ui` `text-changed` for `[[` | L (three pieces) | 14 |
| 14 | **Docling** | 20 / 5,493 | 38 / 11; 56; 33 (+47 from other features: Tables 20, Comments 13, Markdown 12) | 24 / 19 | replace kinds (`register-replace-kind!`), style sources, engine extension, `ui/gfx` (8), `doc-style` (6), headings provider (6), `doc-dispatch!`, `view-clipboard-reader/writer`, `engine-document%`, `make-engine-state`, `engine-document-of`, `make-anchor`, `anchor-locator`, `token`, `make-keymap/pairs`, `register-command!`, `register-backup-restorer!`, `register-annotation-provider!`; the Markdown style vocabulary (`md-engine-styles`' `fx`); the Docling model as a public library | VIEW-API (kinds, extensions, gfx), TEXT-API, REGIONS (#435) | yes in a Docling page: edit filters, style source, drawing | L | 15 |
| 15 | **Word (.docx)** | 10 / 2,469 (+ `rackmac-docx/` 5,655, the library) | 26 / 11; 94 (`docx-lib`); 34 | 25 / 94 | a **docx twin of MD-LIB** (94 ids); controls and tokens for the banner (`bar-label-control%`, `button-control%`, `contrast-ratio`, `token-hex`, `set-appearance!`), `register-menu-group-scope!`, `register-submenu!`, `command-checked`, headings provider, anchors, `docx-page-appearance`/`page-paper` (`doc-style`), `event->key`; `docx-document?` and other kind predicates the core asks; the NSTextView host (`ui-parent` is public) | none (H5 may need `document->…` for export) | no (native NSTextView) | L | 16 |
| 16 | **Core Languages and base commands** (`lang-plain-text`, `lang-engines`, `commands.rkt`, the three `*-defaults`, config files `shortcuts-file`/`toolbar-file` and their `#lang` modules, document providers `document-kind`, `projection`, `text-first`, `basic-document`, `read-only-status`) | `lang-plain-text` 163, `lang-engines` 7 + `commands.rkt` 1,198 + defaults 157 + config files 343 + providers 418 | 15/8, 32/10, 18/10 | 10, 32, 17 | the engine-Language registry public; kind predicates as an open registry (the core hard-codes `docling-page?`, `code-language?`, `table-document?`, `docx-document?` in `frame.rkt`, `commands.rkt`, `status-defaults`); settings grammar (`parse-settings`, 13 ids), toolbar layout setters (6), `definition-site`; `lang-plain-text.rkt` is every tab's last resort ("a registration gone missing is an error"), so the root Language stays in core and only its registry opens | none | `commands` yes (every command runs through `run-command`) | M each, 4 pieces | 17 |

Rows 1 to 5 are small, independent and need only the SERVICES and MENUS pieces below. Rows 13 to 15 are the three large ones.
Row 12's size reflects that CURSORS edits the same find bar. Row 3 needs H5 first (H5 only builds a registry in core; the
move of `office.rkt`, `pdf-export.rkt` and `pandoc.rkt` into `ext/` is then S).

### API pieces the table asks for (none is in wave 7 or 8 today)

| Piece | What | Features served | Size, model |
|---|---|---|---|
| **SERVICES** | one public module (re-exports with contracts, MD-LIB's mould, accessors bare where measured): `platform` (`mac?`, `windows?`, `config-dir`, `current-platform`), `report-error!`, `run-command/safe`, mode readers (`mode-chain`, `mode-name`, `mode-display-name`, `find-mode`, `mode-for-path`), `fileio` (`decode-file`, `decode-text`, `encode-text`, `safe-write-bytes!`), editor lookups (`find-buffer-by-path`, `no-document-open?`, `current-document`, `visible-buffers`, `messages-buffer?`, `placeholder-buffer?`, `reload-buffer!`, `buffer-text`, `large-file-threshold`), `store-ref/set!`, `patch` (`edit`, `apply-edits`, `map-position`), the `owner.rkt` extension handles | 12 of the 19 blocks | S, Sonnet |
| **MENUS** | `register-submenu!`, `register-menu-scope!`, `register-menu-group-scope!`, `command-checked`, `command-menu-label`, `add-context-provider!`; the single-slot registrars (`register-sidebar!`, `register-start-screen!`, `set-file-drop-handler!`, `set-editor-menu-popper!`) become lists with `owner.rkt` undo (REGIONS' pattern) | Library, Spelling, Templates, Text tools, Tables, Word | S–M, Sonnet |
| **ENGINE-LANGUAGE** | the engine-Language registry of `lang-plain-text.rkt`, `register-tab-engine!`, `set-engine-claimer!`, `engine-document%`/`make-engine-state`/`engine-document-of`, `doc-dispatch!`, `shared-doc-state`, `make-shared-doc`, `doc-watch!`, the structure-provider extras, `register-backup-restorer!`, `view-clipboard-reader/writer`. (VIEW-API gives kinds, style sources and extensions; this is the document half.) | Code, Docling, Tables, Recovery, Spelling | M, Opus |
| **CHROME** | own-drawn controls (`ui/controls/main.rkt`: button, label, checkbox, text field, list), `ui/layout` and `ui/tokens` read-only, a "bar" slot above or below the document (find bar, change banner, Word banner), sidebar section and start-screen registration, painted lists; drawing through `ui/gfx` is VIEW-API's (owner Q2) | Find, Compare, Recovery, Word, Library, Docling | L, Opus |
| **DOC-KINDS** | the kind predicates the core calls become an open registry (`document-kind.rkt`), plus `text-first-read/write!`, `list-projection<%>`, `note-projection-focus!` | row 16, Word, Tables, Docling | M |
| **LIBRARY TWINS** (one S–M piece each, MD-LIB's mould) | `docx-api` (94 ids), `docling-api` (the eight `docling/*` modules, 2,292 lines), `table-api` (`table/model`, `ops`, `delimited`, `formats`, `markdown`, `csv-structure`, `table-codec`), `annotations-api`, `library-api` (`folders`, `recents`, `wiki`, `search`, `index-facts`, with `index-api` already in `api.rkt`) | Word, Docling, Tables, Comments, Library, Templates | S–M each, Sonnet |
| **LIFECYCLE** | a launch hook and a lazy-extension rule (load on first use of a file kind or command), so the nine `enable-*!` calls and the 50 ms budget can be met | Library, Recovery, Spelling, Word, Docling | S–M |

## 3. Each feature's library part (stays public in core) and feature part (moves)

A module's "GUI-free" label alone is not the test: `lang-table`, `md-lists` and `docling-edit` are GUI-free but register
commands and hooks when instantiated. I took the library part to be what a firm's extension would call without
registering anything; module-level registrations per feature (commands, hooks, `register-*`, settings, modes) are in
Appendix B's first table.

**Checked:** over `edges.tsv`, no module of the "stays" column may require a module of the "moves" column (a library cannot need
an extension), and `api.rkt` already requires four feature modules (`document-kind`, `basic-document`, `library/index-api`,
`code/colorers`), which therefore cannot move. That check changed the Library, Code and Compare rows below. Module-level
registrations in a "stays" module: `library/folders` (a setting and three commands), `library/wiki` (a setting), `doc-style` (a
setting), `annotations` (one hook), `table/csv-structure` (a structure provider): each registers something at load, so each is
"library" only in the sense that the registration is core's own, not an extension's.

| Feature | Library part (stays, made public) | Feature part (moves into `ext/`) |
|---|---|---|
| Word | `rackmac-docx/` (24 modules, 5,655 lines) through a new `docx-api` (the shim `docx-lib.rkt`, 94 ids); `doc-style.rkt` (shared style sheet) | `docx-view` 833 (native NSTextView), `docx-document` 444, `docx-format`, `docx-review`, `docx-comments`, `docx-banner`, `docx-render`, `docx-theme`, `lang-docx` |
| Docling | `docling/{model,json,structure,sync,format,floats,markers,check}` (2,292, pure) and `table/docling.rkt` (268) through `docling-api` | `docling-view` 1,070, `docling-page` 560, `docling-kinds`, `docling-edit`, `docling-document`, `docling-source-page`, `docling-table`, `docling-picture`, `docling-kv`, `docling-open`, `lang-docling` |
| Code Languages | `code/colorers.rkt` (already public through `api.rkt`) **and the key-to-style map in `code/colors.rkt`** (`code-style-key`, `code-key-style`: `colorers.rkt` requires it, so `colors.rkt` must be split), `highlight.rkt` token keys | the engine extension and marks of `code/colors.rkt`, `code/worker.rkt`, `lang-code-engine.rkt`; `modes.rkt`'s `racket-mode` stays with the shell |
| Tables and CSV | `table/{model,ops,delimited,formats,markdown}`, `csv-structure`, `table-codec` (2,454) through `table-api`; `md-table-model` is MD-LIB's | `table-document` 464, `table-view` 483 (NSTableView), `lang-table` 194, `paste-table` 275 |
| Library | **`index.rkt` 776 (SQLite) and `new-note.rkt` 137 stay**: `index-api.rkt` (which `api.rkt` requires and `ext/matters` and `ext/tags` use through `library-index-*`) requires both; so do `index-facts` 183, `folders` 180 (its settings and its three commands split off), `recents` 131 (shared by Templates, Publishing, Export, Markdown), `wiki.rkt` 118 and `search.rkt` 66 (each requires `index.rkt`; `search.rkt` also requires `saved-searches.rkt` 242, so that stays too); about 1,950 lines. `outline.rkt` 93 requires `ui/outline.rkt`, so it moves with it unless the painted-list constants it takes are split out | `watch` 261, `sidebar` 692 and `ui/sidebar` 528, `start-screen` 143 and `ui/start-screen` 287, `ui/outline` 254, `search-ui`, `wiki-ui`, `open-recent`, `drop-link`, `linked-from`, `outline`; about 2,700 lines. The index's *enabling* (`enable-library-index!`, a startup thread) is a LIFECYCLE call |
| Find and Replace | `search.rkt` (pure matching, 97) | `ui/find-bar` 342, `find-highlight` 61, `text-engine/find-marks` 48 |
| Spelling | `spell-checker.rkt` 39 (what not to check), `spell-worker` 99 | `spell` 159, `spell-engine` 270, `spell-mac` 107 (ffi), `text-engine/spell-marks` 231 |
| Templates and dates | `date-text.rkt` (pure 19) | `templates` 274, `insert-date` 32 |
| Comments | `annotations.rkt` 485 (the model, in the shell layer; it keeps one `text-changed` hook that maps anchors, and requires only `date-text.rkt`) through `annotations-api` | `annotation-panel.rkt` 266; `docx-comments` and Docling's registration stay with their features |
| Publishing | `pollen-detect` 88, `preview-sanitize` 527, `scribble-build` 263 (pure functions) | `publish-settings` 39 (four `define-setting`s: a feature registers its own settings), `lang-scribble`, `lang-pollen`, `pollen-server`, `scribble-preview`, `scribble-worker` |
| Export | `pandoc.rkt` (finding pandoc, 65) | `office.rkt`, `pdf-export.rkt` (after H5) |
| Compare and file-change | none: `external-change.rkt` 196 requires `recovery.rkt` (`snapshot-buffer!`), so it moves in the Recovery piece or `snapshot-buffer!` joins Recovery's public service | `compare.rkt`, `ui/change-banner`, `external-change.rkt` |
| Recovery and session | the store (`recovery.rkt`'s snapshot format) and `register-backup-restorer!` | the autosave timer, dialogs, `session.rkt` |
| Clipboard and paste | `paste-dispatch` (converter registry), `pasteboard` (rich reads) | `clipboard-history` |
| Text tools | `definition-site.rkt` (pure, core) | `selection-tools`, `record-actions`, `show-definition`, `cheatsheet`, `tools-menu` |

## 4. Issue #584 ("Extension code Languages need an engine colorer")

**It can close.** `fcd6dac` is on `main` and on `origin/main` (the issue's "not yet pushed" is stale). Read, not re-run
(I ran no test, per the prompt):

- `api.rkt:16-17` and `:171-188` export `register-code-colorer!`, `lexer-colorer`, `whole-text-colorer`, `token-type-key`
  under contracts; the colorer goes when the extension unloads.
- `docs/examples/ini-language.rkt` requires only `rackmac/api` and is "a complete example"; the README's "Coloring a code
  Language" (`README.md:134-170`) documents it, and says `define-mode` no longer has `#:highlighter`.
- `tests/code-engine-test.rkt:314-338` loads that example through `load-extension!`, checks `code-colorer-registered?`, the
  mark spans after open and after an edit, no "open without coloring" message, and that unloading removes the Language and
  its colorer; `:340` does the same for `whole-text-colorer`; `:356-395` covers a Language with no colorer (uncolored, said
  once) and a `make` that raises.
- The issue's trigger, "before `text%` is removed", is past: no code in `rackmac/` uses `text%` (three comments mention it).
- One example converted: the only other example with `define-mode` is `key-value-document.rkt`, a document provider, not a
  code Language.

What is left is not #584's: (a) a lexer with seven values (mode in and out) is unsupported, by design, and documented;
(b) a colorer's own error goes to Racket's log, not the Activity log (documented); (c) only six color keys exist; (d) the
colorer covers `prog-mode` descendants only, so a Language that is a child of `text-mode` or `markdown-mode` and wants spans
needs VIEW-API's style sources; (e) the *built-in* code Languages cannot become an extension until the engine-Language
registry is public (row 7). I would close #584 with that list in the comment, and file one issue for (e) when wave 9 is
planned. No issue filed or closed by me.

## 5. Proposed order of wave 9

API pieces first (the first four can run side by side: they own different files; each is S unless noted).

1. **SERVICES** (S, Sonnet): nothing else can start without it.
2. **MENUS** (S–M, Sonnet), **LIBRARY TWINS** `annotations-api`, `docx-api` (S each, Sonnet; they edit only `eval.rkt`'s data
   lists, `layers.rkt`'s public list and the contract test, like MD-LIB and TEXT-API: **one at a time, after TEXT-API**).
3. **ENGINE-LANGUAGE** (M, Opus) after VIEW-API; **CHROME** (L, Opus) after CURSORS and VIEW-API (both own `view.rkt`;
   CHROME and CURSORS both touch `ui/find-bar.rkt` and frame rows); **DOC-KINDS**; **LIFECYCLE**; the remaining twins
   (`docling-api`, `table-api`, `library-api`).

Feature moves, smallest and most independent first (each also lists what it needs beyond SERVICES):

| Order | Feature | Needs | Size |
|---|---|---|---|
| 1 | Publishing | SERVICES | S–M |
| 2 | Clipboard and paste | SERVICES (+ converter registry public) | S |
| 3 | Export | H5, SERVICES | S |
| 4 | Text tools: selection tools, Record Actions | SERVICES | S |
| 5 | Templates and dates | SERVICES, MENUS, `library-api` | S |
| 6 | Comments panel | `annotations-api`, panel API | S–M |
| 7 | Code Languages | ENGINE-LANGUAGE, VIEW-API, TEXT-API | M |
| 8 | Spelling | MENUS, VIEW-API, TEXT-API | M |
| 9 | Tables and CSV | `table-api`, ENGINE-LANGUAGE, DOC-KINDS | M–L |
| 10 | Recovery and session (with `external-change.rkt`, which requires it) | ENGINE-LANGUAGE (backup restorers), CHROME, LIFECYCLE | M |
| 11 | Compare and file-change | CHROME (bars), SERVICES, Recovery's public `snapshot-buffer!` | M |
| 12 | Text tools: Show Definition | the chrome's call becomes a hook | M |
| 13 | Find and Replace | CHROME, VIEW-API, after CURSORS | M |
| 14 | Library (three pieces: services and index; sidebar and start screen; search, wiki links, new note) | `library-api`, CHROME, MENUS, LIFECYCLE | L |
| 15 | Docling | `docling-api`, `table-api`, ENGINE-LANGUAGE, CHROME, `annotations-api`, VIEW-API | L |
| 16 | Word | `docx-api`, CHROME, DOC-KINDS, `annotations-api`, LIFECYCLE (lazy) | L |
| 17 | Core Languages, defaults, config files, providers, `commands.rkt` split | DOC-KINDS, everything above | M each |

Why this order: rows 1 to 6 depend on no engine work and only a few services; rows 7 to 9 depend on the document half of
the API; rows 10, 11, 13 touch `frame.rkt` rows and need bars; Library is large and everything small reads it (Templates,
Export, Publishing, Markdown's `md-view` and `md-links-open`), so its *library part* (the twin) comes early and its
*feature part* late. Docling reads Tables' and Comments' libraries (`table/docling.rkt`, `table/formats.rkt` read Docling's
JSON), so those twins come first. Safety features (Recovery, Compare) go after the API has had a few first-party users,
because an extension that fails to load must not leave a person without crash recovery: say in the brief how a failed
load of these is surfaced. R1w counts all of it; R1, R2, R3, R4, R5 only fall.

## 6. Markdown edges across the boundary (what wave 7 must break or make public)

Markdown modules that **move** (MD-1: `md-engine-inline`, `md-links-open`; MD-2: `md-lists`, `md-format`, `md-tables`,
`md-toolbar`, `md-view-commands`, `lang-markdown-engine`; MD-3: `md-engine-folds/-styles/-view/-edit`, `md-fold`, `md-view`)
versus modules that **stay** under MD-LIB (`md-doc`, `md-links`, `md-heading-state`, `md-outline`, `md-table-model`,
`markdown-lib`; public through `markdown-api`). An edge into a staying module is not a wave 7 break.

**Into a moving module, from outside Markdown (must be broken in wave 7):**

| From | Requires | Takes |
|---|---|---|
| `lang-plain-text.rkt` | `md-engine-inline` (MD-1) | `set-all-buffers!` |
| `app.rkt` | `md-view`, `md-view-commands`, `md-links-open`, `md-lists`, `md-format`, `md-tables`, `md-toolbar`, `md-fold`, `lang-markdown-engine` (and `outline-structure`) | effect only, except `enable-markdown-view-memory!` from `md-view` |
| `text-engine/document.rkt` | `md-engine-edit`, `-folds`, `-inline`, `-styles` | `md-visible-text`, `md-view-effect`, `md-view-transaction`, `state-md-view` (named by the plan) |
| `status-defaults.rkt` | `md-view`, `md-view-commands` | `markdown-view-label` |
| `templates.rkt` | `md-view` | `set-markdown-view!` |
| `docling-page.rkt` | `md-engine-styles` | 12: `fx`, `plain-fx`, `fx->mark-style`, `fx->text-style`, `apply-role` … |
| `lang-engines.rkt` | `lang-markdown-engine` | effect only |
| `docx-format.rkt` | `md-format` | none |
| `outline-structure.rkt` | `md-view-commands` (and, staying, `md-doc`, `md-outline`) | in no row |

**Out of a moving module, into another feature (the target must be public first):**

| From | Requires | Takes |
|---|---|---|
| `md-links-open.rkt` (MD-1) | `library/wiki-ui.rkt` | `follow-wiki!` |
| `md-view.rkt` (MD-3) | `library/recents.rkt` | `find-recent`, `recent-entry-view`, `set-recent-view!` |
| `md-format`, `md-fold`, `md-view-commands` | `document-kind.rkt` | kind predicates (`document-open?`, `editable-document?`, `markdown-note?`) |
| `lang-markdown-engine.rkt` | `recovery.rkt`, `lang-plain-text.rkt` | `register-backup-restorer!`, the engine-Language registry |
| `md-table-model.rkt` (public via MD-LIB) | `table/ops.rkt`, `table/markdown.rkt` | the pure table operations |

**Into a staying module (not a break):** `spell-engine` and `selection-tools` → `md-doc`; `library/index` → `md-heading-state`;
`library/wiki-ui` → `md-links`; `patch.rkt`, `document-headings.rkt`, `text-engine/structure.rkt`, `smoke.rkt`,
`library/index-facts.rkt`, `spell-checker.rkt` → `markdown-lib`. They stay valid as long as MD-LIB's public module exports what
they take (`current-md-document`, `heading-state-keyword-list`, `resolve-link` are worth checking against it).

## 7. What the scripts could not see

- **Method sends.** `uses-of` sees identifiers, not `(send frame ...)`/`(send doc ...)`. Counting `(send ` in the feature
  modules: Library 205, Word 144, Docling 132, Tables 113, Find 82, Recovery 42, Document providers 41, Markdown 38, Spelling
  29. These are the real coupling to `frame`, document and view objects and are *not* in the "takes" numbers; Library, Word,
  Docling and Tables will need more API than the table says.
- **`lazy-require` and `dynamic-require`:** `spell.rkt` → `spell-mac.rkt`; `md-doc.rkt` → `buffer-api.rkt`; `ui/palette.rkt`
  → `library/index-api.rkt`; `editor.rkt` → `lang-engines.rkt` (the tab-engine modules, loaded at the first tab);
  `md-engine-styles.rkt:582` → `view-kinds.rkt`; `eval.rkt`; `scribble-worker.rkt` (a subprocess).
- **Requires for effect:** `app.rkt` requires about 50 modules for their registrations; they use no identifier. `edges.tsv`
  (every compiled require) carries them; Appendix C is derived from it.
- **Non-public hooks** (the `#f` rows of `hook-names.rkt`: `echo`, `focus-editor`, `docx-reprojected`, `recording-changed`,
  `docling-*`, `markdown-view-changed` …) are used by name in `'...` quotes: 8 uses in Word, 6 in Docling, 5 in Tables, 5 in
  Markdown, 5 in Document providers, 4 in Library. They are an undeclared API: a public hook list or a typed internal event is
  part of "making it public".
- **Commands and settings used by name** (`run-command 'x`, `setting-ref 'x`): not seen, and a command moved into an extension
  changes who owns the name.
- **Direct `racket/gui` and ffi use**: a feature module that requires `racket/gui` directly (Library 13 modules, Word 5, Docling 6,
  Tables 3, Spelling 3) is not API-blocked by it (an extension may require Racket libraries) but the `platform-lint-test`
  list of macOS-only modules names files by path, so a moved file needs its entry moved too.
- **Run-time behaviour:** whether `load-init!` ordering lets an `ext/` file register before the first tab opens (several
  modules register at instantiation and `app.rkt` opens documents after `load-init!`; today's `ext/matters.rkt` works, but no
  Language or engine extension is built-in yet).
- **The numbers are by static `require`; the in-process timing is rough** (one process, a loaded machine, minimum of three) and covers only features outside the baseline's closure (Word, Docling, Publishing, Tables, Templates, Text tools, Comments); Library, Find, Spelling, Markdown and Compare are *not measured*.
- **The 94 `docx-lib` ids and the text-lib ids** are counted per identifier as `uses-of` reports them; TEXT-API and MD-LIB
  list exactly Markdown's ids, so "after wave 7" assumes that and is a floor, not a guarantee.
- Not run: `tools/sweep.rkt`, any test, `raco make` of the repo; no GUI was driven.

## 8. What I would file (not filed)

- Close #584 with §4's list; one new issue: "built-in code Languages cannot move to an extension: the engine-Language registry
  (`register-tab-engine!`, `set-engine-claimer!`, `register-engine-language!`) is private".
- A wave 9 plan section and brief set from §5; MD-2's row gains `outline-structure.rkt`; MD-LIB or MD-3 names the
  style-vocabulary edge from `docling-page.rkt` and the other outside requires in §6.
- A wider ratchet R1w (129 modules today) and the layer-lint's list of plumbing modules (the 24 `features`/`formats` modules in
  no row, Appendix A) so that the ratchet's denominator is explicit.
- `docs/EXTENSION-API-BACKLOG.md`: a wave 9 section from this note's tables, once the lead accepts them.


## Appendix A: modules per feature (layer by `layer-of`, lines; `gui` = requires racket/gui or racket/draw directly, `ffi` = ffi/unsafe*, `P` = header says Pure (no GUI))

**Word (.docx)** (10 modules, 2469 lines)

`docx-banner.rkt` [formats] 83 gui, `docx-comments.rkt` [formats] 220, `docx-document.rkt` [formats] 444 gui, `docx-format.rkt` [formats] 239 gui, `docx-lib.rkt` [libs] 19, `docx-render.rkt` [formats] 127, `docx-review.rkt` [formats] 260 gui, `docx-theme.rkt` [formats] 82, `docx-view.rkt` [formats] 833 gui ffi, `lang-docx.rkt` [features] 162

**Docling** (20 modules, 5493 lines)

`docling-document.rkt` [formats] 51, `docling-edit.rkt` [formats] 200, `docling-kinds.rkt` [formats] 203 gui, `docling-kv.rkt` [formats] 21, `docling-open.rkt` [formats] 136 gui, `docling-page.rkt` [formats] 560, `docling-picture.rkt` [formats] 29, `docling-source-page.rkt` [formats] 172 gui, `docling-table.rkt` [formats] 166 gui, `docling-view.rkt` [formats] 1070 gui, `docling/check.rkt` [formats] 104, `docling/floats.rkt` [pure] 122, `docling/format.rkt` [pure] 172 P, `docling/json.rkt` [pure] 349 P, `docling/markers.rkt` [pure] 81 P, `docling/model.rkt` [pure] 285 P, `docling/structure.rkt` [pure] 291 P, `docling/sync.rkt` [pure] 888 P, `lang-docling.rkt` [features] 325 gui, `table/docling.rkt` [pure] 268 P

**Code Languages** (5 modules, 779 lines)

`code/colorers.rkt` [formats] 251, `code/colors.rkt` [formats] 179, `code/worker.rkt` [formats] 73, `highlight.rkt` [features] 24, `lang-code-engine.rkt` [features] 252 gui

**Tables and CSV** (11 modules, 3870 lines)

`lang-table.rkt` [features] 194, `paste-table.rkt` [features] 275 gui, `table-codec.rkt` [formats] 290, `table-document.rkt` [formats] 464 gui, `table-view.rkt` [formats] 483 gui ffi, `table/csv-structure.rkt` [formats] 443, `table/delimited.rkt` [pure] 324 P, `table/formats.rkt` [pure] 207 P, `table/markdown.rkt` [pure] 189 P, `table/model.rkt` [pure] 484 P, `table/ops.rkt` [pure] 517

**Library** (21 modules, 4621 lines)

`library/drop-link.rkt` [features] 60, `library/folders.rkt` [features] 180 gui, `library/index-api.rkt` [features] 107, `library/index-facts.rkt` [pure] 183 P, `library/index.rkt` [features] 776 gui, `library/linked-from.rkt` [features] 80, `library/new-note.rkt` [features] 137 gui, `library/open-recent.rkt` [features] 41 gui, `library/outline.rkt` [features] 93, `library/recents.rkt` [features] 131, `library/search-ui.rkt` [features] 125 gui, `library/search.rkt` [features] 66, `library/sidebar.rkt` [features] 692 gui, `library/start-screen.rkt` [features] 143 gui, `library/watch.rkt` [features] 261 gui, `library/wiki-ui.rkt` [features] 117 gui, `library/wiki.rkt` [features] 118, `saved-searches.rkt` [features] 242 gui, `ui/outline.rkt` [features] 254 gui, `ui/sidebar.rkt` [features] 528 gui, `ui/start-screen.rkt` [features] 287 gui

**Find and Replace** (4 modules, 548 lines)

`find-highlight.rkt` [features] 61 gui, `search.rkt` [features] 97, `text-engine/find-marks.rkt` [engine] 48, `ui/find-bar.rkt` [features] 342 gui

**Spelling** (6 modules, 905 lines)

`spell-checker.rkt` [features] 39, `spell-engine.rkt` [features] 270 gui, `spell-mac.rkt` [features] 107 ffi, `spell.rkt` [features] 159 gui, `text-engine/spell-marks.rkt` [engine] 231, `text-engine/spell-worker.rkt` [engine] 99

**Templates and dates** (3 modules, 325 lines)

`date-text.rkt` [pure] 19 P, `insert-date.rkt` [features] 32, `templates.rkt` [features] 274 gui

**Comments** (2 modules, 751 lines)

`annotation-panel.rkt` [features] 266 gui, `annotations.rkt` [shell] 485

**Publishing (Scribble, Pollen)** (9 modules, 1804 lines)

`lang-pollen.rkt` [features] 186, `lang-scribble.rkt` [features] 152, `pollen-detect.rkt` [features] 88, `pollen-server.rkt` [features] 303 gui, `preview-sanitize.rkt` [features] 527, `publish-settings.rkt` [features] 39, `scribble-build.rkt` [features] 263, `scribble-preview.rkt` [features] 120 gui, `scribble-worker.rkt` [features] 126

**Export (Word, PDF, pandoc)** (3 modules, 333 lines)

`office.rkt` [features] 111 gui, `pandoc.rkt` [features] 65, `pdf-export.rkt` [features] 157 gui

**Compare and file-change** (3 modules, 348 lines)

`compare.rkt` [features] 114, `external-change.rkt` [features] 196, `ui/change-banner.rkt` [features] 38 gui

**Never lose work (recovery, session)** (3 modules, 732 lines)

`recovery-worker.rkt` [features] 54, `recovery.rkt` [features] 552 gui, `session.rkt` [features] 126

**Clipboard and paste** (3 modules, 162 lines)

`clipboard-history.rkt` [features] 75, `paste-dispatch.rkt` [features] 31, `pasteboard.rkt` [features] 56 gui ffi

**Text tools and macros** (6 modules, 713 lines)

`cheatsheet.rkt` [features] 34, `record-actions.rkt` [features] 180, `selection-tools.rkt` [features] 314 gui, `show-definition.rkt` [features] 119, `tools-menu.rkt` [features] 40 gui, `ui/definition-menu.rkt` [features] 26 gui

**Outline and sections (Markdown leftovers)** (20 modules, 4101 lines)

`markdown-lib.rkt` [libs] 19, `md-doc.rkt` [formats] 38, `md-fold.rkt` [formats] 45, `md-format.rkt` [formats] 349 gui, `md-heading-state.rkt` [formats] 123, `md-links-open.rkt` [formats] 38 gui, `md-links.rkt` [formats] 60, `md-lists.rkt` [formats] 109, `md-outline.rkt` [pure] 56 P, `md-table-model.rkt` [pure] 216 P, `md-tables.rkt` [formats] 160, `md-toolbar.rkt` [formats] 44, `md-view-commands.rkt` [formats] 43, `md-view.rkt` [formats] 79, `outline-structure.rkt` [features] 157, `text-engine/md-engine-edit.rkt` [engine] 1042, `text-engine/md-engine-folds.rkt` [engine] 433, `text-engine/md-engine-inline.rkt` [engine] 313 gui, `text-engine/md-engine-styles.rkt` [engine] 732, `text-engine/md-engine-view.rkt` [engine] 45

**Languages: plain text, engines** (3 modules, 229 lines)

`lang-engines.rkt` [features] 7, `lang-markdown-engine.rkt` [features] 59, `lang-plain-text.rkt` [features] 163

**Config files (keymap, toolbar, settings langs)** (10 modules, 343 lines)

`keymap/lang/reader.rkt` [features] 4, `keymap/language.rkt` [features] 19, `keymap/shape.rkt` [pure] 36, `settings/lang/reader.rkt` [features] 4, `settings/language.rkt` [features] 19, `shortcuts-file.rkt` [features] 116, `toolbar-file.rkt` [features] 101, `toolbar/lang/reader.rkt` [features] 4, `toolbar/language.rkt` [features] 17, `toolbar/shape.rkt` [features] 23

**Document providers and surfaces** (7 modules, 418 lines)

`basic-document.rkt` [features] 152 gui, `document-kind.rkt` [shell] 122, `projection-commands.rkt` [features] 40 gui, `projection.rkt` [shell] 24, `read-only-status.rkt` [features] 26, `text-first.rkt` [features] 34, `ui/projection-copy.rkt` [shell] 20 gui

**Left in core: features/formats/shell-layer modules in no feature row** (36)

`api.rkt` [features] 280, `app.rkt` [features] 103, `appearance.rkt` [features] 114, `buffer-api.rkt` [shell] 655, `buffer-caret.rkt` [shell] 44, `buffer.rkt` [shell] 232, `commands.rkt` [features] 1198, `context-defaults.rkt` [features] 11, `context-menu.rkt` [features] 80, `doc-style.rkt` [formats] 98, `editor.rkt` [shell] 324, `eval.rkt` [features] 304, `frame.rkt` [features] 809, `fuzzy.rkt` [shell] 52, `headings.rkt` [shell] 82, `hook-names.rkt` [features] 68, `input.rkt` [shell] 100, `lang/rackmac.rkt` [features] 34, `lang/reader.rkt` [features] 3, `menu-registry.rkt` [shell] 58, `modes.rkt` [shell] 40, `no-front.rkt` [features] 16, `panels.rkt` [features] 128, `picker.rkt` [shell] 279, `smoke.rkt` [features] 157, `status-defaults.rkt` [features] 121, `status.rkt` [shell] 41, `toolbar-defaults.rkt` [features] 25, `toolbar.rkt` [shell] 138, `ui/bench-table.rkt` [features] 307, `ui/context-menu.rkt` [features] 68, `ui/palette.rkt` [features] 194, `ui/panel-view.rkt` [features] 371, `ui/settings-dialog.rkt` [features] 138, `ui/status-bar.rkt` [features] 222, `ui/toolbar-panel.rkt` [features] 321


## Appendix B: module-level registrations, method sends and non-public hook uses per feature (a grep; indicative)

| feature | define-command | add-hook! | register-/add-/set- | define-setting | define-mode | `(send ` | non-public hook uses |
|---|---|---|---|---|---|---|---|
| Word (.docx) | 25 | 1 | 17 | 0 | 1 | 144 | 8 |
| Docling | 23 | 4 | 26 | 3 | 1 | 132 | 6 |
| Code Languages | 0 | 6 | 10 | 0 | 1 | 11 | 0 |
| Tables and CSV | 14 | 3 | 7 | 0 | 1 | 113 | 5 |
| Library | 17 | 2 | 6 | 7 | 0 | 205 | 4 |
| Find and Replace | 0 | 0 | 1 | 0 | 0 | 82 | 1 |
| Spelling | 4 | 7 | 10 | 1 | 0 | 29 | 1 |
| Templates and dates | 4 | 0 | 1 | 1 | 0 | 1 | 0 |
| Comments | 3 | 2 | 2 | 0 | 0 | 17 | 2 |
| Publishing (Scribble, Pollen) | 5 | 0 | 2 | 4 | 1 | 13 | 0 |
| Export (Word, PDF, pandoc) | 3 | 0 | 0 | 2 | 0 | 24 | 0 |
| Compare and file-change | 1 | 0 | 0 | 0 | 0 | 25 | 3 |
| Never lose work (recovery, session) | 0 | 0 | 0 | 2 | 0 | 42 | 0 |
| Clipboard and paste | 0 | 0 | 0 | 1 | 0 | 1 | 0 |
| Text tools and macros | 12 | 0 | 3 | 1 | 0 | 12 | 3 |
| Outline and sections (Markdown leftovers) | 40 | 9 | 28 | 2 | 0 | 38 | 5 |
| Languages: plain text, engines | 0 | 2 | 11 | 0 | 2 | 24 | 1 |
| Config files (keymap, toolbar, settings langs) | 1 | 2 | 2 | 0 | 0 | 3 | 0 |
| Document providers and surfaces | 2 | 3 | 5 | 0 | 0 | 41 | 5 |

### Private identifiers each feature takes, by core module (`uses-of` over all of its modules; `public-already` = taken but exported by `api.rkt`; LIB = from a library shim; `other-feature` = from another feature's modules)

```
## Word (.docx): 10 modules, 2469 lines; public-already 34; CORE private ids 26 from 11 core modules; LIB ids 94 from 1 modules; OTHER-FEATURE ids 13 from 2 features
   core rackmac/command.rkt [pure] (4): command-checked command-checked? command-menu-label run-command/safe
   core rackmac/ui/tokens.rkt [engine] (4): contrast-ratio current-appearance set-appearance! token-hex
   core rackmac/ui/controls/main.rkt [engine] (3): bar-label-control% button-control% focus-margin
   core rackmac/keymap.rkt [pure] (3): keymap-bind! lookup-key make-keymap
   core rackmac/ui/layout.rkt [pure] (2): bar-border bar-spacing
   core rackmac/document.rkt [pure] (2): anchor-locator make-anchor
   core rackmac/menu-registry.rkt [shell] (2): register-menu-group-scope! register-submenu!
   core rackmac/doc-style.rkt [formats] (2): docx-page-appearance page-paper
   core rackmac/headings.rkt [shell] (2): doc-heading register-headings-provider!
   core rackmac/platform.rkt [pure] (1): mac?
   core rackmac/input.rkt [shell] (1): event->key
   LIB rackmac/docx-lib.rkt (94)
   other-feature Comments: 12 ids
   other-feature Document providers and surfaces: 1 ids
## Docling: 20 modules, 5493 lines; public-already 33; CORE private ids 38 from 11 core modules; LIB ids 56 from 1 modules; OTHER-FEATURE ids 47 from 5 features
   core rackmac/ui/gfx.rkt [engine] (8): draw-image-scaled! draw-text! fill-rect! measure-gfx stroke-line! stroke-rect! text-extent text-width
   core rackmac/text-engine/view-kinds.rkt [engine] (6): line-layout line-style register-replace-kind! register-style-source! style-font text-style-color
   core rackmac/doc-style.rkt [formats] (6): doc-style-fg doc-style-italic? doc-style-size document-style document-style-size space-before-lines
   core rackmac/headings.rkt [shell] (6): doc-heading doc-heading-end doc-heading-level doc-heading-start doc-heading-text register-headings-provider!
   core rackmac/text-engine/view.rkt [engine] (3): doc-dispatch! view-clipboard-reader view-clipboard-writer
   core rackmac/text-engine/document.rkt [engine] (3): engine-document% engine-document-of make-engine-state
   core rackmac/document.rkt [pure] (2): anchor-locator make-anchor
   core rackmac/ui/tokens.rkt [engine] (1): token
   core rackmac/command.rkt [pure] (1): register-command!
   core rackmac/text-engine/engine-extensions.rkt [engine] (1): register-engine-extension!
   core rackmac/keymap.rkt [pure] (1): make-keymap/pairs
   LIB rackmac/text-lib.rkt (56)
   other-feature Outline and sections (Markdown leftovers): 12 ids
   other-feature Comments: 13 ids
   other-feature Never lose work (recovery, session): 1 ids
   other-feature Languages: plain text, engines: 1 ids
   other-feature Tables and CSV: 20 ids
## Code Languages: 5 modules, 779 lines; public-already 5; CORE private ids 17 from 9 core modules; LIB ids 29 from 1 modules; OTHER-FEATURE ids 7 from 3 features
   core rackmac/mode.rkt [pure] (7): all-modes find-mode mode-chain mode-display-name mode-name mode-role text-codec
   core rackmac/text-engine/view-kinds.rkt [engine] (2): register-style-source! text-style
   core rackmac/text-engine/view.rkt [engine] (2): doc-dispatch! shared-doc-state
   core rackmac/owner.rkt [pure] (1): register-undo!
   core rackmac/text-engine/engine-extensions.rkt [engine] (1): register-engine-extension!
   core rackmac/modes.rkt [shell] (1): code-keymap
   core rackmac/text-engine/document.rkt [engine] (1): engine-document-of
   core rackmac/buffer.rkt [shell] (1): set-engine-claimer!
   core rackmac/editor.rkt [shell] (1): register-tab-engine!
   LIB rackmac/text-lib.rkt (29)
   other-feature Spelling: 1 ids
   other-feature Languages: plain text, engines: 5 ids
   other-feature Never lose work (recovery, session): 1 ids
## Tables and CSV: 11 modules, 3870 lines; public-already 26; CORE private ids 20 from 9 core modules; LIB ids 27 from 1 modules; OTHER-FEATURE ids 12 from 4 features
   core rackmac/text-engine/structure.rkt [engine] (5): full-structure-report structure-field structure-provider-transaction structure-report structure-tree
   core rackmac/text-engine/view.rkt [engine] (4): doc-dispatch! doc-watch! make-shared-doc shared-doc-state
   core rackmac/fileio.rkt [pure] (3): decode-file decode-text encode-text
   core rackmac/keymap.rkt [pure] (2): lookup-key make-keymap/pairs
   core rackmac/mode.rkt [pure] (2): mode-chain mode-name
   core rackmac/frame.rkt [features] (1): register-menu-scope!
   core rackmac/command.rkt [pure] (1): run-command/safe
   core rackmac/platform.rkt [pure] (1): mac?
   core rackmac/input.rkt [shell] (1): event->key
   LIB rackmac/text-lib.rkt (27)
   other-feature Document providers and surfaces: 1 ids
   other-feature Languages: plain text, engines: 2 ids
   other-feature Clipboard and paste: 4 ids
   other-feature Docling: 5 ids
## Library: 21 modules, 4621 lines; public-already 95; CORE private ids 95 from 25 core modules; LIB ids 42 from 1 modules; OTHER-FEATURE ids 6 from 2 features
   core rackmac/ui/layout.rkt [pure] (18): filter-row-height focus-width list-chevron list-chevron-gap list-chevron-left list-indent list-inset list-marker list-pad list-row-pad radius-md radius-sm section-header-height start-action-gap start-action-height start-column-max start-row-height start-side
   core rackmac/panel.rkt [pure] (17): flatten-rows panel-action-default? panel-action-enabled? panel-action-proc panel-actions panel-name panel-title panel-view panels-for-place row row-cells row-data tree-view view-empty view-kind view-refresh-on view-rows
   core rackmac/ui/gfx.rkt [engine] (11): ->gfx canvas-gfx draw-text! fill-path! fill-rect! gfx-set-smoothing! stroke-line! stroke-rect! stroke-rounded-rect! text-extent text-width
   core rackmac/frame.rkt [features] (9): main-sidebar register-sidebar! register-start-screen! register-submenu! set-file-drop-handler! set-sidebar-shown! show-start-screen! sidebar-shown? start-screen-shown?
   core rackmac/headings.rkt [shell] (6): buffer-headings doc-heading-level doc-heading-start doc-heading-text doc-heading? headings-provider-for
   core rackmac/document-headings.rkt [pure] (5): doc-heading-level doc-heading-start doc-heading-text document-headings inlines->text
   core rackmac/commands.rkt [features] (3): launch! quick-open-fallback! reveal-argv
   core rackmac/platform.rkt [pure] (3): config-dir mac? windows?
   core rackmac/context-menu.rkt [features] (3): context-item-command context-item-group context-items
   core rackmac/store.rkt [pure] (2): store-ref store-set!
   core rackmac/ui/context-menu.rkt [features] (2): build-popup-menu context-click-event?
   core rackmac/editor.rkt [shell] (2): find-buffer-by-path no-document-open?
   core rackmac/patch.rkt [pure] (2): apply-edits edit
   core rackmac/fuzzy.rkt [shell] (1): fuzzy-filter*
   core rackmac/hook.rkt [pure] (1): report-error!
   core rackmac/fileio.rkt [pure] (1): decode-file
   core rackmac/command.rkt [pure] (1): run-command/safe
   core rackmac/ui/controls/look.rkt [engine] (1): focus-margin
   core rackmac/ui/controls/simple.rkt [engine] (1): label-control%
   core rackmac/ui/controls/list.rkt [engine] (1): list-control%
   core rackmac/ui/controls/text-field.rkt [engine] (1): text-field-control%
   core rackmac/input.rkt [shell] (1): dispatch-key-event
   core rackmac/ui/tokens.rkt [engine] (1): token
   core rackmac/ui/icons.rkt [engine] (1): icon-path
   core rackmac/theme.rkt [engine] (1): ui-font
   LIB rackmac/markdown-lib.rkt (42)
   other-feature Outline and sections (Markdown leftovers): 2 ids
   other-feature Document providers and surfaces: 4 ids
## Find and Replace: 4 modules, 548 lines; public-already 6; CORE private ids 13 from 6 core modules; LIB ids 17 from 1 modules; OTHER-FEATURE ids 0 from 0 features
   core rackmac/ui/controls/main.rkt [engine] (6): bar-label-control% button-control% checkbox-control% focus-margin icon-button-control% text-field-control%
   core rackmac/document.rkt [pure] (2): document-supports? text-model<%>
   core rackmac/ui/layout.rkt [pure] (2): bar-border bar-spacing
   core rackmac/text-engine/engine-extensions.rkt [engine] (1): register-engine-extension!
   core rackmac/editor.rkt [shell] (1): current-document
   core rackmac/input.rkt [shell] (1): dispatch-key-event
   LIB rackmac/text-lib.rkt (17)
## Spelling: 6 modules, 905 lines; public-already 14; CORE private ids 16 from 11 core modules; LIB ids 40 from 3 modules; OTHER-FEATURE ids 2 from 2 features
   core rackmac/command.rkt [pure] (4): command-checked command-checked? command-menu-label run-command/safe
   core rackmac/text-engine/view.rkt [engine] (2): doc-dispatch! shared-doc-state
   core rackmac/mode.rkt [pure] (2): mode-chain mode-name
   core rackmac/text-engine/caret-stops.rkt [engine] (1): hidden-at
   core rackmac/text-engine/document.rkt [engine] (1): engine-document-of
   core rackmac/buffer.rkt [shell] (1): large-file-threshold
   core rackmac/editor.rkt [shell] (1): messages-buffer?
   core rackmac/frame.rkt [features] (1): register-submenu!
   core rackmac/context-menu.rkt [features] (1): add-context-provider!
   core rackmac/platform.rkt [pure] (1): mac?
   core rackmac/text-engine/engine-extensions.rkt [engine] (1): register-engine-extension!
   LIB rackmac/text-lib.rkt (32)
   LIB rackmac/markdown-lib.rkt (7)
   LIB rackmac-markdown/main.rkt (1)
   other-feature Outline and sections (Markdown leftovers): 1 ids
   other-feature Document providers and surfaces: 1 ids
## Templates and dates: 3 modules, 325 lines; public-already 16; CORE private ids 7 from 5 core modules; LIB ids 0 from 0 modules; OTHER-FEATURE ids 5 from 3 features
   core rackmac/platform.rkt [pure] (3): config-dir mac? windows?
   core rackmac/commands.rkt [features] (1): launch!
   core rackmac/frame.rkt [features] (1): register-submenu!
   core rackmac/hook.rkt [pure] (1): report-error!
   core rackmac/command.rkt [pure] (1): run-command/safe
   other-feature Document providers and surfaces: 1 ids
   other-feature Outline and sections (Markdown leftovers): 1 ids
   other-feature Library: 3 ids
## Comments: 2 modules, 751 lines; public-already 17; CORE private ids 18 from 9 core modules; LIB ids 1 from 1 modules; OTHER-FEATURE ids 4 from 2 features
   core rackmac/document.rkt [pure] (4): anchor-locator anchor-stale? anchor? make-anchor
   core rackmac/patch.rkt [pure] (4): edit edit-end edit-start map-position
   core rackmac/panel.rkt [pure] (3): row row-data tree-view
   core rackmac/mode.rkt [pure] (2): mode-chain mode-name
   core rackmac/panels.rkt [features] (1): panel-view-for
   core rackmac/fileio.rkt [pure] (1): safe-write-bytes!
   core rackmac/editor.rkt [shell] (1): no-document-open?
   core rackmac/buffer-caret.rkt [shell] (1): text-model-document
   core rackmac/owner.rkt [pure] (1): register-undo!
   LIB rackmac/text-lib.rkt (1)
   other-feature Document providers and surfaces: 1 ids
   other-feature Templates and dates: 2 ids
## Publishing (Scribble, Pollen): 9 modules, 1804 lines; public-already 29; CORE private ids 8 from 4 core modules; LIB ids 0 from 0 modules; OTHER-FEATURE ids 1 from 1 features
   core rackmac/owner.rkt [pure] (4): current-extension make-extension register-undo! unload-extension!
   core rackmac/mode.rkt [pure] (2): mode-chain mode-name
   core rackmac/keymap.rkt [pure] (1): make-keymap/pairs
   core rackmac/hook.rkt [pure] (1): report-error!
   other-feature Library: 1 ids
## Export (Word, PDF, pandoc): 3 modules, 333 lines; public-already 16; CORE private ids 5 from 5 core modules; LIB ids 0 from 0 modules; OTHER-FEATURE ids 2 from 2 features
   core rackmac/buffer-caret.rkt [shell] (1): buffer-text
   core rackmac/platform.rkt [pure] (1): mac?
   core rackmac/text-engine/document.rkt [engine] (1): engine-document-of
   core rackmac/ui/tokens.rkt [engine] (1): token
   core rackmac/theme.rkt [engine] (1): prose-face
   other-feature Document providers and surfaces: 1 ids
   other-feature Library: 1 ids
## Compare and file-change: 3 modules, 348 lines; public-already 9; CORE private ids 11 from 6 core modules; LIB ids 0 from 0 modules; OTHER-FEATURE ids 1 from 1 features
   core rackmac/editor.rkt [shell] (3): messages-buffer? placeholder-buffer? reload-buffer!
   core rackmac/ui/controls/main.rkt [engine] (3): bar-label-control% button-control% focus-margin
   core rackmac/ui/layout.rkt [pure] (2): bar-border bar-spacing
   core rackmac/buffer-caret.rkt [shell] (1): buffer-text
   core rackmac/fileio.rkt [pure] (1): decode-file
   core rackmac/hook.rkt [pure] (1): report-error!
   other-feature Never lose work (recovery, session): 1 ids
## Never lose work (recovery, session): 3 modules, 732 lines; public-already 18; CORE private ids 24 from 12 core modules; LIB ids 3 from 1 modules; OTHER-FEATURE ids 0 from 0 features
   core rackmac/editor.rkt [shell] (5): find-buffer-by-path generated-tab-mode messages-buffer? placeholder-buffer? visible-buffers
   core rackmac/ui/controls/main.rkt [engine] (4): button-control% checkbox-control% focus-margin label-control%
   core rackmac/mode.rkt [pure] (3): find-mode mode-display-name mode-for-path
   core rackmac/ui/layout.rkt [pure] (3): bar-spacing dialog-border dialog-spacing
   core rackmac/store.rkt [pure] (2): store-ref store-set!
   core rackmac/no-front.rkt [features] (1): enable-no-front!
   core rackmac/buffer-caret.rkt [shell] (1): text-model-document
   core rackmac/text-engine/document.rkt [engine] (1): engine-document-of
   core rackmac/buffer.rkt [shell] (1): claimed-engine-language/ancestors
   core rackmac/hook.rkt [pure] (1): report-error!
   core rackmac/fileio.rkt [pure] (1): safe-write-bytes!
   core rackmac/platform.rkt [pure] (1): config-dir
   LIB rackmac/text-lib.rkt (3)
## Clipboard and paste: 3 modules, 162 lines; public-already 3; CORE private ids 3 from 3 core modules; LIB ids 0 from 0 modules; OTHER-FEATURE ids 0 from 0 features
   core rackmac/hook.rkt [pure] (1): report-error!
   core rackmac/owner.rkt [pure] (1): register-undo!
   core rackmac/platform.rkt [pure] (1): mac?
## Text tools and macros: 6 modules, 713 lines; public-already 45; CORE private ids 19 from 7 core modules; LIB ids 5 from 1 modules; OTHER-FEATURE ids 2 from 1 features
   core rackmac/command.rkt [pure] (9): command-menu command-menu-label command-menu-order command-name command-wraps default-key-strings extending-selection? run-command/safe set-command-recorder!
   core rackmac/definition-site.rkt [pure] (3): definition-opener definition-site first-definition-site
   core rackmac/keymap.rkt [pure] (2): key-sequence->string parse-key-sequence
   core rackmac/platform.rkt [pure] (2): config-dir current-platform
   core rackmac/hook.rkt [pure] (1): report-error!
   core rackmac/owner.rkt [pure] (1): register-undo!
   core rackmac/frame.rkt [features] (1): register-submenu!
   LIB rackmac-markdown/main.rkt (5)
   other-feature Document providers and surfaces: 2 ids
## Outline and sections (Markdown leftovers): 20 modules, 4101 lines; public-already 85; CORE private ids 61 from 16 core modules; LIB ids 168 from 3 modules; OTHER-FEATURE ids 17 from 3 features
   core rackmac/ui/gfx.rkt [engine] (16): call-with-clip draw-image-scaled! draw-text! fill-path! fill-rect! fill-rounded-rect! gfx-set-smoothing! make-path measure-gfx path-close! path-line-to! path-move-to! stroke-line! stroke-rounded-rect! text-extent text-width
   core rackmac/text-engine/view.rkt [engine] (8): doc-dispatch! set-view-clipboard-filters! set-view-command-click-handler! set-view-delete-planner! set-view-hover-handler! shared-doc-state view-clipboard-owner view-hover-handler
   core rackmac/text-engine/view-kinds.rkt [engine] (8): hidden-style line-layout/painted register-gutter-kind! register-page-look! register-replace-kind! register-style-source! register-widget-kind! text-style
   core rackmac/text-engine/caret-stops.rkt [engine] (7): caret-stop hidden-at hidden-cluster line-start? state-skip-line? visible-after visible-before
   core rackmac/text-engine/structure.rkt [engine] (7): state-has-structure? structure-last-report structure-provider structure-provider-effect structure-reparse-transaction structure-report-detail structure-report-ranges
   core rackmac/text-engine/layout.rkt [engine] (3): decoration-set-unfold unfold-effect unfold-hits?
   core rackmac/platform.rkt [pure] (2): mac? windows?
   core rackmac/doc-style.rkt [formats] (2): document-style-size heading-size
   core rackmac/editor.rkt [shell] (1): current-document
   core rackmac/frame.rkt [features] (1): register-menu-scope!
   core rackmac/buffer.rkt [shell] (1): large-file-threshold
   core rackmac/ui/tokens.rkt [engine] (1): token
   core rackmac/text-engine/engine-extensions.rkt [engine] (1): register-engine-extension!
   core rackmac/text-engine/line-decorations.rkt [engine] (1): touched-lines
   core rackmac/text-engine/live-docs.rkt [engine] (1): each-live-doc!
   core rackmac/text-engine/mark-style.rkt [engine] (1): make-mark-style
   LIB rackmac/markdown-lib.rkt (75)
   LIB rackmac-markdown/main.rkt (49)
   LIB rackmac/text-lib.rkt (44)
   other-feature Document providers and surfaces: 3 ids
   other-feature Library: 4 ids
   other-feature Tables and CSV: 10 ids
## Languages: plain text, engines: 3 modules, 229 lines; public-already 7; CORE private ids 15 from 8 core modules; LIB ids 0 from 0 modules; OTHER-FEATURE ids 5 from 2 features
   core rackmac/text-engine/document.rkt [engine] (4): engine-document% engine-document-of make-engine-state set-engine-message!
   core rackmac/buffer.rkt [shell] (3): old-name? set-engine-claimer! set-plain-text-claimer!
   core rackmac/mode.rkt [pure] (2): mode-local text-codec
   core rackmac/editor.rkt [shell] (2): register-tab-engine! tab-engine-for
   core rackmac/modes.rkt [shell] (1): markdown-key-pairs
   core rackmac/keymap.rkt [pure] (1): make-keymap/pairs
   core rackmac/ui/layout.rkt [pure] (1): prose-measure
   core rackmac/fileio.rkt [pure] (1): decode-file
   other-feature Outline and sections (Markdown leftovers): 4 ids
   other-feature Never lose work (recovery, session): 1 ids
## Config files (keymap, toolbar, settings langs): 10 modules, 343 lines; public-already 9; CORE private ids 32 from 10 core modules; LIB ids 0 from 0 modules; OTHER-FEATURE ids 3 from 2 features
   core rackmac/settings/grammar.rkt [pure] (13): entry-end entry-name entry-start entry-value parse-settings parsed-entries parsed-entry parsed-ok? parsed-problems problem-message problem-start remove-entry-edits set-value-edits
   core rackmac/toolbar.rkt [shell] (6): set-toolbar-layout! toolbar-item-command toolbar-items-for toolbar-layout-added toolbar-layout-hidden toolbar-remove-handler
   core rackmac/keymap.rkt [pure] (3): global-keymap keymap-bind! parse-key-sequence
   core rackmac/owner.rkt [pure] (3): current-extension make-extension unload-extension!
   core rackmac/command.rkt [pure] (2): command-menu command-name
   core rackmac/settings/shape.rkt [pure] (1): entry-shape
   core rackmac/patch.rkt [pure] (1): apply-edits
   core rackmac/platform.rkt [pure] (1): config-dir
   core rackmac/definition-site.rkt [pure] (1): definition-site
   core rackmac/mode.rkt [pure] (1): mode-user-keymap
   other-feature Document providers and surfaces: 2 ids
   other-feature Text tools and macros: 1 ids
## Document providers and surfaces: 7 modules, 418 lines; public-already 21; CORE private ids 18 from 10 core modules; LIB ids 0 from 0 modules; OTHER-FEATURE ids 1 from 1 features
   core rackmac/mode.rkt [pure] (4): mode-chain mode-codec mode-document-kind mode-name
   core rackmac/panel.rkt [pure] (3): list-view make-document-panel view-lines
   core rackmac/editor.rkt [shell] (3): current-document find-buffer-by-path no-document-open?
   core rackmac/document.rkt [pure] (2): document-supports? text-projection<%>
   core rackmac/fileio.rkt [pure] (1): decode-file
   core rackmac/ui/panel-view.rkt [features] (1): panel-view%
   core rackmac/settings.rkt [pure] (1): find-setting
   core rackmac/platform.rkt [pure] (1): config-dir
   core rackmac/patch.rkt [pure] (1): apply-edits!
   core rackmac/buffer-caret.rkt [shell] (1): buffer-text
   other-feature Languages: plain text, engines: 1 ids
```


## Appendix C: who requires each feature module from outside it (every compiled require, from `layers.rkt`'s walker; `CORE:` = a module in no feature row)

```
## Word (.docx)
   <- CORE:rackmac/app.rkt requires ['rackmac/lang-docx.rkt']
## Docling
   <- CORE:rackmac/app.rkt requires ['rackmac/lang-docling.rkt']
   <- Tables and CSV requires ['rackmac/docling/json.rkt', 'rackmac/table/docling.rkt']
## Code Languages
   <- CORE:rackmac/api.rkt requires ['rackmac/code/colorers.rkt']
   <- CORE:rackmac/app.rkt requires ['rackmac/lang-code-engine.rkt']
   <- Languages: plain text, engines requires ['rackmac/lang-code-engine.rkt']
   <- Publishing (Scribble, Pollen) requires ['rackmac/code/colorers.rkt', 'rackmac/lang-code-engine.rkt']
## Tables and CSV
   <- CORE:rackmac/app.rkt requires ['rackmac/lang-table.rkt', 'rackmac/paste-table.rkt']
   <- Docling requires ['rackmac/table/model.rkt']
   <- Outline and sections (Markdown leftovers) requires ['rackmac/table/markdown.rkt', 'rackmac/table/ops.rkt']
## Library
   <- CORE:rackmac/api.rkt requires ['rackmac/library/index-api.rkt']
   <- CORE:rackmac/app.rkt requires ['rackmac/library/drop-link.rkt', 'rackmac/library/folders.rkt', 'rackmac/library/index.rkt', 'rackmac/library/new-note.rkt', 'rackmac/library/open-recent.rkt', 'rackmac/library/recents.rkt', 'rackmac/library/search-ui.rkt', 'rackmac/library/sidebar.rkt', 'rackmac/library/start-screen.rkt', 'rackmac/library/watch.rkt', 'rackmac/saved-searches.rkt']
   <- CORE:rackmac/ui/bench-table.rkt requires ['rackmac/ui/sidebar.rkt']
   <- Export (Word, PDF, pandoc) requires ['rackmac/library/wiki.rkt']
   <- Outline and sections (Markdown leftovers) requires ['rackmac/library/recents.rkt', 'rackmac/library/wiki-ui.rkt']
   <- Publishing (Scribble, Pollen) requires ['rackmac/library/folders.rkt']
   <- Templates and dates requires ['rackmac/library/folders.rkt', 'rackmac/library/new-note.rkt']
## Find and Replace
   <- CORE:rackmac/frame.rkt requires ['rackmac/ui/find-bar.rkt']
   <- CORE:rackmac/text-engine/document.rkt requires ['rackmac/text-engine/find-marks.rkt']
## Spelling
   <- CORE:rackmac/app.rkt requires ['rackmac/spell.rkt']
   <- CORE:rackmac/text-engine/document.rkt requires ['rackmac/text-engine/spell-marks.rkt']
   <- CORE:rackmac/text-engine/view.rkt requires ['rackmac/text-engine/spell-marks.rkt']
   <- Code Languages requires ['rackmac/text-engine/spell-marks.rkt']
## Templates and dates
   <- CORE:rackmac/app.rkt requires ['rackmac/insert-date.rkt', 'rackmac/templates.rkt']
   <- Comments requires ['rackmac/date-text.rkt', 'rackmac/insert-date.rkt']
## Comments
   <- CORE:rackmac/app.rkt requires ['rackmac/annotation-panel.rkt']
   <- Docling requires ['rackmac/annotations.rkt']
   <- Word (.docx) requires ['rackmac/annotations.rkt']
## Publishing (Scribble, Pollen)
   <- CORE:rackmac/app.rkt requires ['rackmac/lang-pollen.rkt', 'rackmac/lang-scribble.rkt', 'rackmac/pollen-server.rkt', 'rackmac/publish-settings.rkt', 'rackmac/scribble-preview.rkt']
## Export (Word, PDF, pandoc)
   <- CORE:rackmac/app.rkt requires ['rackmac/office.rkt', 'rackmac/pdf-export.rkt']
   <- CORE:rackmac/smoke.rkt requires ['rackmac/pandoc.rkt']
## Compare and file-change
   <- CORE:rackmac/app.rkt requires ['rackmac/compare.rkt', 'rackmac/external-change.rkt']
   <- CORE:rackmac/frame.rkt requires ['rackmac/external-change.rkt', 'rackmac/ui/change-banner.rkt']
## Never lose work (recovery, session)
   <- CORE:rackmac/app.rkt requires ['rackmac/recovery.rkt', 'rackmac/session.rkt']
   <- Code Languages requires ['rackmac/recovery.rkt']
   <- Compare and file-change requires ['rackmac/recovery.rkt']
   <- Docling requires ['rackmac/recovery.rkt']
   <- Languages: plain text, engines requires ['rackmac/recovery.rkt']
## Clipboard and paste
   <- CORE:rackmac/app.rkt requires ['rackmac/clipboard-history.rkt']
   <- CORE:rackmac/commands.rkt requires ['rackmac/paste-dispatch.rkt']
   <- Tables and CSV requires ['rackmac/paste-dispatch.rkt', 'rackmac/pasteboard.rkt']
## Text tools and macros
   <- CORE:rackmac/app.rkt requires ['rackmac/record-actions.rkt', 'rackmac/selection-tools.rkt', 'rackmac/show-definition.rkt', 'rackmac/tools-menu.rkt']
   <- CORE:rackmac/commands.rkt requires ['rackmac/show-definition.rkt']
   <- CORE:rackmac/ui/palette.rkt requires ['rackmac/cheatsheet.rkt']
   <- CORE:rackmac/ui/settings-dialog.rkt requires ['rackmac/show-definition.rkt', 'rackmac/ui/definition-menu.rkt']
   <- CORE:rackmac/ui/status-bar.rkt requires ['rackmac/ui/definition-menu.rkt']
   <- CORE:rackmac/ui/toolbar-panel.rkt requires ['rackmac/ui/definition-menu.rkt']
   <- Config files (keymap, toolbar, settings langs) requires ['rackmac/show-definition.rkt']
## Outline and sections (Markdown leftovers)
   <- CORE:rackmac/app.rkt requires ['rackmac/md-fold.rkt', 'rackmac/md-format.rkt', 'rackmac/md-links-open.rkt', 'rackmac/md-lists.rkt', 'rackmac/md-tables.rkt', 'rackmac/md-toolbar.rkt', 'rackmac/md-view-commands.rkt', 'rackmac/md-view.rkt', 'rackmac/outline-structure.rkt']
   <- CORE:rackmac/document-headings.rkt requires ['rackmac/markdown-lib.rkt']
   <- CORE:rackmac/patch.rkt requires ['rackmac/markdown-lib.rkt']
   <- CORE:rackmac/smoke.rkt requires ['rackmac/markdown-lib.rkt']
   <- CORE:rackmac/status-defaults.rkt requires ['rackmac/md-view-commands.rkt', 'rackmac/md-view.rkt']
   <- CORE:rackmac/text-engine/document.rkt requires ['rackmac/text-engine/md-engine-edit.rkt', 'rackmac/text-engine/md-engine-folds.rkt', 'rackmac/text-engine/md-engine-inline.rkt', 'rackmac/text-engine/md-engine-styles.rkt']
   <- CORE:rackmac/text-engine/structure.rkt requires ['rackmac/markdown-lib.rkt']
   <- Docling requires ['rackmac/text-engine/md-engine-styles.rkt']
   <- Languages: plain text, engines requires ['rackmac/md-doc.rkt', 'rackmac/md-links.rkt', 'rackmac/md-view.rkt', 'rackmac/text-engine/md-engine-inline.rkt']
   <- Library requires ['rackmac/markdown-lib.rkt', 'rackmac/md-heading-state.rkt', 'rackmac/md-links.rkt']
   <- Spelling requires ['rackmac/markdown-lib.rkt', 'rackmac/md-doc.rkt']
   <- Templates and dates requires ['rackmac/md-view.rkt']
   <- Text tools and macros requires ['rackmac/md-doc.rkt']
   <- Word (.docx) requires ['rackmac/md-format.rkt']
## Languages: plain text, engines
   <- CORE:rackmac/app.rkt requires ['rackmac/lang-markdown-engine.rkt', 'rackmac/lang-plain-text.rkt']
   <- Code Languages requires ['rackmac/lang-plain-text.rkt']
   <- Docling requires ['rackmac/lang-plain-text.rkt']
   <- Document providers and surfaces requires ['rackmac/lang-plain-text.rkt']
   <- Tables and CSV requires ['rackmac/lang-plain-text.rkt']
## Config files (keymap, toolbar, settings langs)
   <- CORE:rackmac/app.rkt requires ['rackmac/shortcuts-file.rkt', 'rackmac/toolbar-file.rkt']
## Document providers and surfaces
   <- CORE:rackmac/api.rkt requires ['rackmac/basic-document.rkt', 'rackmac/document-kind.rkt']
   <- CORE:rackmac/app.rkt requires ['rackmac/projection-commands.rkt', 'rackmac/read-only-status.rkt']
   <- CORE:rackmac/commands.rkt requires ['rackmac/document-kind.rkt', 'rackmac/projection-commands.rkt', 'rackmac/projection.rkt', 'rackmac/ui/projection-copy.rkt']
   <- CORE:rackmac/frame.rkt requires ['rackmac/document-kind.rkt']
   <- CORE:rackmac/picker.rkt requires ['rackmac/projection.rkt', 'rackmac/ui/projection-copy.rkt']
   <- CORE:rackmac/status-defaults.rkt requires ['rackmac/document-kind.rkt']
   <- CORE:rackmac/toolbar-defaults.rkt requires ['rackmac/document-kind.rkt']
   <- CORE:rackmac/ui/bench-table.rkt requires ['rackmac/projection.rkt']
   <- CORE:rackmac/ui/panel-view.rkt requires ['rackmac/projection.rkt', 'rackmac/text-first.rkt']
   <- CORE:rackmac/ui/settings-dialog.rkt requires ['rackmac/text-first.rkt']
   <- Comments requires ['rackmac/document-kind.rkt']
   <- Config files (keymap, toolbar, settings langs) requires ['rackmac/text-first.rkt']
   <- Export (Word, PDF, pandoc) requires ['rackmac/document-kind.rkt']
   <- Library requires ['rackmac/projection.rkt', 'rackmac/text-first.rkt']
   <- Outline and sections (Markdown leftovers) requires ['rackmac/document-kind.rkt']
   <- Spelling requires ['rackmac/document-kind.rkt']
   <- Tables and CSV requires ['rackmac/document-kind.rkt']
   <- Templates and dates requires ['rackmac/document-kind.rkt']
   <- Text tools and macros requires ['rackmac/document-kind.rkt']
   <- Word (.docx) requires ['rackmac/document-kind.rkt']
```


## Appendix D: identifiers other modules take from each feature (the minimum library part), `uses.tsv` inverted

```
## Word (.docx)
## Docling
   table/formats.rkt [Tables and CSV] : exn:fail:json-syntax?, jdoc->string, read-docling-table, string->jdoc, table->docling-jdoc
## Code Languages
   lang-pollen.rkt [Publishing] : register-code-colorer!, whole-text-colorer
   lang-scribble.rkt [Publishing] : register-code-colorer!, whole-text-colorer
## Tables and CSV
   md-table-model.rkt [Outline and sections] : apply-op!, decode-markdown-cell, markdown-table, markdown-table-parts, natural-compare, op:delete-columns, op:delete-rows, op:insert-columns, op:insert-rows, op:sort-rows
   table/docling.rkt [Docling] : cell-column-header?, cell-extra, cell-flags, cell-row-header?, cell-row-section?, cell-text, empty-cell, make-cell, make-table, merge, merge-col, merge-col-span, merge-row, merge-row-span, table-cell, table-header-rows, table-merges, table-meta-ref, table-ncol
## Library
   app.rkt [core] : enable-library-index!, enable-library-watching!, enable-recent-tracking!, maybe-skip-start-screen!
   md-links-open.rkt [Outline and sections] : follow-wiki!
   md-view.rkt [Outline and sections] : find-recent, recent-entry-view, set-recent-view!
   office.rkt [Export] : wiki-export-text
   scribble-preview.rkt [Publishing] : library-folder-paths
   templates.rkt [Templates and dates] : confirm-add-folder-first?, sanitize-note-filename, selected-library-folder
   ui/bench-table.rkt [core] : double-click-ms, focus-ring!, header-font, line-height, row-font, wheel-step
## Find and Replace
   frame.rkt [core] : find-bar%
   text-engine/document.rkt [core] : find-marks-effect, find-marks-field, find-marks-transaction, state-find-mark-ranges
## Spelling
   app.rkt [core] : enable-spell-checking!
   code/colors.rkt [Code Languages] : dirty->regions
## Templates and dates
   annotation-panel.rkt [Comments] : date-time-string
   annotations.rkt [Comments] : current-clock, date-time-string
## Comments
   docling-view.rkt [Docling] : annotation-anchor, annotation-author, annotation-id, annotation-provider-list, annotation-text, annotation-time, find-annotation, make-annotation, make-annotation-provider, make-session-store, offset-range?, session-store-set!
   docx-comments.rkt [Word] : annotation-anchor, annotation-capabilities, annotation-id, annotation-kind, annotation-replies, annotation-state, annotation-text, make-annotation, make-annotation-provider, make-reply, register-annotation-provider!, reply-text
   lang-docling.rkt [Docling] : register-annotation-provider!
## Publishing (Scribble, Pollen)
## Export (Word, PDF, pandoc)
   smoke.rkt [core] : pandoc-status
## Compare and file-change
   app.rkt [core] : enable-external-change-detection!
   frame.rkt [core] : buffer-disk-note, change-banner%, follow-rename!, keep-mine!, reload-from-disk!
## Never lose work (recovery, session)
   app.rkt [core] : enable-autosave-recovery!, enable-session-saving!, recover-on-launch!, restore-session-on-launch!
   external-change.rkt [Compare and file-change] : snapshot-buffer!
   lang-code-engine.rkt [Code Languages] : register-backup-restorer!
   lang-docling.rkt [Docling] : register-backup-restorer!
   lang-markdown-engine.rkt [Languages: plain text, engines] : register-backup-restorer!
   lang-plain-text.rkt [Languages: plain text, engines] : register-backup-restorer!
## Clipboard and paste
   app.rkt [core] : enable-clipboard-history!
   commands.rkt [core] : convert-paste
   paste-table.rkt [Tables and CSV] : add-paste-converter!, pasteboard-change-count, pasteboard-html, pasteboard-text
## Text tools and macros
   commands.rkt [core] : command-change-labels, command-changes-sentence, show-definition-of, site-label
   shortcuts-file.rkt [Config files] : site-label
   ui/palette.rkt [core] : shortcut-rows
   ui/settings-dialog.rkt [core] : popup-definition-menu!, show-definition!, site-label
   ui/status-bar.rkt [core] : popup-definition-menu!
   ui/toolbar-panel.rkt [core] : definition-menu, definition-popup-shower
## Languages: plain text, engines
   basic-document.rkt [Document providers and surfaces] : move-into-engine!
   lang-code-engine.rkt [Code Languages] : engine-load!, engine-new-tab!, engine-restore!, engine-save, register-engine-language!
   lang-docling.rkt [Docling] : register-engine-language!
   lang-table.rkt [Tables and CSV] : engine-new-tab!, move-into-engine!
## Config files (keymap, toolbar, settings langs)
   app.rkt [core] : load-shortcuts-file!, load-toolbar-layout!
## Document providers and surfaces
   annotation-panel.rkt [Comments] : document-open?
   commands.rkt [core] : code-language?, copy-projection!, document-open?, editable-code?, editable-document?, focused-text-projection, list-projection<%>, text-document?, text-first-file?, zoomable-document?
   docx-format.rkt [Word] : docx-document?
   docx-review.rkt [Word] : docx-document?
   frame.rkt [core] : docling-page?, document-read-only?, kind-signature, set-start-screen-probe!
   insert-date.rkt [Templates and dates] : line-tools-document?
   lang-table.rkt [Tables and CSV] : table-document?
   md-fold.rkt [Outline and sections] : document-open?
   md-format.rkt [Outline and sections] : document-open?, editable-document?
   md-view-commands.rkt [Outline and sections] : document-open?, editable-document?, markdown-note?
   office.rkt [Export] : text-document?
   pdf-export.rkt [Export] : text-document?
   picker.rkt [core] : copy-projection!, list-projection<%>
   saved-searches.rkt [Library] : text-first-read, text-first-write!
   selection-tools.rkt [Text tools and macros] : editable-code?, line-tools-document?
   shortcuts-file.rkt [Config files] : text-first-read, text-first-write!
   spell.rkt [Spelling] : document-open?
   status-defaults.rkt [core] : document-open?
   toolbar-defaults.rkt [core] : text-first-file?
   toolbar-file.rkt [Config files] : text-first-read, text-first-write!
   ui/bench-table.rkt [core] : list-projection<%>, note-projection-focus!
   ui/outline.rkt [Library] : list-projection<%>, note-projection-focus!
   ui/panel-view.rkt [core] : list-projection<%>, note-projection-focus!, text-first-read, text-first-write!
   ui/settings-dialog.rkt [core] : text-first-read, text-first-write!
   ui/sidebar.rkt [Library] : list-projection<%>, note-projection-focus!
```
