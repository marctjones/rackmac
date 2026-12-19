# SHELL-CUT: As-built (2026-12-19; branch `claude/stage1-shell-cut-049865`, on `main` `d3b82be`)

Fast path §3, stage 1. The window, Find's commands and the palette name no feature. No module moves into `ext/`.
Four commits, one per step, each compiling and passing its tests.

## 1. Bars above and below the document; Find's commands live with Find (`ba89a56`)

- **`frame.rkt` keeps a list of bars**: `register-bar! key builder #:where 'above|'below #:order n #:refresh thunk`,
  `unregister-bar!`, `main-bar`, `bar-shown?`, `set-bar-shown!`, `registered-bars`. A bar is built once per
  window (the builder gets the frame), like the sidebar's builder. A bar registered while windows are open is built
  into each of them, and unregistering takes it out of every window. Registration records an owner undo, so a bar
  goes when its extension unloads. `#:refresh` runs where the banner's refresh ran: on `current-buffer-changed`
  and on a window switch. **It departs from the brief's "above the document":** the find bar has always been
  *below* the document, so a placement is part of registration (approved by fp-lead).
- **Find** (`ui/find-bar.rkt`) registers `'find` below the document. It now exports `show-find-bar!`,
  `hide-find-bar!`, `find!`, `replace-current!`, `replace-all!`, `set-find-options!`, `main-find-bar` and
  `ask-find-in-list`; they are gone from `frame.rkt`, with no re-export. The four commands Find, Find and Replace,
  Find Next and Find Previous moved here from `commands.rkt`, unchanged apart from where they live.
- **The list half is core `list-search.rkt`**: `projection-in-focus`, `search-list!` (which records the list's
  last search) and `find-in-list!`. `commands.rkt` (Copy, Select All, Save) and Find both require it, and neither
  requires the other. It inlines the three-line focused-projection check, so it doesn't require
  `projection-commands.rkt` (base).
- **The file-change banner** is registered by `external-change.rkt` (`'file-change`, above). The module cycle is
  broken by inversion: `ui/change-banner.rkt` no longer requires `external-change.rkt` and takes `message-of` and
  `actions-of` as init arguments. `refresh-change-banner!`, the button actions and `main-change-banner` moved from
  `frame.rkt` to `external-change.rkt`, which now requires `frame.rkt`. Both are in the features layer, so R2 is
  unchanged.
- **The tab label's "(deleted)"/"(renamed)"** came from `buffer-disk-note` in `frame.rkt`. It now comes from
  `register-tab-note!` (a list, owner undo), which `external-change.rkt` joins. `frame.rkt` exports
  `refresh-tabs!` for the banner's refresh.
- `app.rkt` gets one line: `"ui/find-bar.rkt"`.
- R4 is unchanged at 12. The lint's allow-list entry `(commands.rkt find)` became `(ui/find-bar.rkt find)`: the
  prompt parameter moved with the command, so the lint still sees it.
- New test: `tests/bar-slot-test.rkt`. Find's bar sits below and the banner above. Two bars registered show in
  order and each unregisters alone. One above and one below, registered before a window is made, are both built
  in it, each in its place. A bar registered by an extension reaches an already-open window and goes when the
  extension unloads.

## 2. The palette's notes from a registry (`3c18962`)

`note-source.rkt` (new, Pure, owner undo) holds `register-note-source!` and `note-source-notes`.
`ui/palette.rkt`'s `ask-note` stage lists those notes. Its `lazy-require` of `library/index-api.rkt` is gone.
`library/index.rkt` (on `app.rkt`'s list) registers the index's notes. With nothing registered, the existing
"There are no notes in your Library." shows. Test in `command-args-test`.

## 3. `launch!` to `platform.rkt` (`9d5aa51`)

`launch!` and `reveal-argv` (both `racket/base` only) moved to `platform.rkt`, with no re-export. Every caller
already required `platform.rkt`, so compiling found no broken caller. `templates.rkt` and `library/sidebar.rkt`
then needed nothing from `commands.rkt` and drop that require. That cuts `library/sidebar.rkt` and `templates.rkt`
→ `commands.rkt`, which GATE's library-lane review flagged (its item 5). `pollen-server.rkt`'s own `launch!` is
unrelated.

## 4. `ui/sidebar.rkt` split (`bbe3462`)

The new core `ui/bench-list.rkt` takes `bench-list%`, its rows, `layout-bench-rows`, `draw-bench-list`, the fonts
(`row-font`, `header-font`), `row-text-color`, `text-size` and the measuring helpers. `ui/sidebar.rkt` keeps the
Library's `filter-row%`, `section-header%`, `rule-column%` and their draw functions, and requires `bench-list.rkt`
(no re-export). `bench-table.rkt` and `ui/outline.rkt` require `bench-list.rkt`. `header-font` is the generic
module's because `bench-table.rkt` uses it.

## New core modules (for `migration-test`'s F8 list and the stage-2 prompts)

- `rackmac/list-search.rkt`: the list half of Find (`projection-in-focus`, `search-list!`, `find-in-list!`).
- `rackmac/note-source.rkt`: the registry of notes an `ask-note` lists (`register-note-source!`).
- `rackmac/ui/bench-list.rkt`: the generic painted list split out of `ui/sidebar.rkt`.

Seams that later lanes join: `register-bar!` (Find, the file-change banner, later Word's banner) and
`register-tab-note!` (the Safety lane's file-change note), both in `frame.rkt`, both lists with owner undo.

## Counts

- F2: the five requires from `frame.rkt` (3: `external-change`, `ui/change-banner`, `ui/find-bar`),
  `ui/bench-table.rkt` (1: `ui/sidebar`) and `ui/palette.rkt` (1: `library/index-api`) into features are gone.
- `commands.rkt` requires no Find module. No Find module (`ui/find-bar.rkt`, `find-highlight.rkt`, `search.rkt`)
  requires `commands.rkt`.
- R2 15, R3 58 and R4 12 are unchanged. `migration-test` is not on this base (GATE's), so it was not run.

## Tests

`racket tools/sweep.rkt --jobs 3` passed 44 of 44 files, with no LOG. The run covered the brief's list
(`ls tests/ | grep -e find -e change -e palette -e panel -e sidebar -e outline -e status`), `bar-slot-test`,
every test whose requires changed (window, table-grid, md-hide-markup-app, text-engine-plain-text, docx-view,
workflow, toolbar-kinds, menu-kinds, document-surface, vocab, toolbar, context-menu, command-args, lib-watch,
projection), menu-snapshot, shortcuts, split-view, compare, templates, bench-table, and the five lints.
`tools/paint-snapshot.rkt` rendered all 104 snapshots.

## Left for others, and not checked

- `library/folders.rkt` still requires `commands.rkt` for `quick-open-fallback!` (GATE library review, item 5):
  lane B's.
- `library/search-ui.rkt` requires `ui/find-bar.rkt` and `search.rkt`: a Library → Find edge for lane A/B.
- `toolbar-defaults.rkt` and `context-defaults.rkt` (base) name `'find`. With Find left out those items simply do
  not show.
- Live check (none driven): Find and Find and Replace open the bar below the document, as before. Esc closes it.
  ⌘G and ⇧⌘G work in a document and in a Library list. A file changed on disk shows the banner above the document,
  with its buttons. A deleted file's tab reads "(deleted)". A second window has its own find bar. The palette's
  note argument lists Library notes. Reveal in Finder works from a tab and from the sidebar.
