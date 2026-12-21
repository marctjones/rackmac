# Rackmac as a platform: a modern replacement for Emacs, with professional extensions on top

_Written 2026-12-12 from the code at `70c3d2a`, after the owner restated the intent. This is a proposal for the owner to
approve, not a decision. Where a claim comes from reading the code and was not run, it says so. File names and line
facts were checked with `grep` on that commit; nothing here was exercised in the live app._

## 1. The intent, in the owner's words

The owner's direction of 2026-12-12:

> Use the original vision with a focus on implementing extensions useful for lawyers and professionals. Make the modern
> replacement of Emacs, then use that implementation to implement extensions focused on professionals.

So there are two layers, and the second is built **on** the first:

1. **The platform:** a small core; everything a command; modes that compose; hooks; a live, redefinable Racket
   extension language; native Mac conventions on top (DESIGN.md §1, "Emacs got the architecture right and the surface
   dated"). Nothing in the surface is named after Emacs (standing rule, unchanged).
2. **The professional extensions:** notes and a Library, links and backlinks, tasks, Word and PDF handoff, review
   tools: what `PRODUCT.md` calls the "default experience". They are the proof that the platform works, and the first
   thing anyone who writes an extension should copy.

`PRODUCT.md` (2026-09-25) already says "the flexibility stays underneath", but the project then built the second layer
**inside** the first and not on top of it. This document says what that means in the code today, and how to get to
the intent.

## 2. Where the code stands

### 2.1 The platform layer that exists

`rackmac/api.rkt` is the public surface (API version 1, `rackmac/version.rkt`). Extensions are Racket files:
`<config>/init.rkt`, then each `<config>/ext/*.rkt` in name order, loaded in a fresh namespace by `rackmac/eval.rkt`,
each tracked per file and unloadable (`register-undo!`, `rackmac/owner.rkt`). `#lang rackmac` is the language line.

| Piece | Where | In `rackmac/api` |
|---|---|---|
| Commands (`define-command`, run, find, enable, help, shortcut) | `command.rkt` | yes |
| Layered keymaps and `bind-key!` | `keymap.rkt` | yes |
| Modes (major and minor) with keymap, locals, file patterns, highlighter, `#:sniff`, `#:codec` | `mode.rkt` | `define-mode`, `register-mode!` (but not the `codec` struct, see G4) |
| Hooks (`add-hook!`, `run-hook`; about 28 events fire from the core) | `hook.rkt` | yes |
| Settings with scope, contract and docs | `settings.rkt` | yes |
| Toolbar, status-bar and context-menu items | `toolbar.rkt`, `status.rkt`, `context-menu.rkt` | yes |
| Panels as data: list, table, tree, form, and `document-view` (rows parsed from a file, edits written back as patches) | `panel.rkt`, `panels.rkt` | yes |
| Live evaluation, messages, buffers, selection text | `eval.rkt`, `editor.rkt` | yes |
| Where a thing was defined (Show Definition) | `definition-site.rkt` | internal |

This is a real extension platform, not a sketch. The Emacs ideas are present.

### 2.2 The professional layer is core, not extensions

The features below are ordinary modules in `rackmac/`, wired in by `app.rkt` and `frame.rkt`. None is an extension, and
only a handful of modules (`eval`, `settings`, `version`, `info`, `smoke`) require `rackmac/api` at all. The only
built-in that uses `define-panel` is `annotation-panel.rkt`. (Since then, 2026-12-12 and 2026-12-16, two built-in
extensions do: `ext/matters.rkt` and `ext/tags.rkt`; see §9 and §3, G3.)

| Feature | Lives in | Could an extension build it with today's API? |
|---|---|---|
| Markdown notes: formatted view, folds, checkboxes, lists, front matter | `md-*.rkt`, `rackmac-markdown/` | Partly: commands, hooks and a mode yes; the formatted view is core drawing (G1) |
| Library: folders, recents, new note, watch, open | `library/*.rkt` | Partly: commands and settings yes; the sidebar host is fixed (G2) |
| Library index (SQLite): headings, tags, links, tasks, dates, front-matter fields, search | `library/index.rkt`, `index-facts.rkt` | Yes, to read (G3 closed 2026-12-16: `library/index-api.rkt`, re-exported by `rackmac/api`); writing a fact of its own, no |
| Sidebar sections: Recent, Folders, Outline, Linked From | `library/sidebar.rkt`, `linked-from.rkt` | No: hard-coded in `sidebar-panel%` (G2) |
| Sidebar section: Tags | `ext/tags.rkt`, a built-in extension (2026-12-16) | Yes: it is one, hosted as a `'sidebar` panel (G2's smallest host) |
| `.docx` native view, comments, tracked changes, formatting | `docx-*.rkt`, `rackmac-docx/` | No: a native view and a codec (G1, G4) |
| Docling viewer and editor | `docling*.rkt` | No: same reason |
| CSV and TSV grid | `lang-table.rkt`, `md-table-model.rkt` | No: a native view (G1) |
| Compare with disk, external-change banner, session restore, recovery | `compare.rkt`, `external-change.rkt`, `session.rkt` | Mostly yes (hooks and commands), with window chrome in `frame.rkt` |
| Word and PDF export (pandoc, native PDF) | `pdf-export.rkt`, `office.rkt` | No: no export registry (G5) |
| Spell check | `spell.rkt`, `spell-mac.rkt` | Mostly yes (a hook on edits, a painting hook) |

### 2.3 What was missing from the repo

There is no sample extension anywhere in the repo: `ext/` and `examples/` do not exist, and the only caller of the
extension loader in tests is `tests/init-test.rkt`. The platform's own documentation is the header comments in
`api.rkt`. No built-in feature has ever been used to check that the API is enough.

## 3. The gaps, from the code

Each is a place where an extension cannot do what a built-in does. Each is **confirmed by reading**, not by running
an extension.

- **G1, document kinds and views are a closed list.** `rackmac/document-kind.rkt` names the kinds (`start`, `markdown`,
  `text`, `code`, `docling`, `docx`, `table`, `text-first`) and answers them by looking at a Language's name. A mode
  can bring a highlighter, but there is no way to bring a **view** (the `.docx` page, the CSV grid, the formatted
  Markdown view are each core code). A new document type from an extension would be plain text.
- **G2, the sidebar is not a registry.** The Library sidebar's sections are written into `sidebar-panel%`. `panel.rkt`
  accepts `'sidebar` panels, but `panels.rkt` says outright that "today nothing calls" the function that draws them but
  tests. An extension can register a sidebar panel and it will not appear.
  **Partly closed 2026-12-16, the smallest host Tags needed:** `sidebar-panel%` now hosts every `'sidebar` panel whose view
  is a list (`define-panel #:place 'sidebar`, nothing new in the API) as a section between Folders and the Outline, in
  registration order: a header that collapses (state in `library-collapsed-sections` under the panel's name), the rows in
  the same painted list as the Outline (`ui/outline.rkt`; cells joined by two spaces, children indented, `#:empty` when
  none), the default action on Return or a click, a place in Tab order, a refresh after each `#:refresh-on` hook and with
  the sidebar's own refreshes, and removal on `panels-changed`, so it unloads with its extension (`tests/tags-ext-test.rkt`).
  The sections sit between Folders and the Outline, not after the built-ins as §10.2 proposed, so Tags keeps its place.
  **Still open (§10.2 items 2-5):** table and tree views, actions other than the default, a context menu, `#:order`,
  drawing with `bench-table%` (`make-sidebar-panel-view` is still called only by tests), and `panel-shown?` answering
  true for a hosted section. Recent, Folders, Outline and Linked From stay built in.
- **G3, the Library index is private.** The index (SQLite, written by a worker thread) and its `library-index-*` readers
  are not in `rackmac/api`. An extension cannot ask "which notes link here" or "which tasks are open". There is also
  no way to add a fact to the index (a matter number, a citation).
  **Closed for reading, 2026-12-16.** `rackmac/api` re-exports `library/index-api.rkt`, which puts contracts on the
  app's index queries (no `#:index`: an extension reads the app's index only, never opens or writes one, never sees SQL):
  `library-folders`, `library-index-ready?`, `library-index-notes`, `library-index-note`; a note's
  `library-index-headings`, `-note-tags`, `-note-fields`, `-note-field`, `-links` and `-links-to`; across the Library
  `library-index-all-tags`, `-notes-with-tag`, `-notes-with-field`, `-field-values`, `-resolve-wiki`, `-tasks`, `-dates`,
  `-search` and `-search-paths`; the result structs' predicates and accessors (`index-note-path`, `index-task-due`, ...;
  no constructors); and `new-note!` (`#:text`, `#:name`), which creates a note in the Library and opens it without a
  dialog. Front-matter fields are newly indexed (a `fields` table; schema version 2, so an existing index rebuilds once
  on first launch). Refresh on `library-index-changed`, already public in the hook table. Contracts and results are
  tested in `tests/extension-api-test.rkt`. **The proof:** the Tags sidebar section moved out of core into the built-in
  extension `rackmac/ext/tags.rkt` (beside `matters.rkt` in `eval.rkt`'s `builtin-extensions`), which requires only
  `rackmac/api` and Racket (a test reads its `require` forms). Tags look and behave as before: the window drawn with
  `tools/window-render.rkt --library` (a new option) is byte-identical before and after, and the search tests pass
  unchanged; the sidebar and outline tests now load the built-ins first, and `lib-linked-tags-test` reaches Tags'
  `tag-rows`, `open-tag!` and `choose-tagged-note` through the extension namespace and the app's index instead of a
  private index, with the same expectations. Search Library's `tag:name` reads the same index and stays in core.
  `racket tools/sweep.rkt` passes, 189 of 189 files, with the engine off and on. **Not verified:** the live app was not
  driven (the window was drawn hidden, in the light theme only), and no `Rackmac.app` was built with `ext/tags.rkt`
  embedded. **Still open:** adding a fact of one's own to the index (a citation; a matter number outside front matter);
  a pure `front-matter-ref`/`front-matter-set` over text (M2's other half, for an open, unsaved note); and Matters still
  uses its own workarounds and should move onto these queries (M1, M2, M6 below).
- **G4, codecs and `#:sniff` are internal in practice.** `register-mode!` accepts `#:codec` and `#:sniff`, but
  `rackmac/api` does not export the `codec` struct, so an extension cannot construct one.
- **G5, no import or export registry.** Pandoc and the native PDF writer are called directly; File > Export is built
  from them. An extension cannot add "Export as ... for the firm".
- **G6, hook coverage for a document's life is unchecked.** About 28 hook names fire (`text-changed`, `mode-changed`,
  `library-changed`, `external-change-changed`, ...). I did not verify that open, save, close and rename each have one.
- **G7, no packaging, enable and disable, or docs.** Extensions load from a folder or not at all. The old re-plan planned this
  for v0.7 (E10, E11). There is no extension manifest beyond `declare-extension!` with an API number.
- **G8, no promise of stability.** API version 1 exists, but nothing says what changes it.

## 4. Principles for the boundary (proposed)

1. **Features use the front door.** A built-in professional feature is written against `rackmac/api` only. If it needs
   something the API lacks, the API grows (with a test), and the feature does not reach into core.
2. **The core is what no extension could provide:** the buffer, the editor and its undo, the window and its registries,
   the loader, the file safety net (recovery, external change), and the native drawing. It is small, and it stays
   Racket.
3. **The surface stays native.** Registries drawn by native controls, as `PRODUCT.md` decides; documents are the only
   buffers. No Emacs names, keys or glossary. _Superseded in part 2026-12-13:_ the owner chose custom controls drawn with
   `racket/draw` instead of native controls (`docs/TEXT-ENGINE-DESIGN.md` §6), for the window's chrome as well as documents ("Chrome too"), the chrome after the
   renderer spike ("After the spike"; that document's §8).
4. **The first-party extensions ship inside the app** (`rackmac/ext/` or equivalent) and load the same way a user's
   do, so the loader, unload and reload are exercised every launch.
5. **Pre-v1.0 and fully cross-platform.** Nothing here asks for a 1.0. The loader, extensions and every door work
   the same on macOS, Windows and Linux; an extension that wraps a system service ships an implementation or a
   fallback for each (owner, 2026-12-19).

## 5. The plan

### Step 1: a boundary document and a conformance test (small)

Decide the core/extension line (§4) and add a test that loads a first-party extension through the normal loader in a
headless run. This makes "built on the platform" mean something measurable.

### Step 2: prove the loop with one extension that needs no new API (small; built 2026-12-12, see §9)

Build **Matters** as the first extension: a panel listing notes grouped by a `matter:` front-matter field, with a
command to open it and to start a new note for a matter. It needs only things that exist today: `define-command`,
`define-panel` (a `'right` or `'dialog` panel with a `document-view` over a folder), `define-setting` and a hook.
It will show how the API feels to write against, and where the documentation is missing. This is a proposal for the
exercise, not a product decision: the owner may prefer a different first extension (an exhibit renamer is named in
`PRODUCT.md`).

### Step 3: close the gaps the second extension forces (medium)

Move **Tags** and **Linked From** out of `sidebar-panel%` into extensions. That forces G2 (a real sidebar panel host)
and G3 (a read API for the Library index). Do these two gaps first because every other professional extension needs
them. Design: §10.2.

### Step 4: views and codecs (large, one at a time)

G1 and G4: export the `codec` struct, then a **view provider** interface for a document kind, with the CSV grid as the
first user because it is the smallest native view. The `.docx` view moves last (it is the largest and depends on a
native text view). Design: §10.3. The same interface is how a text engine of Rackmac's own would arrive beside `text%`:
`docs/TEXT-ENGINE-DESIGN.md`, Phase 3.

### Step 5: export and the rest

G5 (an export registry: Word, PDF, Markdown become entries of it), then G6, G7 and G8 as needed.

### Step 6: say it in the docs

Rewrite the README opening and the repository description (still "Emacs-style desktop editor"), `PRODUCT.md`'s
"flexibility stays underneath" paragraph, and the old tracks board to describe two layers. Keep "nothing named after
Emacs" in the product text.

## 6. What a professional extension pack would hold (candidates, not commitments)

From `PRODUCT.md`'s jobs to be done, each is a candidate extension once the gaps above are closed. These are ideas
from that document, and the owner decides which are real:

- **Library and notes** (capture, find, tags, backlinks, search): job 1 and 3. Today core.
- **Matters:** group notes by matter or client. New (step 2).
- **Word and PDF handoff:** import, export, paste from Word, Copy as Rich Text: job 4. Today core and pandoc.
- **Code review:** read-only review, a note that points at line 42: job 5. Today a Language mode.
- **Trust:** external-change banner, recovery, session restore: job 6. Stays core by design (§4.2).

## 7. Decisions for the owner

1. Is the boundary in §4 right, especially "the file safety net stays core"?
2. ~~Is the first extension Matters (step 2), an exhibit renamer, or something else?~~ **Decided 2026-12-12 (owner): Matters.**
3. Should Tags and Linked From be the first features moved (step 3), or the Library index?
4. Where do first-party extensions live (inside the app, or a separate package)?
5. Should this move ahead of the open `waiting:owner` work and the v0.4 issues, or run alongside?

Questions 6 and 7 are in §10.5.

## 8. Verified and not verified

Verified by reading on `70c3d2a`: the API surface (`rackmac/api.rkt`), the mode and panel registries, the sidebar and
document-kind code, which modules require `rackmac/api`, and that no sample extension exists. **Not verified:** that any
of the "no" answers in §2.2 survives an attempt to write the extension; hook coverage (G6); whether the 'sidebar panel
host comment in `panels.rkt` is stale (the sidebar code itself does not draw registered panels; answered in §10.1: the
comment is accurate, the builder exists and nothing calls it); and anything in the
live app. An early guess in conversation that "registering a new document type" was missing was wrong in part: modes
already take a codec and a content sniff, and G4 and G1 are the narrower gaps above.

## 9. Findings from Matters

_Written 2026-12-12 on the branch that built `rackmac/ext/matters.rkt` (tests: `tests/matters-test.rkt`, run headless,
passing). Everything below was run headless on temp files; **nothing was run in the live app** (no GUI was driven)._

### 9.1 What was built, and where it lives

Matters is an ordinary extension: it requires `../api.rkt` (the same module as `rackmac/api`; a relative path, as
`eval.rkt` does, so a checkout never picks up an installed copy) and Racket's own libraries, nothing else. A test
reads its `require` forms and fails on anything more. It registers:

- the panel `matters` (`'right`, a tree: matter rows with their notes under them; Open is the default action; "New Note
  for Matter" is the second);
- the commands Show Matters, Hide Matters, New Note for Matter, Set Matter for This Note;
- the setting `matters-field` (default `matter`).

**Home:** `rackmac/ext/matters.rkt`, loaded by `load-builtin-extensions!` in `eval.rkt`, which `load-init!` calls right after
unloading and before `init.rkt`. The list of built-ins is written in `eval.rkt` (with `define-runtime-module-path-index`)
and not read from the directory, so the app bundle, which has no sources on disk, loads the same ones and `raco exe`
embeds them. Why before `init.rkt`: the user's file can then rebind, replace or unload what a built-in registered, as
with any other extension. It goes through `load-extension!`, so it is tracked, reloads with Reload Extensions and
unloads cleanly (the test checks commands, panel and setting are gone after `unload-all-extensions!`, and back once
after `load-init!`, also after a second one).

### 9.2 Gaps found (numbered M1...; "G" numbers are §3's)

**M1. No way to list the Library's notes (G3). Closed 2026-12-16** (§3, G3): `library-folders` and
`library-index-notes`; Matters does not use them yet. The original finding: Needed: "every Markdown note under the Library folders". Lacking: no
`library-files` in the API (`library/folders.rkt` has one, private). `setting-ref 'library-folders` works, but the setting
itself is defined in core and its name is undocumented. Workaround: walked the folders myself (`in-directory`, the same
skip list and extensions, copied). Smallest fix: export `library-folders` as documented and `library-files` (path list) from
`rackmac/api`.

**M2. No reader for front matter (G3, the "add a fact to the index" half). Closed for saved notes, 2026-12-16**
(§3, G3): the index stores front matter, read with `library-index-note-fields`/`-note-field`, `-notes-with-field` and
`-field-values` (which is the list of matters). Not closed: reading or setting a field in an open, unsaved note's
text (Set Matter still needs its own writer). The original finding: Needed: the value of `matter:`. Lacking: the
parser (`rackmac-markdown/`, `md-front-matter.rkt`) is core and tied to the formatted view. Workaround: a small reader and
writer for the one-line `key: value` subset (quoting handled), about 40 lines. It will not read a multi-line value or a
list. Smallest fix: `(front-matter-ref text key)` and `(front-matter-set text key value)` as pure functions in the API
(both return text or an edit), which the Library index could share.

**M3. A folded front-matter block cannot be edited by position. Did not hold (2026-12-12):** run with a real Formatted view
and canvas (`tests/seam-test.rkt`), a closed block's text is in `buffer-string` (`fold-snip%`'s `get-text` is the hidden
source), an edit inside it applies, the fold stays closed and re-summarizes, and undo is clean. The guess below came from
headless buffers, which have no snips. Set Matter's "folded" refusal was dead code and is removed. The original finding:
Needed: change a line inside the front matter of an open
note. Lacking: in the Formatted view the block is one fold snip, a single U+FFFC in `buffer-string` (`md-front-matter.rkt`
header), so the line has no position. Workaround: Set Matter says "front matter is folded, open it, then try again" and does
nothing. **Not verified live:** headless buffers have no snips, so the folded case is only tested as a pure function. This is
the worst gap for the real use (every note opens with the block closed). Smallest fix: an API edit by source range over
`document-text` (not editor positions), e.g. `(replace-source-range! buffer start end string)` that the renderer maps onto
snips, or `open-front-matter!` exported.

**M4. No text prompt; commands take no input (G6-adjacent).** Needed: "a matter from a list, or a new one". `pick` returns
only a listed value, and `define-command` bodies take no arguments, so a headless test cannot answer a prompt. Workaround:
`pick` for the list, `get-text-from-user` (GUI toolkit, attached in the extension namespace) for a new name, and an
exported parameter `current-matter-prompt` that the test sets through `dynamic-require` in `eval-namespace`. Smallest
fix: `(ask-text prompt #:initial)` and `(ask-choice prompt items #:allow-new? #t)` in the API, both answering from a
parameter (`current-answers`) tests can set, as the core's own dialogs do. **Done** (ARGS, merged `da34520`, 2026-12-18): Set Matter and New Note for Matter declare
`ask-choice … #:allow-new? #t`, `current-matter-prompt` and the GUI import are gone, and `pick` answers from
`current-answers` too, so every list prompt is testable without a dialog (`docs/COMMAND-ARGS-DESIGN.md`).

**M5. Buffers are used through their class, undocumented (G8).** Needed: the open note's path, one undoable replace, a
read-only check, undo in a test. Used: `send b get-path`, `begin-edit-sequence`, `delete`, `insert`, `read-only-reason`,
`undo`, `all-buffers`. All work because `rackmac/api` re-exports `racket/class` and `buffer%` is a `text%`, but none of
those methods is in the API's list, so nothing promises they stay. Smallest fix: `buffer-path`, `buffer-read-only?`,
`call-with-edit-group` (one undo step) and `replace-range!` as functions, and a sentence saying which `buffer%` methods are public.

**M6. No "create a note" (G3). Closed 2026-12-16** (§3, G3): `new-note!` with `#:text` and `#:name`, which New Note's
command now calls too. The original finding: Needed: a file in the Library with given text. Lacking: `new-note.rkt`'s logic is private.
Workaround: `(run-command 'new-note)` and edit the buffer it makes. It works and keeps New Note's folder choice, "add a
folder first" prompt and rename-on-first-save, but it ties the extension to a command name and means a dialog can appear
(the headless test has a Library folder, so none does). Smallest fix: `(new-note! #:text string)` returning the buffer.

**M7. Hook names are undocumented (G6).** Needed: when to refresh the panel. The names (`after-save`, `after-open-file`,
`buffers-changed`, `buffer-modified-changed`, `library-changed`, `library-file-changed`, `setting-changed`) were found by
`grep run-hook rackmac`. A mistyped name is not an error. `panel-view` checks the list is symbols, not that the hooks
exist. There is no cheap per-edit hook I could confirm (`text-changed` fires twice in the core and I did not check
when), so an unsaved edit to a note shows in the panel at the next of those events, not on the keystroke. Smallest
fix: a table of hook names, arguments and when they fire in `api.rkt`'s header, and a check in `add-hook!`/`#:refresh-on`
that the name is known (a warning in the Activity log).

**M8. `ext/` counted as core, so a first-party extension was not held to the public API (G7).** `eval.rkt` built its list
of "private core modules" from every `.rkt` under `rackmac/`, and the check passes a requirement made *from* a core
module. Matters would have been allowed to `(require "../editor.rkt")` without a word. **Fixed in this change:** files under
`rackmac/ext/` are not core, plus the import test above. Not tested directly (it would need a file inside the tree);
the user-extension check in `lang-test.rkt` is unchanged and passes.

**M9. `load-extension!` and reloading.** `load-builtin-extensions!` alone cannot reload: the module stays instantiated
in the namespace, so a second call registers nothing. A reload is `load-init!`, which also drops the namespace.
That is right, but nothing says it. `loaded-extensions` now includes the built-ins, so code that assumed it listed only the
user's files had to change (`tests/lang-test.rkt` now filters with `builtin-extension-names`). Loading from inside
`Rackmac.app` was checked in a built bundle by BUNDLE (`0273310`): before, Matters and Tags failed there ("instantiate: unknown module"), and now their declarations are attached from the app's registry and the `--smoke` "builtins" check holds it (the old bundle build note).

### 9.3 Awkward or undocumented, not blocking

- The panel API is clear once read, but the only documentation is `panel.rkt`'s header and `panel-test.rkt`. Row and view
  constructors are exported with a `panel-` prefix (`panel-row`, `panel-tree-view`) while the module's own docs say `row`
  and `tree-view`: easy to trip on.
- `#:on-select` fires on every selection change, so it cannot mean "open"; Open is the default action (double-click or
  Return), not a single click. This differs from "selecting a note opens it" in the brief; opening a tab on each arrow
  key seemed wrong. One line changes it.
- A panel has no close control and no command of its own: the extension had to write Show and Hide commands, and
  `panel-shown?`/`set-panel-shown!` are the only handle. A `#:toggle-command` on `define-panel` would remove this boilerplate.
- Matters' commands are in the palette only: I chose no menu entry or shortcut. `define-command` accepts `#:menu` and `#:keys`, but which menus an extension may add to, and whether a View entry for a panel should be automatic, is not written down.
- `define-setting` and `define-command` were easy and well-behaved. The setting is validated, listed with its doc in the
  Settings dialog (not looked at), and unloads.
- `#lang rackmac` is the documented language line for an extension; a built-in written as `#lang racket/base` with
  `(require "../api.rkt")` was needed so the module could be required by the loader's path in a checkout. The two should
  behave the same; not tried with `#lang rackmac` inside the tree.

### 9.4 Against G1-G8

Hit: **G3** (M1, M2, M6), **G6** (M7, M4 partly), **G7** (M8, M9: no notion of a built-in), **G8** (M5). Not hit: **G1, G4,
G5** (Matters has no view, codec or export). **G2** not hit, because a `'right` panel was enough; Matters would be better in the
Library sidebar and cannot be, still. (M3 later turned out not to hold.) The first four of M1, M2, M3 and M5 would also be needed by Tags and Linked
From (step 3), so they are the ones to do first.

**Update, 2026-12-16.** G3 is closed for reading (§3): M1, M2 (for saved notes) and M6 have API answers, and Tags moved
out of core onto them as `rackmac/ext/tags.rkt`. G2 is partly closed: the sidebar hosts `'sidebar` list panels, the
smallest host Tags needed (§3, G2), so Matters could now be a sidebar section too. Still open from this list: moving
Matters itself onto the new queries, M2's text-level reader and writer, M4, M7's name check, and M9.

### 9.5 Not verified

Everything about the live window: that the panel draws, that Show Matters opens the slot, Open and New Note for Matter from
the panel's buttons, the picker, the text prompt, the folded front-matter message, and Rackmac.app's embedded load.
`set-panel-shown!` was called headless (no window, so it only records the request).

## 10. The two hosts: sidebar sections (G2) and document views (G1)

_Written 2026-12-12 from `main` at `665eb23`, after a conversation with the owner about native controls against a
self-drawn (Skia) toolkit. A proposal, not a decision. Every claim comes from reading the code at that commit; nothing
here was built or run, and nothing was tried in the live app._

### 10.1 The finding: both hosts half-exist

Neither gap is a missing mechanism. Each is a mechanism that core uses and an extension cannot reach.

- **G2.** `panel.rkt` accepts `#:place 'sidebar`, and `panels.rkt` has the builder `make-sidebar-panel-view`, which draws a
  panel's rows on the bench with `ui/bench-table.rkt`. `tests/bench-table-test.rkt` drives it headless. **Nothing in the
  app calls it**: `library/sidebar.rkt` requires neither `panel.rkt` nor `panels.rkt`. Its five sections (Recent,
  Folders, Tags, Outline, Linked From) are fields of `sidebar-panel%`, laid out by a fixed list in `layout-sections!`.
  This settles the §8 question: the `'sidebar` host comment in `panels.rkt` is accurate. The builder exists and has no caller.
- **G1.** `document-view.rkt`'s `document-view<%>` (`make-view`, `release-view!`, `select-all`, `print-document!`) on top of
  `document.rkt`'s `document<%>` is already a view-provider interface. A Language's codec attaches a document to the
  tab (`attach-document!`), and `frame.rkt`'s `view-for!` puts that document's `make-view` where the editor canvas goes.
  One view per document, kept while the tab is open, released when it closes. The CSV grid (`lang-table.rkt`,
  `table-document%`) and the `.docx` view use exactly this. **What is closed** is everything around it, in §10.3.

Neither host needs a new drawing technology. A self-drawn toolkit (Skia, the old UI design §5.1 (git history), #249 iceboxed) would
not close either gap: a surface with nowhere to be placed is as stuck as a native one. (That still holds after the
owner's 2026-12-13 decision to move to custom controls drawn with `racket/draw`, `docs/TEXT-ENGINE-DESIGN.md` §6: the
hosts are needed whatever draws them.)

### 10.2 G2: a sidebar section host

**What a section is today** (`library/sidebar.rkt`, `ui/sidebar.rkt`, `ui/outline.rkt`): a `section-header%` that
collapses on click, with state in the setting `library-collapsed-sections` (a list of symbols); a painted list
(`outline-list%` for Tags, Outline and Linked From, `bench-list%` for Recent and Folders); a refresh method run from a
hook (`library-index-changed`, `current-buffer-changed`, `headings-changed`); `fit-short!`, which sizes a short list to
its rows so the sections below it stay in view; a place in the fixed Tab order (`next-focus`); and Return handled by an
`is-a?` check on the list's class in `on-subwindow-char`.

**What `panel-view%` draws today** for a panel: a title, an optional filter choice, the rows, a detail field (a
multi-line text field, `min-height 96`), a note line and a row of action buttons. That is right for the right-hand
slot and too heavy for a sidebar section.

**Proposal.**

1. `library/sidebar.rkt` builds one section per `'sidebar` panel, in a list it owns, after its own built-in sections. A
   section is a `section-header%` with the panel's title and the panel's view made by `make-sidebar-panel-view`.
   Collapse state goes in the same setting, keyed by the panel's name (a symbol, as now). The section is removed when
   `panels-changed` says the panel is gone, so it unloads with its extension.
2. `panel-view%` gets a **compact** form for `#:surface 'bench`: no title (the header is the title), no detail field,
   no buttons. The default action runs on Return or a double-click; the other actions go in a context menu, through
   the context registry the sidebar already uses for its `library` group.
3. Order: built-ins first, then sidebar panels by an optional `#:order` number on `define-panel` (ties by
   registration order). No dragging of sections in this step.
4. Keyboard: `next-focus` walks a list that includes the hosted sections. The Return check asks for a method
   (`activate-selected!`) instead of a class, so `bench-table%` qualifies once it has one.
5. `bench-table%` gains what `outline-list%` has and a moved section needs: rows that cannot be selected (the
   "Unlinked mentions" heading; the empty-state row), `content-height` and `fit-height!` for `fit-short!`,
   `select-quietly!` (the Outline follows the caret without running anything), and `activate-selected!`. In the panel
   description an unselectable row is a new `#:heading? #t` on `panel-row`; an empty view already has `#:empty`.

**What moving Tags and Linked From then needs from G3.** They read the index through `library/index.rkt`:
`library-index-all-tags`, `library-index-notes-with-tag`, `library-index-note`, `library-index-links-to` and
`library-index-search` (phrase search, for unlinked mentions), plus the accessors `index-note-title`,
`index-note-path`, `index-link-path`, `index-link-pos`, `index-link-context`, `index-hit-path` and
`index-hit-title`. Exporting these read-only from `rackmac/api`, documented, with the hook `library-index-changed`
named in the hook table (M7), is the whole G3 dependency for those two sections. Opening a note at a position also
needs M5's `buffer` functions (today `linked-from.rkt` sends `set-position` to the document). The Outline should move
last or not at all: it reads the current document's headings, not the index, and its `select-quietly!` follow-the-caret
behaviour is the most coupled.

**Definition of done:** a conformance test in the style of `tests/matters-test.rkt`: an extension written only against
`rackmac/api` registers a `'sidebar` panel; the test builds `sidebar-panel%` headless and checks that the section appears,
collapses with its state saved, refreshes on its hook, runs its default action on Return, appears in Tab order, and
disappears with nothing left behind after `unload-all-extensions!`.

**Accessibility, stated plainly.** Hosted sections are painted, like the sections they sit beside. The old UI design
(the accessibility note under §2.1, #399) records that racket/gui's Cocoa `canvas%` publishes no accessibility tree, so
VoiceOver does not read the Library's lists today. This proposal makes that neither better nor worse. It does make it
**one** problem: once every section goes through `bench-table%`, one NSAccessibility bridge for that class (the E10 work)
covers every extension's section as well as the built-ins. That is the real case for declarative panels over handing an
extension a canvas: what the core draws, the core can fix once.

### 10.3 G1: opening the document-provider interface

Called a **document provider** here, to avoid `panel.rkt`'s `document-view` (a panel whose rows are parsed from a
file), which is a different thing.

**What is closed today, by reading:**

1. **The names.** `rackmac/api` exports `define-mode` and `register-mode!` but not the `codec` struct (G4),
   `document<%>`, `document-view<%>`, `attach-document!` or `buffer-document`. An extension can build none of the pieces.
2. **The kinds.** `document-kind.rkt`'s `active-kind` is a fixed `cond` over Language names (`docx-mode`, `table-mode`,
   `docling-mode`, `markdown-mode`), and its predicates are called from 10 other modules, including `frame.rkt` (menus rebuild
   when `kind-signature` changes) and `commands.rkt`. A document from an extension would answer `'text` or `'code` and
   get those menus.
3. **The real contract is larger than the interface.** Core sends a document the methods of `document<%>` and also
   `begin-edit-sequence`/`end-edit-sequence` and `can-do-edit-operation?` without checking for them. It sends
   `typing-refusal` and `save-refusal` only after `object-method-arity-includes?`, so those two are optional.
   `table-document%` has 63 public methods; the ones core relies on are the 17 of `document<%>`, the 4 of
   `document-view<%>` and those three.
4. **About 33 places** test `text-document?` or `is-a? … text%` to keep text-only features (line tools, Find's
   highlighting, spell check) away from documents a model owns. That is the right default for a grid or a page, and
   nothing changes there for them. It is wrong for a document that is text in another engine:
   `docs/TEXT-ENGINE-DESIGN.md` Phase 0 turns these gates into capability checks.

**Proposal.**

1. Export from `rackmac/api`: the `codec` struct, `document<%>`, `document-view<%>`, `attach-document!`, `detach-document!`
   and `buffer-document`, and add the three edit-sequence methods to `document<%>`, so the interface states the whole
   contract.
2. Add `basic-document%` to the API: a class that implements `document<%>` over a model the extension supplies, with
   working defaults (no selection, no undo, `read-only-reason` from a field, `file-bytes` from the codec's save half, a
   counter for `edit-version`). The extension then overrides only what its document does. Without it, a first provider
   is 24 methods.
3. Open the kinds: `define-mode` gains `#:kind 'name`. `active-kind` returns a registered Language's kind before
   falling back to today's `cond`, and `register-menu-scope!` / `register-menu-group-scope!` (which already take an
   `applies?` predicate) become the documented way for that kind's menus to appear. The built-in kinds keep their
   names, so no `#:when` in core changes.
4. Two ways to provide a view, both on `make-view`:
   - **declarative** (the default to recommend): `make-view` returns a `panel-view%` of a panel description over the
     document's model (a table, list, tree or form), drawn with native controls on the paper surface, as the right-hand
     slot is. Native `list-box%` rows are VoiceOver-readable; the bench's painted rows (§10.2) are not.
   - **painted** (the escape hatch): `make-view` returns a `canvas%` subclass the extension paints with `racket/draw`,
     with colors from `ui/tokens.rkt`, which would have to be exported. **This is an owner decision (§7 question 6):**
     the old UI design's scope rule keeps custom painting to "surfaces that are ours anyway".
5. First user: move the CSV grid to the exported names only, as Matters was moved for panels. It is the smallest native
   view, and `table-document%` already implements everything in point 1. The `.docx` view moves last, as step 4 says.

**Definition of done:** a conformance test with a tiny provider written only against `rackmac/api` (a key-value file
shown as a two-column table, say): it sniffs and opens a file, shows its view in the canvas's place, answers its own
kind for the menus, saves byte for byte through its codec, survives a tab switch, and releases its view and unloads
cleanly.

**Also the text engine's way in.** `docs/TEXT-ENGINE-DESIGN.md` (Phase 3) opens plain text and code in a new engine
through this interface, behind a setting, so the provider interface should be designed with that second user in mind:
a document whose view edits text, not only a grid, and one with **no derived `text%` copy** in its tab (today every
attached document has one, kept in step by `mirror-to-tab!`).

### 10.4 Order, and how this fits §5

G2 first, then G1, as §5's steps 3 and 4 already say. G2 is smaller, half of it is tested, and Matters belongs in
the sidebar (§9.4). Inside G2, `bench-table%`'s missing methods come before the host, because the host cannot draw
Tags or Linked From without them. M5 (§9.2) is independent of both and can go first or alongside; its first part is built (`docs/TEXT-ENGINE-DESIGN.md`,
Phase 0a). M3 did not hold.

### 10.5 New questions for the owner (they continue §7)

6. May an extension's document provider paint its own view (§10.3 point 4), or only describe a panel?
   **Decided (owner, 2026-12-13): describe a panel only, for now.** An extension's view is built from Rackmac's own
   controls and views; drawing its own (a canvas and the drawing layer through the API) may come later. #544 exports
   `document-view<%>` on that footing.
7. ~~Should hosted sidebar sections wait for the bench's accessibility bridge (E10, #399)?~~ Follows from the owner's
   2026-12-13 decision that accessibility is not worth keeping native controls for: ship first, do not wait.

### 10.6 Not verified

All of it was read, not run. In particular: that `make-sidebar-panel-view`'s output sits correctly in the sidebar's
column and resizes; that a compact `panel-view%` reads well on the bench; that `active-kind` can take a registered kind
without a module cycle (`document-kind.rkt` sits below `commands.rkt` and `frame.rkt` and requires `mode.rkt`, so it
looks possible); that no caller outside the table and `.docx` modules sends a document a method missing from the list in
§10.3 point 3 (searched only for `(send (current-document) …)` and `(send doc …)`); and anything in the live window.
