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
built-in that uses `define-panel` is `annotation-panel.rkt`.

| Feature | Lives in | Could an extension build it with today's API? |
|---|---|---|
| Markdown notes: formatted view, folds, checkboxes, lists, front matter | `md-*.rkt`, `rackmac-markdown/` | Partly: commands, hooks and a mode yes; the formatted view is core drawing (G1) |
| Library: folders, recents, new note, watch, open | `library/*.rkt` | Partly: commands and settings yes; the sidebar host is fixed (G2) |
| Library index (SQLite): headings, tags, links, tasks, dates, search | `library/index.rkt`, `index-facts.rkt` | No: not exported (G3) |
| Sidebar sections: Recent, Folders, Tags, Outline, Linked From | `library/sidebar.rkt`, `tags-section.rkt`, `linked-from.rkt` | No: hard-coded in `sidebar-panel%` (G2) |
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
- **G3, the Library index is private.** The index (SQLite, written by a worker thread) and its `library-index-*` readers
  are not in `rackmac/api`. An extension cannot ask "which notes link here" or "which tasks are open". There is also
  no way to add a fact to the index (a matter number, a citation).
- **G4, codecs and `#:sniff` are internal in practice.** `register-mode!` accepts `#:codec` and `#:sniff`, but
  `rackmac/api` does not export the `codec` struct, so an extension cannot construct one.
- **G5, no import or export registry.** Pandoc and the native PDF writer are called directly; File > Export is built
  from them. An extension cannot add "Export as ... for the firm".
- **G6, hook coverage for a document's life is unchecked.** About 28 hook names fire (`text-changed`, `mode-changed`,
  `library-changed`, `external-change-changed`, ...). I did not verify that open, save, close and rename each have one.
- **G7, no packaging, enable and disable, or docs.** Extensions load from a folder or not at all. `REPLAN.md` planned this
  for v0.7 (E10, E11). There is no extension manifest beyond `declare-extension!` with an API number.
- **G8, no promise of stability.** API version 1 exists, but nothing says what changes it.

## 4. Principles for the boundary (proposed)

1. **Features use the front door.** A built-in professional feature is written against `rackmac/api` only. If it needs
   something the API lacks, the API grows (with a test), and the feature does not reach into core.
2. **The core is what no extension could provide:** the buffer, the editor and its undo, the window and its registries,
   the loader, the file safety net (recovery, external change), and the native drawing. It is small, and it stays
   Racket.
3. **The surface stays native.** Registries drawn by native controls, as `PRODUCT.md` decides; documents are the only
   buffers. No Emacs names, keys or glossary.
4. **The first-party extensions ship inside the app** (`rackmac/ext/` or equivalent) and load the same way a user's
   do, so the loader, unload and reload are exercised every launch.
5. **Pre-v1.0, macOS first,** as before. Nothing here asks for a 1.0 or for Windows work.

## 5. The plan

### Step 1: a boundary document and a conformance test (small)

Decide the core/extension line (§4) and add a test that loads a first-party extension through the normal loader in a
headless run. This makes "built on the platform" mean something measurable.

### Step 2: prove the loop with one extension that needs no new API (small)

Build **Matters** as the first extension: a panel listing notes grouped by a `matter:` front-matter field, with a
command to open it and to start a new note for a matter. It needs only things that exist today: `define-command`,
`define-panel` (a `'right` or `'dialog` panel with a `document-view` over a folder), `define-setting` and a hook.
It will show how the API feels to write against, and where the documentation is missing. This is a proposal for the
exercise, not a product decision: the owner may prefer a different first extension (an exhibit renamer is named in
`PRODUCT.md`).

### Step 3: close the gaps the second extension forces (medium)

Move **Tags** and **Linked From** out of `sidebar-panel%` into extensions. That forces G2 (a real sidebar panel host)
and G3 (a read API for the Library index). Do these two gaps first because every other professional extension needs
them.

### Step 4: views and codecs (large, one at a time)

G1 and G4: export the `codec` struct, then a **view provider** interface for a document kind, with the CSV grid as the
first user because it is the smallest native view. The `.docx` view moves last (it is the largest and depends on a
native text view).

### Step 5: export and the rest

G5 (an export registry: Word, PDF, Markdown become entries of it), then G6, G7 and G8 as needed.

### Step 6: say it in the docs

Rewrite the README opening and the repository description (still "Emacs-style desktop editor"), `PRODUCT.md`'s
"flexibility stays underneath" paragraph, and `docs/TRACKS.md` to describe two layers. Keep "nothing named after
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

## 8. Verified and not verified

Verified by reading on `70c3d2a`: the API surface (`rackmac/api.rkt`), the mode and panel registries, the sidebar and
document-kind code, which modules require `rackmac/api`, and that no sample extension exists. **Not verified:** that any
of the "no" answers in §2.2 survives an attempt to write the extension; hook coverage (G6); whether the 'sidebar panel
host comment in `panels.rkt` is stale (the sidebar code itself does not draw registered panels); and anything in the
live app. An early guess in conversation that "registering a new document type" was missing was wrong in part: modes
already take a codec and a content sniff, and G4 and G1 are the narrower gaps above.
