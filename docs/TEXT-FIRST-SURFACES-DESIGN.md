# Text-first surfaces: design

_Proposal for the owner and maintainer, 2026-10-17, revised the same day. This is **Track 3** of the four tracks in
the "Shared foundations" subsection of DESIGN.md §1, approved by the owner on 2026-10-17 (main, db866ab): text-first
surfaces and small languages. It addresses the weaknesses of the approach in DESIGN.md §1 and docs/PRODUCT.md:96,
where only documents are buffers (`text%`) and every other surface is a registry drawn by native controls, and it
designs the shared pieces Track 3 owns (§0.1). **Nothing proposed here is decided yet, no code has changed, and implementation
waits for the owner's go-ahead.** The owner is asked to decide: (1) whether durable configuration becomes text
first, changed only by positional patches (§2); (2) whether settings move to a `#lang rackmac/settings` file, which
**reverses REPLAN §6's recorded decision to use `put-preferences`** (docs/REPLAN.md:226) for settings (§3.1);
(3) whether Show Definition is visible to everyone or only behind a setting (§5, §12); (4) whether the panel
description API (§6), which Track 1 waits on, joins `rackmac/api` at API version 1 or ships as experimental;
(5) where the shared lens-law test helper lives (§9); (6) who owns the files no track has been given yet (§11).
The work items are in §11; §13 is the current status and the next steps._

## 0. The problem

Emacs makes every surface a buffer, so Copy, Search, Save and "where is this defined?" work everywhere for free.
Rackmac keeps the registries and gives documents to `text%`, but draws everything else with native controls, which
is right for an office app and costs four things:

1. **Copy, Find and Save are not uniform.** The Edit commands act on the current document: `copy` is
   `(send (t) copy)` with `(t)` = `current-buffer` (rackmac/commands.rkt:13, :479), and Find opens the find bar on
   the document (:509). The Library sidebar's painted list handles arrows, Home, End, Return and the wheel and
   nothing else (rackmac/ui/sidebar.rkt:495); the picker's rows are a `list-box%` with no Copy
   (rackmac/picker.rkt:95). With the sidebar focused, ⌘C is enabled or disabled by, and copies, the selection of the
   document behind it. A surface that is not a file has nothing to Save, while settings.rktd is saved behind the
   person's back on every change.
2. **Extensions cannot build new kinds of UI.** `rackmac/ui/*` stays private at API version 1
   (docs/UI-DESIGN.md:674). `rackmac/api` exports the registries (commands, toolbar, status and context items,
   settings) and `pick` (rackmac/api.rkt:19–28), so the only new surface an extension can make is a picker dialog.
   A Deadlines panel in the sidebar is out of reach.
3. **Surfaces cannot say where they were defined.** `define-command` is a `syntax-parse` macro
   (rackmac/command.rkt:88) whose expansion hands the name, keywords and body to `register-command!` and drops the
   use site; `define-setting` (rackmac/settings.rkt:84) and `define-mode` (rackmac/mode.rkt:30) are
   `define-syntax-rule`s with the same result; `add-toolbar-item!`, `add-context-item!` and `add-status-segment!`
   are plain functions (rackmac/toolbar.rkt:31, rackmac/context-menu.rkt:25, rackmac/status.rkt:22). DESIGN.md §7
   promises `find-definition` reading "metadata straight from the registries" (DESIGN.md:397); that metadata is not
   recorded.
4. **Each native surface costs its own widget code.** The sidebar paints its own list (rackmac/ui/sidebar.rkt, 516
   lines) because mrlib/hierlist's selection color, disclosure arrows and row heights are not reachable through its
   API (sidebar.rkt:17–22); the outline is a second painted list (rackmac/ui/outline.rkt, 237 lines) because
   headings do not fit the folder model; the Settings dialog (92 lines) and the picker (112 lines) are two more
   one-off renderers. Each handles focus, keys and drawing itself, and none implements Copy or Find.

**Measured or read this session (Racket 9.3 CS, Apple Silicon):**

| Question | Result |
|---|---|
| Does `put-preferences`, which `store-set!` calls (rackmac/store.rkt:45), keep a hand-written comment? | **No.** A two-entry file with a leading `;;` comment and a trailing `;` comment, after one `put-preferences` of one name: both comments gone, the list re-laid out one entry per line |
| Does `quote-srcloc` (`syntax/location`, in `base`) inside a macro record the use site? | **Yes.** `(def foo)` at line 8, column 0 gave `(srcloc path 8 0 308 9)` |
| Where are the comments, given that `read-syntax` drops them? | `racket-lexer` (syntax-color-lib, already a dependency through rackmac/highlight.rkt:5) returns `comment` and `sexp-comment` tokens whose start and end are in the same 1-based positions as `syntax-position`: for `;; keep dark for court⏎(setting editor-theme 'dark) ; trailing⏎#;(setting x 1)`, comment 1–23, datum at 24 span 28, comment 53–63, `#;` 64–66. The lexeme text came back one character short of the source slice, so positions are trusted and lexeme text never is |
| Can `#lang rackmac/settings` coexist with the module `rackmac/settings.rkt`? | **Yes.** In a scratch collection, `#lang zz/settings` read through `zz/settings/lang/reader.rkt` with a `zz/settings.rkt` module beside it |
| Does re-exporting `rackmac-markdown/edits.rkt` keep the Markdown library out of a settings module? | **No.** edits.rkt requires ast.rkt and inlines.rkt, which load chars.rkt, entities.rkt (the 2,231-entity table) and refs.rkt; only the block parser stays out. Hence the split in §2.4 |
| How many registrations would carry a source location? | 149 `define-command` forms (one more is an example inside the init template string), 20 `define-setting`, 15 `add-toolbar-item!`, 6 `add-context-item!`, 7 `add-status-segment!`, 5 `define-mode`; and one direct `register-command!` loop that registers the nine Go to Tab commands (rackmac/commands.rkt:351). Counted by grep with the macros' and functions' own definitions excluded |
| What happens to a value set both by init.rkt and in the Settings dialog? | Read from the code, not run: a global `setting-set!` always writes settings.rktd (rackmac/settings.rkt:131–134), and init.rkt runs again at every launch and Reload Extensions (rackmac/eval.rkt:225), so **the dialog's change is silently reverted** the next time init.rkt runs |
| Is a built-in definition's source file on disk in Rackmac.app? | **No**, read from the code: every library is embedded in the executable and there are no collection directories to fall back on (rackmac/eval.rkt:33–37). init.rkt and `ext/*.rkt` are real files |
| Which documents give the Outline headings? | Only Markdown: rackmac/library/outline.rkt:20–23 asks `markdown-parser-document`, so any other Language gets an empty list; rackmac/headings.rkt walks Markdown blocks only (:20–31) |
| Is the Activity log stored? | **No.** It is a hidden document named "Activity" (rackmac/editor.rkt:134), appended to as plain lines and marked unmodified after each (:152); nothing writes it to disk |
| gui-easy | In the package catalog ("A declarative API on top of racket/gui"), not in the main distribution, not installed here |

### 0.1 Where this sits among the tracks

The approved Shared foundations give Track 3 these pieces, each designed here:

| Foundations item | Here | Track 3 builds | Needs from another track |
|---|---|---|---|
| 1, one owner per document: for text-first files the owner is the file's text | §2 | the text-first loop | — |
| 3, names: `text-projection<%>` for surfaces that are not documents | §4 | `list-projection<%>` over Track 0's `text-projection<%>` (rackmac/document.rkt), and its three implementations | Track 1 routes Copy, Select All, Find and Save to it in commands.rkt, with `document<%>` at `rd-surface` |
| 4, one anchor | §7 | carrying anchors across patches with `map-position` | Track 0, landed in 684262e on `docling-mode`: `anchor`, `make-anchor`, `anchor-stale?` (rackmac/document.rkt) and `buffer%`'s `edit-version` |
| 5, one patch library | §2.4 | `rackmac/patch.rkt` | — |
| 6, one annotation model, one native panel | §7 | the model and the panel | Tracks 1 and 2 store comments in their formats; the assistant writes suggestions |
| Who owns the shared files: headings as a Language capability | §8 | the provider registry and Markdown's provider | Track 2 implements Docling's (`dl-outline-source`) |
| One lens-law test helper | §9 | the helper | Track 2's `dl-sync` and Track 1's `rd-ops` use it |

Files Track 3 owns when implementing: command.rkt, settings.rkt, store.rkt, ui/settings-dialog.rkt, the Activity
log in editor.rkt, headings.rkt, library/outline.rkt, the panel API and the annotation panel. Track 3 changes none of
buffer.rkt, mode.rkt, fileio.rkt, recovery.rkt, doc-text.rkt (Track 0) or commands.rkt and frame.rkt (Track 1); where
the design needs a change in one of them, §11 names it as a request to that track. Files the design touches that no
track has yet are listed in §11 for the owner to assign.

## 1. Two kinds of surface

A surface is **durable** when what it shows is something a person expects to find again tomorrow, back up, sync,
diff or send to a colleague. It is **ephemeral** when it is computed from other state and thrown away. Durable
surfaces become **text first**: a file is the truth and the native controls are a view of it (§2). Ephemeral
surfaces stay **object first** and gain a text projection, so Copy, Find and Open as Document work on them (§4).
Machine-only state (recents.rktd, recovery snapshots, the Library index) is neither: nobody writes comments in it,
so writing it whole loses nothing, and it stays as it is.

| Surface | Kind | Today | Becomes |
|---|---|---|---|
| Settings | durable | settings.rktd, rewritten whole by `put-preferences`; the dialog is generated from `define-setting` | `<config>/settings.rkt` in `#lang rackmac/settings`, parsed with positions; the dialog patches it (§3.1) |
| Shortcuts | durable | `bind-key!` calls in init.rkt (rackmac/api.rkt:32) | shortcuts set in the GUI go to their own file, `<config>/shortcuts.rkt` in `#lang rackmac/keymap` (DESIGN.md §2's "Domain languages" row names it); `bind-key!` in init.rkt stays code, shown read-only (§3.2) |
| Toolbar layout | durable | not built: fixed registrations in rackmac/toolbar-defaults.rkt; "Add to Toolbar" is design (DESIGN.md §14.3) | designed text first from the start |
| Templates | durable | **already text**: .md files with four placeholders (rackmac/templates.rkt) | unchanged; they are the model the others follow |
| Saved searches | durable | not built | designed text first: a Markdown note whose list items are searches (§3.3) |
| Activity log | durable | an in-memory buffer of plain lines, lost on quit | the sink of the logger receiver REPLAN §6 already plans (docs/REPLAN.md:221): a Markdown-shaped file, not a new store (§3.4) |
| Comments and suggestions | as the format says | not built | one model and one native panel; stored by each document's owner, never in a Markdown note's file (§7) |
| Palette and picker results | ephemeral | `list-box%` rows in a modal dialog (rackmac/picker.rkt) | `text-projection<%>` in picker.rkt (§4) |
| Library lists | ephemeral | painted `bench-list%` (rackmac/ui/sidebar.rkt) | `text-projection<%>` in `bench-list%` |
| Outline | ephemeral | painted list (rackmac/ui/outline.rkt) of Markdown headings only | `text-projection<%>`; headings from any Language that provides them (§8) |
| Find results | ephemeral | highlights in the document (rackmac/find-highlight.rkt); the sidebar Find panel is design (DESIGN.md §14.3) | `text-projection<%>` when the panel is built (it is a §6 list view) |
| Describe and Explain output | ephemeral | **already a text buffer** (`show-text-buffer!`, rackmac/commands.rkt:1011) | unchanged, plus "Defined in … line N" (§5) |

So two durable surfaces become a grammar over something that already exists or is already planned (settings, the
Activity log), one already is the model (templates), and three are designed text first before anyone builds them
object first (shortcuts, toolbar layout, saved searches).

## 2. The text-first loop

1. **The text is the truth.** A file in the config folder (settings, shortcuts, toolbar layout) or a note (saved
   searches).
2. **A pure grammar** turns the text into objects: `parse : string → (values objects problems)`. Every object
   carries the half-open range `[start, end)` of its whole entry and of each value inside it.
3. **Native controls draw the objects**: the Settings dialog's rows, the toolbar's buttons.
4. **A GUI action becomes a patch**: a list of `edit` records from the one patch library (§2.4) that replace exactly
   the characters of one value, or insert one new entry at a position the grammar computes.
5. **Apply, then reparse.** The patch is applied to the text, the file is written atomically (temp file and rename,
   as `put-preferences` already does), the text is parsed again, and the controls are redrawn from the new objects.
   The text is never regenerated from the objects, so the person's comments, blank lines and ordering survive.

Rackmac already does this for notes. Clicking a checkbox (rackmac/md-checkbox.rkt:56) calls `toggle-task-at!`
(:138), which asks rackmac-markdown's `toggle-task-edits` for the edit of the three characters of `[ ]`, applies it
as one undo step and lets the restyle reparse. settings.rktd is the opposite: `store-set!` hands a value to
`put-preferences`, which writes the whole file again and drops every comment (§0).

Two rules keep the loop deterministic when something else has touched the text:

- **Patches are computed at write time from a fresh parse, never replayed.** Before applying a dialog change, the
  grammar reparses the current text (the file on disk, or the open buffer); if it differs from the last parse (a
  sync client, another editor, a hand edit), the object edit is re-expressed against the new objects. A patch is
  never shifted by offset across a reparse.
- **An open file is edited as a document.** When the settings file is open in a tab, the dialog patches that buffer
  as one undo step instead of the file on disk, and the caret and selection are carried across the patch with
  `map-position` (§2.4). If the buffer had no unsaved changes before the patch, it is saved right after, so the
  dialog still applies at once and the tab does not suddenly show as unsaved.

### 2.1 Positions

Objects store **0-based character offsets**, half-open, the same convention as rackmac-markdown and `text%`
(docs/MARKDOWN-DESIGN.md §1.1). `syntax-position` and the lexer's positions are 1-based and also count characters
when the port counts lines, and fileio.rkt normalizes line endings to `\n` on load, so the mapping is subtract one.
Lines and columns, for "line N" in the UI, are derived from offsets, never stored.

### 2.2 Determinism conditions and laws

The loop is a lens in the sense of Foster et al. (TOPLAS 2007): `get` is the parse, `put` takes the old text and an
edited object and returns the patched text. Five properties, each a property test through the shared helper (§9):

1. **Determinism.** `parse` is a pure function of the text: no registry, no clock, no file system. Equal text gives
   `equal?` objects. Checking against the registry (is this setting known, does its value satisfy the contract) is
   a separate pass, `check : objects registry → problems`, that never changes the objects.
2. **GetPut: the identity edit changes nothing.** `put(text, get(text)) = text`, character for character. Setting a
   value to the value it already has produces no patch. This is the law that guarantees comments survive.
3. **PutGet: a patch then a reparse is the intended edit.** For every object edit the grammar supports (set a
   value, add an entry, remove an entry, move an entry), `get(put(text, v′)) = v′` modulo positions.
4. **Undo.** When the patch went to an open buffer as one undo step, undoing it gives back the old text exactly.
5. **Locality.** A patch touches only characters inside the edited entry's span, plus its attached comments when
   the entry is removed or moved (§2.3). A sync client or git shows a one-line diff for a one-setting change.

The generator follows rackmac-markdown/tests/incremental-test.rkt: seeded (it prints the seed and the failing edit,
:12–14), producing entries, comments in every position, blank lines, `#;` datums, names that are not registered and
values of every contract, then random sequences of object edits. No new dependency.

### 2.3 Which comments belong to an entry

Racket's reader drops comments, so a structural edit (remove or move an entry) needs a rule for which comments go
with it. The comments are found with `racket-lexer` by position and the source is sliced by position (§0: the
lexeme text is not reliable). The rule:

- **Leading:** a run of comment lines immediately above an entry, with no blank line between the run and the entry,
  belongs to that entry.
- **Trailing:** a comment that starts on the line where an entry ends, after it, belongs to that entry.
- **Free-standing:** every other comment (after a blank line, at the top of the file before a blank line, at the
  end) belongs to the file and never moves.
- **`#;` datums** are entries switched off: kept verbatim, never parsed as settings, never patched.
- **Block comments** `#| … |#` follow the same rules, by the line they start on.

Removing an entry deletes its span, its attached comments and one line ending. Moving carries them. Adding inserts
`(name value)` on a new line after the last entry of the same category, or before the file's trailing free-standing
comments when there is none. The dialog itself only sets values and adds entries (§3.1), so the rule matters for
extensions and AI edits that reorganize a file, not for everyday use.

### 2.4 Patches: one patch library (foundations item 5)

The patch layer already exists in rackmac-markdown, and nothing in it is specific to Markdown:

| Piece | Where today | What it does |
|---|---|---|
| `(struct edit (start end text))` | rackmac-markdown/ast.rkt:109 | the patch record: replace `[start, end)` of the old text by `text` |
| `normalize-edits` | rackmac-markdown/edits.rkt:34, **private** | sorts by `(start, end)`, merges insertions at one point, raises on overlap, and **drops an edit whose text equals the characters it replaces**: GetPut (§2.2) for a single edit, so setting a value to the value already there writes nothing. The Markdown operations call it at 12 sites |
| `apply-edits` | rackmac-markdown/edits.rkt:56, exported (main.rkt:38) | the new string: for a settings file that is not open, patch the text, then write it atomically |
| `map-position` | rackmac-markdown/edits.rkt:71, exported (main.rkt:39) | carries a position of the old text into the new one with a bias: the caret of an open settings buffer, and annotation anchors (§7) |
| `apply-md-edits!` | rackmac/md-doc.rkt:29 | applies edits to a buffer last to first inside one edit sequence, as one undo step; its body uses nothing from Markdown |

The app reaches them through **one module, `rackmac/patch.rkt`**, and nothing outside the Markdown code requires
rackmac-markdown for patching. Because edits.rkt loads the inline parser and the entity table (§0), the generic
pieces first move into a base-only module of their own inside the library:

- `rackmac-markdown/patch.rkt` (new, requires only `racket/base`): `edit`, moved from ast.rkt, which re-exports it so
  every existing `edit` is the same struct; `normalize-edits`, now exported; `apply-edits`; `map-position`. edits.rkt
  requires it instead of defining them, and main.rkt keeps exporting the same names with the same contracts.
- `rackmac/patch.rkt` (new): re-exports those four, and holds the buffer applier as `apply-edits!`;
  md-doc.rkt's `apply-md-edits!` becomes an alias of it.

The settings grammar requires `rackmac/patch.rkt` only. The Markdown-shaped grammars of §3.3 and §3.4 also need
rackmac-markdown's parser, which they require for that, not for patching.

## 3. Small languages

Each language has three parts, following the existing three-line `rackmac/lang/reader.rkt`:

- `rackmac/<name>/lang/reader.rkt`: a `syntax/module-reader` naming the module language (measured in §0 to work
  next to a module of the same name).
- `rackmac/<name>/grammar.rkt`: pure. `syntax-parse` over the `read-syntax` result, comments merged in from the
  lexer by position, objects and problems out. No GUI, no registry.
- The module language, whose `#%module-begin` calls **the same grammar** at compile time and expands to a module
  providing the objects as data, so `raco make`, DrRacket and Rackmac's own Run report errors at the right place.

**The Settings dialog parses the file and never evaluates it.** Nor does anything else in the app: it reads the
text and calls the grammar. A settings or shortcuts file therefore cannot run code, and the parse that draws the
dialog is the parse that computes its patches. The `#lang` line exists so the file is a real module to Racket's
tools, not so Rackmac can `dynamic-require` it.

The config folder, as proposed:

| File | Kind | Edited by |
|---|---|---|
| `init.rkt`, `ext/*.rkt` | code, `#lang rackmac` | people only; the GUI never writes them |
| `settings.rkt` (`#lang rackmac/settings`), `shortcuts.rkt` (`#lang rackmac/keymap`, later) | text first | people, and the GUI through patches |
| `activity.md` | Markdown-shaped log | the logger receiver (§3.4) |
| `recents.rktd`, `recovery/` | machine state | the app, whole, as today |

Grammars a lawyer will see are **Markdown shaped** and are not `#lang`s: an ordinary .md file, parsed by
rackmac-markdown, with a small grammar over its tree (list items, bold names, code spans, front matter). Templates
already work this way. The `#lang`s are for files only power users open: settings, shortcuts, toolbar layout.

### 3.1 `#lang rackmac/settings`

```racket
#lang rackmac/settings
;; Settings for Rackmac. The Settings dialog edits this file in place and keeps your comments.

;; Court filings are reviewed on paper.
(pdf-paper-size letter)
(editor-theme dark)          ; also in the evening
(wrap-width 72)

;; From the Deadlines extension; kept while it is not loaded.
(deadlines-default-days 14)
```

- **File.** `<config>/settings.rkt`, beside init.rkt, replacing settings.rktd. It is not the module
  `rackmac/settings.rkt` that the rest of this document cites. `load-init!` loads only init.rkt and `ext/*.rkt`
  (rackmac/eval.rkt:6), so the file is never instantiated by accident either.
- **Grammar.** Each entry is `(name value)`: `name` an identifier, `value` exactly one literal datum (number,
  string, boolean, symbol, list), never evaluated. Anything else is a problem with its position, and the file still
  parses around it. A computed value belongs in init.rkt.
- **Check.** After extensions load, each entry is checked against the `define-setting` registry: an unknown name
  or a value that fails the contract is reported to the Activity log with "settings.rkt, line N", and the default is
  used, as `register-setting!` does today (rackmac/settings.rkt:70–78). **An entry for a name that is not registered
  (an extension not loaded now) is kept verbatim**: GetPut forbids dropping it, and the setting comes back when the
  extension does.
- **Write-back.** Changing a row patches that entry's value span (`72` → `80`); a row with no entry adds one
  (§2.3). **Reset to Default writes the default value into the entry** rather than deleting it, so nothing the
  person wrote around it is lost; deleting an entry is a text edit the person makes in the file.
- **Scope.** Global values only, as settings.rktd stores today; document and Language overrides stay session-only
  (rackmac/settings.rkt:13–16). A later `(for-language markdown (wrap-width 72))` form would be one more entry kind.
- **Migration.** On the first launch with the new code, if settings.rktd exists and `<config>/settings.rkt` does
  not, the file is generated once, one entry per line in name order under a header comment, and settings.rktd is
  renamed to settings.rktd.migrated. This is the only time the file is written whole, and `put-preferences` had
  already dropped any comments there were.

**A proposed change to REPLAN, for the owner.** REPLAN §6 records the decision to use `put-preferences` for settings
and recents: "Adopt. `put-preferences` with its filename argument pointing into the config dir", because it is "Zero
code to write; human-readable" (docs/REPLAN.md:226, `settings-store`, v0.3, built as rackmac/store.rkt). This
proposal **reverses that decision for settings**. The file stays human-readable, but `put-preferences` cannot keep
what a human writes in it (§0), cannot say where a value came from, and turns every change into a whole-file
rewrite. Recents keep `put-preferences`: they are machine state. The proposed replacement row for REPLAN §6:

| Proposal | Decision | Release | Size | Why |
|---|---|---|---|---|
| A text-first settings file instead of `put-preferences` for settings | **Adopt, replacing the settings half of `settings-store`.** `<config>/settings.rkt` in `#lang rackmac/settings`, parsed and never evaluated, patched in place (TEXT-FIRST-SURFACES-DESIGN §3.1); recents.rktd keeps `put-preferences` | owner to set | M (`tfs-settings-lang`) | comments survive, provenance is shown, a change is a one-line diff |

### 3.2 Values and shortcuts that code sets

init.rkt stays a file that only people edit. A value it sets is shown in the dialog **read-only**, with "Set by
init.rkt, line 12" and a link that opens init.rkt at that line. This needs two changes:

- `setting-set!` called from code is **session-only**: it no longer writes the settings file. init.rkt sets the
  value again at every launch anyway, and this ends the silent revert in §0. A script that really wants to change
  the file calls a new `setting-save!`, which goes through the grammar and patches like the dialog does.
- `setting-set!` records where it was called from. It is exported from `rackmac/api` as a macro with an identifier
  fallback (§5.1): a call `(setting-set! 'wrap-width 72)` records the use site's line; a bare reference such as
  `(apply setting-set! args)` gets the function, which records the loading file from `current-extension`
  (rackmac/owner.rkt:11) and shows "Set by init.rkt" without a line.

Shortcuts follow the same rule. A shortcut set in the GUI (a Keyboard Shortcuts pane, when one is built) is written
to `<config>/shortcuts.rkt`, never to init.rkt. `bind-key!` in init.rkt is code: the pane shows those bindings
read-only with "Set by init.rkt, line N", recorded the way `setting-set!` records its site.

Precedence does not change: what code sets wins over the files, as it does today because init.rkt runs after
settings load. What changes is that the dialog says so instead of appearing to accept a change it will lose.

### 3.3 Saved searches

As a note a lawyer can read, reorder and sync:

```markdown
# Saved searches

- **Smith matter, open tasks**: `#smith TODO`
- **Due this week**: `due:week`
```

Each list item whose first child is bold text followed by a code span is a search; any other content is prose and
is left alone. The query syntax is left to `tfs-saved-searches` (§11, later).

### 3.4 The Activity log: the logger receiver's sink

REPLAN §6 already adopts Racket loggers for the Activity log: "`define-logger rackmac`, per-extension topics, a
receiver thread feeding Activity; `message` keeps its API", which "removes the `Activity` buffer as a pseudo-document"
(docs/REPLAN.md:221, `loggers`, v0.5). The text-first Activity log is **that receiver's sink, not a new store**. The
receiver thread turns each log event, `(vector level message data topic)`, into one entry and appends it to
`<config>/activity.md`:

- **level** → severity: `error` and `warning` are written as **Problem** and **Warning**, `info` plainly, `debug`
  not at all;
- **topic** → the extension that logged it, which is what "Disable this extension" needs;
- **message** → the entry's text, without the `topic: ` prefix Racket adds to it (measured: a `warning` logged
  with topic `topic-x` arrives as `#(warning "topic-x: hi" 42 topic-x)`);
- **data** (an exception, or a detail string) → a nested Details item.

```markdown
## 2026-10-17

- 14:02 **Problem** in deadlines.rkt: deadlines-default-days must be a number; using 14.
  - Details: deadlines-default-days: "fourteen" does not satisfy its contract
- 14:05 Saved Smith memo.md
```

One heading per day. `message`, `log-message` and `report-error!` keep their APIs: they log, and the receiver
writes. The Activity panel is a §6 `document-view` over this file, so every entry is an object with a position and
its actions (Details, Disable this extension) know which entry they act on. Old days are trimmed at launch; the
cap is set in `tfs-activity-log`.

## 4. Ephemeral surfaces: `text-projection<%>`

Both interfaces exist: Track 0 landed them in `rackmac/document.rkt` (684262e, on `docling-mode`). Documents
implement `document<%>`, and `buffer%` already does; Track 1 ports the commands to it at `rd-surface`. Every surface
that is not a document implements `text-projection<%>`, whose two methods are `projection-text` (the surface's
text, as Copy and Find see it) and `projection-title` (what Open as Document names the new document). The name
avoids "surface", which is the paper color token (`color-token 'surface`, rackmac/md-checkbox.rkt:106).

Those two methods cover Open as Document and copying a whole surface. A list also has a selection, so Track 3 adds an
interface that extends Track 0's, in a Track 3 module, leaving document.rkt as it landed:

```racket
(define list-projection<%>
  (interface (text-projection<%>)   ; projection-text, projection-title: rackmac/document.rkt
    projection-selected-text  ; -> (or/c string #f): the selected rows, in projection-text's format
    projection-select-all!    ; -> void
    projection-find!))        ; string (or/c 'forward 'backward) -> boolean: select the next matching row
```

Folding the three methods into `text-projection<%>` itself is the alternative, if the owner prefers one interface;
it would be a change to Track 0's file. A list's `projection-text` is every row, one line each, columns joined by a
tab, so a paste into Word or Excel makes a table. `(focused-text-projection)` returns the focus owner when it
implements `text-projection<%>`, else `#f`. The behavior it enables:

- **Copy** and **Select All**: on a focused `list-projection<%>`, the selected rows (Select All selects every row);
  on a focused plain `text-projection<%>`, the whole `projection-text`; otherwise the current document. `#:when`
  follows the same rule, so Copy is enabled by the list's selection, not the document's.
- **Find** (⌘F, ⌘G): on a focused `list-projection<%>`, the find bar searches its rows instead of the document; on a
  plain projection Find is disabled, with Open as Document as its help.
- **Save** on a projection: disabled, its help saying "A list is not a file. Use Open as Document to save a copy."
  Durable surfaces are files, so Save saves the backing file (§2).
- **Open as Document** (new, on the surfaces' right-click menu and in the palette): a new untitled document whose
  text is `projection-text`, which can then be saved, printed or exported like any note.

**The seam with Track 1.** Copy, Select All, Find and Save are defined in commands.rkt, which is Track 1's. Track 3
delivers `list-projection<%>`, `focused-text-projection`, the three implementations and the Open as Document
command (in a Track 3 module). The dispatch, a focused projection first and then the current `document<%>`, goes into those four
commands when Track 1 ports them to `document<%>` at `rd-surface`.

The three implementations: the picker's list (rackmac/picker.rkt; the picker is a modal dialog, so it handles ⌘C and
⌘A in its own `on-subwindow-char` at :80 rather than relying on the menu bar), `bench-list%`
(rackmac/ui/sidebar.rkt) and the outline list (rackmac/ui/outline.rkt), each a `list-projection<%>`. Every renderer
in §6 inherits it.

## 5. Source locations and Show Definition

### 5.1 Recording the site

One pure module, `rackmac/definition-site.rkt`: `(record-site! kind name srcloc)` and `(definition-site kind
name)`, with `register-undo!` so unloading an extension removes its sites. Kinds: `command`, `setting`,
`toolbar-item`, `context-item`, `status-segment`, `setting-value` and `binding` (§3.2), `panel` (§6), and `mode` once
Track 0 records it.

- **`define-command`**: the template adds `#:site (quote-srcloc #,stx)`; `register-command!` takes `#:site` with
  default `#f`, so its one direct caller, the loop that registers Go to Tab 1–9 (rackmac/commands.rkt:351), keeps
  working; passing `#:site (quote-srcloc)` there is a one-line request to Track 1.
- **`define-setting`**: from `define-syntax-rule` to `define-syntax` with the same pattern, so the use site is in
  hand, then `#:site` as above.
- **`define-mode`** (rackmac/mode.rkt:30) needs the same change, in Track 0's file: a request to Track 0, not part of
  Track 3's work. It is still a `define-syntax-rule` after Track 0's 684262e (mode.rkt:49 there). Until then a mode has no site and Show Definition is not offered for it.
- **`add-toolbar-item!`, `add-context-item!`, `add-status-segment!`, `setting-set!`, `bind-key!`**: each registry
  gets the split the command registry already has, a macro people write and a function it calls. The exported name
  becomes a macro: an application expands to the function plus `#:site (quote-srcloc …)`; a bare identifier expands
  to the function itself, which records `current-extension`'s file only. The built-in defaults
  (rackmac/toolbar-defaults.rkt and friends) use the macro too, so built-ins have sites.

### 5.2 Showing it

- **Toolbar buttons and status-bar segments**: right-click → Show Definition.
- **Settings rows**: right-click → Show Definition (the `define-setting`), next to the "Set by init.rkt, line N"
  link of §3.2 (the value).
- **Menu items**: native macOS menu items cannot carry a context menu, so the path is Help > Explain a Command…,
  whose output (already a text buffer) gains "Defined in rackmac/commands.rkt, line 479" as a link, and the
  palette's footer (`pick #:footer`) shows the same line for the highlighted command. Explain a Command is defined in
  commands.rkt (Track 1): Track 3 supplies `site-label` and `show-definition!`, and Track 1 adds the line.

Show Definition has exactly two outcomes:

- **The file is on disk**: it opens at the line, with the definition selected. Rackmac's own source opens
  read-only with a reason ("Part of Rackmac"), through `set-read-only!`, the one piece of read-only state Track 0
  gave `buffer%` (684262e). init.rkt and `ext/*.rkt` are always on disk and open as ordinary documents, so whatever
  a person or an extension defined can always be opened and edited.
- **It is not**: in the built app every library is embedded in the executable (rackmac/eval.rkt:33–37), so the
  path `quote-srcloc` recorded at build time names nothing. Show Definition then shows "Built into Rackmac
  (rackmac/commands.rkt, line 479)" as text, with no jump and never an error.

## 6. Panel descriptions

Extensions describe a panel as data, and Rackmac draws it with a few generic renderers. `rackmac/ui/*` stays
private: the description is the API, not the widgets. Track 1's `rd-surface` waits on this API (foundations,
"Order"), so `tfs-panels` is on Track 1's critical path.

```racket
(define-panel deadlines
  #:title "Deadlines"
  #:place 'sidebar                                   ; 'sidebar, 'right or 'dialog
  #:view (table-view #:columns '("Due" "Matter" "Task")
                     #:rows (lambda () (deadline-rows))      ; -> (listof row)
                     #:refresh-on '(library-indexed))        ; hook names, rackmac/hook.rkt
  #:actions (list (panel-action "Open Note" open-row! #:default? #t)
                  (panel-action "Mark Done" mark-done! #:when row-open?)))
```

A `row` is `(row key cells data)`: a stable key (so the selection survives a refresh), the strings drawn, and the
value actions receive. `'right` is the annotation panel's place (§7). The views:

| View | Drawn by | Notes |
|---|---|---|
| `list-view` | `bench-list%`, flat (`layout-bench-rows #:flat?`) | one column, optional icon |
| `tree-view` | `bench-list%`, folders | children made lazily, as `bench-row%` does on first open |
| `table-view` | in a dialog, the picker's `list-box%` with column headers; on the sidebar, a painted table | a native `list-box%` draws the OS's light table on the dark bench (rackmac/ui/sidebar.rkt:3–4), hence the painted variant |
| `form-view` | the Settings dialog's rows: `check-box%`, `choice%`, `text-field%` (rackmac/ui/settings-dialog.rkt:40–60) | `'dialog` only, for the same reason |
| `document-view` | a text file plus a grammar, shown through one of the views above | rows are objects with positions; an action returns object edits, which the framework turns into `edit` patches (§2, §2.4). This is the text-first loop offered to extensions, and how the Activity panel is drawn (§3.4) |

What every panel gets without extension code: `text-projection<%>` (Copy, Select All, Find, Open as Document), Show
Definition (the `define-panel` site), keyboard and focus as the painted lists already handle them, light and dark
from rackmac/ui/tokens.rkt, and removal when its extension unloads. An extension never requires `racket/gui`.

The sidebar's Recent and Folders lists and the outline become the first three panels drawn this way, which is how
the renderers are proved and how weakness 4 shrinks: one list renderer instead of one per surface. The annotation
panel (§7) is the first new one.

_As built (first slice, 2026-10-17):_ rackmac/panel.rkt is the pure registry (`define-panel` records its
`quote-srcloc` site; registrations unload with their extension; `'panels-changed` runs on every change), and
rackmac/ui/panel-view.rkt the native renderer for `'right`, the only place so far. `list-view`, `table-view` and
`tree-view` are drawn by one `list-box%` (a tree's children indented under their parent), with a read-only detail
field, a `#:note` line, and the actions as buttons in rows of three. The rows implement `list-projection<%>`
(rackmac/projection.rkt). rackmac/panels.rkt fills the right-hand slot that frame.rkt now places right of the
document area (`register-right-slot!`, built like the sidebar). Still to come in `tfs-panels`: the `'sidebar` and
`'dialog` places, `form-view`, `document-view`, and Recent, Folders and the outline moved onto the renderers.

**Prior art: gui-easy** (in the catalog as "A declarative API on top of racket/gui"), where a view is a value and
state changes re-render it. It is not in the main distribution, so it is not a dependency. What is borrowed is the
idea that a view is data; refresh uses the hooks Rackmac already has instead of a new state mechanism.

## 7. Annotations: one model, one native panel (foundations item 6)

The `.docx` and Docling modes show comments, and the assistant (docs/ASSISTANT-DESIGN.md) offers suggestions. All
three use one model and one panel, which Track 3 builds; none builds its own.

**Model** (rackmac/annotations.rkt, pure), the foundations' fields:

```racket
(struct annotation (id anchor author time text kind replacement state replies) #:transparent)
;; kind: 'comment or 'suggestion; replacement: a string for a suggestion, else #f
;; state: 'open, 'resolved or 'outdated; replies: (listof reply)
(struct reply (author time text) #:transparent)
```

`author` comes from the one `author-name` setting, shared by both editors, which Track 0 already defines in
rackmac/document.rkt (684262e).

**Anchors** are Track 0's `anchor` (rackmac/document.rkt): `(anchor document version locator)`, made with
`make-anchor`, and stale by `anchor-stale?` as soon as the document's `edit-version` moves, which is after every
edit. So an annotation does not keep one anchor for life. In a document the `text%` owns, the store listens to
`'text-edited` (rackmac/buffer.rkt:384, which spell checking already uses; it reports the start, old end and new
length of each edit), carries the locator through the edit with `map-position` (§2.4), and makes a fresh anchor at
the new version, so a comment stays on its words as text is typed around it. Two rules decide `outdated`, and both are deterministic:

- a **comment** becomes outdated only when its whole range is deleted;
- a **suggestion** becomes outdated when any edit touches its range, because its replacement was written against
  the old text and is never applied to a changed one.

**Storage belongs to the document's owner** (foundations item 1), so the panel never knows the format. A document
supplies its annotations through three functions (`document-annotations`, `add-annotation!`, `update-annotation!`)
and runs the `annotations-changed` hook: Docling keeps them in its notes layer (Track 2), `.docx` in `comments.xml`
(Track 1), and Markdown in memory only, never in the note's file.

**Panel.** One native panel on the right (`#:place 'right`), drawn by §6's `tree-view`: a thread is a row (author,
time, first line, state) and its replies are children. Actions: Reply, Resolve, Reopen, and for a suggestion Accept
and Reject. The right panel's colors are UI-DESIGN's call: if it takes the dark bench colors, Reply opens a small
dialog rather than an inline native field, for the reason `form-view` is `'dialog` only (§6). Selecting a thread selects its anchored range in the document; moving the caret into an anchored range
selects its thread (the acceptance `rd-comments-pane` states). Accepting a suggestion applies its replacement
through the document's owner: a patch through `rackmac/patch.rkt` as one undo step in a `text%` document, the core's
operation in `.docx`. The panel implements `text-projection<%>` like every panel, and **Save Review as Note** writes
that projection as a new Markdown note (a heading per thread, the anchored text quoted, each comment a list item),
which is how a Markdown review is kept without touching the note itself.

_As built (2026-10-17):_ rackmac/annotations.rkt holds the model, the providers
(`make-annotation-provider` with `#:list #:add! #:update! #:editable #:reveal! #:accept! #:reject!`, registered per
Language and found through `mode-chain`) and the session store (`make-session-store`, `session-store-set!`), which
carries offset-range anchors on `'text-edited`. rackmac/annotation-panel.rkt is the Comments panel, View > Show
Comments, Edit > New Comment… and Save Review as Note (`<title> — Review.md` beside the file, never over an
earlier one; an untitled document's review opens as a new note). After Tracks 1 and 2 reviewed the interface:
two optional fields beyond the foundations' model, `detail` (a formatting change's "Bold, Heading 2") and `outcome`
(`'accepted`, `'rejected` or `#f`, so a review says which); `time` may be `#f`; replies carry an optional `id`;
build both with `make-annotation` and `make-reply`. Providers add `#:capabilities` (what the format can store: a
Docling comment has no replies, resolved state or suggestions) and `#:ids-at-selection` (a model-owned view knows
its own selection). The panel filters All, Comments, or Suggestions and changes; a `list-box%` holds 10,000 rows in
about 1 ms (measured, hidden window), so hundreds of tracked changes need no lazy list. `session-store-set!`
replaces a document's annotations outright, which is what a Docling re-render needs.

**Phasing.** The model, the panel and read-only display go ahead. Anything that writes a comment or suggestion into
a file waits on the owner's decision on foundations item 8 (`rd-comments-edit`, `dl-comments-edit`).

## 8. Headings as a Language capability

Today the Outline works only for Markdown (§0): rackmac/library/outline.rkt gets a parse from
`markdown-parser-document` (:20–23), rackmac/headings.rkt walks its heading blocks (:20–31), and the Outline rebuilds
on `document-restyled`, a hook md-style.rkt runs (library/outline.rkt:10–12). Docling needs its own (`title` and
`section_header` items, `dl-outline-source`), and Scribble could have one.

**A provider registry in headings.rkt**, keyed by mode name:

```racket
(register-headings-provider! 'markdown-mode markdown-buffer-headings #:refresh-on 'document-restyled)
(buffer-headings b)   ; -> (listof doc-heading): the provider of b's mode, found through mode-chain
```

`buffer-headings` resolves the buffer's mode through `mode-chain`, which mode.rkt already exports (rackmac/mode.rkt:7),
so Track 0's file does not change and a child Language inherits its parent's provider. A provider is a function from
a buffer to `doc-heading`s; `#:refresh-on` names the hook after which the Outline asks again, as §6's panels do.
Markdown's provider is today's walk, unchanged (since S4, #561, Markdown registers none: a Language without a provider has its structure's outline, TEXT-ENGINE-DESIGN §4.5); Track 2 registers Docling's at `dl-outline-source`. Registrations go
through `register-undo!`, so an extension's provider unloads with it. A Language with no provider gets today's empty
Outline and its empty-state text.

`doc-heading` keeps its fields `(level start end text)`. Its offsets are foundations item 4's offset locator, valid
for every document the `text%` owns (Markdown, Docling, code); a document a model owns (`.docx`) would need a
`(block-id . offset)` locator, and `doc-heading` gains a locator field when Track 1 asks for headings, not before.
The structure commands (promote, demote, move a section; rackmac/outline-structure.rkt over rackmac/md-outline.rkt)
stay Markdown-only: the capability is listing and jumping.

## 9. One lens-law test helper

Three test suites state the same laws: the round trip of §2.2; Track 2's `dl-sync` ("random edits, save, reload
equals the editor's text and runs; undo restores the previous file"); and Track 1's `rd-ops` ("random operations,
then save and reload, equal the model; undoing each gives the previous model; untouched parts still round-trip").
They share one helper rather than three generators and three ways of reporting a seed.

```racket
(lens-law-failures
 #:seed 321 #:runs 10000
 #:source    (lambda (rng) …)        ; a random source: a settings text, a Docling file, a .docx model
 #:edit      (lambda (rng view) …)   ; a random edit of the view, or #f to end this sequence
 #:get       get                     ; source -> view
 #:put       put                     ; source edit -> source (for an editor: apply the edit, save)
 #:expect    expect                  ; view edit -> view: what the edit is meant to do
 #:view=?    equal?                  ; e.g. equal modulo positions
 #:undo      #f                      ; or: source edit -> source, which must give back the old source
 #:untouched #f)                     ; or: old-source new-source edit -> boolean (locality)
;; -> (listof failure): each (failure law seed step source edit); empty when every law holds
```

It checks **Determinism** (`get` twice gives `view=?` results), **GetPut** (an edit that changes nothing leaves the
source unchanged), **PutGet** (`get` after `put` is `expect`), **Undo** when given, and **Locality** when given. It
returns failures instead of raising, so it needs only `racket/base` and callers assert `(null? failures)` in their own
rackunit tests; each failure carries the seed and step, as incremental-test.rkt reports today.

**Where it lives** is the owner's call. Both sibling packages are `deps '("base")` (`rd-pkg`, `dl-pkg`), so the helper
cannot live in the app collection, which needs `gui-lib`. Proposed: `rackmac-markdown/lens-laws.rkt`, beside the
patch module (§2.4), which rackmac-docx and rackmac-docling list as a `build-deps` entry. The alternative is a small
sibling package of its own (`rackmac-testing`), at the cost of one more install in CI.

## 10. Who reads the text

Lawyers use the dialogs, the sidebar, the annotation panel and their notes, and never need to open a `#lang` file;
the dialog is the complete interface to every setting. The text forms serve:

- **Power users**: Edit as Code opens a short, commented file, not a generated dump.
- **Diffs and sync**: a one-setting change is a one-line diff, and a sync conflict in the config folder is
  readable.
- **Tests**: golden files and the lens-law properties (§2.2, §9) run on text, headless.
- **AI edits**: an assistant changes a setting by proposing a positional patch the person can review as a one-line
  diff, and the same grammar validates it before it is applied; its suggestions in documents are §7 annotations.

The grammars a lawyer does see (templates, saved searches, the Activity log, Save Review as Note) are Markdown,
which they already write.

## 11. Work items

_Status, 2026-10-17 (branch claude/frosty-haslett-f6d254), after the owner's go-ahead and file assignments:_

| Key | State |
|---|---|
| `tfs-patch` | built (bbdf036): rackmac/patch.rkt; rackmac-markdown only exports `normalize-edits` (the base-only split was outside "exports only", so patch.rkt still loads the inline parser) |
| `tfs-lens-laws` | built (30f0e95): the package `rackmac-lens` |
| `tfs-srcloc` | built (b67e2c8, a03dacc); still requests: `define-mode` (Track 0), the Go to Tab loop's `#:site` (Track 1) |
| `tfs-headings` | built (1b8f6bc) |
| `tfs-show-definition` | built (001ba0a); the Explain a Command and palette-footer lines are Track 1's (commands.rkt) |
| `tfs-projection` | built (3f216c0); the Copy, Select All, Find and Save dispatch is Track 1's, at `rd-surface` |
| `tfs-settings-lang` | built (5455b4f), recorded in REPLAN §6 as the owner's decision |
| `tfs-settings-provenance` | built (a7697c7) |
| `tfs-annotation-model`, `tfs-annotation-panel` | built (602a5f6, ad7a4c8, de853d1) |
| `tfs-panels` | partly (602a5f6, 5dea8e1): `'right` and `'dialog`, list, table, tree, form and document views; the `'sidebar` place and Recent, Folders and the Outline on the renderers wait on library/sidebar.rkt |

Sizes as in REPLAN and docs/MARKDOWN-DESIGN.md §6.3: `S` under half a day, `M` one to two days, `L` three to five.
Smallest first. `tfs-patch`, `tfs-lens-laws`, `tfs-srcloc` and `tfs-headings` depend on nothing and can start in
any order once the owner says go. **Files** marks Track 3's own files plainly, other tracks' files as requests, and
files no track has yet as _owner to assign_.

| Key | Title | Size | Acceptance | Depends | Files |
|---|---|---|---|---|---|
| `tfs-patch` | The one patch library (§2.4): `rackmac-markdown/patch.rkt` with `edit` moved from ast.rkt (re-exported there), `normalize-edits` exported, `apply-edits`, `map-position`; `rackmac/patch.rkt` re-exporting them with the buffer applier `apply-edits!`; `apply-md-edits!` an alias | S | rackmac-markdown's tests unchanged and green; `edit` from either module is the same struct; requiring `rackmac/patch.rkt` loads no other rackmac-markdown module (a test checks the module's imports) | — | `rackmac/patch.rkt` (new); rackmac-markdown's ast.rkt, edits.rkt, main.rkt and rackmac/md-doc.rkt: _owner to assign_ |
| `tfs-lens-laws` | The shared helper (§9) | S | a deliberately broken `put` that drops a comment fails GetPut and reports its seed; the settings, `dl-sync` and `rd-ops` suites can each be written with it | — | `rackmac-markdown/lens-laws.rkt` or its own package: _owner to decide_ |
| `tfs-srcloc` | rackmac/definition-site.rkt; `#:site` on the command, setting, toolbar, context and status registries; `define-setting` as `define-syntax`; the registry functions, `setting-set!` and `bind-key!` exported as macros with an identifier fallback (§5.1) | S | a test loads a temporary extension that defines a command, a setting and a toolbar item and reads back each site's file and line; unloading removes them; every `define-command` at startup has a site | — | command.rkt, settings.rkt; toolbar.rkt, context-menu.rkt, status.rkt, api.rkt: _owner to assign_; requests: `define-mode` to Track 0, the Go to Tab loop's `#:site` to Track 1 |
| `tfs-headings` | The headings provider registry (§8), Markdown's provider, the Outline reading through it | S | the Outline's existing tests green; a test registers a provider for a test Language, and the Outline shows its headings, refreshes on its hook, and empties when it unloads | — (Track 2 then implements Docling's) | headings.rkt, library/outline.rkt |
| `tfs-show-definition` | Show Definition on toolbar buttons, status segments and Settings rows; `site-label` and `show-definition!`; Rackmac's own source opens read-only with a reason; the built-in fallback (§5.2) | S | each entry point opens the right file at the right line, headless through tests/ui-harness.rkt; a site whose file is missing shows the fallback text and never raises | `tfs-srcloc` | ui/settings-dialog.rkt; ui/toolbar-panel.rkt, ui/status-bar.rkt: _owner to assign_; request: the Explain a Command and palette-footer lines to Track 1 |
| `tfs-projection` | `list-projection<%>` over Track 0's `text-projection<%>` (§4) and `focused-text-projection`; the picker, `bench-list%` and the outline list implement it; Open as Document | S/M | headless: each implementation's text, selected text and find match its rows; Open as Document's text equals `projection-text`; with Track 1's dispatch: ⌘C on the focused sidebar copies its rows and leaves the document's selection alone, ⌘F finds a row, Save is disabled with its reason, Copy verified in the modal picker on macOS | — ; the dispatch lands with Track 1's `rd-surface` | picker.rkt, ui/sidebar.rkt, ui/outline.rkt: _owner to assign_; request: the four commands' dispatch to Track 1 |
| `tfs-settings-lang` | `#lang rackmac/settings`: reader, pure grammar with the comment rule (§2.3), registry check, object edits as `edit` lists, dialog write-back, migration from settings.rktd (§3.1); the REPLAN §6 row replaced once the owner agrees | M | the five properties of §2.2 through `lens-law-failures` over 10,000 seeded files and edit sequences; no second edit struct, normalizer or applier; a hand-commented file survives every dialog action byte for byte outside the edited value; an unregistered name survives a load and save; migration runs once and keeps settings.rktd.migrated | `tfs-patch`, `tfs-lens-laws` | settings.rkt, store.rkt, ui/settings-dialog.rkt; `rackmac/settings/` (new) |
| `tfs-settings-provenance` | `setting-set!` from code is session-only and `setting-save!` patches the file; read-only rows with "Set by init.rkt, line N" (§3.2) | S | a value set in init.rkt shows read-only with the right line and cannot be changed in the dialog; no launch reverts a dialog change | `tfs-srcloc`, `tfs-settings-lang` | settings.rkt, ui/settings-dialog.rkt |
| `tfs-annotation-model` | The model, anchors re-made after each edit through `'text-edited` and `map-position`, the two outdated rules, the store functions and hook, Markdown's in-memory store (§7) | S/M | random edits around anchors keep each comment on the same words, with no annotation's anchor stale after any edit, and mark every touched suggestion outdated; a comment whose range is deleted is outdated; Markdown annotations never reach the file | `tfs-patch`; Track 0's `anchor` and `edit-version` (684262e) | `rackmac/annotations.rkt` (new) |
| `tfs-panels` | `define-panel` and the five views (§6), renderers generalized from `bench-list%`, the picker and the Settings dialog, a painted table for the sidebar; exported from `rackmac/api`. **Track 1's `rd-surface` waits on it** | M/L | an example extension in ext/ adds a Deadlines sidebar table and a form dialog without requiring `racket/gui`; unloading removes both; Copy, Find and Show Definition work on them with no extension code; Recent, Folders and the outline are drawn by the same renderers with their existing tests green | `tfs-projection`, `tfs-srcloc` | the panel API (new), ui/settings-dialog.rkt; ui/sidebar.rkt, ui/outline.rkt, picker.rkt, api.rkt: _owner to assign_ |
| `tfs-annotation-panel` | The right-hand panel (§7): threads as a `tree-view`, selection in sync both ways, Reply, Resolve, Reopen, Accept, Reject, Save Review as Note | M | selecting a thread selects its range and the reverse; Accept is one undo step and Undo restores the text; Save Review as Note gives a Markdown note with every thread; formats stay read-only until foundations item 8 is decided | `tfs-panels`, `tfs-annotation-model`; `document<%>` (Track 1) for documents a model owns | the annotation panel (new) |

**Later**, each one more grammar on the same loop: `tfs-keymap-lang` (`<config>/shortcuts.rkt` in `#lang
rackmac/keymap` and its read-only init.rkt rows, S/M), `tfs-toolbar-layout` (Add to Toolbar writes a text layout,
M), `tfs-saved-searches` (§3.3, with the query syntax, M), `tfs-activity-log` (§3.4, written by the receiver that
REPLAN's `loggers` adds, with a retention cap, M), `tfs-settings-scopes` (per-Language entries, if persisted Language
overrides are wanted, S).

## 12. Risks and open questions

1. **Two places can set a value.** The settings file and init.rkt (and, later, shortcuts.rkt and init.rkt).
   Mitigation: code wins, is labeled with its line, and no longer writes the file (§3.2), which removes today's
   silent revert rather than adding a new conflict.
2. **Source locations in the built app.** Settled by design rather than mitigated: a file on disk opens, anything
   else shows "Built into Rackmac" with module and line (§5.2). To check with the first packaged build that
   `quote-srcloc`'s recorded path never resolves by accident to a different file on the user's machine.
3. **Focus routing on macOS.** Whether the menu bar's Copy reaches a focused `canvas%` before the document, and
   whether it reaches a modal dialog at all, must be checked in the live app; the dispatch goes in the commands and
   the picker handles its own keys, so that either answer works.
4. **Comment attachment surprises.** Someone leaves a blank line between a comment and its setting and expects them
   to move together. The rule is deterministic and stated in the file's header comment, and only removals and moves
   apply it, which the dialog never does.
5. **Freezing the panel API.** Once in `rackmac/api` at version 1 it is a promise. Mitigation: five views, growth by
   keywords rather than new views. **Open:** ship it at API 1 or as experimental until a second extension uses it.
   Either way Track 1 waits on it.
6. **Open: who sees Show Definition.** It is a programmer's feature in an office app (docs/PRODUCT.md). Rackmac's
   own source opens read-only, and the item is out of the way on right-click and in Explain output; the owner may prefer it to appear only when a
   "Show developer items" setting is on.
7. **Open: literal values only.** The settings grammar refuses expressions so the file can never run code. A person
   who wants a computed value writes it in init.rkt and sees it read-only in the dialog. The owner may disagree.
8. **Open: the REPLAN reversal** (§3.1): accept the replacement row for REPLAN §6, or keep `put-preferences` and
   drop `tfs-settings-lang`, `tfs-settings-provenance` and the comment guarantee with them.
9. **Open: unassigned files.** The design touches files the Shared foundations ownership table gives to no track:
   toolbar.rkt, context-menu.rkt, status.rkt, picker.rkt, api.rkt, md-doc.rkt, ui/sidebar.rkt, ui/outline.rkt,
   ui/toolbar-panel.rkt, ui/status-bar.rkt, and rackmac-markdown's ast.rkt, edits.rkt and main.rkt. Track 3 is the
   natural owner of the registries and the list renderers; the owner decides.
10. **For the owner: two DESIGN.md passages now contradict the new §1 line** ("Only documents are buffers"). This
    document does not edit DESIGN.md.
    - §14.3's Sidebar row (DESIGN.md:953) says the panels are "built on the
      same buffer/panel machinery". Proposed: built on the panel descriptions of this document's §6.
    - §14.1's vocabulary row maps a buffer to Document, with "`*Messages*` becomes **Activity**", which makes
      Activity a buffer. REPLAN §6 already removes it "as a pseudo-document" (docs/REPLAN.md:221); once Activity is
      the logger sink's file and a panel (§3.4), that row can drop Activity.
11. **Not measured:** parse cost. Settings files have tens of entries (20 settings today), so the grammar's cost is
    expected to be negligible; `tfs-settings-lang` records the number for a 500-entry generated file.

**Why this rather than the alternatives.** *Make every surface a `text%` buffer*, the Emacs answer (Dired, Help,
Customize buffers): Copy, Find and Save become uniform at once, but a lawyer would see text where they expect
controls, against the product's office-app look. *Keep objects as the truth and write them out whole*, as today:
simplest, but measured to drop comments, a whole-file rewrite for every change, and no positions for errors or
Show Definition. *Export `rackmac/ui/*`*: the fastest path to new UI, but it freezes 2,172 lines of widget code as
API, and every extension would re-implement focus, Copy and Find, which is weakness 4 multiplied by the number of
extensions. The proposal keeps native controls everywhere a person looks, and gets the buffer's powers from text:
the file underneath a durable surface, or the projection of an ephemeral one.

## 13. Status and next steps (2026-10-17)

_The brief for the session that continues Track 3. Rewritten 2026-10-17 on branch `claude/nostalgic-mclaren-929b7a`
(cut from main at 3b80380; not pushed, not merged). Full suite after the compile line under Gotchas: 1,245 app tests,
rackmac-markdown 158, rackmac-lens 5, rackmac-docx 103, no failures. This checkout's baseline on main was 1,203 app
tests (the 1,206 quoted elsewhere was counted in a checkout with three more test files)._

### 13.1 Built

| Area | Commits | What |
|---|---|---|
| Panel API and the right-hand slot | 602a5f6, 5dea8e1 | `define-panel` and the views (list, table, tree, form, document); `'right` and `'dialog` places; the native renderer; rackmac/text-first.rkt (read and patch a file, its open tab first) |
| Annotations and the Comments panel | ad7a4c8, de853d1 | the model on Track 0's anchor and `author-name`; providers per Language (`#:capabilities`, `#:ids-at-selection` and the rest); the session store; `detail`, `outcome`, `time` may be `#f`, reply ids; the kind filter; Save Review as Note |
| Headings as a Language capability | 1b8f6bc | `register-headings-provider!` through `mode-chain`; Markdown's provider; `'headings-changed` |
| Sites (srcloc) | b67e2c8, a03dacc | `define-command`, `define-setting`, `define-panel`; the toolbar, context and status registries; `setting-set!` and `bind-key!` in `rackmac/api` as macros that still work as plain functions |
| Show Definition | 001ba0a | right-click on toolbar buttons, status segments, Settings rows; the built-in fallback |
| Text projections | 3f216c0 | Library lists, Outline, picker, panels; the picker's own ⌘C and ⌘A; Open as Document |
| The patch library | bbdf036 | rackmac/patch.rkt; rackmac-markdown exports `normalize-edits` |
| The lens-law helper | 30f0e95 | the package `rackmac-lens` |
| The settings language | 5455b4f, a7697c7 | `#lang rackmac/settings`, migration, patching an open tab; values code sets are session-only and read-only in the dialog; `setting-save!` |
| Merges | 601968c, 5c92e48, 71d4501, 55234b3 | Track 0 at 684262e and 900c303; main at cf07c97 and de558ad |
| `tfs-panels` (the parts outside library/sidebar.rkt) | d5e6d79 | the `'sidebar` place (registers and lists; drawn once the sidebar hosts it, through `make-sidebar-panel-view` in rackmac/panels.rkt); rackmac/ui/bench-table.rkt, the bench's painted table (below); `panel-view%` `#:surface 'bench`; `panel-list%`'s rows in a vector; library/outline.rkt's `outline-panel-rows` and `outline-panel-view`, the Outline as a `tree-view`, exported and **not registered** (it would show twice) |
| Track 1's panel needs (track-1-panel-needs.md) | d5e6d79 | checked: the kind filter was built; 500+ items need no native row each (macOS `list-box%` is a cell-based NSTableView fed by a data source; bench-table% paints only visible rows), tested with 700 annotations; Accept and Reject stay shown, disabled, the read-only reason in the note line |
| `tfs-capabilities-hide` | d5e6d79 | `panel-action #:shown?` (a thunk): what a format can never store is hidden; what a document cannot do now is disabled (`#:when`) with the reason in `#:note`. Reply, Resolve and Reopen use it |
| `tfs-read-only-note` | a18515e | rackmac/read-only-status.rkt: a "Read-only" status segment, its hint the reason (`#:hint` may now be a thunk), a click runs Why Is This Read-Only?; open-file! no longer says a read-only file's note (other notes still said) |
| `tfs-startup-crash` | — (notes only) | CI's runner never hit it: 0 crash lines in all 60 runs on record (2026-09-26 to 09-28, the last push); the 9 failures were ordinary. So no CI change proposed and no upstream report; side-session note track-3-startup-crash-ci.md says how to recheck |
| `tfs-keymap-lang` (the language half) | 49bc068 | `#lang rackmac/keymap` (rackmac/keymap/: shape, module language, reader); the settings grammar reads it (`parse-settings #:lang-line #:shape`, names compared with `equal?`, patches take `#:header #:entry-line`); rackmac/shortcuts-file.rkt loads `<config>/shortcuts.rkt` before init.rkt (app.rkt), reloads on saving its tab, `save-shortcut!` and `remove-shortcut!` patch one entry, and `shortcut-locked-reason` gives "Set by init.rkt, line N" for a shortcut `bind-key!` set (api.rkt records a canonical `'shortcut` site beside the old `'binding` one) |

| Track 1's quote request | a6cf36f | `make-annotation-provider #:quote` (doc annotation → text or #f): `annotation-quote` asks it first, so a .docx suggestion reads "Replace “X” with “Y”"; optional |
| Two gaps | c0afe3b | a `'sidebar` panel is `panel-shown?` only while a view from `make-sidebar-panel-view` draws it (`is-disposed?` on panel-view%); `unbind-key!` clears the `'binding` and `'shortcut` sites, restored when its extension unloads |
| `tfs-toolbar-layout` | f9548e4 | `<config>/toolbar.rkt` in `#lang rackmac/toolbar` (rackmac/toolbar/): `(command add)`, `(command hide)`, a Language after either; an **overlay** in `toolbar-items-for` (`set-toolbar-layout!`), never a change to the registry, whose snapshot undo would otherwise drop init.rkt's items on a reload; Add to Toolbar… (palette) and Remove from Toolbar (a button's right-click, through `toolbar-remove-handler`) |
| `tfs-saved-searches` | 2948f53 | rackmac/saved-searches.rkt: "Saved searches.md" in the first Library folder; `- **Name**: \`query\`` lines are searches, the rest prose; the query syntax (`#tag`, `TODO`/`is:open`, `DONE`/`is:done`, `due:today|tomorrow|week|month|overdue|DATE|DATE..DATE`, words and "phrases"), every term at once, run on the Library index; Saved Searches…, Save Search…, Edit Saved Searches (palette) |
| `tfs-settings-scopes` | cd6e64e | `(name value language)` in settings.rkt: a document-scope setting's value for one Language, seeded when it registers, written by `setting-set! #:language` with `#:save?` (session-only from code); refused, with its line, for a global setting |

**The painted table, for Track 4.** rackmac/ui/bench-table.rkt has the same split as the sidebar's lists. The pure
parts: `fit-column-widths` (natural widths → widths summing to the table's), `table-row-at`, and the cell painter
`(draw-table-cell dc s x y w h #:font #:ink #:align #:pad #:indent)`, which draws one line truncated with "…" inside
its box and sets only the dc's font and text color. `draw-bench-table` paints the header and the visible rows.
`bench-table%` is the thin canvas, with `panel-list%`'s methods. Track 4's ui/grid.rkt may call the cell painter;
neither track waits on the other.

### 13.2 Owner decisions applied

- **Files (all four groups).** Registries and Show Definition: toolbar.rkt, context-menu.rkt, status.rkt,
  ui/toolbar-panel.rkt, ui/status-bar.rkt. Picker, sidebar, outline: picker.rkt, ui/sidebar.rkt, ui/outline.rkt, with
  the painting kept reusable for Track 4's grid. api.rkt, compatibly: new names carry a `panel-` prefix, and a test
  checks that an extension defining `row` still compiles. Markdown patch files, exports only: main.rkt's contracts and
  one name on edits.rkt's provide line; md-doc.rkt unchanged.
- **The settings reversal, with safeguards.** Built and recorded in REPLAN §6 as the owner's decision of 2026-10-17.
- **The lens-law helper as its own package.** `rackmac-lens`, `racket/base` only; CI runs its tests.

### 13.3 Next work items, in order

| Key | Size | What | Blocked on |
|---|---|---|---|
| `tfs-panels` (rest) | M | the sidebar's host: in library/sidebar.rkt, one call per `'sidebar` panel to `make-sidebar-panel-view`; Recent, Folders and the Outline onto the renderers (the Outline's description is ready: `outline-panel-view`); the panel chrome (title, buttons) painted on the bench too, since `panel-view%`'s title and buttons are native | the owner assigning library/sidebar.rkt |
| `tfs-keymap-lang` (the pane half) | S/M | rows in Help > Keyboard Shortcuts for the person's shortcuts, read-only with `shortcut-locked-reason` where init.rkt set them, and a way to set one that calls `save-shortcut!`. Today's list (ui/palette.rkt's `cheat-sheet-items`, from cheatsheet.rkt) shows only built-in keys, so there are no `bind-key!` rows to mark yet | ui/palette.rkt and cheatsheet.rkt are no track's files: the owner or the lead to assign |
| `tfs-activity-log` | M | the Activity log as the sink of REPLAN's logger receiver (§3.4), persisted, with a retention cap | REPLAN's `loggers` |
| Menus for the new commands | S | Add to Toolbar…, Saved Searches…, Save Search…, Edit Saved Searches are palette-only (`#:menu #f`): the menu bar is a golden snapshot (tests/menu-snapshot-test.rkt), every menu command needs an `#:icon` (tests/icons-test.rkt), and where they go is the owner's call | the owner |
| Settings dialog per Language | S | the dialog shows and changes only the everywhere value; a Language column or a "For this Language" choice would call `setting-set! #:language` | the owner (UI) |

Requests that belong to other tracks: a site for `define-mode` (mode.rkt:49 is still a `define-syntax-rule`;
mode.rkt is Track 2's file, so the request is Track 2's now, not Track 0's). Track 1, three things in commands.rkt: the Go to Tab loop's `#:site`; the "Defined in … line N"
line in Explain a Command and the palette's footer, using `site-label` and `show-definition!`; and, at `rd-surface`,
sending Copy, Select All, Find and Save to `focused-text-projection` (rackmac/projection-commands.rkt) before the
current document.

### 13.4 Waiting on the owner

**Answered by the owner on 2026-10-21:**
- **library/sidebar.rkt belongs to Track 3** (#460). The rest of `tfs-panels` can proceed. Its Outline refresh line was
  already changed once, for `'headings-changed`.
- **Show Definition goes behind a "Show developer items" setting**, off by default (§12 item 6): lawyers and other
  professionals don't see code in their menus; people who write extensions turn it on.
- **The panel API ships marked experimental**, not at API version 1, until a second extension uses it (§12 item 5).

Still open: who owns ui/palette.rkt and cheatsheet.rkt (#461); where the new commands go in the menus (#463); the
Settings dialog's per-Language UI (#464). Shared foundations item 8 was approved on 2026-10-18; the Comments panel
already handles it: a provider's `#:editable` reason turns the changing actions off.

### 13.5 Gotchas for a fresh session

- **Compile before testing, with CI's line plus the settings and keymap folders:** `raco make -v rackmac/*.rkt
  rackmac/ui/*.rkt rackmac/lang/*.rkt rackmac/library/*.rkt rackmac/docling/*.rkt rackmac/settings/*.rkt
  rackmac/settings/lang/*.rkt rackmac/keymap/*.rkt rackmac/keymap/lang/*.rkt rackmac/toolbar/*.rkt
  rackmac/toolbar/lang/*.rkt tests/*.rkt main.rkt tools/*.rkt`, then
  the libraries (`raco make rackmac-markdown/*.rkt rackmac-markdown/tests/*.rkt rackmac-lens/*.rkt
  rackmac-lens/tests/*.rkt rackmac-docx/*.rkt rackmac-docx/tests/*.rkt`). CI's line lacks the settings, keymap and
  toolbar folders (a CI follow-up for the lead). api.rkt and rackmac/lang/rackmac.rkt are reached only through eval.rkt's runtime path, so compiling a
  test does not recompile them. A stale lang/rackmac.zo makes init.rkt fail with an "unbound identifier" or a
  linklet mismatch, reported only in the Activity log. Stale .zo files also give struct:mode mismatches. Never
  recompile while a suite runs: the running tests load the half-built tree.
- **Read-only state.** `read-only-reason` on buffer% (Track 0) is the one read-only state; the status bar's
  indicator shows it. `file-note` is also set for notes that are not read-only (mixed line endings, a fallback
  encoding), which open-file! still says.
- **Hidden vs disabled.** `panel-action #:shown?` is for what a format can never store; `#:when` for what a
  document cannot do now. A test reads `action-shown?`, which is the button's own shown state.
- **The shortcuts file.** Its bindings are made under a private extension (`make-extension`, not eval.rkt's list),
  so `load-init!`'s `unload-all-extensions!` leaves them; reloading the file undoes exactly them. A comment directly
  above an entry belongs to it (the settings rule), so removing the entry removes the comment.
- **Built-in command names are pinned** (tests/vocab-test.rkt's golden list, from the modules the window loads
  statically). A module that defines commands and is required by ui/* or frame.rkt joins that list; load feature
  commands from app.rkt only (as toolbar-file.rkt and saved-searches.rkt are), and reach them from the UI through a
  parameter (`toolbar-remove-handler`).
- **scribble-build-test.rkt:265 can fail for an outside reason:** it greps the process list for "sleep 4242.420",
  and another session's shell whose command line contains that text matches (2026-10-17). Check `pgrep -fl`.
- **app.rkt's `main`** now calls `load-shortcuts-file!` and `load-toolbar-layout!` before `load-init!`.
- **The right-hand slot in frame.rkt**, which Track 1 builds on at `rd-surface`: `register-right-slot!` (a builder,
  parent → (values panel shown?)), `main-right-slot`, `right-slot-shown?`, `set-right-slot-shown!`. `layout-rows!`
  puts it after the document area; rackmac/panels.rkt fills it.
- **Settings.**
  - `<config>/settings.rkt` is parsed, never evaluated. settings.rktd is read once, to migrate, and kept with a
    `.backup` copy.
  - settings.rkt's own `setting-set!` writes the file; `rackmac/api`'s is session-only, and `setting-save!` writes.
  - Tests read stored values with `stored-setting-value`. Migration runs once per config folder per process, so a
    migration test needs a fresh `RACKMAC_HOME`.
- **Constructors.** Build annotations with `make-annotation` and `make-reply`, keywords only: the positional
  constructors grow when a field is added.
- **Sites.** `quote-srcloc` records the source as a string, not a path.
- **Hidden frames.** A painted list in a hidden frame needs `reflow-container` before hit-testing (the status
  bar's).
- **Parameters for tests.** Dialogs and side effects that tests must answer are parameters: `ask-comment-text`,
  `ask-reply-text`, `definition-popup-shower`, `projection-clipboard-writer`, `settings-text-reader`,
  `settings-file-writer`.
- **Known flake: racket/gui crashes during startup in multi-file `raco test` runs.** On this Mac (macOS 27.0.1,
  Racket 9.3 CS) a test process sometimes dies with "invalid memory reference" inside
  gui-lib/mred/private/wx/cocoa/menu-bar.rkt's module body, racket/gui's own Cocoa setup. What was measured
  (investigated 2026-10-17):
  - **No Rackmac or test code has run.** A marker printed to stderr (unbuffered, even on a pipe) after the file's
    requires never appeared in a crashing run.
  - **Only in multi-file runs.** It happens only when `raco test` is given more than one file and so starts a
    subprocess per file. During the stretch when it crashed most, 27 of 32 such runs crashed, while every
    single-file run of the same file stayed clean (0 of 26: plain `racket`, the compilation manager, `--direct`
    and `--process`).
  - **The partner file doesn't matter.** It crashed with a partner that never loads racket/gui (8 of 8), and in
    either order.
  - **The rate drifts over tens of minutes.** It went from 8 of 8 to 0 of 8 and stayed at 0 in every configuration,
    with nothing changed in between. The display stayed on throughout, and no other Racket GUI process ran at the
    times that differed.
  - **Not reproduced on its own.** Files that only load racket/gui (with and without no-front, with up to 256 MB
    allocated first) never crashed. The file that did crash is annotation-panel-test.rkt, which sorts first;
    copies of it under other names, or with markers added, crashed less often or not at all.
  - **Ruled out:** a stale .zo (raco make found it up to date), `print-as-expression` (the only thing
    racket/runtime-config sets), the compilation manager, and allocation pressure.

  It looks upstream (racket/gui on macOS 27), not Rackmac. If it gets in the way: run each test file in its own
  invocation (`for f in tests/*-test.rkt; do raco test "$f"; done`), which never crashed here; and watch whether
  CI's macOS runner ever hits it. An upstream report would carry the stack, the macOS and Racket versions and these
  rates.

_The pointer to this document from DESIGN.md §1's principle line will be added when this branch is merged, on top
of that line as db866ab rewrote it (the approved Shared foundations already name this document)._
