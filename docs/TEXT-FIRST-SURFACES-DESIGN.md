# Text-first surfaces: design

_Proposal for the owner and maintainer, 2026-10-17. It addresses the weaknesses of the approach recorded in
DESIGN.md §1 and docs/PRODUCT.md:96: only documents are buffers (`text%`), and every other surface is a registry
drawn by native controls. **Nothing here is decided and no code has changed.** The owner is asked to decide:
(1) whether durable configuration becomes text first, changed only by positional patches (§2); (2) whether settings
move from settings.rktd to a `#lang rackmac/settings` file, with values set by init.rkt shown read-only (§3);
(3) whether Show Definition is visible to everyone or only behind a setting (§5, §9); (4) whether the panel
description API (§6) joins `rackmac/api` at API version 1 or waits. The work items are in §8._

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
   promises `find-definition` reading "metadata straight from the registries" (DESIGN.md:318); that metadata is not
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
| How many registrations would carry a source location? | 149 `define-command` forms (one more is an example inside the init template string), 20 `define-setting`, 15 `add-toolbar-item!`, 6 `add-context-item!`, 7 `add-status-segment!`, 5 `define-mode`; and one direct `register-command!` loop that registers the nine Go to Tab commands (rackmac/commands.rkt:351). Counted by grep with the macros' and functions' own definitions excluded |
| What happens to a value set both by init.rkt and in the Settings dialog? | Read from the code, not run: a global `setting-set!` always writes settings.rktd (rackmac/settings.rkt:131–134), and init.rkt runs again at every launch and Reload Extensions (rackmac/eval.rkt:225), so **the dialog's change is silently reverted** the next time init.rkt runs |
| Is the Activity log stored? | **No.** It is a hidden document named "Activity" (rackmac/editor.rkt:134), appended to as plain lines and marked unmodified after each (:152); nothing writes it to disk |
| gui-easy | In the package catalog ("A declarative API on top of racket/gui"), not in the main distribution, not installed here |

## 1. Two kinds of surface

A surface is **durable** when what it shows is something a person expects to find again tomorrow, back up, sync,
diff or send to a colleague. It is **ephemeral** when it is computed from other state and thrown away. Durable
surfaces become **text first**: a file is the truth and the native controls are a view of it (§2). Ephemeral
surfaces stay **object first** and gain a text projection, so Copy, Find and Open as Document work on them (§4).
Machine-only state (recents.rktd, recovery snapshots, the Library index) is neither: nobody writes comments in it,
so writing it whole loses nothing, and it stays as it is.

| Surface | Kind | Today | Becomes |
|---|---|---|---|
| Settings | durable | settings.rktd, rewritten whole by `put-preferences`; the dialog is generated from `define-setting` | a `#lang rackmac/settings` file parsed with positions; the dialog patches it (§3) |
| Shortcuts | durable | `bind-key!` calls in init.rkt (rackmac/api.rkt:32) | later: `#lang rackmac/keymap`, already named in DESIGN.md §2's "Domain languages" row |
| Toolbar layout | durable | not built: fixed registrations in rackmac/toolbar-defaults.rkt; "Add to Toolbar" is design (DESIGN.md §14.3) | designed text first from the start |
| Templates | durable | **already text**: .md files with four placeholders (rackmac/templates.rkt) | unchanged; they are the model the others follow |
| Saved searches | durable | not built | designed text first: a Markdown note whose list items are searches (§3.3) |
| Activity log | durable | an in-memory buffer of plain lines, lost on quit | a Markdown-shaped log file with a grammar, so an entry's severity, Details and "Disable this extension" are objects with positions (§3.3) |
| Palette and picker results | ephemeral | `list-box%` rows in a modal dialog (rackmac/picker.rkt) | `surface<%>` in picker.rkt (§4) |
| Library lists | ephemeral | painted `bench-list%` (rackmac/ui/sidebar.rkt) | `surface<%>` in `bench-list%` |
| Outline | ephemeral | painted list (rackmac/ui/outline.rkt) | `surface<%>`, sharing the bench-list code |
| Find results | ephemeral | highlights in the document (rackmac/find-highlight.rkt); the sidebar Find panel is design (DESIGN.md §14.3) | `surface<%>` when the panel is built (it is a §6 list view) |
| Describe and Explain output | ephemeral | **already a text buffer** (`show-text-buffer!`, rackmac/commands.rkt:1011) | unchanged, plus "Defined in … line N" (§5) |

So two durable surfaces become a grammar over something that already exists (settings, the Activity log), one
already is the model (templates), and three are designed text first before anyone builds them object first
(shortcuts, toolbar layout, saved searches).

## 2. The text-first loop

1. **The text is the truth.** A file in the config folder (settings, toolbar layout) or a note (saved searches).
2. **A pure grammar** turns the text into objects: `parse : string → (values objects problems)`. Every object
   carries the half-open range `[start, end)` of its whole entry and of each value inside it.
3. **Native controls draw the objects**: the Settings dialog's rows, the toolbar's buttons.
4. **A GUI action becomes a patch**: a list of rackmac-markdown's `edit` records (§2.4) that replace exactly the
   characters of one value, or insert one new entry at a position the grammar computes.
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
edited object and returns the patched text. Four properties, each a property test:

1. **Determinism.** `parse` is a pure function of the text: no registry, no clock, no file system. Equal text gives
   `equal?` objects. Checking against the registry (is this setting known, does its value satisfy the contract) is
   a separate pass, `check : objects registry → problems`, that never changes the objects.
2. **GetPut: the identity edit changes nothing.** `put(text, get(text)) = text`, character for character. Setting a
   value to the value it already has produces no patch. This is the law that guarantees comments survive.
3. **PutGet: a patch then a reparse is the intended edit.** For every object edit the grammar supports (set a
   value, add an entry, remove an entry, move an entry), `get(put(text, v′)) = v′` modulo positions.
4. **Locality.** A patch touches only characters inside the edited entry's span, plus its attached comments when
   the entry is removed or moved (§2.3). A sync client or git shows a one-line diff for a one-setting change.

The tests reuse the approach of rackmac-markdown/tests/incremental-test.rkt: a seeded generator (entries, comments
in every position, blank lines, `#;` datums, names that are not registered, values of every contract) and random
sequences of object edits, asserting all four properties after each step. No new dependency.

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

### 2.4 Patches: rackmac-markdown's edit layer, reused

The patch layer already exists, and this proposal builds on it rather than adding a second one. Nothing in it is
specific to Markdown:

| Piece | Where | What it does for text-first surfaces |
|---|---|---|
| `(struct edit (start end text))` | rackmac-markdown/ast.rkt:109 | the patch record: replace `[start, end)` of the old text by `text` |
| `normalize-edits` | rackmac-markdown/edits.rkt:34, **private today** | sorts by `(start, end)`, merges insertions at one point, raises on overlap, and **drops an edit whose text equals the characters it replaces**. That last rule is GetPut (§2.2) at the level of one edit: setting a value to the value already there yields no edit, so nothing is written |
| `apply-edits` | rackmac-markdown/edits.rkt:56, exported with a contract (main.rkt:38) | the new string, for a settings file that is not open: patch the text, then write it atomically |
| `map-position` | rackmac-markdown/edits.rkt:71, exported (main.rkt:39) | carries a position of the old text into the new one with a bias: the caret and selection of an open settings buffer across a dialog patch |
| `apply-md-edits!` | rackmac/md-doc.rkt:29 | applies the edits to a buffer last to first inside one edit sequence, as one undo step; its body uses nothing from Markdown |

So the new code is only the grammar-specific operations, the settings counterpart of `toggle-task-edits`: given
the parsed objects and an object edit, return `edit`s (`set-value-edits`, `add-entry-edits`, `remove-entry-edits`,
`move-entry-edits`, the last two using the comment rule of §2.3). Two small changes come with them, both in
`tfs-settings-lang`: export `normalize-edits` from rackmac-markdown's main.rkt with the same contract style as
`apply-edits`, so every grammar's edits go through the one normalizer; and give `apply-md-edits!` a neutral name
(`apply-edits!`) in a module that does not require md-style.rkt, keeping the old name as an alias, so the settings
code does not load the Markdown renderer to apply a patch. Depending on rackmac-markdown costs nothing new: the app
already lists it in `deps` (rackmac/info.rkt:10), and the Markdown-shaped grammars of §3.3 need its parser anyway.

## 3. Small languages

Each language has three parts, following the existing three-line `rackmac/lang/reader.rkt`:

- `rackmac/<name>/lang/reader.rkt`: a `syntax/module-reader` naming the module language (measured in §0 to work
  next to a module of the same name).
- `rackmac/<name>/grammar.rkt`: pure. `syntax-parse` over the `read-syntax` result, comments merged in from the
  lexer by position, objects and problems out. No GUI, no registry.
- The module language, whose `#%module-begin` calls **the same grammar** at compile time and expands to a module
  providing the objects as data, so `raco make`, DrRacket and Rackmac's own Run report errors at the right place.

**The app never instantiates these files.** It reads the text and calls the grammar. A settings file therefore
cannot run code, and the parse that draws the dialog is the parse that computes its patches. The `#lang` line exists
so the file is a real module to Racket's tools, not so Rackmac can `dynamic-require` it.

Grammars a lawyer will see are **Markdown shaped** and are not `#lang`s: an ordinary .md file, parsed by
rackmac-markdown, with a small grammar over its tree (list items, bold names, code spans, front matter). Templates
already work this way. The `#lang`s are for files only power users open: settings, keymaps, toolbar layout.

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
- **Migration.** On the first launch with the new code, if settings.rktd exists and `<config>/settings.rkt` does not, the file
  is generated once, one entry per line in name order under a header comment, and settings.rktd is renamed to
  settings.rktd.migrated. This is the only time the file is written whole, and `put-preferences` had already
  dropped any comments there were.

### 3.2 Values that code sets

init.rkt stays code that people edit by hand. A value it sets is shown in the dialog **read-only**, with "Set by
init.rkt, line 12" and a link that opens init.rkt at that line. This needs two changes:

- `setting-set!` called from code is **session-only**: it no longer writes the settings file. init.rkt sets the
  value again at every launch anyway, and this ends the silent revert in §0. A script that really wants to change
  the file calls a new `setting-save!`, which goes through the grammar and patches like the dialog does.
- `setting-set!` records where it was called from. It is exported from `rackmac/api` as a macro with an identifier
  fallback (§5.1): a call `(setting-set! 'wrap-width 72)` records the use site's line; a bare reference such as
  `(apply setting-set! args)` gets the function, which records the loading file from `current-extension`
  (rackmac/owner.rkt:11) and shows "Set by init.rkt" without a line.

Precedence does not change: a value code sets wins over the file, as it does today because init.rkt runs after
settings load. What changes is that the dialog says so instead of appearing to accept a change it will lose.

### 3.3 Markdown-shaped grammars

Saved searches, as a note a lawyer can read, reorder and sync:

```markdown
# Saved searches

- **Smith matter, open tasks**: `#smith TODO`
- **Due this week**: `due:week`
```

Each list item whose first child is bold text followed by a code span is a search; any other content is prose and
is left alone. The Activity log, as a file under the config folder, one heading per day:

```markdown
## 2026-10-17

- 14:02 **Problem** in deadlines.rkt: deadlines-default-days must be a number; using 14.
  - Details: deadlines-default-days: "fourteen" does not satisfy its contract
- 14:05 Saved Smith memo.md
```

Each entry is a list item with a time, an optional bold severity, a message, and an optional nested Details item:
the Activity panel draws them natively, and "Disable this extension" is an action on an object whose position is
known. The query syntax and retention cap are left to those items (§8, later).

## 4. Ephemeral surfaces: `surface<%>`

```racket
(define surface<%>
  (interface ()
    surface-title          ; -> string: "Recent", "Outline"; the title Open as Document uses
    surface-text           ; -> string: every row, one line each, columns joined by a tab
    surface-selected-text  ; -> (or/c string #f): the selected rows, same format
    surface-select-all!    ; -> void
    surface-find!))        ; string (or/c 'forward 'backward) -> boolean: select the next matching row
```

A tab between columns means a paste into Word or Excel makes a table. The routing is in the commands, once:

- **Copy** and **Select All**: if the focused control implements `surface<%>`, act on it; otherwise act on the
  current document as today. `#:when` follows the same rule, so Copy is enabled by the list's selection, not the
  document's.
- **Find** (⌘F, ⌘G): the find bar searches the focused surface's rows instead of the document.
- **Save** on a surface: disabled, its help saying "A list is not a file. Use Open as Document to save a copy."
  Durable surfaces are files, so Save saves the backing file (§2).
- **Open as Document** (new, on the surfaces' right-click menu and in the palette): a new untitled document whose
  text is `surface-text`, which can then be saved, printed or exported like any note.

It is implemented in three places and nowhere else: the picker's list (rackmac/picker.rkt; the picker is a modal
dialog, so it handles ⌘C and ⌘A in its own `on-subwindow-char` at :80 rather than relying on the menu bar),
`bench-list%` (rackmac/ui/sidebar.rkt) and the outline list (rackmac/ui/outline.rkt). Every renderer in §6
inherits it.

## 5. Source locations and Show Definition

### 5.1 Recording the site

One pure module, `rackmac/definition-site.rkt`: `(record-site! kind name srcloc)` and `(definition-site kind
name)`, with `register-undo!` so unloading an extension removes its sites. Kinds: `command`, `setting`, `mode`,
`toolbar-item`, `context-item`, `status-segment`, `setting-value` (§3.2) and `panel` (§6).

- **`define-command`**: the template adds `#:site (quote-srcloc #,stx)`; `register-command!` takes `#:site` with
  default `#f`, so its one direct caller, the loop that registers Go to Tab 1–9 (rackmac/commands.rkt:351), keeps
  working and passes `#:site (quote-srcloc)` itself.
- **`define-setting`, `define-mode`**: from `define-syntax-rule` to `define-syntax` with the same pattern, so the
  use site is in hand, then `#:site` as above.
- **`add-toolbar-item!`, `add-context-item!`, `add-status-segment!`, `setting-set!`**: each registry gets the split
  the command registry already has, a macro people write and a function it calls. The exported name becomes a
  macro: an application expands to the function plus `#:site (quote-srcloc …)`; a bare identifier expands to the
  function itself, which records `current-extension`'s file only. The built-in defaults (rackmac/toolbar-defaults.rkt
  and friends) use the macro too, so built-ins have sites.

### 5.2 Showing it

- **Toolbar buttons and status-bar segments**: right-click → Show Definition.
- **Settings rows**: right-click → Show Definition (the `define-setting`), next to the "Set by init.rkt, line N"
  link of §3.2 (the value).
- **Menu items**: native macOS menu items cannot carry a context menu, so the path is Help > Explain a Command…,
  whose output (already a text buffer) gains "Defined in rackmac/commands.rkt, line 479" as a link. The palette's
  footer (`pick #:footer`) shows the same line for the highlighted command.
- Show Definition opens the source **locked**, the way a binary file already opens (rackmac/buffer.rkt:202), at the
  line, with the definition selected. A source that is not on disk shows "Built into Rackmac
  (rackmac/commands.rkt, line 479)" instead (§9).

## 6. Panel descriptions

Extensions describe a panel as data, and Rackmac draws it with a few generic renderers. `rackmac/ui/*` stays
private: the description is the API, not the widgets.

```racket
(define-panel deadlines
  #:title "Deadlines"
  #:place 'sidebar                                   ; 'sidebar or 'dialog
  #:view (table-view #:columns '("Due" "Matter" "Task")
                     #:rows (lambda () (deadline-rows))      ; -> (listof row)
                     #:refresh-on '(library-indexed))        ; hook names, rackmac/hook.rkt
  #:actions (list (panel-action "Open Note" open-row! #:default? #t)
                  (panel-action "Mark Done" mark-done! #:when row-open?)))
```

A `row` is `(row key cells data)`: a stable key (so the selection survives a refresh), the strings drawn, and the
value actions receive. The views:

| View | Drawn by | Notes |
|---|---|---|
| `list-view` | `bench-list%`, flat (`layout-bench-rows #:flat?`) | one column, optional icon |
| `tree-view` | `bench-list%`, folders | children made lazily, as `bench-row%` does on first open |
| `table-view` | in a dialog, the picker's `list-box%` with column headers; on the sidebar, a painted table | a native `list-box%` draws the OS's light table on the dark bench (rackmac/ui/sidebar.rkt:3–4), hence the painted variant |
| `form-view` | the Settings dialog's rows: `check-box%`, `choice%`, `text-field%` (rackmac/ui/settings-dialog.rkt:40–60) | `'dialog` only, for the same reason |
| `document-view` | a text file plus a grammar, shown through one of the views above | rows are objects with positions; an action returns object edits, which the framework turns into `edit` patches (§2, §2.4). This is the text-first loop offered to extensions |

What every panel gets without extension code: `surface<%>` (Copy, Select All, Find, Open as Document), Show
Definition (the `define-panel` site), keyboard and focus as the painted lists already handle them, light and dark
from rackmac/ui/tokens.rkt, and removal when its extension unloads. An extension never requires `racket/gui`.

The sidebar's Recent and Folders lists and the outline become the first three panels drawn this way, which is how
the renderers are proved and how weakness 4 shrinks: one list renderer instead of one per surface.

**Prior art: gui-easy** (in the catalog as "A declarative API on top of racket/gui"), where a view is a value and
state changes re-render it. It is not in the main distribution, so it is not a dependency. What is borrowed is the
idea that a view is data; refresh uses the hooks Rackmac already has instead of a new state mechanism.

## 7. Who reads the text

Lawyers use the dialogs, the sidebar and their notes, and never need to open a `#lang` file; the dialog is the
complete interface to every setting. The text forms serve:

- **Power users**: Edit as Code opens a short, commented file, not a generated dump.
- **Diffs and sync**: a one-setting change is a one-line diff, and a sync conflict in the config folder is
  readable.
- **Tests**: golden files and the property tests of §2.2 run on text, headless.
- **AI edits**: an assistant (docs/ASSISTANT-DESIGN.md) changes a setting by proposing a positional patch the
  person can review as a one-line diff, and the same grammar validates it before it is applied.

The grammars a lawyer does see (templates, saved searches, the Activity log) are Markdown, which they already write.

## 8. Work items

Sizes as in REPLAN and docs/MARKDOWN-DESIGN.md §6.3: `S` under half a day, `M` one to two days, `L` three to
five. Smallest first. `tfs-srcloc`, `tfs-surface` and `tfs-settings-lang` depend on nothing and can start in any order.

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `tfs-srcloc` | rackmac/definition-site.rkt; `#:site` on every registry; `define-setting` and `define-mode` as `define-syntax`; toolbar, context, status and `setting-set!` exported as macros with identifier fallback (§5.1) | S | a test loads a temporary extension that defines a command, a setting, a mode and a toolbar item and reads back each site's file and line; unloading removes them; every command registered at startup has a site, the nine Go to Tab commands included | — |
| `tfs-show-definition` | Show Definition on toolbar buttons, status segments and Settings rows; "Defined in … line N" in Explain a Command and the palette footer; opens locked; the "built into Rackmac" fallback (§5.2) | S | each entry point opens the right file at the right line, headless through tests/ui-harness.rkt; a site whose file is missing shows the fallback text and never raises | `tfs-srcloc` |
| `tfs-surface` | `surface<%>` (§4) in the picker, `bench-list%` and the outline list; Copy, Select All, Find and Save routing; Open as Document | S/M | with the sidebar focused, ⌘C puts the selected rows on the clipboard and leaves the document's selection alone; ⌘F finds a row; Save is disabled with its reason; Open as Document's text equals `surface-text`; on macOS, Copy verified in the modal picker | — |
| `tfs-settings-lang` | `#lang rackmac/settings`: reader, pure grammar with the comment rule (§2.3), registry check, object edits as rackmac-markdown `edit` lists with `normalize-edits` exported and `apply-md-edits!` given a neutral home (§2.4), dialog write-back, migration from settings.rktd (§3.1) | M | the four properties of §2.2 over 10,000 seeded files and edit sequences; no second edit struct, normalizer or applier; a hand-commented file survives every dialog action byte for byte outside the edited value; an unregistered name survives a load and save; migration runs once and keeps settings.rktd.migrated | — |
| `tfs-settings-provenance` | `setting-set!` from code is session-only, `setting-save!` patches the file; read-only rows with "Set by init.rkt, line N" (§3.2) | S | a value set in init.rkt shows read-only with the right line; changing it in the dialog is impossible, and no launch reverts a dialog change | `tfs-srcloc`, `tfs-settings-lang` |
| `tfs-panels` | `define-panel` and the five views (§6), renderers generalized from `bench-list%`, the picker and the Settings dialog, a painted table for the sidebar; exported from `rackmac/api` | M/L | an example extension in ext/ adds a Deadlines sidebar table and a form dialog without requiring `racket/gui`; unloading removes both; Copy, Find and Show Definition work on them with no extension code; Recent, Folders and the outline are drawn by the same renderers with their existing tests green | `tfs-surface`, `tfs-srcloc` |

**Later**, each one more grammar on the same loop: `tfs-keymap-lang` (`#lang rackmac/keymap` for the person's own
shortcuts, S/M), `tfs-toolbar-layout` (Add to Toolbar writes a text layout, M), `tfs-saved-searches` (§3.3, with
the query syntax, M), `tfs-activity-log` (§3.3, persisted with a retention cap, M), `tfs-settings-scopes`
(per-Language entries, if persisted Language overrides are wanted, S).

## 9. Risks and open questions

1. **Two places can set a value.** The settings file and init.rkt. Mitigation: code wins, is labeled with its line,
   and no longer writes the file (§3.2), which removes today's silent revert rather than adding a new conflict.
2. **Source locations in a distributed app.** `quote-srcloc` records the path at compile time, which in a built
   `.app` points at the build machine. Mitigation: at display time, open the path if it exists; else resolve the
   collection-relative part with `collection-file-path`; else show "Built into Rackmac" with the module and line.
   To verify with the first packaged build.
3. **Focus routing on macOS.** Whether the menu bar's Copy reaches a focused `canvas%` before the document, and
   whether it reaches a modal dialog at all, must be checked in the live app; `tfs-surface` routes from the
   commands and handles keys in the picker itself so that either answer works.
4. **Comment attachment surprises.** Someone leaves a blank line between a comment and its setting and expects them
   to move together. The rule is deterministic and stated in the file's header comment, and only removals and moves
   apply it, which the dialog never does.
5. **Freezing the panel API.** Once in `rackmac/api` at version 1 it is a promise. Mitigation: five views, growth by
   keywords rather than new views. **Open:** ship it at API 1 or mark it experimental until a second extension uses
   it.
6. **Open: who sees Show Definition.** It is a programmer's feature in an office app (docs/PRODUCT.md). It opens
   locked and is out of the way on right-click and in Explain output; the owner may prefer it to appear only when a
   "Show developer items" setting is on.
7. **Open: literal values only.** The settings grammar refuses expressions so the file can never run code. A person
   who wants a computed value writes it in init.rkt and sees it read-only in the dialog. The owner may disagree.
8. **Not measured:** parse cost. Settings files have tens of entries (20 settings today), so the grammar's cost is
   expected to be negligible; `tfs-settings-lang` records the number for a 500-entry generated file.

**Why this rather than the alternatives.** *Make every surface a `text%` buffer*, the Emacs answer (Dired, Help,
Customize buffers): Copy, Find and Save become uniform at once, but a lawyer would see text where they expect
controls, against the product's office-app look. *Keep objects as the truth and write them out whole*, as today:
simplest, but measured to drop comments, a whole-file rewrite for every change, and no positions for errors or
Show Definition. *Export `rackmac/ui/*`*: the fastest path to new UI, but it freezes 2,172 lines of widget code as
API, and every extension would re-implement focus, Copy and Find, which is weakness 4 multiplied by the number of
extensions. The proposal keeps native controls everywhere a person looks, and gets the buffer's powers from text:
the file underneath a durable surface, or the projection of an ephemeral one.

_The pointer to this document from DESIGN.md §1's principle line will be added when this branch is merged, on top
of the owner's pending rewrite of that line._
