# Rackmac's architecture

_The architecture as it is, in short. It was adopted on 2026-12-21 ([DECISIONS.md](DECISIONS.md), entry 1) and changed on 2026-12-24, when
[REDESIGN.md](REDESIGN.md) became Rackmac's design (entry 22). On 2026-12-26 the design was written again: the kernel holds documents, names, and Stop; a part’s code runs as that part, with the grants it was given; a part reads a document and draws its look through those grants; the shell is the window; a feature’s kind, look, and commands live in the part that owns them; a copy of the part carries that code. Where this page and REDESIGN.md differ from that, this page holds._

_The detail is in [KERNEL.md](KERNEL.md), [PRESENTATIONS.md](PRESENTATIONS.md), [TRUST.md](TRUST.md), [SERVICES.md](SERVICES.md) and [ELEMENTS.md](ELEMENTS.md).
To work on the code, begin with the guide, `docs/guide/rackmac.scrbl`._

## 1. The idea

Emacs has one universal thing, a mutable buffer of characters, and one mechanism, late-bound functions over global
state. Its strengths (every surface can be searched, copied, scripted and recorded; anything can be replaced while it
runs; everything explains itself) and its weaknesses (structure re-parsed from text by every package; global mutable
state; a blocking interface; packages with full authority; no types) both follow from those two choices.

Rackmac keeps the uniformity and the late binding and changes what they are made of:

> Everything is a typed immutable value that can always be presented as text, and a document changes only through one door.

## 2. The eight concepts

| # | Concept | What it is |
|---|---------|------------|
| 1 | Value | What Rackmac holds or shows: a note, a table, a setting, the window's arrangement. It never changes; there is a new one instead |
| 2 | Change | The only way a document becomes another: a described step. The kernel holds the documents. Undo is kept for the person |
| 3 | Name | Everything that can be replaced is an entry in one table, looked up when it is used, with an owner and a scope. This is the registry |
| 4 | Part | A unit of code: a manifest, modules, and a life that the kernel can end |
| 5 | Grant | One thing that a part may do, as a value it is handed. Without the value there is no access |
| 6 | Presentation | A value shown somewhere, with its text and the way back to the value |
| 7 | Command | A named function with typed arguments, declared once. Any value on screen of the right type is an argument |
| 8 | Time | Typing never waits, and Stop always works |

### 2.1 Value

A document is a value, and so is the workspace (open documents, panes, focus, messages), a settings set and a
picker's candidates. A document kind is an entry that says how to decode bytes into the value, encode
it back and check it; the value can present itself. Because values are immutable, a snapshot is free, a worker reads one without a lock, and two
versions can be compared in a test.

The app registers the kind text: the rope, changes, history, markers and decorations are the text package's.
Plain text, Markdown and code are that kind with a grammar. Tables, .docx documents and task lists are kinds of their
own, defined by parts.

### 2.2 Change

A commit says what changed, in which document, by whom, in which run and why (a label for Undo). Applying a change is
a pure function. The kernel holds the documents. Commits are made one at a time, and everything that needs to know of a change hears those:
undo and redo for every kind of document, Stop, autosave and recovery, listeners and filters. The kernel keeps the value while a part is replaced.

### 2.3 Presentation

A presentation is a view of a value plus the link back to it. Every value kind supplies `present-text`; one test
checks that over every registered kind. A kind may add `text->value`, which makes its text presentation editable.
Richer presentations (a grid, an outline, a form, a board) are added per kind.

Text everywhere is a condition of the microkernel: a part can be replaced only while Find, Copy and Select All still read the text of every surface.

Three things follow with no code per surface:

- Find, Copy and Select All work on every surface, through the text presentation. That includes the picker, Settings, the Parts window, and several chosen rows.
- Any visible value is a command argument: the commands declared for its type apply to it wherever it is shown.
- The accessibility tree, the test handle and a recording all name the same value.

### 2.4 Command

A command is declared once and appears in the menu, the picker, a key, a form, a recording and the scripting API.
Its arguments have presentation types, so the editor can ask for a missing one, offer what is on screen that fits,
and check a scripted call. A command receives its context as a value and changes documents through their service; it reads no global
"current document".

### 2.5 Registry and scope

Every extension point is a kind of registry entry, and kinds are entries too, so a program can define an
extension point without a change to the kernel. One function resolves an entry by scope: this document, this region,
this mode, this document kind, this folder, everywhere. That rule covers settings, key bindings, region behaviour
and command conditions. A mode is a named bundle of entries with a scope. When a part ends, its
entries go. A wrap of an entry is itself an entry, so it is always visible.

### 2.6 Parts and grants

The kernel holds documents, names, and Stop. The shell is the window.

Everything but the kernel, the elements and the window is a part, whether Rackmac brings it or a person writes it. A part’s code runs as that part, with the grants it was given. A part runs in a compartment of its own, with a limit on memory
and on time. It reaches a file, the network, another program, the documents or the window through a grant that it asked for in its manifest and that the person allowed.
A part reads a document and draws its look through those grants.
A service, such as the picker, is a name with a contract that a part can take over.
A feature’s kind, look, and commands live in the part that owns them. A copy of the part carries that code. So does what the window says of its documents, in the status line, in Settings
and under New in the File menu (`kind-words`). A library that a format part requires may read bytes, draw and work things out, and registers nothing.

A compartment inside the process protects against mistakes and not against a program that means harm, and is described that way. For that, a process of its own in the
system's sandbox comes later (DECISIONS.md, entry 21). The kernel's side is [KERNEL.md](KERNEL.md) §9 and the threats are in [TRUST.md](TRUST.md).

### 2.7 Time

The kernel owns the command loop, Stop and the scheduler. The part that owns a feature computes its look, from a snapshot, off the typing path, and the look is shown if it still
fits; it is no part of the document. How long a keystroke takes is compared with the results before (REDESIGN.md §3.6).

## 3. Data structures

| Need | Structure |
|------|-----------|
| A record with named fields | an immutable `struct` with a contract; `#:prefab` only for messages between places, never on disk |
| An open map (registry, settings, attributes) | an immutable `hash` or `hasheq` |
| A sequence used whole | a list, with `for` and `match` |
| An indexed, growing sequence (rows, tabs, lines) | `racket/treelist` |
| Text | the rope, with range sets for decorations and markers |
| Membership | `racket/set` |
| A protocol over several structs | `racket/generic` |
| Dynamic context | parameters, never a module-level `set!` |
| Data files and manifests | plain, versioned S-expressions read with a locked-down `read`, never evaluated, decoded into structs by a contract |

`racket/class` is used only where a host API requires it, which today means inside Rally's host code.

The rules, examples and checks for each row are in [DATA-IDIOMS.md](DATA-IDIOMS.md).

## 4. Packages

| Package | Contents | May require |
|---------|----------|-------------|
| `rally/rally-text` (in Rally's repository) | text, changes, history, markers, decorations | `racket/base` libraries only |
| `rackmac-kernel` | documents, names, commands, grants, parts, Stop | the text package, as the tree is built. No window |
| `rackmac-elements` | what a part may draw with | the kernel, Rally |
| `rackmac-parts` | the parts that come with Rackmac, in `#lang rackmac/part` | only what any part may |
| `rackmac-shell` | the window, and everything in it that is not a part yet | all of the above |
| `rackmac-markdown`, `rackmac-notes`, `rackmac-docx`, `rackmac-sheets`, `rackmac-pptx`, `rackmac-odf`, `rackmac-rtf`, `rackmac-compound`, `rackmac-old-office`, `rackmac-iwork`, `rackmac-docling`, `rackmac-mail`, `rackmac-pdf`, `rackmac-svg`, `rackmac-flow`, `rackmac-slides`, `rackmac-mdslides`, `rackmac-lens`, `rackmac-code` | file formats and their models | no part of the editor |
| `rackmac-llm` | asks a language model over HTTP, or through Claude Code ([ASSISTANT.md](ASSISTANT.md)) | no part of the editor |

A feature's kind, look and commands are modules of its part. A copy of the part carries them. A library that a part requires may read, change and write bytes, and does not run the window as the kernel.
Sheets are so: `rackmac-parts/sheets` has all that shows and `rackmac/sheets` is data only. What is chosen in a part's view goes to its commands as a `chosen-value` (`rackmac-shell/chosen.rkt`),
and only the part that made it can open it. `rackmac/drawings` draws charts and pictures for any part with `(view elements)`.

The old core is gone from this branch ([DEVELOPMENT.md](DEVELOPMENT.md)).

## 5. Rally

Rally stays an independent toolkit that knows nothing of Rackmac. It supplies:

- one semantic declaration per element: a hook in the element type, `#:semantics`, returns an immutable
  `semantics` struct (role, name, value, states, actions, the value it presents, its text), read by accessibility,
  text projection, Find, test handles and command arguments. The presented value is opaque to Rally, which never
  requires the kernel; Rackmac fills it from `gen:presentable`;
- an `action` value, also callable as a procedure, that menus, toolbars, context menus, buttons and key maps all
  take;
- one guarded invoker for every callback from every host, the only caller of an action;
- views as data, beside views as procedures, for confined code, panels and forms: a closed vocabulary (row, column,
  text, button, field, list, table, form) generated from the element definitions, naming actions by id;
- a general multi-line text view, rebuilt in Rally over an immutable state struct changed by pure functions (only
  the pure layout module moves as it is);
- a dock element that takes a layout value and reports each change as a `dock-edit`; `dock-apply` is a pure
  function from layout and edit to layout. Rally stores no layout and knows nothing of documents; Rackmac wraps
  each edit in one;
- native hosts for macOS, GTK 4 and Windows, and a headless host for tests.

Rally keeps one process and one interface thread.

## 6. A part

A folder with `part.rktd`, which is data and says what the part is and asks for, and modules in `#lang rackmac/part`. Its main module provides `start`, which is handed the grants and registers
what the part offers: commands, keys, settings, kinds of text, or a service. The part’s kind, look, and commands are modules of that part, and a copy carries them. The part reads a document and draws its look through the grants it was given. Its code runs as that part. The guide to making one is `docs/guide/parts.scrbl`.

## 7. Rules

| Rule | Held by |
|------|---------|
| The kernel holds documents, names, and Stop, and has no window | `rackmac-kernel/tests/layering-test.rkt` |
| A part’s code runs as that part. A feature’s kind, look, and commands live in the part that owns them | the part that owns the feature |
| State is in few places | the same test, over the boxes that KERNEL.md §2 names |
| Every public name of the kernel has a contract and an entry in its manual | `rackmac-kernel/tests/interface-test.rkt` |
| Everything that can be replaced is an entry with an owner, and goes with its owner | the kernel's registry |
| A part has only what it was handed | the kernel's compartments and grants |
| Typing never waits | the time of a key, compared with the results before (REDESIGN.md §3.6) |

## 8. Where it stands

The state of the work is the GitHub milestones, one for each step of REDESIGN.md §11. The design is: the kernel holds documents, names, and Stop; a part’s code runs as that part, with the grants it was given; a part reads a document and draws its look through those grants; the shell is the window; a feature’s kind, look, and commands live in the part that owns them; a copy of the part carries that code. The shell as it is now, file by file:

| Module of `rackmac-shell` | What it does |
|---|---|
| `workspace.rkt` | What is open, as one value in a signal from which everything on screen is computed |
| `window.rkt`, `main.rkt`, `launch.rkt`, `start.rkt` | The window, starting the kernel and the parts, safe mode |
| `version-store.rkt`, `versions.rkt`, `version-commands.rkt` | Earlier versions of documents: the files they are in; when Save keeps one; the service `versions`, by which the part of that name shows them, and clearing |
| `files.rkt`, `session.rkt`, `recovery.rkt`, `part-off.rkt`, `folders.rkt` | Open documents and saving, over Rally's document set; what was open last time; copies of unsaved work; what cannot be saved while its part is off; folders with notes |
| `menus.rkt`, `keys.rkt`, `key-hints.rkt`, `status.rkt`, `picker.rkt`, `asker.rkt`, `panels.rkt`, `outline.rkt` | The services for what is round the text. The parts give most of them |
| `text-pane.rkt`, `look.rkt`, `decorations.rkt`, `derived.rkt`, `folding.rkt`, `fold-mark.rkt` | A text on screen: its pane, the sections that a view shows only the headings of, and where a part’s look and what it worked out are shown. The part that owns the feature computes that look |
| `note-links.rkt`, `note-texts.rkt`, `note-search.rkt`, `note-changes.rkt`, `note-rename.rkt`, `note-tasks.rkt`, `text-tasks.rkt`, `section-moves.rkt`, `note-sections.rkt`, `note-timing.rkt`, `section-archive.rkt`, `date-words.rkt`, `days.rkt`, `day-picker.rkt`, `count-days.rkt`, `day-note.rkt`, `note-types.rkt`, `passages.rkt`, `blank-form.rkt`, `month-panel.rkt`, `view-asking.rkt`, `folder-texts.rkt` | What concerns all notes at once: their links and texts, Search and Replace, also in the open tabs and in any folder, changes to several notes and taking them back, Rename and Move; Today, whose rows the part of that name arranges, Capture and the log of tasks; moving a heading between files of a part's kind, and to an archive; days in words, and the calendar to pick one; texts that are used again, and asking for the blanks in them; types of note with their forms; time spent, and its log |
| `kinds/` | The kind of document the shell still registers: text. Code left the shell on 2026-12-26 (#1056): `rackmac-parts/code` registers it, and a copy of that part carries it. Markdown’s kind and look left on 2026-12-28 (#1036, #1045): `rackmac-parts/markdown` has them, with the tables, views, charts and diagrams in a note, and a copy of that part carries them. Its commands follow |
| `markdown.rkt`, `markdown-parse.rkt`, `note-blocks.rkt`, `in-text.rkt`, `note-drawings.rkt`, `note-names.rkt`, `note-questions.rkt`, `text-readers.rkt`, `brought-in.rkt` | What the Markdown part is given: the library `rackmac/markdown`, which reads a note, with the trees of the last ones and what its blocks of code ask for; and the library `rackmac/in-text`, for an element that stands in a text, with the drawing of charts and diagrams, which an export uses too; the library `rackmac/notes`, the names that a link can lead to; the library `rackmac/note-questions`, for what a view finds in all notes; and what keeps the files that are put in a text |
| `note-formulas.rkt`, `note-doors.rkt`, `note-fields.rkt` | For the Markdown part: the formulas under tables with the functions of all parts, and the commands that need the files of the notes; and Note Fields, the front matter in a form |
| `named-texts.rkt`, `written-files.rkt` | For the Org extension, in the library `rackmac/markdown`: the texts of files that a document names, and writing several files in a folder that the person chooses |
| `note-copies.rkt`, `code-apart.rkt`, `explanation.rkt`, `exporting.rkt` | For the Markdown part: a note as a Word file or a web page and back; a block of code run in the sandbox after a yes, and a shell's with the person's rights after a yes that says so; words in a window of their own; and choosing the file that something is written to |
| `late.rkt`, `docx-work.rkt`, `slides-work.rkt`, `sheets-work.rkt`, `markdown-slides.rkt`, `note-charts.rkt` | What reads a file format is loaded when the first file of it needs that, so that a start is shorter and takes less memory (#1077). `late.rkt` has `require-late`, which gives procedures that load their module when first called. `docx.rkt`, `slides.rkt` and `sheets.rkt` are what the parts require: the names and their contracts. `note-decks.rkt` sees whether a note makes slides, and only then is `markdown-slides.rkt` loaded. The file with `-work` does the work, and only `require-late` may name it. What asks a language model, colours Racket code, and reads mail and PDF files is had the same way: `rackmac-llm/turns.rkt` and `rackmac-code/languages.rkt` have the data that a start needs. A kind of document whose empty value needs such a library gives `#:empty` a procedure, which is called when a new document is asked for |
| `slides.rkt`, `slide-*.rkt`, `box-grips.rkt`, `full-screen.rkt` | What the slides part is given: the library `rackmac/slides`, which reads, draws and changes .pptx and .odp files, makes slides of a Markdown note, and opens windows that fill a display. The kind, the panes, the commands and the slide show are in `rackmac-parts/slides` (#1045) |
| `pictures.rkt`, `picture-*.rkt`, `drawing-file.rkt`, `shown-picture.rkt`, `svg-*.rkt`, `photo*.rkt` | What the pictures part is given: the library `rackmac/pictures`, which reads, draws and writes pictures and SVG drawings; notes, Word documents and slides draw their pictures with it too. The kind, the pane, cropping, drawing and the commands are in `rackmac-parts/pictures` (#1045) |
| `pdf.rkt`, `pdf-program.rkt` | What the PDF part is given: the library `rackmac/pdf`, which has a program kept apart read a file and draw its pages. The kind, the view, its links and the commands are in `rackmac-parts/pdf` (#1045). The program is Excise's and is not in the tree: the package fetches it ([PDF.md](PDF.md)). `pdf-paper.rkt` makes the pages into pictures for the printer |
| `apart/` | A part that somebody else made, in a sandboxed program of its own ([PARTS-APART.md](PARTS-APART.md)): `program.rkt` is that program, `stand-in.rkt` registers in Rackmac what the part has and does what it asks for, `wire.rkt` is how both write values |
| `follow-command.rkt` | Follow the Next Command: whose code a command calls, how long that took and in which functions, in the panel Followed Command |
| `part-checks.rkt` | Check This Part: what a part says is expected of it (registry kind `part-check`), run, and the panel Checks |
| `settings.rkt`, `settings-window.rkt`, `approvals.rkt`, `permission-window.rkt`, `parts-window.rkt`, `own-command.rkt`, `own-definitions.rkt`, `shown-source.rkt`, `what-does-this.rkt` | Settings, the question before a part is turned on, the Parts window, New Command, Customize a Copy and Change This Definition, What Does This Do? |
| `derive-again.rkt` | How a part has a `derived` value worked out again |
| `spelling.rkt` | The system's spelling checker for parts, and which text of which kinds is prose |
| `copied.rkt` | Tells parts of each text that is copied in Rackmac |
| `at-caret.rkt`, `recording.rkt` | Typing, pasting, moving and deleting at the caret as commands; Record, Stop, Play and a recording as a command |
| `command-group.rkt` | A group of commands as a menu for the keyboard, with the choices that they declare |
| `entries.rkt`, `views.rkt` | What parts and the window exchange, and the libraries that parts may require |
