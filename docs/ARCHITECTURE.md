# Rackmac's architecture

_Status: adopted by the owner on 2026-12-21 ([DECISIONS.md](DECISIONS.md), entry 1). This is the target
architecture. Its kernel is built beside the old core, as the package `rackmac-kernel` (Core 1); the app does not use it
yet: today's core (`rackmac/*.rkt`) is the old design and is
replaced stage by stage (§8). Where this page and an older design document disagree, this page wins._

_Reviewed on 2026-12-23 against Rally 0.9 and its plans: [RALLY-REVIEW.md](RALLY-REVIEW.md) and
[RICH-TEXT-DESIGN.md](RICH-TEXT-DESIGN.md) propose changes to this page, and so does
[FREEDOM-AND-TEXT.md](FREEDOM-AND-TEXT.md), on what a person may modify and on text views of everything. What Marc has agreed is in
[DECISIONS.md](DECISIONS.md), entries 19 to 21. For the rest, this page stands._

_The detail is in four specifications: [KERNEL.md](KERNEL.md) (values, services, registry, scope, commands,
time), [PRESENTATIONS.md](PRESENTATIONS.md), [TRUST.md](TRUST.md) and [SERVICES.md](SERVICES.md)._

## 1. The idea

Emacs has one universal thing, a mutable buffer of characters, and one mechanism, late-bound functions over global
state. Its strengths (every surface can be searched, copied, scripted and recorded; anything can be replaced while it
runs; everything explains itself) and its weaknesses (structure re-parsed from text by every package; global mutable
state; a blocking interface; packages with full authority; no types) both follow from those two choices.

Rackmac keeps the uniformity and the late binding and changes what they are made of:

> Everything is a typed immutable value that can always be presented as text, and a document changes only through one door.

## 2. The seven concepts

Each concept is one module of the kernel, with `contract-out` on every binding, a Scribble entry with a running
example for every binding, and tests that need no window.

| # | Concept | What it is | Racket form |
|---|---------|------------|-------------|
| 1 | Value | Everything the editor holds or shows is an immutable value with a contract: a note, a table, a task, a search result, a command, the window layout | structs with contracts, persistent collections, a rope for text, `racket/generic` for protocols |
| 2 | Change | The only way a document changes: a described change, committed by the service `documents`, whose provider is a shipped part and can be replaced ([REDESIGN.md](REDESIGN.md) §3.12) | `gen:change` of the text package; the kernel keeps the documents' table and knows nothing of what is in it |
| 3 | Presentation | A value shown somewhere. Every kind has a text presentation; richer ones are optional. What is on screen remembers the value it presents | `gen:presentable`; presentation types as contracts |
| 4 | Command | A named function declared once, with typed arguments and a condition. Any presented value of the right type is a valid argument | `define-command` over a contracted procedure; context passed as a value |
| 5 | Registry and scope | One table of everything extensible, looked up at call time. Each entry has an owner, a definition site, a contract and a scope | one immutable hash in one box; `define-registry-kind` |
| 6 | Layers of trust | Kernel, replaceable services, trusted extensions, confined extensions. Authority is a capability value that is handed over, never ambient | custodians, a restricted `#lang`, later a process |
| 7 | Time | Typing never waits. Work reads a snapshot on a worker and commits only if the document has not moved on | threads, places, `sync`, budgets owned by the kernel |

An eighth concept needs an owner decision.

### 2.1 Value

A document is a value, and so is the workspace (open documents, panes, focus, messages), a settings set and a
picker's candidates. A document kind is an entry that says how to decode bytes into the value, encode
it back and check it; the value can present itself. Because values are immutable, a snapshot is free, a worker reads one without a lock, and two
versions can be compared in a test.

The app registers the kind text: the rope, changes, history, markers and decorations are the text package's.
Plain text, Markdown and code are that kind with a grammar. Tables, Word documents and task lists are kinds of their
own, defined by extensions.

### 2.2 Change

A commit says what changed, in which document, by whom, in which run and why (a label for Undo). Applying a change is
a pure function. The documents part makes the commits one at a time and keeps the latest, and everything that needs to know of a change hears those:
undo and redo for every kind of document, Stop, autosave and recovery, listeners and filters. The kernel keeps the value while a part is replaced.

### 2.3 Presentation

A presentation is a view of a value plus the link back to it. Every value kind supplies `present-text`; one test
checks that over every registered kind. A kind may add `text->value`, which makes its text presentation editable.
Richer presentations (a grid, an outline, a form, a board) are added per kind.

Three things follow with no code per surface:

- Find, Copy and Select All work on every surface, through the text presentation.
- Any visible value is a command argument: the commands declared for its type apply to it wherever it is shown.
- The accessibility tree, the test handle and a recording all name the same value.

### 2.4 Command

A command is declared once and appears in the menu, the palette, a key, a form, a recording and the scripting API.
Its arguments have presentation types, so the editor can ask for a missing one, offer what is on screen that fits,
and check a scripted call. A command receives its context as a value and changes documents through their service; it reads no global
"current document".

### 2.5 Registry and scope

Every extension point is a kind of registry entry, and kinds are entries too, so an extension can define an
extension point without a change to the kernel. One function resolves an entry by scope: this document, this region,
this mode, this document kind, this folder, everywhere. That rule covers settings, key bindings, region behaviour
and command conditions. A mode is a named bundle of entries with a scope. Unloading an extension removes its
entries. A wrap of an entry is itself an entry, so it is always visible.

### 2.6 Layers of trust

| Layer | Holds | Power |
|-------|-------|-------|
| 0 Kernel | The seven concepts | Not replaceable |
| 1 Services | Picker, panels, keys and menus, settings pages, recovery, Explain, recording | Each is a contract, a registry slot and a default; any can be replaced |
| 2 Trusted extensions | Built-ins, the person's own code, code approved by name and content hash | The full API, and internals |
| 3 Confined extensions | Everything else | `#lang rackmac/extension`; only the capabilities it was handed, which may include replacing a service |

Confinement inside the process protects against mistakes, and is described that way. Code assumed hostile runs in
a process of its own, in the system's sandbox, which comes later (DECISIONS.md, entry 21).
The specification is [TRUST.md](TRUST.md).

### 2.7 Time

The kernel owns the command loop, Stop and the scheduler. Derived data (structure, spelling marks, an index, a word
count) is computed from a snapshot off the typing path and shown if it still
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
| the text package (in Rally's repository; name open) | rope, changes, history, markers, decorations | `racket/base` libraries only |
| `rackmac-kernel` | the seven concepts | the text package |
| `rackmac-services` | the default services | the kernel, Rally |
| `rackmac` | the shell (a view of the workspace value) and the built-in extensions | all of the above |
| format libraries (`rackmac-markdown`, `rackmac-docx`, ...) | readers, writers and models | no part of the editor |

The kernel requires neither Rally nor a window. A layering test holds that for every module.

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

## 6. An extension

An extension is a folder with a data manifest and modules that require `rackmac/api`. It registers value kinds,
presentations, commands and modes. It sees no window, no class and no other extension's state. A trusted extension
may also require kernel and service internals; a confined one is written in `#lang rackmac/extension` and receives
its capabilities as arguments.

## 7. Rules, each with a check

| Rule | Check |
|------|-------|
| The kernel has no GUI | layering test over `rackmac-kernel` |
| Every public binding has a contract and a documented example | a test over each package's exports |
| Every value kind and every surface presents as text | one test over the registry |
| State is in few places | no `set!` or mutable struct in the kernel outside the boxes that KERNEL.md §2 names |
| Everything extensible is a registry entry with an owner | unload test: after unloading, the registry equals what it was before loading |
| Typing never waits | the time of a key, compared with the results before |
| A confined extension holds only what it was handed | the bypass tests of the 2026-12-21 security evaluation (#851 to #856) |

## 8. Getting there

The current state is the GitHub milestones: in this repository one for each step of `REDESIGN.md` §11 that is still ahead, numbered in their order
(`DECISIONS.md`, entry 7). In outline: specifications; the kernel; Rally's changes beside it; a walking skeleton (one window, text and Markdown,
the services); extensions ported in parallel, then the old core deleted in one commit; trust; release gates. No
compatibility layer between the old API and the new one is written at any point.

The walking skeleton's first part is `rackmac-shell/`: one window with plain text documents in tabs. `workspace.rkt` holds the
kernel's workspace as one Rally signal, from which everything shown is computed. `text-pane.rkt` sends what a person types to the
kernel as a command and shows the kernel's answer. `files.rkt` has the open documents as a Rally `document-set`, which does the
saving, recovery and questions about files; showing one is a change of the workspace, and the dock's focus follows it. `session.rkt` keeps the open files, the tabs, each view's selection and scroll and the
window's place in Rally's settings file, and brings them back at the next start. `window.rkt` is the window. `settings.rkt` keeps the
person's settings, the kernel's settings document, in Rally's settings file, and has the registry kind `settings-item`: an entry
gives a setting its line in the Settings window (`settings-window.rkt`), so an extension's settings appear there beside the shell's.
`look.rkt` has the settings of the look (light or dark, text size, font, line spacing, wrapping) and Bigger, Smaller and Usual Text
Size. `recovery.rkt` deletes the copies of unsaved work that nobody recovered in 30 days (a setting), has the button that clears them
all, and shows a bar while a document has unsaved work of which no copy can be made. `menus.rkt` builds the menu bar and
the toolbar from the registry's `menu`, `menu-item`, `toolbar-item` and `key-binding` entries (#892), and draws each through a
replaceable service, `menus` (which draws context menus too, from the items of the menu `context`) and `toolbar`. `keys.rkt` is the
`keys` service over `key-binding`, `key-sequence` and `key-preset` entries, and `status.rkt` the `status` service over
`status-segment` entries. Each view's selection and scroll are in the workspace, so a command reads the selection there and
moves it with a `view-change`; Undo and Redo put the caret where the text changed. `decorations.rkt` has the registry kind
`text-decorations`, by which a kind of document says how its text looks. `kinds/markdown.rkt` is the first kind of its own: its look is
a derived field, a decoration set computed off the typing path, so an edit only moves the one there is. The Source look is the same
set read another way, registered under the same name for the mode `markdown-source`. `kinds/markdown-commands.rkt` has its
commands, with their menu and keys, all in the kind's scope; its `edit-text` stands in for the shell's, which is how Enter goes on
with a list. `outline.rkt` shows the headings that a kind's `text-outline` entry reads from its value.
