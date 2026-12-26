# Presentations

_Status: signed by the owner on 2026-12-21, 15:52 UTC (issue #873, milestone Core 0). Part of the adopted architecture
([ARCHITECTURE.md](ARCHITECTURE.md) §2.3, [DECISIONS.md](DECISIONS.md) entry 1). The kernel's half (§3, §4, §5, §8.2,
§9's data and §11's first three rules) is built, as `rackmac-kernel` (Core 1); where building it changed a name the
page is corrected, and KERNEL.md §15 has the reasons. The rest is not built. It replaced
`TEXT-FIRST-SURFACES-DESIGN.md` and `VIEW-API-DESIGN.md`, deleted when it was signed (DECISIONS.md entry 6); git
history keeps both. Its siblings: `KERNEL.md` (values, transactions, registry, scope, commands, time), `TRUST.md`,
`SERVICES.md`, `DATA-IDIOMS.md`, and Rally's `docs/DESIGN.md`. Where this page and an older design document disagree,
this page wins._

## 1. What this specifies

Emacs's "everything is a buffer" becomes, in Rackmac, "everything is a typed immutable value with a guaranteed text
presentation". This page specifies the four pieces that make that true:

1. **`gen:presentable`**: the protocol every value kind implements. Text is required; editing as text, parts, cells,
   a title and a stable key are optional (§3).
2. **Presentation types**: named contracts that commands use to type their arguments (§4).
3. **The element-to-value link**: everything on screen remembers which value it presents and where that value lives
   (§5), through Rally's semantic declaration (§6).
4. **What follows with no per-surface code**: Copy, Select All, Find, Open as Document and Edit as Text on every
   surface (§7); commands applied to whatever is on screen (§8); one name for a value in accessibility, tests and
   recordings (§10).

Richer presentations (a grid, a board, a form, a checkbox inside a note) are covered in §9. The rules and their
checks are in §11, and the API in §12.

What this page does not specify: how a command is declared (`KERNEL.md`, `define-command`), how a transaction is
applied (`KERNEL.md`), how confined code is limited (`TRUST.md`), and how the Panels, picker and clipboard services
are replaced (`SERVICES.md`).

## 2. Terms

| Term | Meaning |
|------|---------|
| value | An immutable Racket value: a contracted struct, a persistent collection, a string, a number. A document's content, a search result, a task, a command, a message |
| kind | A struct type registered with the kernel as a value kind (`KERNEL.md`). A document kind is a kind that also implements `gen:document` |
| presentable | Implements `gen:presentable` (§3). Every kind is presentable; so are Racket's own strings, symbols, numbers, paths, lists and hashes through defaults (§3.5) |
| text presentation | `present-text` of a value: the string that Copy, Find, Open as Document, accessibility and scripts see |
| editable | A kind that implements `text->value`: its text presentation can be edited and applied back (§7.5) |
| part | One of the values a compound value is made of, as `present-parts` lists them: the rows of a list, the children of a tree node, the tasks of a Today view (§3.3) |
| presentation | A way of showing a value on screen: the text presentation, or a richer one registered for its kind (§9) |
| presentation type | A named contract over values, used to type command arguments (§4) |
| presented value | The record an element holds: the value, its address, its version and its type (§5) |
| address | Where a presented value lives: a root (a document, or the workspace) and a path of part keys inside it (§5.2) |
| surface | Anything on screen that can have the keyboard: a text view, a list, a panel, the picker, a form. Every surface presents a value |
| subject | What a command acts on when it is run from the screen: the focused presented value, the selected ones, and the text range (§8.1) |

## 3. `gen:presentable`

```racket
(define-generics presentable
  (present-text  presentable)          ; required: -> presented-text/c
  (present-title presentable)          ; -> one-line string
  (present-parts presentable)          ; -> treelist? of presentable values, in order
  (present-key   presentable)          ; -> any/c, stable while the value is "the same thing"
  (present-cells presentable)          ; -> (listof string?), the columns of one row
  (present-part-ref presentable key)   ; -> (or/c presentable? #f), the part with that key (5.3)
  (text->value   presentable text)     ; -> (or/c presentable? (non-empty-listof text-problem?))
  #:defined-predicate presentable-implements?
  #:fallbacks [...]                    ; §3.4
  #:defaults  [...])                   ; §3.5
```

`presented-text/c` is `(or/c string? rope?)`, where `rope?` is the text package's rope. A large text kind returns its
rope so that Find and Copy do not copy five megabytes into a string first; everything that reads the text accepts
both, and `presented-text->string` converts.

### 3.1 `present-text` (required)

The text a person would want if they copied the whole value and pasted it into an email. Rules:

- **Total.** It returns text for every value of the kind, including an empty one (an empty string is allowed).
- **Pure and deterministic.** No I/O, no clock, no registry, no parameters other than those this page names. Equal
  values give equal text. It may cache in the value (a lazily filled field written once is not a mutation the
  caller can see), never in a global.
- **Plain.** No escape codes, no markup the kind does not itself store. A Markdown document's text is its Markdown
  source, because that is what it is; a table's text is tab-separated, because that pastes into a spreadsheet and a
  Word table.
- **Line-oriented for compounds.** A kind with parts presents one part per line, with the cells of a row joined by a
  tab and nested parts indented by two spaces per level. `parts->text` (§12) builds exactly that, and is the
  fallback (§3.4).
- **Guaranteed.** If the method raises or exceeds its budget (confined code, `TRUST.md`), the caller gets the kernel's
  stand-in text, `"‹kind name›: could not be shown as text"`, and the failure is reported to the kind's owner. The
  caller never sees an exception. A kind whose stand-in appears in a test fails that test (§11).

### 3.2 `present-title` (optional)

A one-line name for the value: the accessible name when the element has none, the title of an Open as Document
tab, a candidate's label in the picker, a tooltip. No newline, at most 80 characters. The fallback is the first
non-empty line of the text, cut at 80 characters with an ellipsis.

### 3.3 `present-parts`, `present-key` and `present-cells` (optional)

A compound value lists its parts as a `treelist` of presentable values, in display order. Parts may have parts: a
tree is parts all the way down. A value with no `present-parts` is atomic.

`present-key` names a part across versions of its parent: a file's path, a task's id, a row's primary key. The
selection survives a refresh because it is held by key, an address names a part by key (§5.2), and Rally reconciles
rows by key. The fallback is the value itself, compared with `equal?`; a kind whose parts can be equal but distinct
(two identical rows) must supply a key.

`present-cells` gives a row's columns as strings, for tables. The fallback is a one-element list of the part's
`present-text` with newlines replaced by spaces.

`present-parts` is read only when something needs the parts: Copy of a selection, Find, a context menu, a picker's
candidates, accessibility for rows in view. It is never called per frame. A virtualised view reads only the parts
in view, by index, which is why the result is a `treelist` (O(log n) indexing) and not a list.

### 3.4 Fallbacks

| Method | Fallback |
|--------|----------|
| `present-text` | `(parts->text v)` if `present-parts` is implemented; otherwise none: a kind must define one of the two |
| `present-title` | first non-empty line of the text, at most 80 characters |
| `present-parts` | none: the value is atomic |
| `present-key` | the value itself |
| `present-cells` | `(list one-line-text)` |
| `text->value` | none: the value is not editable as text |
| `present-part-ref` | a scan of `present-parts` by `present-key` |

So the smallest legal kind defines `present-text`, or defines `present-parts` and gets its text from them.
`(presentable-implements? v 'text->value)` answers "is this editable?".

### 3.5 Defaults for Racket's own data

So that a command can return a plain string or a list and still be shown, copied and found:

| Value | Text | Parts |
|-------|------|-------|
| string | itself | none |
| symbol, number, boolean, char | `~a` | none |
| path | `path->string` | none |
| list, vector, treelist | `parts->text` | the elements |
| immutable hash | one `key<tab>value` line per entry, keys sorted by their text | the entries as pairs |
| pair | `car`, a tab, `cdr` | none |

`void`, procedures, mutable hashes and opaque structs are not presentable. A command that returns one fails its
contract, which is the point: everything the editor holds is presentable.

### 3.6 `text->value` (optional)

`(text->value old text)` reads an edited text presentation back into a value of the same kind. `old` is the value
whose text was edited: it carries what the text does not (ids, metadata the text omits), so the reader can keep
it. The result is the new value, or a non-empty list of `text-problem`s:

```racket
(struct text-problem (start end message) #:transparent)   ; half-open character range in text, 0-based
```

`text->value` is a lens over the text presentation. Three laws hold for every editable kind, checked with the
existing `rackmac-lens` package's `lens-law-failures` (§11):

1. **GetPut.** `(text->value v (present-text v))` is `equal?` to `v`. Applying an unchanged text changes nothing.
2. **PutGet.** If `(text->value v t)` is a value `v′`, then `(text->value v′ (present-text v′))` is `equal?` to `v′`.
   The reader may accept more than the writer writes (extra spaces, a missing tab), but what it reads is stable.
3. **Determinism.** Equal `(v, t)` give equal results.

Locality, the fourth law of the old text-first loop (a one-setting change is a one-line diff), is a property of
the *transaction* the home makes from the new value, not of `text->value`, and is checked by the home's own tests.

`text->value` is pure: it does not rename a file or write a setting. It returns a value; the value's home turns
"replace this value by that one" into a transaction, and the transaction does the work (§7.5).

### 3.7 Documents

A document kind implements `gen:document` (`KERNEL.md`) and `gen:presentable`. The kernel refuses to register a
document kind that does not. The kernel's one built-in kind, text, presents its rope; its `text->value` is the
identity on the new text with the old value's history and markers carried by the text package's diff. Markdown,
code and plain text are that kind with a grammar, so they present their source. A .docx document kind presents its
plain text and is not editable as text unless its library supplies a reader.

## 4. Presentation types

A presentation type says what an argument must be. It is a named, flat contract, registered as a registry entry of
kind `presentation-type` (`KERNEL.md`), so extensions add types without a kernel change and an unloaded extension's
types go with it.

```racket
(define-presentation-type file
  #:contract   file-ref?            ; a flat contract: tested on a value, never wrapping it
  #:parent     #f                   ; or another type's name: "a markdown-file is a file"
  #:noun       "file"               ; prompts: "Choose a file", "No file here"
  #:read       string->file-ref     ; optional: typed text -> value or #f
  #:candidates open-and-recent-files ; optional: context -> sequence of presented values
  #:default    open-file            ; optional: the command a click or Return runs on it
  #:reference   file-ref->string    ; optional: (value workspace) -> a datum a recording can write, or #f
  #:dereference string->file-ref*   ; optional: (datum workspace) -> the value, or #f
  #:examples   (list a-file)        ; values of the type; each must pass the parent's contract
  #:doc        "A file in the Library or on disk.")
;; binds file-type, and registers it under the name file
```

The form binds `file-type`, not `file`, because `file` or `task` is often already the struct's name.

`presentation-type` is an immutable struct with those fields and a `name` (symbol). The kernel needs only
`presentation-type?`, `presentation-type-name` and `presentation-type-accepts?` (`KERNEL.md`, commands).

### 4.1 Rules

- **Flat contracts only.** A type is tested many times per context menu, so its contract must be a flat contract:
  `flat-contract?` at registration, or the registration raises. Higher-order and chaperone contracts are refused.
- **"Is a" by declaration.** `(presentation-type-accepts? t v)` is true when `v` passes `t`'s contract. A command
  argument of type `file` accepts a value presented as `markdown-file` because `markdown-file` names `file` as its
  parent and its contract implies `file`'s; the registration checks that implication on the kind's examples (§11).
  Types form a forest, not a lattice: one parent each.
- **Structs are not types by themselves.** A type may be narrower than a struct (`open-task` is a `task` that is
  not done) or cross structs (`text-range` covers a range in any text-kind document). A kind's registration names
  its main type, so a value with no declared type still has one.
- **Names are what a person sees.** `#:noun` appears in prompts and the context menu's grouping, so it is a plain
  word, translated with the rest of the interface.
- **Typed text.** `#:read` lets the picker accept typed text for an argument when nothing on screen fits: a path, a
  date, a number. It returns `#f` for text it does not accept; the picker shows the noun and keeps asking.

### 4.2 The built-in types

The kernel registers only what it needs for its own commands: `value` (anything presentable, the root of the forest),
`text` (a string or rope), `text-range` (a range in a text-kind document), `document` (a document's record: what a
command needs of a document is its version and value, and the docref is in the record), `number`, `string`, `boolean`,
`symbol`. Each is bound with `-type` (`document-type`). Every other type (file, folder, task, heading, table row,
link, setting, key binding, extension) belongs to the extension or service that defines its kind.

## 5. The element-to-value link

What is on screen remembers the value it presents, where that value lives, and which version it was taken from.

### 5.1 `presented`

```racket
(struct presented (value address version type) #:transparent)
;; value   : presentable?             the immutable value shown
;; address : address?                 where it lives (5.2)
;; version : exact-nonnegative-integer?   the root's version when it was presented
;; type    : (or/c #f symbol?)        the presenter's declared presentation type, or #f
```

Because values are immutable, holding the value is not enough to change it: a command must return a transaction
against the place it came from. The address is that place. The version makes staleness visible: a command on a
`presented` whose root has moved on is either re-resolved by address (§5.3) or refused with a message.

A `presented` is cheap: four fields, the value shared with its root. One is made per element in view, not per value
in the model.

### 5.2 `address`

```racket
(struct address (root path) #:transparent)
;; root : (or/c docref? 'workspace)   a document, or the workspace
;; path : (listof any/c)              part keys from the root value down to this value; '() is the root itself
```

Roots are `KERNEL.md`'s: a transaction names a root, never a path. The settings are a document with a well-known
docref (`settings-docref`), not a root of their own. Paths are this page's: a kind that changes something at a path
builds that change itself, as its home (§7.5). A path step is a `present-key` of a part, so an address survives
reordering and insertion. A text range is not addressed by a path: the `text-range` type's value is
`(text-range docref from to)`, plain positions in the version it was taken from; a command's transaction is against that
version, so `change-rebase` moves it past later edits (`KERNEL.md` §4.1).

Values that are not stored anywhere (a search result list, an Explain page, a command's output) live in the
workspace under the surface that shows them: their root is `'workspace` and the path names the surface. They can be
copied, found and used as arguments; they cannot be edited, because nothing owns them (§7.5).

### 5.3 Resolving an address

`(resolve-address workspace a) -> (or/c presentable? #f)` walks the root's current value by `present-parts` and
`present-key`. A command that receives a stale `presented` resolves its address and works on the current value; if
the address no longer resolves (the row was deleted), the command's argument is missing and it is asked for again
or refused with "This item no longer exists". Recordings replay through the same function (§10).

Resolution walks one `present-parts` per step. Kinds with many parts should implement `present-parts` over an
indexed structure keyed by `present-key` so a step is O(log n); `resolve-address` calls the optional method
`present-part-ref` (a value and a key → the part or `#f`) when the kind supplies it, and scans the parts otherwise.

## 6. Rally's semantic declaration

Rally knows nothing of Rackmac (ARCHITECTURE.md §5). As amended by the owner on 2026-12-21 (rally #120), each
element type has a hook `#:semantics (el -> semantics)` that returns an immutable, contracted `semantics` struct:
role, name, value, states, actions, **presents** and **text**. `presents` is opaque to Rally (`any/c`); `text` is a
string, a thunk returning one, or `#f`. Rally defines no generic over the presented value and never requires
`gen:presentable`.

Rackmac fills the two fields in one place, the shell's presentation bridge:

```racket
(presented->semantics p #:role role #:name [name #f] #:states [states '()] #:actions [actions (hasheq)])
;; presents = p
;; text     = (lambda () (presented-text->string (present-text (presented-value p))))
;; name     = (or name (present-title (presented-value p)))
```

What Rackmac needs from Rally, recorded in Rally's `docs/DESIGN.md` §11 ("C1. One semantic declaration per element"):

1. **Rows carry semantics too.** The virtual nodes of a virtualised list, tree, grid or menu carry `presents` and
   `text`, so a context menu, an argument and a copy of selected rows reach each row's value.
2. **Text is read lazily.** `text` is a thunk read only when accessibility, Copy, Find or a test asks; never on a
   frame or a keystroke.
3. **Reveal by key.** List, tree and grid elements accept a `'select` action with a row key as its argument, so Find
   over the value can select a hit in a row that is not in view.
4. **Selection is semantics.** The selected rows are the virtual nodes with the `'selected` state; the text view
   reports its selection range in its semantics' value.

This keeps the dependency one way: Rally carries an opaque value and a text; Rackmac knows what the value is.

## 7. What every surface gets

Every surface presents a value, so these commands are defined once, in the services, over the subject (§8.1), with
no code in the surface. They replace `rackmac/projection.rkt`'s `text-projection<%>` and `list-projection<%>`, which
were optional interfaces; this is required by the element protocol and checked (§11, issue #844).

### 7.1 Copy

| Focus | Copies |
|-------|--------|
| a text view with a selection | the selected characters |
| a surface with selected parts | `parts->text` of the selected parts, in display order |
| a surface with nothing selected | disabled, with the help "Nothing is selected. Select All selects everything here." |

Copy always puts plain text on the clipboard. When the clipboard service supports rich flavours (rally #43), a kind
may add HTML or RTF through an optional presentation (§9); plain text is never omitted.

Copy also remembers, inside Rackmac, the presented values it copied, keyed by the exact text it put on the
clipboard. A paste whose clipboard text is still that text can paste values: a copied task pasted into the Today
view is a task, not a line of text. A paste from another application is always text, exactly as pasted (the
carried-over decision of 2026-12-18). Nothing but the plain text leaves the process.

### 7.2 Select All

Selects every part of the focused surface (every row, including rows not in view), or all the text of a text view.

### 7.3 Find

Find searches the focused surface's **value**, not its elements: the text of a text view, or each part's
`present-text` for a surface with parts. A hit in a part selects that part by key (§6, point 3), so a hit in row
40,000 of a virtualised list is found and shown. Find over a large value runs on a snapshot worker (`KERNEL.md`,
time) and never blocks typing; the first hits appear while it runs.

A part whose text is long is searched as text and its hit is reported as the part; a surface may add a finer
reveal (the Library shows the line inside the note), but the default is the part.

### 7.4 Open as Document

Opens a new untitled document of the text kind whose text is `present-text` of the surface's value (or of the
selected parts, when there is a selection), titled with `present-title`. It can then be saved, printed, edited and
exported like any note. This is the universal escape hatch: anything on screen becomes a note.

### 7.5 Edit as Text

Available when the subject's kind is editable (`text->value`) and its root has a home that accepts replacement
(`KERNEL.md`: a document, the settings document included; a value under `'workspace` has no home and is not editable). It opens the
value's text presentation in a text document linked to the address and version.

- **Applying.** The person edits and then applies the change explicitly (the **Apply** command, also run by Save in
  that tab). Rackmac calls `text->value`; problems are shown as marks at their ranges and nothing changes; a value
  becomes one transaction "replace the value at this address", which the home turns into its own changes (a list of
  files renames the files; the settings rewrite the edited entries). Undo undoes the whole application. Nothing is
  applied as you type (owner, 2026-12-21; §14).
- **When the original moved on.** If the root's version changed since the text was opened and the value at the
  address differs from the original, Apply refuses with two choices: **Show Changes** (the differences between the
  original and the current value, as text) and **Start Over** (reopen from the current value; the edit is kept in
  a second untitled tab). There is no automatic merge in the first version.
- **Closing unapplied.** Closing the tab with unapplied edits asks, as an unsaved note does.

This is wdired's idea generalised: any editable value, presented as text, edited with every text tool, applied
back as one undoable transaction.

### 7.6 Save on a surface that is not a document

Disabled, with the help "This is not a file. Open as Document saves a copy." Durable surfaces (settings, shortcuts)
are documents, and Save saves them.

## 8. Commands on what is on screen

`KERNEL.md` declares commands: title, help, typed arguments, a condition, transactions as the result, context as a
value. This section says how arguments are found on screen.

### 8.1 The subject

```racket
(struct subject (focus selection range) #:transparent)
;; focus     : (or/c presented? #f)     the presented value under the pointer (right-click, hover) or with
;;                                      the keyboard (a row, the inline value at the caret, the surface itself)
;; selection : (listof presented?)      the selected parts, in display order; '() when none
;; range     : (or/c text-range? #f)    the focused text view's selection, when the focus is a text view
```

The shell builds the subject from Rally's focus and semantics and puts it in the command context (`KERNEL.md`).
Commands read it from the context; none reads Rally, a focused element or a global.

In a text view, `focus` is the innermost inline value at the caret (a link, a task, a heading; §9.2), else the
document; `range` is the text selection. So "Toggle Done" with the caret on a task line and "Toggle Done" on a
row of the Today view are the same command receiving a `task`.

### 8.2 Filling an argument

A command's argument of type `T` that the caller did not supply is filled in this order:

1. **The subject.** An argument declared `#:from-subject` takes `focus` when `T` accepts it (or `range`, for a
   `text-range`). One declared `#:many` as well takes `selection` when every selected value is accepted, else
   `(list focus)`.
2. **Ask, offering the screen first.** The picker opens for the argument with the noun as its prompt. Its first
   candidates are the presented values **visible on screen** that `T` accepts, nearest the focus first; then the
   type's `#:candidates`; then typed text read by `#:read`. So "Move to Folder" offers the folder visible in the
   sidebar before every folder on disk.
3. **Scripts and recordings** supply arguments explicitly and are checked against `T`; a mismatch is the command's
   contract error, named with the noun ("expected a file, got a heading").

Gathering the visible candidates reads the semantics of the elements in view (rows included), filters by
`presentation-type-accepts?`, and is done once when the picker opens, not per keystroke.

### 8.3 The context menu and the "act on" palette

Right-clicking a value lists the commands whose subject type accepts it and whose condition holds in that context,
grouped by owner, with the type's `#:default` first. The same list is the palette filtered to "commands for this
item" (`commands-for`). A selection of several values lists the commands that take `#:many` of a type that accepts each.

For speed, the registry keeps an index from type name to the commands whose subject has that type; applicability
walks the value's types up the parent chain and tests each command's condition. Target: the menu for a value with
500 registered commands is built in under 5 ms (held by a test of the kernel, #883).

A click on an inline value (a link, a checkbox) and Return on a row run the type's `#:default` command with the
value as its subject.

### 8.4 Drag and drop

A drag carries the dragged `presented` values inside Rackmac and their `parts->text` outside. A drop on a surface
runs the target's drop command with the dragged values as an argument of its declared type; values its type does
not accept are refused before the drop (the pointer shows "no"). Drag and drop arrives after stage 2; the shape is
fixed here so commands do not need a second argument path for it.

## 9. Richer presentations

The text presentation is guaranteed. Others are added per kind, as registry entries (`KERNEL.md`), so they are
scoped, unloaded with their extension and replaceable.

### 9.1 Views of a value

```racket
(define-presentation grid-of-table
  #:for     table                     ; a presentation type
  #:title   "Grid"
  #:view    (lambda (p) ...)          ; presented -> a Rally view (procedure or data form, rally #127)
  #:priority 50)                      ; highest applicable is the default; the person can switch
```

A surface shows a value with the highest-priority presentation whose type accepts it, and **View as Text** is always
available beside the others. A rich presentation must declare semantics for what it shows: the element presents the
whole value, and each part it draws presents that part, with its address. The surface test (§11) holds every
registered presentation to that with the kind's examples.

Confined extensions supply views in Rally's data form (rally #127), with actions named by command id, never as
closures (`TRUST.md`).

### 9.2 Inline presentations in text

Inside a text view, a range of characters can be drawn as something else: a checkbox for `- [ ]`, a chip for a link,
an image for `![](...)`, a folded section. This replaces the replace and widget kinds of `VIEW-API-DESIGN.md`.

```racket
(define-inline-presentation task-checkbox
  #:for    task                       ; the type of the value the range presents
  #:size   (lambda (v ctx) (values w h))
  #:draw   (lambda (v g w h ctx) ...) ; draws inside the box, with Rally's drawing words only
  #:replace? #t)                      ; #t: drawn instead of the range; #f: drawn beside it (a widget)
```

- **The range presents a value.** The kind's grammar or structure (Markdown's, for tasks and links) produces the
  values for ranges; a decoration carries the `presented` value, not a bare spec. A click runs the type's `#:default`
  command with that value as its subject (§8.3), so it receives no tab and no view and returns transactions. Hover
  shows `present-title`.
- **The text stays the text.** The replaced characters remain in the document's text presentation, so Copy, Find
  and Edit as Text see them. A Find hit inside a replaced range shows the source for that range.
- **Accessibility.** The text view reports each inline value in view as a virtual node with the type's role
  (checkbox, link, image), so a checkbox in a note is a checkbox to a screen reader.
- **Guarded.** `#:size` and `#:draw` are called through Rally's one invoker (rally #117) with a budget; a raise draws
  the characters plain and reports the owner.

## 10. One name for a value

The accessibility tree, a test handle and a recording all name the same thing:

- **Accessibility**: the element's semantics, filled by `presented->semantics` (§6).
- **Tests**: Rally's headless `find` by role and name (rally #141), plus Rackmac's `find-presenting` by value, by
  address or by presentation type. A test says "the row presenting task 17", not "the third row" or a pixel.
- **Recordings**: an argument taken from the screen is recorded as its type and address; one typed is recorded as
  its text and read back with `#:read`. Replay resolves addresses (§5.3); an address that does not resolve stops
  the replay with "The recording expected a task here, and there is none".

## 11. Rules and their checks

| Rule | Check |
|------|-------|
| Every value kind presents as text | One test over the registry: each kind's registration carries `#:examples` (a non-empty list, checked by the kernel at registration; this page asks that one of them be the kind's smallest value); on each, `present-text` returns `presented-text/c`, is equal when called twice, is not the stand-in text, and `present-title` is one line of at most 80 characters |
| An editable kind obeys the lens laws | The same test runs `lens-law-failures` (package `rackmac-lens`) with GetPut, PutGet and Determinism on the examples, plus the kind's generator when it registers one (`#:generator`), seeded and reproducible |
| A type's parent is implied | On registration, every example of a kind whose main type has a parent passes the parent's contract |
| Every surface is presentable | The surface test (#844): in the headless host, open every registered panel, picker stage, sidebar section and rich presentation with its kind's examples; every element whose role shows text or rows has semantics with `text`, every virtual row has `presents` and `text`; run Copy, Select All, Find and Open as Document and compare with `present-text`. A new surface without semantics fails it |
| Arguments come from the screen | A test presents a value of type `T`, opens the picker for a command taking `T`, and finds it first; its context menu lists exactly the commands whose subject accepts it and whose condition holds |
| Presentation stays off the typing path | The keystroke benchmark, compared with the results before, runs with an inline presentation and a rich view open; Rally reads `text` lazily, so no `present-text` runs per frame or keystroke (a counter in the test build) |
| Rally stays ignorant | Rally's layering test: no Rally module requires a Rackmac package; `presents` is `any/c` in Rally's contract |

The kernel's half of these (the registry test, the lens laws, the type checks) runs with no window. The surface
test needs only the headless host.

## 12. The API

All of it is exported with `contract-out`, has a Scribble entry with a running example, and has rackunit tests in
`module+ test` or the package's `tests/`. Where each piece lives:

| Module | Package | Provides |
|--------|---------|----------|
| `presentation.rkt` | `rackmac-kernel` | `gen:presentable`, `presentable?`, `presentable-implements?`, the seven methods, `presented-text/c`, `presented-text->string`, `parts->text`, `text-problem`, the stand-in text |
| `presentation-type.rkt` | `rackmac-kernel` | `define-presentation-type`, `presentation-type`, `presentation-type?`, `presentation-type-name`, `presentation-type-accepts?`, `presentation-type-parent`, `presentation-type-ancestors`, the built-in types |
| `presented.rkt` | `rackmac-kernel` | `presented`, `present-root`, `refresh-presented`, `address`, `resolve-address`, `subject`, `text-range` |
| `presentations.rkt` | `rackmac-kernel` | `define-presentation`, `define-inline-presentation` as registry kinds, `presentations-for` (data only: the kernel stores the procedures and never calls Rally) |
| `surface-commands.rkt` | `rackmac-services` | Copy, Select All, Find, Open as Document, Edit as Text, Apply, the default context menu and the "act on" palette |
| `presentation-bridge.rkt` | `rackmac` (the shell) | `presented->semantics`, building the `subject` from Rally's focus, `find-presenting` for tests |

Main signatures:

```racket
(present-text v)                 (-> presentable? presented-text/c)
(present-title v)                (-> presentable? (and/c string? one-line?))
(present-parts v)                (-> presentable? treelist?)          ; every element presentable?
(present-key v)                  (-> presentable? any/c)
(present-cells v)                (-> presentable? (listof string?))
(text->value v text)             (-> presentable? string? (or/c presentable? (non-empty-listof text-problem?)))
(present-part-ref v key)         (-> presentable? any/c (or/c presentable? #f))
(parts->text parts)              (-> (sequence/c presentable?) string?)
(presentation-type-accepts? t v) (-> presentation-type? any/c boolean?)
(resolve-address w a)            (-> workspace? address? (or/c presentable? #f))
(presented->semantics p #:role r ...)  (->* (presented? #:role symbol?) (...) semantics?)
```

Data idioms (`DATA-IDIOMS.md`): structs immutable and `#:transparent`; parts in a `treelist`; types and
presentations are registry entries, never module-level tables; no `racket/class` anywhere in this API.

## 13. What it replaces, and the issues

| Today (old core, frozen) | Becomes |
|--------------------------|---------|
| `rackmac/projection.rkt`: `text-projection<%>`, `list-projection<%>`, `note-projection-focus!`, `set-focused-object-reader!` | `gen:presentable`, `presented`, the subject built from Rally's semantics |
| `rackmac/panel.rkt` and `ui/panel-view.rkt`: `define-panel` with list, table, tree, form and document views | the Panels service (#894) drawing `define-presentation` views of presented values |
| `view-kinds.rkt`: `register-replace-kind!`, `register-widget-kind!`; clicks given the tab | `define-inline-presentation`; clicks run the type's default command on the presented value |
| `COMMAND-ARGS-DESIGN.md`'s spec forms and staged picker | arguments by presentation type (§8.2), declared in `KERNEL.md` |
| the text-first loop and its lens laws (`TEXT-FIRST-SURFACES-DESIGN.md` §2) | `text->value` and Edit as Text (§3.6, §7.5); `rackmac-lens` kept |

Nothing in this list is ported: the freeze (DECISIONS.md entry 2) means the new modules are written beside the old
ones and the old ones are deleted at the cut.

Issues this specification feeds: #879 (value conventions), #883 (commands and arguments), #894 (Panels service),
#844 (the surface test), rally #120 (semantics), rally #137 (rows), rally #127 (views as data), rally #141 (tests by
role and name), rally #43 (rich clipboard). Filed with it: #914 (the kernel modules for presentations and
presentation types, Core 1) and rally #145 (presents and text on virtual rows, select by key, Rally C1).

## 14. Decisions

1. **Edit as Text applies explicitly** (owner, 2026-12-21 15:49 UTC, decision card in the project thread "Write the
   presentations specification", answered "Apply explicitly"). Nothing changes until the person runs Apply or Save
   in the tab (§7.5). Rejected: applying after each pause in typing, because a half-typed name would rename a file
   and undo would fill with partial steps. Applying as you type may be added later per kind, as a new decision.

No decision is open.
