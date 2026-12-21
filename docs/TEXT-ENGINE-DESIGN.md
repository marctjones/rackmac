# A text engine of Rackmac's own: replacing `text%` as the document model

_Written 2026-12-12 from `main` at `c21817e`, after a conversation with the owner about what would do most for the
original vision (DESIGN.md §1: Emacs's architecture, a modern surface). This is a proposal for the owner to approve, not a
decision. Claims about the code were checked by reading and `grep` on that commit and are marked **(read)**; two facts
about Racket's own GUI library were checked in its source **(read, gui-lib)**. Nothing here was built, benchmarked or
run. Related: `DESIGN.md` §4 (the core data model planned in 2026) and §8 (rendering); `docs/PLATFORM-DESIGN.md` §10
(the document-provider interface this engine arrives through)._

_Since 2026-12-21 the model this document calls `rackmac-text/` is `rally/rally-text/`, in Rally's repository (rally #122)._

## 1. Why, and why not first

Every capability that would make Rackmac an editor in Emacs's class sits **below** the public API, in the text
engine. No amount of API work adds it while Racket's `text%` is the document:

- **Positions that survive edits.** `document.rkt`'s `anchor` records an edit version and is stale after any edit
  (`anchor-stale?`) **(read)**. Comments, bookmarks, redline anchors and "the link on line 40" all want positions
  that move with the text, which are Emacs's markers.
- **Decorations that leave the text alone.** Rackmac already emulates them, cleverly, in two ways (§2), and they hold
  up better than this document first said. **Run** (`tests/seam-test.rkt`, a real Formatted view with a canvas): a closed
  front-matter block's text is in `buffer-string`, an edit inside it applies, the fold stays closed and re-summarizes,
  and undo is clean, so Matters' finding M3 did not hold. Where they stop short: an edit inside a collapsed **section**
  opens that fold, each decoration redoes its own position tracking, and none of it is available to an extension.
- **Several cursors, several views of one document (splits), an undo tree.** Designed in DESIGN.md §4.2, §4.4 and §8,
  not built. `text%` has one selection and a linear undo.
- **Large files, and readers that do not block typing.** A snapshot that costs nothing to take would let the Library
  index, spell check and export read a document on another thread while the person types.

DESIGN.md §8 already decided this in 2026: `text%` "is deliberately *not* the buffer". The first iteration used it as a
shortcut, and the code has grown around it: `buffer%` **is** a `text%` (`class* text% (document<%>)` in `buffer.rkt`), and
across the 187 modules there are about 26 style changes, 24 position and line lookups,
16 mentions of the insert and delete callbacks (`buffer.rkt` itself augments four), snips in 10 files, and about 2,150
`send` calls in all; 25 places gate a feature on the document being a `text%` (`text-document?`,
`editable-text-document?`, `line-tools-document?`, `editable-code?`), and `commands.rkt` alone sends to a buffer 90 times
**(read; counted with `grep`, approximate)**.

So the order matters. **First a seam, then the engine.** If the app and its extensions keep calling `text%` methods, a
new engine means rewriting the app. If they call functions that never mention `text%`, the engine can change under them.
Phase 0 (§8) is that seam, and it is needed for extensions anyway (PLATFORM-DESIGN §9.2, M5).

## 2. What exists today, and what it teaches

Rackmac has already built the first version of most of these ideas on top of `text%`. The new engine should keep what
they got right.

| Idea | Today **(read)** | What it gets right | Where it stops |
|---|---|---|---|
| Positions are source offsets even with decorations | `source-snip<%>` (`doc-text.rkt`): a checkbox or fold snip's `get-text` is the source it stands for, and its count is the source's length | Save, copy, find, the parser and export all read the file's real text | Text inside a snip cannot be edited by position; the fold must open first (`md-fold.rkt`: only undo reaches inside) |
| Decorations drawn over the text | Spell check and find highlights listen to `buffer.rkt`'s `paint-document` hooks: "no style, character or undo step is ever added" | Decorations are not edits | Each feature redoes its own position tracking and invalidation |
| Changes outside undo | Folds, checkboxes and syntax coloring are applied outside undo, with the modified flag restored (`md-fold.rkt`, `highlight.rkt`) | Presentation never shows as an edit | Every module has to remember to do it |
| A model that owns the document | `.docx` and CSV: the codec attaches a model; the tab's `text%` holds derived text only (`document-view.rkt`) | The pattern for a second engine beside `text%` | Two sources of truth, kept in step by hand (`mirror-to-tab!`) |
| Pure, lawful projections | `rackmac-lens`: lens-law property tests shared by the app, `rackmac-docx` and Docling | The test method the new engine needs | — |

The lesson: the **ideas** are right, and each one is a workaround for something the engine should provide once.

## 3. Goals and non-goals

**Goals.** Positions that survive edits; decorations of four kinds that never change the text; several selections; several
views of one document; an undo tree; snapshots free to take and safe to read from any thread; files of 100 MB that open and
scroll smoothly; every edit path testable without a window; an extension API that never mentions the engine.

**Non-goals for this work.** Collaborative editing (the design keeps it possible, §4.2);
replacing the `.docx` view (it has its own model and an `NSTextView`; being macOS-only, it needs a cross-platform
replacement, now that Rackmac is fully cross-platform, owner 2026-12-19); changing anything a person sees
until Phase 3, and then only behind a setting.

## 4. The model: four layers, pure, no GUI, and the structure over them

Layers 1 to 4 are one library package, `rackmac-text/`, with no GUI dependency, beside `rackmac-markdown/` and
`rackmac-lens/`, and tested the same way.

### 4.1 Layer 1: text storage

A **balanced tree of immutable chunks**, each roughly 1 to 4 KB. Every node caches its length in characters, its number of
line breaks and its length in bytes, so finding offset _n_ or line _k_ is O(log n). An edit builds a new tree that shares every
untouched node with the old one, so **a snapshot is just the old root**.

- Chunks hold **UTF-8 bytes** with cached character counts, not Racket strings. A Racket string uses four bytes per
  character, so a 100 MB file held as strings needs about 400 MB.
- Offsets are **code points**, as `text%`'s are today, so saved positions, the Library index and tests keep their meaning. A
  grapheme layer sits on top for caret movement (emoji, combining marks); the checkbox snip's "count 3, grapheme 1" is that
  layer, done by hand today.
- Line endings are stored as the file has them; the existing `eol` local keeps its meaning.

```racket
(text-length t)            ; characters
(text-line-count t)
(text-ref-string t from to)
(text-offset->line t off)  (text-line->offset t line)
(text-replace t from to str) ; -> a new text; t is unchanged
```

**As built (Phase 1, `rackmac-text/rope.rkt`, 2026-12-13).** An AVL tree whose leaves are the chunks; joining two trees
costs the difference of their heights, so splitting at an offset and joining back are O(log n), and an edit is two splits
and two joins. Only the two chunks at the edit's edges are re-chunked with the new bytes (one more neighbour joins if the
run is still short), so a long run of typing never fragments the tree. Chunks hold at most 1,024 bytes by default and at
least half of that less 6 (`text-chunk-max` is a parameter; the tests run at 16 to 64 bytes so short strings split, merge
and rotate); a chunk never splits a UTF-8 sequence. **The benchmarks changed this section's "1 to 4 KB" to 1 KB** (§8,
Phase 1): a keystroke re-chunks the chunk it lands in, so typing costs grow with the chunk (3.0 µs at 512 bytes, 3.5 µs
at 1 KB, 4.9 µs at 2 KB, 8.1 µs at 4 KB, 14.3 µs at 8 KB at the end of 100 MB) while load time and memory do not change.
1 KB rather than 512 bytes: half the leaves and nodes for half a microsecond, both far inside a 16 ms budget. Lines are numbered from 1, as the seam numbers them. Only `\n` breaks a
line: a `\r\n` counts once and its line ends before the `\r`, so a pair split across two chunks cannot count twice; a lone
`\r` is kept but is not a break. Bytes that are not UTF-8 become U+FFFD as the file is read, chunk by chunk, or are refused
with `#:invalid 'error`. A file is built bottom-up from its bytes in one pass, never through a string of the whole file.
Nothing in a node is filled in lazily, so a snapshot read on another thread needs no lock.

### 4.2 Layer 2: change sets, the one primitive everything maps through

Every edit is a **change set**: a value saying, for the whole document, which ranges are kept and which are replaced with
what text. A change set can be

- **applied** to a text, giving the new text;
- **inverted** against the text it was applied to, giving the change that undoes it;
- **composed** with the next one, giving one change for both;
- **used to map a position**, with a side: does a position exactly where text was inserted end up before it or after it?

```racket
(changes-apply cs text)          ; -> text
(changes-invert cs text)         ; -> change set
(changes-compose a b)            ; -> change set
(changes-map-pos cs pos #:side 'before) ; -> pos
```

Everything in layer 3 and most of layer 4 is "map it through the change set":

- **Markers** are positions mapped through each change. Their side is Emacs's insertion type: a comment anchor's start
  stays before text typed at it, its end moves after.
- **Selections** are a list of ranges mapped through each change, so several cursors cost nothing extra.
- **Undo** is applying the inverse. An **undo tree** keeps the branches instead of discarding them.
- **Collaboration** later, if ever wanted, is the same mapping (operational transformation); nothing here needs to change for it.

This is the design's main departure from Emacs, which tracks edits four separate ways in C (markers, overlays, the undo
list and the change hooks). One value replaces all four.

**As built (`changes.rkt`).** A change set is a vector of sections over the old document, kept runs and replacements
(characters deleted, string inserted), in a canonical form: no empty section, and neighbouring runs or neighbouring
replacements merge, so equal change sets are `equal?`. Mapping is a deletion followed by an insertion at the same place:
a position at either edge of a replaced range or inside it goes to the start of the new text (`'before`) or its end
(`'after`). That is what the seam's markers do on `text%` today, which reports a replacement as a deletion and then an
insertion (`buffer-api.rkt`'s `map-position`). Compose walks the first set's output against the second's input.

**A correction to this section.** "One value replaces all four" holds for the text but not, exactly, for positions.
Composition is exact for applying and inverting (and so for undo), and associative; but no single change set can map
positions the way two changes in turn do at the edges of what both replace. `"abcd"` becomes `"aQcd"` either by deleting
`b` and then inserting `Q` at 1, or by inserting `Q` at 2 and then deleting `b`: both compose to "replace `b` with `Q`",
yet position 1 with side `'after` ends at 2 the first way and at 1 the second (`tests/changes-test.rkt` keeps the
example). The gap is wider than the ranges both changes replace: the canonical form merges replacements that touch, so
where one change's replacement meets the other's, the composition has one range and no boundary between them, and a
position at either one's edge goes to the merged range's start or end (the property test found such a case at the
first try, with a position the first change did not touch). What the tests check instead: mapping through a
composition equals mapping through each change in turn for every position off the composition's replaced ranges, and
inside one both land in the same range's new text. Keeping touching replacements as separate sections would narrow
the gap but not close it (the example above still holds), and would give up `equal?` change sets; the canonical form
was kept. So
everything that lives through edits (markers, selections, properties, decorations) maps through each transaction's change
in turn, and composition is used for the text and for grouping undo steps (the edges of a grouped typing step map as one
replacement when it is undone). Collaboration would also need a transform (rebasing one change over another), which is
not built.

### 4.3 Layer 3: properties and decorations

Two kinds, as in Emacs, because they answer different questions.

**Text properties** belong to the text: stored with it, copied and pasted with it, saved where the format can hold them.
Examples: this range was pasted from Word; this is a link to that note. An interval tree over the text, mapped through
each change.

**Decorations** belong to a view of the text: supplied by an extension, never saved, never copied, never in undo. A
decoration set is a sorted range set mapped through each change. Four kinds:

| Kind | What it does | Today's version **(read)** |
|---|---|---|
| `mark` | style a range: color, underline, background | spell check's wavy underline, find's match wash (paint hooks), syntax coloring (styles outside undo) |
| `replace` | show a range as something else, or nothing, **without touching the text** | fold snips, the front-matter summary line, the checkbox over `[ ]` |
| `widget` | put something at a position that takes no text | inline image previews |
| `line` | style a whole line, or mark it in a margin | Docling's block labels in the left margin |

With a `replace` decoration the text under a fold is ordinary text at ordinary positions by construction, so every
fold, not only the front-matter one that `md-front-matter.rkt` re-summarizes by hand, survives an edit to what it hides,
and an extension can add a fold of its own.

**As built (`rangeset.rkt`, `decorations.rkt`, `properties.rkt`).** Both kinds sit on one persistent interval tree: an AVL
tree ordered by start, each node caching the largest end below it and carrying a shift for its whole subtree. Mapping
through an edit shares every range wholly before it, moves every range wholly after it by adding to one node's shift,
and maps only the k ranges that meet it, so it costs O((k + 1) log n) per replaced range, not O(n) (20,000 marks map an
edit near the start without visiting them). The rules per kind: `mark` and `replace` map their start `'after` and their
end `'before`, so text typed at an edge is outside and text typed inside is inside (a fold survives an edit to what it
hides), and a range whose text is all deleted is dropped; a `widget` maps with its own side (`'before` by default, so an
image preview stays with the link it follows) and is dropped when it was strictly inside deleted text; a `line`
decoration is a position mapped `'before` and drawn on whichever line holds it, so deleting the break before its line
moves it onto the joined line. Text properties are kept beside the text in the state, not inside the chunks (a document
without them pays nothing); setting a key over a range replaces that key there, as `put-text-property` does; they map
like marks (not sticky); they copy (`property-set-slice`) and paste (`property-set-paste`).

### 4.4 Layer 4: state, transactions and how extensions take part

An `editor-state` is an immutable value:

```racket
(struct editor-state (text selections fields))   ; fields: extension name -> value
(apply-transaction state tr) ; -> editor-state
```

A **transaction** is a change set, an optional new selection, a list of **effects** (typed messages such as "fold this
range") and an annotation (typing, paste, undo, a command's name). Extensions take part in exactly four typed ways:

1. **State fields**: an extension adds a value to the state with an initial value and a pure update function
   `(old-value transaction new-state) -> new-value`. Fold state, spelling results and Matters' metadata are fields.
2. **Decoration providers**: a function from state to a decoration set, usually reading a field.
3. **Transaction filters**: a function that may change or refuse a transaction before it applies. Read-only regions,
   auto-pairing, "don't type inside a signed clause", and today's `typing-refusal`. This is Emacs's advice and
   `before-change-functions`, but composable, ordered and testable.
4. **Listeners**: run after a transaction commits; the only place side effects belong (save, the Library index, refresh
   a sidebar section). These map onto today's hooks.

Why this is better than Emacs's mutable buffers:

- **Every extension can be tested without a window.** Build a state, apply transactions, check the result. Property tests
  run random edit sequences against a plain-string oracle, the method `rackmac-lens` already uses.
- **Concurrency costs nothing.** The Library index's worker or the spell checker takes `(editor-state-text s)` and reads it
  on another thread while typing continues; nothing locks.
- **Ownership stays exact.** A field, provider, filter or listener is registered through `register-undo!` like everything
  else (`owner.rkt`), so unloading an extension removes it, and the state simply stops carrying its field.

**As built (`state.rkt`).** The state is `(text selection properties fields config)`: it carries its configuration (the
fields, providers, filters and listeners in force), as CodeMirror's does, so two documents may have different extensions
and `state-reconfigure` is how loading or unloading one works (a field that stays keeps its value, a new one starts from
its init, a removed one is gone). Fields update in the order given, each seeing the new state with the fields before it
updated. A filter returns the transaction, another one for the same state, or `#f` to refuse; `state-dispatch` runs the
filters, applies, then runs the listeners, logging a listener's error without undoing the commit. Effect types may carry
a map through a change set. Three annotations are built in: the user event (`'typing`, `'delete`, `'paste`, `'undo`...),
whether to add to history, and the time. Undo is an ordinary extension, `history-field`, over an immutable undo tree
(`history.rkt`): each node holds the change from its parent, its inverse and the selections before and after; Redo
follows the branch last left, or a named child; typing or deleting within 500 ms of the last (by the time annotation; with none, nothing joins) joins its step. The
selection is several ranges, sorted and merged, with a main one; a caret moves past typing at it, and a range does not
grow at its edges. §7's `define-state-field`, `define-decorations` and `add-transaction-filter!` are Phase 3's names over
these constructors, registered through `owner.rkt`.

### 4.5 Structure: the document's parse as a state field (proposed 2026-12-13)

_Written 2026-12-13 on `main` at `52f2d06`, after the owner asked whether the buffer should be pure text or more
structured, and asked for this write-up of the recommendation. A proposal when written; S2 is built since (its
"As built" note under Steps). Claims about the code were read on that commit **(read)**._

**The decision this records.** The text stays plain characters: the chunk tree of §4.1 holds exactly what the file
holds. A document's **structure** (headings, sections, lists, tables, code blocks, front matter) becomes a first-class,
incrementally maintained, immutable **state field** of §4.4, the one place every feature reads it from. The buffer does
not become a tree of blocks. Formats whose truth is not text (`.docx`, the CSV grid, Docling) stay document providers
with their own models (PLATFORM-DESIGN §10), and a rich view inside a text document (a table drawn as a table, a
checkbox) is a `replace` or `widget` decoration over a range of the text (§4.3; Wave F's spike), so what is saved is
still the text.

**The buffer knows no format.** Neither the text nor the field assumes Markdown or any other format: the field holds
whatever tree the tab's Language provides, and the engine only carries it, maps it and hands it out. Support for a
structured text format (Markdown, XHTML or XML, CSV and TSV, front matter, a code Language) is a **structure
provider** that a Language registers, added or removed like any extension. So a format can be supported well without
the core growing a case for it, and two formats never meet in the core.

Why plain text underneath:

- **The file is the document.** Markdown and plain-text notes save byte for byte, so diffs, search, the Assistant,
  version history and other apps all see exactly what Rackmac sees. A block tree makes saving a serialization, and
  "opened and saved without a change" a promise that has to be proved per format.
- **One way of editing.** Typing, several selections, undo, Find and the change sets every marker maps through
  (§4.2) work on characters. A tree-shaped document would need its own version of each, and a schema per format.
- **The tested core stays.** The chunk tree's numbers (§8, Phase 1) and the property tests against a plain-string
  oracle assume the text is a sequence of characters.

Why structure must be first-class anyway, and where this improves on Emacs's design: Emacs also keeps a buffer as text
plus properties, but its structure is never a value. Each feature recovers it for itself (font-lock's regular
expressions, a syntax cache, outline's own heading regexp), at its own time, with its own staleness. Here it is one
value in the state: computed once per transaction, carried in every snapshot, undone with the text, readable from any
thread, and testable without a window.

**What exists today (read).** Rackmac is halfway there, on `text%`:

- `rackmac-markdown/parser.rkt` is already incremental: a parser object per document runs the block phase in full on
  every reparse, memoizes each leaf's inline parse, and `parser-reparse!` returns a change report saying which
  characters may be styled differently. Its tests check reparse against a fresh parse.
- `md-style.rkt` keeps one such parser per Markdown buffer in the Formatted view and restyles only the report's
  regions. That parse, `markdown-parser-document`, is shared: `md-fold.rkt`, `md-checkbox.rkt`, `md-links.rkt`,
  `md-front-matter.rkt`, `md-strike.rkt`, `spell.rkt` and `md-doc.rkt` read it, and `headings.rkt` builds the
  Outline's headings from it through a per-Language provider and the `'headings-changed` hook.
- Where it stops: the parse belongs to the Formatted view's styling, not to the document. In the Source view it is
  stale or was never made, so features check `formatted?` first (18 uses under `rackmac/`) or, as `md-doc.rkt` does,
  compare the cached text with the buffer's and parse the whole document again. It is a mutable object beside the
  text, outside undo and snapshots, so the spell-check worker (#545) cannot read it, an engine tab has none, and
  `rackmac/api` exports nothing to query it. It is Markdown's alone; other Languages have only the headings provider.

**The design.**

1. **A structure provider per Language.** A Language (`define-mode`) may name a structure provider: the initial
   parse of a text, and an update from the old structure, the old text, the new text and the transaction's change
   set. Markdown's wraps `rackmac-markdown`'s parser. A Language with none gets paragraphs (blank-line blocks), so
   every text tab has a structure. A child Language inherits its parent's, as headings providers are found today.
   The first providers after Markdown, each its own small piece of work: CSV and TSV (records and fields, quoting
   included, so a cell's range in the text is known), XHTML and XML (elements and their ranges), and front matter as
   a child of Markdown's.
2. **The field.** `structure-field` is an ordinary state field whose value is immutable: the Language's tree, plus the
   change report of the last update (which ranges may now look different). Its update runs in `apply-transaction`
   with the other fields, so the structure in any state always describes that state's text: no `formatted?` checks,
   no staleness, the same parse in the Source and Formatted views, and Undo restores the tree with the text.
3. **Correct from any old state, not only the last one.** `parser-reparse!` today requires the edit to turn *the
   parser's last parsed text* into the new text, and raises otherwise. In the engine a transaction may apply to an
   older state (an undo branch, a speculative transaction, a second view). The provider's update therefore takes the
   old tree it is given, not the parser's memory of the last one. The inline memo stays a cache shared by all states
   of one document: it is keyed by content, so a hit is correct whichever state asks, and the only rule is that it is
   touched on one thread. A change set with several ranges (several selections) becomes one covering edit, from its
   first change's start to its last change's end, which the block pass handles as it handles one.
4. **Large documents.** The block phase runs over the whole document on every keystroke, which is fine for notes and
   not for a 100 MB file. Below a size threshold (to be measured, §8 Phase 1's file sizes) the field updates
   synchronously. Above it, the field keeps the last tree and the version it describes, the parse runs on a worker
   reading the snapshot (as spell check does, #545), and results are mapped forward through the edits made meanwhile.
   Readers ask for the structure and get it with the version it describes, so a caller that needs it exact for the
   current text says so and waits.
5. **One query interface.** `state-structure`, `structure-at` (the innermost node holding a position, then its parents),
   `structure-outline` (headings with level, span and plain text, the shape `headings.rkt` builds today),
   `structure-node-range` and an iteration over a node's children. Document providers (`.docx`, Docling) answer the
   same outline query through `document<%>`, so the Outline sidebar has one reader whatever the tab holds.
6. **Consumers move to the field**, each reading it instead of `markdown-parser-document`: the Outline, folds (a
   section's fold is a `replace` decoration over its node's range), styling (`mark` decorations for the change
   report's ranges), checkboxes, list continuation (`md-lists.rkt`), Promote/Demote and Move Section
   (`outline-structure.rkt`), links, front matter, and spell check, which skips code spans by asking the structure.
7. **Extensions.** `rackmac/api` exports the queries, read-only, and lets an extension's Language register a structure
   provider. An extension's decorations can then follow structure (highlight every defined term's section) without
   parsing anything itself.

**What this is not.** Not a block editor: the text stays the truth, and the structure is always derived from it, never
edited directly. A command that changes structure (Move Section, a table edit in a Markdown note) is still a change set
on the text, as `outline-structure.rkt` is today; the field then updates like any other.

**Steps.** Each behind the engine's setting, with tests run with it on and off.

- **S1, the parser (in `rackmac-markdown`).** A pure entry point: `(reparse old-document old-text new-text edit memo)`
  returning the new document and its change report, beside today's `parser-reparse!`, which keeps working for
  `text%` tabs. Property tests: reparse equals a fresh parse for random edit sequences, for edits applied to an
  older document than the last one, and for multi-range change sets collapsed to one edit. **Done when** those pass
  and the per-keystroke cost on the 300 KB benchmark note is no worse than `parser-reparse!`'s.
- **S2, the field (in `rackmac/text-engine/`).** `structure-field` and the provider registry, Markdown and paragraphs
  as the first two providers; the field installed on engine tabs by Language. **Done when** a state built,
  edited, undone and redone always carries the structure a fresh parse of its text gives (a property test), and a
  worker can read it from a snapshot.
  **As built (S2, #555; `rackmac/text-engine/structure.rkt`).** A provider is
  `(make-structure-provider name #:parse #:update #:root #:kind #:range #:children [#:outline] [#:make-memo])`:
  `parse` is `(memo text)`, `update` is `(memo old-tree old-text new-text change-set)` giving the tree and a
  `structure-report`; texts are ropes and the change set is the transaction's own (several ranges possible), so
  each provider decides whether to make a string. The report is provider-neutral, `(ranges structure-changed?
  detail)`: ranges in the new text, and `detail` the provider's own (Markdown's `change-report`). It describes
  one transaction, so a reader that skips states treats the change as total. `root`, `kind` (a symbol),
  `range` (`(from . to)`), `children` and `outline` (`structure-heading`: level, from, to, plain text) are pure
  reads of an immutable tree, so they are safe on a snapshot from any thread (only those: `equal?`, printing or
  `block-inlines` on a Markdown tree or its report's `detail` force lazy inlines, which write the memo); Markdown
  makes its outline in
  `update`, on the owning thread, because a heading's plain text forces its lazy inline parse, which writes to the
  memo. `make-memo` gives a cache per document: made when the field starts or the provider changes and shared by
  every later state of that lineage. The registry is keyed by Language (`register-structure-provider!`, undone
  with its extension, as headings providers are); `structure-provider-for` walks the Language's ancestors,
  taking at each a registry entry, then the Language's own `define-mode #:structure`, and gives paragraphs when
  none has one. The field (`structure-field`, D0's registry, priority 100) holds provider, memo, tree, the last
  report and the text it describes; it starts as paragraphs, since a field's init cannot know the tab, and
  `structure-install.rkt` switches an engine tab to its Language's provider on open, reload, Language change and a
  backup restored (`'buffer-modified-changed`) by an effect-only transaction: no undo step, and the tab stays
  unmodified. A provider registered or unloaded while tabs are open reaches a tab at its next such event. Switching
  to the provider a state already has changes nothing, so a change of Markdown's heading or date keywords, which
  S1 snapshots in the memo, needs a way to rebuild it when Markdown moves to the engine (Wave F). A transaction that changes no text
  keeps the tree, with an empty report. Readers use `state-structure`, `structure-root`,
  `structure-node-kind`/`-range`/`-children`, `structure-at` (innermost first; a caret just after a node's last
  character is in it) and `structure-outline`; S3 wraps these with contracts, and D5b's CSV/TSV provider is one
  more `make-structure-provider` registered for its Languages. Paragraphs rescan only a slice of the rope
  around the change. Measured per keystroke on the 300 KB note, on a full plain-text engine state
  (`tools/structure-bench.rkt`; two runs on a machine under load 18 to 35, so the figures are noisy): without the
  field 0.01 ms; paragraphs 0.04 to 0.24 ms; Markdown 12 to 30 ms, against 10 to 17 ms for S1's `reparse` alone
  and 12 to 15 ms for today's `parser-reparse!` in the same runs. Building the new string costs 0.5 ms; the rest of
  the gap is not yet explained (likely collection of the two 1.2 MB strings each keystroke) and should be measured
  again on a quiet machine. The cost is per transaction, so an edit group pays
  it for each edit on its pending state and once more for the group's transaction.
- **S3, the queries in `rackmac/api`.** The interface of item 5, with contracts, for both engines: on `text%` the
  queries read `markdown-parser-document` (parsing when it is stale), on the engine the field. **Done when**
  `extension-api-test` covers each query on both engines.
  **As built (S3, #559).** The exports and what each returns are in §7, "As built (S3)". `text-engine/structure.rkt`
  gained two exports for the `text%` side, `text-structure` (a structure no state holds, parsed from a text) and
  `markdown-document-structure` (one wrapping a document Markdown's parser already made), so both engines answer
  with the same `structure` value and the same queries. The outline of one Markdown note is tested equal on both
  engines by giving the engine's plain-text Language Markdown's provider from a test extension (Markdown itself does
  not open in the engine before Wave F).
- **S4, the first consumers.** The Outline and Move Section read the queries on both engines, and the `formatted?`
  checks they needed go. The rest of item 6 moves with Wave F (Markdown on the engine), which this makes smaller:
  each Markdown feature on the engine starts from the field instead of a parser of its own.
- **S5, large files.** The threshold measured, and the worker path of item 4, when a file above it is opened in an
  engine tab.

**Open questions for the owner.**

1. ~~Should a Language with no provider get paragraphs (proposed), or nothing?~~ **Decided 2026-12-13 (owner):
   paragraphs.** Every text tab has a structure.
2. ~~**CSV and TSV: one truth or two?**~~ **Decided 2026-12-13 (owner): "View over text."** The grid becomes a view
   over the tab's text and the CSV/TSV structure field; it keeps no model of its own, and `mirror-to-tab!` goes. The
   question as it was put: today the CSV grid is a document provider with its own model, kept in step
   with the tab's text (`mirror-to-tab!`, §2). With a CSV structure provider, the grid could instead be a view over
   the text: each cell edit a change set on the text, the grid redrawn from the field. That gives one source of
   truth, byte-for-byte saving of unchanged rows, and undo shared with the text view, at the cost of reworking the
   grid (Wave D's D5 moves it onto the exported provider names as it is). Keep the grid's own model, or move it onto
   the text and the field?
3. Code files' structure (functions, classes) today comes only from `headings.rkt`-style providers. Is a real parser
   per code Language wanted later, or is Rackmac's code support meant to stay light (PRODUCT.md: an office app, not an
   IDE)? Nothing in S1 to S5 depends on the answer.

## 5. Views: separate from state

A **view** shows one state. Several views may show one document, so **splits** are two views of one state, each with its
own scroll position, and optionally its own folds (a field keyed by view).

- **Layout**: a cache of laid-out lines keyed by (the line's text, width, font, the decorations that touch it). A change
  invalidates only the lines it touches; only visible lines are laid out and drawn, so a 100 MB file scrolls like a short one.
- **Input**: keys go through the existing keymaps (`keymap.rkt`, `input.rkt`), which already work against a canvas.
  Racket's Cocoa backend implements the text-input protocol in `window.rkt`, the base every canvas shares **(read,
  gui-lib)**, but minimally: `setMarkedText:` is treated as a dead key and its text saved, and
  `firstRectForCharacterRange:` places the candidate window. Composition text is not drawn inline. A custom view gets
  exactly what `text%` gets today; inline composition would be new work in either case.
- **Accessibility**: Racket's Cocoa canvases publish no accessibility tree (a `grep` of the backend for "accessib" finds
  only `font.rkt`; native AppKit controls such as buttons and list boxes publish their own). So today's `text%` editor gives
  VoiceOver nothing either. A new view loses nothing here and is the first chance to gain it. That is the main point in
  §6's choice.

### 5.1 The current view (D3, #552; design only, 2026-12-13)

Wave E's E2 puts two views of one document side by side. Then "the current buffer" can mean the document or the
view showing it. This section settles which, before E2 or any D-wave piece builds on a guess. Counts were taken on
`55e671e`. Each claim is marked **(read)** if checked in the code or **(not checked)** if not.

**What exists today.**
- `current-buffer` is a function over a mutable global (`editor.rkt:49`), not a Racket parameter. When nothing is
  open it falls back to a hidden placeholder tab. `set-current-buffer!` sets the global and runs
  `'current-buffer-changed` **(read)**.
- `current-document` already exists (`editor.rkt:59`): `(buffer-document (current-buffer))`. That is the
  `document<%>` a model attached to the tab (a `.docx`, a table, the engine's `engine-document%`), or the tab itself.
  It has 18 call sites in `rackmac/`, plus `(d)` in `commands.rkt` on 14 lines **(read)**.
- The engine's `shared-doc` (`view.rkt:45`) already keeps a list of views, each with its own scroll position. But
  **the selection lives in the shared `editor-state`**: `view.rkt:208` reads the main range from
  `(shared-doc-state doc)`. Two views today would share one caret. That contradicts E2's "each keeps its caret".
  This, not the name `current-buffer`, is the real ambiguity **(read)**.
- The seam (`buffer-api.rkt`) takes a tab and reads that tab's selection (`buffer-selection-start`, `insert-text`,
  `replace-selection!`, ...). With two views, "the tab's selection" has no single answer yet **(read)**.
- Naming: `engine-document%` has a method `current-view` (its one view; used by `spell-engine.rkt:201` and
  `ui/context-menu.rkt:59`), and `document-view<%>` is the interface a document's own view implements **(read)**.

**The callers, counted.** `grep -o "(current-buffer)"` over `rackmac/` finds 171 matches. Less the definition and
two comment lines, that leaves **168 call sites in 37 files**. The plan's "165" is the same grep's raw count on the commit that wrote the plan
(`c818cee`) **(read)**. Elsewhere, not included: `(t)` in `commands.rkt` (an alias, 44 calls on 43 lines), 134 calls in
36 test files, 8 in `docs/examples/`, and 49 calls of `set-current-buffer!` **(read)**.

Each site is classified by what it does with the tab it gets:
- **Document (D):** path, name, Language, modified, encoding, line endings, read-only reason, text, decorations,
  save and export.
- **View (V):** selection, caret, scroll, folds, key dispatch, printing.
- **Mixed (DV):** reads the view's selection, then edits the document at it. Most edit commands are mixed.
- **Focus (F):** which tab is in front: the tab strip, the title, "is this hook about the current tab?".
- **Mode:** a display mode that could be either the document's or the view's: Markdown's Source or Formatted,
  Docling's page or JSON, Word Wrap.

Function defaults (`[b (current-buffer)]`) are 54 of the 168. These are not choices made at a call site: the
function's meaning decides them, so they are classified with their function.

| Where | Sites | D | V or DV | F | Mode | How |
|---|---|---|---|---|---|---|
| `buffer-api.rkt` (the seam; all defaults) | 30 | 18 (path, length, substring, `replace-range!`, edit group, line arithmetic, marker, 5 decoration functions, `set-buffer-text!`) | 10 (4 selection readers and setters; `insert-text`, `replace-selection!`, `delete-selection!`, `move-caret!`, `goto-line!`, `buffer-selected-lines`) | 0 | 2 (word wrap) | (read) |
| `commands.rkt` via `(t)` | 44 | 18 (open, save, save as, copy path, reveal, reload, line endings, encoding, Language, Run, `runs-in-app?`) | 20 (Select Line, the line tools, word, line, page and document motion, Run Selection, Print) | 4 (close tab, close others, close to the right) | 2 (Word Wrap) | (read; attributed to the command each call is in, so helpers between commands may be misplaced) |
| `lang-docling.rkt` | 26 | 4 (`docling-shown?`, paged, marks, viewable) | 20 (split, merge, break, move, set type, list, page, check-conversion marks, layer, format) | 0 | 2 (JSON or page) | (read) |
| `md-format.rkt` | 11 | 3 (predicates) | 8 (each formats the selection) | 0 | 0 | (read) |
| `frame.rkt` | 10 | 1 (the toolbar's Language) | 1 (file drop at a position) | 8 (banner, tabs, title, show, hook filters) | 0 | (read) |
| `document-kind.rkt` | 10 | 10 (kind predicates) | 0 | 0 | 0 | (read: the call's line only) |
| `status-defaults.rkt` | 8 | 4 (prose, encoding, line endings, Language) | 3 (word count of the selection, line and column, "n selected") | 0 | 1 (Markdown view) | (read) |
| `library/sidebar.rkt` | 7 | 2 (Outline rows, Linked from) | 3 (jump to heading, follow the caret, key dispatch) | 2 (follow the current document) | 0 | (read) |
| `editor.rkt` | 6 | 2 (`buffer-string`, `buffer-modified?`) | 1 (`selection-string`) | 3 (close-tab fallback, `current-document`) | 0 | (read: the call's line only) |
| `spell.rkt` | 6 | 2 (`#:when`: checkable) | 4 (misspelling at the selection, learn, ignore) | 0 | 0 | (read: the call's line only) |
| `selection-tools.rkt` | 6 | 0 | 6 | 0 | 0 | (read: the call's line only) |
| `outline-structure.rkt` | 4 | 0 | 4 (promote, demote, move section at the caret) | 0 | 0 | (read) |
| 26 smaller files, 1 to 4 sites each (`commands.rkt`'s own site is `(t)`'s definition) | 44 | about 22 | about 15 (Markdown lists, tables and folds, Docling's caret, insert date, a few readers) | about 4 | 3 (Markdown view, Docling JSON) | (not checked line by line; a token scan of each enclosing form) |
| **Total, `rackmac/`** (plus `(t)`) | **212** | **about 86** | **about 95** | **about 21** | **about 10** | |

About half the sites want the view's selection, but they reach it in only two ways: through the seam's selection
functions, or by sending `text%` methods to a tab that is not in the engine. A grep outside `buffer-api.rkt`,
`buffer-caret.rkt` and `text-engine/` for `editor-state-selection`, `text-selection`, `get-state` and
`get-shared-doc` finds only **`lang-plain-text.rkt:82`** (`text-selection`), **`spell-engine.rkt:46,54`** (the
misspellings field and the shared document), and `ui/controls/field-model.rkt` (the one-line field's own state,
not a document). The same grep for `get-start-position`, `get-end-position` and `set-position` finds 40 files. All
of them are `text%` paths: `docling-view.rkt` 42 hits, `buffer.rkt` 22, `spell.rkt` 9, the `.docx` modules, the
Markdown modules. They are untouched while those tabs do not split (point 6) **(read: the grep)**. So the engine
work list for E2's step 2 is `lang-plain-text.rkt`, `spell-engine.rkt` (also `:201`) and `ui/context-menu.rkt:59`,
besides the seam and the view. The tests are mostly the F kind ("the front tab is now
`Agenda.md`"); a few read its selection (`lib-linked-tags`, `session`, `md-copy`, `menu-kinds`, `workflow`) **(read
from the grep's lines)**.

**Recommendation: one current view, set by focus; the current buffer and current document follow from it.**
1. **`current-view`**: a global, as `current-buffer` is today, not a Racket parameter. It holds the editor view
   last focused. Only focus sets it (a click in a view, keyboard focus moving into one, a tab switch focusing that
   tab's view).
   - Focus moving into the sidebar, the find bar, the palette or a dialog does **not** clear it. Jump to heading
     (`sidebar.rkt:388`) and the find bar's key dispatch (`find-bar.rkt:53`) depend on that **(read)**.
   - A parameter would be wrong here. Timers and queued callbacks (`spell-engine`, `external-change`, `session`
     listen on `'current-buffer-changed`) run outside the `parameterize` that set it and would see the default.
     A global answers the same on every thread, as today.
   - For tests and for "run this command against that view", add one wrapper,
     `(call-with-current-view v thunk)`, over a private parameter that `current-view` consults first. The global
     stays the default.
2. **`current-buffer` = the tab of `current-view`**, with today's placeholder fallback. **`current-document`
   stays `(buffer-document (current-buffer))`**. Both views of one document give the same tab and the same
   document, so every D site (about 86) is already right **without a change**. No new `current-document`
   parameter is needed: the function exists and means the right thing.
3. **Each tab has an active view**: the one of its views last focused (`buffer-active-view`). The seam's selection
   functions mean "this tab's active view". With the focused tab, that is the focused view. With a tab in the
   background, it is the view the person last used. The V and DV sites (about 95) are then right without a
   change too, because they read the selection only through the seam.
   - The exceptions are sites that send `text%` methods to the tab (`get-start-position`, `position-paragraph`):
     the Docling, `.docx` and older text% paths. These stay right because such tabs do not split (point 6).
4. **The shared state's selection is always the active view's.** The other views each keep their own copy.
   - Each inactive view maps its copy through every transaction. `doc-changed!` already receives `old new tr`,
     which carries the change set **(read)**.
   - When focus moves to another view of the same document, that view dispatches a selection-only transaction
     that puts its copy into the state. The view it left keeps the state's selection as its copy.
   - A selection-only transaction adds no undo step: `history-update` returns the old history when
     `transaction-doc-changed?` is false **(read, `state.rkt` about line 201)**.
   - So every transaction starts from the active view's selection. The history's selection-before and
     selection-after (`state.rkt:211-212`) are always that view's. A step can never record another pane's caret.
   - The seam, `engine-document%`'s `text-selection` and `state.rkt` need no change. The view needs one: it draws
     its own copy when inactive and the state's when active (`view.rkt:208` reads the state's today) **(read)**.
   - `engine-document%`'s method `current-view` becomes `active-view`, an internal rename that frees the word
     for the global. Its callers are `spell-engine.rkt:201` and `ui/context-menu.rkt:59` **(read: the grep)**.
5. **Hooks.**
   - `'current-buffer-changed` keeps its meaning: another tab became current. Moving between two views of one
     document does not run it.
   - A new public hook, `'current-view-changed (view)`, runs on every focus change between editor views. The status
     bar's line and column and the Outline's `follow-caret!` (which runs on `'status-changed`, `sidebar.rkt:620`)
     must refresh on it. The simplest way is to run `'status-changed` from it. `'current-buffer-changed` has 11
     `add-hook!` registrations and 2 `#:refresh-on` lists **(read: the grep)**. In `frame.rkt` and
     `library/sidebar.rkt`, none follows a caret except through `'status-changed` **(read)**. `spell-engine`,
     `external-change` and `session` were not opened **(not checked)**.
   - The document hooks (`text-changed`, `headings-changed`, `mode-changed`, `buffer-modified-changed`) stay keyed
     by tab. They run once per edit, not once per view.
   - The frame's filters `(eq? b (current-buffer))` stay right.
6. **What splits.** In E2, only a tab whose document is an `engine-document%`.
   - A `text%` tab, a `.docx`, a table and a Docling page show one view. Their selection is the `text%`'s or the
     model's, and one `text%` has one selection.
   - Today an engine tab is a plain-text file behind the engine setting (`lang-plain-text.rkt`). Code files join
     it with E1. Whether Markdown notes are on the engine by E2 is **(not checked)**.
   - On other tabs, the plan's View ▸ Split is disabled (the command's `#:when`), not refused with a message.
   - DESIGN.md §14 calls the result a "Pane" in the vocabulary table and the "Split panes" row.
   - DESIGN.md §8's "binary tree of splits" can grow from this. E2 needs only two panes of one document.

**What extensions see (`rackmac/api`).**
- Today they get `current-buffer`, `set-current-buffer!`, `buffer-document` and the seam's buffer-keyed functions
  **(read, `api.rkt:69`)**. All of these keep their meaning under points 2 and 3, so no extension changes.
- E2 adds two names: `current-view-changed` to the public hooks, and `call-with-current-view`. Following §7 ("never
  the renderer, and never a class"), extensions get no view object. Under the wrapper, a view is an opaque value an
  extension can compare with `eq?` and pass back, nothing more.
- `set-current-buffer!` focuses that tab's active view. It never creates a second pane.

**How things behave in a split.**
- **Commands** run against `current-view` and its tab. Cut, Copy and Paste act on the focused view's selection.
  Save, Close Tab and Language act on the document, so on both panes at once.
- **Undo** is the document's. There is one history, and Undo in either pane steps back the last change made in
  either. That is what Word's split window and Emacs do **(not checked)**.
  - Undo runs in the focused pane, which is the active view. The restored selection lands there, at the change
    that was undone, even if the other pane made it. The other pane maps its own copy through the inverse change.
  - `history.rkt` stays as it is (point 4) **(read: its nodes hold the selections before and after)**.
- **Typing** in one pane appears in the other on the next frame. That pane's caret and scroll stay where they were,
  mapped through the change, so its top line does not jump when text above it grows.
- **Folds** belong to each view. The engine's fold field (`view.rkt:182`) becomes keyed by view, as §5's first
  paragraph already allows: folding in one pane leaves the other open. Markdown's Collapse Section (`md-fold.rkt`) is
  `text%` snips, not this field **(read)**, so it is not part of E2.
- **Find** acts on the focused pane. Its matches are a document field (`find-marks.rkt`), so both panes show them.
  Where the current match is kept is **(not checked)**: E2 should make it the focused pane's.
- **The Outline** lists the document's headings, once. Its highlighted row follows the focused pane's caret. A click
  jumps in the focused pane, or in the tab's active view when focus is in the sidebar.
- **The status bar** shows the focused pane: line and column, "n selected". The word count is the document's.

**Migration order for E2.** Each step is merged and green before the next.
1. **`current-view` and `buffer-active-view`, with one view per tab.** `current-buffer` follows from the view.
   Add `call-with-current-view` and the `'current-view-changed` hook, which runs `'status-changed`. Nothing visible
   changes, and the full suite passes on the engine setting both on and off.
2. **Inactive views keep their own selection** (point 4): the swap on focus, the drawing, the rename to
   `active-view`, and `lang-plain-text.rkt:82`, `spell-engine.rkt` and `ui/context-menu.rkt:59` checked against
   it. Tests in `tests/text-engine-*` show two views of one `shared-doc`: an edit in one maps the other's caret;
   a focus swap adds no undo step; Undo lands in the pane where it was chosen.
3. **Folds keyed by view** (the engine's fold field only).
4. **`frame.rkt`: the second pane.** View ▸ Split and closing a pane. Focus sets `current-view`. The tab strip
   shows the document once. This is the step that must not run beside E4 (tabs).
5. **The display modes**, according to the owner's answer to question 2 below, and only once a tab that has one
   is on the engine. Markdown's Source or Formatted and Docling's JSON are on `text%` tabs today. Word Wrap
   (`buffer-api.rkt`'s 2 and `commands.rkt`'s 2) applies to engine tabs now.
6. **Tests and a gate.** A split test meets E2's done criterion (an edit in one pane shows in the other; each keeps
   its caret; closing one leaves the other). A grep gate in `tests/seam-test.rkt`: no module outside the seam and
   the view reads an engine document's selection directly.

**Questions only the owner can decide.**
1. **Decided (owner, 2026-12-13): undo across both panes.** ~~**Undo across panes.** One history per document, so Undo in either pane undoes the latest change in either (the
   recommendation; Word does this, **not checked**). Or should each pane undo only its own changes?~~
2. **Decided (owner, 2026-12-13): Source and Formatted per pane.** ~~**Display mode per pane or per document.** Can one pane show a note's Markdown Source while the other shows it
   Formatted (the classic use of a split; the recommendation)? Or does switching one switch both? The same question
   applies to a Docling page's JSON and to Word Wrap (the recommendation for Word Wrap: per document, since it is
   saved with the file's settings).~~ (Docling's JSON and Word Wrap were not asked: Word Wrap per document stays the
   recommendation until E2 settles it.)
3. **Two different documents side by side.** E2's done criterion is one document twice. Are two different
   documents in two panes (DESIGN.md §14's "drag a tab to an edge") in scope for E2, or later? The design above
   allows both. Only `frame.rkt`'s work differs.
4. **Which documents split.** Only notes and files in the new engine (the recommendation; `.docx`, tables, Docling
   pages and the older text% tabs show one pane, with View ▸ Split disabled). Or is splitting a `.docx` worth
   designing now?

## 6. The renderer

**Decided 2026-12-13** (the owner, 2026-12-13: "We definitely want to move to a skia base[d] rendere[r] instead of using native controls. the accessibility features are not wor[t]h it."; then, the same day, on drawing with `racket/draw` instead of Skia: "Yes, use racket/draw"). **Option (A): drawn by Rackmac with `racket/draw`**, as
DESIGN.md §8 planned. (B) is dropped, and with it the case for it below: VoiceOver and the native text services are not
worth keeping native controls for. Skia was considered the same day and set aside: it is a drawing library, not a
toolkit, so the controls are Rackmac's to write either way, and `racket/draw` (Cairo and Pango) already ships with Racket
on macOS, Windows and Linux. What this changes:

- **A drawing layer of Rackmac's own.** Controls and the text view draw through a thin interface (paths, fills, images,
  clipping, text layout and measurement), never `dc<%>` directly, so that Skia, or `racket/gui`'s GL canvas, can replace
  `racket/draw` under it without touching a control. The existing painted surfaces (status bar, Library lists,
  `bench-table%`) are the first to move onto it.

- **The spike** (Phase 2) is no longer (A) against (B). It is one `racket/draw` canvas, through the drawing layer, plain
  text, against criteria 1, 2, 4 and 6 below. If `racket/draw` misses 1 or 2 (it draws on the CPU), the next step is
  Skia behind the same layer, not a different design. Criterion 5 (VoiceOver) is dropped. Criterion 3 (input methods) stays a criterion, because it is typing, not
  accessibility: a Japanese or Chinese user cannot type without it. The gap is in `racket/gui`'s Cocoa event handling
  (§2), not in the drawing library, so no renderer choice fixes it; missing it means Phase 3 waits for it.
- **Skia, if it is ever needed.** The owner's earlier bindings are in `~/Documents/GitHub/skiaracket` (`racket-skia`,
  `skia-natipkgs`); on 2026-09-25 (the old UI design §5.1 (git history)) their binaries were macOS-arm64 and iOS only. Not re-checked.
- **Measured** (Phase 2, 2026-12-13; numbers and method in §8): `racket/draw` through the layer passes criteria 1 and 2
  on an Apple M5 at 2x, when the view draws only what changed: a scroll moves the last frame, an edit draws the rows it
  changed. Typing at the end of 100 MB: 6.5 to 14 ms. The exception is scrolling a page a frame through a wrapped
  5 MB line: 10 to 15 ms on a machine not otherwise busy, over budget in most frames while it was busy. Not measured: whether Pango measures text the same on
  other platforms.
- **Rebuilding what `text%` and AppKit give free** (§9) is now certain work, not a risk to weigh: clipboard formats,
  drag and drop, printing, input methods, and, outside the editor, every control the chrome would lose.
- **It reaches the chrome too** (owner, 2026-12-13, answering question 5: "Chrome too"): the window's chrome as well as the document surface: toolbar, tabs, sidebar, find row, status bar, banners and Rackmac's own dialogs (Settings, the palette). Not
  covered, because an app does not draw them: the macOS menu bar, and the system's Open and Save panels (assumed to stay
  the system's; not yet confirmed with the owner). This makes the custom controls a toolkit of Rackmac's own (buttons,
  text fields, lists, tabs, menus inside the window, focus and Tab order, hover, scrolling), built on the drawing layer.
  **The order** (owner, 2026-12-13: "After the spike"): the chrome moves once the Phase 2 spike has passed, so no
  control is rebuilt before `racket/draw` is known to be fast enough (§8, "The chrome").

The table below is kept as the reasoning that was weighed.

| | **(A)** A canvas drawn by Rackmac (`racket/draw`), as DESIGN.md §8 planned | **(B)** The Racket model drives TextKit 2 (`NSTextView`) through the FFI |
|---|---|---|
| Precedent in this repo | the status bar, the Library's painted lists, `bench-table%` | **the `.docx` view is an `NSTextView`** (`docx-view.rkt`) **(read)** |
| Input methods | via `window.rkt`, minimal: no inline composition **(read, gui-lib)** | native, inline composition included |
| VoiceOver | must be built through the FFI (an `NSAccessibility` text-area bridge) | native |
| Spell check, dictation, right-to-left text | must be built (spell check exists: `spell-mac.rkt`) | native |
| Decorations, folds, widgets, several cursors | full control | attachments and layout delegates; several cursors must be faked |
| Large files | virtualized by us | TextKit 2 lays out lazily; not measured |
| Windows and Linux | portable | macOS only, which rules it out as the main path: Rackmac is fully cross-platform (owner, 2026-12-19) |

For an audience of lawyers, (B)'s accessibility and text services weigh heavily; for "a better Emacs", (A)'s control does.
They need not exclude each other: (A) for code and plain text, (B) for prose, both over the same state.

**The spike** (Phase 2): plain text only, both renderers, against these **criteria, fixed before starting**:

1. A 100 MB file of short lines and a 5 MB file with one line: open in under 2 s, scroll without dropped frames on Apple silicon.
2. Typing latency under 16 ms at the end of the 100 MB file.
3. Japanese input through the system input method: marked text shows and commits.
4. Word wrap at the prose measure (`layout.rkt`'s `centered-inset`), and a `replace` decoration (a fold) the caret steps over.
5. VoiceOver reads the line under the caret: (B) out of the box; for (A), a timed estimate of the bridge.
6. Two views of one state, editing in one, the other following.

A renderer that misses 1 to 3 is dropped. If both pass, the owner chooses on 4 to 6 and §6's table.

**Result** (Phase 2, §8): with `racket/draw` alone, 2, 4 and 6 pass, and 1 passes on a machine not otherwise busy
except scrolling a page a frame through the wrapped 5 MB line, which drops frames under load (accepted by the owner, 2026-12-13: "Yes, accept it"; Skia is not tried now); 3 is
recorded, not passed (committed text arrives, composition is not shown inline: the gap in `racket/gui`, §2), and is
Phase 3 work, not a renderer choice.

## 7. The API extensions see

Extensions get functions over states, positions, change sets, markers and decorations, **never the renderer, and never a
class**. The current API's names (`buffer-string`, `insert-text`, `replace-selection!`, `goto-line!`) keep working on top.

```racket
(document-state [buf])                  ; the current editor-state
(dispatch! buf transaction)             ; apply it, through filters, then listeners
(replace-range! buf from to str)        ; one transaction, one undo step
(call-with-edit-group buf thunk)        ; several edits, one undo step
(make-marker buf pos #:side 'after)  (marker-position m)
(define-state-field name #:init init #:update update)
(define-decorations name provider)      ; state -> decoration set
(add-transaction-filter! name filter)
```

Phase 0 builds the subset of this that `text%` can honour (`replace-range!`, `call-with-edit-group`, the position and
line functions, and markers kept by the `after-insert`/`after-delete` overrides `buffer%` already has), so extensions can
start using the final names before the engine exists. What `text%` cannot honour (`replace` decorations over editable text,
several selections) arrives with Phase 3.

**As built (#547, Wave D's D1).** `rackmac/api` has `add-transaction-filter!`, `add-transaction-listener!` (and their
`remove-` forms), `register-state-field!` and `define-state-field`, `state-field-value`, `buffer-field-value` and
`set-buffer-field-value!`, with the readers a filter needs (`transaction-ranges`, `transaction-user-event`,
`transaction-map-position`, `state-substring`, `editor-state-length`, `text-engine-buffer?`); contracts in
`buffer-api.rkt`. `text-engine/ext-transactions.rkt` registers one filter, one listener and one field for every
plain-text state and consults a live registry, so what an extension adds applies to tabs already open and goes with it
on unload. Choices: a filter only lets an edit through or refuses it (`#f`, or a string the status bar shows); rewriting
waits until `doc-dispatch!` tells views and watchers the filtered transaction. Filters see a person's or a command's
edits, not Undo, Redo or a change kept out of undo. A filter, listener or field update that raises is reported in
Messages and skipped, never losing the keystroke; filters together, and listeners together, have a budget per
transaction (4 ms), and the slowest over it is named by its extension, at most once a minute. An edit group is filtered
as one edit at its end. **On `text%` tabs** none of this runs (their edits are text%'s, one insertion or deletion at a
time, with no states): the first edit to such a tab while any are registered says so once in Messages, and
`buffer-field-value` and `set-buffer-field-value!` raise. What `text%` honours is the `'text-edited` hook, for side
effects. The example is `docs/examples/protected-passages.rkt`.

**As built (#559, Wave D's S3): a document's structure.** `rackmac/api` exports the queries of §4.5 item 5 for tabs on
either engine; contracts in `buffer-api.rkt`. A tab's structure is the tree its Language's structure provider gives,
paragraphs when it has none; read-only, always derived from the text.

| Export | Returns |
|---|---|
| `(buffer-structure [buf])` | the tab's `structure?`, on either engine; refuses a tab whose document is a model's (a `.docx`, a grid) |
| `(state-structure state)` | the state's structure field (engine states only: a filter's or a listener's state); raises on a state without one |
| `(structure-provider-name st-or-provider)` | the provider's name: `'paragraphs`, `'markdown`, or an extension's |
| `(structure-length st)` | the length of the text the structure describes |
| `(structure-root st)` | the node of the whole text (kind `'document`) |
| `(structure-node-kind st node)` | a symbol. Paragraphs: `document` `paragraph`. Markdown: `document` `heading` `paragraph` `list` `list-item` `block-quote` `code-block` `html-block` `thematic-break` `link-reference-definition` `table` `table-cell` `front-matter` |
| `(structure-node-range st node)` | `(from . to)`, positions as `buffer-substring` counts them. A paragraph's range stops before its line break |
| `(structure-node-children st node)` | its child nodes in text order, inside its range; `'()` for a leaf |
| `(structure-at st pos)` | the nodes holding `pos`, innermost first, the root last (never empty); a position at a node's end is inside it when no sibling starts there; `pos` past the text is an error |
| `(structure-outline st)` | a list of `structure-heading` (`-level` 1.., `-from`, `-to`, `-text`: plain text, markup stripped), in order: the shape `headings.rkt` gives the Outline. Markdown's are its top-level headings; paragraphs have none |
| `(make-structure-provider name #:parse #:root #:kind #:range #:children [#:update] [#:outline])` | a `structure-provider?` over strings: `#:parse` (text) -> tree; `#:update` (old-tree old-text new-text ranges) -> tree, ranges as `transaction-ranges` gives them; without it every edit parses the whole text |
| `(register-structure-provider! lang provider)` | void; the provider of `lang` and its child Languages without their own |
| `(structure-provider-for lang)`, `paragraph-structure-provider`, `markdown-structure-provider` | the provider a Language gets, and the two built in (an extension may register Markdown's for its own Language) |

Nodes are the provider's own values: compare them by kind and range, not with `equal?`. **On an engine tab** the
structure is the state's field (S2), so it describes that state's text exactly, through Undo, and `root`, `kind`,
`range`, `children`, `outline` and `structure-at` are safe on another thread. **On a `text%` tab**, which has no
states, it is made when asked and kept until the text or the provider changes: Markdown's wraps the Formatted view's
parse (`markdown-parser-document`) when it matches the text, else parses again (the Source view, a tab never
formatted); other Languages parse with their provider. **Registration** applies to open engine tabs at once (they
switch with an effect-only transaction, no undo step) and to `text%` tabs at their next query; unloading the extension
puts the previous provider back the same way. A provider made with the API's `make-structure-provider` reports the
whole text as changed on every edit and pays a copy of the text per edit, so it suits notes, not files of many
megabytes; the built-in providers use S2's rope interface. Document providers answer the outline query since D5a (#560): `buffer-outline` gives any tab's
headings as `structure-heading`s, a text tab's from its structure and a provider's (`.docx`, an extension's) from
`document-view<%>`'s `document-outline`, positions in the document's `document-text`. A Docling page is a text tab whose headings its text
does not mark, so its Language sets the local `outline` ((tab) -> its `structure-heading`s, mapped from the Outline's
`docling-headings`), which `buffer-outline` asks first.

## 8. The plan

Each phase ends with something that works and is useful even if the next one never happens.

**Phase 0: the seam (medium to large; needed in any case).** The functions of §7 that `text%` can honour, in
`rackmac/api`, documented, with M5's list. Then two things across core, not only in the modules that send most often:
every text command goes through these functions (`commands.rkt` alone sends to a buffer 90 times), and the 25 gates that
test for a `text%` become **capability** checks (`(document-supports? doc 'line-tools)`), so a document from another
engine can say yes. Without both, a new engine's documents would lose Find, line tools and spell check. **Done when** a
conformance test edits, groups undo, maps a marker through edits and reads lines without one `send`, no gate in core
names a class, and Matters itself uses only these functions.

**Phase 0a, built 2026-12-12 on branch `phase0-seam`, merged into `main` 2026-12-13 (`ce1c5a1`)** (conformance test
`tests/seam-test.rkt`; full suite 1,890 tests passing on the branch tip, which is the merged tree):
- `rackmac/buffer-api.rkt`, exported from `rackmac/api`: `buffer-path`, `buffer-read-only-reason`, `buffer-length`,
  `buffer-substring`, `replace-range!` (one undo step; `#f` when the document refuses), `call-with-edit-group`,
  `buffer-selection`, `set-buffer-selection!`, lines numbered from 1, and `text-buffer?`. These are the first API exports
  under contracts.
- **Markers on `text%`**: `make-marker` with `#:side`, `marker-position`, `delete-marker!`, moved by the `text-edited` hook
  (never by a decoration swap), held weakly. Checked against a plain-string model over random edits.
- **The capability check**: `document-supports?` in `document.rkt`; `buffer%` says `text`; the four places that tested
  for the `text%` class now ask it, so every gate built on `text-document?` follows with no caller changed.
- **The hook table** (`rackmac/hook-names.rkt`, M7): all 47 hooks the core runs, with their arguments and whether
  extensions may rely on them; the test fails if a `run-hook` in `rackmac/` is missing from it.
- **Matters uses only the seam**: no `send` left in `rackmac/ext/matters.rkt`; its dead "front matter is folded" check
  is gone (M3 did not hold).

**Phase 0b, built 2026-12-13 (#532), merged into `main` 2026-12-13 (`49eaf09`):**
- **`commands.rkt`** edits through the seam: its line tools (comment, duplicate, delete, move, indent, outdent,
  newline), word and line motion, delete-by-word, Select Line and Select All, Word Wrap and the Help page no longer send
  a `text%` method. What it still sends is `buffer%`'s own file and tab API (`get-name`, `get-path`, `save-to!`,
  `set-mode!`, `local-ref`, `is-modified?`, `set-modified`, `rehighlight!`, `set-shown!`) and the `document<%>` methods
  of `(current-document)` (`undo`, `redo`, `cut`, `copy`, `paste`, `can-do-edit-operation?`), which a document from
  another engine implements too; plus `print`, which is the view's.
- **Seam functions added** (contracts in `rackmac/buffer-api.rkt`, tests in `tests/seam-test.rkt`): `insert-text`,
  `replace-selection!`, `delete-selection!`, `move-caret!`, `goto-line!`, `set-buffer-text!` (a read-only page of text
  the app writes), `buffer-word-wrap?`, `set-buffer-word-wrap!`, `buffer-line-text`, `buffer-selected-lines`,
  `buffer-selection-start`, `buffer-selection-end`. `insert-text`, `replace-selection!` and `goto-line!` moved out of
  `editor.rkt` into the seam.
- **Other core modules moved**, by count: `selection-tools.rkt`, `md-format.rkt`, `outline-structure.rkt`,
  `insert-date.rkt`, `paste-table.rkt`, `library/wiki-ui.rkt`, `library/drop-link.rkt`,
  `library/new-note.rkt`, `library/search-ui.rkt` and `library/linked-from.rkt` (the Library's second consumer, after
  Matters, now only on the seam).
- **Contracts on the rest of `rackmac/api`**: every plain function it exports (commands, hooks, buffers, messages,
  `eval-string`, settings read, panels, toolbar and status removal). Macros (`define-command`, `define-setting`,
  `bind-key!`, `define-panel`) and the keyword-heavy constructors (`add-toolbar-item!`, `register-panel!` and the like)
  keep their own argument checks.
- **No gate names a class.** Phase 0a left none that tests `text%`; the remaining feature probes are
  `object-method-arity-includes?` on a method name (a capability), and `is-a?` on a snip class inside the engine.
- **Left on `text%` on purpose**, because each is the engine or its view, not a command on a document: `buffer.rkt`
  itself; the renderers and decoration code (`docling-view.rkt`, `docling-edit.rkt`, `docling-table.rkt`, `md-fold.rkt`,
  `md-front-matter.rkt`, `md-checkbox.rkt`, `md-style.rkt`, `highlight.rkt`, `find-highlight.rkt`, `strike.rkt`, which
  place snips, styles and folds and go with the renderer in Phase 3); `spell.rkt` and `ui/find-bar.rkt` (they
  read and select by `text%` position with the view's help); `editor.rkt`'s tab bookkeeping; the model-owned documents' own tab shims (`docx-*.rkt`, `table-document.rkt`, `lang-*.rkt`). These move when
  their engine does (Phases 1 to 3).
- **Two small behaviour notes.** A selection whose end is before its start (Format commands on an empty selection)
  now becomes a caret at its start, where `text%` moved it to the end of the text. Opening a Library link in a document a model owns no
  longer sets a caret (it has no text position to put one at).

**Phase 0c, built 2026-12-13 (#533): Phase 0 is done.**
- **`buffer-selection-or-false`** (contract in `rackmac/buffer-api.rkt`, tests in `tests/seam-test.rkt`): the selection
  of ANY tab as `(cons start end)`, or `#f` for a tab whose document a model owns (a `.docx`, a CSV grid) or for a
  value that is not a buffer. Never an error, where `buffer-selection-start`, `-end` and `buffer-selection` refuse such a
  tab. It takes the buffer as a required argument (no default of `current-buffer`): it is defined in the new leaf module
  `rackmac/buffer-caret.rkt` (with `text-buffer?`, which `buffer-api.rkt` re-exports), because `buffer-api.rkt` requires
  `editor.rkt`, which reaches `recents.rkt` through `modes.rkt` and `md-view.rkt`; requiring `buffer-api.rkt` from
  `recents.rkt` is a load cycle.
- **Moved onto it:** `status-defaults.rkt` (the position, selected-count and Word Count segments), `library/recents.rkt`
  (the cursor recorded on save and close) and `library/sidebar.rkt` (the Outline following the caret). A model-owned tab
  reads as caret 0, no selection. They still send `text%` methods that are not the caret or selection (`document-text`,
  `position-paragraph`, `paragraph-start-position`, `get-mode`, `get-path`): reading text and lines of the tab's derived
  copy is Phase 3's seam work ("the readers of that derived text must read through the seam").
- **Why the first attempt (`40f51be`'s parent commits) failed:** it moved these segments onto `buffer-selection-start`,
  `-end` and `buffer-position->line`, which raise on a tab a model owns. `tests/menu-kinds-test.rkt` and
  `tests/window-render-test.rkt` draw the status bar over a `.docx` tab, so every redraw raised; the menu-kinds run
  timed out and the dark-mode `.docx` render failed. A function that answers `#f` instead of raising is what these
  readers need.
- **Phase 0's "done when" holds:** the conformance test edits, groups undo, maps a marker and reads lines through the
  seam; no gate in core names a class; Matters uses only the seam. What remains on `text%` is the "Left on `text%`" list
  above, which moves with Phases 3 and 4, not with Phase 0.

**Phase 1: `rackmac-text/`, the model (medium).** Layers 1 to 4 as a pure package: the chunk tree, change sets, markers,
decorations, the undo tree, states and transactions. **Done when** property tests pass (random edits against a string
oracle; apply then invert is the identity; mapping through a composition equals mapping through each change in turn) and
benchmarks against `text%` are written down for the files of §6. Useful on its own: the Library index and annotations
(`annotations.rkt`) can keep positions with markers instead of stale anchors.

**Phase 1, built 2026-12-13 on branch `claude/te-model-1-6c314f` (#534).** `rackmac-text/`, a package depending on
`base` only (build-deps `rackunit-lib`), tested by `raco test rackmac-text` and in CI beside `rackmac-lens`:
`rope.rkt` (layer 1), `changes.rkt` (layer 2), `markers.rkt` (markers and several selections), `history.rkt` (the undo
tree), `rangeset.rkt`, `decorations.rkt` and `properties.rkt` (layer 3), `state.rkt` (layer 4), all re-exported by
`main.rkt`; what each chose is under "As built" in §4. **Tests:** 40 test cases, about 6 s, most of them seeded property
runs (about 3,000 random edit sequences): random edits against a plain string, with chunks of 16 to 64 bytes and the
tree's invariants checked after every edit; apply then invert is the identity, and inverting twice gives the change back;
composition is exact for the text and associative; mapping against a character-id oracle that knows nothing of offsets
(a `'before` position goes just after the nearest surviving character on its left, an `'after` one just before the
nearest on its right); mapping through a composition equals mapping through each change off the composition's replaced
ranges (§4.2's correction says why not everywhere); markers, selections, decorations of all four kinds and properties
through random edit sequences against the same oracle; the undo tree against a tree of strings; and states with undo,
redo, markers and a decoration provider through random transactions.

**Benchmarks** (`racket rackmac-text/bench/bench.rkt`, which writes the files to a directory it is given; Apple silicon,
Racket 9.3 CS, one run each; `text%` bare, with no display and an undo history of 100; memory is the heap's growth after
loading, with `racket/gui` loaded beforehand; lookups are averages of 20,000 random ones; a keystroke is one character
inserted at the end, averaged over 2,000, "state" being a whole `editor-state` with the history extension):

| File | Engine | Load | Memory | Position → line | Line → position | Keystroke at the end (worst) |
|---|---|---|---|---|---|---|
| 100 MB, 2.3 million short lines | `text%` | 38.5 s | 1,930 MB | 2.4 µs | 2.4 µs | 6.2 µs (0.23 ms) |
| | chunk tree, 1 KB | 0.44 s | 106 MB | 2.0 µs | 1.7 µs | 3.5 µs (0.09 ms) |
| | editor-state, 1 KB | 0.44 s | 106 MB | 2.0 µs | 1.7 µs | 6.3 µs (0.11 ms) |
| 5 MB, one line (4.1 million characters) | `text%` | 0.22 s | 28 MB | 0.2 µs | 0.3 µs | **1,557 µs** (2.3 ms) |
| | chunk tree, 1 KB | 0.03 s | 5.7 MB | 2.4 µs | 0.01 µs | 3.0 µs (0.06 ms) |
| | editor-state, 1 KB | 0.03 s | 5.7 MB | 2.2 µs | 0.01 µs | 5.9 µs (0.08 ms) |
| 10 MB, short lines | `text%` | 3.9 s | 199 MB | 1.4 µs | 1.3 µs | 6.1 µs |
| | chunk tree, 1 KB | 0.04 s | 11.5 MB | 0.9 µs | 1.0 µs | 3.3 µs (0.08 ms) |

Chunk size, the chunk tree on the 100 MB file, keystroke: 512 bytes, 2.8 to 3.0 µs; 1 KB, 3.5 µs; 2 KB, 4.9 µs; 4 KB,
8.1 µs; 8 KB, 14.3 µs; load (0.44 to 0.5 s) and memory (106 to 112 MB, about 1.1 bytes per byte of file) the same at
every size. Lookups vary by about a third between runs (1.4 to 2.0 µs for position → line on the 100 MB file); every
figure here is from after the scan fix below. **What they changed:** the default chunk went from 2 KB to 1 KB (§4.1); and a first run's
lookups of 4 to 5 µs led to scanning chunks with fixnum-unsafe reads and to skipping the scan in an ASCII chunk, which
halved them. **What they say for Phase 2:** the model is not the bottleneck for §6's criteria 1 and 2 (load in well under
2 s; a keystroke in microseconds, against a 16 ms budget, where `text%` spends 1.6 ms on a long line and 38 s and 2 GB
opening 100 MB). Not measured: reading on another thread while typing; lookups through the line cache a renderer will
keep; anything drawn.

**Deferred:** the grapheme layer for caret movement (§4.1); a lone `\r` as a line break; mapping the undo history
through a change kept out of it, as CodeMirror rebases it (such a change clears the history now); the transform for
collaboration (§4.2); property changes in undo, and per-property stickiness; marker sets map O(m) per change (a tree of
relative offsets, as decorations use, when an extension needs tens of thousands); setting or removing a property
rebuilds the property set, O(n); and, as planned, nothing in `rackmac/` uses the package yet (Phase 3, and the markers
for the Library index and `annotations.rkt`).

**Phase 2: the renderer spike (medium).** §6 as decided on 2026-12-13: first the drawing layer (§6), with the surfaces
Rackmac already paints (status bar, Library lists, `bench-table%`) moved onto it and their golden images unchanged; then
one `racket/draw` canvas through it, plain text, against the fixed criteria. **Done when** the numbers are in this
document and criteria 1, 2, 4 and 6 pass, with Skia behind the layer if `racket/draw` alone cannot pass 1 and 2.

**Phase 2, built 2026-12-13 on branch `claude/te-draw-2-d6bb12` (#535).**

*The drawing layer*, `rackmac/ui/gfx.rkt`, requiring `racket/draw` only (never `racket/gui`). The whole interface a
backend implements:

| | |
|---|---|
| surfaces | `->gfx` (a surface, or a `dc<%>` made one: the one place a `dc<%>` enters), `canvas-gfx`, `image-gfx`, `measure-gfx` (text measured outside a paint), `gfx-backing-scale`, `gfx-size` |
| mode | `gfx-set-smoothing!`: `'aligned` (snap to device pixels), `'smoothed`, `'unsmoothed` |
| fills, strokes | `fill-rect!`, `fill-path!`; `stroke-line!`, `stroke-rect!`, `stroke-rounded-rect!` |
| paths | `make-path`, `path-move-to!`, `path-line-to!`, `path-curve-to!`, `path-close!`, `path-scale!` |
| images | `make-image`, `draw-image!` (the whole image or a rectangle of it) |
| clipping | `call-with-clip`, `call-with-translation` (both undone after their thunk, escapes included) |
| text | `text-extent`, `text-width`, `draw-text!`, `text-x-at`, `text-index-at` |

Every drawing call names its own color, width and font, so none depends on what an earlier call left set; the one state
is the smoothing mode, a property of the surface, as a canvas's antialiasing is. Colors are `color%` or names (what
`token` returns), fonts `font%` (what `ui-font` returns), images `bitmap%`: `racket/draw`'s descriptions, plain data
another backend reads, not replaces. A path is the layer's own value. Tested in `tests/gfx-test.rkt`.

*Moved onto it:* the status bar (`ui/status-bar.rkt`), the Library's painted lists (`ui/sidebar.rkt`: the filter row,
the section headers, `bench-list%`, the rule column; and the Outline, `ui/outline.rkt`, which shares their helpers), and
`bench-table%` (`ui/bench-table.rkt`); `ui/icons.rkt` builds its paths on the layer as well (`icon-path`).
`ui/panel-view.rkt`, which the issue named, paints nothing itself: its painted rows are `bench-table%`. Their drawing
functions take a surface or a `dc<%>`, so no test and no caller changed (`ui/find-bar.rkt` now names the font it
truncates in). No moved module sends a message to a `dc<%>`. **Unchanged pixels:** `tools/paint-snapshot.rkt` draws 104
cases of these surfaces (1x and 2x, light and dark: segments, hover, focus, truncation; rows, folders, wrapping,
selection, focus ring, scrolling; table cells, headers, Select All, the empty state) and hashes their device pixels;
before the move and after it, on this Mac, all 104 are identical (two runs before it agree with each other too). There
are no stored golden images to compare (`tests/ui-harness.rkt` says why: rasterization differs between machines), so
this is the check; it is there to rerun for the chrome. **Still on `dc<%>`**: for the chrome to move, the start screen
(`ui/start-screen.rkt`, 29 sends), `ui/icons.rkt`'s bitmaps, `ui/find-bar.rkt`'s count and the right-hand slot's rule
(`panels.rkt`); the PDF export's page footers (`pdf-export.rkt`, printing); and the document renderers that draw over
`text%` (`docling-*.rkt`, `md-fold.rkt`, `md-checkbox.rkt`, `strike.rkt`, `spell.rkt`, `find-highlight.rkt`,
`buffer.rkt`), which go with Phases 3 and 4.

*The spike*, `tools/text-view-spike/`: `layout.rkt` (rows, folds, the row index; pure, no GUI), `view.rkt` (`text-view%`,
a `canvas%`, and a shared document several views show), `bench.rkt` (the measurements below), `key-profile.rkt` (a
keystroke in stages, without a window), `blit-ab.rkt` (the paired comparison below), `ime-probe.rkt` (criterion 3); tested in `tests/text-view-spike-test.rkt`. Plain text in one font (15 px, `'swiss`), wrapped at the
prose measure or not. What Phase 3 can take from it:

- **No height map.** The scroll position is a row's start (an offset in the text) and the pixels of that row scrolled
  off. Scrolling steps a row at a time from there (`row-next`, `row-before`), so opening a 100 MB file lays out one
  screen of rows, and nothing needs the document's total height. A scroll bar will need an estimate (not built).
- **Rows laid out when drawn, one at a time,** from a position: greedy wrap at the last space, or within a word longer
  than the measure; unwrapped, measuring stops past the view's width. A run's width is the sum of its characters'
  widths, from a cache: exact, because `racket/draw` draws text with `combine? #f` as the sum of its characters
  (measured, and tested).
- **A row index** keeps, for each line, where its rows start, as far as they have been laid out, and is carried through
  each change (`row-index-map!`: a line before the change is kept, one after it shifted, the one holding it cut back
  to the rows before the change). Without it, a keystroke on the 5 MB line wrapped the line from its start: about 2 s.
  A random-edit test checks the carried index against a fresh one.
- **Folds are `replace` decorations** in a state field, mapped through changes by the model; the layout draws one as
  a placeholder and the caret steps over it.
- **The frame.** The view draws into an image at the display's scale, two rows taller than the view, and puts the image
  on the canvas. A scroll moves the last frame and draws only the rows that came into view; an edit or a caret move
  copies the last frame and draws only the rows whose content changed (a row's text, selection and caret, compared as
  values), and only those rows are put on the canvas; past 6 such rows (a keystroke that wraps onto a new last row
  scrolls every row up) the whole frame is drawn and put there in one call. Tests check that each such frame equals
  the frame drawn whole, pixel for pixel, at 1x and 2x; on screen, a window typed into this way captured the same as
  the window repainted whole (captured as Stage Manager's thumbnail of it, 190 by 204 pixels: see *How it was
  measured*).
- **Rows have 1.25 leading** (the text 1.25 times the font's height apart).

What `racket/draw` showed on the way (all on this Mac):

- **Text that a clip or the surface's edge cuts is drawn differently, even inside the clip,** so a frame built from
  clipped bands does not match the frame drawn whole. Hence whole rows, never under a clip, into an image taller
  than the view.
- **At 15 px the ink runs a few pixels below the font's extent,** into the next row without leading.
- **Copying the frame onto the canvas, not drawing it, is most of a frame at 2x.** In-process, without a window, a
  keystroke at the end of the 100 MB file costs about 2 ms (the transaction and the index 0.03 ms, bringing the caret
  into view 0.2 ms, the frame 1.9 ms); through the window it cost 8 to 10 ms while every frame copied the whole
  2200 by 1700 pixel image onto the canvas. Copying only the changed rows saves 3.5 to 4 ms (measured paired, below
  the table).
- **Drawing straight onto the canvas** (no image) was faster for short lines and slower for the long line (painting 60
  frames back to back: 2.2 against 5.1 ms a frame for the 100 MB file, 13.6 against 8.8 for the 5 MB line), and gives
  up moving the last frame. Racket's canvas draws into a backing layer flushed to the window, so how much of the
  drawing a call's time includes is not certain.
- **Text that mixes Latin and CJK goes through Pango's font fallback:** 0.1 to 0.4 ms a row once warm; 50 such rows 15
  ms (`combine? #f`), 450 ms with `combine? #t`. Not in the criteria's files, but in a Japanese document.
- **The frame time moves with the rest of the machine.** Three runs of one build, at a similar load average (4 to 6),
  differed by up to 2x; during the slower two, another app's renderer used 70% of a core and the WindowServer 20%.
  A frame's time includes its flush, which goes through the WindowServer. Paced at 60 Hz, frames also took longer
  than back to back (cause not established), so the paced figures below are the cautious ones. The back-to-back
  figures above came from a one-off script, not kept.

**How it was measured.** `racket tools/text-view-spike/bench.rkt DIR` (DIR: the files `rackmac-text/bench/bench.rkt gen`
writes, which it writes when missing): one 1100 by 800 window at a time, on an Apple M5 at backing scale 2.0, Racket 9.3
CS, driven by calling the view's methods (no keystroke goes through the system). *Open*: from the path to the first
paint flushed (read, build the state, make and show the window, lay out, draw). *Scroll*: 240 frames paced at 60 Hz,
each moving the view and repainting it with `refresh-now` (draw and flush); a frame is over when its work takes more
than 16.7 ms, and the report says how many of those held a garbage collection. *Typing*: 300 characters at the end of
the document, each through the view's key handler (transaction with undo history, layout, repaint, flush); not
included are the system delivering the key and the compositor showing the frame (at most one refresh). By the repo's
rule the window never takes the front (`no-front`); with Stage Manager on, as on this Mac, it shows as a thumbnail at
the side, so the drawing and flushing are measured but full-size compositing is not. `bench.rkt DIR front` lets the
window come to the front, for a run by the person at the Mac. `no-blit` draws every frame whole; `direct` draws
straight onto the canvas.

Each cell: the median frame / the slowest frame, in ms (frames over 16.7 ms, of 240 for a scroll, 300 for typing);
*open* and *jump* in ms. Four builds, each a step on the last: **A** moves the last frame on a scroll and draws the
whole frame after an edit; **B** draws only the rows an edit changed; **C** also puts only those rows on the canvas;
**D**, the one committed, draws the whole frame when more than 6 rows changed.
Scrolling moves the frame the same way in all four (B and C also work out every row's content, each frame, to compare
it with the next; no cost shows). Load average at each run's start (and end): A1 4.2 (3.8), A2 3.8 (4.4), A3 4.4 (5.7),
B1 2.2 (5.3), C1 7.8 (10.2), C2 10.2 (16.2), D1 27.1 (24.1).

| | A1 | A2 | A3 | B1 | C1 | C2 | D1 |
|---|---|---|---|---|---|---|---|
| **100 MB, short lines, wrapped at the prose measure** | | | | | | | |
| open (ms) | 428 | 672 | 679 | 412 | 681 | 768 | 887 |
| scroll down, 2 rows a frame | 4.21 / 15.57 (0) | 10.14 / 43.27 (1) | 7.27 / 25.29 (3) | 6.41 / 14.62 (0) | 9.7 / 26.65 (1) | 8.47 / 26.02 (2) | 12.37 / 29.63 (3) |
| scroll down, 10 rows a frame | 6.78 / 9.16 (0) | 7.4 / 11.28 (0) | 10.9 / 13.54 (0) | 4.48 / 5.13 (0) | 7.32 / 9.11 (0) | 11.77 / 15.28 (0) | 9 / 15.97 (0) |
| scroll down, a page a frame | 4.68 / 6.83 (0) | 10.53 / 14.12 (0) | 7.67 / 12.26 (0) | 4.62 / 5.06 (0) | 10 / 12.47 (0) | 11.72 / 13.74 (0) | 9.31 / 11.55 (0) |
| scroll up, a page a frame | 5.31 / 11.84 (0) | 8.25 / 9.95 (0) | 10.4 / 12.33 (0) | 7.11 / 8 (0) | 7.75 / 9.83 (0) | 9.56 / 15.7 (0) | 12.97 / 16.03 (0) |
| scroll up, 2 rows a frame | 6.61 / 8.57 (0) | 9.22 / 11.11 (0) | 6.96 / 11.96 (0) | 4.41 / 6.48 (0) | 9.45 / 11.91 (0) | 11.51 / 13.44 (0) | 12.48 / 15.74 (0) |
| jump to the end (ms) | 5.1 | 7.1 | 10.5 | 4.9 | 11.5 | 17.9 | 13.2 |
| typing at the end | 8.45 / 10.57 (0) | 12.21 / 15.02 (0) | 13.97 / 18.4 (5) | 8.25 / 10.57 (0) | 9.35 / 19.97 (3) | 10.71 / 21.56 (3) | 9.06 / 31.1 (5) |
| **100 MB, short lines, not wrapped** | | | | | | | |
| open (ms) | 370 | 444 | 627 | 379 | 579 | 654 | 762 |
| scroll down, 2 rows a frame | 4.61 / 20.59 (1) | 9.81 / 21.66 (2) | 7.09 / 26.67 (2) | 6.36 / 14.29 (0) | 7.33 / 22.06 (2) | 10.06 / 34.05 (1) | 12.36 / 33.65 (13) |
| scroll down, 10 rows a frame | 4.75 / 5.77 (0) | 6.66 / 8.15 (0) | 10.59 / 12.67 (0) | 4.59 / 5.35 (0) | 10.07 / 12.34 (0) | 10.8 / 13.17 (0) | 9.21 / 16.3 (0) |
| scroll down, a page a frame | 7.07 / 8.86 (0) | 10.09 / 11.75 (0) | 7.53 / 9.8 (0) | 4.74 / 5.54 (0) | 7.46 / 9.16 (0) | 8.4 / 10.75 (0) | 12.47 / 61.89 (8) |
| scroll up, a page a frame | 5.28 / 6.24 (0) | 7.82 / 14.58 (0) | 10.58 / 12.84 (0) | 6.79 / 9.38 (0) | 11.97 / 14.64 (0) | 12.12 / 14.48 (0) | 13.35 / 62.22 (32) |
| scroll up, 2 rows a frame | 4.39 / 6.13 (0) | 10.79 / 14.87 (0) | 7.1 / 8.43 (0) | 4.5 / 5.23 (0) | 7.45 / 9.02 (0) | 11.98 / 15.23 (0) | 12.78 / 33.9 (13) |
| jump to the end (ms) | 7 | 7.9 | 10.3 | 5.5 | 16.1 | 18.2 | 13.9 |
| typing at the end | 6.46 / 8.22 (0) | 14.31 / 21.29 (13) | 13.2 / 16.31 (0) | 8.01 / 8.84 (0) | 9.46 / 12.55 (0) | 8.29 / 14.93 (0) | 8.69 / 17.83 (1) |
| **5 MB, one line, wrapped at the prose measure** | | | | | | | |
| open (ms) | 102 | 167 | 165 | 84 | 164 | 180 | 200 |
| scroll down, 2 rows a frame | 5.01 / 8.49 (0) | 7.24 / 23.61 (1) | 7.94 / 13.39 (0) | 4.79 / 22.48 (1) | 8.55 / 23.48 (2) | 11.59 / 29.54 (1) | 11.08 / 52.75 (39) |
| scroll down, 10 rows a frame | 6.01 / 9.73 (0) | 11.4 / 13.26 (0) | 11.23 / 13.15 (0) | 5.51 / 5.9 (0) | 12.37 / 15.82 (0) | 13.32 / 15.92 (0) | 12.73 / 35.87 (41) |
| scroll down, a page a frame | 11.78 / 13.46 (0) | 10.05 / 16.87 (1) | 15.33 / 17.17 (12) | 10.26 / 11.03 (0) | 17.33 / 21.74 (167) | 19.72 / 25.64 (237) | 21.43 / 29.88 (240) |
| scroll up, a page a frame | 10.85 / 142.31 (1) | 12.05 / 149.07 (1) | 13.31 / 182.44 (4) | 10.96 / 127.88 (1) | 16.82 / 232.54 (134) | 19.16 / 257.26 (234) | 20.36 / 237.04 (238) |
| scroll up, 2 rows a frame | 4.67 / 5.36 (0) | 4.96 / 5.5 (0) | 6.53 / 9.61 (0) | 5.43 / 6.02 (0) | 8.44 / 10.26 (0) | 12.15 / 14.59 (0) | 9.46 / 16.44 (0) |
| jump to the end (ms) | 343.3 | 397.3 | 493.1 | 374.8 | 586.9 | 653.3 | 687.8 |
| typing at the end | 8.57 / 9.99 (0) | 13.07 / 18.18 (6) | 12.69 / 19.99 (36) | 6.06 / 12.23 (0) | 7.6 / 24.68 (4) | 8.62 / 28.64 (4) | 6.93 / 28.13 (4) |
| **5 MB, one line, not wrapped** | | | | | | | |
| open (ms) | 112 | 120 | 148 | 116 | 133 | 186 | 184 |
| scroll down, 2 rows a frame | 4.14 / 5.34 (0) | 7.58 / 18.52 (2) | 8.32 / 20.81 (1) | 4.77 / 16.6 (0) | 9.36 / 19.9 (2) | 10.52 / 28.24 (1) | 11.22 / 23.89 (1) |
| scroll down, 10 rows a frame | 4.18 / 4.63 (0) | 3.97 / 5.33 (0) | 5.78 / 6.36 (0) | 6.78 / 10.54 (0) | 6.54 / 7.76 (0) | 7.48 / 12.42 (0) | 7.39 / 15.72 (0) |
| scroll down, a page a frame | 6.65 / 8.29 (0) | 3.86 / 4.65 (0) | 8.18 / 10.04 (0) | 4.8 / 5.25 (0) | 9.09 / 11.09 (0) | 7.62 / 17.17 (1) | 10.55 / 12.98 (0) |
| scroll up, a page a frame | 4.45 / 5.1 (0) | 5.58 / 6.86 (0) | 5.42 / 6.61 (0) | 4.8 / 8.15 (0) | 6.74 / 7.74 (0) | 10.09 / 11.56 (0) | 10.65 / 14.55 (0) |
| scroll up, 2 rows a frame | 4.39 / 5.69 (0) | 4.29 / 5.49 (0) | 5.18 / 8.11 (0) | 6.85 / 7.9 (0) | 10.02 / 11.44 (0) | 7.21 / 17.49 (3) | 7.42 / 9.25 (0) |
| jump to the end (ms) | 4.5 | 2.4 | 5.8 | 5.3 | 4.1 | 7.6 | 8.8 |
| typing at the end | 5.2 / 7.26 (0) | 3.76 / 5.62 (0) | 5.12 / 6.24 (0) | 6.69 / 7.94 (0) | 3.61 / 4.33 (0) | 3.96 / 4.78 (0) | 3.8 / 5.85 (0) |
| **100 MB, short lines, two views of one state** | | | | | | | |
| typing in one | 7.47 / 15.18 (0) | 8.75 / 45.03 (1) | 9.8 / 14.01 (0) | 7.31 / 14.25 (0) | 9.46 / 48.96 (6) | 6.2 / 47.64 (6) | 6.32 / 91.38 (3) |

C1, C2 and D1 ran while other programs kept the machine busy (ten Python processes, Ghostscript, another app's
renderer; load average 8 to 27), so they are not comparable with the rest; **the committed build (D) was only measured
under that load**, the machine not becoming quiet again that day. In C1 and C2 the keystrokes over budget at the prose
measure (3 and 4 in each) were the ones that wrap onto a new last row, which scrolls every row: C put about 45 rows on
the canvas one by one; D draws and puts the whole frame, as A did for every keystroke (D1, at load 27: of the
keystrokes over budget, 3 of 5 and 4 of 4 were such whole frames). **What C's change is worth**, measured paired (one
window, typing at the end of the file in alternating blocks of 50 keystrokes, 300 each way, load average about 27):
the 100 MB file 8.3 ms median (p95 23.8) with only the changed rows put on the canvas, against 11.8 (p95 18.7) with the
whole frame; the 5 MB line 8.5 (9.5) against 12.3 (13.8). Two views of one state: typing in one, both repainted, the
other showing the text in every run. Drawing every frame whole (`no-blit`, build A, load 5.7 to 4.5): the 5 MB line
wrapped, 2 rows a frame, 12.7 ms median against 4.8 to 8.0 for A and B; on the 100 MB file no difference outside the
noise. The earliest version of the spike, drawing straight onto the canvas with no row index, typed at 11 to 13 ms on
the 100 MB file and took about 2 s a keystroke on the 5 MB line wrapped.

**Against §6's criteria:**

1. **Pass on a machine not otherwise busy, except one case, accepted by the owner** (2026-12-13: "Yes, accept it": the
   edge case does not justify Skia; `racket/draw` stays the backend, and the case is to watch, not to fix now). Open: the 100 MB file in
   0.37 to 0.77 s, the 5 MB line in 0.08 to 0.19 s, the window and first paint included (0.89 and 0.20 s for D1, at
   load 27). Scrolling (the same code in A to D): in the quietest runs (A1, B1), every speed has a median frame of 4
   to 12 ms and at most 1 frame of 240 over budget: a single frame, or the first scroll up from the middle of the 5
   MB line, which wraps the line's beginning once (130 to 260 ms in every run). The case to watch is the 5 MB line
   wrapped scrolled a page a frame (a screen of full rows drawn each frame, the most text a frame holds: about 3,500
   characters): 10 to 15 ms median at moderate load, with 12 frames of 240 over in A3, and over budget in most frames
   (17 to 21 ms median) while the machine was busy (C1, C2, D1; in D1 the slower speeds of that line dropped frames
   too, 39 to 41 of 240). Its cost is drawing that much text on the processor; whether Skia would draw it faster is
   not measured. All of this is for a view 1100 by 800 (about 33 rows): a taller or wider window draws more text in
   that case, in proportion.
2. **Pass.** Typing at the end of the 100 MB file: a median of 6.5 to 14 ms in every run, 8.3 to 10.7 for builds C
   and D under heavy load; at most 5 of 300 keystrokes over budget except A2 (13, unwrapped). The model and the
   layout take about 0.2 ms of it, the frame drawn in an image about 2 ms; the rest is putting it on the window.
3. **Recorded, not passed: committed text works, composition is not shown inline.** `ime-probe.rkt` calls on the
   canvas's view, in-process, what an input method calls: `setMarkedText:` ("にほんご") is accepted and reported
   (`hasMarkedText`), but the composition never reaches the view: `racket/gui` treats it as a dead key and shows it
   in a floating panel of its own (`mred/private/wx/cocoa/window.rkt`); `insertText:` ("日本語") arrives as characters
   and the document becomes "契約書: 日本語". By reading the same file, the candidate window is placed at the view's
   corner, not at the caret (`firstRectForCharacterRange:` returns the view's origin). Not tried: a person typing with
   the Japanese input method. The gap is in `racket/gui`, as §6 said; inline composition needs the canvas's view to
   answer the input method itself (marked text drawn by the view, the caret's rectangle reported), which Phase 3 must
   build before Japanese users can type in it.
4. **Pass** (tests): rows wrap at the prose measure with `centered-inset`'s inset; a fold is drawn as a placeholder,
   the caret steps over it both ways, and it maps through edits.
5. Dropped (§6).
6. **Pass** (tests and the benchmark): two views of one state, an edit in either followed by the other, each keeping
   its own scroll position.

**Deferred** (to Phase 3 unless said): a horizontal scroll when unwrapped (the caret past the view's width is not shown);
selecting with the mouse, the clipboard, undo keys; inline composition (criterion 3); the view is not told when the
appearance changes (its next frame is drawn whole, in the new colors); one-time costs: jumping to the end of the 5 MB line wrapped lays out
the whole line (0.34 to 0.65 s), and the first scroll up from the middle of it wraps the line's beginning (130 to 260 ms)
(a background layout pass would hide both); mixed Latin and CJK rows; the two frame images (about 2200 by 1700 pixels
each at 2x, 15 MB each); collections of 10 to 110 ms over a run, spread over frames (a few frames over budget held
one); `row-index-map!` visits every line laid out so far (O(lines) a change; 0.03 ms after 12,000); and a run with the
window in front at full size (`front`), which only the owner can make.

**The chrome (large; starts after Phase 2 passes, owner 2026-12-13).** Rackmac's own controls on the drawing layer
(buttons, text fields, lists, tabs, in-window menus, focus and Tab order, hover, scrolling), then the window's chrome
rebuilt on them: toolbar, tabs, sidebar, find row, status bar, banners, Settings and the palette. The macOS menu bar
and the system's Open and Save panels stay the system's. It can run alongside Phase 3; its text fields should use the
new engine's state once Phase 3 exists. **Done when** no `racket/gui` control is left in the window apart from the
canvases, the layout panels, the menu bar, right-click menus, alert boxes and the system panels, and the menu and window
golden tests pass.

*What is reused and what is drawn* (owner, 2026-12-13: "Yes, record it"). `racket/gui`'s controls (`button%`,
`text-field%`, `choice%`, `list-box%`, `check-box%`, `tab-panel%`, `message%`) wrap the platform's native controls
(`NSButton`, `NSTextField`…), so they are the part that goes. On 2026-12-13 they were used in: `message%` 12 files,
`button%` 10, `list-box%` 7, `text-field%` 6, `choice%` 4, `check-box%` 4, `tab-panel%` 1. Those seven kinds are
Rackmac's to draw: label, button, list (from `bench-table%` and the Library lists), one-line text field (the new
engine's view in single-line mode, once Phase 3 exists), pop-up chooser, checkbox, tabs.
- **Reused as they are:** windows and dialogs (`frame%`, `dialog%`), the layout panels, `canvas%`, mouse and keyboard
  events, focus, timers; the menu bar (`menu-bar%`), the Open and Save panels (`get-file`, `put-file`), the clipboard,
  files dropped on the window, printing (`printer-dc%`).
- **Kept native:** right-click menus (`popup-menu%`, 5 files) and alert boxes (`message-box`, 6 files). They float over
  the window rather than belonging to the chrome.
- **How a control is built:** a `canvas%` subclass drawing through the drawing layer, placed in ordinary `racket/gui`
  panels, as `bench-table%` and the status bar are today. Racket keeps layout, focus and event delivery; Rackmac writes
  the drawing and the behaviour. One canvas for the whole window was rejected: it would need a layout engine and
  hit-testing of Rackmac's own. The cost is Tab-key movement: `racket/gui` moves focus between canvases only partly,
  so a Tab order is Rackmac's to write.
- **Nothing to borrow:** no mature library of self-drawn Racket controls was known on 2026-12-13; GUI Easy wraps the
  same native controls.

**The chrome, step 1, built 2026-12-13 on branch `claude/chrome-1-cf3fb2` (#536): the controls, and Settings on them.**

*What was built*, in `rackmac/ui/controls/` (re-exported by `main.rkt`): `control.rkt` (the base class, `control%`,
and the Tab order), `look.rkt` (the shared font, metrics, state and parts), `simple.rkt` (label, button, checkbox,
pop-up chooser), `text-field.rkt` with `field-model.rkt` (the one-line field on a `rackmac-text` editor state),
`list.rkt` (list and tabs), `group.rkt` (a titled group of rows). Each control is a `canvas%` subclass drawing only
through `gfx.rkt`, which gained one function, `fill-rounded-rect!` (appended with its own `provide`). Each control's
drawing is also a pure function of a surface, a size and a state (`draw-button`, `draw-checkbox`…), so tests render
any state at 1x and 2x, light and dark, and `tools/controls-sheet.rkt` draws all of them in every state into one
image for a person to look at. The app package now depends on `rackmac-text` (`rackmac/text-lib.rkt` finds it as
`docx-lib.rkt` finds `rackmac-docx`; the build, CI and DEVELOPMENT.md install it).

*The control API.* Methods keep `racket/gui`'s names for the same things, and callbacks its shape and event types, so a
surface moving off a native control changes the class it makes and little else:

| Control | Replaces | Init | Methods | Callback events |
|---|---|---|---|---|
| `label-control%` | `message%` | `label`, `font`, `role` (`'text`, or `'text-2` for quiet text) | `get-label`, `set-label` | none; takes no focus |
| `button-control%` | `button%` | `label`, `default?` (Return presses it; drawn in the accent) | `get-label`, `set-label`, `press!` | `'button` |
| `checkbox-control%` | `check-box%` | `label`, `value` | `get-value`, `set-value` (quiet) | `'check-box` |
| `chooser-control%` | `choice%` | `label` (drawn left of the box, or `#f`), `choices`, `selection` | `get-selection`, `set-selection` (quiet), `get-string-selection`, `get-number`, `get-string`, `find-string`, `set-choices!` | `'choice` |
| `text-field-control%` | `text-field%` | `label`, `init-value` | `get-value`, `set-value` (quiet; undo starts afresh), `get-editor-state` | `'text-field` on each change, `'text-field-enter` on Return |
| `list-control%` | `list-box%` (one column, one selection) | `choices`, `selection`, `empty` (text when there are no rows) | `get-selection`, `set-selection` (quiet; scrolls to it), `get-string-selection`, `get-number`, `get-string`, `set`, `append`, `clear`, `get-top-row` | `'list-box`, `'list-box-dclick` (Return, a double click) |
| `tabs-control%` | `tab-panel%`'s row of tabs | `choices`, `selection` | `get-selection`, `set-selection`, `get-number`, `get-item-label`, `set`, `append` | `'tab-panel` |
| `group-panel%` | `group-box-panel%` | `label` | `get-label` | a `vertical-panel%` with a bold title first; a layout panel, not a control |

Every control also answers `command` (a `control-event%` replayed to its callback, as `racket/gui`'s do), `enable` and
`is-enabled?` (disabled draws in `text-disabled` and takes no events), and `focusable?`. A new control subclasses
`control%` and supplies `draw-control` (paint on a surface in a state: `cstate` of hover, pressed, focused, enabled),
and as needed `hit?` (which points a click belongs to), `press!` (what a click or Space does), `handle-key` and
`handle-mouse` (events it uses itself first), calling `fire!` to run its callback.

*What was decided on the way:*

- **Keys are the controls' own.** A `canvas%` whose tab focus is off (the default) is sent every key, Tab and Return
  included: gui-lib's `wxcanvas.rkt` answers `handles-key-code` with #t, so the window's own traversal
  (`wxtop.rkt`'s `handle-traverse-key`) never sees them. So `control%` handles them: **Tab and Shift-Tab** move through
  the window's controls in tree order, depth first, skipping any not shown, not enabled or not taking focus
  (`focus-order`), or through an order the window was given (`set-focus-order!`), wrapping at the ends; the control
  reached is sent `on-tab-in` (a text field selects its text). **Return** presses the window's default button (a text
  field takes Return itself, as `text-field%` with a callback does); **Escape** closes a dialog, asking `can-close?`;
  **Space** presses a button or checkbox and opens a chooser. `focus-mover` is a parameter, so tests, whose windows
  are never shown, see where focus would go. The names are `focus-order` and `set-focus-order!` because `editor.rkt`
  already has a `set-tab-order!`, for the document tabs.
- **Transparent canvases on the window's own ground.** `racket/gui` cannot color a panel, and the window's ground
  follows the app's appearance (`appearance.rkt` sets `NSApplication`'s), so each control's canvas is `'transparent`
  and paints only its shapes; nothing draws a patch of another grey around a control. Boxes (fields, choosers,
  buttons) fill themselves with `surface`.
- **The look**, from the design system (`layout.rkt`'s radii and focus width; `tokens.rkt`'s roles): 22 px boxes
  (macOS's regular size), 1 px outlines (`stroke`; `text-2` on hover), `radius-md` buttons and `radius-sm` inputs,
  the default button filled with the accent (its text `surface`: 4.6:1 light, 5.9:1 dark), a checked box filled with
  the accent, keyboard focus a 2 px accent ring one pixel outside the box (a list's just inside its edge, as the
  Library's), selection `selection`, hover `line-highlight`. Each canvas is its box plus `focus-margin` (3 px) on
  every side, so the ring is never cut.
- **The two `racket/draw` facts.** No control draws text under a clip: a label, button, chooser or list row too narrow
  for its text shortens it with "…" (`fit-text`); the text field scrolls by whole characters (`first` is the first
  shown, and it draws only those that fit), and the list by whole rows. Boxes leave `text-pad-y` (3 px) below their
  text for the ink that runs below the font's extent.
- **The chooser's list is a `popup-menu%`**, checked on the current choice: like a right-click menu it floats over
  the window, and a canvas cannot draw outside itself. Drawing it ourselves needs a borderless floating window of
  Rackmac's own, which the in-window menus of later steps may want; until then this is the one native piece in a
  chooser. Up and Down step through the choices without opening it.
- **The text field's model** (`field-model.rkt`) is pure functions over a `rackmac-text` editor state with
  `history-field`: insert (a line break or tab becomes a space), delete back, forward, by word or to the start, move
  by character, word or end (Shift extends; Left and Right on a selection go to its edge), place the caret, select all,
  undo and redo (typing and deleting within 500 ms join one step). Keys: the arrows, Option for words, Command for the
  ends, Command-A, C, X, V, Z and Shift-Command-Z, Delete both ways; Control keys do nothing (no Emacs moves). The
  clipboard is a parameter (`field-clipboard`), so tests never touch the person's. Unfocused, a field shows the start of
  its text; focused, it keeps the caret in view.

*Settings on them* (`rackmac/ui/settings-dialog.rkt`): every row is a `chooser-control%`, `checkbox-control%` or
`text-field-control%`, "Set by…" a quiet `label-control%`, Show, Edit as Code and Close are `button-control%`s (Close
the default, so Return closes it as the bordered `button%` did), and each category is a `group-panel%`. The dialog,
its panels and its scrolling are still `racket/gui`'s; no native control is left in it. Its behaviour is unchanged.
Three test files named `racket/gui`'s classes (`settings-dialog-test`, `publish-settings-test`,
`settings-provenance-test`); they now name these, with every assertion kept. `tools/window-render.rkt --settings`
draws the dialog, never shown, by AppKit's caching display, light or dark, so this and later surfaces can be looked at
without a screenshot; doing so found that a field had scrolled to its caret before it had focus, and that the
buttons sat on the dialog's edge (both fixed).

*Checked:* `tests/controls-test.rkt` (31 test cases: every control drawn light and dark, 1x and 2x, with its text at
4.5:1 or better; focus drawn in the accent on every control that takes it, and not while disabled; hover, pressed and
disabled each changing the drawing; every control's mouse and key behaviour; the field's model; the Tab order, an
explicit one, Return, Space and Escape). `tools/paint-snapshot.rkt`: all 104 cases identical before and after. The
whole suite, one file at a time (173 files under `tests/`, each alone with a 240 s limit, after `raco make` of the
entry points): every file passes, 1,949 test cases; the Docling corpus checks skipped as usual without
`RACKMAC_DOCLING_CORPUS`.

*Also checked, outside the tests:* a control's `'transparent` canvas repaints cleanly (a checkbox and a hovered button
drawn offscreen by AppKit's caching display, changed, changed back: the window's pixels return to the first image); no
test file's log in the sweep holds a contract violation or a stack trace (a paint-time error does not fail a test); the
four packages copy-installed into a private add-on folder, as `build-mac-app.rkt` does, build, and the installed
`rackmac` makes the Settings dialog with `rackmac-text` from the installed package.

*Not verified:*
- **The scroll wheel over a control.** gui-lib's Cocoa canvas claims every wheel event it is sent
  (`wx/cocoa/canvas.rkt`, `definitely-wants-event?`: #t for any canvas that is not a panel), and `control%` does not
  use it, so with the pointer over a control Settings' scrolling body probably does not scroll; over the gaps between
  rows the panel behaves as it did. A wheel event synthesized offscreen moved neither, so the probe could not tell. If a person
  finds it so, the fix is for `control%` to hand an unused wheel event to the nearest scrolling panel, which needs a
  way to scroll a `racket/gui` panel that its public API does not offer; first to settle on the next surface.
- **Command keys in a field**, read from gui-lib's source, not tried live: the menu bar's `performKeyEquivalent:` sends
  a Command key to the key window's first responder (`wx/cocoa/menu-bar.rkt`), so in a dialog Command-V reaches the
  focused field. In the main window, where the menu bar's own shortcuts are handled first (Edit > Paste), the find
  row must check this before it relies on it. *Settled in step 2, below, from the source and the main window's own
  dispatch; still not tried with keystrokes.*
- **Tab, Return and Escape in a window that is shown**, with the person's own keys (no keystrokes were sent: the
  tests drive `on-char` directly, and gui-lib's source says the canvas gets them); **which control has the focus when
  Settings opens** (if it is the first checkbox, a stray Space toggles it); whether Tab to a row below the visible part
  of the scrolling panel scrolls it into view (`racket/gui`'s panel does not promise to); input methods in the field
  (criterion 3's gap, §2, applies here as in the document view).

*Deferred:* the caret does not blink; no double-click to select a word in a field, and no scrolling while dragging
past its edge; the list has one column and one selection (`bench-table%` keeps the multi-column rows); the tabs have
no close buttons and cannot be dragged; the chooser's list is native (above); characters, not graphemes (as the
engine, §4.1).

*The order for the rest*, smallest first, each surface proving a control in the window before a larger one leans on
it (native controls counted on 2026-12-13):

1. **The find row** (`ui/find-bar.rkt`: a `text-field%`, 6 `button%`, 4 `check-box%`, 2 `message%`): the first text
   field in the main window, where typing and focus moving between the field and the document matter every day.
   *Done in step 2, below.*
2. **Banners** (`ui/change-banner.rkt`, `docx-banner.rkt`, `recovery.rkt`: labels and buttons): small, and the first
   use beside the document. *Done in step 2, below* (`recovery.rkt`'s is a dialog, not a row).
3. **The toolbar** (`ui/toolbar-panel.rkt`, 6 `button%` with icons): needs an icon button (a `button-control%` drawing
   `icons.rkt`'s paths), and a toolbar's controls take no focus. Step 2 built `icon-button-control%` for the find row;
   the toolbar's buttons are borderless, so it needs a borderless look of it. *Done in step 3, below.*
4. **The palette and pickers** (`picker.rkt`, `palette.rkt`, `library/search-ui.rkt`: a field over a `list-box%` with
   columns): needs the list with columns, from `bench-table%`'s row drawing.
5. **The sidebar's filter row** (`ui/sidebar.rkt`: its `text-field%`; its lists are already painted) and the right-hand
   slot's button (`panels.rkt`), with `panel-view.rkt`'s rows.
6. **The document tabs** (`frame.rkt`'s `tab-panel%`): `tabs-control%` with close buttons, dragging and the tab
   context menu; the largest, because every window shows it.
7. **The start screen** (`ui/start-screen.rkt`): already painted; its 29 `dc<%>` sends move onto `gfx.rkt` and its
   action boxes become `button-control%`s.
8. **The rest** (`docx-document.rkt`, `table-document.rkt`), then the chrome's "done when" above: no `racket/gui`
   control in the window but the canvases, the layout panels, the menu bar, right-click menus, alert boxes and the
   system panels.

**The chrome, step 2, built 2026-12-13 on branch `claude/chrome-2-7261b9` (#538): the find row and the banners.**

*What changed.* No native control is left in these surfaces; their behaviour is the same apart from the Command keys
and focus described below.

- **The find row** (`ui/find-bar.rkt`): the Find and Replace fields are `find-field%`, a `text-field-control%`; Match
  case, Whole word, Regular expression and In selection `checkbox-control%`s; Advanced, Replace and Replace All
  `button-control%`s; Previous, Next and Close `icon-button-control%`s; the count a `bar-label-control%`, 210 px as
  before, its color its role (`accent` for matches, `error` for none or a bad pattern). The count is no longer a
  bitmap drawn into a `message%`, so its "⚠" fallback is gone.
- **The banners** (`ui/change-banner.rkt`, `docx-banner.rkt`): the sentence a stretchable `bar-label-control%`, the
  buttons `button-control%`s.
- **The recovery dialog** (`recovery.rkt`; the order's third "banner" is a modal dialog): `label-control%`s, a
  `checkbox-control%` per document and OK a default `button-control%` with the focus when the dialog opens.
  `make-recovery-dialog` builds it without showing it, for tests.
- **Two controls added**, in `controls/bar.rkt` (re-exported by `main.rkt`; no existing control or `gfx.rkt`
  function changed). `icon-button-control%` is a push button showing one of `icons.rkt`'s paths (`icon-path`, filled
  with `fill-path!`) in the text color; its `label` is what `get-label` answers and is not drawn. `bar-label-control%`
  is a label whose width is the row's, not its text's: it may stretch, shortens its text with "…", and its color role
  can change after it is made (`set-role!`). `label-control%` sets its width from its text on every `set-label`; in a
  banner, that brings back the bug `docx-banner.rkt` records (a long sentence widened the window).
- **Spacing.** Each control's canvas has `focus-margin` (3 px) round its box, so these rows take that much off their
  border and spacing to keep the old UI design's 8 px between boxes.
- `tools/window-render.rkt --find QUERY` draws a window with the Find and Replace row open and Advanced shown.

*What was decided on the way:*

- **Command keys reach the field.** Settled from gui-lib's source (Racket 9.3) and tested at the Racket level. The
  path is in two steps:
  - *Cocoa.* `RacketView` does not implement `performKeyEquivalent:`, so a Command key goes to the main menu.
    Racket's `RacketBarMenu` (`wx/cocoa/menu-bar.rkt`) lets only the Apple menu handle it. It sends anything else to
    the key window's first responder (`keyDown:`), which is the focused canvas.
  - *Racket.* `dispatch-on-char` (`wx/cocoa/window.rkt`) calls `on-subwindow-char` on the frame, then each panel
    down to the focused window, then `on-char`. `frame%`'s `on-subwindow-char` (`mrtop.rkt`) asks the menu bar first
    (`on-menu-char`, `handle-menu-key`). That matches only items with a shortcut, and Rackmac's menus have none
    (`frame.rkt`'s header). Next comes keyboard traversal, which declines any key the focused window says it handles
    (`handles-key-code`). A `canvas%` without tab focus says that of every key (`wxcanvas.rkt`).
  - So Command-A, C, X, V, Z and Shift-Command-Z reach the field's `on-char`, and the field acts on them. The
    document's text, selection and undo are untouched.
  - Edit menu items *chosen with the mouse* while the field has focus still act on the document, as they did with
    the native field: the commands send to `(d)` (`commands.rkt`, not changed here).
- **Other Command keys go to the document's keymap**, once the field has declined them, as the Library sidebar does.
  So Command-G, Shift-Command-G and Command-S work from the field. With the native field they did nothing.
  - The forwarding is in the field's `handle-key`, after its own keys, never in `on-subwindow-char`: that runs
    first, and Command-V would then paste into the document.
  - Only Command with a character is sent. Command with an arrow, Home, End or Delete stays in the field, whether
    the field uses it or not, as in the sidebar, so it never moves the document's caret.
  - Command-F is the field's own: it selects the query again. Sent to the document, Find would replace the query
    with the document's selection, which after a step is the match, so a pattern or another case would be lost.
    Option-Command-F (Find and Replace) is still sent, and does that, as it does from the document.
- **Focus.**
  - In the main window only the two fields take focus. The find row's checkboxes and buttons, and the banners'
    buttons, are made with `takes-focus? #f`: they are clicked, as on macOS without Full Keyboard Access. A click on
    Next or Match case leaves the keyboard in the field. A click on a banner's button leaves it in the document while
    the banner goes away, so focus is never left on a removed canvas.
  - Tab and Shift-Tab move between Find and Replace (`control%`'s Tab order, which holds just these two in the main
    window).
  - In the Find field, Return steps forward and Shift-Return back; in Replace, Return replaces. Escape in either
    closes the row, and `focus-editor` gives the document the keyboard. Both are taken in the field's
    `on-subwindow-char`, as the native field took them.
  - In the recovery dialog OK is the default, so Return in any row restores the documents still checked. OK is
    given the focus as the dialog opens (`queue-callback` before the modal `show`), so a stray Space presses OK
    rather than turning the first document's Restore off; see *Not verified*.
- **A hidden window is laid out only when asked.** `window-test`'s centred-measure case read the canvas's width
  without laying the window out; with the native find row something in the earlier cases had laid it out, and now
  the canvas is still 13 px wide there. The case now calls `reflow-container` first, and checks the same thing.
  Which native control did it was not looked for.
- **The rows are smaller.** The find row's least size is 777 x 38 px (66 with Replace), against the native row's
  915 x 62 (108): opening Find never makes the window wider.

*Checked:*

- **`tests/find-row-test.rkt`**, 13 cases, in the real main window. Keys are delivered as `dispatch-on-char` delivers
  them: the frame, each panel, the field's own `on-subwindow-char`, then `on-char`. It checks:
  - the menu bar has no shortcuts and claims no Command key;
  - Select All, Copy, Cut, Paste, Undo and Redo act on the field (through a test clipboard) and leave the
    document's text and selection;
  - Command-G and Shift-Command-G reach the document's keymap from the field; Command-F selects the query and
    keeps it (a pattern, after a step); Command with an arrow, Home, End or Delete leaves the document's caret;
  - Return and Shift-Return step;
  - Escape in either field closes the row and gives the document the keyboard;
  - only the two fields are in the Tab order, and Tab and Shift-Tab move between them;
  - the count's role and fixed width, and a banner sentence that never widens its label;
  - the recovery dialog's default button, Tab order, Restore/Discard choices, and Return from a checkbox finding
    and pressing OK;
  - the icon button drawn light and dark at 1x and 2x (its icon at 4.5:1 or better, focus in the accent, hover,
    pressed and disabled each different), pressed by a click and by Space;
  - the bar label's color by role and its fixed width.
- **What a hidden window cannot show.** A window never shown is never the key window, so gui-lib's
  `get-focus-window` is `#f` there. For the keys traversal reads (Return, Tab, Escape, Space, arrows), the test asks
  the frame's menu bar, system menu and traversal as `frame%` does with the field focused, and checks the field's
  `handles-key-code` itself. Every other key goes through the frame's real `on-subwindow-char`.
- `change-banner-test` also checks that a shown banner has nothing in the Tab order.
- `tools/paint-snapshot.rkt`: all 104 cases identical before and after.
- `tools/window-render.rkt`, never shown, looked at: the Find and Replace row with Advanced, light and dark, and a
  read-only `.docx`'s banner, light. The change banner and the recovery dialog were not drawn.
- `docx-view-test` failed once (its paper check, "white to the bottom of the view") in the first run on this branch,
  then passed 13 times in a row with no change; the cause was not found, so it may be a flake that predates this.
- The whole suite, one file at a time (179 files under `tests/` and `rackmac-text/tests/`, each alone with a 240 s
  limit, after `raco make` of every module under `rackmac/`): every file passes, 2,026 test cases. Eleven files are
  helpers with no tests, and the Docling corpus checks were skipped as usual without `RACKMAC_DOCLING_CORPUS`. No
  log holds a contract violation or a stack trace.

*Not verified:*

- **No keystrokes were sent.** The Cocoa step (menu bar to first responder) is read from the source, not driven. So
  is gui-lib's `no-focus` canvas style keeping a click on a checkbox from taking the focus, and the recovery dialog's
  OK having the focus once it is up. AppKit adds its own
  items with key equivalents (Emoji & Symbols, Control-Command-Space) to a menu named Edit. What they do with the
  field focused is untried.
- **Full Keyboard Access.** With it on, a person expects Tab to reach checkboxes and buttons. Here they cannot, a
  choice to revisit with the toolbar, whose controls take no focus either.
- Input methods and dead keys in the field, as in step 1. The caret does not blink. The query shows as selected
  only once the field has the focus.
- The scroll wheel question of step 1 does not arise here: none of these rows scrolls.

**The chrome, step 3, built 2026-12-13 on branch `claude/chrome-3-7957ae` (#542): the toolbar.**

*What changed.* `ui/toolbar-panel.rkt` uses no native control: every toolbar button, and the More button, is a
`toolbar-button-control%` (new, `ui/controls/toolbar-button.rkt`, re-exported by `main.rkt`; `gfx.rkt` untouched). It is
not `icon-button-control%` made borderless, because the toolbar's look differs: no box at rest, a `line-highlight`
bezel under the pointer, a `stroke` one while pressed (AppKit's toolbar bezel), icon in the disabled ink when disabled.
It draws one of `icons.rkt`'s paths at 16 px, or, for a command with no icon (Bold, Italic: #332), a letter tile drawn
with the same outline and bold letter `letter-tile-bitmap` makes. `draw-toolbar-button` is a pure function of a surface,
a size, a glyph and a state, as the other controls' drawing is.
- **No focus.** `takes-focus? #f`; Tab never lands on a toolbar button and a click does not move the focus off the
  document (the callback still runs `focus-editor`, as before).
- **Size.** 30 x 28, the size the native buttons were forced to; the row's gaps and the overflow logic are unchanged,
  so the toolbar is no wider. The measuring reads `min-width` (a canvas has no native padding to measure).
- **Checked commands** (Formatted/Source and the like) swap the glyph as before: the row is rebuilt when a state flips.
- **Tooltip and accessibility label** are still set, on the macOS view behind each canvas
  (`setToolTip:`, `setAccessibilityLabel:`), guarded so a failure leaves the button without them. This is the one
  Cocoa call left in the file, and not a native control.
- **Tests.** New `tests/toolbar-button-test.rkt`: an icon and a tile read at 4.5:1 in light and dark, 1x and 2x;
  hover, pressed and disabled each differ and focus changes nothing; 30 x 28, no focus, not in the Tab order, a click
  fires. `toolbar-test` and `md-toolbar-test` now expect the new class, and `toolbar-test`'s overflow case lays the
  never-shown window out and calls `refit-now!` (new, for tests) where the native buttons used to do it. `tools/paint-snapshot.rkt`:
  all 104 cases identical before and after. `tools/window-render.rkt`, never shown: a Markdown note's toolbar, light
  and dark, looked at.

*Not verified, and open for the owner:*
- **Full Keyboard Access.** Not decided: toolbar buttons take no focus here, as in find row and banners. If Tab should
  reach them with Full Keyboard Access on, that is the owner's call; the control's `takes-focus?` and the focus ring
  of `draw-icon-button` are the two places it would change.
- **The scroll-wheel fix** (step 1's *Not verified*) still waits for the owner's check in #541; this step does not touch it.
- Hover and pressed were drawn and tested, not watched with a real pointer; the tooltip's appearance on the canvas's
  view and VoiceOver's reading of the label were not tried.

**The chrome, step 4, built 2026-12-13 on branch `claude/chrome-4-546-0ee899` (#546): the palette, the pickers and Library search.**

*What changed.* `picker.rkt`, `ui/palette.rkt` and `library/search-ui.rkt` use no native control. The window is still
`racket/gui`'s `dialog%`; inside it are a `text-field-control%`, a `list-control%` with columns and a header, and, for the
footer and the Library's status line, a `label-control%`. The Command Palette, Explain a Command, Show Definition, the
cheat sheet, Quick Open, the Language, Line Endings and template pickers, and Saved Searches all go through `pick`, so
they moved together; Search Library has its own dialog (`make-search-dialog`) on the same three controls.
- **The list has columns** (`ui/controls/list.rkt`). A row is a string or a list of strings; `#:columns` (init `columns`)
  gives the header labels and draws a header row (bold `text-2`, a 1 px rule under it); `fixed` gives the widths of the
  columns after the first, which sit against the right edge while the first takes what is left (`column-layout`, pure and
  tested). Cells too wide are shortened with "…" (`fit-text`), never clipped. The header takes one row of the visible
  rows (`list-visible-rows #:header?`), a click on it selects nothing, and `get-row` returns every cell where `get-string`
  keeps `list-box%`'s meaning (the first column). One-column lists draw and behave as before (`draw-list` is unchanged for
  callers that pass strings). `tools/controls-sheet.rkt` has a "columns" row for a person to look at.
- **The label can stretch** (`label-control%`, init `stretch?`): a footer or status line takes the width its parent gives
  it and shortens with "…" rather than asking the dialog to widen, since the palette's footer text (help, where the command
  is defined, the key hint) is wider than the 640 px dialog.
- **Keys.** Up, Down, PageUp, PageDown, Return and Escape are the dialog's `on-subwindow-char`, taken before the focused
  control sees them, so they work from the field and from the list alike (the field would otherwise read Up and Down as
  Home and End). Typing, Left, Right, Cmd-A/C/V/X/Z are the field's own (a modal dialog has no menu bar, so the Command keys reach
  the focused field as step 2 settled for the find row, from gui-lib's source); Tab moves between field and list on
  `control.rkt`'s order. The first focus is in the field: `(queue-callback (lambda () (send tf focus)))` before `show`,
  as the recovery dialog gives its OK button the focus, which is where it is known to work (the recovery dialog does this). Cmd-C and Cmd-A on the list (the projection copy of §4 of
  docs/PRESENTATIONS.md) are the dialog's, as before; `picker-list%` is now a `list-control%` that implements
  `list-projection<%>`.
- **One bug closed on the way.** Library search's list asked for `'list-box-dbclick`, which `list-box%` never sent, so a
  double click did nothing; the control's `'list-box-dclick` (Return or a double click) now chooses.
- **Tests.** `controls-test.rkt`: `column-layout`, a list with columns (cells, header, clicks below the header, the header's
  row) and its drawing. `palette-test.rkt` and `lib-search-test.rkt`: the same cases against the new controls; the
  keys go through the dialog's `on-subwindow-char`, the mouse selection through `set-selection` and a `'list-box` event.
  `picker-test.rkt`, `projection-test.rkt` run unchanged.

*Looked at in the running app* (a scratch script ran `app.rkt`'s `main` and drew the palette's and the cheat sheet's dialogs with AppKit's caching display, never sending a key): this showed the footer's key hint cut off ("↵ …") when a command has a "Defined in" note, and the columns moving about 12 px when a filter made the list stop overflowing. Fixed: the hint comes first in the footer, and the list always keeps the scroll bar's lane.

*Not verified.* The dialogs were not used with a pointer or keys in the running app: the tests drive them with constructed events,
`tools/controls-sheet.rkt` (touched: a "columns" row) draws the columned list in light and dark, and a scratch script drew
Search Library's dialog, never shown, by AppKit's caching display in both (field, list, status line all visible, the
status line under the list's text; the dialogs have an 8 px border and 4 px spacing now that no native control pads
them). The picker's own dialog (a modal `pick` call) was not drawn. Not looked at on screen: the palette's real
placement without a title bar, the footer's "…" at 640 px, the pointer's hover and scroll wheel over the list, and a
long list's scroll bar. #540 (the picker test's crash under `.claude/worktrees/`): `raco test tests/picker-test.rkt` in
default mode passed three runs in a row on this branch's worktree, where #540's note says `main` crashes most runs; no cause was found, so
it may only be timing.

**The chrome, step 5, built 2026-12-13/14 on branch `claude/chrome-5-553-25939d` (#553, D4; merged at `8dcfdaa`): panels
on Rackmac's own controls, and Command keys from a panel (#549).** Both sweeps passed 181 of 181 on the branch. #548
needed no app fix: the owner's real trackpad click on a Quick Open row opens the file; Quick Open and Search Library are
sheets, not borderless dialogs, and the live check's synthetic click most likely named the main window.
Changes a person sees: a panel's rows are single-selection plus Select All; the detail text can no longer be selected
or copied; a shown panel's rows are in the main window's Tab order.

*What changed.* No native control is left in a panel. Each part is now one of Rackmac's own controls:
- **Title and note:** `bar-label-control%`. The title is in the bold control font. The note uses `text-2`; on the bench
  it uses the bench's own text colours.
- **Filter:** `chooser-control%`. When a panel's filters are given as a thunk, the chooser's choices are replaced with
  `set-choices!`.
- **Rows:** `list-control%` with columns, as the lead asked. `list.rkt` gains two additions, both off unless asked
  for, so the pickers, the palette and Settings are unchanged:
  - each row's depth: a tree's children are indented by `list-indent`;
  - Select All: every row is drawn selected; it is quiet and ends when the selection is set or the rows change.

  Later columns are 110 px and the first takes the rest. Rows used to allow several selected at once (`'extended`).
  Now one row is selected, plus Select All, as the bench's rows already worked.
- **Detail:** a new `text-block-control%` (`ui/controls/text-block.rkt`). The text is read-only and wrapped at word
  boundaries; the wheel scrolls it by whole lines. Its colours are read from the theme each time it is drawn, so the
  old step that re-coloured it on a theme change is gone. It takes no focus, so its text can no longer be selected
  or copied as the locked field's could.
- **Form fields:** `checkbox-control%`, `chooser-control%` and `text-field-control%`.
- **Action buttons:** `button-control%` with no focus, like the find row's buttons. A click on one leaves the
  keyboard in the rows.
- **Dialog panels:** the Close button (`panels.rkt`) is `button-control%` and the dialog's default button, so Return
  closes the dialog, as Escape does.
- **Bench panels:** the rows stay `bench-table%`.

`panel-view%`'s `focus` passes the focus to the rows, or to a form's first control. That way a provider tab's
`take-focus!` puts the keyboard where ⌘S and the arrow keys work.

*#549, cause confirmed.* Rackmac's menus have no shortcuts (frame.rkt's header). A Command key reaches a command
only through the document's keymap, which the editor canvas asks from its `on-char`. The native list took the key,
and nothing asked the keymap.

The fix: a Command key with a character that a panel's control does not use goes to `(current-buffer)`'s keymap,
after the control's own keys. This is the find field's rule from step 2, done in each control's `handle-key`
through `command-keys-mixin`. The bench's rows (which use no Command key) forward theirs in `panel-view%`'s
`on-subwindow-char`.

Two limits:
- Command with an arrow, Home, End or Delete is never forwarded.
- Nothing is forwarded from inside a dialog: dialogs are modal, so ⌘W there must not close the tab behind.

⌘C and ⌘A from the rows now reach the keymap, whose Copy and Select All act on the focused projection.

*Checked.* `tests/panel-chrome-test.rkt`, 6 cases:
- no native control in a panel, its dialog (Close included) or a bench panel;
- the panel rendered from each control's own drawing, light and dark at 1x and 2x: the paper ground, the selected
  row's fill and accent marker, its text, the detail's text, the title and a button's outline;
- #549: with a `.kv` tab's rows focused and Sort by Key done, ⌘S delivered as `dispatch-on-char` delivers it saves
  the sorted bytes. The test fails without the forwarding;
- ⌘S in a dialog's field leaves the document unsaved. This fails without the dialog guard;
- a form field keeps ⌘A for itself.

`panel-test`, `annotation-panel-test` and `docx-review-test` now read the rows through the new table.

**Phase 3: the new engine as a document provider (large).** Through PLATFORM-DESIGN §10.3's interface: a Language that
opens plain text and code in the new engine, behind a setting, beside `text%`. The interface needs one change first:
today a tab is always a `buffer%` holding the document's text as a locked, derived `text%` copy, kept in step by hand
(`document-view.rkt`, `lang-table.rkt`'s `mirror-to-tab!`). A copy of a 100 MB document defeats the point, and two sources
of truth are what §2 criticizes, so the interface must allow a document with **no mirror**, and the readers of that
derived text (word count, Library search) must read through the seam instead. Find, the find highlights, spell check,
session restore and recovery move onto the state. **Done when** the whole suite passes with the setting on and off, and a
week of the owner's own use finds no lost text.

**Phase 3, step 1, built 2026-12-13 on branch `claude/te-provider-3-7b74ea` (#537): plain text in the new engine.**
Behind the setting `text-engine-plain-text` (off by default), a file that would open as plain text opens in the new
engine, through §10.3's interface as it stands (`document-view<%>`, a codec, `attach-document!`), with **no copy of
its text in the tab**.

- **The document with no mirror.** `text-engine/document.rkt`'s `engine-document%` implements `document<%>`,
  `document-view<%>`, the three methods core sends unchecked (`begin-edit-sequence`, `end-edit-sequence`,
  `can-do-edit-operation?`) and a new interface, `text-model<%>` (`document.rkt`: `text-length`, `text-selection`,
  `text-position->line`, `text-line-start`), over one `editor-state` in a shared document (`view.rkt`'s `shared-doc`,
  now with watchers and a guard that refuses edits to a read-only tab). The tab's `text%` stays empty and locked; it
  keeps what is not the text: path, Language, encoding and line endings, read-only reason, the modified flag. The
  document keeps that flag in step as the table and `.docx` documents do, and runs `'text-changed` for the tab after
  each edit (no `text%` edit does), which is what the word count, autosave and the status bar listen to. **Modified
  is the undo tree's position**: unmodified exactly at the history node that was saved, so undoing back to it clears
  the dot, as in `text%`.
- **The readers, onto the seam.** `buffer-caret.rkt` (the leaf part of the seam, so low modules can use it) gains
  `buffer-text` (any tab's text, wherever it is held), `buffer-line+column` and `text-model-document`, and
  `buffer-selection-or-false` answers for a tab in the new engine. Moved onto them: the word count and Tools > Word
  Count, the status bar's line and column (`status-defaults.rkt`), `text-first-read` (a panel or Settings reading an
  open file), Compare with Disk, PDF and Word export, `buffer-string` and `selection-string` (`editor.rkt`), and
  session restore's caret (`session.rkt`). The Library's search and index read files from disk, not tabs, so they
  needed nothing. The `.docx` and CSV tabs keep their mirrors; Phase 4 removes them, and every reader moved here
  already reads them correctly through `buffer-text`.
- **How a file gets there.** A `#:sniff` cannot do it (it runs before `#:files` and would take Markdown and code), so
  `buffer.rkt`'s `load-path!` asks a claimer (`set-plain-text-claimer!`) only when the file resolves to `text-mode`
  and is not binary; `lang-plain-text.rkt` answers with its Language while the setting is on. That Language
  (`plain-text-engine-mode`, "Plain Text"; `text-mode` is now "Plain Text (old editor)", its parent) has a codec: load decodes the bytes as
  any text file is decoded (`fileio.rkt`) into a fresh document, and is safe to run again (a reload, a backup
  restored: `load-path!` lets the old engine document go first); save encodes the state as the file was read.
  **Leaving the Language** (Save As under a name another Language claims, or choosing another Language) puts the
  text, selection and modified state into the tab's `text%` and lets the document go, so nothing is lost.
- **Not claiming the `text` capability.** The engine's document answers `'(text-model)`, not `'(text)`: about 33 gates
  test `text` and then send `text%` methods to the tab (the line tools, Find's highlights, spell check), which
  would act silently on an empty, locked `text%`. They stay off for these tabs until the seam's functions dispatch to
  the state (below).
- **The view**, promoted from the spike into `rackmac/text-engine/` (`layout.rkt` unchanged, `view.rkt`;
  `tools/text-view-spike/` keeps two shims, so its benchmark and tools run as before), with what Phase 2 deferred:
  selecting with the mouse (click, drag with scrolling past the edge, double click a word, triple click a row,
  Shift-click), Shift, Option (by word) and Command (by line, to the start or end) with the arrows, Home and End, Page
  Up and Down, Option-Delete; the clipboard (as parameters, so tests never touch the system's); Undo and Redo through
  `rackmac-text`'s history, with a time annotation so typing within 500 ms is one step; a sideways scroll when
  unwrapped that follows the caret (drawn as a whole frame: the blit only moves up and down); and
  `appearance-changed!`, which `'theme-changed` calls. Keys with Command, Control or Option that the view does not
  take go to the tab's keymaps (as the grid and the `.docx` view do), so Save, Undo, Copy and Paste are the app's
  commands acting on `current-document`. Plain text is drawn in the prose face, wrapped at the prose measure.
- **The setting** is an ordinary `define-setting` (category "Experimental"), so the Settings window, which lists every
  setting, shows it as a checkbox; nothing else was built for it. A tab already open keeps its engine until reopened.
- **Inline Japanese composition** is unchanged from Phase 2's finding (criterion 3): committed text arrives through
  `on-char`; the composition is shown in `racket/gui`'s own floating panel, not in the view. Nothing new was tried.
- **Tests:** `tests/text-engine-plain-text-test.rkt` (24 cases, the setting on in the test): opening with no mirror;
  the readers; the setting off; Markdown, code and binary files left alone; open, edit, save, close and reopen; CRLF,
  BOM, Latin-1, no final newline and an empty file byte for byte; undo to the saved state; read-only; Save As to
  `.md` and a Language change keeping unsaved text; reload and a backup restored; session restore's caret; typing
  just after Save; the chrome over an engine tab; Find and Replace All; the
  view's motion, mouse, clipboard, undo, keys to commands, sideways scroll, appearance, and release on close.
  `tests/text-view-spike-test.rkt` passes unchanged.
- **The chrome over an engine tab** (tested): every command's enabled and checked state and every status segment are
  computed with an engine tab current, with nothing raised or reported; a key goes through the frame and then the
  view once (⌘Z undoes once). Word Wrap's checkmark called `buffer-word-wrap?` whatever its `#:when`, and the menu
  asks for checkmarks of disabled items too, so it reported an error on every tab that is not a `text%` (`.docx` and
  CSV included); it now asks `text-document?` first. The commands enabled over an engine tab are the document ones
  (Copy, Cut, Paste, Select All, Undo, Redo, Save, Save As, Reload, Word Count, Print) and Find and Replace: Find
  selects the next match and Replace All replaces, through `document-text` and the document's `set-position` and
  `insert` (tested).
- **Typing just after Save.** Typing that joins the step that was saved changes the text but not the history's
  position, so the document forgets its saved step then (no undo returns to that text); found by a test, fixed.
- **Known gaps, for the owner's week of use:** Find's highlights, spell check and the line tools are gated off
  (above); printing says it is not built; zoom does not reach the view; edits between `begin-edit-sequence` and
  `end-edit-sequence` are separate undo steps (closed by step 2, below); a backup of a Latin-1 file holding a character Latin-1 lacks fails as
  Save does (with a codec the backup is the encoded bytes, `buffer.rkt`'s `backup-contents`; closed by step 6); File > New makes a
  `text%` tab (only opened files are claimed); the reload keeps no caret; no scroll bar; `rackmac/api`'s buffer
  functions refuse these tabs, as they refuse any tab a model owns.

**Phase 3, step 2, built 2026-12-13 on branch `claude/te-seam-state-3-76108d` (#539): the seam dispatches to the
state.** Plan item 1 below. The engine's document now claims `text`, and the features built on the seam open for it.

- **The seam on the state.** `buffer-api.rkt`'s functions take a tab or its document and work on a "target": the tab's
  own `text%`, or its `text-model<%>` document. Five small primitives (length, line count, position to line, line start
  and end) and `edit-refused?` are the only places that tell the two apart; every function is written once over them.
  `text-model<%>` (`document.rkt`) grew the methods this needs (`text-line-end`, `text-line-count`, `text-replace!`,
  `edit-refusal`, `text-move-caret!`, `word-bounds-at`, Word Wrap, `set-text!`, the edit sequence, change watchers,
  `get-tab`); nothing else implements it. `replace-range!` maps the selection through the edit as `text%`'s
  positional insert does, which Toggle Comment and Move Line rely on: every end at or after the edit moves past the
  new text, so a range whose end is where text goes in grows to hold it (the state's own selection mapping does not
  grow a range at its edges, so `text-replace!` sets the selection itself; checked against `text%`).
  `move-caret!` goes through the view's own key handling (rows, pages), or by characters, words and lines of the
  text when the document has no view. `buffer-selection-or-false` asks the engine first (its tab's `text%` is empty).
- **An edit group is one transaction.** `begin-edit-sequence` starts a pending state that only the document sees;
  its edits apply there, so what reads the text inside the group sees them; groups nest; the end dispatches one
  transaction from the group's start to the pending state, the change sets composed (`changes-compose*`), the
  selection the pending one. So the group is one history step (undo restores text and selection), the views and
  watchers hear of it once, and the saved-step logic of step 1 is untouched. An empty group dispatches nothing and
  leaves the tab unmodified. Undo inside a group ends the group first. The "known gap" of step 1 (edits in a
  sequence were separate steps) is closed.
- **Markers map through each change set.** The document tells change watchers each change set it applies: every edit
  of a group as it is made, and every other transaction (typing, undo) as it commits, but not the group's composed
  transaction. The seam's markers map through these with `changes-map-pos`, so they move exactly as on `text%`,
  which reports a deletion and then an insertion; §4.2's correction (a composed change maps edges differently) never
  arises for edits, and a test keeps its example (delete `b`, type `Q`, inside one group). Undo and Redo of a
  group apply its one composed change, so a marker exactly at the edge of what the group replaced can land
  otherwise than on `text%` (which undoes step by step); the random test checks only that markers stay inside the
  text after undoing. No `'text-edited` is run for engine
  edits: its listeners (spell check, annotations, the wiki links, the find bar) would be handed an engine tab. When a
  reload or a restored backup builds a new document, or leaving the Language puts the text into `text%`, the marker's
  next read finds another document and puts it at the start (at the end for `'after`), the contract for a
  whole-text replacement; it is exact, since a marker at 0 with `'before` (or at the end with `'after`) stays there
  through any edit.
- **What opened**, each tested with the setting on and off by the same body (`tests/text-engine-features-test.rkt`,
  29 cases): the line tools for notes, Sort Lines and Change Case (`selection-tools.rkt`, which now edits through the
  seam's edit group instead of `md-doc.rkt`'s `apply-md-edits!`, and takes the word from the document's
  `word-bounds-at`), and Insert Date and Insert Date and Time; then Select Line, Select All, Newline and Indent,
  Insert Indent, Delete Word Back and Forward, Delete to Line Start, Word Left and Right, Line Start and End,
  Document Start and End, Page Up and Down, Word Wrap (the view's `set-wrapping!`, and its checkmark), Set Line
  Endings, File Encoding and Set Language (the tab's own API; the first is run, the other two open a picker, so only
  their enabled state is tested); Export as PDF and Export to Word (when pandoc is installed), which read
  `buffer-text`, run on both. **Return and Tab** now reach the commands: the view offers them to the tab's keymap
  first (`view.rkt`'s `handle-key-event!`, through the document's `route-key`), so Return keeps the line's indent and
  Tab indents selected lines, as in `text%`; Shift-Tab is Outdent Lines, a code command, inert in plain text in both. and, through `text-buffer?`, Matters, Library search
  hits and Linked From, which use only the seam (not tested with the setting on themselves; the seam functions they
  call are). The code editor's line commands (Toggle Comment, Duplicate, Delete
  and Move Line, Indent and Outdent Lines, Swap, Wrap to Width, Trim Trailing Whitespace) are `#:when
  editable-code?`, which plain text is not in either engine; their bodies were run directly on both and give the same
  text, so they open with code files (item 5).
- **What stays gated, and why.** Zoom (the engine's view does not follow the font size) and Print (the view has no
  printing; Print calls the document's `print-document!`, which says so) ask `document-kind.rkt`'s new
  `text%-document?`, true only when the tab's own `text%` holds the text. Spell check: `spell.rkt`'s `prose-doc?` now
  refuses a tab whose document is a `text-model<%>`, so Check Document Now is disabled on an engine tab instead of checking its
  empty `text%` (item 3). Find's highlights: the find bar (`ui/find-bar.rkt`, not changed here) hands any `text`
  document to `set-find-highlights!`, which keeps the ranges for an engine document but asks only a `text%` to
  repaint; the view draws none yet (item 2, built as step 3).
- **Tests.** `tests/text-engine-seam-test.rkt` (30 cases, each body run on a `text%` tab and an engine tab): reading,
  `replace-range!` and the selection it maps (at a range's edges too), edit groups (nested, read inside, empty, the selection restored by one
  undo), refusals, the caret and motion (inside a group too, where the document moves it without the view), Word Wrap and `set-buffer-text!`, markers (sides, undo and redo, a group's
  edits one by one, a reload) and the random edit sequence against a plain-string model, with groups.
  `tests/text-engine-plain-text-test.rkt`'s first case now expects `text-document?`.
- **Deferred:** `set-buffer-text!` on an engine tab replaces the state with no undo step, but Help and the message
  log are still `text%` tabs, so nothing calls it there yet; motion without a view counts lines of the text, not
  wrapped rows, and a page as 20 lines.

**Phase 3, step 3, built 2026-12-13 on branch `claude/te-find-marks-3-8904b3` (#543): Find's highlights in engine
tabs.** Plan item 2 below. With the find row open, every match in an engine tab is washed and the current one stands
out, as on a `text%` tab, and the highlights follow typing.

- **The matches are `mark` decorations in a state field** (`text-engine/find-marks.rkt`, pure): `find-marks-field`
  holds a decoration set of `mark`s with the spec `'match`; an effect (`find-marks-effect`, a list of ranges in the
  new text) replaces it, and every other transaction maps it through its changes by §4.3's rules (typing at a
  match's edge stays outside it, typing inside grows it, a match whose text is all deleted is dropped). Empty ranges
  (a pattern such as `x*`) and ranges past the end make no mark. The field and its provider are in
  `make-engine-state`'s extensions. Setting them is an effect-only transaction: no undo step, nothing modified, no
  `'text-changed`.
- **The find bar feeds it through the hook it already used.** `find-highlight.rkt`'s `set-find-highlights!` sends the
  ranges to a document that has `set-find-marks!` (the engine's), and `find-highlight-ranges` reads them back from
  the state, mapped; a `text%` keeps them in the module's table and repaints, as before. The engine runs no
  `'text-edited` (step 2), so the find bar also listens on `'text-changed`, which the engine's document runs for its
  tab after each committed edit (an edit group's once, at its end), and recomputes the matches when the tab is the
  one it highlights: so a match typed or broken is found, and the count stays right. Between the edit and that
  recompute (and for any later provider that is not recomputed) the field's own mapping keeps the highlights on
  their text. Inside an edit group `set-find-marks!` sets them on the pending state, and the group's one transaction
  carries them (its positions are the group's end text, not its start).
- **The view draws every provider's `mark` decorations** (`view.rkt`), not the find field by name, so spell check
  (item 3) will reuse the path. Each row's spec now holds its marks as `(x0 x1 style)` spans, built as the
  selection's are (a match across rows or a line break gets a span on each), so the partial frame after an edit or a
  change of marks alone redraws exactly the rows whose marks changed. Under the text: a `match` wash; the **current
  match**, the one the selection is exactly on (as `find-highlight.rkt` tells it on `text%`), gets the
  `match-current` wash and a 2 px outline in `warning` (ochre ink), its top and bottom inside the row's band, its
  sides just outside the match so no letter is cut, so it is told by shape as well as color (the old UI design §1.2 (git history)). The
  current match is drawn as the match, not as a selection (no `selection` fill there); any other selection is
  drawn as before. A `mark` with another spec is drawn as a `match` wash for now. No `gfx.rkt` function was added:
  `fill-rect!` does all of it.
- **What `find-highlight.rkt` still does.** For `text%` tabs, everything it did: the ranges table, the repaint, and
  the paint hook (`'paint-document-background`) that draws the wash and outline. That hook stays as long as any tab
  that Find searches is a `text%` (Markdown, code, Help, until Phase 4); the `.docx` view draws none. For engine
  tabs it is only the door: `set-find-highlights!` and `find-highlight-ranges` forward to the document.
- **Tests.** `tests/text-engine-find-marks-test.rkt` (16 cases): the field alone (set, mapped at an edge, inside,
  deleted, cleared; empty and out-of-range ranges; no undo step); the find bar on a tab opened with the setting on
  and with it off, the same body (all matches highlighted and kept while stepping, cleared on close; typing before
  the matches, making one and breaking one, then Undo, with ranges and count checked after each; an edit group;
  Replace All; another tab dropping the first one's); the view's pixels in light and dark (no wash without marks, the
  washes, the current match's wash and outline with no selection fill, an ordinary selection still a selection); a
  view drawn in rows against one drawn whole, at 1x and 2x, through setting marks, a current match, typing (the marks
  mapped) and clearing; an engine tab's state holding the find bar's matches, with nothing modified and no undo
  step; and matches set inside an edit group (mapped through its later edits, one undo step, mapped back by it). `text-engine-features-test` checks that the ranges set on an engine tab come back from its state. Looked at,
  offscreen (never shown): the current match and two others, light and dark, at 2x.
- **Deferred.** Recomputing after every edit searches the whole text, as the `text%` path always has; for a large
  document, searching only the changed lines and relying on the mapping elsewhere is the next step. `state-folds` lists
  every provider's decorations after each transaction, so thousands of matches add a pass per keystroke there. The
  caret, drawn at the end of the current match, overlaps the outline's right side.
  **Known gap:** with the find row open, a reload, a restored backup or leaving the Language builds a new document
  (or a `text%`), and the find bar still holds the old one, so the highlights and the count are stale until the next
  Find action; a `text%` tab recomputes there through `'text-edited`.
- **The whole suite**, one file at a time with the setting off (its default), after `raco make` of every module under
  `rackmac/` and `tools/`: 182 files under `tests/` and `rackmac-text/tests/`, every one passing, 2,101 test cases;
  eleven are helpers with no tests, and the Docling corpus checks were skipped as usual. No log holds a contract
  violation or a stack trace. The setting on is covered by the files that turn it on themselves.
- **Not verified:** the highlights were never seen in a shown window, only drawn offscreen through `render-frame`
  (the tests' pixels and two renders looked at); no keystroke was sent. Marks with Word Wrap off (scrolled sideways,
  a match past the measured width) were neither drawn nor tested. The owner's week of use is the check of these.

**Phase 3, step 4, built 2026-12-13 on branch `claude/te-spell-545-d1aba4` (#545): spell check in engine tabs, on a
worker thread.** Plan item 3 below. The first reader of an immutable snapshot off the GUI thread: one of the places
the architecture goes beyond Emacs's, where a buffer is mutable and Lisp runs on one thread, so a spell checker
there either runs between keystrokes on that thread or copies the text first. Here the text is a value: the worker
reads the snapshot it was given while the person types on, and what it finds is mapped forward to the text as it
is by then.

- **The pieces.** `text-engine/spell-marks.rkt` (pure): a state field holding the misspellings as `mark`
  decorations with the spec `'spelling`, the words withheld for the caret, the ranges still to check (`dirty`),
  the token of the check in flight and the change sets since its snapshot. `text-engine/spell-worker.rkt`: one
  Racket thread taking jobs (an immutable text, the regions to check, the checker's procedure, the mask, the
  ignored words) by its mailbox and posting batches back through a procedure it is given. `spell-engine.rkt`: the
  GUI thread's side (a timer, the requests, the batches applied, Learn, Ignore, Check Document Now).
  `spell-checker.rkt`: the checker struct, its parameter and `check-text-mask`, moved out of `spell.rkt` (which
  re-exports them) so both paths share them without a cycle. `spell.rkt`'s commands and its context provider
  send engine tabs to `spell-engine.rkt`; its `text%` path (the idle timer checking paragraphs in slices on the
  GUI thread, the `'paint-document` hook) is unchanged, and `prose-doc?` still refuses engine tabs, so the two
  paths never both run on one tab.
- **One check, end to end.** An edit maps the marks inside its transaction: those it touches go (at an edge
  too, except an insertion of only non-word characters there, as `spell.rkt` does, #397), the rest map as marks
  do, and its new text joins `dirty` (an empty range where text was only deleted). Nothing else runs per
  keystroke but restarting a 300 ms timer (`'text-changed`, also on open, reload, a Language change and a tab
  switch). When it fires, each engine tab with nothing in flight and something dirty gets a **request**: an
  effect taking the dirty ranges' whole lines out of `dirty` and naming a token; the state it gives is the
  snapshot, and its text goes to the worker with the checker captured on the GUI thread (so a later
  `enable-spell-checking!` is seen). The worker checks **chunks of whole lines** (about 1,000 characters; a line
  longer than that is cut at a space), posting a **batch** about every 50 ms and one at the end, each through
  `queue-callback`, so it is applied on the GUI thread between events. A batch is an effect: its regions and
  ranges, in the snapshot's coordinates, are **mapped through each change set since the request in turn** (not
  composed, §4.2), a range an edit touched is dropped, and the marks in the regions are replaced. A batch for a
  token no longer in flight (a reset meanwhile) is ignored. After the last batch, what was edited meanwhile is
  still dirty, and is checked after the next pause. One check per tab is in flight at a time.
- **Why chunks, on a Racket thread.** A Racket thread is not an OS thread: the scheduler preempts it at safe
  points, so the GUI thread runs between any two steps of the worker, but a foreign call runs to its end, and
  `spell-mac.rkt` runs each NSSpellChecker call atomically (its autorelease pool). A whole-document call would
  hold the GUI thread for its whole length however it is threaded. So the worker never hands the checker more
  than a chunk, and yields between chunks. **Measured** (Apple silicon, the real checker, the test below): a
  283 KB generated note checked on the worker in 0.7 to 0.8 s while the GUI thread looped on `sleep/yield`, its
  longest wait between two turns 5 to 8 ms; the chunks found exactly what one call over the whole masked text
  finds (499 ranges).
- **The caret's word** (#397, as on `text%`): a misspelling the caret is in or against when its batch arrives
  is withheld; any transaction that leaves the caret outside it draws it; an edit to it drops it. Check
  Document Now flags it anyway.
- **Inside an edit group** nothing is dispatched to the shared state (the group's end dispatches from where it
  began, so a transaction in between would be lost): a request waits for the next pause, a batch is queued again
  behind the group. The group's one transaction maps the field like any other.
- **Suggestions, Learn, Ignore, Check Document Now.** The view had no right-click: it now takes a right-click (or
  a Control-click), selects the word under the pointer unless the click is inside the selection (as
  `buffer.rkt`'s `context-click-at!` does), and calls the handler `ui/context-menu.rkt` sets
  (`set-view-context-handler!`), which pops up the same menu a `text%` tab gets: the providers' groups (the
  guesses, Learn Spelling, Ignore Spelling) and the registry's items for the tab's Language. A guess replaces the
  word through the document's `insert`: **one transaction, one undo step**, the caret after the word, the mark
  gone with the word. Learn drops the word from every tab (an effect matching the marks' text) and tells the
  checker; Ignore keeps the word for that document (the worker skips it in later checks) and drops it. A batch
  arriving after either drops the word too (the job had the words of when it was made). **Check
  Document Now** on an engine tab runs the same check on the GUI thread, all at once (an explicit command, which
  then selects the next misspelling and says how many there are), through the same request and result effects.
  With Check Spelling While Typing off it counts and selects but leaves nothing drawn, as on `text%`.
- **The setting** (`check-spelling-while-typing`) off resets every engine tab's field (nothing drawn, the whole
  text dirty, any check cancelled); on again, they are checked. A tab larger than `large-file-threshold` (counted
  in the engine's text: its tab's `text%` is empty) is not checked, as on `text%`.
- **The view's mark styles, made general** (`text-engine/mark-style.rkt`, pure, so a field and `rackmac/api` can
  build specs without the view; #544's extension decorations use them). **A `mark` decoration's spec is one of:**
  - `'match`: Find's match, a `match` wash under the text; the current match (the selection exactly on it) the
    `match-current` wash and a 2 px outline in `warning`, drawn as the match, not as a selection.
  - `'spelling`: a misspelling, a wavy underline in `error` (rust ink), as `spell.rkt` draws on `text%`.
  - a `mark-style`, made by `(make-mark-style #:background role #:underline u #:underline-color role)`:
    `#:background` a `ui/tokens.rkt` role or `#f` (default) for a wash under the text; `#:underline` `#f`
    (default), `'straight` (1 px) or `'wavy` (2 px from crest to trough); `#:underline-color` a role (default
    `accent`). Roles are checked when the style is made (an unknown one raises there); a struct made by hand with
    an unknown role, and any other spec, is drawn as a `match` wash, never raising while the view paints. Styles
    are transparent structs, so equal styles are `equal?`, which the view's row comparison needs.
  - an immutable `hasheq` with `'kind 'extension`, the shape #544's extension decorations carry: any of
    `'background` (a role), `'underline` (`'line` or `'wavy`) and `'color` (the underline's role, `accent` by
    default), read as the `mark-style` with those fields (and drawn as a `match` wash if a role is unknown).
  Washes are drawn under the text and the selection over them; underlines over the text, just under its bottom
  (through the descenders, as other Mac apps draw a misspelling), inside the row's band, in the token's exact
  color (unsmoothed). An underline stops at the row's last character; a wash reaches past a line break, as a
  selection does. Only Find's `'match` can be the "current match": before this, a selection exactly on *any* mark
  was drawn as a current match, so a misspelled word double-clicked lost its selection fill.
- **`document.rkt`:** only the extension list of `make-engine-state` changed (`spell-marks-extension` added);
  `view.rkt` re-exports it, so no `require` changed there. Its comment above still names only undo, folds and
  Find's matches.
- **Tests.** `tests/text-engine-spell-test.rkt` (26 cases): the field alone (the first check; an edit
  moving, dropping at an edge and keeping a comma's neighbour; a result for an older state mapped forward through
  two edits, the edited word dropped, a stale token ignored; batches replacing their lines' marks; the caret's
  word held and released; Learn, Ignore, reset; a request and a result between two keystrokes leaving them one
  undo step; whole-line regions); the mark styles (Find's, spelling's, an extension's, validation, its roles
  exactly `ui/tokens.rkt`'s); the worker (chunks of whole lines, a long line cut at a
  space, offsets into the text, ignored words, the checker on the worker's thread, cancelling); and on engine
  tabs in the hidden main window: misspellings shown as `'spelling` marks with nothing modified and no undo step;
  **typing never waits on the checker**, twice: with a checker blocked on a semaphore the GUI thread types five
  keystrokes and edits into a flagged word, all applied while the check is still in flight, the checker never on
  the GUI thread, and on release the snapshot's result is mapped through the typing (a word found moved, the
  edited one dropped, then rechecked); and with a checker that spins 1.5 s without yielding, thirteen keystrokes
  end before it does (Racket preempts the worker); misspellings following edits and undo; the right-click menu
  built for an engine view (the word selected, the guesses, Learn and Ignore, the editor's items; a guess
  replacing in one undo step, the caret after it; a click inside a selection keeping it); Learn, Ignore (also
  through a later check, and while a check is in flight) and Check Document Now (enabled, the caret's word
  flagged, the next one selected; with the setting off, counted and selected, nothing drawn); the setting off
  and on; macOS's NSSpellChecker on the worker (above; skipped elsewhere); a `text%` tab and a Markdown file left to `spell.rkt`; and the view's pixels (a wavy
  underline in `error`, three pixel rows high, in light and dark, with no wash; a selected misspelled word still
  drawn selected; an extension's background and straight underline; a frame drawn in rows equal to one drawn
  whole, at 1x and 2x, through a check, an edit into a flagged word and a reset). `tests/spell-test.rkt` passes
  unchanged; `text-engine-features-test` now expects Check Document Now enabled on an engine tab.
- **The whole suite**, one file at a time with the setting off (its default), after `raco make` of every module
  under `rackmac/` and `tools/`: 186 files under `tests/` and `rackmac-text/tests/`, every one passing, 2,130 test
  cases; thirteen are helpers with no tests, and the Docling corpus checks were skipped as usual. No log holds a
  contract violation. (An earlier sweep had `docx-view-test` and `window-render-test` fail once each under load;
  both passed alone, and in this one.) The setting on is covered by the files that turn it on themselves.
- **Deferred.** The request checks the dirty ranges' whole lines, so an edit to a long single-line text
  rechecks the whole line (a 5 MB one-line file: every chunk, after each pause); checking only the words around
  the edit is the next step. A batch replaces marks by filtering the whole decoration set when its lines held
  any (O(marks) per batch); an edit does so only when it touches a mark (it looks near each replacement first). The words Ignore keeps live as long as the engine document does: a reload makes a
  new one and forgets them, as it forgets the marks (they are found again).
- **Not verified:** the real checker in the running app (one test runs it on the worker; every other runs the
  fake); the underline in a shown window (only drawn offscreen
  through `render-frame`, through the tests' pixels); a right-click by mouse (the menu is built from the view's
  `context-click-at!` and never popped up); no keystroke was sent. Misspellings with Word Wrap off and sideways
  scrolling were neither drawn nor tested.

**Phase 3, step 5, built 2026-12-13 on branch `claude/te-api-544-5ee058` (#544): the engine in the extension
API.** Plan item 6 below. What core has, extensions now get through `rackmac/api`, each export with a contract and a
comment saying what it does (the repo has no docstring registry for functions yet, `api-docs` in the roadmap; the
comments follow `buffer-api.rkt`'s convention), and the same calls give the same results on a `text%` tab and an
engine tab, so an extension never asks which engine it is on.

- **Markers** were already exported (Phase 0 on `text%`, step 2 on the engine): `make-marker` at a position with
  `#:side`, `marker-position`, `marker-buffer`, `marker-side`, `delete-marker!`. Nothing changed in them; the
  example's bookmark uses them, and a test runs them on both engines. `map-position`, the pure rule for one
  insertion or deletion on `text%`, moved from `buffer-api.rkt` to `extension-marks.rkt`, which marks share.
- **Decorations: named sets of `mark` ranges.** `set-buffer-decorations! name ranges [buffer] #:style` replaces
  set `name` (ranges inside the text; an empty range makes no mark), `clear-buffer-decorations!`,
  `buffer-decorations` (the ranges now, mapped, sorted), `buffer-decoration-style`, `buffer-decoration-names`.
  `register-decoration-set! name #:style`, called while an extension loads, gives the name a default style and
  ties it to the extension: unloading it clears that set in every open tab (sets made by an extension's commands
  are made outside its loading, so tying each set to the extension that set it was not possible; the name is
  what is owned). Not an edit: no undo step, nothing modified. Mapping by §4.3's rules on both engines: text
  typed at an edge is outside, inside is inside, a range whose text is all deleted is dropped and Undo does not
  bring it back; a reload drops every range. **On engine tabs** a set is `mark` decorations in one state field
  (`text-engine/ext-marks.rkt`, pure: name → style and decoration set; one effect sets, clears or carries; one
  provider merges every set, remembered per field value), which the view already draws, as every provider's
  marks. **On `text%` tabs** `extension-marks.rkt` keeps the sets per tab, maps them on `'text-edited`, and paints
  them on `buffer.rkt`'s hooks, a wash on `'paint-document-background` (`find-highlight.rkt`'s
  `paint-match-wash!`) and an underline on `'paint-document`, split per line, wrapped rows included (Find's
  wash skips a match that wraps). The names are not §7's `define-decorations`, which stays the name for the
  state → decoration set provider of #547.
- **The spec a mark carries** is its set's style, an immutable `hasheq`: `'kind 'extension`, and any of
  `'background` (a theme token: a wash), `'underline` (`'line` or `'wavy`) and `'color` (the underline's
  token, `'accent` by default); `decoration-style` makes one, and a bare token name means a wash in it. The
  default is a wash in `'line-highlight`. It is never `'match`, which the view takes for Find's. `text%` tabs
  draw all of it; the engine's view, until #545 makes its spec-to-style mapping general, draws any spec that is
  not `'match` as a `match` wash, so an extension's underline shows there as a wash for now. If #545 settles
  on another shape, mapping this hash onto it is one function in `ext-marks.rkt`. Noted for #545 (not changed,
  `view.rkt` is theirs): the view's `current?` treats any mark exactly under the selection as Find's current
  match, so an extension mark that equals the selection hides the selection's fill.
- **Edit groups.** Inside `call-with-edit-group` an engine document applies edits to a pending state and then
  dispatches one transaction from the group's start, so a set made inside the group would be lost. The one
  hook in `text-engine/document.rkt`, besides line 29's extension list (now with `ext-marks-extension`) and its
  `require`: `current-state` (the state reads see, the pending one in a group) and `dispatch-effects!` (an
  effect-only transaction, onto the pending state inside a group), in a block after `group-marks?`; and in
  `end-group-now!` two lines that add `ext-marks-carry`'s effect (the field's end value, already mapped through
  each edit of the group) to the group's transaction, as Find's marks are carried. A test fails without it.
- **Document providers** (PLATFORM-DESIGN §10.3, proposals 1 and 2): `rackmac/api` exports `codec` (and
  `codec?`, `codec-load`, `codec-save`), `document<%>`, `document-view<%>`, `attach-document!`,
  `detach-document!`, `buffer-document`, `basic-document%` and `basic-document-of`. `basic-document%`
  (`basic-document.rkt`) implements `document<%>`, `document-view<%>` and the three methods core sends
  unchecked, with working defaults: no selection and no text editing, no undo, the visible text the view's rows
  (cells joined by a tab), Save through the tab's `file-bytes` (the codec's save half, which must therefore
  not ask the document for `file-bytes`), the modified flag kept in step with the tab's, an edit version that
  `changed!` raises, the tab's own `text%` emptied and locked (no mirror). **Leaving the Language** (another
  Language chosen, Save As under a name another claims) puts the file, as the old Language's codec writes it,
  into the tab's `text%` as text, unlocked, with the modified state, and lets the document go, as
  `lang-plain-text.rkt` does for the engine; without it the tab stayed empty and locked and Save wrote an empty
  file (found by trying it). **Its view is described, not drawn**
  (owner, 2026-12-13, §10.5 question 6): the extension overrides `describe-view` to return a panel view
  (`panel-table-view` and the rest) and `view-actions` to return `panel-action`s, and `make-view` builds a
  `panel-view%` of it (`panel.rkt` gained `make-document-panel`, an unregistered panel). The interface itself
  (`document.rkt`'s `document<%>`) is unchanged: the three unchecked methods are stated by `basic-document%`, not
  added to the interface.
- **The examples** (`docs/examples/`), each using only `rackmac/api`: `bookmark-and-highlights.rkt` (Set
  Bookmark, a marker with `'before`, whose line is washed by one decoration set; Go to Bookmark; Highlight
  Selection Everywhere, a second set; Clear Highlights) and `key-value-document.rkt` (a `.kv` file of `key =
  value` lines opens as a two-column table through a codec and a `basic-document%` subclass, with a Sort by
  Key action; unchanged, it saves the bytes it read).
- **Tests.** `tests/extension-api-test.rkt` (29 cases) loads both examples with `eval.rkt`'s `load-extension!`
  through the `rackmac/api` collection, as Rackmac loads any extension, and runs each text body on a tab opened
  with the setting off (`text%`) and on (the engine): the bookmark through edits; markers' sides, deletion
  around them, undo and dropping; the highlight commands; mapping at edges, inside, deleted, shrunk, and
  undone; replacements over a mark, over each edge, at each edge, a group that deletes and types at an edge, and
  typing over a selection equal to a mark, each then undone (`text%` sees a replacement as a deletion and an
  insertion, the engine one change set: the results are the same); a set made inside an edit group, mapped through its later edits and its undo; several sets, replacing,
  empty ranges and styles; contract errors; a reload; refusing a tab that is not text; `text%` pixels (the wash
  and the underline drawn, nothing modified, cleared); `paint-underline!` alone; the engine's view drawing a set
  and the frame as before once it is cleared; unloading the example clearing its set on both engines and leaving
  another's. For the provider: a `.kv` file opens with the described view in the editor's place, no copy in the
  tab, every command's state and status segment computed over it with nothing raised, Save byte for byte, the
  action modifying and Save writing the model, a tab switch keeping the view, closing releasing it; and
  `basic-document%`'s defaults alone; a `.kv` tab leaving its Language, unsaved, and saved as text. `tests/seam-test.rkt` and `tests/text-engine-seam-test.rkt` now take
  `attach-document!`, `detach-document!` and `buffer-document` from core, not the API (the API's are new,
  contracted bindings, so importing both clashed).
- **The whole suite**, one file at a time with the setting off (its default), after `raco make` of every module
  under `rackmac/` and `tools/`: 184 files under `tests/` and `rackmac-text/tests/`, every one passing, 2,130
  test cases (2,133 with the three added after it: the replacements, the Language left, and this file re-run
  with the 13 others that require `rackmac/api` or test the engine, all passing); eleven are helpers with no tests, and the Docling corpus checks were skipped as usual. No log holds
  a contract violation or a stack trace. The setting on is covered by the files that turn it on themselves,
  this one included.
- **Not done (named in §10.3, not in #544):** `define-mode #:kind` and `active-kind` for a registered kind (a
  provider's tab answers `'text` to the menus today); moving the CSV grid onto the exported names; adding the
  three unchecked methods to `document<%>` itself; a painted view (the owner's decision: later, if ever).
  Transaction filters, listeners and state fields for extensions are #547.
- **A gap closed when #545 merged (2026-12-13):** Highlight Selection Everywhere marks the selected text too, so on
  an engine tab on this branch alone the selection's fill disappeared right after the command (the view's `current?`, above); on
  `text%` it shows. #545 fixed `current?` (`886afe0` on `claude/te-spell-545-d1aba4`: only `'match` marks are
  Find's current match), and from `d906a44` its `text-engine/mark-style.rkt` draws this item's hasheq spec as it
  is (background, straight or wavy underline, color), so with both merged an extension's underline is drawn as
  an underline on engine tabs too, and nothing in `ext-marks.rkt` needs changing.
- **For the lead's merge:** besides the files this item owns, it changed `rackmac/panel.rkt` (one export,
  `make-document-panel`), `tests/seam-test.rkt` and `tests/text-engine-seam-test.rkt` (imports only), and in
  `text-engine/document.rkt` the `require`, line 29 and the hook above. Spell check's write-up was
  also "Phase 3, step 4"; it kept 4 and this item became step 5 when both merged (2026-12-13).
- **Not verified:** a decoration across a soft-wrapped row on `text%` was never drawn (the per-row rectangles
  are computed, not looked at); nothing was seen in a shown window; the pixels were drawn offscreen (`print-to-dc` on a
  `text%`, `render-frame` on the engine's view). A provider's view was never focused or clicked, and its Copy
  (the selected row to the system clipboard) was not run. Decorations with Word Wrap off on an engine tab, and
  thousands of ranges in one set, were not measured.

**Phase 3, step 6, built 2026-12-14 on branch `claude/te-autosave-554-30df07` (#554, Wave D's D2): autosave,
recovery and session restore on the state.** Plan item 4 below. The second reader of a snapshot off the GUI thread
after spell check, and the first that writes a file.

- **The autosave of an engine tab encodes nothing on the GUI thread.** The timer (`recovery.rkt`, unchanged: a
  debounced one-shot per tab) now asks the engine's document for `backup-source`: the state's immutable text and
  the caret, O(1). A worker thread (one per write, one write per tab at a time) writes them to a temporary file in
  the recovery folder, private (0600) before any text goes in; it posts back with `queue-callback`, and the GUI
  thread renames the file into place and only then records the tab's recovery id (still "proof that a backup is on
  disk"). A timer that fires while a write is in flight marks the tab, which is written once more when it ends.
  **A write made stale meanwhile is never put in place:** each tab has a generation, raised by
  `forget-buffer-snapshot!` (Save, Don't Save, closing unmodified) and by a synchronous `snapshot-buffer!`; a write
  that ends under an older generation deletes its file. `snapshot-buffer!` stays synchronous for its callers
  (`external-change.rkt` wants the backup on disk at once) and writes the same format. `text%` tabs are as before.
- **The backup keeps the text and the encoding apart.** A snapshot has a tenth field, `format`: `#f` (every tab
  but the engine's, and every snapshot written before it) or `(list encoding eol byte-count)`. With it the file is
  the snapshot's datum (its `text` written as `""`), a newline, then the text as UTF-8, `byte-count` bytes, read
  back to the end; a payload shorter or longer is a damaged file and is moved aside like any other. The text is
  never encoded as the file is, so **a Latin-1 file holding a character Latin-1 lacks has a backup** (before, the
  backup was the codec's bytes, `buffer.rkt`'s `backup-contents`, and failed as Save does). Snapshots of 7 and 9
  fields still read. A Rackmac from before this reads a 10-field snapshot as damaged and moves it aside (kept, not
  deleted).
- **Restore builds a state with the caret.** The Language registers its restorer with recovery
  (`register-backup-restorer!`, so `recovery.rkt` does not load the engine): `lang-plain-text.rkt`'s
  `engine-restore!`. Over a reopened file, the document's new `restore-text!` replaces the text in one transaction
  whose selection is the backup's caret, so one Undo returns to the file's text, as a restore into `text%` does.
  With no file to reopen (it changed or went since: a document with no file), a new state is built with the
  caret (`make-engine-state`'s `#:caret`) and the backup's encoding and line endings, so Save As writes the file as
  it was. With the setting now off, the backup comes back as an ordinary `text-mode` tab with the same text, caret
  and encoding. **Session restore** already put the caret back through the document; a view made after that (the
  tab shown later) started at the top: `make-view` now shows a caret that is not at 0 once the view has its size.
- **Thread or place: a Racket thread suffices, measured.** The criterion, set before measuring: the GUI thread's
  longest wait while a 100 MB file's backup is written stays under one frame at 60 Hz (16 ms).
  `tools/autosave-measure.rkt [MB] [RUNS]` opens a generated file (89 million characters, Latin, accented and
  Japanese) in an engine tab headless and runs the real `autosave-buffer!` while a loop of 1 ms `sleep/yield`
  stands in for the event loop. Apple silicon, other sessions' tests running beside it, three runs:

  | | run 1 | run 2 | run 3 |
  |---|---|---|---|
  | today: the tab's backup encoded and written on the GUI thread | 2,107 ms | 1,907 ms | 1,931 ms |
  | worker: `autosave-buffer!` returns in | 0 ms | 0 ms | 0 ms |
  | worker: the backup on disk after | 2,013 ms | 1,934 ms | 1,956 ms |
  | worker: the GUI thread's longest gap (99th percentile) | 12 ms (2) | 3 ms (1) | 7 ms (1) |
  | worker: the collector's share | 8 ms | 7 ms | 8 ms |
  | a place: handing it the text, on the sender | 285 ms | 255 ms | 282 ms |

  What makes the thread enough is **how it writes**, not the thread: a Racket thread is preempted at safe points,
  but one large primitive (flattening 100 MB to one string, `write` escaping it, `string->bytes/utf-8`) runs to its
  end, and a large allocation brings a collection that stops every thread. A first trial on a worker thread that
  flattened the whole text and `write` it (as `write-snapshot!` does) held the ticker for 111 ms at 100 MB; the
  shipped writer takes 64K characters at a time (`text-ref-string` of a slice, `write-string` to the file, a
  `(sleep 0)` between slices), so no step is large and the garbage stays small. **A place is not needed**: the
  thread meets the criterion. Nor is it free: a rope cannot cross a place channel shared, so handing a place the
  whole text costs the sender a copy (255 to 285 ms above, worse than the thread's longest gap); a scratch trial
  sending it in 64K-character slices from a thread kept the gap at 2 ms (1.2 s for the transfer alone, nothing
  written), which is the thread's slicing again plus the copies. **For S5 (large files):** the same applies to any
  whole-document pass moved off the GUI thread: in slices on a Racket thread, never one large primitive.
  **Still on the GUI thread:** the synchronous `snapshot-buffer!` (`external-change.rkt`'s backup before a reload,
  the same writer run in place); reading every backup's whole payload at launch (`list-snapshots`); and opening
  the 100 MB file, 4.2 s (decode, one `string->text`), which is S5's to move. Writing the payload as raw bytes
  needs a reader of a rope's slice as UTF-8 bytes, which `rackmac-text` does not export (`text-ref-string` decodes
  and the port encodes again); a ranged `text-write-bytes` would roughly halve the write. Not done here.
  **Not measured:** whether Racket CS's collections pause other places too; a busy event loop (the ticker was an
  idle `sleep/yield` loop); a slow or network disk (a local SSD here).
- **Tests,** each run with the setting on and off: `tests/recovery-engine-test.rkt` (11: the worker writes it and
  the GUI thread only takes the text, the state's caret; a Latin-1 file with 契約 in it, its backup, the
  synchronous path, restored over the reopened file with the caret, the encoding and one Undo to the file's
  text; Save while a write is in flight leaves no backup and no temporary file; an edit during a write is written
  again; the detached restore; the setting off; an emptied document's backup (an empty payload, which a first
  version took for a damaged one); a damaged payload moved aside; a 9-field snapshot; session
  restore's caret shown by a view made later (fails without `make-view`'s change); a 10 MB backup with the GUI
  thread's longest gap under 250 ms, which prints its numbers). `tests/crash-test.rkt` gains three cases with a
  real SIGKILL: a `.txt` in the engine, the Latin-1 file, and a backup from the engine recovered with the setting
  off; the headless worker (`recovery-worker.rkt`) now loads the engine's Language, edits and reads through the
  document, and says which engine each tab used, so a case cannot pass on `text%` by accident.
  `tests/find-row-test.rkt` builds snapshots with the new field.
- **For the lead to check live:** a crash (`kill -9`) with an engine tab modified, and its recovery; a Latin-1 file
  with a character Latin-1 lacks typed in, autosaved, crashed and restored (Save then says it cannot encode it, as
  before); quitting with an engine tab scrolled far down and relaunching (the caret and the scroll come back).
  **Not verified:** nothing was seen in a shown window; the view's scroll to the caret was checked through its
  `get-top` in the hidden window, not looked at.

**The plan for the rest of Phase 3**, each step behind the same setting, each with its tests run with it on and off:

1. **The seam dispatches to the state.** `buffer-api.rkt`'s functions (length, substrings, `replace-range!`,
   `call-with-edit-group` as one transaction with one history step, the selection, lines, `goto-line!`) and its
   markers (mapped through each change set with `changes-map-pos`) work on a `text-model<%>` document; then the
   document claims `text`, and the gates open feature by feature, the line tools first.
2. ~~**Find's highlights.**~~ Built as step 3, above: the matches are a `mark` decoration set in a state field fed
   by the find bar, which the view draws under the text; `find-highlight.rkt`'s paint hook is needed only for
   `text%` tabs.
3. ~~**Spell check.**~~ Built as step 4, above: a worker thread reads a snapshot (`editor-state-text` is
   immutable: nothing locks) and returns misspellings as ranges; a state field maps them through later changes
   and drops those an edit touched; the view draws them as a `mark` decoration (a wavy underline); the
   right-click menu's suggestions replace through one transaction.
4. ~~**Session restore and recovery onto the state.**~~ Built as step 6, above. Autosave snapshots the immutable text on the worker, not on the
   GUI thread (today `'text-changed` → a timer → `backup-contents` encodes the whole text); the backup keeps the text
   and its encoding apart, so a Latin-1 file's backup never fails; restore builds a state, with the caret.
5. **Code files.** The code face, unwrapped; syntax coloring as `mark` decorations from the lexer over the changed
   lines (`highlight.rkt`'s lexers, read through the state); indentation and Toggle Comment once step 1's `text` is
   claimed. Then several views of one document (splits), which the state already allows.
6. ~~**The engine in the extension API**~~ Built as step 5, above. (Added by the owner, 2026-12-13: "Yes, add it"; DESIGN.md principle 4,
   "nothing is privileged"). What core now has, extensions get through `rackmac/api`, with contracts and docstrings
   (principle 6): markers (create one at a position with a side, read its position, follow it through edits, drop
   it); decorations (a named set of `mark` ranges an extension sets on a document, mapped through edits, drawn by the
   view, the way Find's highlights are); and document providers, as PLATFORM-DESIGN §10.3 proposes (export `codec`,
   `document<%>`, `document-view<%>`, `attach-document!`, and a `basic-document%` with working defaults). On `text%`
   tabs the same functions work through the seam's existing markers and paint hooks, so an extension never asks
   which engine a tab uses. Proved by an example extension under `docs/` (a marker-based bookmark and a decoration
   set) and tests run with the setting on and off. It touches `rackmac/api.rkt` and the seam, not the view or the
   find bar, so it can run beside steps 3 to 5.
   **Decided (owner, 2026-12-13):** Wave C runs this item, step 3 (spell check) and the chrome's palette side by side;
   transaction filters, listeners and state fields for extensions are **a separate piece after this one**, once
   markers and decorations have settled the API's shape; document providers describe a panel and do not draw their
   own view (PLATFORM-DESIGN §10.5 question 6). Spell check owns the view's mark styles (`view.rkt`'s spec-to-style
   mapping, made general); this item does not edit the view.

**Done when** (Phase 3's, above) the whole suite passes with the setting on and off and the owner's week finds no lost
text; the owner's week is the check of this step too.

**Phase 4: Markdown moves (large).** Folds and the front-matter summary become `replace` decorations (a section fold then survives an edit inside it),
checkboxes become `replace` decorations with a click handler, image previews become widgets, and the formatted styles
become `mark` decorations from the parser. Then `buffer%` stops being a `text%`, and the derived-text tabs of the `.docx` and
CSV models read the state instead of a mirror. **Done when** the setting is removed.

**Phase 4, F0, built 2026-12-16 on branch `claude/charming-torvalds-4ccdac` (Wave F, the old 2026-12-13 plan §2.3): the view
draws `replace` decorations, widgets and text in several sizes.** A design and a working spike, behind Settings →
Experimental. With the setting off nothing changes: Markdown opens in `text%`, and a plain-text engine view lays out
and draws as before (below, "Plain text unchanged").

*The setting and the Language.* `text-engine-markdown` ("Open Markdown notes in the new text engine (preview)",
category Experimental, `rackmac/lang-markdown-engine.rkt`) defaults to off **whatever `RACKMAC_TEXT_ENGINE` says**, so
`tools/sweep.rkt --engine` still opens Markdown in `text%`. On, a file Markdown claims opens in `markdown-engine-mode`
("Markdown (new engine)"): `buffer.rkt` gained `set-engine-claimer!`, the twin of the plain-text claimer for a file
another Language claims without a codec; `lang-plain-text.rkt`'s codec, backup restorer and "leaving the Language"
hook take a document kind and a list of engine Languages (`register-engine-mode!`), so the Markdown Language reuses
them with the kind `'markdown`. Its structure field gets Markdown's provider (S2). The document is an
`engine-document%` of kind `'markdown`, whose state has plain text's extensions and Markdown's own
(`engine-extensions 'markdown #:with '(plain-text)`), shown in a **decorated** `text-view%` (`decorated? #t`), with
the note's folder as `resource-dir` for pictures.

*The model as built.* Nothing in `rackmac-text` changed: the four kinds of §4.3 were already there. What the view
does with each:

| Kind | Spec | Drawn | To the caret |
|---|---|---|---|
| `mark` | a `text-style` (`view-kinds.rkt`: size multiplier, bold, italic, face `'mono`/`'prose`, color role) | as the text's own font and ink: the layout measures the run in that font | nothing: ordinary text |
| `mark` | anything else (Find's `'match`, `'spelling`, a `mark-style`) | as before: a wash under the text or an underline over it | nothing |
| `replace` | a symbol, or a list or vector whose first element is a symbol: the kind | by the kind registered under that name (`register-replace-kind!`: width, draw, optional click); a spec with no registered kind as the "…" chip, as folds were | one unit: never inside (below) |
| `widget` | as `replace` | by its kind (`register-widget-kind!`: size, draw) as a block below the row holding its position; that row is taller by it | none: it takes no position |
| `line` | | not drawn yet (F5 needs it: below) | |

Specs are plain data, compared with `equal?`: the frame is patched row by row where a row's spec changed, and the
layout is rebuilt when a decoration set changes, so a spec made fresh each transaction (a closure) would redraw and
relayout everything on every keystroke.

*The layout as built* (`layout.rkt`). A row now has its own height (`row-h`), its text band (`row-text-h`, the caret's,
the selection's and the marks' height), its baseline (`row-base`) and its widgets; a seg has a font and a color. The
fonts on a row share one baseline: the band is the leading (1.25) times the tallest ascent plus the deepest descent,
the baseline half the leftover below its top plus that ascent, each run drawn at the baseline less its font's ascent.
A row in the lay's font alone, with no widget, takes the old values exactly (`line-h`, `text-dy`). Widths come from
a per-character cache per font; `racket/draw` draws a run as the sum of its characters in a bold heading face too
(tested). Text styles reach the layout as disjoint runs (overlapping marks merged outer to inner, as `md-style.rkt`'s
role stack folds), looked up by binary search, as folds are. Replaced ranges keep their spec (`state-replaces`);
where two overlap or nest they are one unit drawn by the one that starts first (a fold over a checkbox is a fold).
A widget strictly inside a replaced range is not drawn.

*The view as built* (`view.rkt`). Everything that assumed one row height now sums rows: the rows shown, the frame's
row positions, hit-testing, scrolling (the content's movement is the heights of the rows passed, so the moved frame
stays exact), bringing the caret into view (a row taller than the view is put at the top, with no loop), the dirty
rows of a patched frame (each with its own height) and the underline's place (per row). A decorated view's frame
image is six line heights taller than the view (two for plain text), so a heading cut by its edge is off screen; and
when a scroll moves the frame down, the row the image's bottom edge now cuts is drawn again where it is, because
`racket/draw` draws a cut row differently from the same row whole (§8, Phase 2) and a tall row (a picture) reaches
from the margin into view on the next scroll (found by the new frame test; not done for plain text, whose frames
are kept exactly as they were). A click on a replaced range whose kind takes clicks calls the kind and dispatches
its edit as one transaction with user event `'toggle`, which history never joins to typing: one undo step, the
selection mapped, the caret where it was. A Command-click in a decorated view goes first to
`set-view-command-click-handler!`'s handler, for F3's links.

*Never inside a replaced range.* One choke point: `doc-dispatch!`, which every transaction from the view, the
document (commands, the seam, Find, Undo's restored selection, an extension) goes through. When the new selection has
an end strictly inside a replaced range, a second, selection-only transaction moves it out before any view or watcher
hears of the change, so they see one change. A caret goes to the edge it was moving toward (from the old caret: right
to the end, left to the start), so Option-arrow and a click beside a box never stick; a selection's head goes outward
from its anchor and its anchor outward from its head, so a selection that reaches into a replaced range takes all of
it. **Find**: a match partly or wholly inside a replaced range selects the whole unit (a match inside a checkbox
selects `[x]`). Whether Find opens a fold to show a match inside it instead is F2's to decide, by unfolding before it
selects. Copy copies the source text (`[ ]`, the folded lines), and what is saved is the text: decorations are never
in it (tested byte for byte, CRLF and UTF-8 kept).

*The spike's three features*, one file each (who owns them: below). `line-decorations.rkt` keeps a decoration field
line by line: a transaction maps the set through its changes and rescans only the lines it touched, one line at a
time; when those lines hold what they held (typing in prose, or inside a heading), the mapped set is kept as it is,
and only otherwise is the set filtered (O(n) in its decorations: 2.1 ms a keystroke at 2,140 in the 3 MB note before
this skip, 0.2 ms after, plain text's own cost). A property test checks the kept fields against a state built afresh
after each of 400 random edits (and, once, 6,000 over ten seeds); it found a bug the first version had (two touched
lines scanned as one, so a heading split by a new line kept its old mark).

- `md-engine-styles.rkt`: ATX headings as `text-style` marks at `doc-style.rkt`'s sizes (1.6, 1.35, 1.15), bold, in
  `heading`, their `#`s in `text-2`; prose at the centered measure (`prose-wrap-width`, the view's font).
- `md-engine-folds.rkt`: `section-range` and `fold-section-transaction`, a fold over the section under a heading,
  through the fold field: drawn as the chip, stepped over, surviving an edit inside it.
- `md-engine-inline.rkt`: a task's `[ ]`/`[x]` as a `replace` of kind `'checkbox`, drawn as a box (ticked in
  `accent`), whose click changes the one character between the brackets; a line holding `![alt](path)` gets a widget
  of kind `'image` at its end, the picture scaled to the measure and at most 280 px tall (a quiet box when it does not
  load), cached by path and modification time.

*Tests.* `tests/text-engine-f0-view-test.rkt` (16 cases, headless): a checkbox is a replace; the caret walk over it
both ways; a caret, a selection, an anchor and a Find match put inside go to its edge; a click beside it is never
inside; a click ticks it as one undo step and is not joined to typing; a Command-click reaches the hook; a picture's
row height, a wide picture scaled, a missing one, a click on the picture lands on its line, Down skips it, it follows
its line and goes with it; three heading sizes, body rows at the plain height, the centered measure, no wash under a
heading; two fonts on one row on one baseline with exact widths; the line fields equal a fresh scan after random edits; a section fold; frames moved and patched equal to
frames drawn whole at 1x and 2x through scrolls, typing, a new heading and a click; the setting off by default, off
opens `text%`, on opens the engine and saves the same bytes. Offscreen images: `racket tools/window-render.rkt --set
text-engine-markdown NOTE.md` (`--set` is new: a setting for one run). **Plain text unchanged:** the view and layout
of `HEAD` before this work, kept beside the new ones for the check (not committed), drew 126 frames (wrapped,
unwrapped, a fold, Find's marks, a selection, scrolls both ways, Page Down, typing, Command-arrows, a sideways scroll;
1x and 2x) identical pixel for pixel to the new ones, with the same top, caret and `position-at` everywhere.

*Measured* (`racket tools/text-view-spike/f0-bench.rkt`, Phase 2's method: 1100 by 800, 2x, a shown window that never
takes focus, driven through the view's methods; frames paced at 60 Hz, 16.7 ms the budget). The machine was busy
(load average 13.5 at the start, 54.5 at the end), so read the figures as Phase 2's C and D runs, not A and B.

| Note | Open | Scroll, 2 rows a frame (down / up), p50 ms, over | Scroll, a page a frame (down / up) | Typing at the end, p50 / p95, over of 300 | Typing in a heading, mid-note | In-process keystroke: dispatch / layout / frame at 2x, ms |
|---|---|---|---|---|---|---|
| One page (709 chars, 13 decorations) | 138 ms | 7.2 (2 of 30) / 11.4 (0) | 7.3 (0) / 10.0 (0) | 9.0 / 12.7, 1 | 11.1 / 13.6, 4 | 0.13 / 0.11 / 2.4 |
| 300 KB (5,263 lines, 214) | 220 ms | 8.3 (1 of 240) / 11.4 (0) | 12.9 (0) / 13.5 (3) | 22.6 / 24.9, 300 | 21.2 / 24.0, 294 | 10.0 / 0.21 / 2.9 |
| 3 MB (52,621 lines, 2,140) | 735 ms | 11.3 (2) / 9.0 (0) | 13.8 (3) / 13.7 (2) | 157 / 234, 300 | 158 / 241, 300 | 150 / 0.15 / 2.9 |
| 3 MB, structure on paragraphs | 695 ms | 9.3 (2) / 12.5 (0) | 15.1 (22) / 15.4 (45) | 16.7 / 18.6, 142 | 15.2 / 18.0, 36 | 2.4 / 0.17 / 2.7 |

A checkbox clicked (the page, 60 clicks): p50 11.4 ms, p95 12.9, 1 over. Jump to the end and paint: 10 to 15 ms in
every note. The transaction alone, in prose mid-note, plain-text state against Markdown's: 0.012 / 0.057 ms on the
page, 0.039 / 8.7 ms at 300 KB, 0.18 / 127 ms at 3 MB, and 0.24 / 0.23 ms at 3 MB with the structure on paragraphs:
F0's line fields cost what plain text costs; the rest of the difference is Markdown's structure provider. The
"dispatch" column is more than the transaction: it is `doc-dispatch!` with the view attached, and the view's
`doc-changed!` rebuilds the decorated layout's inputs whenever a provider's set changes, which a keystroke always does
(a set mapped through an edit is a new set). Of those inputs, `state-text-styles` sweeps every text-style mark: 1 to 2
ms at the 3 MB note's 2,140 marks (timed apart; the replaced ranges and the widgets take 0.05 ms each), most of that
row's 2.4 ms (the dispatch with no view attached: 0.18 ms). The marks nest (a heading's mark holds its `#`s' mark), so
a shortcut for disjoint marks does not apply; mapping the previous runs through the edit when only the touched lines'
marks changed would make it O(touched lines). That is a core item (F0b), small at these sizes, linear in the marks.

**Against Phase 2's criteria.** Opening passes everywhere (under 0.75 s, criterion 1's 2 s). Scrolling passes in
the page, the 300 KB and the 3 MB notes (medians 7 to 14 ms, at most 3 frames of 240 over); in the last row, a page a
frame drops 22 and 45 of 240, measured while the load rose to 54: Phase 2's accepted case (a screenful of new text a
frame, on the processor), here with larger heading fonts; to watch, not a reason for Skia now. **Typing passes in the
page** (median 9 to 11 ms, at most 4 of 300 over) and **fails in the large notes, because of Markdown's structure
provider, not the view**: its update reparses the whole note (8.7 ms at 300 KB, 127 ms at 3 MB), while the view's own
share, the layout and the frame, stays about 3 ms whatever the size (in-process column), plus the text-style sweep
above (1 to 2 ms at 3 MB, growing with the marks). With a cheap structure
(paragraphs) the 3 MB note types at a median of 15 to 17 ms under that load, about 6 ms of it in-process: the rest is
putting the frame on the window, which Phase 2 measured at a median of 8 to 11 ms under heavy load, so this row wants a
rerun on a quieter machine before it is called a pass. Making the provider incremental is F1's first task (brief below).

*F5, the Docling Reading view: it moves onto this view.* Read from `docling-view.rkt`: what it draws with `text%` is
headings in `doc-style.rkt`'s sizes (a `text-style`, the same sizes F0 draws), pictures and the "Page n" lines (widgets),
list markers and item heads (replace decorations), dimmed furniture (a `text-style` color), tables as a grid (a widget,
or rows of their own, as D5b's grid decides), comments (marks). Two things it needs that the view does not draw yet:
**space above a paragraph** (`doc-style`'s space-before) and **the label gutter** left of the text in Structure. Both
are `line` decorations (§4.3), which the model has and the view ignores. A view of its own would duplicate the rows,
the caret, the selection and the frame for those two. So: one view; the core draws `line` decorations (a row's extra
space above it, a label in a left margin) as a small core piece before F5, owned like the rest of the core (below).
What stays F5's: the rendering's text and its map back to the JSON (`docling-edit.rkt`), which a view does not touch.

*Who owns which part of the view, so F1, F2 and F3 run side by side.* The rule: **each piece owns its files; none
edits `view.rkt`, `layout.rkt`, `view-kinds.rkt`, `line-decorations.rkt` or `document.rkt`'s require list**, which are
the core and change only through the lead (one session at a time, as the chrome's shared files do). F0 already wired
every piece's file in: `document.rkt` requires `md-engine-styles.rkt`, `md-engine-folds.rkt` and
`md-engine-inline.rkt`, so a piece adds kinds, fields and providers inside its own file and registers them there.

| Part | Owner | What may change |
|---|---|---|
| `view.rkt` (all of it: rows, frames, scrolling, keys, the mouse, `doc-dispatch!`, the click and Command-click routes) | core (the lead) | nothing in F1 to F3; a piece that needs a new route asks for a core change |
| `layout.rkt` (rows, fonts, widgets, `state-replaces`, `state-text-styles`, `state-widgets`) | core | nothing in F1 to F3, except: the fold field at its top (`fold-effect`, `fold-field`) is **F2's** (an unfold effect, a spec of its own for a section fold) |
| `view-kinds.rkt` (the registries, `text-style`, `style-font`) | core | a new `text-style` attribute that only changes the font (a face, a weight) is **F1's**; anything drawn (strike) is a core change |
| `line-decorations.rkt`, `engine-extensions.rkt`, `document.rkt`, `lang-markdown-engine.rkt` | core | none by F1 to F3 |
| `md-engine-styles.rkt`; `mark-style.rkt` (a strike style for `~~`, if F1 wants it drawn like an underline) | **F1** | all |
| `md-engine-folds.rkt`, and the fold field in `layout.rkt` | **F2** | all; a replace kind of its own for a section fold or the front-matter summary |
| `md-engine-inline.rkt` | **F3** | all; the Command-click handler (`set-view-command-click-handler!`) is set here |
| `md-style.rkt`, `md-*.rkt` on `text%` | unchanged until F4 and G | read for reference only |

Two pieces never register the same name: kind names (`'checkbox`, `'image` are F3's; F2 picks e.g. `'section-fold`,
`'front-matter`), field names and engine-extension names (`'md-styles` F1, `'md-inline` F3, F2's own), priorities
in the `'markdown` range (F1 200 to 209, F3 210 to 219, F2 220 to 229).

*Draft briefs for the lead to file* (the plan's table format, then each brief):

| Piece | What | Depends on |
|---|---|---|
| F1 | Formatted styles as `mark` decorations (`text-style`, `mark-style`) from the structure field, for every role `md-style.rkt` knows; the Markdown provider's per-keystroke cost brought under budget on large notes; Formatted and Source as two decoration sets; the lens property tests as the oracle | F0 |
| F2 | Folds and the front-matter summary as `replace` decorations: fold and unfold by command and in the gutter, sections from the structure field; Find opens a fold it lands in | F0 |
| F3 | Checkboxes for every task state, image previews from the structure field (any image, not only alone on a line), links with Command-click and hover | F0 |
| F0b | The core draws `line` decorations: space above a row and a label in a left margin (for F5); the text-style runs kept incrementally (mapped through an edit, not swept from every mark); anything F1 to F3 asked the core for. **Asked so far (2026-12-16):** F2: a left-margin gutter the view draws and routes clicks to (the fold disclosure); a replace kind's `#:click` able to return effects (unfold), not only text edits. **As built (branch `claude/blissful-herschel-6da779`, after G1, not merged):** (1) *Line decorations:* `line-style` (`above` in body line heights, so it follows zoom; `label`; `label-color`) in `view-kinds.rkt`; a row that starts a line carries `above` and the line's specs (`layout.rkt`); the view draws the space and the labels (0.8x, right-aligned in the left margin, joined with " · " when several), and moves the text right only when the inset cannot hold the margin (centered prose usually can); Print and Export as PDF draw them too. (2) *The gutter* (F2): `register-gutter-kind!` (width, draw, click); a line decoration whose spec has a gutter kind is drawn in a column just left of the text (labels left of it); `gutter-at` and `click-gutter!` route a plain click there; the gutter does not print. (3) *Click results* (F2): a replace kind's or a gutter kind's click returns #f, a list of edits and `effect`s (one transaction; an undo step only with edits; the caret stays) or a transaction of its own (`click-result->transaction`). (4) *The text-style runs, kept:* `text-style-runs-update` maps them through each transaction and sweeps again only on the touched lines and where a provider says it restyled (`register-style-source!`: `'none`, `'lines`, or a procedure from the transaction to ranges; `line-decoration-extension` registers `'lines`, the core's folds, Find, spelling and extensions' marks `'none`; a provider that says nothing is swept whole when its set changes); the runs before and after the swept span are copied, shifted, not mapped. On a 3 MB note with 2,140 marks a keystroke's update is 0.01 to 0.04 ms against 0.7 to 2.2 ms for the sweep (busy machine). The row index is no longer dropped when only the touched lines restyle. (5) *Hover and the pointer* (F3): `set-view-hover-handler!` (view, position or #f, modifiers) returns the cursor ('hand, 'arrow, or the I-beam, now the view's default); asked on motion, on leave and when the modifiers change with the pointer still (Command polled every 100 ms while the pointer is in the view: Cocoa makes no key event of Command alone); Command-click is Ctrl off the Mac. (6) *Provider kinds* (F1): replaces, widgets and line decorations are gathered once per decoration set, and `register-style-source!`'s `#:kinds` lets a marks-only provider be skipped for them; F1's Formatted set (45,892 marks on a 300 KB note) then types in 1.2 ms at the end and 2.2 ms mid-note (p50, F1's merge measure; 65 ms before F0b). (7) *Strike:* `make-mark-style #:underline 'strike` (`mark-style.rkt`, outside the row's files), drawn through the text's middle; mark-styles (washes, underlines, strike) print. *Requests:* F1, F2 and F3 answered; built: F2's gutter from line decorations, drawn inside the inset, and effects in click results; F3's hover route and cursor; F1's kept runs, `#:kinds` and strike. Not built (tracked by the lead, #563, #564, #566): list and quote indents as line decorations, Source's uncentered measure, a rangeset range removal, widget clicks, `make-engine-state #:kind 'markdown` starting on Markdown's structure. The API is in the side-session notes folder (`F0b-core-api.md`). Tests: `tests/text-engine-f0b-core-test.rkt` (space above and the band, hit-testing and selection; several line-styles; the label in the margin and the inset; print with space and labels, without the gutter; the gutter drawn, hit and clicked with effects, with edits and effects as one undo step, and with a transaction; a replace kind's click with effects; the kept runs equal a sweep of every mark through random Markdown edits, with rows equal to a fresh view's; a provider's own ranges, and one that says nothing; the hover handler, its cursor and the gutter's arrow; providers declared by kind; strike on screen; mark-styles in print, not Find's matches). Not checked in the running app (Markdown in the engine is behind Settings > Experimental, and nothing registers a gutter kind or line-style yet). Sweeps after a full compile (rackmac, text-engine, ext, rackmac-text, tests, tools) on 22426c2: 193 of 193 files pass with the engine on (`racket tools/sweep.rkt --engine`) and 193 of 193 with it off. | F0; before F5 |

- **F1 brief.** Own `rackmac/text-engine/md-engine-styles.rkt` (and `mark-style.rkt` for a strike style). Replace its
  line scan with marks built from the structure field (`state-structure`, the provider's change report: restyle only
  the report's ranges), covering every role of `md-style.rkt`'s `apply-role` (emphasis, strong, code spans and blocks
  in `'mono` at the code size with the sunk background as a `mark-style`, links, tags, quotes, tables in mono, front
  matter, the heading keywords' colors) as `text-style`s, sizes from `doc-style.rkt`. **First, the cost:** with the
  structure field on Markdown's provider a keystroke costs about 8.7 ms in the transaction (a median of 22.6 ms a keystroke in a window) at 300 KB and about 127 ms (157 ms in a window) at 3 MB (F0's
  measurements; S2 found 12 to 30 ms at 300 KB, as today's `parser-reparse!` on `text%`), almost all of it the
  provider's update rebuilding the whole string and reparsing; F1 makes it incremental (reparse the changed blocks),
  or moves it off the GUI thread with the styles following a frame later, until typing in the 300 KB note is under
  16 ms. Formatted and Source are two decoration sets over the same text (a view-level switch, asked of the core if
  it needs one). Oracle: `rackmac-lens`'s property tests; every named style of `note-style-names` drawn the same size
  and weight as on `text%`. Do not edit `view.rkt`, `layout.rkt` or `document.rkt`. **Done when** a note in the engine
  looks like the Formatted view in `window-render` images (light and dark) and typing at the end of the 300 KB note is
  under 16 ms at its median in `f0-bench.rkt`.
- **F1 as built (2026-12-16, branch `claude/compassionate-jennings-42ac12`, not merged).** Two commits: the cost
  (`121316c`) and the styles (`30a0480`). **Outside the owned files**, because the first task needed them:
  `rackmac-markdown/parser.rkt`, `blocks.rkt`, `lines.rkt` and `structure.rkt`'s `md-update`; and one helper in
  `tests/text-engine-f0-view-test.rkt` (its documents now go on Markdown's structure provider, as a tab's do).
  - *The cost.* `reparse` now parses only a window of top-level blocks: the blocks the edit touches plus one
    unchanged block on each side, which widens to 3 and then 9 before the whole text is parsed. The block pass
    handles each line from the blocks the lines above left open, so the window is accepted when its first block
    is the old one unmoved and its last the old one shifted by the edit's size. The blocks before it are shared,
    those after it shifted (`shift-block`, inline trees kept), and the diff runs over the window alone. Two global
    things are guarded: reference definitions (the window must hold the same ones before and after; the refmap
    keeps each definition's node, positions included, so nodes after the window are shifted in it too) and an
    unclosed `---` at the top, which any later line can turn into front matter (then the whole text is parsed).
    `structure.rkt` builds the new string with one copy, not two. At 300 KB: the reparse costs 0.2 to 0.7 ms at
    the end and about 1 ms mid-note (it was 6.3); Markdown's whole transaction in the engine costs 0.52 ms (8.2).
    Oracles: `incremental-test.rkt` (2 x 10,000 edits; 200,000 each on seeds 7 and 99) and the new
    `window-test.rkt` (random edits in the 300 KB note `equal?` to a whole parse, the window path taken).
  - *The styles.* `md-engine-styles.rkt` reads the structure field's Markdown document through `style-runs` and
    `with-table-roles`, and folds each run's role stack as `md-style.rkt` does (`apply-role` and `stack->fx`,
    rewritten without racket/gui). The fold gives a `text-style` and, for code's sunk paper and a link's underline
    (not under its markup), a `mark-style`. Runs are disjoint and folded already, so marks never nest, and adjacent
    runs with the same spec are one mark. Sizes come from `doc-style.rkt`. A table is mono at the code size, every
    character. Heading keywords take their state's color (`md-heading-state.rkt`). The field holds the set and the
    document it came from. A transaction maps the set, then restyles the change report's ranges and changed
    blocks, widened to the marks that meet them; the mapped set is kept when those marks are already right
    (typing inside a run). Otherwise it is filtered: O(n), because the decoration set has no range removal.
    **Formatted and Source** are two sets over one text: `md-view-effect` / `md-view-transaction`, never an edit.
    Source is text%'s Markdown Source: the code face over the text, ATX heading lines bold in `heading`, inline
    code in `string`. It is read from lines, so the inline phase is never forced. Only the shown set is built.
  - *Checked.* `tests/text-engine-f1-styles-test.rkt` (8): every `note-style-names` style and the table stacks have
    the size, weight, slant, face and ink text% gives them; text% rounds sizes down to whole points (code: 13 for
    15 x 0.93), the engine keeps the exact multiple. The field through 500 random edits equals a fresh build,
    character by character, in both views. The structure field updates first. The engine tests (F0 16, structure,
    outline, find, spell, seam) pass. Images (`window-render --set text-engine-markdown`, light and dark, beside
    text%'s): `f1-images/` in the session notes folder. They match the Formatted view except for what is not F1's:
    the front-matter summary (F2), the cancelled task's box (F3), the strike, and the quote's indent (below).
  - **Not done: the 16 ms budget, held up by the core.** Every role styled gives 45,892 marks at 300 KB (F0: 214).
    In-process at load 40: the state's transaction is 1.3 ms, but a keystroke with a decorated view attached is
    68 ms, 52.5 of them in `layout.rkt`'s `state-text-styles` (which sorts and sweeps every mark), 4.1 in
    `state-replaces` and 3.5 in `state-widgets` (each walks every provider's whole set); 3 MB (460,000 marks): about
    1 s. That is F0b's "text-style runs kept incrementally", sent to the core session with these figures.
    Everyday notes (`racket tools/text-view-spike/f1-sizes.rkt`: prefixes of the 300 KB note, a decorated view
    attached, headless, load 29; keystroke = the dispatch with every field and the view's rebuild of the layout's
    inputs; then the frame at 2x):

    | Note | Marks | Keystroke p50 / p95, at the end | mid-note | Frame at 2x, p50 |
    |---|---|---|---|---|
    | 10 KB | 1,260 | 2.7 / 6.0 ms | 1.9 / 3.2 ms | 4.9 to 6.2 ms |
    | 50 KB | 6,879 | 9.2 / 11.7 ms | 9.8 / 12.3 ms | 4.9 to 7.0 ms |
    | 300 KB | 45,892 | 65 / 86 ms | 64 / 74 ms | 5.2 to 7.6 ms |

    So a 10 KB note types well inside 16 ms, a 50 KB note sits at its edge before the window flush, and the cost
    grows with the marks (the core's sweep), not with the parse.
  - **With F0b (branch `claude/blissful-herschel-6da779`, d77d5ba), the budget holds.** F1 registers
    `(register-style-source! 'md-styles …)`, looked up at run time so F1 builds without F0b: the field value carries
    a generation and the regions it restyled, and the dirty procedure answers those regions when the new value was
    built from the old one, else `'all`. On a scratch merge of both branches: F0b core (12), F0 view (16) and F1
    styles (8) tests pass; 1,200 random edits gave runs equal to a full sweep every time, with no `'all`
    fallback; `f1-sizes.rkt` at load 18:

    | Note | Marks | Keystroke p50 / p95, at the end | mid-note | Frame at 2x, p50 |
    |---|---|---|---|---|
    | 10 KB | 1,260 | 0.75 / 1.08 ms | 0.44 / 0.99 ms | 2.5 to 3.2 ms |
    | 50 KB | 6,879 | 1.20 / 1.49 ms | 1.07 / 1.84 ms | 2.4 to 3.2 ms |
    | 300 KB | 45,892 | 4.91 / 5.65 ms | 8.19 / 9.76 ms | 2.6 to 3.7 ms |

    With F0b c128fa6, F1 also declares its set marks only (`#:kinds '(mark)`, passed when the registry takes it),
    so replaces, widgets and line decorations skip it; and `~~` is a mark-style `'strike` (`mark-style.rkt` is
    F0b's version exactly). On a scratch merge: F0b core (17), F0 view (16), F1 styles (9) pass; at load 87 a
    keystroke is 0.94 / 0.42 ms at 10 KB, 0.85 / 0.55 ms at 50 KB and **1.22 / 2.23 ms at 300 KB** (p50, end /
    mid; p95 at most 3.97 ms); images `f1-with-f0b-light.png` and `-dark.png` in `f1-images/`, the strike through
    the text and not its tildes. Without F0b the view draws `'strike` as a wave: merge F0b first.

  - **Asked of the core** (sent to the core session): (1) F0b's incremental runs: cache each provider's extracted
    lists by set identity, let a marks-only provider be skipped by replaces and widgets, and use disjoint, folded
    marks as they are (or take the field's restyled regions); (2) a range removal in `rackmac-text`'s rangeset,
    O(k log n), so a keystroke that changes styles does not filter the whole set; (3) strike for `~~` (a mark-style
    line kind; done in F0b c128fa6); (4) list and quote indents as `line` decorations (text%: 24 px a level, 16 px hanging);
    (5) for Source, an uncentered measure, and View > Show Markdown Source wired to engine tabs (the command is
    enabled for `markdown-mode` only).
- **F2 brief.** Own `rackmac/text-engine/md-engine-folds.rkt` and the fold field at the top of `layout.rkt`. Add an
  unfold effect and commands (Fold Section, Unfold, Fold All, Unfold All) and the disclosure in the gutter, reading
  sections from the structure field instead of scanning lines; the front-matter summary as a `replace` decoration of
  a kind of its own (`register-replace-kind!` in your file) that draws the summary line; Find unfolds before selecting
  a match inside a fold (today the selection takes the whole fold). Folds survive edits inside them (the class of bug
  Matters' M3 pointed at): test an edit inside, Undo across, and a backup restored. Do not edit `view.rkt` or the rest
  of `layout.rkt`. **Done when** every fold the `text%` view makes is made in the engine and survives the edits
  `tests/fold-test.rkt` and `tests/front-matter-fold-test.rkt` make.

  *F2 as built (2026-12-16, branch `claude/priceless-cray-a21b6d`, merged in 05bd7b2; the follow-up on F0b's core,
  branch `claude/f2-followup`, is at the end of this note).* **The field.** Section folds and
  the front matter live in one field of `md-engine-folds.rkt`, `'md-folds` at priority 220 for kind `'markdown`,
  with its own provider. Not in `layout.rkt`'s fold field, because that field (priority 10) updates before the
  structure field (100) and so cannot see the new outline. Its update maps the folds like any `replace`, applies
  the effects in order, then drops a section fold whose start is no longer a top-level heading's end (the heading
  was edited away), as `md-fold.rkt`'s `drop-stale-folds!` does. The provider's set stays the same object when a
  transaction changes nothing it shows, so moving the caret does not relayout.
  - **`layout.rkt`'s fold field** (F2's part) gains `unfold-effect`, value `(cons from to)`. It removes every
    fold sharing a character with that range, and one exactly on it; touching at an edge is not enough. My field
    honours it too, so one effect opens whatever hides a range. `fold-effect` also takes `(list from to spec)`;
    `(cons from to)` still gives `'fold`, so plain text is unchanged (its 15 spike tests pass).
  - **Sections** are the structure field's outline (`structure-outline` on Markdown's provider), with no line scan.
    The range is `md-fold.rkt`'s `section-fold-range`: from the heading's end to its subtree's end, less the
    newline before the next heading. F0's `section-range` trimmed blank lines, and its test now expects text%'s
    range. A state still on paragraphs (before `structure-install.rkt` switches it) has no sections.
  - **Kinds and their look.** `'section-fold` draws `text%`'s pill: "…" in `text-2` on `surface`, `stroke`
    outline. `'front-matter` is the closed block, `(list 'front-matter "▸ title · tags")`, a dim line with the
    summary built as `md-front-matter.rkt` builds it. `'front-matter-open` is the open block's first "---",
    drawn "▾ ---".
  - **When the front matter closes.** A block closes by itself only while the caret is not in it, so one being
    typed stays text. The engine checks this on every transaction, so the block also closes when the caret leaves
    it; `text%` checks only after an edit.

  **Clicks.** Each kind's `#:click` returns a transaction made on the state it was given (F0b's click results),
  which the view dispatches as it is. The caret goes where it says: at the fold's start, or after the block for the
  front matter, as on `text%`. No text changes, so there is no undo step. (Before F0b, a click could only return
  edits, and a workaround found the document by its state; the follow-up removed it.)

  **Find.** A `'reveal-range` handler dispatches `unfold-effect` over the match before `find-bar.rkt` selects it,
  so the match is selected as itself, not as the whole fold.

  **What drives it.** `collapse-section!`, `expand-section!`, `collapse-all-sections!`, `expand-all-sections!` and
  `reveal-range!` work on an engine document and are no-ops inside an edit group, which carries only Find's and
  extensions' effects to its end. `fold-section-transaction` and its siblings are pure. Folding is never an edit:
  no undo step, the tab stays unmodified.

  **Tests: `tests/text-engine-f2-folds-test.rkt`, 22 cases**, on notes opened in the engine with the setting on.
  Everything `fold-test.rkt` and `front-matter-fold-test.rkt` check, through the document and a view:
  - collapse, save, copy and search; the caret never inside; Find opens and selects the match; Expand and a click;
    a parent's fold holding its child; a stale heading; typing in the heading; an empty section;
  - the summary; opening and closing by click; re-summarizing; Find opening the block; a block being typed; broken
    fences; no front matter; both kinds together;
  - Collapse All and Expand All; the four View commands run on a note in the engine; the fold field's
    `unfold-effect` on plain text.

  **Folds survive edits.** An edit inside a fold grows it, and Undo and Redo map it back and forth. An edit before
  a fold moves it and one after leaves it. Undoing an edit made before the fold existed, which reaches inside it,
  keeps it. A backup restored replaces the whole text in one transaction, so the folded text is gone and no fold
  is left behind; the front matter closes again, summarized from the backup, and one Undo returns the file's text
  with its own summary.

  **The commands, and the one `text%` file changed.** The engine tab's mode is `markdown-engine-mode`, so
  `md-fold.rkt`'s Collapse Section and Expand Section (`#:when markdown-editable?`) were disabled there. Engine
  commands with the same titles would show twice in the View menu, fight over ⌥⌘[ and ⌥⌘], and collide in the
  palette, which looks commands up by title. So, by the lead's leave (2026-12-16; a narrow exception to "`md-*.rkt`
  read-only until F4"), **`md-fold.rkt`'s two `define-command`s changed and nothing else in it.**
  - Their `#:when` also holds for a note in the engine, and there they call this file's `collapse-section!` and
    `expand-section!`. The `text%` path is as it was.
  - New beside them: **Collapse All Sections** and **Expand All Sections** (View, 28 and 29), with no keys (no
    owner decision on keys). They work in the engine only, since `text%` is not extended, so they are dimmed on a
    `text%` note.
  - Goldens updated: `menu-snapshot-test.rkt` and `menu-kinds-test.rkt`.

  **Left open.** *Find in an engine tab:* `md-fold.rkt`'s own `'reveal-range` handler calls `find-first-snip` on
  whatever document it gets, so each Find step in an engine tab logs an error (`run-hook` catches it). It is outside
  the lead's exception, so it is left; it goes when `md-fold.rkt` does.

  Images: `racket tools/window-render.rkt --set text-engine-markdown`, light and dark, show the front-matter
  summary. A copy of `render-window!` with a hook that folds "## Repairs" after opening shows the pill.

  *Follow-up on F0b's core (2026-12-16, branch `claude/f2-followup` from 05bd7b2, not merged).* Only
  `md-engine-folds.rkt`, its test and this note changed.
  - **Style source.** `(register-style-source! 'md-folds 'none #:kinds '(replace line))`. The field's set changes
    on every edit, because the folds are mapped, and an unregistered provider makes the view sweep every text-style
    mark each time. On 05bd7b2 that made `text-engine-f0b-core-test.rkt`'s "typing in prose keeps the row index"
    fail; it passes now.
  - **Clicks** return their own transactions; `click-with`, `document-of-state` and the `editor.rkt` and
    `document-view.rkt` requires are gone. A click now works on any shared document, open in a tab or not.
  - **The gutter's triangle.** Each heading whose section is not empty gets a `line` decoration at its start,
    spec `(section-disclosure open)` or `(section-disclosure closed)`, drawn by the gutter kind
    `'section-disclosure`: "▾" in `text-disabled` when open, "▸" in `text-2` when folded. A heading inside a folded
    section gets none, since it shares the fold's row. A click folds or unfolds that heading's section; the heading
    is found by its line, because the click gives the row's start. A caret inside the section moves before the fold,
    as with Collapse Section. The triangles live only in the provider's set, not in the folds, so mapping and
    `state-section-folds` are unchanged. They are recomputed only on an edit or an effect, and a selection that only
    moves keeps the set itself, so there is no relayout. **Shown on hover** (the owner's decision, 2026-12-16): only
    the triangle of the heading whose line, or the gutter beside it, is under the pointer is drawn. A folded
    section keeps its "…". Every heading keeps its line decoration, spec `(section-disclosure open|closed shown?)`,
    so the gutter column and its clicks stay put. The hovered heading is an effect-only transaction
    (`section-hover-effect`, no undo step), dispatched only when the heading under the pointer changes, and mapped
    through edits.
  - **The hover route.** The view has one hover handler (`set-view-hover-handler!`), and F3's links set it.
    `md-engine-folds.rkt` requires `md-engine-inline.rkt` first, so F3's is set, and then wraps it: F3's runs first
    and its cursor is the answer, then the triangle's hover. This depends on load order. A core change would remove
    that: `add-view-hover-handler!`, several handlers, every one called, the first cursor wins. Asked of the lead,
    not made. A test that moves the pointer into a view must send `leave` before `detach!`, or the view's 100 ms
    Command poll keeps the process alive.
  - **Sections in one pass:** `heading-ranges` finds every heading's fold range from the end with a per-level
    table, instead of scanning forward from each heading.
  - **Tests:** 29 cases, 7 new. Show on hover: drawn only under the pointer (text or gutter), none over a body line
    or after `leave`, kept through an edit elsewhere, a click where it shows folds, and the hover is no undo step. The triangles open, closed, absent for an empty section and for a heading inside a
    fold. A click on the triangle (through a sized view's gutter) folds and unfolds, takes the caret out, and is no
    undo step. They follow an edit above, Undo, Collapse All, Expand All and a heading edited away. A selection that
    only moves keeps the set `eq?`, with and without front matter. Clicks on a bare shared document with no tab work.
- **F3 brief.** Own `rackmac/text-engine/md-engine-inline.rkt`. Checkboxes for every task state `md-checkbox.rkt`
  knows (done, cancelled), read from the structure field's list items; image previews for any image node (not only one
  alone on its line; `text%` has no image preview today, so F0's sizing, the measure and 280 px, is the rule
  until docs/PRODUCT.md, "The interface" says otherwise), remote images not fetched; links (`md-links.rkt`, `md-links-open.rkt`): set
  `set-view-command-click-handler!` to open a link (note, file or URL) under the pointer, and a hover state if the core
  adds a hover route (ask for it). Do not edit `view.rkt`, `layout.rkt` or `document.rkt`. **Done when** what
  `tests/checkbox-test.rkt` and `tests/md-links-test.rkt` check on `text%` is checked on the engine, through the
  view's methods.
  **As built (F3, 2026-12-16, branch `claude/laughing-edison-c5478c`; only `md-engine-inline.rkt` and tests
  changed).** *One field, read from the structure.* `'md-inline` (priority 210) is a state field of its own,
  no longer a line scan: it reads Markdown's tree in the structure field (`state-structure`), so a state whose
  structure is not Markdown's (paragraphs, before `structure-install.rkt` switches a new tab) has no boxes and
  no pictures. A first parse, a provider switch or a change to the reference definitions reads the whole tree;
  any other transaction maps the set through its changes and reads again only the top-level blocks the
  structure's change report names, and when those hold what the mapped set already holds (typing in prose or
  in a task's text) the set is kept as it is, with no O(n) filter. A property test checks the kept field
  against a fresh read after 600 random edits (and, once, 10,000 over 20 seeds: no difference), with lists,
  quotes, code, references, links and images in the edits. *Checkboxes:* every list item with a task (the
  parser's `list-item-task`, its `'task-marker` token) is a `replace` with the spec `(list 'checkbox state)`,
  state `open`, `done` (`[x]`, `[X]`) or `cancelled` (`[-]`), drawn as `md-checkbox.rkt` draws it (14 px; done
  filled with the accent and ticked, open outlined in `text-2`, cancelled in `text-disabled` with a dash),
  in lists inside quotes and nested lists too, never in code. A click toggles as Mark Done does (open to done;
  done, `[X]` and cancelled to open), one undo step. *Pictures:* every image node (mid-paragraph, several on a
  line, a reference image, one inside a link, in a quote or a table cell) is a widget `(list 'image dest)` at
  the image's last character, so the picture is drawn below the row the image ends on; only a leaf whose
  source holds `![` has its lazy inlines parsed. Paths are read as `resolve-link` reads them (percent-escapes
  decoded, a `#fragment` dropped, relative to the note's folder); a missing file is a quiet box "Picture not
  found: …", and any URL with a scheme (`https:`, `HTTP:`, `file:` too) is a quiet box "Online picture, not
  downloaded: …", never fetched. *Links:* `set-view-command-click-handler!` is set to `engine-follow-link!`,
  which finds the target with `md-links.rkt`'s `link-target-at` on the structure's document (inline,
  reference, autolink, inside emphasis, wiki links) and runs the `'follow-link` hook with the view's tab, as
  `buffer%`'s `link-click-at!` does, so `md-links-open.rkt` opens it: a note in Rackmac, a wiki link by the
  Library's titles, a file in its default app, a URL in the browser, "Can't find …" for a missing one. No
  link there, no tab for the view, or no Markdown structure: `#f`, and the click places the caret.
  *Tests:* `tests/text-engine-f3-inline-test.rkt` (27 cases, headless, the links through a real tab opened
  with the setting on, `open-externally` parameterized). Ported from `checkbox-test.rkt`: the states, the
  text untouched and out of undo, Right and Left over a box, the key-by-key walk (Right, Shift-Left,
  Option-arrow, every caret and selection set), no Backspace or Delete leaves part of a marker, Backspace
  after and Delete before remove it whole and Undo brings it back, a click toggles as one undo step with the
  caret kept, the done/`[X]`/cancelled items open again, a click beside the box toggles nothing, Copy gives
  the Markdown, typing a task makes a box and breaking the item takes it away, the boxes' colors light and
  dark. From `md-links-test.rkt`: the link under a position, ⌘-click on a web link (caret kept), a plain
  click, a relative `.md` link, a wiki link, a file and a missing file, ⌘-click away from a link.
  `tests/text-engine-f0-view-test.rkt`'s helper now installs Markdown's provider as a tab does (F1's styles
  read it too), and its checkbox specs are `'(checkbox open)` and
  `'(checkbox done)`. Window renders (light and dark) are in the session notes, `f3-images/`.
  *Measured* (a dense variant of the 300 KB note with 3,825 boxes and pictures, on a machine busy with a test
  sweep): a keystroke mid-note costs the same with and without the field, within the noise; the whole-tree
  read when Markdown's provider is installed adds about 25 ms at 300 KB and 150 to 280 ms at 3 MB (12,795
  picture leaves parsed).
  *After F0b (merged with main at 05bd7b2):* `(register-style-source! 'md-inline 'none #:kinds '(replace
  widget))`, so the view never sweeps the field for text styles and the layout skips it for marks and line
  decorations. *Hover:* `set-view-hover-handler!` is set to `engine-link-hover`, which runs the `'echo`
  message as `buffer%`'s `link-hover-at!` does ("target  (⌘-click to open)", Ctrl+click off the Mac), once
  per link, "" when the pointer moves off a link or leaves the view, and asks for the hand cursor over a link
  while Command (Ctrl off the Mac) is held. Command-click is Ctrl off the Mac in F0b's view. The checkbox
  click returns plain edits, which F0b's click results still take; the draw functions use only
  `ui/gfx.rkt`, so they run on F0b's PDF and printer surfaces unchanged. Two more tests: the hover message
  through the view's motion and leave events, and the handler's cursor with and without Command.
  *Not done here, for the core or another piece:*
  (1) **Mark Done (⇧⌘U)** does nothing on an engine tab (checked: the text is unchanged); the Markdown
  commands on the engine are Wave G's. (2) A cancelled item's text is dimmed (F1's `task-cancelled`) but not
  struck through. (3) The Source view (F1). (4) Optional, core: `make-engine-state … #:kind 'markdown` could
  start on Markdown's provider, so tools and tests need not switch it and no first frame is drawn before
  `structure-install.rkt` runs. (5) The arrow cursor over a checkbox (`view.rkt`'s hover comment mentions
  it); the pointer there is the I-beam.


The new capabilities arrive in this order: markers (Phase 0, partly; Phase 1), splits and several cursors (Phase 3), folds
that survive edits and decorations for extensions (Phase 4).

### Wave G map (2026-12-16): who still needs `text%`, and which piece moves it

_A read-only classification by the session `claude/objective-rhodes-850f78`, on `main` at `91a6b02`, for
The old 2026-12-13 plan §2.3 Wave G (the owner made engine adoption the priority path on 2026-12-16). Nothing was built or
run; every row is from reading the module, and `grep` and a regular expression for the editor methods found the
rest. Where a row says "not checked", it was not._

**What the count of 48 means.** `grep -rl 'text%' rackmac` finds 48 `.rkt` modules, and it finds them for three
different reasons:

| Why the module names `text%` | Modules | What it means for Wave G |
|---|---|---|
| It **is** one: `buffer%` is `(class* text% …)` | 1 (`buffer.rkt`) | `buffer%` stops being a `text%`: G itself |
| It names it **in code**: a branch, a helper or a gate named for `text%` | 5 (`buffer-api`, `document-kind`, `extension-marks`, `spell`, `commands`) | the `text%` half is deleted in G; the 4 `text%-document?` gates go first (G1) |
| It names it **only in a comment**, usually "as on `text%`" | 42 | 19 of the 42 sit in a module that still depends on `buffer%` being a `text%` (the comment is how the grep finds it: a Find paint hook, a snip, a mirror); the other 23 need a reworded comment and nothing else |

So the plan's done-criterion, `grep -r 'text%' rackmac` finding only the `.docx` view, **cannot be met by code
alone: 42 comments must be reworded** (a one-line pass inside G, listed below). The grep also **misses what
matters most**: modules that never write `text%` but call `buffer%`'s inherited editor methods, or subclass `snip%`.
Those are the real Wave G work, and **the plan's guess that Wave G is "the 48 files" is wrong in both directions**.

**The hidden dependents (not in the 48).** By a regular expression for `(send b <get-start-position |
set-position | insert | begin-edit-sequence | position-paragraph | find-snip | change-style | last-position …>)`
and by reading the hits, **23 modules call `text%` methods on a `buffer%` directly** and are not in the 48:
`annotation-panel`, `compare`, `doc-text`, `docling-kv`, `docling-picture`, `docling-source-page`, `highlight`,
`lang-docling`, `lang-pollen`, `lang-scribble`, `md-doc`, `md-fold`, `md-front-matter`, `md-links`, `md-lists`,
`md-tables`, `md-view`, `patch`, `projection-commands`, `recovery`, `show-definition`, `table-document`,
`templates`. Seven modules subclass `snip%`: `docling-edit`, `docling-table`, `docling-kv`, `docling-picture`,
`md-checkbox`, `md-fold`, `md-front-matter` (they are the F2, F3, F5 inputs: a snip is a `text%` concept the engine
replaces with a `replace` decoration or a widget). `ui/icons`, `ui/start-screen` and the `docx-*` readers matched
the pattern by name only (`get-text-extent`; `docx-document`'s own methods) and are not dependents. **The regex
over-counts and under-counts at the edges; each dependent's own piece must re-read its module.**

**The guesses the plan made, checked by reading:**
- **The Compare tab is not "plain text, so Phase 3."** Phase 3 claims a *file* when it loads
  (`set-plain-text-claimer!` in `buffer.rkt`'s `load-path!`), but `new-buffer!` (`editor.rkt:30`) always makes a
  `buffer%`, and it has 13 callers (Compare, the Get Pollen note, Messages, templates, Scratch, …). Nothing in
  Phase 3 changes that, so **every generated tab stays a `text%` until a piece changes `new-buffer!`: unowned**
  (G2). Compare's `insert`, `set-position`, `set-read-only!` then go through the seam.
- **Text-first files** (`text-first.rkt`) read through `buffer-text` and write through `patch.rkt`'s
  `apply-edits!`, whose body is `(send doc begin-edit-sequence)` and `(send doc insert …)`: right for a `text%`,
  wrong for an engine tab (it would write into the empty `text%`). It is the `patch.rkt` row of G2, and **a bug
  today** if a text-first file ever opens in an engine tab, since a `.json` or `.rktd` settings file is plain text
  (to check: whether any text-first file is claimed by a Language; not checked).
- **Scribble** (`lang-scribble.rkt`, `scribble-mode`, parent `prog-mode`) goes with **E1** (a code mode), but its
  `scribble-newline` calls `get-start-position`, `insert` and `begin-edit-sequence` directly: that is G2's, or it
  breaks the day E1 moves the mode.
- **Pollen** (`lang-pollen.rkt`): its sources are code modes (E1; the parent mode was not checked), and
  `show-note!` is a generated tab (`lock`, `erase`, `insert`; G2).
- **E3 is already delivered, in effect.** `ui/controls/field-model.rkt` is an editor state of `rackmac-text` and
  `text-field-control%` (chrome step 1, #536) is what Settings, the pickers and the library search use; no native
  `text-field%` is in the code. What field-model's header still says it wants is "when Phase 3's engine has a
  single-line view, it replaces the field's drawing", a refinement and not a migration. **The plan's row E3 can be
  closed, or narrowed to that.**
- **`frame.rkt`'s `context-canvas%` (an `editor-canvas%`) is the host of every `text%` tab** and owns
  `fit-measure!` (the centered measure). The engine has its own view and canvas. E2 replaces the global current
  buffer, F0 puts the centered measure in the engine's view, and then G deletes the class. No piece of its own.

**The `text-document?` gates, counted.** 29 lines mention `text-document?` or `text%-document?`: 6 in
`document-kind.rkt` (two definitions, the export, two comments, `line-tools-document?`), **21 `#:when
text-document?` in `commands.rkt`**, 1 in `office.rkt` (Export through Pandoc) and 1 in `pdf-export.rkt`. **None of
the 23 `text-document?` uses is a `text%` check**: `text-document?` is `(document-supports? (current-document)
'text)`, already a *capability* check, and it is true for both engines and false for a `.docx` or a Docling tab
(whose text is derived). They stay as they are; if the name is to say what it means, it is renamed `has-text?`, a
mechanical edit that is not worth a piece. **The gates that are real `text%` gates are the four `text%-document?`
uses in `commands.rkt`**: Print (line 434) and Zoom In, Zoom Out, Zoom Reset (918 to 932). They become capability
checks (`'zoom`, `'print`) when the engine's view zooms and prints: G1. The plan's "29 gates become capability
checks or go" is therefore: 4 become capabilities, 25 stay, and `text%-document?` is deleted.

**The table.** Columns: _Names `text%`_ is **class** (the module is one), **code** or **comment**; _Real
dependency_ says whether anything would break if `buffer%` were not a `text%`. Movers: P3 = Phase 3 (plain text,
done and behind the setting); G = Wave G itself; others as in the plan; **G1 to G5 and F5b are new, below**.

| Module | Names | What it uses `text%` for | Real dependency | Moved by | Owner |
|---|---|---|---|---|---|
| `annotations.rkt` | comment | positions are offsets in "a document a `text%` owns"; the Docling provider fills its notes at load | no | F5b (Docling's fill); comment at G | F5b |
| `api.rkt` | comment | says the API's edits need no `text%` method; names where seam features are `text%`-only | no | comment at G | G |
| `basic-document.rkt` | comment | the tab's `text%` stays empty; the codec's save-as fallback writes the file's text into the tab's `text%` (line 143) | yes | G5 | G5 |
| `buffer-api.rkt` | code | the seam's `text%` halves: `text%-set-marks!` and friends, `told-text%` (the one-time "no filters on this tab" notice), the `text%-structures` cache (S3) | yes | G (delete the halves) | G |
| `buffer-caret.rkt` | comment | `buffer-text`, `buffer-selection` read the tab's own `text%` when no engine document is behind it | yes | G | G |
| `buffer.rkt` | class | **is the `text%`**: undo, selection, `on-char`, `on-event`, `on-paint`, styles, snips, `copy`/`do-paste` overrides; ~43 `text%` method uses | yes | G (after F, G2, G3, G5) | G |
| `clipboard-history.rkt` | comment | cut calls the overridden `copy`, which records the history (`buffer%`'s `copy` override); the engine path was not checked | yes | G (feed history from the engine's copy) | G |
| `commands.rkt` | code | 21 `text-document?` (capability; stay), 4 `text%-document?` (Print, 3 × Zoom), ~54 `current-buffer` uses | yes (4 gates) | G1 (the 4); the rest stay | G1 |
| `docling-edit.rkt` | comment | the Docling Edit model is the `text%` plus `head-snip`/`source-snip` classes; `editor-blocks` reads the `text%` back into blocks | yes | F5b | F5b |
| `docling-table.rkt` | comment | `table-snip%` (a `snip%`) drawn in a line; `text%`'s break and padding rules | yes | F5 (a widget) | F5 |
| `docling-view.rkt` | comment | the Reading view: a locked `text%`, 1,403 lines, 117 method uses, styles, snips, paragraph spacing | yes | F5 | F5 |
| `document-kind.rkt` | code | defines `text%-document?` ("the tab's own `text%` holds text") | yes (1 definition) | G1 then G | G1 |
| `document-view.rkt` | comment | "what `document<%>` leaves to the `text%`" | no | comment at G | G |
| `document.rkt` | comment | `document<%>` is implemented first by `buffer%`; offsets are "in a document a `text%` owns" | no | comment at G | G |
| `docx-document.rkt` | comment | its search and selection methods copy `text%`'s names ("as `text%`'s") | no | comment at G | G |
| `editor.rkt` | comment | `new-buffer!` always makes a `buffer%` (13 callers); the file's selection is read through the seam | yes (`new-buffer!`) | G2 | G2 |
| `extension-marks.rkt` | code | the `text%` half of extensions' decoration sets (marks as `text%` styles mapped by hand) | yes | G (delete) | G |
| `find-highlight.rkt` | comment | Find's "highlight all" for a `text%`: a paint hook on `buffer%` | yes | G (delete; the engine's `find-marks` field replaces it) | G |
| `frame.rkt` | comment | `context-canvas%`, an `editor-canvas%`, hosts every `text%` tab; `fit-measure!` centers it | yes | E2, F0, then G | E2 / F0 / G |
| `input.rkt` | comment | unbound keys must not fall into `text%`'s built-in keymap; AltGr lets `text%` insert | yes | G (the key path of the `text%` canvas goes with it) | G |
| `lang-docx.rkt` | comment | the tab's `text%` holds the document's text as derived, locked text, for what still reads it | yes | G5 | G5 |
| `lang-plain-text.rkt` | comment | leaving the engine (save as, change Language) puts the text into the tab's `text%` | yes | G5 (needs a target that is not a `text%`) | G5 |
| `lang-table.rkt` | comment | the CSV tab's `text%` holds the table's text as a mirror | yes | D5b part 2 | D5b |
| `library/index-facts.rkt` | comment | offsets are "the `text%` position of the open note" | no | comment at G | G |
| `library/index.rkt` | comment | same | no | comment at G | G |
| `md-checkbox.rkt` | comment | `checkbox-snip%` (a `snip%`); a snip counts as one grapheme in `text%` | yes | F3 | F3 |
| `md-style.rkt` | comment | Formatted styles by `change-style`; works around `mline.rkt` failing to find the last paragraph | yes | F1 | F1 |
| `paste-dispatch.rkt` | comment | names `text%`'s own paste, which `buffer%`'s `do-paste` calls first | no | comment at G | G |
| `pasteboard.rkt` | comment | "what `text%` itself pastes" | no | comment at G | G |
| `pdf-export.rkt` | comment | a hidden `editor-canvas%` hosts a copy that `text%` lays out and prints (`print-to-dc`); 1 gate | yes | G1 | G1 |
| `recovery-worker.rkt` | comment | autosave reads through the document, "never the tab's `text%`" | no | comment at G | G |
| `search.rkt` | comment | "no `text%`"; pure matching | no | comment at G | G |
| `selection-tools.rkt` | comment | the text tools run the same on both engines (through the seam) | no | comment at G | G |
| `session.rkt` | comment | caret read through `buffer-caret` | no | comment at G | G |
| `settings/grammar.rkt` | comment | offsets "like `text%`'s" | no | comment at G | G |
| `spell-checker.rkt` | comment | shared by `spell.rkt` (`text%`) and the engine path | no | comment at G | G |
| `spell-engine.rkt` | comment | the engine's spell path; says `text%` tabs keep `spell.rkt`'s | no | comment at G | G |
| `spell.rkt` | code | the `text%` path: `spell-check-document/text%!`, `misspelling-at-selection/text%`, `replace-misspelling/text%!`, an idle timer over paragraphs | yes | F4 (Markdown and code on the engine), then G (delete) | G |
| `strike.rkt` | comment | strikethrough as a `style-delta%` alignment, "a baseline shift `text%` cannot do" | yes | F1 (a `mark` style) | F1 |
| `text-engine/document.rkt` | comment | "as `text%` does" (positional insert maps the selection) | no | comment at G | G |
| `text-engine/find-marks.rkt` | comment | "as `find-highlight.rkt` does for `text%`" | no | comment at G | G |
| `text-engine/mark-style.rkt` | comment | "as `spell.rkt` draws on `text%`" | no | comment at G | G |
| `text-engine/spell-marks.rkt` | comment | "as on `text%`" | no | comment at G | G |
| `text-engine/structure.rkt` | comment | the structure of a `text%` tab, which has no state behind it (S3); shared with `md-doc.rkt` | yes | G (with `buffer-api`'s cache) | G |
| `text-engine/view.rkt` | comment | "as `text%`'s keymap takes them", "as `buffer.rkt` does on `text%`" | no | comment at G | G |
| `ui/context-menu.rkt` | comment | "as the editor canvas pops up for a `text%` tab" | no | comment at G | G |
| `ui/find-bar.rkt` | comment | highlight-all: a `text%` paints it, the engine uses `find-marks` (both paths in the module) | yes | G | G |
| `ui/tokens.rkt` | comment | the OS colour `text%` draws its selection in | no | comment at G | G |

**By owner** (the table's last column): G 32 (23 need a reworded comment only; 9 have a deletion or the class itself),
G1 3 (`commands`, `pdf-export`, `document-kind`), G5 3, F5 2, F5b 2, F1 2 (`md-style`, `strike`), G2 1 (`editor`),
D5b 1 (`lang-table`), F3 1 (`md-checkbox`), E2 / F0 / G 1 (`frame`). **No module of the 48 is moved by E1 or E3**:
what E1 moves is the *dependents* above (`highlight`, `lang-scribble`, `lang-pollen`), not a module that names
`text%`. **Unowned before this map** (the plan named no piece for them): `commands`' 4 gates, `document-kind`,
`pdf-export`, `editor`, `basic-document`, `lang-docx`, `lang-plain-text`, `docling-edit` (the plan's F5 says
"Reading view") and `annotations`: 9 of the 48, and of the 23 hidden dependents the 10 that are neither Markdown
snips nor `highlight.rkt` (`annotation-panel`, `compare`, `lang-pollen`, `lang-scribble`, `patch`,
`projection-commands`, `recovery`, `show-definition`, `table-document`, `templates`), plus the 5 Markdown
command modules (`md-doc`, `md-links`, `md-lists`, `md-tables`, `md-view`), which F1 to F3 name as styles and
folds but not as editing commands. `table-document.rkt` (CSV's tab, `erase`/`insert` into the mirror) goes with D5b part 2.

**Pieces proposed** (the plan's table format; nothing is filed):

| Piece | What | Files | Depends on | Model |
|---|---|---|---|---|
| **G1** | **Print, zoom and PDF export from the engine.** The engine's view zooms (`'zoom` capability) and prints; PDF export lays the copy out from the state on a printer DC, with no hidden `editor-canvas%`. The 4 `text%-document?` gates become capability checks and `text%-document?` is deleted. Tests on and off. **Built 2026-12-16:** the as-built note is under G1 in the old 2026-12-13 plan's "Priority path" table | `commands.rkt` (the 4 commands), `pdf-export.rkt`, `document-kind.rkt`, `text-engine/view.rkt` (zoom only), `text-engine/layout.rkt` | none; **not beside E2** (`view.rkt`) | Opus (a layout on a printer DC) |
| **G2** | **Generated tabs and direct sends.** `new-buffer!` can make an engine tab (Compare, notes, Messages, templates); the direct `(send b …)` calls of `compare`, `lang-pollen` (`show-note!`), `lang-scribble` (`scribble-newline`), `templates`, `recovery`, `show-definition`, `projection-commands`, `annotation-panel`, `patch` (`apply-edits!`: it writes into the empty `text%` of an engine tab) go through the seam. Done when each runs on an engine tab in a test | `editor.rkt`, `patch.rkt`, `compare.rkt`, `lang-pollen.rkt`, `lang-scribble.rkt`, `templates.rkt`, `recovery.rkt`, `show-definition.rkt`, `projection-commands.rkt`, `annotation-panel.rkt` | none for the seam calls; the engine for `new-buffer!` waits for the owner's week (#541) | Sonnet for the seam calls, Opus for `new-buffer!` and `recovery.rkt` |
| **G3** | **Markdown's editing commands through the seam.** `md-doc`, `md-links`, `md-lists`, `md-tables`, `md-view`'s `get-start-position`, `set-position`, `begin-edit-sequence`, `position-paragraph` become seam calls, which work on a `text%` tab and an engine tab alike. It runs *before* F0, and makes F1 to F3 smaller, since the commands no longer care which engine they touch | `md-doc.rkt`, `md-links.rkt`, `md-lists.rkt`, `md-tables.rkt`, `md-view.rkt` | none; not beside F1 to F3 (`md-view.rkt`) | Sonnet |
| **F5b** | **The Docling Edit mode on the engine** (F5 narrowed to the Reading view). `docling-edit.rkt`'s head and source snips become widgets or `replace` decorations; `editor-blocks` reads the state, not the `text%`; `doc-text.rkt`, `docling-source-page.rkt`, `lang-docling.rkt` and `annotations.rkt`'s Docling fill follow | `docling-edit.rkt`, `doc-text.rkt`, `docling-source-page.rkt`, `lang-docling.rkt`, `annotations.rkt` | F0, F5 | Opus |
| **G5** | **The derived-text mirrors go.** The tab's own `text%` stops holding a copy: `lang-docx` (derived locked text), `basic-document`'s and `lang-plain-text`'s save-as fallback (a target that is not a `text%`), `docx-document`'s text methods read the model | `lang-docx.rkt`, `basic-document.rkt`, `lang-plain-text.rkt`, `docx-document.rkt`, `buffer-caret.rkt` | G2, D5b part 2, F4 | Sonnet |
| **G** (as the plan) | The deletions only, now a list: `buffer%` stops being a `text%`; `buffer-api`'s, `extension-marks`', `find-highlight`'s, `spell.rkt`'s and `structure.rkt`'s `text%` halves; `frame.rkt`'s `context-canvas%`; `input.rkt`'s `text%` key path; `clipboard-history`'s hook; the setting; **and the 42 comments reworded**. **Done when** `grep -r 'text%' rackmac` finds only the `.docx` view's native view and nothing in a comment | the rest of the 48 | F1 to F5, F5b, G1, G2, G3, G5 | Opus |

**What changes in the plan** (done in the "Priority path" table): row 3 G-map is done; G1, G2 and G3 join row 3 to
4, F5b joins row 6 beside F5, G5 comes before G. **E3 can be closed** (above). **Two questions for the lead, not
the owner:** whether `new-buffer!` making engine tabs (G2) waits for the week, or stays behind the setting like
everything else; and whether a text-first file ever opens as plain text in an engine tab today (it would lose a
patch to the empty `text%`).


## 9. Risks

- **Size.** This is the largest change the project has considered. Phases 0 and 1 are worth doing even if 3 and 4 never
  are, which bounds the loss.
- **Two engines at once.** Between Phases 3 and 4 there are two; every text feature needs testing on both. The setting
  and the document-provider interface keep them apart.
- **Rebuilding what `text%` gives free**: drawing styled text, word wrap, clipboard formats, drag and drop of text,
  printing. Under (B) most of this is native; under (A) each is work, and each belongs on the Phase 2 list if in doubt.
- **Performance of a pure model in Racket.** Racket CS is fast at allocation and immutable data, but no benchmark exists.
  Phase 1's numbers decide whether the chunk sizes or the representation must change before any view is built.

## 10. Questions for the owner

1. ~~Approve the order: the seam (Phase 0) and the model (Phase 1) before any renderer work?~~ **Decided 2026-12-12
   (owner): yes, seam first, the model package alongside, the renderer last.** Phase 0 started the same day (§8, Phase 0a).
2. ~~Is a renderer drawn by Rackmac (A) acceptable under the old UI design's scope rule?~~ **Decided 2026-12-13
   (owner): yes, drawn with `racket/draw`** (§6).
3. ~~Which matters more: VoiceOver and the system's text services (B), or full control (A)?~~ **Decided 2026-12-13
   (owner): full control; "the accessibility features are not worth it"** (§6).
4. Where does this sit against PLATFORM-DESIGN's steps 3 and 4 (the sidebar host and document providers)? Phase 3 needs
   step 4's interface, so step 4 must come first or alongside.
5. **New, 2026-12-13.** How far does the move to custom controls reach, and when? ~~Only the document surface, or the
   window's chrome too?~~ **Decided 2026-12-13 (owner): "Chrome too"** (§6). ~~Does the chrome move before, with
   or after the text engine?~~ **Decided 2026-12-13 (owner): "After the spike"** (§8, "The chrome").
6. **New, 2026-12-13.** ~~Should the text buffer be pure text, or more structured?~~ **Recommended 2026-12-13, and
   written up at the owner's request: plain text underneath, structure as a first-class state field** (§4.5). Of its
   open points at the end of §4.5, the CSV grid's is **decided (owner, 2026-12-13): a view over the text**; a Language
   with no provider gets **paragraphs (owner, 2026-12-13)**; the code-parser question is open.

## 11. Verified and not verified

**Read:** the modules cited in §1 and §2 (`buffer.rkt`, `document.rkt`, `doc-text.rkt`, `editor.rkt`, `md-fold.rkt`,
`md-checkbox.rkt`, `md-front-matter.rkt`, `spell.rkt`, `find-highlight.rkt`, `highlight.rkt`, `document-view.rkt`,
`docx-view.rkt`, `ext/matters.rkt`), and Racket 9.3's Cocoa backend for input methods and accessibility. **Not verified:**
every count in §1 (approximate `grep` counts); that TextKit 2 can be driven through Racket's FFI as the `.docx` view drives
`NSTextView` (that view uses the older API, not checked); any performance figure; that markers kept through `buffer%`'s
insert and delete callbacks (Phase 0) are exact for every edit path, including undo of fold changes (Phase 0a's random-edit test covers
insertions, deletions and undo on plain text, and two fold cases, not every path); whether anything besides the two derived-text readers named in Phase 3 reads a tab's copy; and
anything in the live app.
