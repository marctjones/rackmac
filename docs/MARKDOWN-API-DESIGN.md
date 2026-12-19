# Markdown's public library: `rackmac/markdown-api.rkt` (MD-LIB; design note, 2026-12-19)

_Piece MD-LIB of `docs/PLAN-2026-12-18-BEYOND-EMACS.md` (§4, wave 7). Cut from `main` at `da839df`. This note is the
design the lead answers before any code is written. Numbers are from `racket tools/api-backlog.rkt --modules` run on
this worktree today (R1 = 53; 75 identifiers through `markdown-lib.rkt`, 49 through `rackmac-markdown/main.rkt` by
its own path, 3 from `md-doc.rkt`, 4 from `md-heading-state.rkt`, 2 from `md-links.rkt`)._

## 1. What it is

One module, `rackmac/markdown-api.rkt`, that an extension requires beside `rackmac/api`. It gives a Markdown
extension what the first-party Markdown features take today from private modules: the parsed note, the list and
format edits, heading keywords, links, front matter. It is a **library door, not a feature**: the code stays where
it is (`rackmac-markdown/`, `markdown-lib.rkt`, `md-doc.rkt`, `md-heading-state.rkt`, `md-links.rkt`), it is not in
R1's patterns (`markdown-api.rkt` matches none of `md-*`, `docling-*`, `docx-*`, `lang-*`), and it sits in
`tools/layers.rkt`'s `features` layer by default, which may require everything below it, so R2 does not move.

## 2. The exports, by purpose

"Contract" below means one of three things, and each export is exactly one of them (§4 says how the test checks it):
**C** a function under `contract-out` (already so in `rackmac-markdown/main.rkt`, and re-exported as it is, so it is
not wrapped twice), **C+** a function the library leaves bare and this module wraps, **S** a struct predicate,
accessor or constructor-free name, whose struct rejects a wrong argument (the precedent is the `panel-row-*` and
`index-*` accessors on CONTRACT-LIST's bare list), **V** a value.

**A. Parse and read the note** (what `md-engine-inline`, `-styles`, `-edit`, `-folds`, `md-links`, `md-heading-state`
take)
- `parse-document` C `(->* (string?) (#:extensions extension-set?) document?)`; `all-extensions`, `no-extensions`,
  `gfm-extensions` V (the three `extension-set` values); `extension-set?` S.
- `document?` `document-text` `document-children` `document-extensions` S; `document-blocks` C; `block-at` C
  `(-> document? nat (or/c block? #f))`; `offset->line+col`, `line+col->offset` C.
- The node vocabulary, **every node the parser can make, readers and predicates only, no constructors**:
  blocks `block?` `block-start` `block-end` `block-tokens`, `paragraph?` `heading?` (+ `heading-level`
  `heading-setext?` `heading-keyword`) `thematic-break?` `code-block?` (+ `-fenced?` `-fence-char` `-info`
  `-lines`) `html-block?` (+ `-kind` `-lines`) `block-quote?` `block-quote-children` `list-block?` (+ `-ordered?`
  `-start-number` `-delimiter` `-tight?` `-children`) `list-item?` (+ `-marker-end` `-content-indent` `-task`
  `-children`) `link-ref-def?` (+ `-label` `-dest` `-title`) `table?` (+ `table-alignments` `-head` `-rows`)
  `table-cell?` `front-matter?` `front-matter-fields`; `leaf-block?` C+ `(-> any/c boolean?)`, `block-inlines` C.
  Inlines `inline?` `inline-start` `inline-end` `inline-tokens`, `text?` `text-value` `soft-break?` `hard-break?`
  `emph?` `strong?` `strike?` (+ `-children`) `code-span?` `code-span-value` `link?` `image?` (+ `-kind` `-dest`
  `-title` `-children` `-label`) `raw-html?` `wiki-link?` (+ `-target` `-heading` `-alias`) `tag?` `tag-name`
  `date-ref?` (+ `-date` `-keyword`) `state-keyword?` `state-keyword-keyword`; tokens `token?` `token-role`
  `token-start` `token-end`.
- Style runs, what the Formatted view paints from: `style-runs` C, `run?` `run-start` `run-end` `run-roles`
  `run-node` S, and the constructor `run` C+ `(-> nat nat (listof symbol?) any/c run?)` (`md-engine-styles` cuts
  runs at table cells).
- What the parse says changed (an engine structure provider gives one): `change-report?` and its four readers S.

**B. Edits** (the "list and format edits" of the row)
- `edit` C+ `(-> nat nat string? edit?)` (the constructor: heading cycling makes them, and `patch.rkt` takes `edit` from the library), `edit?`
  `edit-start` `edit-end` `edit-text` S.
- `apply-edits` C, `normalize-edits` C, `map-position` C.
- `toggle-emphasis-edits` `set-heading-level-edits` `toggle-list-edits` `toggle-quote-edits` `list-enter-edits`
  `indent-list-edits` `outdent-list-edits` `toggle-task-edits` `set-task-edits`: all C, as `main.rkt` has them.
- `apply-md-edits!` C+ `(-> text-buffer? (listof edit?) any)` (from `md-doc.rkt`: one undo step, last edit first).
- `current-md-document` C+ `(-> text-buffer? document?)` (the tab's parse, kept by the engine in every
  transaction; falls back to a parse of the text for a tab with another Language).

**C. Heading keywords** (from `md-heading-state.rkt`): `cycle-heading-keyword-edits` C+ `(-> document? nat (listof edit?))`,
`heading-line-at?` C+ `(-> document? nat boolean?)`, `heading-keyword-style-role` C+ `(-> any/c symbol?)`,
`sync-heading-keywords!` C+ `(-> any)`.

**D. Links** (from `md-links.rkt`, gap 2): `link-target-at` C+ `(-> document? nat (or/c string? #f))`,
`resolve-link` C+ `(-> string? (or/c path-string? #f) (values symbol? (or/c string? path?)))`.

**E. Front matter, read and write** (PLATFORM-DESIGN §9.2, M2's open half). The node reader is `front-matter?` and
`front-matter-fields` above, on a parsed note. What `ext/matters.rkt` needs works on **text** (a Library scan reads
the first 8 KB of a file that is not open) and has to be forgiving (a note whose YAML has an unreadable line elsewhere
still names its matter), which the library's tiny reader is not (it answers `#f` for the whole block). So two small
functions are **moved out of `matters.rkt`** (its 40-line reader and the quoting) into this module:
- `front-matter-field` C+ `(->* (string? string?) () (or/c string? #f))` `text field-name`: the value of one
  top-level scalar in the leading `---` block, unquoted; `#f` when there is none or it is empty.
- `front-matter-field-edit` C+ `(-> string? string? string? edit?)` `text field-name value`: the edit that sets
  it: replaces the field's line, else adds the line before the closing fence, else makes a block at the start;
  quotes a value that needs it; keeps the text's line ending. Pure; the caller applies it (`replace-range!`, one
  undo step) or runs `apply-edits` on a string.
`matters.rkt` keeps its public names (`note-matter`, `set-matter-text`, `new-note-text`, …) and their tests.

**Left out, and why.** `make-parser`, `parser-*`, `make-parse-memo`, `reparse`, `covering-edit`,
`parse-memo-extensions`: the incremental parse is the engine's (`structure.rkt` keeps the tree in every state); an
extension reads it with `current-md-document` and does not run a second parser. `markup-tokens`, `block-layouts`,
`layout`, `style-roles`, `token-roles`: layout and role tables of the Formatted view, not asked for (add them with
MD-3 if its brief wants them). `segment-*`, `inline-cell-*`, `paragraph-segments`/`-inlines`, `document-refmap`,
`document-line-index`: representation, not model (`block-inlines` is the reader). All constructors but `edit` and
`run`: an extension reads the tree, it does not build one; the tree is the parser's. `rackmac-markdown/index.rkt`
(`document-links`, `-tags`, `-tasks`, `-dates`, `-headings`): not taken by any feature, and its `document-headings`
clashes with `headings.rkt`'s own name, as its header says; the Library's `index-*` queries in `rackmac/api` are the
public face of it. `document->html`, `document->markdown`: C in `main.rkt`, taken by no feature; trivial to add if
the lead wants them (my recommendation: not now, "nothing exported that the table does not ask for").
`heading-keywords` (the library's parameter): `sync-heading-keywords!` owns it, and the setting
`heading-state-keywords` is the public knob. `selection-range` (`md-doc.rkt`): an alias of `buffer-selection`,
which `rackmac/api` has.

**One question for MD-3, not answered here.** `md-engine-edit` does `(struct-copy md:document doc [children …])`,
which needs `document`'s struct binding, not a function. A function `document-with-children` C+
`(-> document? (listof block?) document?)` would be the public form. It is not asked for by MD-1, so I add it only if
the lead says so.

## 3. Where each comes from, and what must move

Nothing must move. `markdown-lib.rkt` re-exports `main.rkt` whole, so the names in §2 A, B and the contracted
functions are reachable from it. `md-links.rkt`, `md-doc.rkt`, `md-heading-state.rkt` already export what §2 D, B and
C need. **`md-links.rkt` does not change.** The two front-matter functions are new code in `markdown-api.rkt`
(moved from `matters.rkt`). A later move of them into `rackmac-markdown/edits.rkt` (their natural home, since the
library already owns the front-matter reader) needs a file I do not own; say if you want it now.

`md-doc.rkt` loads `buffer-api.rkt` lazily (it sits below the editor), so `markdown-api.rkt` may require it from the
features layer without a cycle. `md-heading-state.rkt` registers a setting and a hook **when it is instantiated**,
which is why §6's shared-instance point matters.

## 4. Contracts, and cost on hot paths

- **Contracts are on this module's boundary and the parser is untouched.** `rackmac-markdown/main.rkt` already puts
  `contract-out` on its entry points; the parser, the inline pass and the run builder inside call `ast.rkt`
  directly and never see a contract. Re-exporting a contracted function from another module does not wrap it
  again (CONTRACT-LIST's header says so too: it finds `contract-out/contract-id-*` as the defining name through
  a re-export), so the C names cost what they cost today.
- **Struct accessors are the only hot names, and they are not wrapped (S).** Measured here (Racket 9.3, median of 7
  runs of 20 M calls): a bare `block-start` 8 ns, the same under `contract-out` as `(-> block? any/c)` 122 ns,
  as `(-> block? exact-nonnegative-integer?)` 156 ns; a predicate under `(-> any/c boolean?)` is not measurably
  slower (11.7 vs 11.2 ns). A style pass that reads 300 000 fields (my estimate for a long note, not a measurement) would pay about
  35 ms more under uniform contracts on every rehighlight, in the extension that MD-3 must hold to "within
  10% of before". The struct already raises a contract error naming the predicate on a wrong argument, so what a
  contract would add is the message's wording. Predicates (S) are bare for the same reason, accessors are bare, and
  everything that is a real function is under a contract.
- **How CONTRACT-LIST counts it.** `tests/api-contract-lint-test.rkt` reads `rackmac/api` only. It gains a second
  target, `rackmac/markdown-api`, sorted by the same compiled-module method, with this rule and **no name list**:
  every export must be (a) under a contract (the `contract-out/` defining name), (b) a macro (none expected), (c) a
  struct accessor or predicate, **checked on the instantiated value** with `struct-accessor-procedure?` /
  `struct-predicate-procedure?` (the library is pure; instantiating it starts no GUI), or (d) one of the three
  `extension-set` values, named with a reason. Anything else fails. R3 (58, `rackmac/api`'s bare names) is printed as
  before and does not change; the new module's counts print on their own line ("markdown-api: N exports: C
  contracted, S struct names, 3 values, 0 other").

## 5. How `tools/layers.rkt` counts it

`public-module?` gains `rackmac/markdown-api.rkt` (the one line). Effects, all intended: a built-in extension (layer
`ext`) may require it, so `ext/matters.rkt` passes the layer lint; BACKLOG stops listing what it re-exports as
"private" for the features that take them from it; R1 does not move (the module is not in its patterns; the
libraries it fronts were never in it). R2 stays 15 (no new allow-list edge: `markdown-api.rkt` is `features` and
requires only lower layers). R3 stays 58 (`api.rkt` is not edited).

## 6. `eval.rkt`: more than one line

Two things, both needed for "an extension loaded through `eval.rkt` may require the module":
1. **The boundary rule.** `private-core-module?` excludes `markdown-api.rkt` beside `api.rkt` and `lang/` (the
   core name is `markdown-api.rkt`; in the app bundle `#%embedded:rackmac/markdown-api:`, which the same
   `core-name` already maps). One line.
2. **A shared instance.** An extension namespace is built by attaching the app's instances of a fixed list of modules
   (`make-editor-namespace`: `racket/base`, `racket/class`, `racket/gui/base`, `racket/list`, `racket/string`,
   `api.rkt`). A module the list does not attach is loaded **again** inside the extension's namespace. For
   `markdown-api.rkt` that would be a second copy of `ast.rkt`, so a `document?` in the extension would reject the
   document the app's engine parsed, and a second `md-heading-state.rkt`, so its `define-setting` and
   `add-hook!` would register twice. So `markdown-api.rkt` joins the attached list, found as `api.rkt` is
   (`define-runtime-module-path-index`, so `raco exe` embeds it and the bundle names it by its embedded symbol).
   About four lines. A test proves it: a document `current-md-document` returns passes the extension's `document?`.

**A question for you: is this module the only door to `rackmac-markdown/`?** BACKLOG found six feature modules that
require `rackmac-markdown/main.rkt` by its own path (46 identifiers), and `eval.rkt` does not refuse that path:
`core-name` is `#f` for anything outside `rackmac/`. An extension that wrote `(require "…/rackmac-markdown/main.rkt")`
would load a **second instance of the library**, with the hazard just described (types that do not match the
app's documents, a `heading-keywords` parameter the app never sets). The layer lint already forbids it for the
built-in `ext/` files (they may require only public modules). My recommendation is yes: add the refusal to the
loader for a file under `rackmac-markdown/` in a checkout (a path test beside `private-core-module?`, with a test
that an extension requiring it is refused with the message "use rackmac/markdown-api"). What I cannot check is the
app bundle's name for that library's modules (no bundle build in this piece); the checkout test is the proof, and
the hand-over says so. The six feature modules keep requiring `main.rkt` until MD-1/2/3 move them into `ext/`,
where the lint turns that into a failure by itself.

## 7. Tests (`tests/markdown-api-test.rkt`, new; and CONTRACT-LIST's)

1. Every identifier `md-engine-inline` takes from `markdown-lib.rkt` (the 36) and from `md-links.rkt` (1) is exported,
   and so is the union the Markdown features take from the five sources (the list printed by BACKLOG today,
   checked in the test as data).
2. The node vocabulary and edits work through it: parse a note with every extension, walk it with only the new
   module's names, apply a list edit and a format edit, cycle a heading keyword, resolve a link.
3. Front matter: read a quoted, single-quoted and bare scalar; an unreadable line elsewhere does not hide the
   field; set replaces, adds before the closing fence, makes a block; CRLF kept; quoting of a colon; the
   text-level read of an unterminated block is `#f`. Written first, against the code that is now in `matters.rkt`,
   so the move is shown to change nothing (`tests/matters-test.rkt` also passes unchanged).
4. A module that requires both `rackmac/api` and `rackmac/markdown-api` compiles: **no name clash** (the node
   vocabulary has names like `text?`, `link?`, `tag?`, `edit`, `run`; checked mechanically, and a clash is solved by
   leaving the name out, not by prefixes).
5. Through the loader: an extension file requiring the module loads, uses it, and the document the app gives it
   passes its `document?` (the shared instance); a private module is still refused; (if you agree to §6's
   question) a file under `rackmac-markdown/` is refused.
6. CONTRACT-LIST: the second target, as §4. Layer lint: `ext/matters.rkt` is clean; R2 15.

## 8. What I need from you

1. Agree **S** for accessors and predicates (bare, checked by the test as struct accessors), or say you want the cost
   of 100+ ns per field read accepted for uniform contracts. I recommend S.
2. §6: attach `markdown-api.rkt` in `make-editor-namespace` (needed), and **refuse `rackmac-markdown/` for
   extensions in the loader** (my recommendation).
3. §2 E: the two front-matter functions live in `markdown-api.rkt` now, with a later move to the library if you
   want it. Or: I ask for `rackmac-markdown/edits.rkt` now.
4. `document-with-children` for MD-3 (§2), `document->html` / `document->markdown` (§2): add now, or later.
5. README's extension guide: a short paragraph that `rackmac/markdown-api` exists (not in my Owns).
