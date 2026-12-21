# Markdown's public library: `rackmac/markdown-api.rkt` (MD-LIB; design note, 2026-12-19)

_Since Markdown's move (fast path, 2026-12-20) the module is `rackmac/ext/markdown/api.rkt`, the Markdown extension's door (rule 4), and `md-outline`, `md-table-model`, `md-doc` and `md-heading-state` moved with it into `rackmac/ext/markdown/`. eval.rkt no longer pre-attaches it, and `rackmac-markdown/` is no longer refused (rule 1). The note below is the design as written then._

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
`tools/layers.rkt`'s `features` layer by default, which may require everything below it, so R2 does not move. This piece edits none of `md-engine-inline.rkt` (REGIONS is in it), `command.rkt`, `editor.rkt`,
`frame.rkt`, `commands.rkt` (wave 6) or `api.rkt` (REGIONS).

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
`heading-keywords` (the library's parameter): a parse-time override only; since #762 a note's heading
keywords are its own `workflow:` line (no setting), and `document-workflow` is the public face. `selection-range` (`md-doc.rkt`): an alias of `buffer-selection`,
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

## 4. Contracts, and cost on hot readers

- **Contracts are on this module's boundary and the parser is untouched.** `rackmac-markdown/main.rkt` already puts
  `contract-out` on its entry points; the parser, the inline pass and the run builder inside call `ast.rkt`
  directly and never see a contract. Re-exporting a contracted function from another module does not wrap it
  again (CONTRACT-LIST's header says so too: it finds `contract-out/contract-id-*` as the defining name through
  a re-export), so the C names cost what they cost today.
- **The measurement the lead asked for.** The readers MD-1's decorations call are the `block-*`, `inline-*`,
  `token-*` and `*-children` accessors and the node predicates. Workload: a generated 312 KB, 5 500-line note
  (`rackmac-markdown/tests/notes-gen.rkt`, all extensions on), parsed once, then the **whole tree walked** the way
  `md-engine-inline` walks it (blocks, their tokens, every inline, every token): **386 488 reader calls per walk**.
  The same walk was run five ways, 61 rounds interleaved (so a loaded machine hits all alike), median of the rounds
  (the method of `tests/hook-budget-test.rkt`: medians, never one run; this machine also had other sessions running,
  so read the minimums too):

  | readers | median | min |
  |---|---|---|
  | bare (as `markdown-lib.rkt` exports them) | 6.2 ms | 3.4 ms |
  | `contract-out` `(-> any/c any/c)` (arity only: the cheapest contract there is) | 20.0 ms | 13.6 ms |
  | `(-> any/c nat)` on position readers | 18.4 ms | 14.5 ms |
  | `(-> block? any/c)` (the struct's own predicate as domain) | 21.3 ms | 14.3 ms |
  | `(-> block? nat)` | 22.9 ms | 15.9 ms |
  (predicates under `(-> any/c boolean?)` in every contracted row.)

  **No contract is cheap here.** The cost is the wrapper, about 35 ns per call whatever the contract says (even
  one that checks nothing), not the check. A full pass over a 312 KB note goes from about 6 ms to about 19 ms
  (about 3 times), and a keystroke's frame is 16 ms. Whether MD-1's pass is a full walk or only the changed blocks
  (it has `change-report-blocks`) is MD-1's to say; at 386 000 calls a full walk is the worst case, and MD-3's
  keystroke target (within 10% of before) is for the styles, which read these same fields.
- **Therefore the rule I propose (S), held by the contract test:** **no bare export, except a struct's own accessor
  or predicate, which the test verifies on the instantiated value.** A struct accessor already raises a contract
  error that names the struct's predicate on a wrong argument, so what a contract adds is only the wording of the
  message. Everything that is a real function is under a contract; only the 3 `extension-set` values (§2 A) are named.
  If you want uniform contracts anyway, the choice is `(-> any/c any/c)`-style on each accessor (`any/c` domain,
  result kept to `nat?` or `any/c`) and the numbers above are the price; the test rule then has no struct case.
- **How CONTRACT-LIST counts it.** `tests/api-contract-lint-test.rkt` reads `rackmac/api` only. It gains a second
  target group, the **public library modules**: `rackmac/markdown-api` (which carries `md-outline` and `md-table-model` too, §5), sorted by the same compiled-module method, with this rule and **no name list**: every
  export must be (a) under a contract (the `contract-out/` defining name), (b) a macro (none expected), (c) a
  struct accessor or predicate, **checked on the instantiated value** with `struct-accessor-procedure?` /
  `struct-predicate-procedure?` (these modules are GUI-free; instantiating them starts no GUI), or (d) one of the
  three `extension-set` values, named with a reason. Anything else fails. R3 (58, `rackmac/api`'s bare names) prints
  as before and does not change; the new group prints on its own line.

## 5. Which pure `md-*` modules become public (the lead's point 3), and R1

R1's patterns catch two GUI-free Markdown modules, headed "Pure (no GUI)": **`rackmac/md-outline.rkt`**
(`outline-heading` struct, `document-outline`, `previous-sibling`, `next-sibling`, `heading-subtree-end`; used by
`outline-structure.rkt`) and **`rackmac/md-table-model.rkt`** (`table-at` struct, `table-at-caret`,
`extract-header`, `extract-rows`, `render-table`, `tab-target`, the row and column edits, `sort-by-column` and
others; used by `md-tables.rkt`, 18 identifiers). (`table/markdown.rkt` is also "Pure" but is not an R1 pattern.)
An extension file may require only public modules, and a built-in extension may not require a sibling, so once
`md-tables` moves into `ext/` (MD-2) it can reach its model only if the model is public; `md-outline` likewise for
an outline extension.

- **Decided (the lead, 2026-12-19; as built):** the two modules reach an extension **through `markdown-api.rkt`**, which
  re-exports them, and the contracts are on **markdown-api's `provide`**, not in `md-outline.rkt` and
  `md-table-model.rkt` (so `md-tables.rkt`'s own calls stay uncontracted and neither file is touched). Struct readers and
  predicates (`outline-heading-*`, `table-at-t`/`-row`/`-col`) are bare under rule S; the constructors are left out;
  every function is under a contract (`document-outline`, `heading-subtree-end`, the two sibling lookups, `table-at-caret`,
  `extract-header`, `extract-rows`, `render-table`, `tab-target`, the row and column edits, `sort-by-column`). No name
  clashes with the node vocabulary or `rackmac/api` (the §7 test 4 builds a module that requires both).
- **The door stays one.** `eval.rkt` still refuses `md-outline.rkt` and `md-table-model.rkt` by their own paths ("private core
  module"); `markdown-api.rkt` is the only name. So they are **not** in `public-module?` (the layer lint would then call
  them requirable while the loader says no). Instead `tools/layers.rkt` has a two-name list, `door-fronted-modules`, and
  `tools/api-backlog.rkt`'s `r1-module?` skips it (one `not` line). `tests/markdown-api-test.rkt` holds the list to
  markdown-api's requires and checks that both are not `public-module?`, not features and refused by path.
  **R1: 53 → 51** (`racket tools/api-backlog.rkt`).
- Name clashes with `rackmac/api` and with each other are checked mechanically (§7 test 4), as for `markdown-api`.

## 6. `eval.rkt`: more than one line, and the only door

1. **The boundary rule.** `private-core-module?` also excludes the public library modules (`markdown-api.rkt` only: §5's two modules stay
   private and are reached through it). In the bundle its embedded name is
   `#%embedded:rackmac/markdown-api:`, which `core-name` already maps.
2. **A shared instance.** An extension namespace is built by attaching the app's instances of a fixed list of modules
   (`make-editor-namespace`). A module the list does not attach is loaded **again** in the extension's namespace.
   (Correction after building it: `api.rkt`'s own closure already attaches `ast.rkt`, `markdown-lib`, `md-links` and
   `md-heading-state`, so a second copy of the types and of the setting did not threaten today. What the list adds is
   `md-doc.rkt` and `markdown-api.rkt` themselves: one instance of the door, and no dependence on `api.rkt`'s closure
   staying as it is.) So `markdown-api.rkt` joins the list, which is data in `eval.rkt` (`attached-core-modules`,
   with `public-core-modules` and `refused-libraries`), found as `api.rkt` is (`define-runtime-module-path-index`, so
   `raco exe` embeds it). The test fails without the entry (a second `md-doc` instance) and passes with it.
3. **The only door (yes, as you recommend).** `eval.rkt` refuses `rackmac-markdown/` from an extension; `markdown-api`
   is the way in. Today `core-name` is `#f` for anything outside `rackmac/`, so such a require goes through.
   - Checkout rule: a requirement whose target file is under the sibling `rackmac-markdown/` directory, made from a
     module that is neither core nor itself in that directory, is refused with "extensions may only use
     rackmac/api and rackmac/markdown-api, not the library rackmac-markdown/…". (The library's own files
     require each other, and `markdown-lib.rkt` requires it from core: both pass.)
   - **Does BUNDLE's embedded-name rule need a line? Yes.** In the bundle an extension's `(require rackmac-markdown)`
     is answered from the app's registry (`share-embedded-libraries`), as `rackmac-text` still is (BUNDLE
     handover), so it already gets the **app's own instance** there, and the type-mismatch hazard is a checkout
     one. But the rule is not only about instances: the door is the contract layer, and `core-name`'s prefix
     `#%embedded:rackmac/` does **not** match the library's embedded name, which by raco exe's rule (the module's
     collection path, as `rackmac/editor` is `#%embedded:rackmac/editor:`) is
     `#%embedded:rackmac-markdown/main:` (the character after `rackmac` is `-`, not `/`). So one line: a second
     prefix `#%embedded:rackmac-markdown/` for the library, with the same `for-tests` parameter, as `embedded-prefix`
     has, so a checkout can test it.
   - **What I cannot prove:** the embedded name itself. It is raco exe's convention and BUNDLE's probe confirmed it for
     `rackmac/…`; nobody has built the app to see `rackmac-markdown/main`. The test (like `tests/lang-test.rkt`'s) feeds
     `core-name`'s bundle branch a symbol of that form in a checkout. The hand-over lists "build the app, require
     `rackmac-markdown` from an extension, expect the refusal" as a live check no test drove.
   - The six core modules that require `rackmac-markdown/main.rkt` by its own path (`md-doc`, `md-format`, `md-lists`,
     `md-tables`, `md-outline`, `md-table-model`) are **not touched**; they are core, not extensions. The layer
     lint already turns the same require in a built-in `ext/` file into a failure.

## 7. Tests (`tests/markdown-api-test.rkt`, new; and CONTRACT-LIST's)

1. **Done-when, as the lead worded it** (I do not edit `md-engine-inline.rkt`; REGIONS is in it and MD-1 rewrites
   its requires): a test calls `uses-of` from `tools/api-backlog.rkt` on `md-engine-inline.rkt` and checks that **every
   identifier it takes from `markdown-lib.rkt` and `md-links.rkt` is exported by `markdown-api.rkt`** (the
   `module->exports` names). Today that is the 36 and 1. The same check runs on the other Markdown feature modules'
   uses of `markdown-lib.rkt`, `md-doc.rkt`, `md-heading-state.rkt`, `md-links.rkt` and `rackmac-markdown/main.rkt`
   (the union, minus what §2 leaves out on purpose, which the test names). `uses-of` expands the file and takes a few
   seconds. When MD-1 moves `md-engine-inline`, the file is gone: the test then checks `ext/markdown-inline.rkt`
   if it exists and says so, so MD-1 changes one path, not the test's idea.
2. The node vocabulary and edits work through the module: parse a note with every extension, walk it with only the
   new module's names, apply a list edit and a format edit, cycle a heading keyword, resolve a link.
3. Front matter, read and write: a quoted, single-quoted and bare scalar; an unreadable line elsewhere does not
   hide the field; set replaces, adds before the closing fence, makes a block; CRLF kept; a colon is quoted; an
   unterminated block is `#f`. Written first against the code now in `matters.rkt`, so the move is shown to change
   nothing; `tests/matters-test.rkt` passes unchanged, and `ext/matters.rkt` then has no front-matter reader of its own.
4. A module that requires both `rackmac/api` and every public library module compiles: **no name clash**
   (checked mechanically; a clash is solved by leaving the name out of the new module, not by prefixes).
5. Through the loader: an extension file requiring `rackmac/markdown-api` loads, uses it, and the document the app
   gives it passes its `document?` (the shared instance); a private module is still refused; an extension requiring a
   file under `rackmac-markdown/` is refused; `core-name` of the bundle name `#%embedded:rackmac-markdown/main:` is
   refused with the prefix parameter set (a checkout cannot build the bundle).
6. CONTRACT-LIST: the library-modules group, as §4. The layer lint: `ext/matters.rkt` is clean, R2 stays 15.
   `racket tools/api-backlog.rkt` after the piece: R1 51.

## 8. What I need from you

1. **Contracts (§4).** I measured it and no contract is cheap: about 35 ns a call whatever it checks (a 312 KB
   full walk: 6 ms bare, about 19 ms contracted). I recommend S: bare struct accessors and predicates, verified by the
   test as struct procedures, every function under a contract. Or uniform contracts at the price above. Which?
2. **§5:** make `md-outline` and `md-table-model` public (R1 53 → 51), with `contract-out` added in those two files
   (outside my Owns: yes or no)?
3. **§6:** attach `markdown-api.rkt` in `make-editor-namespace` (needed); refuse `rackmac-markdown/` for extensions in
   the loader, with the embedded-prefix line and a checkout test (yes, as you recommend, so this is what I do unless
   you say otherwise).
4. **§2 E:** the two front-matter functions live in `markdown-api.rkt` now, with a later move into
   `rackmac-markdown/edits.rkt` if you want it (not my file).
5. `document-with-children` for MD-3 and `document->html` / `document->markdown`: now or later (I recommend later).
6. README's extension-guide paragraph: not in my Owns.

## 9. Answered, and as built (2026-12-19)

The lead agreed the note (PLAN §10, "Wave 7's briefs"): bare struct accessors and predicates under the rule of §4;
the attached and refused lists as data; the front-matter functions in `rackmac-markdown/edits.rkt` and exported
from `main.rkt` under `contract-out` (so `markdown-api.rkt` only re-exports); `md-outline` and `md-table-model` not
re-exported through `markdown-api.rkt` with the contracts on its provide, and listed as `door-fronted-modules` so R1 stops counting them (53 → 51; the lead's second answer on point 3); `document-with-children`, `document->html` and
`document->markdown` are open asks in `EXTENSION-API-BACKLOG.md`; the README paragraph is in. The As-built note is in
the plan's MD-LIB row. The module has 168 exports: 52 under a contract, 113 struct accessors and predicates, 3
extension-set values, 0 other (`racket tests/api-contract-lint-test.rkt` prints them on their own line; R3 stays 58).
