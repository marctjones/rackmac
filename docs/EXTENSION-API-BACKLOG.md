# Extension API backlog

What the feature modules outside `ext/` take from private core modules, found by `tools/api-backlog.rkt`
(piece BACKLOG of wave 4, `docs/PLAN-2026-12-18-BEYOND-EMACS.md`). This is **the run on `main` after
wave 3's U and R (`373aecd`, 2026-12-18)**, re-run by the lead when wave 4 was rebased onto it. The first run, on
the branch before U and R, gave R1 = 56; U's deletions (`md-checkbox`, `md-front-matter`, `md-strike`, `md-style`)
took it to 52, and R's rename moved a few identifiers between modules (the run below). Both top-10 tables and the MD-1
section read the same in both runs. Re-run after any piece that moves modules:

```bash
racket tools/api-backlog.rkt             # R1, the counts, the tables, the two top 10s
racket tools/api-backlog.rkt --modules   # also each feature module's own list, and its requires that take nothing
racket tools/api-backlog.rkt --public    # also what api.rkt already exports of it
```

It compiles what is stale first (`compiler/cm`, the same as `raco make`), so one command is a whole run: about 15 s
when compiled. It exits 1, and says so in the header, if a module would not expand, so a ratchet is never undercounted.

## R1 and the totals

**R1 = 52** feature modules outside `ext/` (the plan's R1 patterns: `md-*`, `docling-*`, `docx-*`, `lang-*`,
`text-engine/md-engine-*`; no module in `ext/` and no public module `lang/*`): Markdown **17**, Docling 18, Word 8,
Languages 9. The plan's target for Markdown is 0. 9 of the 52 are GUI-free modules headed "Pure (no GUI)" (`md-outline`,
`md-table-model`, the `docling/` model); MD-LIB makes the Markdown ones public through `markdown-api` and they stop counting (two fewer in R1).

**60** feature modules outside `ext/` in all: R1's 52 and 8 more that LINT's table calls file formats (`doc-style`,
`table-codec`, `table-document`, `table-view`, and the engine's `code-*` and `csv-structure`). 53 of the 60 take at
least one identifier from a private module of `rackmac/`; 53 take one that `api.rkt` does not export.

**804** distinct private identifiers are taken. **59** are already on `api.rkt` (`add-hook!`, `define-command`,
`current-buffer`, `setting-ref` ...); the other **745** are the backlog. They split three ways, and only the first is the
shell's work:

| class | identifiers | feature modules | what it is |
|---|---|---|---|
| **core** | 170 | 39 | the shell, engine, pure core and services: `view.rkt`, `view-kinds.rkt`, `engine-extensions.rkt`, `ui/gfx.rkt`, `ui/tokens.rkt`, `keymap.rkt`, `recovery.rkt` ... |
| **library** | 222 | 25 | the shims `text-lib.rkt`, `markdown-lib.rkt`, `docx-lib.rkt`: `rackmac-text/`, `rackmac-markdown/`, `rackmac-docx/` under another name. MD-LIB's question, and a larger one than the plan says (below) |
| **family** | 353 | 39 | another feature module (`docling/model.rkt`, `md-doc.rkt`, `docx-document.rkt` ...). It moves with the feature, so it is no API unless a firm's extension would want it too |

Not in those numbers: 6 feature modules require `rackmac-markdown/main.rkt` by its own path (46 identifiers). `eval.rkt` refuses
only `rackmac/`, so it does not refuse that; `api.rkt` does not export it either. They sit in their own table below.

## The 10 most-used private identifiers

By the number of feature modules that use the identifier, over everything private (`rackmac/` except `api.rkt` and `lang/*`).
Ten is a cut through a tie: 8 identifiers have 6 users and the tool takes two of them by name order; six others (`make-transaction`,
`decoration-to`, `decorations-in`, `text-offset->line`, `block-level`, `run-text`) stand as high as the 9th and 10th.

| # | users | identifier | from | an API for it would be |
|---|---|---|---|---|
| 1 | 9 | `text-ref-string` | `text-lib.rkt` (`rackmac-text/rope`) | the read side of the immutable text, one contracted module: length, slice to string, offset to line and back (with 7, 8 below) |
| 2 | 8 | `block-ref` | `docling/model.rkt` | none for the shell: Docling's own model accessor; a family edge that moves with Docling |
| 3 | 8 | `decoration-from` | `text-lib.rkt` (`rackmac-text/decorations`) | the decoration value a state field provides, as a public vocabulary (spec, from, to, kind) with contracts: VIEW-API |
| 4 | 8 | `decoration-spec` | `text-lib.rkt` | the same vocabulary: how a provider builds one |
| 5 | 7 | `jref` | `docling/json.rkt` | none: Docling's JSON reader, family |
| 6 | 7 | `changes-map-pos` | `text-lib.rkt` (`rackmac-text/changes`) | map a position through a transaction's changes: one public `map-position` over text changes |
| 7 | 7 | `editor-state-text` | `text-lib.rkt` (`rackmac-text/state`) | read the text of an engine state: `state-text`, the engine twin of `buffer-substring` |
| 8 | 7 | `text-length` | `text-lib.rkt` | with 1: the read side of the text |
| 9 | 6 | `jobj?` | `docling/json.rkt` | none: family |
| 10 | 6 | `block-label` | `docling/model.rkt` | none: family |

That list is honest and not much use for wave 7: seven of the ten are the text library and Docling's own model. **The top 10
of the core alone** (no shim, no family module) is what the shell has to open; the cut again falls inside a tie, at 4:

| # | users | identifier | from | an API for it would be |
|---|---|---|---|---|
| 1 | 5 | `engine-document-of` | `text-engine/document.rkt` | the engine document a tab holds: one accessor beside `buffer-structure` (the tab's document, read-only) |
| 2 | 5 | `register-engine-extension!` | `text-engine/engine-extensions.rkt` | state extensions (fields, filters, listeners) for a document kind, through the dispatcher pattern of `ext-transactions.rkt:6-10` so a loaded or unloaded extension reaches open tabs: VIEW-API |
| 3 | 5 | `register-style-source!` | `text-engine/view-kinds.rkt` | a style source (ranges to text styles), with unload and an `owner.rkt` undo: VIEW-API |
| 4 | 5 | `doc-dispatch!` | `text-engine/view.rkt` | send a transaction to a tab's shared document: one `dispatch!` on the document the tab holds, the call the undo tree and the owner already see |
| 5 | 5 | `token` | `ui/tokens.rkt` | read a theme token (colour, size) so drawing follows Appearance: a public `theme-token` |
| 6 | 4 | `make-keymap/pairs` | `keymap.rkt` | a Language builds its own keymap from name pairs: the missing half of `bind-key!` |
| 7 | 4 | `mac?` | `platform.rkt` | the platform predicates (`mac?`, `windows?`), plain functions: free to export |
| 8 | 4 | `register-backup-restorer!` | `recovery.rkt` | how a Language restores a recovery file: one registrar with unload |
| 9 | 4 | `shared-doc-state` | `text-engine/view.rkt` | read the state of a tab's shared document: with 1 and 4, the document's three-call surface |
| 10 | 4 | `draw-text!` | `ui/gfx.rkt` | the drawing calls (`draw-text!`, `fill-rect!`, `stroke-line!`, rounded rectangles, clip, path); VIEW-API's owner rule is "through `ui/gfx.rkt` inside the layout's rectangle", so export that module's drawing subset, not a canvas |

## What this means for wave 7

The question is what MD-1 (`md-engine-inline.rkt` and `md-links-open.rkt` become `ext/markdown-inline.rkt`) still needs from
the core. Read from `--modules`; `md-engine-inline.rkt` takes 82 backlog identifiers from 11 private modules, `md-links-open.rkt`
takes 4 from 3 (and 4 that `api.rkt` has).

**View registries that must be public (VIEW-API, on the dispatcher pattern):**
- `view-kinds.rkt`: `register-replace-kind!`, `register-widget-kind!`, `register-style-source!` (the three MD-1 uses). `register-gutter-kind!`, `text-style`, `line-layout/px`, `register-page-look!` follow for MD-3 and Docling.
- `engine-extensions.rkt`: `register-engine-extension!`.
- `text-engine/view.rkt`: the click slot `set-view-command-click-handler!` and the hover slot `set-view-hover-handler!`. Both are single slots. The click slot has one user now (`md-engine-inline`). Hover has two: `md-engine-folds` reads `view-hover-handler` and wraps it, which works only because it requires `md-engine-inline` first. A registry of handlers, not slots, comes first; unloading one extension must not drop the other.
- `structure.rkt`: `structure-last-report`, `structure-report-ranges`, `structure-report-detail`, `state-has-structure?`, `structure-provider` (`api.rkt` exports the structure queries, `structure-root`, `structure-at` and the like, and not these report reads).

**Shell and service functions that must be public:**
- the document surface: `shared-doc-state` (and `doc-dispatch!`) for the tab's document;
- drawing and look: the `ui/gfx.rkt` set (13 functions) and `ui/tokens.rkt`'s `token`;
- `platform.rkt`'s `mac?` and `windows?` (free);
- `library/wiki-ui.rkt`'s `follow-wiki!`, for `md-links-open` (a Library feature the extension must call: a command or a hook, not a module).

**Three gaps the plan does not name** (each blocks MD-1 as written):
1. **The text library.** `md-engine-inline` takes 17 identifiers from `text-lib.rkt` (decorations, state fields, changes). Nothing of `rackmac-text/` is on `api.rkt` (one name through the shim) and no piece makes it public: MD-LIB covers `rackmac-markdown/` only. 15 feature modules take 72 identifiers from `text-lib.rkt`. A decoration and state-field vocabulary has to join VIEW-API's list, or an MD-LIB twin for text.
2. **`md-links.rkt`** (`link-target-at`, `resolve-link`) is in no piece's list (MD-1 names `md-links-open`, MD-2 and MD-3 do not name `md-links`). MD-1 cannot leave without it: it goes in MD-LIB's module or moves into the extension.
3. **`md-engine-styles.rkt`'s `state-source-view?`** is used by `md-engine-inline` and `md-engine-folds`, and the module belongs to MD-3, the last piece. Either the predicate becomes a public state read or it moves out before MD-1.

Also: MD-LIB has to cover what `md-engine-inline` takes from `markdown-lib.rkt`: 36 identifiers (the `block-*`, `inline-*`, `token-*`, `*?` predicates and `*-children` readers of the parsed document).

_Since Markdown's move (fast path, 2026-12-20) the module is `rackmac/ext/markdown/api.rkt`, the Markdown extension's door (rule 4); `md-links.rkt` is gone and `md-doc`, `md-heading-state`, `md-outline` and `md-table-model` moved into `rackmac/ext/markdown/`. The paragraph below is MD-LIB as written then._

**MD-LIB (2026-12-19, `rackmac/markdown-api.rkt`): gap 2 and the 36 identifiers are closed.** `link-target-at`, `resolve-link` and every
identifier the Markdown feature modules take from `markdown-lib.rkt`, `md-doc.rkt`, `md-heading-state.rkt`, `md-links.rkt` and
`rackmac-markdown/main.rkt` are exported by it (`tests/markdown-api-test.rkt` checks that with this tool's `uses-of`, for `md-engine-inline`
and for the other Markdown feature modules). Open asks it leaves, for the pieces named:
- **`document-with-children`** (MD-3, with `md-engine-edit`): `md-engine-edit` does `(struct-copy md:document doc [children ...])`, which needs the
  struct's binding. The public form is a function `(document-with-children doc blocks)`.
- **`document->html` and `document->markdown`** (H5, if an export needs them): contracted in `rackmac-markdown/main.rkt`, taken by no feature, so not
  exported yet.
- **`heading-keywords`** (the library's parameter) and `selection-range` (`md-doc.rkt`, an alias of `buffer-selection`) stay out: `sync-heading-keywords!`
  owns the first and `rackmac/api` has the second. A feature that wants either says so here.
- **`md-outline.rkt` and `md-table-model.rkt`** ("Pure (no GUI)", counted in R1) are public **through `markdown-api.rkt`**, which re-exports them with the contracts on its own provide; their files are untouched and `eval.rkt` still refuses them by their own paths. `tools/layers.rkt`'s `door-fronted-modules` lists them and `r1-module?` skips them: **R1 two fewer (53 → 51 in this tree)**. MD-2's `md-tables` needs only `rackmac/markdown-api` for its model.
- **`rackmac-text/`** is TEXT-API's twin: `eval.rkt` has the two lists (`attached-core-modules`, `refused-libraries`) ready for one entry each.

## How it reads, and what it does not see

It expands each module, in one namespace, and reads the binding of each identifier the author wrote (`identifier-binding`):
so `only-in`, `rename-in`, `prefix-in`, `all-from-out` and a macro's own require come out right. The group is the module the
feature **required it from** (`editor.rkt`, not the module that defines it); the "defined in" line says where it lives. A use of
a macro (`define-command`) is found through the `'origin` property, a struct name in `match` through `'disappeared-use`.
Identifiers a macro adds (what `define-command` expands to) are not the feature's and are not counted. "Already public" means
`api.rkt` exports the same name from the same defining module (a name wrapped by `contract-out` matches by name).

Not seen:
- **Method sends**: `(send d current-view)`, `(send view get-doc)`. The classes' interfaces (`engine-document%`, the view) are API too, and not in these tables.
- `lazy-require` and `dynamic-require` (run-time requires, as in `tools/layers.rkt`), and submodules (a `test` module's needs are not the feature's).
- A require kept only for its effect takes no identifier: 20 such require edges in 17 modules are listed by `--modules` as "requires, takes none" (a registration at instantiation, or a macro's require, or a use the walker missed).

## Where the plan turned out different

- R1's "today" is 56, not "15 of 33": that was the narrower count (modules that require `editor`, `frame` or `buffer`). Counted here by pattern: the `docling/` directory (8 modules, 7 of them pure) counts, so do `text-engine/docling-*` (3) and the emptied modules U deleted (`md-checkbox`, `md-front-matter`, `md-strike`, `md-style`), which U's merge took off: 52 now.
- MD-1's "needs" (VIEW-API, MD-LIB, BUNDLE) leave out the three gaps above.

## The run

`racket tools/api-backlog.rkt`, complete:

```text
API backlog: what the feature modules outside ext/ take from modules an extension may not require
(private = a module of rackmac/ other than api.rkt and lang/*; checked 2026-12-18)

R1 = 52   feature modules outside ext/ in R1's patterns: md-*, docling-*, docx-*, lang-*, text-engine/md-engine-*
          (9 of those are GUI-free modules headed "Pure (no GUI)"; MD-LIB makes the Markdown libraries public and they stop counting)
          by family: Markdown 17 (md-*, md-engine-*; the plan's target for it is 0), Docling 18, Word 8, Languages 9 (lang-*)
Feature modules not under ext/: 60   (R1's 52, and 8 more that the layer table counts as file formats: tables, strike, doc-style, code-*, csv-structure)
  53 of them take at least one private identifier; 53 take one that api.rkt does not export
  804 distinct private identifiers are taken, 745 of them not on api.rkt (the backlog), 59 already on it

The backlog, by what the identifier belongs to:
    ids  mods    class   what
    170    39     core   the shell, engine, pure core and services: the API backlog proper
    222    25  library   libraries and their shims: MD-LIB's question
    353    39   family   another feature module: moves with the feature

CORE: what a feature takes from the shell, engine, pure core and services; api.rkt does not export it

rackmac/ui/tokens.rkt   [engine; 5 identifiers; used by 8 feature modules]
   5: token
   3: current-appearance
   1: contrast-ratio set-appearance! token-hex

rackmac/keymap.rkt   [pure; 4 identifiers; used by 7 feature modules]
   4: make-keymap/pairs
   2: lookup-key
   1: keymap-bind! make-keymap

rackmac/text-engine/view.rkt   [engine; 9 identifiers; used by 7 feature modules]
   5: doc-dispatch!
   4: shared-doc-state
   2: set-view-hover-handler!
   1: doc-watch! make-shared-doc set-view-command-click-handler! view-clipboard-reader view-clipboard-writer view-hover-handler

rackmac/document-kind.rkt   [shell; 5 identifiers; used by 6 feature modules]
   3: document-open?
   2: docx-document? editable-document?
   1: markdown-note? table-document?

rackmac/text-engine/document.rkt   [engine; 3 identifiers; used by 6 feature modules]
   5: engine-document-of
   3: engine-document%
   2: make-engine-state

rackmac/text-engine/view-kinds.rkt   [engine; 11 identifiers; used by 6 feature modules]
   5: register-style-source!
   3: register-replace-kind!
   2: text-style
   1: line-layout line-layout/px line-style register-gutter-kind! register-page-look! register-widget-kind! style-font text-style-color

rackmac/command.rkt   [pure; 5 identifiers; used by 5 feature modules]
   3: run-command/safe
   2: register-command!
   1: command-checked command-checked? command-menu-label

rackmac/text-engine/engine-extensions.rkt   [engine; 1 identifiers; used by 5 feature modules]
   5: register-engine-extension!

rackmac/text-engine/structure.rkt   [engine; 12 identifiers; used by 5 feature modules]
   3: state-has-structure? structure-provider
   2: structure-last-report structure-report-detail
   1: full-structure-report structure-field structure-provider-effect structure-provider-transaction structure-reparse-transaction structure-report structure-report-ranges structure-tree

rackmac/buffer.rkt   [shell; 4 identifiers; used by 4 feature modules]
   2: set-engine-claimer!
   1: large-file-threshold old-name? set-plain-text-claimer!

rackmac/editor.rkt   [shell; 3 identifiers; used by 4 feature modules]
   3: register-tab-engine!
   1: current-document tab-engine-for

rackmac/frame.rkt   [features; 3 identifiers; used by 4 feature modules]
   2: register-menu-group-scope! register-menu-scope!
   1: register-submenu!

rackmac/mode.rkt   [pure; 8 identifiers; used by 4 feature modules]
   3: text-codec
   2: mode-chain mode-name
   1: all-modes find-mode mode-display-name mode-local mode-role

rackmac/platform.rkt   [pure; 2 identifiers; used by 4 feature modules]
   4: mac?
   1: windows?

rackmac/recovery.rkt   [features; 1 identifiers; used by 4 feature modules]
   4: register-backup-restorer!

rackmac/ui/gfx.rkt   [engine; 17 identifiers; used by 4 feature modules]
   4: draw-text!
   3: fill-rect! measure-gfx text-extent text-width
   2: draw-image-scaled! fill-rounded-rect! gfx-set-smoothing! stroke-line! stroke-rect! stroke-rounded-rect!
   1: call-with-clip fill-path! make-path path-close! path-line-to! path-move-to!

rackmac/annotations.rkt   [features; 19 identifiers; used by 3 feature modules]
   2: annotation-anchor annotation-id annotation-text make-annotation make-annotation-provider register-annotation-provider!
   1: annotation-author annotation-capabilities annotation-kind annotation-provider-list annotation-replies annotation-state annotation-time find-annotation make-reply make-session-store offset-range? reply-text session-store-set!

rackmac/fileio.rkt   [pure; 3 identifiers; used by 3 feature modules]
   2: decode-file encode-text
   1: decode-text

rackmac/headings.rkt   [features; 6 identifiers; used by 3 feature modules]
   2: doc-heading register-headings-provider!
   1: doc-heading-end doc-heading-level doc-heading-start doc-heading-text

rackmac/owner.rkt   [pure; 4 identifiers; used by 3 feature modules]
   2: register-undo!
   1: current-extension make-extension unload-extension!

rackmac/table/delimited.rkt   [pure; 8 identifiers; used by 3 feature modules]
   1: dialect-delimiter needs-quotes? numeric? quote-text read-delimited sniff-dialect sniff-style tsv-dialect

rackmac/document.rkt   [pure; 2 identifiers; used by 2 feature modules]
   2: anchor-locator make-anchor

rackmac/input.rkt   [shell; 1 identifiers; used by 2 feature modules]
   2: event->key

rackmac/modes.rkt   [shell; 2 identifiers; used by 2 feature modules]
   1: code-keymap markdown-key-pairs

rackmac/table/ops.rkt   [pure; 7 identifiers; used by 2 feature modules]
   2: natural-compare
   1: apply-op! op:delete-columns op:delete-rows op:insert-columns op:insert-rows op:sort-rows

rackmac/ui/layout.rkt   [pure; 3 identifiers; used by 2 feature modules]
   1: bar-border bar-spacing prose-measure

rackmac/highlight.rkt   [features; 1 identifiers; used by 1 feature modules]
   1: racket-token-key

rackmac/library/recents.rkt   [features; 3 identifiers; used by 1 feature modules]
   1: find-recent recent-entry-view set-recent-view!

rackmac/library/wiki-ui.rkt   [features; 1 identifiers; used by 1 feature modules]
   1: follow-wiki!

rackmac/pollen-detect.rkt   [features; 3 identifiers; used by 1 feature modules]
   1: pollen-available? pollen-install-command reset-pollen!

rackmac/table/markdown.rkt   [pure; 3 identifiers; used by 1 feature modules]
   1: decode-markdown-cell markdown-table markdown-table-parts

rackmac/table/model.rkt   [pure; 1 identifiers; used by 1 feature modules]
   1: table-texts

rackmac/text-engine/layout.rkt   [engine; 3 identifiers; used by 1 feature modules]
   1: decoration-set-unfold unfold-effect unfold-hits?

rackmac/text-engine/line-decorations.rkt   [engine; 1 identifiers; used by 1 feature modules]
   1: touched-lines

rackmac/text-engine/live-docs.rkt   [engine; 1 identifiers; used by 1 feature modules]
   1: each-live-doc!

rackmac/text-engine/mark-style.rkt   [engine; 1 identifiers; used by 1 feature modules]
   1: make-mark-style

rackmac/text-engine/spell-marks.rkt   [engine; 1 identifiers; used by 1 feature modules]
   1: dirty->regions

rackmac/ui/controls/main.rkt   [features; 3 identifiers; used by 1 feature modules]
    defined in: rackmac/ui/controls/bar.rkt, rackmac/ui/controls/look.rkt, rackmac/ui/controls/simple.rkt
   1: bar-label-control% button-control% focus-margin

LIBRARIES: taken from a library's shim in rackmac/ (text-lib, markdown-lib, docx-lib)

rackmac/text-lib.rkt   [text; 72 identifiers; used by 15 feature modules]
    defined in: rackmac-text/changes.rkt, rackmac-text/decorations.rkt, rackmac-text/history.rkt, rackmac-text/markers.rkt, rackmac-text/rope.rkt, rackmac-text/state.rkt
   9: text-ref-string
   8: decoration-from decoration-spec
   7: changes-map-pos editor-state-text text-length
   6: decoration-to decorations-in make-transaction text-offset->line
   5: decoration-provider decoration-set-add decoration-set-map effect state-field state-field-ref transaction-changes
   4: changes-empty? changes-replacements decoration-set decoration-set->list decoration-set-filter editor-state-selection effect-of? effect-type effect-value selection-cursor selection-main text-line->offset transaction-effects
   3: decoration-line decoration-mark decoration-replace sel-range-head text-line-count text-line-end transaction-doc-changed? user-event-annotation
   2: add-to-history-annotation changes history-current sel-range-anchor sel-range-from sel-range-to selection-single state-history text->string text-char-ref transaction-start
   1: apply-transaction changes-apply decoration-kind decoration-set-count decoration-set-remove-starting decoration-widget empty-decoration-set history-can-redo? history-can-undo? history-extension make-editor-state make-selection redo-transaction sel-range selection-main-index selection-ranges string->text time-annotation transaction-annotation transaction-filter transaction-selection transaction-with-selection undo-transaction

rackmac/docx-lib.rkt   [libs; 94 identifiers; used by 8 feature modules]
    defined in: rackmac-docx/comments.rkt, rackmac-docx/content.rkt, rackmac-docx/format.rkt, rackmac-docx/main.rkt, rackmac-docx/numbering.rkt, rackmac-docx/objects.rkt, rackmac-docx/ops.rkt, rackmac-docx/page.rkt, rackmac-docx/projection.rkt
   2: accept anchored-comment-end anchored-comment-start para-view-props para-view-spans projection-comments projection-suggestions reject suggestion-end suggestion-start
   1: add-comment anchored-comment-comment cell-view-blocks cell-view-grid-span cell-view-v-merge change-indent changes-changed comment-author comment-date comment-done? comment-id comment-parent comment-text content-item-examples content-item-message delete-comment delete-range document-text docx->bytes docx-page-geometry docx-projection docx-report edit-comment edit-group edit-state-can-redo? edit-state-can-undo? edit-state-docx edit-state-track edit-state-version exn:fail:docx-op exn:fail:docx-op? hyperlink-at island-view-text island-view-what island-view? label-suffix label-text label-unsupported? make-edit-state make-projection-cache merge-last-undo no-changes open-docx page-geometry-left page-geometry-right page-geometry-width para-state-list-kind para-view-id para-view-label para-view-text para-view? paragraph-state projection-blocks redo reply-to-comment report-warnings set-alignment set-comment-done set-hyperlink set-line-spacing set-paragraph-style set-tracking span-author span-end span-link span-object span-props span-start span-status split-paragraph style-id-for suggestion-author suggestion-date suggestion-detail suggestion-id suggestion-replacement table-view-rows table-view? toggle-list toggle-run-format toggle-space tracking-handlers undo what-label

rackmac/markdown-lib.rkt   [libs; 56 identifiers; used by 5 feature modules]
    defined in: rackmac-markdown/ast.rkt, rackmac-markdown/main.rkt, rackmac-markdown/parser.rkt, rackmac-markdown/runs.rkt
   3: block-end block-inlines document-text inline-end inline-start
   2: block-at block-quote-children block-quote? block-start document-children document? emph-children emph? heading? link? list-block-children list-block? list-item-children list-item? strike-children strike? strong-children strong? table?
   1: block-tokens change-report-blocks change-report-ranges change-report-refmap-changed? change-report-structure-changed? change-report? edit front-matter-fields heading-keywords image-dest image? leaf-block? link-children link-dest list-item-task paragraph? run run-end run-node run-roles run-start state-keyword-keyword state-keyword? style-runs table-cell? table-head table-rows token-end token-role token-start wiki-link-target wiki-link?

FAMILY: taken from another feature module (they move together; an API only if a firm's extension would want it)

rackmac/docling/model.rkt   [pure; 49 identifiers; used by 11 feature modules]
   8: block-ref
   6: block-label block-level run-text
   5: block-kind block-runs docling-item run run-ref
   4: block run-bold run-link run-strike
   3: block-comments block-enumerated block-layer block-marker docling-blocks run-italic run-script run-underline
   2: block-page comment-author comment-ref comment-text comment-time picture-text?
   1: author-initials block-cells block-cols block-depth block-image block-image-size block-rows cell-col cell-column-header cell-end-col cell-end-row cell-row cell-row-header cell-text comment comment-initials docling-document? docling-version format-comment-text graph-entries new-comment-ref? seconds->comment-time

rackmac/docling/json.rkt   [pure; 13 identifiers; used by 7 feature modules]
   7: jref
   6: jobj?
   4: jdoc-value
   3: jnumber jref*
   2: jobj jobj-fields
   1: exn:fail:json-syntax? jdoc jdoc->string jdoc? jset string->jdoc

rackmac/docx-document.rkt   [formats; 9 identifiers; used by 5 feature modules]
   4: docx-document-of
   2: line-pv line-start line-text
   1: docx-document% docx-save-check docx-view-maker line-id line-island

rackmac/docling/structure.rkt   [pure; 15 identifiers; used by 4 feature modules]
   2: entries-blocks entry entry-block
   1: entries-places entry-place list-bulleted list-numbered merge-entry mergeable? move-entry paragraph-types relabel-entry renumber-list set-layer-entry split-entry

rackmac/lang-plain-text.rkt   [features; 6 identifiers; used by 4 feature modules]
   3: engine-new-tab! register-engine-language!
   2: engine-load! engine-restore! engine-save
   1: move-into-engine!

rackmac/md-doc.rkt   [formats; 3 identifiers; used by 4 feature modules]
   4: current-md-document
   3: apply-md-edits!
   2: selection-range

rackmac/md-view-commands.rkt   [formats; 3 identifiers; used by 4 feature modules]
   4: markdown-text?
   3: markdown-text-editable?
   1: markdown-document?

rackmac/text-engine/docling-page.rkt   [engine; 33 identifiers; used by 4 feature modules]
   3: dl-break? dl-head? state-units-list
   2: dl-break-ch dl-float dl-head-info hd-block hd-kind hd-run0 page-effect row-char state-page-units
   1: break-char dl-break dl-float-spec dl-float? dl-head dl-head-pic-text? dl-join dl-join-run dl-join? dlopts dlopts-labels? dlopts-marks hd hd-label hd-place head-char office-name set-docling-head-delete-handler! state-page-opts state-units-gen units-on-line

rackmac/text-engine/md-engine-styles.rkt   [engine; 15 identifiers; used by 4 feature modules]
   2: state-source-view?
   1: apply-role fx fx->mark-style fx->text-style fx-bg fx-bold? fx-face fx-fg fx-italic? fx-size fx-underline md-view-transaction plain-fx state-md-view

rackmac/doc-style.rkt   [formats; 9 identifiers; used by 3 feature modules]
   2: document-style-size
   1: doc-style-fg doc-style-italic? doc-style-size document-style docx-page-appearance heading-size page-paper space-before-lines

rackmac/docling-edit.rkt   [formats; 26 identifiers; used by 3 feature modules]
    defined in: rackmac/text-engine/docling-page.rkt
   3: page-selection position-paragraph
   2: hd-block page-document paragraph-info
   1: editor-entries empty-run hd-kind hd-label hd-place hd-run0 last-paragraph page-edit! page-entries page-length page-opts page-reset! page-set-opts! page-set-selection! page-state page-text page-units-on paragraph-end paragraph-runs paragraph-start single-paragraph-text

rackmac/docling/sync.rkt   [pure; 6 identifiers; used by 3 feature modules]
   2: place-template
   1: blocks->jdoc place place-absorbs place-inherits place-parent

rackmac/md-links.rkt   [formats; 2 identifiers; used by 3 feature modules]
   2: link-target-at
   1: resolve-link

rackmac/text-engine/code-colors.rkt   [engine; 11 identifiers; used by 3 feature modules]
   1: code-dirty->regions code-key-style code-request-transaction code-reset-transaction code-result-transaction code-span->mark code-style-key state-code-dirty state-code-in-flight state-code-marks state-has-code-colors?

rackmac/docling-picture.rkt   [formats; 2 identifiers; used by 2 feature modules]
   2: picture-source
   1: max-picture-width

rackmac/docling-table.rkt   [formats; 3 identifiers; used by 2 feature modules]
   1: draw-table! table-box table-plain-text

rackmac/docling-view.rkt   [formats; 32 identifiers; used by 2 feature modules]
   2: docling-document-of
   1: docling-annotation-provider docling-apply! docling-at-paragraph-start? docling-caret-info docling-compute-marks! docling-editable? docling-fix-mark! docling-format! docling-go-to-page! docling-goto-mark! docling-headings docling-inline-format docling-insert-break! docling-load! docling-marks docling-merge-back! docling-move! docling-paged? docling-paragraph-mark docling-rerender! docling-save docling-set-layer! docling-set-structure! docling-set-type! docling-show-page! docling-show-source! docling-sniff-rx docling-source-view? docling-split! docling-view-disable! docling-view-enable!

rackmac/docling/check.rkt   [formats; 7 identifiers; used by 2 feature modules]
   1: check-blocks check-kinds fix-accents mark-fix mark-index mark-note remove-letter-spacing

rackmac/docling/floats.rkt   [pure; 3 identifiers; used by 2 feature modules]
   1: float-display float-groups float-reading

rackmac/docx-format.rkt   [formats; 2 identifiers; used by 2 feature modules]
   2: docx-keymap
   1: docx-inline-format

rackmac/docx-render.rkt   [formats; 7 identifiers; used by 2 feature modules]
   2: author-colors
   1: author-palette comment-ranges default-font-size island-label paragraph-spec run-spec

rackmac/md-heading-state.rkt   [formats; 4 identifiers; used by 2 feature modules]
   2: sync-heading-keywords!
   1: cycle-heading-keyword-edits heading-keyword-style-role heading-line-at?

rackmac/md-view.rkt   [formats; 5 identifiers; used by 2 feature modules]
   1: markdown-engine-view-open! markdown-long-note? markdown-view remember-markdown-view! set-markdown-view!

rackmac/table-codec.rkt   [formats; 19 identifiers; used by 2 feature modules]
   1: decode-table-bytes delete-columns-edit delete-rows-edit insert-columns-edit insert-rows-edit move-columns-edit move-rows-edit replace-range-edit set-cells-edit sort-rows-edit table-cell-value table-columns table-dialect table-dialect-eol table-dialect-of table-dialect-style table-file-bytes table-file-extension unclosed-quote-note

rackmac/table-document.rkt   [formats; 4 identifiers; used by 2 feature modules]
   1: column-label table-document% table-document-of table-view-maker

rackmac/text-engine/csv-structure.rkt   [engine; 14 identifiers; used by 2 feature modules]
   2: csv-field-range csv-record-count csv-record-end csv-record-field-count csv-record-start csv-token-value csv-tree-delimiter
   1: csv-field-index-at csv-field-value csv-record-index-at csv-record-next csv-record-terminator-length csv-tree-unclosed table-structure-provider-for-extension

rackmac/text-engine/docling-document.rkt   [engine; 1 identifiers; used by 2 feature modules]
   2: docling-document%

rackmac/docling-kv.rkt   [formats; 2 identifiers; used by 1 feature modules]
   1: collapse-above kv-plain-text

rackmac/docling-source-page.rkt   [formats; 1 identifiers; used by 1 feature modules]
   1: show-source-page!

rackmac/docling/format.rkt   [pure; 6 identifiers; used by 1 feature modules]
   1: flag-setter format-runs run-flag? same-look? selected-runs set-link

rackmac/docling/markers.rkt   [pure; 3 identifiers; used by 1 feature modules]
   1: next-marker renumber-markers roman?

rackmac/docx-banner.rkt   [formats; 1 identifiers; used by 1 feature modules]
   1: docx-banner%

rackmac/docx-theme.rkt   [formats; 3 identifiers; used by 1 feature modules]
   1: adapt-run-colors docx-comment-fill docx-palette

rackmac/docx-view.rkt   [formats; 2 identifiers; used by 1 feature modules]
   1: docx-view% docx-view-available?

rackmac/md-table-model.rkt   [pure; 18 identifiers; used by 1 feature modules]
    defined in: rackmac/table/markdown.rkt
   1: blank-row delete-column delete-row extract-header extract-rows insert-column-left insert-column-right insert-row-above insert-row-below list-insert render-table row-blank? sort-by-column tab-target table-at-caret table-at-col table-at-row table-at-t

rackmac/text-engine/code-colorers.rkt   [engine; 3 identifiers; used by 1 feature modules]
   1: code-colorer-for code-colorer-registered? old-spans

rackmac/text-engine/code-worker.rkt   [engine; 3 identifiers; used by 1 feature modules]
   1: cancel-code-job! make-code-job submit-code-job!

rackmac/text-engine/md-engine-folds.rkt   [engine; 5 identifiers; used by 1 feature modules]
   1: collapse-all-sections! collapse-section! engine-markdown-document? expand-all-sections! expand-section!

rackmac/text-engine/md-engine-view.rkt   [engine; 3 identifiers; used by 1 feature modules]
   1: engine-markdown-length engine-markdown-note set-engine-markdown-view!

LIBRARIES BY THEIR OWN PATH (rackmac-*/; 6 feature modules; eval.rkt does not refuse them, api.rkt does not export them; in no number above)

rackmac-markdown/main.rkt   [libs; 46 identifiers; used by 6 feature modules]
    defined in: rackmac-markdown/ast.rkt
   3: block-end block-start
   2: document-text edit map-position table-alignments
   1: all-extensions block-at block-inlines document-blocks document-children edit-end edit-start edit-text emph-children emph? heading-level heading? image-children image? indent-list-edits inline-end inline-start inline-tokens leaf-block? link-children link-kind link? list-enter-edits outdent-list-edits parse-document set-heading-level-edits strike-children strike? strong-children strong? table-head table-rows table? toggle-emphasis-edits toggle-list-edits toggle-quote-edits toggle-task-edits token-end token-role token-start

TOP 10 private identifiers by the number of feature modules using them (the whole backlog)
   1.  9 feature modules  text-ref-string   (from rackmac/text-lib.rkt)
   2.  8 feature modules  block-ref   (from rackmac/docling/model.rkt)
   3.  8 feature modules  decoration-from   (from rackmac/text-lib.rkt)
   4.  8 feature modules  decoration-spec   (from rackmac/text-lib.rkt)
   5.  7 feature modules  jref   (from rackmac/docling/json.rkt)
   6.  7 feature modules  changes-map-pos   (from rackmac/text-lib.rkt)
   7.  7 feature modules  editor-state-text   (from rackmac/text-lib.rkt)
   8.  7 feature modules  text-length   (from rackmac/text-lib.rkt)
   9.  6 feature modules  jobj?   (from rackmac/docling/json.rkt)
  10.  6 feature modules  block-label   (from rackmac/docling/model.rkt)

TOP 10 of the CORE (without the libraries and the features' own modules)
   1.  5 feature modules  engine-document-of   (from rackmac/text-engine/document.rkt)
   2.  5 feature modules  register-engine-extension!   (from rackmac/text-engine/engine-extensions.rkt)
   3.  5 feature modules  register-style-source!   (from rackmac/text-engine/view-kinds.rkt)
   4.  5 feature modules  doc-dispatch!   (from rackmac/text-engine/view.rkt)
   5.  5 feature modules  token   (from rackmac/ui/tokens.rkt)
   6.  4 feature modules  make-keymap/pairs   (from rackmac/keymap.rkt)
   7.  4 feature modules  mac?   (from rackmac/platform.rkt)
   8.  4 feature modules  register-backup-restorer!   (from rackmac/recovery.rkt)
   9.  4 feature modules  shared-doc-state   (from rackmac/text-engine/view.rkt)
  10.  4 feature modules  draw-text!   (from rackmac/ui/gfx.rkt)

REQUIRED BUT NO IDENTIFIER TAKEN: 20 require edges of 17 feature modules to a private module that none of their identifiers comes from
  (a require kept for its effect, such as a registration when the module is instantiated; or one a macro adds; or a use the
   walker missed, a method send such as (send d current-view) for one. `--modules` lists them.)
```
