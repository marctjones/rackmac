# VIEW-API-A: as built (2026-12-19)

Piece VIEW-API-A of `docs/PLAN-2026-12-18-BEYOND-EMACS.md` (§10, "VIEW-API-A and VIEW-API-B"; hard-parts plan §3.4).
Branch `claude/wave7-view-api-a-296ba6`, cut from `train/w7-context-regions` (`b67c875`). Design note:
`docs/VIEW-API-DESIGN.md` (`0290099`), answered by the waves 7–9 lead: Q1–Q6 all yes. Merges in one train with MD-1,
which is cut from this branch.

## What an extension can do now (rackmac/api, all under contracts)

| Names | What |
|---|---|
| `register-replace-kind!`, `register-widget-kind!`, `register-style-source!` | a kind draws a decoration the view does not know; a style source says what a provider never holds |
| `make-engine-field`, `make-engine-provider`, `engine-field?`, `engine-provider?`, `register-engine-extension!` | what a document's state carries for the view, registered for a document kind (`'markdown`, `'plain-text`, …) |
| `add-view-command-click-handler!`, `add-view-hover-handler!` and their removers | Command-click and hover in a decorated view, given **the tab** |
| `state-has-structure?`, `structure-provider`, `structure-last-report`, `structure-report?`, `structure-report-ranges`, `structure-report-detail` | the structure's last change, so a provider reads again only what an edit touched (Q4) |
| `theme-token`, `gfx?`, `gfx-set-smoothing!`, `draw-text!`, `fill-rect!`, `stroke-line!`, `stroke-rounded-rect!`, `fill-rounded-rect!`, `make-path`, `path-move-to!`, `path-line-to!`, `path-close!`, `fill-path!`, `call-with-clip`, `draw-image-scaled!` | the words `md-engine-inline`'s kinds draw with |

33 names, every one under `contract-out` in `buffer-api.rkt`: R3 stays 58. A replace kind's `#:click` is
`(tab spec from to)`. Every procedure an extension gives (draw, width, size, click, a field's init and update, a
provider, a handler) is guarded and timed through `extension-budget.rkt`: one that raises is reported by the
extension's name and skipped; one over 4 ms is named. **One exception, for the lead to confirm:** a field's init,
and its update on a transaction that changes neither the text nor the selection (an effect alone: the structure's
provider switched), are guarded only, not timed. The budget is a keystroke's (typing, an arrow key, a click are all
timed), and a field's first build when it loads into an open 300 KB note (md-inline: 4.4 ms, reported before this
rule) is not a keystroke. R5 does not rise. Built-in kinds register in `view-kinds.rkt`
directly and pay nothing.

**One name beyond the note:** `make-engine-provider` (with `engine-provider?`). `rackmac-text` exports no accessors for
a decoration provider's name and procedure, so the door cannot wrap a provider made with text-api's
`decoration-provider`. It is made here, guarded, as the field is, and the door takes only engine fields and
engine providers. Its refusal names `make-engine-field` and `make-engine-provider`.

## How (docs/VIEW-API-DESIGN.md §2)

- **Kinds** stay looked up when used. `view-kinds.rkt`'s registrars record an `owner.rkt` undo that puts back what the
  name held (a built-in too: an extension's `'checkbox` replaces Markdown's, and unloading brings it back), and call a
  change notifier. `view.rkt` keeps a weak set of live views, and `kinds-changed!` lays one out again as a line
  spacing change does (flags only: several changes cost one layout at the next paint).
- **Engine extensions** reconfigure open documents. `engine-extensions.rkt` records the same undo and notifies by
  kind. `text-engine/document.rkt` keeps a weak set of engine documents and reconfigures each whose kind takes the
  changed kind's extensions (Q1's lines, `engine-extensions-changed!`): a new field starts from its init on the state as
  it is, a removed one is dropped. Nothing is looked up per transaction. **Not `set-kind!`** as the note said: on the
  same kind it ends the undo step and gives every inactive pane the active one's Formatted or Source. The narrow
  method reconfigures the state and an open edit group's two states, keeps each pane's own view and selection, and
  adds no history boundary (`set-kind!` adds one: right for a Language change, not for a load). An open edit group's
  start becomes the reconfigured shared state, as in `set-kind!`. Every engine document's state is made from its own kind's extensions (Docling's
  `[kind 'docling]`, the JSON and plain views' `'plain-text`), so the reconfigure drops nothing it did not add.
- **Clicks get the view.** `click-replace!` and `click-gutter!` pass the view. A click that does not take it is adapted
  once, at registration (folds' clicks unchanged). The public door turns the view into the tab (`view-buffer`).
  `docling-kinds.rkt`'s picture click reads the tab clicked in, not `current-buffer` (MOVE's leftover step).
- **A bug the live reconfigure exposed, fixed:** the inactive pane's deriver (`document.rkt`, `markdown-deriver`)
  compared two states' provider lists with `andmap eq?`, which raised once a provider had been added. It now derives
  again when the counts differ.

## For MD-1

- Use `make-engine-field` for `md-inline`'s field and `make-engine-provider` for its provider, and **keep the provider's
  name `'md-inline`** until VIEW-API-B replaces the inactive pane's name check (`document.rkt`, `markdown-deriver`).
- The checkbox's click becomes `(lambda (tab spec from to) …)`. The link handlers become `(tab pos)` and
  `(tab pos mods)`. Read the link with `(link-target-at (structure-root (buffer-structure tab)) pos)`, so no
  `shared-doc-state`, `view-tab` or `set-all-buffers!`.
- `register-style-source! 'md-inline 'none #:kinds '(replace widget)` as today.

## Tests

`racket tools/sweep.rkt --log …` on this branch, load 6–14 (rerun after the narrow reconfigure): **23 of 23 files pass, no LOG** (the 22 below and `markdown-api-test`). The files:
`extension-view-api-test` (new), `text-engine-f0-view`, `-f0b-core`, `-f1-styles`, `-f2-folds`, `-f3-inline`,
`text-engine-extensions`, `docling-reading`, `docling-view`, `docling-source-page`, `extension-api`, `launch-extensions`,
`lang`, `api-contract-lint`, `layer-lint`, `platform-lint`, `textpct-lint`, `command-prompt-lint`, and, because the inactive
pane and the handlers changed, `split-view`, `region-keymap`, `md-hide-markup`, `md-view`. Everything compiles (the shared
rules' `raco make` of all of `rackmac-text/`, `rackmac/`, `tools/`, `tests/`). Ratchets: R1 51, R2 15, R3 58, R4 12 (the
lints hold them), R5 not raised (every extension procedure on a keystroke is timed; the exception above).

`extension-view-api-test`, ten cases:
- an extension's replace kind, widget kind, style source and engine extension draw, checked by pixels, in a Markdown tab
  opened before it loaded. The open state has its field (reconfigured). Unload: the registries are empty, the field
  has left the open state, and the frame equals the one before. Reload: drawn again.
- a click on the replaced range is given the tab, with another tab current, and its edit is one undo step;
- an extension's `'checkbox` replaces Markdown's and unloading brings the built-in back;
- a raising width, draw and field update are reported by the extension's name, and the edit still applies;
- the door refuses a raw field (the dispatcher's `register-ext-field!`) and anything else, naming `make-engine-field`;
- Command-click and hover handlers get the tab, go on unload, and the remover takes the procedure given;
- a gutter click gets the view, and a three-argument click still works;
- a kind registered or unloaded alone (the state unchanged, `eq?`) draws and undraws in the open tab; a style
  source alone draws the same and goes with its extension;
- with one pane in Source and the other Formatted, loading and unloading keep both, and one Undo takes back what it
  takes back without the extension. With `set-kind!` put back, this case fails ("the inactive pane is still
  Formatted"). The Undo half does not tell a boundary from none: two `insert-text` calls are two undo steps
  with or without the extension, so it shows only that Undo is unchanged.
- an extension loaded inside an edit group and unloaded inside another: both groups commit their edits, the field is
  in and then out of the committed state, and one Undo takes back each group whole. (It passes with the group's start
  reconfigured separately too; it checks the commit, not that identity.)
- a file that requires only `rackmac/api` loads through `eval.rkt` and registers kinds, a field and a handler.
  Unloading removes them.

## Cost

- **The gate**, KEYSTROKE-AB's tool (`tools/keystroke-ab.rkt` from `claude/wave7-sweep-fast-53ef55`; not on `main`
  yet), A = the base `b67c875` (a detached worktree), B = this branch, 9 rounds of 40 keystrokes in the 300 KB note,
  load 9.5–12:

  | Mode | A (pooled) | B | A' | A/A spread | B − A | Verdict |
  |---|---|---|---|---|---|---|
  | formatted (ms/keystroke) | 6.590 | 5.773 | 6.925 | 1.082 | −0.817 | no slower |
  | plain (ms/keystroke) | 2.480 | 2.263 | 2.489 | 0.114 | −0.217 | no slower |

  Nothing on the keystroke path changed. The figures show only that the branch is not slower.
- **A registry change on an open 300 KB tab** (the lead's question): the 300 KB note in the Formatted view,
  1100 × 800 at scale 2, medians of 21 rounds, load about 6 (rerun at `engine-extensions-changed!`; the `set-kind!` path
  gave the same within 0.3 ms). The registration call is 0.001 ms. The next frame is one relayout: 6.4 ms after one
  registration and 5.7 ms after five in a row (one relayout, not five), against 3.4 ms for a frame with nothing
  changed and 5.4 ms for a keystroke. An **engine extension** registered on an open tab
  adds one build of its new field: 5.2 ms for `md-inline` on the 292 KB note (state only; `docs/VIEW-API-DESIGN.md`
  §7). A reconfigure that adds nothing is 0.002 ms.
- **The door's guard** on a field's update is within the A/A spread on a keystroke (0.620 ms against 0.611/0.619;
  design note §7). A guarded kind call costs about 0.3 µs more than bare, on rows laid out or painted only.

## Not done, and not driven

- The test's decorations are built with `text-lib.rkt`: `rackmac/text-api` is not on this base. When TEXT-API is
  in the train, the extension in `tests/extension-view-api-test.rkt` moves into a file loaded through `eval.rkt` that
  requires only `rackmac/api` and `rackmac/text-api`. A file that requires only `rackmac/api` already loads through
  `eval.rkt` and registers kinds, a field and a handler. The README's example uses text-api's names.
- Three tests outside the Owns list required both `rackmac/api` (or `buffer-api.rkt`) and `view.rkt`/`view-kinds.rkt`,
  and clashed on the new names. Each now leaves the new public names out of its `rackmac/api` require
  (`extension-api-test`, `region-keymap-test`, `md-view-test`), and keeps using the internal forms it tested before.
- No GUI was driven. In the running app, nobody has yet loaded an extension with a Markdown note open, watched
  its kinds appear, unloaded it and watched the note go plain. MD-1's live check (hard-parts §3.8) covers it.
- VIEW-API-B's part: gutter kinds' public door, line styles, page looks, `text-style` and the line layouts, the edit
  slots, the inactive-pane hook.
