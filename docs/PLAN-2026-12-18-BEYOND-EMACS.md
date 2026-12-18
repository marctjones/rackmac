# Plan: an architecture better than Emacs's, after the engine (written 2026-12-18)

_For the lead session and the owner. A plan only: nothing here is built, filed or started. It continues
`docs/PLAN-2026-12-13-MERGE-AND-ARCHITECTURE.md` (Part 2 and its "Wave 3") and
`docs/HANDOFF-2026-12-13-ARCHITECTURE.md`; it does not repeat them. Read on `main` at `a80a82c`. Every claim about
the code has a file and line; "not checked" is said where it applies. Nothing starts without the owner's yes._

## 1. The goal

The engine work replaced the weak half of Emacs's core: text is an immutable value, edits are transactions, undo is
a tree, readers work on snapshots (PLAN-2026-12-13 §2.1). What is left is the half Emacs is still better at:
**in Emacs every feature is ordinary library code that a person can replace, wrap or unload, and every command can
ask for what it needs.** In Rackmac today the features people use most are core code an extension could not have
written, a command takes no arguments, and the layers are kept by habit. "Better than Emacs" for this product means
a firm's extension can do anything a built-in feature does, safely and reversibly, and the lawyer never sees any of
it. Measured by five numbers, each held by a test that may only go down:

| # | Ratchet | Today | Target |
|---|---|---|---|
| R1 | Feature modules held to no boundary: modules of a feature (`md-*`, `docling-*`, `docx-*`, `lang-*`, `text-engine/md-engine-*`) that are not under `ext/` and so not checked by `eval.rkt`'s rule (everything in `rackmac/` but `api.rkt` and `lang/` is private). BACKLOG computes it; pure libraries made public by MD-LIB do not count | all of them; only `ext/matters.rkt` and `ext/tags.rkt` are held to the API. By the narrower count "requires `editor`, `frame` or `buffer`": 15 of 33 (§2) | Markdown's features: 0 outside `ext/`. The rest: counted, falling |
| R2 | Layer violations on the lint's allow-list | not counted (no lint) | 0 |
| R3 | Exports of `rackmac/api` that are neither a macro nor under a contract | not counted; about 30 by reading `api.rkt:18-99` | 0, or named on a short list with a reason |
| R4 | Commands that open a prompt from inside their body | 25 call sites of `pick`/`get-text-from-user` in `rackmac/*.rkt` and `ext/` (not all in commands; not checked one by one) | 0 |
| R5 | Extension time on a keystroke that nobody is told about | filters and listeners are timed and a slow one is named (`text-engine/ext-transactions.rkt:30-34`); hooks, and the view-side callbacks VIEW-API adds, are not | every filter, listener, hook, wrap and view callback over its budget is named in the Activity log |

## 2. What the code says today (checked 2026-12-18)

- **The privileged code is on the view's side, not in the commands.** `md-lists.rkt` is 72 lines and needs
  `editor.rkt` only for `current-buffer`, which `rackmac/api` already exports (`md-lists.rkt:12`, `api.rkt:107`).
  `md-checkbox.rkt` is 4 lines, emptied by E-b, and U removes it. What an extension cannot write is
  `text-engine/md-engine-inline.rkt` (302 lines: checkboxes, links, image previews), `md-engine-folds.rkt` (428),
  `md-engine-styles.rkt` (371) and `md-engine-view.rkt` (45): they register replace kinds, widget kinds, gutter kinds, style sources and engine
  extensions (`view-kinds.rkt:70-75`, `engine-extensions.rkt:38`), none of which is in `rackmac/api`.
- **Clicks and hovers have one slot each.** `set-view-command-click-handler!` and `set-view-hover-handler!` are single
  global variables (`view.rkt:123-134`); a second feature that wants Command-click replaces the first.
- **Keys cannot depend on where the caret is.** The layers are minors, the Language chain, global
  (`buffer.rkt:100-102`). So each list command tests "am I in a list item?" and otherwise calls the command it
  shadowed, six times in one file (`md-lists.rkt:27,34,42,53,61,72`).
- **Commands are nullary and redefinition is shallow.** `define-command` expands to `(define (name) body ...)` and a
  registration (`command.rkt:116-117`). `run-command` takes a name only and is the one place the recorder and the
  before/after hooks run (`command.rkt:161-170`). A direct call `(name)` skips all three and keeps calling the old
  body after a redefinition. PLATFORM-DESIGN §9.2 M4 ("No text prompt; commands take no input") is still open;
  DESIGN.md §5.1 promised argument specs and they were never built.
- **The API boundary is checked only in a checkout.** In the app bundle the check "passes everything through"
  (`eval.rkt:159-161`). PLATFORM §9.2 M9 already says loading inside `Rackmac.app` is not verified.
- **The engine reaches up into the app.** `text-engine/document.rkt:28`, `docling-kinds.rkt:22` and
  `md-engine-inline.rkt:37` require `../editor.rkt`. `text-engine/` holds 25 modules; 11 are formats (Markdown 4,
  Docling 3, CSV 1, code 3). Only `document.rkt` and `view.rkt` require `racket/gui`, which is right for a canvas and
  a printing document; `layout.rkt` says "no racket/gui" and keeps to it. `rackmac-text/` requires nothing from
  `rackmac/`, `racket/gui` or `racket/draw` (grep; the only hits are comments). The gap is that no test states the layers.
- **"The focused view decides" is half done.** `current-view` exists (`editor.rkt:140`) and a split pane keeps its
  own selection (`view.rkt:487-504`), but `current-buffer` is still a global with a placeholder tab
  (`editor.rkt:123-130`) and has 180 call sites.
- **Several selections stop at the model.** The view reads `selection-main` only (`view.rkt:90,691`).
- **Extensions already reach open tabs live, by one pattern.** A state's configuration is fixed when it is made, so
  one filter, one listener and one field are registered for every state and each consults a registry when it runs
  (`ext-transactions.rkt:6-10`; `ext-marks.rkt` the same). The view-side registries (`view-kinds.rkt`,
  `engine-extensions.rkt:22-24`: "counts only if its module is instantiated before the state is made") do not follow
  it yet. TEXT-ENGINE-DESIGN §4.3 and §7 specify the four decoration kinds and no behaviour on a range.
- **Contracts:** most of the engine's API is under `contract-out` in `buffer-api.rkt:48`. Bare: `pick`,
  `bind-key!`/`unbind-key!`, `add-toolbar-item!`, `add-status-segment!`, `add-context-item!`, `register-mode!`,
  `register-panel!` and the `panel-*` constructors, `active-kind`, `command-title`/`-icon`/`-help`, the three hook
  readers (`api.rkt:18-99`). Many contracted functions take a tab as `any/c`. `add-hook!` accepts an unknown name
  silently (`hook.rkt:16`; PLATFORM §9.2 M7, half closed by `hook-names.rkt`).
- **From PLAN-2026-12-13's Wave H:** H2 and H3 are merged (Tags is `ext/tags.rkt`); H1 looks built (`panel.rkt:9-12`
  hosts a `'sidebar` panel as a section; not checked further); H4 not checked. H5 (an export registry) is not
  built (no registry found by grep). H6 (hook values with contracts, settings in place of `#:locals`, loggers in place
  of the Messages pseudo-document) is not built: `#:locals` is in 8 modules, `messages-buffer?` has 7 uses. They stay
  in that plan; §4 says where each fits.

## 3. Where this plan sits beside wave 3

Wave 3's last stage is **U, R, G9** (PLAN-2026-12-13, "Wave 3", order 4). Their rows own:
- **U:** the emptied modules (`md-front-matter`, `md-checkbox`, `strike`, `md-strike` and the like) **and every
  require line**, across `rackmac/`.
- **R:** `mode.rkt`, `modes.rkt`, `lang-*.rkt`, `publish-settings.rkt`, `toolbar.rkt`, and a scripted edit everywhere.
- **G9:** `tests/textpct-lint-test.rkt` (new).

Also live on 2026-12-18: a worktree on `claude/md-hide-markup-2158a3` (Markdown files; ask the lead what it owns).

So: **no piece here edits any existing file under `rackmac/` or `tests/` until U, R and G9 are merged.** Wave 4
below is the only part that may run beside wave 3: it creates new files (under `tests/`, `tools/`, `docs/`) and works
in `rackmac-text/`, which no wave 3 row names (SEL-MODEL adds to `rackmac-text/main.rkt`'s provide; the lead confirms
first). It is not free of contact: its two lint tests name modules U deletes and R renames, and they join the
sweep. So an allow-list entry that names a module no longer there is printed and ignored, never a failure, and
**the lead chooses whether the two lint tests merge before R or just after it**; the pieces can be written now
either way. Everything else starts from the `main` that has R's names.

**For the lead to paste into `docs/TRACKS.md` "Start here"** (this plan may not edit that file):

> - **After wave 3 (planned 2026-12-18, not started): `docs/PLAN-2026-12-18-BEYOND-EMACS.md`.** Five waves that make
>   built-in features ordinary extensions, give commands arguments and wraps, and state the layers in a test. Wave 4
>   (LINT, BACKLOG, CONTRACT-LIST, SEL-MODEL: new files and `rackmac-text/` only) may run beside U, R, G9; waves 5 to 8
>   start after them. Owner's questions in its §6.

## 4. The waves

Rules as in PLAN-2026-12-13 "The briefs": one piece, one session, its own worktree; it compiles everything first,
runs only its affected tests, never the full sweep; it writes an As-built note in its row here; it asks the lead
before editing a file outside its row; the lead reviews, sweeps and asks the owner about each merge. Sizes: **S**
under about 300 changed lines, **M** one full session, **L** one session with a design note first.

### Wave 4: say what is true (beside wave 3; new files and `rackmac-text/` only)

| Piece | What | Owns | Done when | Size, model | Needs |
|---|---|---|---|---|---|
| **LINT** | A layer lint with a ratchet. Layers, lowest first: `rackmac-text/` (no `racket/gui`, `racket/draw`, nothing from `rackmac/`); the pure core (every module whose header says "Pure (no GUI)": 15 today, `command`, `keymap`, `mode`, `owner`, `settings` and the rest); the engine (`text-engine/` core: nothing from the app except `text-lib.rkt` and `ui/gfx.rkt`, `ui/tokens.rkt`); formats; features; `ext/` (only `rackmac/api`). It reads each module's requires with `module->imports` or the expanded module, not by grep. Today's violations go on an allow-list in the test, each with the piece that removes it | `tests/layer-lint-test.rkt` (new), `tools/layers.rkt` (new: the table and the walker, so BACKLOG shares it) | `raco test tests/layer-lint-test.rkt` passes; adding `(require racket/gui/base)` to `command.rkt` in a scratch copy fails it; the allow-list's length is printed (R2) | S, Sonnet | none. Not named like G9's file |
| **BACKLOG** | The real API backlog, by tool and not by guess: for every feature module in R1's patterns, each identifier it takes from a private core module, grouped by the module it comes from, with a count of users. Re-run after U and R. Its first run sets the order of wave 7 | `tools/api-backlog.rkt` (new), `docs/EXTENSION-API-BACKLOG.md` (new: the table and R1's number) | the tool prints R1 and the table; the doc holds the run on `main` and names the 10 most-used private identifiers | S, Sonnet | LINT's walker |
| **CONTRACT-LIST** | A test that lists every export of `rackmac/api` and sorts it: macro, under a contract, or on a named list with a reason. It fixes nothing | `tests/api-contract-lint-test.rkt` (new) | it passes with today's bare names listed; a new bare export fails it; R3 is printed | S, Sonnet | none |
| **SEL-MODEL** | Several selections as pure operations in the model: add a range, drop one, merge overlaps after an edit, "one change per range" as one transaction and one undo step, select every match of a string. Check first what `state.rkt` and `markers.rkt` already give and add only the rest. **As-built (2026-12-18, branch `claude/wave4-sel-model-92cd63`):** already there, so not rebuilt: `make-selection` (sorts, merges overlaps and a caret with a range it touches), `selection-add`, `selection-map` (merges again after an edit), `make-transaction` with a multi-replacement change set and an explicit selection, and undo steps that store the selection before and after. Added in `multi.rkt`: `selection-count`, `-drop`, `-range-at`, `-set-main`, `-update`, `-strings`; `range-edit`, `multi-edit` (one change set and the selection after, coalescing edits that overlap), `multi-transaction`, `multi-insert-transaction`; `text-find-all`, `selection-select-matches`. Test: `rackmac-text/tests/multi-test.rkt`. No existing module was changed. | `rackmac-text/` (a new `multi.rkt` and its test; `main.rkt`'s provide) | `raco test rackmac-text/tests` passes, with property tests: n ranges typed into equals n single edits composed; undo restores every range | M, Sonnet | the lead's word that no wave 3 session edits `rackmac-text/` |

### Wave 5: boundaries (after U, R, G9; MOVE runs alone, as U did)

| Piece | What | Owns | Done when | Size, model | Needs |
|---|---|---|---|---|---|
| **MOVE** | Format code leaves `text-engine/`, by a re-runnable script as R's was: `docling-*.rkt` beside `rackmac/docling/`, `csv-structure.rkt` to `rackmac/table/`, `code-*.rkt` to `rackmac/code/`. The four `md-engine-*.rkt` stay where they are, on LINT's allow-list, and move once, to `ext/`, in wave 7. The three upward requires go: `message` and `all-buffers` reach the engine as callbacks set by the app; `docling-kinds` takes the tab as an argument. No behaviour changes | the moved files, the script in `tools/`, every require line that names them, `tests/text-engine-extensions-test.rkt`, LINT's allow-list | LINT passes with the engine's rows gone from the allow-list but the four `md-engine-*`; `ls rackmac/text-engine` shows engine modules and those four; the tests that name the moved modules pass | M, Sonnet | wave 3 merged; nothing else running in `rackmac/` |
| **BUNDLE** | The API boundary holds in the app too, and built-in extensions load there. Build `Rackmac.app` (PLATFORM §9.2 M9 never did), check that `ext/matters.rkt` and `ext/tags.rkt` load in it, find what an extension can require inside it, then refuse private core modules by embedded module name where there are no files to compare | `eval.rkt` (the check only), `tests/lang-test.rkt`'s boundary case, a build note | in a built app Matters and Tags are in `loaded-extensions`, and it refuses `(require rackmac/editor)` from an `ext/` file with the same message as a checkout; if a bundle cannot be built in the session, the piece says so and stops at the design | S, Opus | MOVE merged |
| **BUDGET** | Extension time is attributed everywhere, not only for edits. Filters and listeners are already timed and a slow one named by its extension (`ext-transactions.rkt:30-34`). The same for hook functions now, and for command wraps and view-side callbacks when WRAP and VIEW-API land (each calls the one reporter). No enforcement, no sandbox | `hook.rkt`, `text-engine/ext-transactions.rkt` (the reporter, shared), one new test | a test extension whose `after-save` hook sleeps 50 ms is named once in the log; `run-hook` with no slow function costs under 1 µs more per function (timed in the new test) | S, Sonnet | MOVE merged |

### Wave 6: the command model (ARGS then WRAP, one after the other: both own `command.rkt`)

| Piece | What | Owns | Done when | Size, model | Needs |
|---|---|---|---|---|---|
| **ARGS** | Commands take declared arguments. `(define-command (go-to-line [n (ask-number "Line")]) ...)`: each argument has a spec saying how to get it when a person runs the command: `ask-text`, `ask-number`, `ask-choice` (with `#:allow-new?`), `ask-file`, `ask-note`, `the-selection`. The palette and pickers fill them, in the palette's own row, never a second dialog. `(run-command 'go-to-line 12)` passes them and asks nothing. Record Actions stores the values, so a replay does not prompt. Tests answer through a parameter (`current-answers`), which closes PLATFORM §9.2 M4. The spec is data, so help and the palette can show "asks for: a line number". A design note first (in TEXT-ENGINE-DESIGN §7 or a short new doc): the spec forms, cancel, and what `#:when` sees | `command.rkt`, `record-actions.rkt`, `picker.rkt`, `ui/palette.rkt`, `api.rkt` (the new exports, with contracts), `tests/command-args-test.rkt` (new) | a nullary command behaves as before (the command tests pass unchanged); the new test runs a two-argument command three ways (palette with answers, `run-command` with values, a replayed recording) with no dialog; `ext/matters.rkt`'s Set Matter drops its own prompt parameter | L, Opus | wave 5 merged |
| **WRAP** | Redefinition is deep, and wrapping is contained. (1) The function `define-command` binds calls the registry's current body, so a redefined command changes for direct callers too; a direct call still runs no hooks and records nothing, as now. (2) `(wrap-command! 'save (lambda (next . args) ...))` adds a wrap around one named command, with a priority; it is undone when its extension unloads (`owner.rkt`); a wrap that raises is reported and skipped, as hooks are; the command's help and Show Definition list its wraps and where each was written. Nothing else can be wrapped: edits already have filters and listeners, and wrapping arbitrary functions is the part of Emacs's advice that makes it unmaintainable | `command.rkt`, `api.rkt` (one export), `show-definition.rkt`, `tests/command-wrap-test.rkt` (new) | redefining a command in live eval changes what a direct caller runs; a wrap from an extension is gone after unload; a raising wrap leaves the command working; BUDGET names a slow wrap | M, Opus | ARGS merged |
| **ARGS-SWEEP** | Built-in commands that open a prompt from their body move to argument specs, a few files per session, by the list R4's count gives | the command modules on that list | R4's test count reaches 0 or each survivor is named with a reason | M, Sonnet (may be two sessions) | ARGS merged; not beside wave 7 pieces that own the same files |

### Wave 7: nothing is privileged (REGIONS → VIEW-API → MD-1; MD-LIB any time; MD-2, MD-3 side by side after)

| Piece | What | Owns | Done when | Size, model | Needs |
|---|---|---|---|---|---|
| **REGIONS** | A range of text can carry behaviour, not only looks. A decoration may name a keymap and actions (click, Command-click, hover, context-menu items). Key lookup becomes: regions at the caret (innermost first), minors, the Language chain, global. The two single-slot handlers in `view.rkt:123-134` become this registry. Proof inside the piece: the list keys lose their six hand-written fall-throughs (`md-lists.rkt`), because the keymap sits on list-item ranges and other text never sees it. A design note first: where the keymap lives (the decoration set's style, not each range), and cost (lookup only at the caret, from the structure field, never a scan) | `buffer.rkt` (`get-keymaps`), `input.rkt`, `text-engine/view.rkt` (the click and hover paths), `buffer-api.rkt` and `api.rkt` (the decoration style's new fields), `md-lists.rkt`, `tests/region-keymap-test.rkt` (new) | Enter, Tab and Shift+Tab behave as today in and out of a list (the existing list tests pass unchanged); the new test binds a key on a range from an extension and sees it only there; two extensions' Command-click handlers both run | L, Opus | wave 5 merged; not beside CURSORS (both own `view.rkt`) |
| **VIEW-API** | What Markdown's view side uses goes into `rackmac/api`, with contracts and unload: replace kinds, widget kinds, gutter kinds, line styles, style sources, and state extensions for a document kind. **They follow the pattern edits already use** (`ext-transactions.rkt:6-10`): one dispatcher per registry is in every state from the start and consults the registry when it runs, so an extension loaded or unloaded while tabs are open (or after the files given at launch opened) takes effect at once, and a registry change asks the open views to lay out again. Every registration records an `owner.rkt` undo. BACKLOG's table is the list; nothing is exported that the table does not ask for. Drawing is through `ui/gfx.rkt` inside the rectangle the layout gives (owner's question 2) | `api.rkt`, `buffer-api.rkt`, `text-engine/view-kinds.rkt`, `text-engine/engine-extensions.rkt`, `tests/extension-view-api-test.rkt` (new), README's extension guide | an extension in the test registers a replace kind and a widget kind, they draw (checked by pixels, as `52f2d06` did), in a tab that was open before the extension loaded, and after unload that tab shows the text plain; CONTRACT-LIST passes with no new bare names | L, Opus | REGIONS merged |
| **MD-LIB** | Markdown's pure library is public, so features and firms' extensions share it: one module (`rackmac/markdown-api.rkt`) that re-exports, with contracts, what BACKLOG shows the features take from `md-doc.rkt`, `markdown-lib.rkt`, `md-heading-state.rkt` and `rackmac-markdown/` (the note's parsed document, list and format edits, front matter read and write: PLATFORM §9.2 M2's open half). `eval.rkt`'s public list gains it. Libraries are not features: they stay in core and do not count in R1 | the new module, `eval.rkt` (the public list, one line), its test | `ext/matters.rkt` reads and sets `matter:` through it and drops its own 40-line reader | S, Sonnet | BACKLOG; wave 5 merged |
| **MD-1** | The pilot: checkboxes and links become a first-party extension that requires only `rackmac/api` and MD-LIB's module. `text-engine/md-engine-inline.rkt` and `md-links-open.rkt` become `rackmac/ext/markdown-inline.rkt`. Whatever it still cannot do through the API is added to BACKLOG's doc, not worked around | those two modules, the new `ext/` file, their tests | `eval.rkt`'s import check passes for it; the F3 inline tests pass; unloading it in a running app leaves `- [ ]` as text and reloading restores the boxes; R1 falls by two | M, Opus | VIEW-API, MD-LIB, BUNDLE merged |
| **MD-2** | Lists, formatting commands, tables, the Markdown toolbar and the Language's own registration the same way (`md-lists`, `md-format`, `md-tables`, `md-toolbar`, `md-view-commands`, `document-kind.rkt`'s Markdown uses, `lang-markdown-engine.rkt` under R's name for it) | those modules and their `ext/` files | as MD-1; R1 falls by six | M, Sonnet | MD-1 merged |
| **MD-3** | Folds, the Formatted styles and the view switch the same way (`md-engine-folds`, `md-engine-styles`, `md-engine-view`, `md-fold`, `md-view`). Styles are the hot path: measure a keystroke in a 300 KB note before and after | those modules and their `ext/` files | as MD-1; R1 for Markdown is 0 (BACKLOG's run: no Markdown feature module outside `ext/`); the keystroke is within 10% of before | L, Opus | MD-1 merged; beside MD-2 (different files) |

After MD-3, DESIGN.md principle 4 is true for the kind of document this product is for. `.docx` and Docling stay
core document providers (§7).

**Found by BACKLOG's first run (2026-12-18; `docs/EXTENSION-API-BACKLOG.md` on its branch): MD-1 as written is
blocked by three gaps no row names.** The lead folds them into the rows before any wave 7 brief:
1. **The text library.** `md-engine-inline` takes 17 identifiers from `text-lib.rkt` (decorations, state fields,
   change mapping); 15 feature modules take 72. Nothing of `rackmac-text/` is public. Proposed: VIEW-API's list gains
   that vocabulary, under contracts, or a twin of MD-LIB for the text model.
2. **`md-links.rkt`** (`link-target-at`, `resolve-link`) is in no row. Proposed: MD-LIB's module.
3. **`state-source-view?`** (in `md-engine-styles.rkt`, MD-3's) is used by `md-engine-inline` and `md-engine-folds`.
   Proposed: VIEW-API makes it a public state read.
Also, MD-LIB must cover the 36 identifiers `md-engine-inline` takes from `markdown-lib.rkt`, and R1 is 56, not the
"15 of 33" in §2 (that was the narrower count of modules requiring `editor`, `frame` or `buffer`).

### Wave 8: on the surface, and closing (pieces side by side unless noted)

| Piece | What | Owns | Done when | Size, model | Needs |
|---|---|---|---|---|---|
| **CURSORS** | Several selections in the view, at the size Word has them: Command-click adds a caret or a selection; Find gets "Select All Matches"; typing, Backspace, paste and the Format commands act on every range as one undo step; Escape returns to one. No column selection, no "add caret above" keys (owner's question 4). The API gains `buffer-selections` and `set-buffer-selections!` | `text-engine/view.rkt` (drawing and input for several ranges), `buffer-api.rkt`, `api.rkt`, `ui/find-bar.rkt`, `tests/multi-selection-test.rkt` (new) | the test selects three matches, types, and undoes in one step; a split's other pane keeps its own single selection; a keystroke with 100 carets in a 300 KB note stays under 16 ms | L, Opus | SEL-MODEL, REGIONS merged |
| **VERSIONS** | Only if the owner says yes (question 3). The undo tree's branches as a plain list, "Earlier versions from this session": a time, a few words of what changed, a preview, Restore. Built as an extension panel over a new read-only `buffer-history` API, so it is also a test of wave 7. Pure queries first (branch tips, the path to a node, a transaction that goes there) in `rackmac-text/history.rkt` | `rackmac-text/history.rkt` and its test, `buffer-api.rkt`, `api.rkt`, `rackmac/ext/versions.rkt` (new), its test | type, undo, type again: the list shows the undone text and Restore brings it back as one undo step; nothing in the UI says "tree", "branch" or "node" | M, Sonnet | MD-1 merged (the panel pattern); the owner's yes |
| **CONTRACTS** | R3 to zero: contracts on the bare exports CONTRACT-LIST names; a tab argument is `buffer?`, not `any/c`; `add-hook!` warns once in the Activity log for a name not in `hook-names.rkt` (PLATFORM §9.2 M7's other half). This is the cheap part of the old H6 | `api.rkt`, `buffer-api.rkt` (contracts only), `hook.rkt`, CONTRACT-LIST's lists | CONTRACT-LIST's bare list is empty or each entry has a reason; `launch-extensions-test` and `extension-api-test` pass; app launch is no slower (measure) | S, Sonnet | VIEW-API, CURSORS merged (they add exports) |
| **CONTEXT** | Commands stop reading a global. `run-command` captures the window, tab and view when a command starts, and `current-buffer`/`current-view` answer from that while it runs, so a command started in one window and finishing after focus moved still edits its own document. The global stays for code outside a command. A design note first; it finishes PLAN-2026-12-13 §2.5 item 4 | `command.rkt`, `editor.rkt` (`current-buffer`, `current-view`), `tests/command-context-test.rkt` (new) | the test starts a command, changes the focused tab from a hook, and the command's edit lands in the first tab; `frame-windows-test` passes | M, Opus | WRAP merged; not beside another `command.rkt` piece |
| **DOCS** | The stale texts, proposed for the owner to approve (PLAN-2026-12-13 Part 3 question 3, still open): DESIGN.md's status header (it still says the editor runs "on top of Racket's `text%`") and §1; §5.1 rewritten to ARGS as built; the handoff table's new rows (§5 here) | a patch in `docs/` for the owner; DESIGN.md only with the owner's yes | the owner has the proposed wording | S, Sonnet | waves 6 and 7 merged |

**Carried, not replanned:** PLAN-2026-12-13's H5 (export registry) fits after VIEW-API and is worth doing for this
audience (a firm's Word template as an export entry). H6's settings-for-`#:locals` and loggers-for-Messages can wait:
neither blocks an extension.

### Dependencies at a glance

```
wave 3: K ... U, R, G9 ───────────────┐
wave 4 (beside): LINT ─► BACKLOG      │
                 CONTRACT-LIST        │
                 SEL-MODEL ───────────┼──────────────────────────────► CURSORS
                                      ▼
wave 5:                MOVE ─► BUNDLE, BUDGET            BUNDLE ─► MD-1
wave 6:                        ARGS ─► WRAP ─► CONTEXT          ARGS ─► ARGS-SWEEP
wave 7:                        REGIONS ─► VIEW-API ─► MD-1 ─► MD-2, MD-3      (H5 after VIEW-API)
                               BACKLOG ─► MD-LIB ──────► MD-1
wave 8:                        REGIONS ─► CURSORS;  MD-1 ─► VERSIONS;  all ─► CONTRACTS, DOCS
```

Waves 6 and 7 do not depend on each other and can run side by side (ARGS owns `command.rkt`, `picker.rkt`,
`ui/palette.rkt`; REGIONS owns `buffer.rkt`, `input.rkt`, `view.rkt`); both edit `api.rkt`, in different sections, so
the lead merges one before the other finishes. About 20 sessions in all; with two at a time, wave 4 is two days and
the rest about two weeks of sessions, not counting the owner's live checks.

## 5. New rows for the handoff's "Where Rackmac aims to beat Emacs" table

| Beyond Emacs | Why Emacs can't easily | In Rackmac today | This plan |
|---|---|---|---|
| **Unloading a feature leaves no trace** | `unload-feature` is best-effort; hooks, advice and keys linger | Every registry records an undo per extension (`owner.rkt`); only Matters and Tags are extensions | Markdown's features become extensions that load and unload live (MD-1 to MD-3) |
| **Commands declare what they ask for, as data** | `interactive` is a code string or arbitrary Lisp; a caller cannot see what will be asked, and tests cannot answer it | Commands take nothing (`command.rkt:116`) | ARGS: specs the palette fills, a recording stores, a test answers |
| **Wrapping is named, scoped and reversible** | `advice-add` wraps any function, invisibly, and survives its package | No wrap; redefinition does not reach direct callers | WRAP: commands only, listed in help, gone on unload, failures skipped |
| **Behaviour on a range of text, composed** | Text-property and overlay keymaps exist: this row is parity, made stronger because the ranges come from the document's structure and unload with their extension | Three keymap layers; one click slot | REGIONS |
| **The layers are a test** | The C core and Lisp split is fixed, but inside Lisp any file may require any other | Comments say "Pure (no GUI)" | LINT with a ratchet; the same boundary inside the app bundle (BUNDLE) |
| **A slow extension is named** | The profiler exists, but nothing tells a person which package made typing slow | Failing hooks are reported and skipped | BUDGET |
| **A command belongs to the view it started in** | `current-buffer` is dynamic state every package must save and restore | A global and a placeholder tab (`editor.rkt:123`) | CONTEXT |

## 6. Questions for the owner

**Decided (2026-12-18):**
- **Question 1, wave 4's part: yes.** The owner started wave 4 beside U, R and G9. The rest of question 1 (where
  waves 5 to 8 rank against Focus, the chrome's remaining steps and #577-#592) is open; it matters once R merges.
- **The lead's call in §3: the two lint tests merge just after R**, not before. Merged first, R's renames would turn
  allow-list entries into new violations and R would have to edit wave 4's files. After R, the lead rebases LINT,
  BACKLOG and CONTRACT-LIST on R's names, regenerates their lists, and one sweep covers them. SEL-MODEL needed
  neither and merged at once (`509efde`).
- Questions 2 to 8 do not touch wave 4 and stay open.

1. **May this plan start, may wave 4 run beside U, R and G9, and where does it rank?** Recommended: yes for wave 4
   (new files and `rackmac-text/`; the lead times the two lint tests around R, §3), and the rest when wave 3 is
   merged. It stays behind any fix for lost text. Against the other waiting work (Focus, `docs/FOCUS-NOTES-DESIGN.md`;
   the chrome's remaining steps; wave 1's open issues #577-#592) the order is yours: recommended is waves 5 and 6
   first (short, and Focus's capture commands would use ARGS), then Focus beside wave 7.
2. **May an extension draw inside a document?** VIEW-API lets an extension register a replace kind or a widget kind
   that draws with the drawing layer inside the rectangle the layout gives it. On 2026-12-13 you decided an
   extension's *document view* only describes a panel (PLATFORM §10.5 question 6). This is smaller (a checkbox, a
   chip, a preview inside the engine's own view) but it is drawing code from an extension. Recommended: yes; without
   it Markdown cannot leave the core, and principle 4 stays untrue.
3. **Should a person see earlier versions from the undo tree?** (PLAN-2026-12-13 Part 3 question 6, still open.)
   Recommended: yes, as a plain list under Edit, "Earlier Versions…", this session only, no graph. It answers "I
   undid, typed, and lost what I had", which linear undo cannot. If no, VERSIONS is dropped and nothing else changes.
4. **Several selections: how far, and which keys?** Recommended: Word's level only (Command-click adds, Find's
   "Select All Matches", Escape returns to one), and ⌘D "Select Next Match" only if you want it; no column selection
   and no add-caret-above keys, which are programmer habits. If you would not use it, cut CURSORS and keep SEL-MODEL
   (small, and Find and Replace All can use it).
5. **What do argument prompts look like?** Recommended: the palette stays open and its field becomes the prompt
   ("Go to Line: "), one argument after another, Escape cancels the whole command; no separate dialog.
6. **Should "Repeat" (Word's F4, ⌘Y) exist?** It is the office form of Emacs's count and repeat: run the last
   command again with the same arguments. ARGS makes it nearly free. Recommended: yes, as a follow-up after ARGS; not
   in this plan's count.
7. **First-party extensions and launch time.** Markdown as extensions loads through the extension namespace at
   launch. Recommended: accept up to 50 ms more at launch, measured in MD-1; if it is more, compile first-party
   extensions into the app and keep only the boundary check.
8. **DESIGN.md and PRODUCT.md** are yours to edit. Will you approve wording a session proposes (DOCS), or write it?

## 7. Risks, and what is left out

**Risks.**
- **Wave 3 slips or changes names.** Waves 5 to 8 are written against R's names and U's deletions. Each piece
  re-reads its files first; BACKLOG is re-run after R.
- **VIEW-API freezes the wrong shapes.** The view's registries were built for one caller each. MD-1 is the check:
  if it needs a workaround, the API changes before MD-2 and MD-3 copy it. Nothing is promised stable (still v0.x).
- **Styles through the API are slower.** Contracts on a per-row path cost. MD-3 measures; contracts go on
  registration, not on each draw call.
- **`view.rkt` is 1,302 lines and three pieces want it** (REGIONS, CURSORS, and wave 3's follow-ups). They run one
  at a time; the briefs name each other.
- **`command.rkt` likewise** (ARGS, WRAP, CONTEXT): strictly in that order.
- **The bundle may not allow the boundary check** (BUNDLE). Then the honest statement is "checked in development
  and for first-party extensions by a test", and DESIGN.md says so.
- **Unloading Markdown live is a new way to break a note's display.** The text is never touched (extensions can
  only propose transactions), so the worst case is plain text shown; MD-1's done check tests exactly that.

**Left out, on purpose.**
- **Prefix and count arguments.** No office application has them; Repeat (question 6) covers the real use.
- **Advice on anything but commands.** Edits have filters and listeners; hooks have priorities. General advice is
  what makes an Emacs configuration impossible to reason about.
- **A sandbox or capability prompts for extensions** (DESIGN.md §7 "Safety"). Extensions here are a firm's own code;
  the boundary is hygiene, and BUDGET plus error isolation is what a person needs. Revisit only if extensions are
  ever shared between firms.
- **A package manager or manifest.** A folder of files that unload cleanly is enough for this audience.
- **Moving Markdown's pure library into `ext/`.** A parser is a library, not a feature; MD-LIB makes it public instead.
- **`.docx` and Docling as extensions.** Docling's view alone is 1,070 lines (`docling-view.rkt`) and both are
  document providers with their own models. They wait until Markdown proves the API; R1 keeps counting them.
- **A graph of the undo tree, and versions across sessions.** A list is what a lawyer can read; saved history is a
  file-format decision, not architecture.
- **Column selection, add-caret keys, a parser per code Language, LSP.** An IDE's features (PRODUCT.md).
- **Renaming API vocabulary.** Decided 2026-12-13: names stay; Emacs's use of a name is no argument either way.
- **Accessibility, Windows, and any v1.0.** Standing decisions; releases stay v0.x.
- **Splits' per-view rework** (#585-#588): wave 3's owner answer put it outside wave 3; it is not architecture this
  plan needs, and CURSORS only requires that a pane keeps its own selection, which it does.

## 8. Verified and not verified

Read in the code on `a80a82c`: every file and line cited in §2; the U, R and G9 rows; `git worktree list`.
Read in full: `docs/TRACKS.md` "Start here", the handoff, PLAN-2026-12-13's "Priority path", Wave 3 table, §2.1, §2.2,
§2.5, Wave H and Part 3, PLATFORM §9.2 and §10.4-10.5, DESIGN.md §1 principles, §5.1 and §7, TEXT-ENGINE-DESIGN §4.3.
Read by heading or by search only: the rest of TEXT-ENGINE-DESIGN (§4.4, §5.1's opening, §7 searched for keymaps
and drawing, §8), `docs/PRODUCT.md` (its "programming power" section read), PLATFORM §10.1-10.3.
Not checked: R3's and R4's counts one by one (wave 4's tests produce them); whether `rackmac-text/` already has
part of SEL-MODEL; whether any session other than those in TRACKS edits `rackmac-text/`; what the
`md-hide-markup` worktree owns; anything inside `Rackmac.app`; launch time. No test was run for this plan.

## 9. Status and next steps (wave 4's lead, 2026-12-18)

**Wave 4 is built; one piece is merged.** Each branch was reviewed and its check rerun by the lead.

| Piece | Branch, commit | Result | Merge |
|---|---|---|---|
| SEL-MODEL | `claude/wave4-sel-model-92cd63`, `4801c72` | `rackmac-text/tests` 51/51; every test file compiles | **merged, `509efde`** |
| LINT | `claude/wave4-lint-e6bf2c`, `8c0d52d` | 9/9; **R2 = 36** (MOVE 13, MD-1 4, MD-2 1, MD-3 8, no piece 10); adds a `shell` layer (`editor`, `buffer`, `input` …) between engine and formats | just after R |
| BACKLOG | `claude/wave4-backlog-65dde9`, `5f6352d` (stacked on LINT) | `racket tools/api-backlog.rkt`: **R1 = 56** (Markdown 21, Docling 18, Word 8, Languages 9); 745 private identifiers, 170 of them core | just after R, with LINT |
| CONTRACT-LIST | `claude/wave4-contract-list-043758`, `633d9c0` | 3/3; **R3 = 58** named + 44 from `racket/class`; `pick`, `bind-key!`, `register-mode!` … are macros over bare functions | just after R |

Each branch's As-built note is in its own row of §4 and arrives with its merge. The four rows are adjacent lines, so
each merge after the first conflicts on the table: keep both sides' rows. LINT's 10 "no piece" entries (`.docx`
reaching `frame` and `picker`, `document.rkt` reaching `theme` and `input`) go to CONTRACTS' or DOCS' list in wave 8,
or to a new row, when LINT merges.

**Next, in order (the next lead):**
1. **Before R merges:** fold §4's three BACKLOG gaps into VIEW-API's and MD-LIB's rows; write the briefs for wave 5
   (MOVE, BUNDLE, BUDGET) and wave 6's ARGS, as PLAN-2026-12-13's "The briefs" do; ask the owner the open part of
   question 1 (the order against Focus and the chrome), and questions 4 to 6, which ARGS and CURSORS need.
2. **When R merges:** rebase LINT (and BACKLOG on it) and CONTRACT-LIST on `main`; regenerate the allow-list and the
   bare list; re-run BACKLOG and commit its doc; one sweep; the owner's yes; merge.
3. **Then:** MOVE alone (it rewrites requires, as U did), then BUNDLE and BUDGET side by side; ARGS in parallel with
   wave 5 if its files do not overlap (ARGS owns `command.rkt`, `picker.rkt`, `ui/palette.rkt`).
Wave 3's U, R and G9 are the wave 3 lead's (TRACKS "Start here"); this plan waits on them and does not run them.
