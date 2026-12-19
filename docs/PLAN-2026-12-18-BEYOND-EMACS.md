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
| **LINT** | A layer lint with a ratchet. Layers, lowest first: `rackmac-text/` (no `racket/gui`, `racket/draw`, nothing from `rackmac/`); the pure core (every module whose header says "Pure (no GUI)": 15 today, `command`, `keymap`, `mode`, `owner`, `settings` and the rest); the engine (`text-engine/` core: nothing from the app except `text-lib.rkt` and `ui/gfx.rkt`, `ui/tokens.rkt`); formats; features; `ext/` (only `rackmac/api`). It reads each module's requires with `module->imports` or the expanded module, not by grep. Today's violations go on an allow-list in the test, each with the piece that removes it | `tests/layer-lint-test.rkt` (new), `tools/layers.rkt` (new: the table and the walker, so BACKLOG shares it) | `raco test tests/layer-lint-test.rkt` passes; adding `(require racket/gui/base)` to `command.rkt` in a scratch copy fails it; the allow-list's length is printed (R2) | S, Sonnet | none. Not named like G9's file  **As-built (2026-12-18, LINT):** `tools/layers.rkt` reads requires from the compiled module (`module-requires`), holds the table (`layers`, `layer-of`, `edge-rule`, `violations`, `gui-chain`); `tests/layer-lint-test.rkt` holds the allow-list. Eight layers, not six: `text`, `libs` (rackmac-markdown, -docx, -lens and their shims), `pure`, `engine`, **`shell`** (editor, buffer, buffer-api, input, status, toolbar, modes, document-kind: added, because formats may use `editor.rkt` and the engine may not), `formats` (md-*, docling*, docx-*, table*, doc-style), `features` (the default, with api.rkt and lang/*), `ext`. The pure core is the modules headed "pure (no GUI" (21; **14** carry the exact words "Pure (no GUI)", not 15) plus 14 GUI-free modules they require that carry no label (`pure-support`). R2 = **36** (MOVE 13, MD-1 4, MD-2 1, MD-3 8, no piece 10). A file format in `text-engine/` is itself a violation (11 of the 36). Not seen: `lazy-require`, and what an outside library requires. |
| **BACKLOG** | The real API backlog, by tool and not by guess: for every feature module in R1's patterns, each identifier it takes from a private core module, grouped by the module it comes from, with a count of users. Re-run after U and R. Its first run sets the order of wave 7 | `tools/api-backlog.rkt` (new), `docs/EXTENSION-API-BACKLOG.md` (new: the table and R1's number) | the tool prints R1 and the table; the doc holds the run on `main` and names the 10 most-used private identifiers | S, Sonnet | LINT's walker |  **As-built (2026-12-18, BACKLOG):** `tools/api-backlog.rkt` (reuses `tools/layers.rkt`'s walker and table) EXPANDS each feature module and reads `identifier-binding` of what the author wrote (so `only-in`, renames and macro uses via `'origin` and `'disappeared-use` count); one command compiles and runs, about 15 s, `--modules` per module, exits 1 if a module will not expand. First run (on the branch from LINT's `8c0d52d`, not `main`, U and R not yet merged): **R1 = 56** (Markdown 21, Docling 18, Word 8, Languages 9), 65 feature modules outside `ext/`; 804 private identifiers taken, 59 on `api.rkt`, 745 in the backlog: 170 core, 222 in the library shims (`text-lib`, `markdown-lib`, `docx-lib`), 353 in other feature modules. Three gaps that block MD-1 as written: nothing makes `rackmac-text/` public (`md-engine-inline` takes 17 identifiers from `text-lib.rkt`; MD-LIB covers `rackmac-markdown/` only); `md-links.rkt` is in no piece; `state-source-view?` sits in MD-3's `md-engine-styles.rkt`. R1's "15 of 33" was the narrower count. See `docs/EXTENSION-API-BACKLOG.md`. |
| **CONTRACT-LIST** | A test that lists every export of `rackmac/api` and sorts it: macro, under a contract, or on a named list with a reason. It fixes nothing | `tests/api-contract-lint-test.rkt` (new) | it passes with today's bare names listed; a new bare export fails it; R3 is printed. **As built (2026-12-18):** `tests/api-contract-lint-test.rkt` sorts all 358 exports by their bindings in the compiled module (`module->exports` and `identifier-label-binding`; `contract-out` exports itself as a macro, so a name is "contracted" when it was defined as `contract-out/contract-id-*`): 145 contracted, 111 macros, 102 bare. **R3 = 58** named bare exports of Rackmac's own, plus 44 bare functions of `racket/class`, which `api.rkt` re-exports whole (listed by rule). Of the 58, 39 are the Library's `index-*` struct accessors (re-exported from `library/index-api.rkt` without contracts); 19 others. `pick`, `bind-key!`, the toolbar/status/context adders, `register-mode!`, `register-panel!` and the `panel-*` view constructors are macros, so they are not bare by this count, but the functions behind them have no contracts (the test prints them). `RACKMAC_API_LINT_MODULE` points the test at a scratch copy of `api.rkt`; a listed name that disappears is printed and ignored. | S, Sonnet | none |
| **SEL-MODEL** | Several selections as pure operations in the model: add a range, drop one, merge overlaps after an edit, "one change per range" as one transaction and one undo step, select every match of a string. Check first what `state.rkt` and `markers.rkt` already give and add only the rest. **As-built (2026-12-18, branch `claude/wave4-sel-model-92cd63`):** already there, so not rebuilt: `make-selection` (sorts, merges overlaps and a caret with a range it touches), `selection-add`, `selection-map` (merges again after an edit), `make-transaction` with a multi-replacement change set and an explicit selection, and undo steps that store the selection before and after. Added in `multi.rkt`: `selection-count`, `-drop`, `-range-at`, `-set-main`, `-update`, `-strings`; `range-edit`, `multi-edit` (one change set and the selection after, coalescing edits that overlap), `multi-transaction`, `multi-insert-transaction`; `text-find-all`, `selection-select-matches`. Test: `rackmac-text/tests/multi-test.rkt`. No existing module was changed. | `rackmac-text/` (a new `multi.rkt` and its test; `main.rkt`'s provide) | `raco test rackmac-text/tests` passes, with property tests: n ranges typed into equals n single edits composed; undo restores every range | M, Sonnet | the lead's word that no wave 3 session edits `rackmac-text/` |

### Wave 5: boundaries (after U, R, G9; MOVE runs alone, as U did)

| Piece | What | Owns | Done when | Size, model | Needs |
|---|---|---|---|---|---|
| **MOVE** | Format code leaves `text-engine/`, by a re-runnable script as R's was: `docling-document`, `docling-kinds` and `docling-page` to `rackmac/` under the same names (beside `docling-view.rkt`), `csv-structure.rkt` to `rackmac/table/csv-structure.rkt`, the three `code-*.rkt` to a new `rackmac/code/` (`colorers.rkt`, `colors.rkt`, `worker.rkt`), which `tools/layers.rkt` adds to the formats layer (its pattern has no `code/` today). The `md-engine-*.rkt` files (four on `main`, five once the hide-markup branch adds `md-engine-edit.rkt`) stay where they are, on LINT's allow-list, and move once, to `ext/`, in wave 7. The three upward requires of `editor.rkt` go: `message` (`document.rkt`) and `all-buffers` (`md-engine-inline.rkt`) reach the engine as callbacks set by the app; `docling-kinds` takes the tab as an argument. No behaviour changes | the moved files, the script in `tools/`, every require line that names them (`api.rkt`'s require of `code-colorers` included), `text-engine/document.rkt` and `md-engine-inline.rkt` (the two callbacks only), `tests/text-engine-extensions-test.rkt`, LINT's allow-list, `tools/layers.rkt` (one pattern) | LINT passes with its 13 MOVE entries gone (R2 36 → 23 as counted before R; the lead re-counts after R); `ls rackmac/text-engine` shows engine modules and the `md-engine-*` files; the tests that name the moved modules pass | M, Sonnet | wave 3's U, R and G9 merged (they are: `373aecd`) and wave 4 merged (`bfa17ca`). HM2, the hide-markup branch, may still be running: it touches `document.rkt` only in its require block and its copy code, and requires none of the modules MOVE moves, so whichever of the two merges second resolves those lines (the lead's reading, 2026-12-18). Nothing else running in `rackmac/`  **As-built (2026-12-18, MOVE):** `tools/move-formats.rkt` (`--check` lists what is left) `git mv`s the seven files: `docling-document`, `docling-kinds`, `docling-page` to `rackmac/`; `csv-structure` to `rackmac/table/`; the three `code-*` to `rackmac/code/` as `colorers`, `colors`, `worker` (the `code-` prefix dropped, as the row says); it re-points the moved files' own requires and 31 files' requires and path prose (`api.rkt`, 12 tests, `tools/csv-structure-bench.rkt`), skips `tools/layers.rkt` and the lint test, and deletes the old `compiled/` entries; a second run reports nothing to do. Hand edits: `document.rkt` holds `message` as a callback (`set-engine-message!`; with no app it logs to Racket's log) and `md-engine-inline.rkt` holds `all-buffers` (`set-all-buffers!`; with no app, no tabs); both are set once, in one top-level form, in **`lang-plain-text.rkt`** (outside the row's Owns; the lead agreed): it is the first module that has both `editor.rkt` and the engine, and it loads before the first tab. `editor.rkt` cannot take the engine itself, since it loads `lang-engines.rkt` lazily by a runtime module path. Tests that load the engine alone keep the defaults. `edit-group-refusal-test` checks that a refusal said by `document.rkt` reaches the Activity log and the echo line and that `all-buffers` sees the open tab (it fails if the form is removed). `tools/layers.rkt`: `code` added to the formats pattern; `engine-format-rx` left as it is, so a format back in `text-engine/` is still a violation. LINT's 13 MOVE entries are gone: **R2 36 → 23** (MD-1 4, MD-2 1, MD-3 8, no piece 10); R1 is still 52. **"`docling-kinds` takes the tab from its caller" was dropped** (the lead agreed): `docling-kinds` still requires `editor.rkt` for `current-buffer` (its Picture click). It is a format now and a format may require the shell, so the move alone cleared its entry; taking the tab from the caller would change `view.rkt`'s replace-kind click signature `(spec from to state)`, outside the row. Tests: the 26 that name a moved module or `docling-page-util`, 37 more that touch the Activity log, and 20 that exercise the callbacks and the four lints pass; `text-engine-extensions-test` checks `all-buffers`' default. |
| **BUNDLE** | The API boundary holds in the app too, and built-in extensions load there. Build `Rackmac.app` with `tools/build-mac-app.rkt --smoke` (it exists, #286; PLATFORM §9.2 M9 says loading inside the bundle was never checked), check that `ext/matters.rkt` and `ext/tags.rkt` load in it, find what an extension can require inside it, then refuse private core modules by embedded module name where there are no files to compare | `eval.rkt` (the check only), `tests/lang-test.rkt`'s boundary case, `tools/build-mac-app.rkt` and `rackmac/smoke.rkt` (the smoke checks only), a build note | in a built app Matters and Tags are in `loaded-extensions`, and it refuses `(require rackmac/editor)` from an `ext/` file with the same message as a checkout; if a bundle cannot be built in the session, the piece says so and stops at the design | S, Opus | MOVE merged  **As-built (2026-12-18, BUNDLE, branch `claude/wave5-bundle-985ba9`, `0273310`):** built twice with `--work <worktree>/dist/build --smoke` (about 5 min each); see `docs/BUNDLE-BUILD-NOTE.md`. **Found, in a bundle built from `b4b540d`:** raco exe names each embedded module `#%embedded:<collection path>:` (`rackmac/editor.rkt` is `\|#%embedded:rackmac/editor:\|`), and every spelling of a requirement resolves to it; an extension could require every private module (`rackmac/editor`, `rackmac/commands`, the quoted name); and **Matters and Tags did not load** ("instantiate: unknown module": a quoted embedded name in the extensions' fresh registry), unseen because no smoke check looked. **Changed:** `eval.rkt` has one rule: `core-name` turns a resolved name into its path in `rackmac/` (by file identity in a checkout, unchanged; from the embedded name in the bundle, its prefix read from `eval.rkt`'s own name), and that name alone decides (`ext/` not core, `api.rkt` and `lang/` public, the rest private), so the message is the checkout's. The loader (outside "the check only"; the lead agreed) attaches an embedded built-in's declaration from the app's registry before requiring it, bundle only. `smoke.rkt`: **builtins** (both loaded and registered, Show Matters runs from the app's command registry, the Tags panel is in the app's panel registry, a reload registers both again) and **boundary** (an extension requiring `rackmac/editor` is refused with the checkout's message), both passing in the rebuilt app. `tests/lang-test.rkt`: the bundle's rule run in a checkout through the `for-tests` submodule (`embedded-prefix`, `core-name`). `tests/smoke-test.rkt` asserts the two lines; PLATFORM §9.2 M9 marked checked. Not done: a built-in's own requirements are fixed at build time in the bundle and not re-checked there (the layer lint holds them). |
| **BUDGET** | Extension time is attributed everywhere, not only for edits. Filters and listeners are already timed and a slow one named by its extension (`ext-transactions.rkt:30-34`). The same for hook functions now (`add-hook!` records the extension that added each one), and for command wraps and view-side callbacks when WRAP and VIEW-API land (each calls the one reporter). The reporter moves to a pure module below both, since `hook.rkt` is pure core and may not require the engine (LINT). No enforcement, no sandbox | `hook.rkt`, `text-engine/ext-transactions.rkt`, the new pure module holding the shared reporter, one new test | a test extension whose `after-save` hook sleeps 50 ms is named once in the log; `run-hook` with no slow function costs under 1 µs more per function (the median of many runs in the new test, so a loaded machine does not fail it) | S, Sonnet | MOVE merged  **As-built (2026-12-18, BUDGET):** new `rackmac/extension-budget.rkt` (headed "Pure (no GUI)") holds the reporter, the 4 ms budget, the report interval, the once-per-interval throttle and `report-slow-hook-function!`; its header says WRAP and VIEW-API call the same `report-extension-problem!`. `text-engine/ext-transactions.rkt` requires it and re-exports the same names, so no caller changed (`buffer-api.rkt` still sets the reporter). `hook.rkt` keeps `(current-extension)`'s name with each function (a `hook-entry` struct: priority, proc, who); `run-hook` times a function that has a `who` and names one over the budget through the shared reporter, kind `'slow`, item `"hook <name>"`, so once per extension, hook and interval; built-in functions are not timed. The budget for a hook function is the same 4 ms, per function (filters' and listeners' stays per transaction, together). Nothing is limited or stopped. `tests/hook-budget-test.rkt` (new, no GUI): an extension's 50 ms `after-save`-style function is named once over two runs and ran both times; a new interval names it again; each extension is named for its own function and a fast one is not; a built-in's 10 ms is not named and a raising function is still reported and skipped; an unloaded extension's function is gone; the overhead is the median of 41 rounds of 500 functions against the same loop without the clock, under 1 µs a function (measured about 0 on this machine: the clock reads cost less than the loop's own noise). `hook.rkt` is already in `pure-support` in `tools/layers.rkt`, and the new module's header makes it pure, so `tools/layers.rkt` is unchanged. Not done: `command.rkt` wraps and VIEW-API callbacks (they do not exist yet). |
| **SEAMS** | LINT's 10 "no piece" entries: a format, the Library's index or the engine reaching up into a window or a feature. What each takes, checked 2026-12-18 on `main` `373aecd`, and the lead's reading of the fix (the piece confirms each before moving code): **menus** — `docx-format` and `docx-review` take only `register-menu-group-scope!` and `register-submenu!` from `frame.rkt`: the two registries move down to the shell beside the command registry, and `frame.rkt` builds the menu bar from them; **`pick`** — `docx-banner` takes it from `picker.rkt`, and `api.rkt` re-exports it; **the controls** — `docx-banner` takes `bar-label-control%`, `button-control%` and `focus-margin` from `ui/controls/main.rkt`, which requires `theme.rkt` (features): they go down with the faces, below; **Comments** — `docx-comments` and `docling-view` take the Comments model from `annotations.rkt` (14 and 13 names). It has no GUI and is a service formats register into: it joins the shell; **headings** — `docling-view` takes `doc-heading`, and `library/index-facts` (pure) takes `document-headings`, `inlines->text` and the `doc-heading` readers, from `headings.rkt`, which also registers hooks: the GUI-free half (a parsed document to its headings) splits into a pure module and the hooks stay; **the engine** — `text-engine/document.rkt` takes `prose-face`, `mono-face`, `font-size` and `set-font-size!` from `theme.rkt` and `event->key` from `input.rkt`: the faces become a value the shell sets, as MOVE does for `message`, and `event->key`, which already only sends to the event, moves below the engine | the modules named, the code that moves, `tools/layers.rkt`'s table, the lint's allow-list | the 10 entries are gone (R2 falls by 10); each move takes whole functions with their tests, and nothing a person sees changes | S, Sonnet | MOVE merged (both edit `document.rkt` and `tools/layers.rkt`); may run beside BUNDLE, BUDGET and ARGS (ARGS edits `picker.rkt`; SEAMS does not) **As-built (2026-12-18, SEAMS, on `main` `b4b540d`; R2 25 to 15, NONE 10 to 0):** the lead's readings held for menus, Comments, headings and `event->key`; faces, controls and `pick` were settled by the table, not by moving code, because each requires nothing above what the layer below it holds. **menus:** `register-menu-group-scope!`, `register-submenu!`, `submenu-spec` and their two registries moved from `frame.rkt` to a new shell module `menu-registry.rkt`; a redraw is a handler the window sets (`set-menus-changed-handler!`, as the toolbar's `changed!` is a hook), `frame.rkt` re-exports the two forms so no caller changed, and `docx-format` and `docx-review` require the registry; new `tests/menu-registry-test.rkt`. **Comments:** `annotations.rkt` (no GUI) joins the shell; it took `current-clock` and `date-time-string` from `insert-date.rkt`, a module of commands that requires `editor.rkt`, so those three functions moved to a pure `date-text.rkt` (`insert-date.rkt` re-exports them; `templates.rkt` and the tests are unchanged). **headings:** `doc-heading`, `document-headings` and `inlines->text` moved to a pure `document-headings.rkt`; `headings.rkt` re-exports them, keeps the capability (providers, hooks) and joins the shell (it requires `buffer-api.rkt`, so `docling-view` may require it); `library/index-facts.rkt` (pure) requires the pure half. **the engine:** `event->key` and its three helpers moved from `input.rkt` to a pure `event-key.rkt` (`input.rkt` re-exports; `editing-test` and four other callers unchanged); the faces are **not** a value the shell sets as the row read: `theme.rkt` requires only `ui/tokens.rkt` (engine) and racket libraries, so the table puts `theme.rkt`, `ui/icons.rkt` and `ui/controls/` in the engine layer (they require nothing above `tokens`, `gfx` and `layout`), which also settles `docx-banner`'s controls. **`pick`:** `picker.rkt` requires `fuzzy.rkt`, `projection.rkt`, `ui/projection-copy.rkt`, the controls (engine), `editor.rkt` (shell) and `platform.rkt`: nothing above the shell, so the table puts those four modules in the shell and `docx-banner` keeps its `pick`; `picker.rkt` and `api.rkt` are untouched (ARGS). **Limits:** if ARGS gives `picker.rkt` a require above the shell, the lint names it and ARGS or its merge must move that require; the tests of the moved functions stay where they were (`editing-test` for `event->key`, `insert-date-test` for the date text), through the re-exports. Tests: 97 files that name a changed module, 17 more (the three lints, `platform-lint`, the controls, the picker, the engine's F0 to F3, the new test): all pass, no LOG; the full sweep is the lead's. |

### Wave 6: the command model (ARGS then WRAP, one after the other: both own `command.rkt`)

| Piece | What | Owns | Done when | Size, model | Needs |
|---|---|---|---|---|---|
| **ARGS** | Commands take declared arguments. `(define-command (go-to-line [n (ask-number "Line")]) ...)`: each argument has a spec saying how to get it when a person runs the command: `ask-text`, `ask-number`, `ask-choice` (with `#:allow-new?`), `ask-file`, `ask-note`, `the-selection`. The palette and pickers fill them, in the palette's own row, never a second dialog. `(run-command 'go-to-line 12)` passes them and asks nothing. Record Actions stores the values, so a replay does not prompt. Tests answer through a parameter (`current-answers`), which closes PLATFORM §9.2 M4. The spec is data, so help and the palette can show "asks for: a line number". A design note first (in TEXT-ENGINE-DESIGN §7 or a short new doc): the spec forms, cancel, and what `#:when` sees | `command.rkt`, `record-actions.rkt`, `picker.rkt`, `ui/palette.rkt`, `api.rkt` (the new exports, with contracts), `ext/matters.rkt` (Set Matter only), `tests/command-args-test.rkt` (new), `tests/command-prompt-lint-test.rkt` (new: R4's count, which no wave 4 piece made) | a nullary command behaves as before (the command tests pass unchanged); the new test runs a two-argument command three ways (palette with answers, `run-command` with values, a replayed recording) with no dialog; `ext/matters.rkt`'s Set Matter drops its own prompt parameter; R4 is printed | L, Opus | MOVE merged (MOVE rewrites `api.rkt`'s require of `code-colorers`); may run beside BUNDLE and BUDGET (no shared file)  **As-built (2026-12-18, ARGS, branch `claude/wave6-args-b8f75e`):** design in `docs/COMMAND-ARGS-DESIGN.md`, approved by the lead with conditions (a)–(h), folded in. `command.rkt` (still pure) holds the `arg-spec` data, the six forms, `current-answers`, `call-with-answers` (fails on answers left over), the checks and the filling; `define-command (name [id spec] …)` binds a positional function, and a nullary one expands as before. `run-command name v …`: given values fill the asked arguments, `the-selection` is read, the rest are asked; asking comes before `before-command`, so a cancel there runs nothing; a cancel is a non-`exn` raise, caught by the outermost `run-command`, which still runs `after-command` when a body had started (condition a). The asker and the selection reader are callbacks `ui/palette.rkt` sets; with neither and no answers, asking raises. `picker.rkt`'s `pick-stages` keeps one dialog and changes the field's label (new `set-label` on `text-field-control%`, its own commit, the lead agreed), the list (made afresh per stage, since columns are fixed when a list is made; the list never holds focus) and the footer; `pick` is one stage and answers from `current-answers`. `ask-file` uses the system Open panel with the palette hidden (condition g); `ask-note` lists the Library's notes (the index is `lazy-require`d: it requires `commands.rkt`, which requires the palette, a load cycle). Steps: `'name`, `(list 'run 'name v …)`, either inside `(list 'extend-selection _)`; `replay-step!` asks nothing; `last-command-run` keeps the same shape. Help and the palette's footer say "Asks for: …". Matters: Set Matter **and New Note for Matter** (they shared the prompt; the lead agreed) declare `(ask-choice "Matter" … #:allow-new? #t)`; `current-matter-prompt`, `ask-matter` and the `racket/gui/base` import are gone; `tests/matters-test.rkt` answers through `call-with-answers`. Outside the row, agreed: `commands.rkt` (the palette body, Explain's "Asks for:" line), `ui/controls/text-field.rkt`, `tests/matters-test.rkt`. **R3 stays 58** (12 new exports, all under contracts; 157 contracted). **R4 = 17** (`tests/command-prompt-lint-test.rkt`): the lint follows same-module top-level definitions, so prompts behind a helper or a prompt parameter count, which the brief's direct-only count (3, also printed) would miss; the design note's §9 says so; Set Matter and New Note for Matter left it. Tests: `tests/command-args-test.rkt` (24 cases: the three ways with no dialog, cancel and nested cancel, checking, values that must read back (at the API and again in core), the selection on replay, step shapes, and six that drive the real staged palette: two arguments in one dialog, opened from a key, the footer's "Asks for", a text stage, a note stage, and a stage outside the dialog then back) and the lint; swept with the 97 other files the brief names (every test that defines or runs a command, the palette, picker, Record Actions, Matters, extension-api, controls and the four lints): **99 of 99 passed** (swept again after the review's additions). Not done: no Repeat, no other conversions (ARGS-SWEEP's list is the lint's), no wraps, no prefix arguments; PLATFORM §9.2 M4 and DESIGN.md §5.1 are not edited (not in the row). |
| **WRAP** | Redefinition is deep, and wrapping is contained. (1) The function `define-command` binds calls the registry's current body, so a redefined command changes for direct callers too; a direct call still runs no hooks and records nothing, as now. (2) `(wrap-command! 'save (lambda (next . args) ...))` adds a wrap around one named command, with a priority; it is undone when its extension unloads (`owner.rkt`); a wrap that raises is reported and skipped, as hooks are; the command's help and Show Definition list its wraps and where each was written. Nothing else can be wrapped: edits already have filters and listeners, and wrapping arbitrary functions is the part of Emacs's advice that makes it unmaintainable | `command.rkt`, `api.rkt` (one export), `show-definition.rkt`, `tests/command-wrap-test.rkt` (new); and in `commands.rkt` only Explain a Command's text, Show Definition of a Command's body and the Extensions list's count line (added by wave 6's lead with §10's brief, since help is built there) | redefining a command in live eval changes what a direct caller runs; a wrap from an extension is gone after unload; a raising wrap leaves the command working; BUDGET names a slow wrap | M, Opus | ARGS merged  **As-built (2026-12-18, WRAP):** the eight points as built. (1) Trampoline: `define-command` binds the body, under a fresh name with `name` as its inferred name, and registers that. `name` is a fixed-arity function that looks up `composed` for `'name` and, with no entry (the extension unloaded), runs its own body with no wraps. A redefinition with other arguments gives a direct caller an arity error. The body's values are returned. (2) Wraps are in their own table in `command.rkt`, keyed by name, never in the struct. A wrap may come before its command and applies once the command is registered. (3) `composed` holds, per registered command, the one function both `run-command*` and the trampoline run. It is rebuilt on wrap add and remove, in `register-command!` and in its undo. With no wraps it is the body itself, so a direct call costs one `hasheq` lookup: about 22 ns, as the median of 41 rounds of 200,000 calls. The test holds it under 1 µs, BUDGET's way. The lead's addition holds: the wraps run where the body ran, after the asking and `before-command`, under `inside-command?`, and under `inside-recorded-command?` while recording. So a wrap's own `run-command` calls are nested, and a cancel it raises or lets through is a nested cancel: `after-command` still runs once (tested for both). A command cancelled while asked runs no wrap and no `before-command` (tested). One correction to the addition's wording: a nested call is not "not recent" today. `note-recent!` runs for nested calls too, for a body's and now a wrap's, so the inner command goes in the recent list just before the outer. `last-command-run` still ends as the outer one. The test pins that a wrap's nested call is treated exactly as a body's is; nothing was changed. (4) Order: higher `#:priority` is outside; at equal priority, the wrap added last is outside. A replaced wrap keeps its place. A wrap gets every filled value, `the-selection`'s too; it may pass other values to `next` (not re-checked), or not call `next` at all, which stops the command. (5) A failing wrap: an `exn:fail` from the wrap's own code is reported and skipped. Before `next`, the rest runs once with the wrap's own arguments; after `next` returned, `next`'s last result is the result. A failure inside `next` passes through untouched, even when the wrap catches and re-raises it, and the wrap is not blamed. Gap (a), the lead's yes: when `next` raised and the wrap then raises something else, the inner failure wins. Gap (b): raising never stops a command; `api.rkt`'s comment says to return without calling `next`. Gap (c): an extension's failure goes through `report-extension-problem!` (kind `'error`, item `"wrap <command>"`, text "<ext>: its change to <Title> failed and was skipped: …"), so it is throttled as a filter's is; a built-in's goes to `report-error!`. A cancel is not an `exn` and passes through every wrap. Breaks are not caught. (6) Budget: an extension's wrap is timed by its own time minus its time inside `next`. Over 4 ms it is named, kind `'slow`, item `"wrap <command>"`, text "<ext>: its change to <Title> took N ms (the budget is 4.0 ms), so Rackmac waits for it." It is named once per extension, command and interval. A built-in's wrap is not timed, and `extension-budget.rkt` is unchanged. (7) Identity: a wrap is known by command, extension (the struct, `eq?`) and `#:name`; with no `#:name`, by its procedure. Live eval confirmed: `eval-string` sets only the namespace and ports, so the extension is `#f` and `register-undo!` does nothing. A typed form's `quote-srcloc` has source `#f`, which counts as no site, and help says "Changed by live code". Unnamed wraps re-evaluated pile up as hooks do, and the comment says to pass `#:name`. No `unwrap-command!`. The extension's name (its declared name, else its file's) is read when help is drawn. (8) Recording is unchanged: the step stores the asked values, and a replay runs the wraps again (tested). Limits: what a wrap passed to `next` is not recorded. A wrap that calls `next` with the wrong number of arguments fails inside `next`, so the command fails, as a direct call with the wrong arguments would; that wrap is neither blamed nor skipped. A Rackmac wrap added through `wrap-command!*` with no `#:site`, outside any extension, shows as "Changed by live code": `wrap-command!` records the site, and none exists yet. Re-wrapping with the same `#:name` inside one extension's load counts twice in its "command change(s)". The reporter's item `"wrap <command>"` is not shown to a person: the app's reporter (`buffer-api.rkt`) logs only the text. API: one export, `wrap-command!`, a `define-site-alias` macro over `define-module-boundary-contract` (the lead's yes, in place of `define/contract`, which blames `api.rkt`), with `#:name-for-blame wrap-command!`. A bad call blames the caller. The wrap's contract is only "takes at least one argument" (an arity mask beyond 0), so `(lambda (next a b) …)` is valid; a wrong arity for the command fails when it runs, and is reported and skipped. `command-wraps` gives (extension-name priority site), outermost first. What a person sees: Explain a Command adds "Changed by Deadlines (ext/deadlines.rkt, line 4)" per wrap, outermost first, "Changed by Rackmac (…)" for one in Rackmac's source, "Changed by live code" otherwise. Show Definition of a Command opens the definition, then says "Also changed by <first> [and N more]; Explain a Command lists every change." In the built-in and unknown cases that sentence goes in the same one message (`show-definition!`/`show-definition-of` take `#:also`). It opens no prompt. The Extensions list's registered line adds ", N command change(s)" when there are any. Commands defined in two modules, on this branch: `quick-open` (`commands.rkt`, `library/folders.rkt`) and `insert-date` (`commands.rkt`, `insert-date.rkt`). Neither has a direct caller in `rackmac/` or `tests/`, called or passed as a value: every `insert-date` hit is data (quoted lists, strings, toolbar files). The duplicate-looking `(define-command (name)` in `docx-review.rkt` is a macro template. Tests: `tests/command-wrap-test.rkt` (new, 21 cases, a hidden window for the help cases). The brief's 101 files swept 101 of 101 with its first 19 cases. After two more cases and a fixed one, the new test, the four lints, the prompt lint and Record Actions swept 7 of 7. R2 = 15, R3 = 58 and R4 = 17, as before; CONTRACT-LIST lists `wrap-command!` under "macros of Rackmac's own" (371 exports: 157 under a contract, 112 macros, 102 bare). Not done: Repeat, CONTEXT, any GUI check by hand. |
| **ARGS-SWEEP** | Built-in commands that open a prompt from their body move to argument specs, a few files per session, by the list R4's count gives | the command modules on that list | R4's test count reaches 0 or each survivor is named with a reason | M, Sonnet (may be two sessions) | ARGS merged; not beside wave 7 pieces that own the same files  **As-built, batch 1 (2026-12-18, branch `claude/wave6-args-sweep-1-07f082`):** **R4 17 → 12** (R2 15 and R3 58 unchanged; 19 files swept, 19 passed, no LOG). **Converted (5):** `new-comment` (`ask-text "Comment"`; a blank answer still does nothing), `docling-go-to-page` (`ask-number "Page number" #:min 1`; a wrong or zero page is now refused by the spec, a page with no paragraph still says "No paragraph came from page N."), `remove-library-folder` (`ask-choice` over the folders, each row the path with its "not found -- check that it is connected" beside it), `save-search` (two `ask-text`: the search, its prompt still carrying the example "#smith TODO or due:week", then "Name"; the answers are the search then the name, the reverse of the old `(cons name query)`; the body still trims and refuses a blank), `add-to-toolbar` (`ask-choice` over the titled commands, values their names). Dropped: `ask-comment-text`, `docling-page-prompt`, `pick-folder-to-remove`, `ask-new-search`, `ask-toolbar-command`; their tests answer through `call-with-answers`, and each has a given-value case and an Escape case. **One thing a person loses:** `ask-choice` has no heading for the detail column, so Remove Folder's "Status" and Add to Toolbar's "Menu" headings are gone (the details are shown; the second column's heading is empty). Not a sentence, but a `#:detail-heading` option on `ask-choice` would bring them back (batch 2, `command.rkt`). **Stay on the list, with their reasons in the lint's comments (5 of the 12 are left by this batch; 7 are batch 2's):** **`new-library-folder` and `rename-library-item`: the sidebar's target does not survive.** Measured in `tests/lib-sidebar-test.rkt` (new case): with a document open, `refresh-all!` (which the window coming back to the front runs, so closing the palette would) clears the Recent and Folders lists' selection and selects the open document's row again, and the row selected last is the target, so the target moves from the chosen row to the open document. A converted body reads the target after asking, so Rename would rename the open document and New Folder would make its folder beside it. Today both read before the dialog. The brief listed New Folder as clean; it has the same hazard. To convert them: the target must be captured when asking starts, or a refresh must keep it (a change in `sidebar.rkt` beyond these commands; not made here). **`saved-searches`, `new-from-template`, `insert-link` (the three left to judgement): not converted, each would lose something a person reads today.** Saved Searches and New from Template lose "No saved searches yet. Choose Save Search… to add one." and "No templates yet…" (ask-choice's empty state says "Nothing to choose from."; it needs an empty-state option, `#:empty`); Saved Searches also keeps its second list (the results), a `pick`, so it stays on the lint's list whatever is done to the first; New from Template's title defaults to the chosen template's name, which a spec cannot see (needs an `#:initial` that reads an earlier answer), and `create-note-from-template!` is shared with File > New from Template. Insert Link asks only in the Formatted view and offers the current link's address (needs a conditional ask and an `#:initial` that reads the document). **Batch 2's list, with the option each needs:** the five in `commands.rkt` (`quick-open`, `set-line-endings`, `find`, `goto-line`, `set-language`), `library/folders.rkt`'s `quick-open` (`#:rank` on `ask-choice`) and `office.rkt`'s `import-word` (a file-type filter on `ask-file`); plus, if batch 2 wants the other six brought down, `#:detail-heading` and `#:empty` on `ask-choice`, an `#:initial` that sees earlier answers, and the target fix for Rename and New Folder. Files outside the row: none. |

### Wave 7: nothing is privileged (REGIONS → VIEW-API → MD-1; MD-LIB any time; MD-2, MD-3 side by side after)

| Piece | What | Owns | Done when | Size, model | Needs |
|---|---|---|---|---|---|
| **REGIONS** | A range of text can carry behaviour, not only looks. A decoration may name a keymap and actions (click, Command-click, hover, context-menu items). Key lookup becomes: regions at the caret (innermost first), minors, the Language chain, global. The two single-slot handlers in `view.rkt:123-134` become this registry. Proof inside the piece: the list keys lose their six hand-written fall-throughs (`md-lists.rkt`), because the keymap sits on list-item ranges and other text never sees it. A design note first: where the keymap lives (the decoration set's style, not each range), and cost (lookup only at the caret, from the structure field, never a scan) | `buffer.rkt` (`get-keymaps`), `input.rkt`, `text-engine/view.rkt` (the click and hover paths), `buffer-api.rkt` and `api.rkt` (the decoration style's new fields), `md-lists.rkt`, `tests/region-keymap-test.rkt` (new) | Enter, Tab and Shift+Tab behave as today in and out of a list (the existing list tests pass unchanged); the new test binds a key on a range from an extension and sees it only there; two extensions' Command-click handlers both run | L, Opus | wave 5 merged; not beside CURSORS (both own `view.rkt`)  **As-built (2026-12-19, REGIONS):** the lead's brief on `docs/REGION-KEYMAP-DESIGN.md` (§10 of this plan, `9549192`). (1) **Regions.** A region is a name. Its ranges come from a provider asked at the caret (`register-region-provider!`, given the structure, `structure-at`'s nodes and the position, with `#:mode`), or from a decoration set whose style names it (`decoration-style #:region`, by default the set's name). `buffer-regions-at` answers the regions at a position, innermost first. One lookup is cached per state, position, Language and providers' generation. (2) **Keys.** `bind-key! … #:region` (and `unbind-key!`) binds into a region's keymap, per Language or for all. `get-keymaps` puts the regions at the caret first, then minors, the Language chain and global. A disabled binding is inert, as before (#398). (3) **Actions.** A style's `#:click`, `#:command-click`, `#:hover` and `#:menu`. Actions are given the view's tab and the position, never `current-buffer`; they are timed through `extension-budget.rkt` (a slow one named, a failing one reported and skipped). Click and Command-click go innermost first, then the view's handlers, until one takes it. Every hover is called, and the first cursor wins. `#:menu` items come through `add-context-provider!`. (4) **#571.** `add-view-command-click-handler!` and `add-view-hover-handler!` (with removers and owner undo; they return void) replace the two slots. Inline and folds register through them, and folds' wrap is gone. (5) **#435** closes on `region-keymap-test`'s click on a range with `#:click`. (6) **`structure-at`** bisects a node with 32 or more children, from an index built on its second search; CSV's on-demand nodes keep the linear walk. 282 KB note, end, same tree: 84 µs before, under 1 µs after; the first search after an edit is linear, as before (load 16). **Cost of a key** (load 14-16, 282 KB note): the lookup on an unchanged state is 1-2 µs, and the view taking Enter 4 µs. The first key after an edit is 124 µs at the note's end and 89 µs in a list item: that is the linear search of the new tree, under the 4 ms budget. `region-keymap-test` holds the lookup under 2 ms. **Sweep:** with CONTEXT merged in and folded, 63 of 63 named files pass, `command-context-test` and `frame-windows-test` included, with no LOG (load 6-15; recorder 0.908 µs). Before that, after `route-key`: 61 of 62, the one being `repeat-test`'s timing check, accepted by A/B; R2 = 15, R3 = 58, R4 = 12; R5 does not rise (every extension's provider and action is timed and named). (7) **Proof.** `md-lists.rkt` provides the `list-item` region by `list-enter-edits`' rule and binds Enter, Tab and Shift+Tab on it in markdown-mode. Tab's and Shift+Tab's four fall-throughs are gone, and their `#:when` is "in list text". `md-tables.rkt:80,91` fall through to Insert Indent and Outdent Lines. Enter keeps its two. A test holds the region to `list-enter-edits` at every caret position of twelve notes in both views. (8) **Answer 5.** A command a region's key starts is recorded, and kept for Repeat, as `(list 'key "Tab")`. Replay and Repeat resolve it at the caret, and it stays a key, so Tab in a list repeated on a plain line indents and in a table moves to the next cell, as before. A repeated key step is the key at the new caret, so Tab repeated (F4) in a Plain Text tab, which has no list or table, inserts an indent (FIX-LIVE-1's live check; right as built). **What a person sees:**
- Indent List Item and Outdent List Item dim in the palette outside a list. Before, they were lit there and did a plain indent.
- Right-click shows an extension's `#:menu` commands.
- Each key does what it did, in and out of a list and in tables.
- F4 in a code tab, after Tab in a list, indents the code line, as Tab does there. Before, it said "Next Table Cell does not apply here".
- Repeat and a replayed recording after Enter, Tab or Shift+Tab in a list do what that key did before, in a list, a table, a table inside a list item and plain text, by both key paths (the matrix in `md-lists-test`).

**No test drove in the running app:** Command-click and hover on a range with a real mouse; a region's `#:menu` in the real right-click menu; F4 pressed by a person (the tests press keys through the view's `on-char` and `input.rkt`, and run Repeat as a command).

**Owns, added by the lead:** `text-engine/document.rkt` (`route-key` only) and `record-actions.rkt`. `route-key`'s queued callback now calls `(send tab run-key-command name k)` (`buffer.rkt`), so the tab that got the key runs it: #398 there, and a region's key kept as the key. The marker is `buffer.rkt`'s `region-key`, a plain variable (not a parameter) set around the command and holding the key and the command it started, so only that command is kept as the key. **CONTEXT** (merged into this branch at `65dd0aa`, at wave 7's lead's request; REGIONS merges second): `run-key-command` runs its `#:when` check and the command inside `call-with-command-context` for its own tab. So a key `route-key` queued still edits the note that got it after the focus moves. The command stays a top-level one, with its own hooks and recording step. Tested in `md-lists-test`; the test failed before the fold.

**Follow-ups:** an index of the structure kept across edits, so the first key after an edit is not a linear walk (the bisection helps only repeated searches of one tree). **Tight:** `repeat-test`'s 1 µs recorder check. It failed once in the last sweep (1.30 µs, load 18-28). Run alone, A/B against unmodified `main` (`c4171af`) at the same moment, at load 9-12: branch 0.594, 0.604, 0.565 µs; `main` 0.874, 0.688, 0.593 µs. So it is accepted, and it is tight for whichever of REGIONS and CONTEXT merges second. Six by-name tests became key presses (the brief named five; the sixth is `md-engine-commands-test`'s "tables: outside a table"). |
| **VIEW-API** | **Now two pieces, VIEW-API-A and VIEW-API-B (§10; hard-parts §3.4); (a) and (b) below went to TEXT-API, #407 to EXT-LOADER.** What Markdown's view side uses goes into `rackmac/api`, with contracts and unload (a replace kind's click is given the tab, so `docling-kinds` stops reading `current-buffer`: MOVE left that step here): replace kinds, widget kinds, gutter kinds, line styles, style sources, and state extensions for a document kind. **They follow the pattern edits already use** (`ext-transactions.rkt:6-10`): one dispatcher per registry is in every state from the start and consults the registry when it runs, so an extension loaded or unloaded while tabs are open (or after the files given at launch opened) takes effect at once, and a registry change asks the open views to lay out again. Every registration records an `owner.rkt` undo. BACKLOG's table is the list; nothing is exported that the table does not ask for. Drawing is through `ui/gfx.rkt` inside the rectangle the layout gives (owner's question 2). **Also, BACKLOG's gaps 1 and 3 (folded 2026-12-18):** (a) the text vocabulary a view extension needs, which nothing public gives today: making decorations (`decoration-spec`, `-from`, `-to`, a decoration set), state fields, reading a state's text (`editor-state-text`, `text-ref-string`, `text-length`, offset to line and back) and mapping a position through a transaction's changes (`changes-map-pos`). It goes in one new public module, `rackmac/text-api.rkt`, re-exporting `rackmac-text/` through `text-lib.rkt` with contracts, on `eval.rkt`'s public list: MD-LIB's twin for the text model. The list is what BACKLOG's table, re-run after R, shows the Markdown feature modules take from `text-lib.rkt` (before R: 17 identifiers for `md-engine-inline`, 72 across 15 feature modules), and no more. (b) `state-source-view?` leaves `md-engine-styles.rkt` (MD-3's) for the engine core and becomes a public state read, so MD-1 and MD-3's folds read it without requiring MD-3's module. If (a) is more than this piece can carry, the lead splits it into its own S piece before VIEW-API when writing the brief | `api.rkt`, `buffer-api.rkt`, `text-engine/view-kinds.rkt`, `text-engine/engine-extensions.rkt`, `rackmac/text-api.rkt` (new), `md-engine-styles.rkt` (moving `state-source-view?` out only), `eval.rkt` (the public list, one line), `tools/layers.rkt`'s `public-module?` (one line, which BACKLOG reads too) and CONTRACT-LIST's test (it reads only `rackmac/api`), so the new module counts as public and its exports as API, `tests/extension-view-api-test.rkt` (new), README's extension guide | an extension in the test registers a replace kind and a widget kind, they draw (checked by pixels, as `52f2d06` did), in a tab that was open before the extension loaded, and after unload that tab shows the text plain; it builds its decorations from `rackmac/text-api.rkt` alone; CONTRACT-LIST passes with no new bare names | L, Opus | REGIONS merged. **Now (§10): A after REGIONS, one train with MD-1; B after MD-1's train and CURSORS slice 1, one train with MD-3a** |  **As-built (2026-12-19, TEXT-API; branch `claude/wave7-text-api-1f7db2`, design note `docs/TEXT-API-DESIGN.md`):** `rackmac/text-api.rkt` re-exports 85 names: 54 functions under `contract-out`, 27 struct accessors and predicates (bare), 4 named values (`empty-decoration-set`, the three annotation types). The list is BACKLOG's re-run on this base: 74 identifiers the feature modules take from `text-lib.rkt`, plus the predicates of the structs they read (`text?`, `changes?`, `decoration?`, `decoration-set?`, `effect?`, `effect-type?`, `annotation-type?`, `selection?`, ...) and the view reads. **Four names are left to `rackmac/api`** (`editor-state?`, `editor-state-length`, `transaction?`, `state-field?`: it already exports them contracted, and a module requiring both would clash); the test checks they are on api. The four struct constructors the features take (`effect`, `sel-range`, `decoration-provider`, `transaction-filter`) are wrapped here, never bare. `text-ref-string`, `text-line->offset` and `text-line-end` are **bare on purpose** (named with a reason in the lint's value list): they run per line in decoration builds. `eval.rkt` (`public-core-modules`, `attached-core-modules`, `refused-libraries`) and `tools/layers.rkt` (`public-modules`) are one entry a line, alphabetical; an extension requiring `rackmac-text/` is refused naming `rackmac/text-api`. The lint has a third target with a rule and no name list. **Cost** (a synthetic 3000-line note, 9000 calls, median of 41-61 rounds, load 14-26): all contracted +14% to +25% (bare about 25-40 ms); after leaving the three readers bare and `decoration-set` on `list?`, +11% to +17% (the 3 runs: 1.14, 1.11, 1.17). **Part 2:** new engine-core `text-engine/note-view.rkt` holds the effect, the state field (kind `'markdown`, priority 150), `state-note-view` and `state-source-view?`; `md-engine-styles.rkt` re-exports `state-source-view?` and its `md-view-effect` is the same effect (no caller's require changed); `md-view.rkt`'s `markdown-view` answers from the field (the tab local only for a tab with no engine document); `text-api.rkt` also holds `buffer-note-view` (its one definition beyond re-exports; it cannot live in `note-view.rkt`, which `document.rkt` would cycle through) and exports `state-note-view`, `state-source-view?` and `buffer-note-view`. `markdown-view` costs about 0.5 µs a call (was 0.05 µs), once per command. R1 51, R2 15, R3 58 unchanged by design (R1 not re-run). **Not checked:** no GUI was driven; the bundle's names for `rackmac-text/` (checked only with the embedded-name convention, as MD-LIB's).
| **MD-LIB** | Markdown's pure library is public, so features and firms' extensions share it: one module (`rackmac/markdown-api.rkt`) that re-exports, with contracts, what BACKLOG shows the features take from `md-doc.rkt`, `markdown-lib.rkt`, `md-heading-state.rkt` and `rackmac-markdown/` (the note's parsed document, list and format edits, front matter read and write: PLATFORM §9.2 M2's open half). `eval.rkt`'s public list gains it. Libraries are not features: they stay in core and do not count in R1. **Also, BACKLOG's gap 2 and its count (folded 2026-12-18):** `md-links.rkt`'s `link-target-at` and `resolve-link`, which no row named and MD-1 cannot leave without, and at least the 36 identifiers `md-engine-inline` takes from `markdown-lib.rkt` (the `block-*`, `inline-*` and `token-*` readers, the predicates, the `*-children` readers); the list comes from BACKLOG re-run after R. Six feature modules require `rackmac-markdown/main.rkt` by its own path (46 identifiers), which `eval.rkt` does not refuse: the brief says whether this module becomes the only door to it | the new module, `md-links.rkt` (only if a function must move to be re-exported), `eval.rkt` (the public list, one line), `tools/layers.rkt`'s `public-module?` and CONTRACT-LIST's test (as VIEW-API), its test | `ext/matters.rkt` reads and sets `matter:` through it and drops its own 40-line reader; `md-engine-inline`'s uses of `markdown-lib.rkt` and `md-links.rkt` are all on it | S, perhaps M; Sonnet | BACKLOG; wave 5 merged |  **As-built (2026-12-19, MD-LIB; branch `claude/wave7-md-lib-b11487`, design note `docs/MARKDOWN-API-DESIGN.md`):** `rackmac/markdown-api.rkt` re-exports 168 names: 52 functions under `contract-out` (those `rackmac-markdown/main.rkt` already contracts are re-exported as they are, not wrapped twice; the module wraps `edit`, `run`, `leaf-block?`, `current-md-document`, `apply-md-edits!`, the four heading-keyword functions, `link-target-at`, `resolve-link`; and, on this provide, the 20 functions of `md-outline` and `md-table-model`), 113 struct accessors and predicates (bare on purpose), 3 `extension-set` values. Measured: a full walk of a generated 312 KB note (386 000 reader calls) takes a median 6.2 ms with bare readers and 18 to 23 ms with any contract (about 35 ns a call, whatever the contract says; 61 interleaved rounds, on a loaded machine: the ratio holds, the absolute milliseconds are not evidence; not re-run, load under 20 was not available). `tests/api-contract-lint-test.rkt` has a second target, `markdown-api.rkt`, with a rule and no name list (contract, macro, a struct accessor or predicate checked on the instantiated value, or one of the three named values); R3 stays 58. The two front-matter functions (`front-matter-field`, `front-matter-field-edit`, text in, edit out) are in `rackmac-markdown/edits.rkt`, exported from `main.rkt` under contracts; their test (`rackmac-markdown/tests/front-matter-field-test.rkt`) was generated from `matters.rkt`'s reader and writer before the move, and `ext/matters.rkt` lost its 40-line reader (`note-matter`, `set-matter-text`, `new-note-text` are one-liners over the library; `matters-test` changed only in which imports it allows). `eval.rkt` holds three lists as data: `public-core-modules` (`api.rkt`, `markdown-api.rkt`), `attached-core-modules` (what `make-editor-namespace` attaches: `api.rkt`, `markdown-api.rkt`) and `refused-libraries` (`rackmac-markdown` with the door `rackmac/markdown-api`); an extension requiring a file under `rackmac-markdown/` is refused ("extensions may not require the library rackmac-markdown/ directly: use rackmac/markdown-api"), the library's own files and the core are not. **Attaching loads nothing new at launch:** after `app.rkt` loads, `markdown-api.rkt`'s closure (36 modules of the checkout) is declared except `markdown-api.rkt` itself. A correction to the note: `api.rkt`'s closure already shares `ast.rkt`, `md-links` and `md-heading-state` with an extension, so the attach adds `md-doc.rkt` and the module (tested: without the entry a second `md-doc` instance appears). `tests/markdown-api-test.rkt` checks, with BACKLOG's `uses-of`, that every identifier `md-engine-inline` takes from `markdown-lib.rkt` and `md-links.rkt` (36 and 1), and every one the other Markdown feature modules take from the five sources, is exported or named as left out (`document`, `heading-keywords`, `selection-range`); that an extension requires the module and its `document?` accepts the app's documents; and that nothing in it clashes with `rackmac/api`. `tools/layers.rkt`'s `public-module?` lists the module. **`md-outline` and `md-table-model` are re-exported through it** (the lead's second answer on point 3): the contracts are on markdown-api's provide, so neither file is touched and `md-tables`' own calls stay uncontracted; `eval.rkt` still refuses them by their own paths (the door stays one); they are NOT in `public-module?` (the layer lint would call them requirable) but in `tools/layers.rkt`'s `door-fronted-modules`, which `tools/api-backlog.rkt`'s `r1-module?` skips (one line), and the test holds that list to markdown-api's requires. **R1 53 → 51** (Markdown family 18 → 16), R2 15, R3 58. Open asks are in `docs/EXTENSION-API-BACKLOG.md`: `document-with-children` (MD-3), `document->html`/`->markdown` (H5). **Not checked:** the bundle's embedded names for `rackmac-markdown/` (the checkout test feeds `core-name`'s bundle rule the name `#%embedded:rackmac-markdown/main:`, raco exe's convention; MD-1's bundle smoke run is the proof); no GUI was driven. |
| **MD-1** | **Needs now (§10): VIEW-API-A (one train with it), TEXT-API, MD-LIB, SERVICES, EXT-LOADER.** The pilot: checkboxes and links become a first-party extension that requires only `rackmac/api` and MD-LIB's module. `text-engine/md-engine-inline.rkt` and `md-links-open.rkt` become `rackmac/ext/markdown-inline.rkt`. Whatever it still cannot do through the API is added to BACKLOG's doc, not worked around | those two modules, the new `ext/` file, their tests | `eval.rkt`'s import check passes for it; the F3 inline tests pass; unloading it in a running app leaves `- [ ]` as text and reloading restores the boxes; R1 falls by two | M, Opus | VIEW-API, MD-LIB, BUNDLE merged. **Now: §10's MD-1 brief (VIEW-API-A, TEXT-API, SERVICES, EXT-LOADER)** |
| **MD-2** | Lists, formatting commands, tables, the Markdown toolbar and the Language's own registration the same way (`md-lists`, `md-format`, `md-tables`, `md-toolbar`, `md-view-commands`, `document-kind.rkt`'s Markdown uses, `lang-markdown-engine.rkt` under R's name for it) | those modules and their `ext/` files | as MD-1; R1 falls by six | M, Sonnet | MD-1 merged. **Now: §10's MD-2 brief (MD-1's train, ENGINE-LANGUAGE-lite; the md-view seam with MD-3a)** |
| **MD-3** | **Now MD-3a (folds, view switch), MD-3b (styles), MD-3c (`md-engine-edit`, 1,042 lines), after STYLE-WORDS and VIEW-API-B (hard-parts §3.4).** Folds, the Formatted styles and the view switch the same way (`md-engine-folds`, `md-engine-styles`, `md-engine-view`, `md-fold`, `md-view`), and the Formatted view's editing, `md-engine-edit` (HM2's, merged `d0173d4`; LINT's two MD-3 entries for it: its placement and `document.rkt`'s require). Styles are the hot path: measure a keystroke in a 300 KB note before and after | those modules and their `ext/` files | as MD-1; R1 for Markdown is 0 (BACKLOG's run: no Markdown feature module outside `ext/`); the keystroke is within 10% of before | L, Opus | MD-1 merged; beside MD-2 (different files). **Now: §10's MD-3a/b/c briefs (3a with VIEW-API-B, after MD-2; 3b after 3a; 3c after 3b and CURSORS slice 1)** |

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
**Folded (2026-12-18, wave 5's lead):** gaps 1 and 3 are in VIEW-API's row (a public `rackmac/text-api.rkt`, and
`state-source-view?` as a public state read), gap 2 and the 36 identifiers in MD-LIB's. MD-1's Needs are unchanged:
VIEW-API and MD-LIB now carry what it lacked. BACKLOG also found the click and hover slots: `md-engine-folds` wraps
`md-engine-inline`'s hover handler and works only because it requires it first; REGIONS' registry of handlers
replaces both slots.
**A fourth gap (found by wave 5's lead, 2026-12-18):** the hide-markup branch adds
`text-engine/md-engine-edit.rkt` (387 lines then, 1,042 now, caret stops and edits in the Formatted view), which no wave 7 row owns.
It is a format file in the engine's directory: one more LINT placement entry and one more in R1. MD-2's or MD-3's
brief takes it, the lead's call once the branch has merged and its uses are read.

### Wave 8: on the surface, and closing (pieces side by side unless noted)

| Piece | What | Owns | Done when | Size, model | Needs |
|---|---|---|---|---|---|
| **CURSORS** | **Slice 1 is cut from VIEW-API-A's built branch while MD-1 builds; before MD-3c (§10).** Several selections in the view, at the size Word has them: Command-click adds a caret or a selection; Find gets "Select All Matches"; typing, Backspace, paste and the Format commands act on every range as one undo step; Escape returns to one. No column selection, no "add caret above" keys (owner's question 4). The API gains `buffer-selections` and `set-buffer-selections!` | `text-engine/view.rkt` (drawing and input for several ranges), `buffer-api.rkt`, `api.rkt`, `ui/find-bar.rkt`, `tests/multi-selection-test.rkt` (new) | the test selects three matches, types, and undoes in one step; a split's other pane keeps its own single selection; a keystroke with 100 carets in a 300 KB note stays under 16 ms | L, Opus | SEL-MODEL, REGIONS merged |
| **VERSIONS** | Only if the owner says yes (question 3). The undo tree's branches as a plain list, "Earlier versions from this session": a time, a few words of what changed, a preview, Restore. Built as an extension panel over a new read-only `buffer-history` API, so it is also a test of wave 7. Pure queries first (branch tips, the path to a node, a transaction that goes there) in `rackmac-text/history.rkt` | `rackmac-text/history.rkt` and its test, `buffer-api.rkt`, `api.rkt`, `rackmac/ext/versions.rkt` (new), its test | type, undo, type again: the list shows the undone text and Restore brings it back as one undo step; nothing in the UI says "tree", "branch" or "node" | M, Sonnet | MD-1 merged (the panel pattern); the owner's yes |
| **CONTRACTS** | R3 to zero: contracts on the bare exports CONTRACT-LIST names; a tab argument is `buffer?`, not `any/c`; `add-hook!` warns once in the Activity log for a name not in `hook-names.rkt` (PLATFORM §9.2 M7's other half). This is the cheap part of the old H6 | `api.rkt`, `buffer-api.rkt` (contracts only), `hook.rkt`, CONTRACT-LIST's lists | CONTRACT-LIST's bare list is empty or each entry has a reason; `launch-extensions-test` and `extension-api-test` pass; app launch is no slower (measure) | S, Sonnet | VIEW-API, CURSORS merged (they add exports). **Now: hard-parts §3.6 (today's 58 bare names only; new API pieces arrive contracted)** |
| **CONTEXT** | Commands stop reading a global. `run-command` captures the window, tab and view when a command starts, and `current-buffer`/`current-view` answer from that while it runs, so a command started in one window and finishing after focus moved still edits its own document. The global stays for code outside a command. A design note first; it finishes PLAN-2026-12-13 §2.5 item 4 | `command.rkt`, `editor.rkt` (`current-buffer`, `current-view`), `tests/command-context-test.rkt` (new); and `frame.rkt`'s focus setters and chrome readers, and `docs/COMMAND-CONTEXT-DESIGN.md` (new) (added by wave 6's lead with §10's brief: the focus paths are in `frame.rkt`) | the test starts a command, changes the focused tab from a hook, and the command's edit lands in the first tab; `frame-windows-test` passes | M, Opus | WRAP merged; not beside another `command.rkt` piece  **As-built (2026-12-19, CONTEXT, branch `claude/wave6-context-9b45b4`):** the note is `docs/COMMAND-CONTEXT-DESIGN.md`, agreed by wave 6's lead with conditions (a) to (e). **One setter, not two:** `set-current-buffer!` and `current-buffer` keep their names and meaning. `frame.rkt` installs an `event-dispatch-handler` once, with the first window, chained to the one before. It runs every event under `command.rkt`'s `call-outside-command` (no context; `inside-command?`, `inside-recorded-command?` and `current-answers` #f). So a tab click, the close box, a drop, a window coming forward, a key, a timer or a queued callback that arrives while a command waits moves the focus, not the command's tab. The frame's 26 chrome-hook registrations step out the same way (`add-chrome-hook!`). A command an event starts while another waits is a top-level one (its own hooks, cancel and recording step: the lead's yes); today the one case is Settings' Customize with Code button. **Mechanism:** `command.rkt` binds a box per outermost `run-command`, before the asking, holding the focused tab raw (`#f` when none: no placeholder is made), and empties it on return, failure or cancel. Nested commands and `call-with-current-buffer` (`editor.rkt`) share the bound box. `current-buffer` reads the box, else the focus. `set-current-buffer!` fills the box, then sets focus. `kill-buffer!` re-focuses without touching a box, and moves every bound box off the tab it closes to the tab focus went to (`command-contexts`, since the close box runs outside the command), before it runs `'current-buffer-changed`, so no handler reads the closed tab. `current-view` is the pinned document's active view, not pinned; `ui-parent` stays the focused window. Nothing goes in `rackmac/api`. `command-recorder`'s stale comment is fixed. **The grep:** 46 `set-current-buffer!` calls in 29 files: 26 a command's own switch, 8 a person's event, 2 other event-loop code (Finder's Open With, Docling's conversion finishing; both a wrong-tab bug today during a dialog, fixed by the dispatcher), 4 at launch, 2 `kill-buffer!`'s; none edited. Point 7: no deferred work a command starts reads the tab later; nothing fixed. A box whose command has returned counts as none, so a thread made in a command and outliving it can neither refill the box nor reuse it (the new lead's point; the grep found no such thread, and a test covers it). `call-outside-command` binds nothing when nothing is set, so at idle an event pays four parameter reads. **Tests:** `tests/command-context-test.rkt` (new, 19 cases); each mechanism broken in turn fails it. Cost, as medians of 31 rounds, three runs at load 18–20 on 10 cores: `current-buffer` 0.027–0.033 µs, inside a command or not; a top-level command's context +0.30–0.35 µs; one event through the dispatcher at idle +(−0.04 to 0.82) µs, noisy, held under 1 µs; while a command waits +0.60–1.06 µs, reported only. After the last change to `command.rkt` (the dead box, the idle path): 17 of 17 named files (the new test, `repeat`, `record-actions`, `split-view`, `frame-windows`, `command-args`, `command-wrap`, `palette`, `menu-kinds`, `status-bar`, `session`, `workflow` and the five lints) pass, with no LOG. Before it, on `fe1cfcf`: swept 130 files with the log gate: the brief's list, every test that switches, opens or closes tabs, every test that makes a main window or uses `current-answers`, the four lints and `command-prompt-lint`. **130 of 130 pass**, after the last change to `kill-buffer!`. R2 = 15, R3 = 58, R4 = 12. `repeat-test`'s cost case passed there at 0.61 µs (limit 1 µs). In an earlier sweep it failed at 1.63 µs, with the load average at 42–62. Under that load, `main` (`da839df`), in a scratch worktree run alternately with this branch, also measured 0.98–1.24 µs, and this branch 1.19–1.40 µs. The cause of that gap is not established: three runs at that load cannot resolve 0.1 µs, and `current-buffer` costs 0.03 µs. The margin is thin under load, as Repeat's note said. **Not verified by hand:** a real modal dialog during a command with a real click on the tab strip or another window; a real second window coming forward; Finder's Open With during a dialog; whether macOS paints go through the dispatcher. |
| **DOCS** | The stale texts, proposed for the owner to approve (PLAN-2026-12-13 Part 3 question 3, still open): DESIGN.md's status header (it still says the editor runs "on top of Racket's `text%`") and §1; §5.1 rewritten to ARGS as built; the handoff table's new rows (§5 here) | a patch in `docs/` for the owner; DESIGN.md only with the owner's yes | the owner has the proposed wording | S, Sonnet | waves 6 and 7 merged |

**Carried, not replanned:** PLAN-2026-12-13's H5 (export registry) fits after VIEW-API and is worth doing for this
audience (a firm's Word template as an export entry). H6's settings-for-`#:locals` and loggers-for-Messages can wait:
neither blocks an extension.

**Edges INVENTORY found across Markdown's boundary (2026-12-19, `docs/FEATURE-INVENTORY-2026-12-19.md` §6; folded by
wave 7's lead).** The layer lint forbids requiring an `ext/` module, so each edge below is broken or made public in
the piece named:
- **MD-1:** `lang-plain-text.rkt` sets `set-all-buffers!` in `md-engine-inline` (MOVE put it there): the slot goes
  and the extension reads the open tabs through the API. `md-links-open` calls `library/wiki-ui.rkt`'s
  `follow-wiki!`: it becomes a command or a hook the extension calls. `text-engine/document.rkt`'s requires of the
  `md-engine-*` modules are LINT's MD-1 and MD-3 entries. How a first-party `ext/` file loads at launch (`app.rkt`
  requires every feature statically today) is settled in MD-1, with question 7's 50 ms.
- **MD-2:** `outline-structure.rkt` (157 lines, in no row) joins MD-2. `lang-markdown-engine.rkt` takes
  `register-backup-restorer!` (`recovery.rkt`) and the engine-Language registry (`lang-plain-text.rkt`): both go
  public first (wave 9's ENGINE-LANGUAGE, or the part of it MD-2 needs, ahead of MD-2). `md-format`, `md-fold`,
  `md-view-commands` take kind predicates from `document-kind.rkt` (wave 9's DOC-KINDS, or SERVICES).
  `docx-format.rkt` requires `md-format` for nothing: drop the require.
- **MD-3:** `docling-page.rkt` takes 12 style names (`fx`, `plain-fx`, `fx->text-style` …) from `md-engine-styles`:
  that style vocabulary splits into the engine core or a public module before MD-3 moves the file.
  `status-defaults.rkt` and `templates.rkt` take `markdown-view-label` and `set-markdown-view!`, `app.rkt`
  `enable-markdown-view-memory!`: TEXT-API's public view read covers the read; the setters become a command or a
  hook. `md-view.rkt` takes `find-recent`, `recent-entry-view`, `set-recent-view!` from `library/recents.rkt`:
  public through `library-api` or a hook.
- **Staying modules** (`md-doc`, `md-links`, `md-heading-state`, `md-outline`, `md-table-model`, `markdown-lib`) keep
  their callers through MD-LIB's module; MD-LIB's test checks `current-md-document`, `heading-state-keyword-list`
  and `resolve-link` are exported.

### Wave 9: everything else moves (the owner's scope, 2026-12-19; from INVENTORY)

`docs/FEATURE-INVENTORY-2026-12-19.md` is the table (17 features, the library part that stays public in core and the
feature part that moves, sizes) and the order. **R1w**, a wider ratchet, counts every feature module outside `ext/`
(129 on `9549192`); it may only fall. Briefs are written as pieces become ready; the coordinator starts each when the
load and the three-worker cap allow.

| Step | Pieces | Needs |
|---|---|---|
| API | **SERVICES** (platform, mode readers, `fileio`, editor lookups, `store`, `patch`, the `owner.rkt` handles: 54 ids serving 12 of 19 features), then **MENUS** (the menu registrars; single-slot registrars such as `register-sidebar!`, `register-start-screen!`, `set-file-drop-handler!` become lists), **library twins** one at a time on MD-LIB's pattern (`annotations-api`, `docx-api`, `table-api`, `docling-api`, `library-api`) | SERVICES after TEXT-API (same `eval.rkt`, `layers.rkt`, contract-test lines) |
| API | **ENGINE-LANGUAGE** (the document half: the engine-Language registry, tab engines, shared documents, backup restorers, clipboard readers), **CHROME** (own controls, a bar above or below the document, sidebar and start-screen sections), **DOC-KINDS** (an open kind registry), **LIFECYCLE** (a launch hook and loading an extension on first use of its file kind or command, for the 50 ms budget) | ENGINE-LANGUAGE after VIEW-API; CHROME after CURSORS and VIEW-API (`view.rkt`, `ui/find-bar.rkt`) |
| Moves | Publishing, Clipboard and paste, Export (after H5), Text tools, Templates and dates, Comments panel; then Code Languages, Spelling, Tables and CSV; then Recovery and session, Compare and file-change, Show Definition, Find and Replace; then Library (three pieces), Docling, Word; last the core Languages, defaults, config files, providers and `commands.rkt`'s split | INVENTORY §5's table, per feature. Recovery and Compare say how a failed load is surfaced, since a person must never lose crash recovery |

Where the core requires a feature today (`document.rkt` and `view.rkt` require find and spelling marks; `frame.rkt` the
find bar and external change; `commands.rkt` paste dispatch and Show Definition), the call becomes a registry, as in
REGIONS. #584 can close (`fcd6dac`; INVENTORY read its API, example, test and README; no test run).

**SEND-SURVEY (2026-12-19, read-only; `wave9-send-survey.md` in the notes folder):** 678 method sends in Library, Word,
Docling, Tables and Find; none to the frame. Only 13 (receiver, method) pairs (47 sends) have no public equivalent:
6 for DOC-KINDS + LIFECYCLE (`set-read-only!`, `set-modified`, `modified-changed!`, `file-bytes`, `loading-file?`,
`local-remove!`), 1 for CHROME (`get-keymaps` from native views), 2 new or a twin (`set-path!`/`set-name!`), 4 for Find
with CURSORS/TEXT-API (`visible-text`, `replace-visible!`, `set-find-marks!`, `find-mark-ranges`); none for
ENGINE-LANGUAGE or MENUS. M7 stays five sessions (six with a Docling split). Library's three pieces share no file in
`library/`, but pieces 2 and 3 import piece 1's index, folders and recents: they run beside piece 1 only once
`library-api` (TWINS) exposes those; `app.rkt` stops being shared after EXT-LOADER; `ui/sidebar.rkt` is CHROME's.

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
- **Question 1, the rest: as recommended (2026-12-18, asked by wave 5's lead).** After U, R and G9: waves 5 and 6
  first, then Focus beside wave 7; the chrome's steps and #577-#592 fit around them. A fix for lost text still comes
  first.
- **Question 4: Word's level (2026-12-18).** Command-click adds a caret or a selection, Find's "Select All Matches",
  Escape returns to one. No ⌘D, no column selection, no add-caret-above keys. CURSORS stays in wave 8 as written.
- **Question 5: in the palette (2026-12-18).** The palette stays open and its field becomes the prompt
  ("Go to Line: "), one argument after another; Escape cancels the whole command; no separate dialog. ARGS builds it.
- **Question 6: yes, after ARGS (2026-12-18).** Repeat (F4, ⌘Y) is a small follow-up once ARGS merges, outside this
  plan's count. ARGS builds no Repeat command (the lead's reading: it keeps the last command run and its values, so
  Repeat is nearly free).
- Questions 2, 3, 7 and 8 stay open: 2 before VIEW-API's brief, 3 before VERSIONS, 7 before MD-1, 8 before DOCS.
- **Decided 2026-12-19** (the owner, in the coordinating session `local_df37695d…`, on a question card; quoted as
  chosen):
  - **Question 2: "Yes, allow it."** An extension may draw inside a document, through the drawing layer, inside the
    rectangle the layout gives. VIEW-API's brief may be written once REGIONS merges.
  - **Question 7: "Up to 50 ms."** MD-1 measures the launch time first-party extensions add; over 50 ms, they are
    compiled into the app and only the boundary check stays.
  - **Scope beyond Markdown: "Everything, after Markdown."** Markdown first (wave 7), then a wave 9: an inventory,
    then Word, Docling, the code Languages, the Library, Find, spelling and the rest move to extensions as the API
    allows. Libraries such as parsers stay public in core. This replaces §7's "`.docx` and Docling as extensions"
    under "Left out". INVENTORY (read-only, wave 7's lead's prompt) runs now and wave 9 is planned from it.
  - **Merges: "Yes, merge on a clean sweep."** The coordinator merges each piece once the lead's stacked full sweep
    is clean and `main` matches the swept tree. Leads do not merge. Pushes wait for the owner's own word.
  - Still open: question 3 (Earlier Versions, before VERSIONS) and question 8 (DOCS).
- **Decided 2026-12-19, later** (the coordinator under the owner's full-automation rule, on
  `docs/HARD-PARTS-PLAN-2026-12-19.md` §6, merged `9d24342`):
  - **D1, merge trains: adopted.** When several pieces are ready, the lead stacks them on `main` in merge order in one
    trial and sweeps once; it sends the coordinator the trial, the order and each tip, and the coordinator merges them
    in that order. A red train: the failing piece is dropped and the rest, restacked on `main`, gets its own clean
    full sweep before anything in it merges. Each piece merges only on a clean full sweep stacked on `main`, and a
    trial is restacked on whatever merged ahead of it.
    **And the bundle (coordinator, 2026-12-19):** every train also runs `racket tools/build-mac-app.rkt --smoke` in the
    sweep worktree after the full sweep; a train is clean only when both pass. (MD-LIB `42dadc1` reached `main` with
    a bundle that loads no extension because no sweep ran it; the fix is `claude/fix-bundle-extensions`.)
  - **D2, Command-click: as Word on the Mac.** On a link (a region or handler that takes it) it opens the link;
    anywhere else it adds a caret; Command-drag adds a selection. CURSORS' brief uses it.
  - **D3, a failed Recovery load: a banner, and the recovered files stay** for the next launch; nothing starts
    silently without crash recovery. M5's brief uses it.
  - **The hard-parts plan's splits are adopted** and folded into §4/§10 as the briefs are written: VIEW-API-A
    (merges in one train with MD-1) and VIEW-API-B (with MD-3a; adds the edit slots); EXT-LOADER before MD-1, taking
    #407; MD-3 as 3a, 3b, 3c; STYLE-WORDS; SWEEP-FAST with KEYSTROKE-AB, and SEND-SURVEY (read-only), start now.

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
- **`view.rkt` is 1,302 lines (1,543 on 2026-12-19, after REGIONS) and three pieces want it** (REGIONS, CURSORS, and wave 3's follow-ups). They run one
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
  document providers with their own models. They wait until Markdown proves the API; R1 keeps counting them. **Superseded 2026-12-19:** the owner chose "Everything, after Markdown" (§6): they move in a wave 9.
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

## 9. Status and next steps (wave 4's lead, then wave 5's, 2026-12-18)

**Wave 4 is merged** (`bfa17ca`, 2026-12-18). Each branch was reviewed and its check rerun by the lead; the three
last were rebased onto `main` after U, G9 and R (`373aecd`) and swept together, 198 of 198.

| Piece | Branch, commit | Result | Merge |
|---|---|---|---|
| SEL-MODEL | `claude/wave4-sel-model-92cd63`, `4801c72` | `rackmac-text/tests` 51/51; every test file compiles | **merged, `509efde`** |
| LINT | `claude/wave4-lint-e6bf2c`, `8c0d52d` | 9/9; **R2 = 36** (MOVE 13, MD-1 4, MD-2 1, MD-3 8, no piece 10); adds a `shell` layer (`editor`, `buffer`, `input` …) between engine and formats. Unchanged after U and R | **merged, `13b1033`** |
| BACKLOG | `claude/wave4-backlog-65dde9`, `5f6352d` (stacked on LINT) | `racket tools/api-backlog.rkt`: **R1 = 52** on `main` after U and R (Markdown 17, Docling 18, Word 8, Languages 9; 56 before U); 745 private identifiers, 170 of them core | **merged, `cfe8751`** |
| CONTRACT-LIST | `claude/wave4-contract-list-043758`, `633d9c0` | 3/3; **R3 = 58** named + 44 from `racket/class`; `pick`, `bind-key!`, `register-mode!` … are macros over bare functions. Unchanged after U and R | **merged, `bfa17ca`** |

Each branch's As-built note is in its own row of §4. LINT's 10 "no piece" entries are now wave 5's **SEAMS** row (§4):
what each takes, read from the code on `373aecd`, and the lead's reading of each fix. Hide-markup (HM2) merges after
wave 4, so its merge adds `text-engine/md-engine-edit.rkt` to LINT's allow-list as a `placement` entry for MD-2 or
MD-3, and runs R's script on its own branch.

**Wave 5's lead (from 2026-12-18): done before R.** BACKLOG's three gaps
are folded into VIEW-API's and MD-LIB's rows (§4, after wave 7's table). The briefs for MOVE, BUNDLE, BUDGET and ARGS
are §10. The owner answered question 1's rest and questions 4 to 6, all as recommended (§6). Reading the code for
the briefs corrected four rows. MOVE's targets are now exact; it edits `api.rkt`'s require and adds `code/` to LINT's
formats pattern; its done-when is "13 MOVE entries gone", since `document.rkt`'s `theme` and `input` entries are
nobody's. BUNDLE uses the existing `tools/build-mac-app.rkt`. BUDGET's reporter moves to a pure module. ARGS owns
`ext/matters.rkt` and R4's test, and it needs MOVE merged, because MOVE edits `api.rkt`.

**Wave 3 and MOVE are merged (2026-12-18).** HM2 (`d0173d4`, after four independent reviews, with its known
limits listed in its PLAN-2026-12-13 row) and MOVE (`a2b9382`, R2 36 → 23, then HM2's two MD-3 entries: **R2 = 25**)
merged with the owner's yes; the combined `main` swept 200 of 200, and both scripts' `--check` report nothing to do.
`docling-kinds` still reads `current-buffer`: VIEW-API's row takes the tab argument. A whole keystroke in a
20,000-item note takes about 41 ms (HM2's third review), on the engine with or without HM2: worth an issue.

**Wave 5 and ARGS are merged (2026-12-18), with the owner's yes** ("Merge all of them. Don't wait for my review"):
BUDGET `0605aff`, SEAMS `633e86b`, BUNDLE `bef5415`, ARGS `da34520`, in that order. The lead reviewed each branch and
swept the four stacked on `b4b540d` at `75f5490`: **204 of 204**; `main`'s code is that tree. **R2 = 15** (no "no
piece" entry left), **R3 = 58**, **R4 = 17** (3 of them call a prompt in the body itself; the rest through a helper or a
prompt parameter in the same module: ARGS-SWEEP's list). BUNDLE's built app passed its smoke run, rerun by the lead:
Matters and Tags load in `Rackmac.app` (before, "instantiate: unknown module"), and a private module is refused there
by every spelling. Each piece's As-built note is in its §4 row; hand-overs are in the lead's notes folder.
- **Not verified:** ARGS merged **without the owner trying the staged palette by hand**; its staged dialog was driven
  only by constructed events, and the Open panel path (`ask-file`) has never opened, since no command asks for a file
  yet. No checkout test runs BUNDLE's bundle-only loader path (only `--smoke` does). `ui/palette.rkt` lazy-requires
  `library/index-api.rkt` (a plain require is a load cycle); `api.rkt` requires it normally, so it is embedded, but no
  build since ARGS has checked that.
- **Corrections:** SEAMS did not take `pick` through `rackmac/api` as this section said before: `api.rkt` is a
  feature, so that would still break the layers. `picker.rkt` and the modules it needs are listed as shell in
  `tools/layers.rkt` instead. The faces (`theme.rkt`), `ui/icons.rkt` and `ui/controls/` were already free of the
  app and are listed as engine; no code moved for them.

**Next, in order:**
1. **Done 2026-12-18** (R merged as `373aecd`; wave 4 as `bfa17ca`, before HM2, whose independent review found
   display faults it is fixing: `HM2-review.md` in the lead's notes folder). As written then: **when R and the
   hide-markup branch have both merged** (the wave 3 lead runs U, R, G9 and hide-markup, not this
   plan; watch TRACKS and `git log main`). Hide-markup adds `text-engine/md-engine-edit.rkt`, a new LINT placement
   violation, so wave 4 merges after it, not between them; its allow-list entry is `placement` for MD-2 or MD-3. If
   the wave 3 lead merges hide-markup after wave 4 anyway, that merge adds the entry.
   - Rebase `claude/wave4-lint-e6bf2c` (`8c0d52d`), `claude/wave4-backlog-65dde9` (`5f6352d`, stacked on LINT)
     and `claude/wave4-contract-list-043758` (`633d9c0`) onto `main`.
   - Regenerate LINT's allow-list and CONTRACT-LIST's bare list against R's names. Re-run
     `racket tools/api-backlog.rkt` into `docs/EXTENSION-API-BACKLOG.md`.
   - One sweep with the log gate, the owner's yes, merge. The four rows conflict as adjacent lines: keep both sides.
   - LINT's 10 "no piece" entries get a row of their own. They are `.docx` and Docling reaching `frame`, `picker`,
     the controls, `annotations` and `headings`; `document.rkt` reaching `theme` and `input`; and `index-facts` reaching
     `headings`.
   - Re-read §10's briefs against R's names before starting any of them.
2. **Done:** MOVE (`a2b9382`); BUDGET, SEAMS, BUNDLE and ARGS (`da34520`, above).
3. **Next, after ARGS:** WRAP; Repeat as a small follow-up (§6, question 6); ARGS-SWEEP by R4's list. Focus starts beside
   wave 7 (question 1).
4. **Wave 6's lead (`local_40a7bd23…`, from 2026-12-18, after `local_81b457c7…` retired).** WRAP's brief is in §10,
   read against `f3c5ce5`. It settles what the row left open, as the lead's reading for the piece to confirm before
   code: the trampoline, wraps in their own table, a direct call running the wraps, the raising rules, timing a
   wrap by its own work, identity by `#:name`, and recording unchanged. Its prompt is `wave6-wrap-prompt.md` in the
   notes folder. WRAP ran in `local_99a8fe0a…` (Opus, from `e6d43d7`); the lead agreed its reply on the eight
   points (all confirmed; three gaps settled; `define-module-boundary-contract`, so the caller is blamed).
   - **WRAP is merged (2026-12-18, `b2bbc69`), with the owner's yes** ("Merge WRAP once the sweep passes"). The lead
     reviewed `claude/wave6-wrap-1a1bf5` (`3817c20`) and swept it stacked on `main` `64a0f59` (trial `6be2cfb`):
     **205 of 205** with the log gate; the merged code equals the trial's. **R2 = 15, R3 = 58, R4 = 17.** Its As-built
     note is in its §4 row; hand-over `WRAP-handover.md`.
   - **Not verified:** no one has seen Explain's "Changed by" lines, Show Definition's "Also changed by …" message
     or the Extensions list's "N command change(s)" in the running app (the tests drive a hidden window). The
     wording is the owner's to change.
   - **Correction:** the lead's addition to point 8 said a nested call is "not recent". It is recent today
     (`note-recent!` runs in every `run-command*`); WRAP kept that, and §10 says so.
   - **Next:** Repeat and CONTEXT; ARGS-SWEEP batch 1 beside them (no shared file); batch 2 after WRAP, now
     possible.
   - **Order from here:** Repeat's brief (§10, on `6ac2768`; prompt `wave6-repeat-prompt.md`) keeps it in
     `record-actions.rkt` and leaves `command.rkt` alone, so CONTEXT may run beside it. The second of the two to
     merge sweeps `repeat-test` stacked on the first: Repeat's hooks read the current document, which CONTEXT
     changes during a command. Repeat's reading of "last" was the lead's: the last command that changed the
     document, since motions are commands; F4 everywhere and ⌘Y on the Mac, Windows `Ctrl-y` staying Redo. **The
     owner accepted both** ("Yes", to the parent session's question listing them, 2026-12-18).
   - **Started 2026-12-18, both from `8cbeeff`:** Repeat in `local_5f9e2208…` (Opus) and ARGS-SWEEP batch 1 in
     `local_a90bab33…` (Sonnet). Repeat's branch keeps R4 at 17; batch 1 lowers it on its own branch. Both are
     merged (below).
   - **CONTEXT's brief is in §10 (2026-12-19, on `de583c4`; prompt `wave6-context-prompt.md`).** It runs alone:
     it owns `command.rkt`, `editor.rkt` and `frame.rkt`'s focus paths. ARGS-SWEEP batch 2 needs new options in
     `command.rkt`, so it waits for CONTEXT's merge. The lead's reading of the row (two setters: a command's own
     tab switch carries the command, the frame's focus moves do not) is the lead's, not the owner's words.
   - **ARGS-SWEEP batch 2's brief is in §10 (2026-12-19; prompt `wave6-args-sweep-2-prompt.md`).** Three options
     (`ask-choice #:detail-heading` and `#:rank`, `ask-file #:extensions`) and seven commands, of which `find`
     stays. It starts when CONTEXT merges. It changes two contract lines in `api.rkt`, which wave 7's REGIONS also
     edits: the second of the two to merge resolves them.
   - **ARGS-SWEEP batch 1 is merged (2026-12-18, `dc5a650`), with the owner's yes** ("Merge batch 1 once the sweep
     passes"). The lead reviewed `claude/wave6-args-sweep-1-07f082` (`11733ce`) and swept it stacked on `main`
     `a839b31` (trial `9e43dd2`): **205 of 205** with the log gate; the merged tree equals the trial's. **R4 = 12**,
     R2 = 15, R3 = 58. Converted: New Comment, Go to Page, Remove Folder, Save Search, Add to Toolbar. Left, with
     reasons in the lint's comments and its As-built note: New Folder and Rename in the sidebar (a refresh when the
     palette closes moves the sidebar's target to the open document, so a converted body would act on the wrong
     item; the lead's brief wrongly called New Folder clean), Saved Searches and New from Template (their
     empty-list sentences; the template's title default), Insert Link (asks only in the Formatted view).
     - **Changes a person sees:** Remove Folder's "Status" and Add to Toolbar's "Menu" column headings are gone;
       Save Search asks for the name even after a blank search (it still saves nothing). Not tried in the running
       app.
     - **Options `command.rkt` would need** (for batch 2 or later): `#:rank` and a `.docx` filter (batch 2's), a
       `#:detail-heading` on `ask-choice`, an empty-list sentence, an `#:initial` that reads an earlier answer, and
       the sidebar's target captured when asking starts. Hand-over `ARGS-SWEEP-1-handover.md`.
   - **ARGS-SWEEP in two batches** (the owner said to run batch 1 beside WRAP, 2026-12-18). R4's 17 are 5 in
     `commands.rkt` (`quick-open`, `set-line-endings`, `find`, `goto-line`, `set-language`) and 12 in nine other
     files. WRAP edits three places in `commands.rkt`, so **batch 1** is the 10 of those 12 that need nothing new
     from `command.rkt` (brief in §10): 7 clean conversions and 3 the piece judges. **Batch 2** follows WRAP's
     merge: the 5 in `commands.rkt`, plus `library/folders.rkt`'s `quick-open` (it needs a `#:rank` option) and
     `office.rkt`'s `import-word` (it needs a file-type filter on `ask-file`). Both batches shrink the lint's
     allow-list; the second to merge resolves those adjacent lines.
   - **The lead's tools (from wave 5's lead):** sweeps run in the detached worktree
     `/Users/marc/Documents/GitHub/rackmac-sweep-stage0` (`raco make -j 4` on everything, then
     `racket tools/sweep.rkt --log <dir> tests/*-test.rkt`; a LOG result fails). §4's rows sit on adjacent lines
     and conflict at merge; `resolve-rows.py` in the notes folder resolves a diff3 conflict by keeping each side's
     own row.
   - **Repeat is merged (2026-12-19, `2a89b6e`), with the owner's yes** ("Merge Repeat", in the lead's session;
     the owner had also said "Yes, continue" to the coordinating session, on Enter and Tab staying repeatable as in
     Word). The lead reviewed `claude/wave6-repeat-a83eb0` (`6b3c003`) and swept it stacked on `main` `287f481`
     (trial `2889233`): **206 of 206** with the log gate, the cost test included; the merged tree equals the
     trial's. R2 = 15, R3 = 58, R4 = 12 (batch 1's). The coordinating session (`local_df37695d…`) made the merge
     commit, on the owner's "Merge Repeat here yourself" there; its tree is the swept one. Outside Owns, accepted: `README.md`'s shortcut row.
     **For CONTEXT:** `command.rkt`'s comment on `command-recorder` ("#f unless a recording is on, so the idle cost
     is one variable read") is stale: Record Actions' recorder is now always installed. Hand-over
     `REPEAT-handover.md`.
   - **As-built (2026-12-18, Repeat, branch `claude/wave6-repeat-a83eb0`, `e80b629`; outside the plan's count, so
     no row in §4).** Edit > Repeat (menu order 12, after Redo; F4 on both platforms, ⌘Y on the Mac; Windows
     keeps Ctrl-Y for Redo; help "Run the last command that changed the document again, with the same choices.").
     **The rule:** the last command that changed the document, among those Record Actions would record, with the
     values it was given, run as a step (`replay-step!`): it asks nothing and re-reads the selection. The lead
     agreed to one change from §10's reading: no hooks. `inside-command?` is not exported, and the palette and
     the Keyboard Shortcuts list run the picked command nested in their own bodies, so the top-level hooks would
     never see Bold picked in the palette. Instead `record-actions.rkt`'s recorder is installed once, when the
     module loads (`set-command-recorder!`, already exported), and recording is the session alone (the lead's
     condition a). The recorder notes the current document (weakly) and its `edit-version` before the body. Its
     commit runs only when the outermost command it does not decline returns normally. It appends the step to a
     recording when one is on, and keeps it for Repeat when that document's version moved. So the command
     picked in a dispatcher is the step, a nested command never is, and a cancel or a failure keeps nothing.
     Undo, Redo and Repeat are excluded, so they are never the step, and Repeat's own run makes the command it
     ran the step again, with the document it changed. Repeat dims, and its body says why and changes nothing,
     in four cases: no step yet; that document has had another edit (typing, Undo, a mouse paste); the step's
     command is gone (an extension unloaded); or its `#:when` does not hold now. In another document it applies
     while the first is unchanged. With no document open, no document is noted (the placeholder is not made).
     **Limits:** a command an extension excludes with `exclude-from-recording!` is never repeated, though the
     commands it runs are. Play (#122) is not built. If it is excluded and replays its steps from its body,
     Repeat keeps its last step that changed the document; if not excluded, Repeat runs Play again. Motions,
     Save, a tab switch and the restyle or reparse of every open note do not move `edit-version` (tested), so
     they are never the step. Set Matter writes front matter, so it can be. Whether adding a comment or changing
     a setting moves it was not checked. No title names the command ("Repeat Bold"): menus have no dynamic titles; a
     follow-up. **Cost:** the always-on recorder adds 0.5–0.8 µs to a top-level command (median of 31
     paired rounds; the test allows under 1 µs, condition c; ten runs beside a compile gave up to 0.99 µs,
     so the margin is thin under load). It costs 0.3–0.4 µs on its own; the rest is
     `command.rkt`'s parameterize and commit. `command.rkt` is untouched. Its comment that the recorder "is #f
     unless a recording is on" is now stale (condition e: for CONTEXT's brief). No other code installs a
     recorder (condition b); the cost test removes it and puts back the same one. **Grep (top-level
     `run-command` not from a person):** only `smoke.rkt`'s checks (smoke mode, no edit). The app menu's Quit,
     About and Settings and the context menus are a person's. The rest are inside command bodies. No timer
     or hook runs a command; a person's init file may, at launch. Nothing fixed. **Files:** `record-actions.rkt`;
     `tests/repeat-test.rkt` (new, 21 cases); `tests/menu-snapshot-test.rkt` and `tests/menu-kinds-test.rkt`
     (Repeat in Edit; environmental, as Undo and Redo); `README.md`'s shortcut table, regenerated from
     `cheatsheet.rkt` (one row, which `shortcuts-test` checks). **Swept on the tip, one run: 31 of 31, no LOG:**
     the new test, `record-actions`, `command-args`, `command-wrap`, `matters`, `palette`, every menu, key and
     cheat-sheet test (`menu-kinds`, `menu-registry`, `menu-snapshot`, `context-menu`, `docling-menu`,
     `shortcuts`, `shortcuts-file`, `engine-child-keymap`, `icons`, `vocab`, `no-emacs`, `run-code-only`,
     `toolbar-kinds`, `toolbar`), the other tests that walk every command (`document-surface`,
     `extension-api`, `text-engine-plain-text`), `frame-windows`, `workflow`, `md-format` and the four lints
     plus `command-prompt-lint`. **R2 = 15, R3 = 58, R4 = 17.** **For the lead and the owner:** Enter and Tab
     are commands here (in a note Enter is `table-enter`, which runs Markdown Enter outside a table), and they
     change the document, so Bold, Enter, a new selection and F4 gives a new line, not Bold, and Repeat stays
     lit. That is Word's behaviour (F4 after Enter adds a paragraph); the test pins it. Excluding them is a
     one-line change to `excluded` (which would also keep them out of recordings) or a separate list for
     Repeat. **Not verified by hand:** the Edit menu's entry, F4 and ⌘Y in a real window, and the dim/lit state
     as the menu opens (the tests drive a hidden window and send key events to the dispatcher).
   - **CONTEXT is merged (2026-12-19, `aafdb8c`), by the coordinator on a clean sweep** (the owner's "merge on a
     clean sweep"). Wave 6's second lead (from `local_40a7bd23…`, which retired at 60%) reviewed
     `claude/wave6-context-9b45b4` (`65dd0aa`, five commits) and swept it in the merge train `1963d3d`: `main`
     `9d24342`, then MD-LIB `86b2fc0`, then CONTEXT. **208 of 208** with the log gate. `main`'s code equals the
     train's. **R2 = 15, R3 = 58, R4 = 12**, and nothing in `api.rkt`. Hand-over `CONTEXT-handover.md`; As-built
     in its §4 row; the design in `docs/COMMAND-CONTEXT-DESIGN.md`.
     - **Built:** one setter, not the brief's two. `frame.rkt` installs an `event-dispatch-handler` once, which runs
       every event outside any command (`call-outside-command`); the chrome's 26 hooks step out the same way. A
       box per outermost `run-command` is filled before asking and emptied on exit. `live-context` makes a box
       left in a thread that outlived its command count as none: the lead's review point, with a test.
       `kill-buffer!` moves boxes off a closed tab before `'current-buffer-changed` runs.
     - **Cost** (medians of 31 rounds, under load): `current-buffer` 0.03 µs; a command's context 0.3 µs; an idle
       event 0.0–0.8 µs. `repeat-test`'s recorder case ran 0.61–1.63 µs under load on `main` and on the branch
       alike, so its margin is thin.
     - **Fixed with no edit of their own:** Finder's Open With (`app.rkt`) and a Docling conversion finishing
       (`docling-open.rkt`) no longer land in the wrong tab during another command's dialog.
     - **Follow-ups:** REGIONS, merging after CONTEXT, wraps its `run-key-command` (`buffer.rkt`) in
       `call-with-command-context`, so a queued key runs in the tab that got it (agreed with the waves 7–9 lead,
       with a test). The `.docx` and table key routers (`docx-view.rkt`, `table-view.rkt`) want the same, later.
       Panel and picker callbacks were not traced one by one; they read the focus.
   - **ARGS-SWEEP batch 2** started early (coordinator, 2026-12-19, `local_395c198a…`, Sonnet), from `1963d3d`,
     whose code equals `aafdb8c`. It reports to wave 6's lead.
   - **The live-check list (wave 6; what no test drove in the running app).** The first live-check session's
     prompt is `wave6-live-check-context-prompt.md` in the notes folder. Wave 7's items join the same session, so
     the screen is taken once.
     - WRAP: Explain a Command's "Changed by" lines, Show Definition's "Also changed by …" message, the
       Extensions list's "N command change(s)".
     - Batch 1: its five commands in the palette; Remove Folder's and Add to Toolbar's lost headings (batch 2
       restores them); Save Search asking a name after a blank search.
     - Repeat: F4 (Fn+F4 on a Mac keyboard) and ⌘Y in a real window; the Edit menu's entry and its dim/lit
       state.
     - CONTEXT: a real modal dialog (Go to Line…) with a click on another tab while it is up, and whether macOS
       lets the click through at all; a second window (no command opens one today: `make-main-frame` is called
       only in `app.rkt`); Finder's Open With during a dialog; whether macOS paints go through the dispatcher;
       Settings' "Customize with Code" button, now a top-level command.
   - **The first live check ran (2026-12-19, `local_dfcb1cb9…`, on `main` `5f43ed6`; report
     `live-check-w6-w7-result.md` in the notes folder).**
     - **CONTEXT passes.** With Go to Line's modal dialog up in `a.py`, macOS does not deliver a click on the
       window's tab strip, and the caret went to line 12 of `a.py`. A person cannot open a second window (no File >
       New Window). Open With during a dialog was skipped.
     - **Not a bug:** "no line and column in a code tab". The `.py` tab showed "Plain Text", a prose Language,
       which hides Ln/Col by design (#339). It opened as Plain Text most likely because the main checkout's compiled
       files were stale: `raco make main.rkt` does not compile `rackmac/app.rkt` or the extensions, and `tags.rkt`
       showed "instantiate-linklet: mismatch". **Before the next live check, compile the main checkout with the
       sweep's full `raco make` line.**
     - **For REGIONS (sent to its lead):** F4 after Tab in a list, then in another tab, inserted a tab character
       there (that tab was Plain Text; possibly Word's behaviour); Indent and Outdent List Item looked lit in the
       palette outside a list. Passed: Tab and Shift+Tab nest and un-nest; Command-click opens a link.
     - **MD-LIB:** Set Matter works. Show Matters was inconclusive (the scratch note was unsaved and outside the
       Library).
     - **Still to run:** Python loaded in a code tab; Repeat's menu entry and ⌘Y; WRAP's Explain a Command; batch
       1's commands; hover; the key's-tab check; Matters on a saved Library note; Open With during a dialog.
   - **ARGS-SWEEP batch 2 moved to lead w7c** (`local_1bc44f13…`, 2026-12-19). Its train `0e93076` (REGIONS'
     train plus batch 2 `d34108d`) swept 209 of 210: `workflow-test`'s mouse-drag case ("xy-of: no pixel of the
     engine's view is over position 6") fails every run with batch 2 and passes without it. Its worker is fixing
     it. Hand-over `wave6-lead-2-handover.md`.
   - **Follow-ups worth issues** (from the first lead's hand-over): a "Repeat Bold" title (menus have no dynamic
     titles); `DESIGN.md` still promises `define-advisable` with before, after and around (lines 159 and 391; for
     DOCS and question 8); the sidebar's target does not survive a refresh, which keeps New Folder and Rename on
     R4's list.

**Wave 7 and 8's lead (started by `local_df37695d…`, from 2026-12-19, on `da839df`).** The order, each
piece's owned files and the changes to REGIONS' and MD-LIB's rows are in `lead-w7-order.md` in the notes folder; the
briefs go in §10 as each design note is answered.
- **The owner's answers (2026-12-19, §6):** question 2 yes, question 7 up to 50 ms, scope "Everything, after
  Markdown" (a wave 9 after INVENTORY), merges by the coordinator on a clean stacked sweep. Questions 3 and 8 open.
- **Running:** REGIONS (`local_cb833dd9…`, Opus) and MD-LIB (`local_171e47ac…`, Sonnet), each writing its design
  note; INVENTORY's prompt is `wave7-inventory-prompt.md` (Sonnet, read-only).
- **Order:** REGIONS and MD-LIB now; TEXT-API (split out of VIEW-API: the public text model and
  `state-source-view?`) after MD-LIB; VIEW-API after REGIONS (it edits `view.rkt`, so never beside CURSORS);
  CURSORS after REGIONS, before or after VIEW-API; MD-1 after VIEW-API, TEXT-API and MD-LIB; MD-2 and MD-3 after
  MD-1; H5 after VIEW-API and ARGS-SWEEP batch 2 (`office.rkt`), not beside MD-2 (`md-toolbar.rkt`); VERSIONS if
  question 3 is yes; CONTRACTS last; DOCS after question 8. Then wave 9 from INVENTORY.
- **Row corrections (read on `da839df`):** REGIONS replaces three single slots (`view.rkt:138-155`: context,
  Command-click, hover), set in `ui/context-menu.rkt`, `md-engine-inline.rkt` and `md-engine-folds.rkt`. Enter also
  does Formatted headings and quotes and reaches the list commands through `table-enter` by name, so the proof is
  Tab's and Shift+Tab's four fall-throughs (REGIONS' revised note `5858b39` and its brief in §10; its first
  version's pass-down rule was dropped). MD-LIB stays out of `md-engine-inline.rkt` (REGIONS is in it). MD-2
  and MD-3 share an edge (MD-2's modules read `markdown-view` from MD-3's `md-view.rkt`), settled before MD-1's
  brief. BACKLOG on `da839df`: **R1 = 53** (Markdown 18: HM2's `md-engine-edit`).
- **Issues folded:** #571 and #435 into REGIONS; #407 into VIEW-API for unload and reload only (#155 keeps
  disable); #591 into MD-3. #584 looks fixed by `fcd6dac` and is still open (INVENTORY checks). #406 removes the
  `current-buffer` spelling, against §7's "names stay": put to the owner before CONTRACTS carries it.
- **Live-check list (wave 7–8):** none yet.
- **Status (waves 7–9 lead, successor of `local_ded035c3…`, 2026-12-19 08:05):**
  - **Merged:** MD-LIB (`ee6fa29`, trial `f7ab39b`, 207 of 207; R1 53 → 51); REGIONS (`5f43ed6`, train `b67c875` =
    CONTEXT then REGIONS, 210 of 210; closes #571, #435). R2 15, R3 58, R4 12.
  - **Built, in the next train** (with `--jobs 3`, SWEEP-FAST's proof): TEXT-API (`3d0bd36`; `rackmac/text-api`, 85
    names, three hot readers bare by name; `text-engine/note-view.rkt` holds Formatted/Source), SWEEP-FAST +
    KEYSTROKE-AB (`13b504e`; baseline in `docs/pieces/KEYSTROKE-AB.md`), FIX-FM (a note starting with an unclosed
    `---` could not show Formatted; running). SEND-SURVEY done (§4 wave 9).
  - **Running:** VIEW-API-A (`local_e83e52d0…`, note `0290099` answered: six questions, §8), cut from `b67c875`;
    wave 6's batch 2 sweeps its train `0e93076` on top of REGIONS.
  - **Prompts ready, in order:** SERVICES (after TEXT-API, may cut from `3d0bd36`), EXT-LOADER (after SERVICES),
    MD-1 (cut from VIEW-API-A; one train with it), CURSORS (after VIEW-API-A). Briefs still to write: VIEW-API-B,
    STYLE-WORDS, MD-3a/b/c, MD-2 with ENGINE-LANGUAGE-lite, then wave 9's (hard-parts §3.6, §3.7).
  - **Live-check list (wave 7):** Tab and Shift+Tab in and out of lists, and F4 after them (in a list, a table, a
    code tab); Command-click a link; hover over links and fold triangles; Indent/Outdent List Item dimmed outside a
    list; Matters reading and setting `matter:`; a key pressed in one note with focus moved to another.

- **Status (lead w7c, 2026-12-19): FREEZE.** The owner: "yes, freeze new work and start the Fable reassessment". A
  fresh Fable session redraws the plan for a fast path (big moves by feature, no shims, no backwards compatibility).
  Until its plan is in:
  - **On hold, no prompts sent:** MD-1, VIEW-API-B, MD-2, MD-3a/b/c, MULTI-REPARSE, CONTRACTS (briefs in §10 stay as
    written: VIEW-API-B, MD-2 and MD-3a with Fable's first review folded, `a212a57`). No design answer that commits
    architecture direction.
  - **Paused at their current commits (Fable decides what to keep):** EXT-LOADER (after its bundle-fix branch),
    CURSORS slice 1 (note answered, `7cfc412`), STYLE-WORDS (after its #591 commit), ENGINE-LANGUAGE-lite, TWINS.
    VIEW-API-A is built (`e885d15`, unmerged: it merges only with its first user).
  - **Stability only, in this order:** the outgoing lead's train `e7b0b9a` (TEXT-API, SWEEP-FAST, FIX-FM,
    SERVICES); then one bug-fix train: the bundle fix (`claude/fix-bundle-extensions`: Rackmac.app loads no
    extension since MD-LIB), FIX-LIVE-1 (the palette dims what does not apply; `raco make main.rkt` builds the app),
    fix-keys-ci (#569, #574, the .docx and table key routers, the shortcuts dialog), fix-docling (#578, #579),
    fix-525-540, STYLE-WORDS' #591 commit alone, ARGS-SWEEP batch 2 with its workflow-test fix and #548, and
    #589+#590 if Fable clears it. Every train: full sweep `--jobs 3` and `build-mac-app --smoke`.
  - **Then one live check on the stable `main`** (wave 6's and 7's open items: Repeat's menu entry and ⌘Y, Explain
    a Command, batch 1's commands, hover, the key's-tab check, Matters on a saved note, the palette's dimming in a
    code tab of a real Language, the ⇧⌘P chord not typing into the note).
  - **Live-check triage (first pass):** F4 inserting an indent in `a.py` and no line/column there are right (`.py`
    is Plain Text: Rackmac has no Python Language); the palette's dimming and the stale `raco make` are FIX-LIVE-1.

## 10. The briefs for wave 5 and wave 6 (written 2026-12-18: wave 5's and ARGS's before R, WRAP's on `f3c5ce5`, Repeat's on `6ac2768`, CONTEXT's on `de583c4`, ARGS-SWEEP batch 2's on `da839df`)

**For every piece.** File names and line numbers here are as of `ce131c9`, before U and R (MOVE's re-checked on `bfa17ca`, after both: its seven files, its two callbacks, `api.rkt`'s require and its 13 lint entries are as written). Re-read every file
named after R merges, and grep, never trust a count below. Start from `main` in your own worktree. Read §1, your row
in §4, and PLAN-2026-12-13's "The briefs" (its line-90 section and the wave 3 paragraph after its Wave 3 table). Those
mean:
- Compile everything first: `raco make -j 4 rackmac/*.rkt rackmac/*/*.rkt rackmac/*/*/*.rkt tools/*.rkt tests/*.rkt`.
- Run **only** the test files your piece touches or that exercise its files, one way:
  `racket tools/sweep.rkt --log <a folder of your own> <files>`. A LOG result is a failure. Never run the full sweep.
- Ask the lead before editing a file outside your row's Owns.
- Before you hand back, write an As-built note in your row of §4.
- Leave `<piece>-handover.md` in the lead's notes folder: branch, commits, the tests you ran and their results, what
  you did not do.
- Do not merge, push or delete branches.
Owner's standing rules that touch these pieces:
- No Emacs names, keys or presets in anything a person sees.
- Modern macOS, Windows and Office shortcuts.
- Own controls drawn with `racket/draw`.
- macOS-only calls only in the modules `tests/platform-lint-test.rkt` lists.
- Releases stay v0.x.

- **MOVE (M, Sonnet; alone apart from HM2, which shares only `document.rkt`'s require block with it: §4's Needs).** Format code leaves the engine's directory by
  a script, with no change in behaviour.
  - **Read first:**
    - LINT's `tools/layers.rkt`: `layer-of`, the formats pattern, `engine-format-rx`.
    - The allow-list in `tests/layer-lint-test.rkt`.
    - R's renaming script in `tools/`, as the model for yours.
    - The three upward requires: `text-engine/document.rkt`'s `message` (its three calls), `md-engine-inline.rkt`'s
      `all-buffers` (one call) and `docling-kinds.rkt`'s `current-buffer`.
  - **Do:**
    - Write `tools/move-formats.rkt`. It `git mv`s each file to the target in the row. It rewrites every relative
      require that names a moved file, across `rackmac/`, `ext/`, `tests/` and `tools/`, `api.rkt` included. It also
      rewrites the moved files' own requires of their old neighbours (`structure.rkt`, `view-kinds.rkt`,
      `document.rkt`, `engine-extensions.rkt` …). Running it a second time changes nothing.
    - Delete the moved files' stale `compiled/` entries.
    - Add `code/` to the formats pattern in `tools/layers.rkt`. The new places are then formats, which may require
      the engine.
    - Make `message` and `all-buffers` callbacks the engine holds, set once by the app (where `editor.rkt` is
      instantiated). Their defaults must do something sensible with no app: log the message, and an empty list.
    - Make `docling-kinds` take the tab from its caller.
    - Delete the 13 MOVE entries from LINT's allow-list. The lint fails on any entry whose violation is gone.
  - **Not:**
    - No renames beyond the move.
    - Do not touch the `md-engine-*` files beyond the one callback.
    - No clean-ups on the way.
  - **Done when:** the row's checks pass. Also `racket tools/move-formats.rkt` run again reports nothing to do,
    and every test file that names a moved module passes. Before R there were about 40 of them: grep for the old
    file names.
- **BUNDLE (S, Opus; after MOVE, beside BUDGET and ARGS).** The boundary check works inside `Rackmac.app`.
  - **Read first:**
    - `tools/build-mac-app.rkt`'s header: it builds, and with `--smoke` runs the app headless.
    - `rackmac/smoke.rkt`.
    - `eval.rkt`'s "restricting what extensions may require", lines 150 to 240. In the bundle, `here` is `#f`, the
      lists are empty, and every module passes.
    - PLATFORM §9.2 M9.
    - The boundary case in `tests/lang-test.rkt`.
  - **Do:**
    - Build in the background with `--work` inside your worktree, never in the shared checkout's `dist/`:
      `racket tools/build-mac-app.rkt --work <worktree>/dist/build --smoke`.
    - Add smoke checks: Matters and Tags are in `loaded-extensions`, and an `ext/`-style file that requires
      `rackmac/editor` is refused.
    - Find how resolved module names look inside the bundle: the names `raco exe` embeds. Make the check compare
      by those names there, with the same error text as in a checkout. One code path for both is better than two.
  - **Not:** no signing or notarizing (#20), and no change to what is embedded beyond what the check needs.
  - **If a bundle cannot be built in the session:** write the design (what the names are, how the check would
    read them) in the build note, and stop.
- **BUDGET (S, Sonnet; after MOVE, beside BUNDLE and ARGS).** A slow hook function is named by its extension.
  - **Read first:**
    - `hook.rkt` (27 lines).
    - `ext-transactions.rkt`'s reporting section: the reporter, the budget (4 ms), the report interval and the
      once-per-interval throttle.
    - `owner.rkt`'s `current-extension` and `extension-name`.
    - Where `buffer-api.rkt` sets the reporter to send to the Activity log.
  - **Do:**
    - Move the reporter, budget and throttle into a new module headed "Pure (no GUI)" in `rackmac/`.
      `ext-transactions.rkt` re-exports what its callers use, so no caller changes.
    - In `add-hook!`, keep `(current-extension)` with each function.
    - `run-hook` times each function that belongs to an extension and reports one over budget, once per
      extension, hook and interval. Built-in hook functions are not timed.
    - Say in the module's header that WRAP and VIEW-API call the same reporter.
    - Write a new test. A test extension's `after-save` function sleeps 50 ms: it is named once over two saves. For
      the overhead, time `run-hook` over many cheap functions against a plain loop with the same error handler,
      take the median of many rounds, and allow under 1 µs a function.
  - **Not:** no limit is enforced and nothing is stopped; filters and listeners behave as today.
  - **Tests:** the new one, every test file that calls `run-hook` or `add-hook!`, the `extension-transactions`
    and `launch-extensions` tests.
- **ARGS (L, Opus; after MOVE, beside BUNDLE and BUDGET).** Commands take declared arguments. The owner's answers:
  - Prompts live in the palette's own field ("Go to Line: "), one argument after another, and Escape cancels the
    whole command (question 5).
  - Repeat comes after ARGS (question 6). Build no Repeat command.
  The lead's reading, not the owner's words, for the design note to confirm or change: a command run from a key, a
  menu or the toolbar opens the palette in that prompt state; and ARGS keeps the last command run and its values,
  so Repeat needs nothing more from it.

  **Read first:**
  - `command.rkt`: `define-command`'s expansion at lines 91 to 131, `run-command` at lines 161 to 170, and the
    recorder hand-off.
  - `record-actions.rkt`'s step format. Saved recordings (#123) are `write`n to a settings file, so the old
    `'name` and `(extend-selection name)` steps must still read.
  - `picker.rkt` and `ui/palette.rkt`.
  - `ext/matters.rkt`'s `current-matter-prompt`, which uses `pick`, then the GUI's `get-text-from-user` for a new
    name.
  - PLATFORM §9.2 M4.
  - DESIGN.md §5.1, which promised argument specs.

  **Do:**
  - **Design note first.** Write a short `docs/COMMAND-ARGS-DESIGN.md` and send it to the lead before the code.
    It covers:
    - the spec forms: `ask-text`, `ask-number`, `ask-choice` with `#:allow-new?`, `ask-file`, `ask-note`,
      `the-selection`;
    - how cancel unwinds: nothing runs and nothing is recorded;
    - what `#:when` sees: no arguments, since it runs before any are asked for;
    - how `(run-command 'name v …)` fills values given and asks for the rest;
    - the new recording step, `(list 'run name v …)`, `write`-able, where `the-selection` is re-read at replay and
      not stored;
    - `current-answers`, the parameter tests answer through.
  - **Then build it.** `define-command` with arguments binds a function of those arguments, so a direct call
    `(go-to-line 12)` works, and nullary commands expand as today. Help and the palette show "asks for: a line
    number" from the spec.
  - **Exports.** `api.rkt` exports the specs, `run-command` with values, and `current-answers`, under contracts:
    CONTRACT-LIST must not grow.
  - **Matters.** Set Matter becomes
    `(define-command (set-matter [name (ask-choice "Matter" … #:allow-new? #t)]) …)`. It loses
    `current-matter-prompt` and its `racket/gui/base` import, and its test answers through `current-answers`.
  - **R4.** Write `tests/command-prompt-lint-test.rkt`. It counts the calls of `pick`, `get-text-from-user`,
    `get-file` and `get-choices-from-user` that sit inside a `define-command` body, in `rackmac/` and `ext/`. It
    prints R4 and the list, and allows only today's list, which may only shrink. That list is ARGS-SWEEP's work.

  **Not:**
  - No Repeat command.
  - No conversions beyond Set Matter (ARGS-SWEEP's).
  - No wraps (WRAP's).
  - No prefix or count arguments (§7).

  **Tests:**
  - the two new ones;
  - every test file that defines or runs commands (grep `define-command` and `run-command` under `tests/`);
  - the Record Actions, palette, picker and Matters tests;
  - `extension-api`;
  - CONTRACT-LIST.

- **WRAP (M, Opus; after ARGS, alone in `command.rkt`; written 2026-12-18 by wave 6's lead on `f3c5ce5`).**
  Redefinition reaches direct callers, and an extension can wrap one named command, reversibly and visibly.
  - **Read first:**
    - `command.rkt` as ARGS left it: `define-command`'s expansion, which today defines `name` and registers that
      same function (grep `(define (name arg ...) body ...)`); `register-command!` and its undo, which restores the
      old `command` struct whole; `run-command`, `run-command*` and `fill-arguments`.
    - `docs/COMMAND-ARGS-DESIGN.md` §4 (the order inside `run-command`, cancel as a non-`exn` raise,
      `inside-command?`) and §6 (what a recording stores).
    - `hook.rkt`: how a failing function is reported and skipped, and how an extension's function is timed.
    - `extension-budget.rkt`: `report-extension-problem!`, the 4 ms budget, the throttle. Its header already says
      WRAP calls it.
    - `owner.rkt`: `current-extension`, `register-undo!`.
    - `definition-site.rkt`'s `define-site-alias`, and `api.rkt`'s `bind-key!`, which is exported that way.
    - `show-definition.rkt`, and in `commands.rkt`: `command-description` (Explain a Command),
      `show-command-definition`, and the Extensions list's "registered:" line (grep `extension-counts`).
    - `eval.rkt`'s `eval-string` (live eval) and `load-extension!`, which the test drives.
  - **The lead's reading, for you to confirm or change before code.** Send the lead a short reply on these eight
    points, not a design doc, and wait for the answer:
    1. **Trampoline.** `define-command` defines the body under a fresh name and registers *that*. It binds `name` to
       a function of the same arguments that runs the registry's current entry for `'name`. When the registry has
       no entry (its extension unloaded), it runs its own body. Registering `name` itself would call itself forever.
    2. **Wraps live in their own table**, keyed by command name, never in the `command` struct. So a wrap survives
       a redefinition and an unload of the redefining extension, and may name a command that is not defined yet:
       extensions load in no promised order. It applies once the command exists.
    3. **A direct call runs the wraps too.** A wrap on Save must hold when another command calls `(save)` from its
       body. That is the hole (1) closes for redefinition. A direct call still runs no hooks and records nothing, and
       is not recent. `run-command*` and the trampoline call the same composed function, kept up to date when a wrap
       is added or removed, and when the command is registered or its undo restores the old one, so the two paths
       cannot drift.
    4. **Order.** Higher `#:priority` is outermost. At equal priority, the wrap added last is outermost. A wrap is
       `(lambda (next . args) …)`: it gets every filled argument, `the-selection`'s included, and may call `next` with
       other ones, which are not re-checked against the specs, as a direct call's are not. It may also not call `next`
       at all, which is how a wrap stops a command.
    5. **A raising wrap**, an `exn:fail` from the wrap's own code, is reported with its extension and command, the
       way a failing filter is (`report-extension-problem!`, kind `'error`; `report-error!` for a built-in's), and
       is skipped:
       - raised before it called `next`: the rest of the chain runs with the original arguments, so the body
         runs once;
       - raised after `next` returned: `next`'s result is the result, and the body is not run again;
       - raised by the body or an inner wrap, inside `next`: it passes through untouched, even if the wrap catches
         and re-raises it, and the wrap is not blamed. The command fails as it does today;
       - a cancel (`command-cancelled`, not an `exn`) passes through every wrap. The handlers catch `exn:fail?`
         only.
    6. **Budget.** A wrap of an extension is timed by its own work: its time minus the time inside `next`. One over
       the budget is named through `report-extension-problem!`, kind `'slow`, item `"wrap <command>"`, once per
       extension, command and interval. A built-in's wrap is not timed. `extension-budget.rkt` needs no change.
    7. **Identity and live eval.** A wrap is known by its command, its extension and an optional `#:name` symbol.
       Wrapping again with the same three replaces the old wrap in place. That is how re-evaluating a wrap in live
       eval replaces it rather than adding a second: there, as far as the lead read `eval-string`, no extension is
       loading and `register-undo!` does nothing (confirm).
       With no `#:name` it is known by its procedure (`eq?`), as hooks are. A live-eval wrap stays until Rackmac
       quits or the same wrap is given again. `api.rkt`'s comment says so. No `unwrap-command!`.
    8. **Recording** is unchanged. The step stores the asked values as `fill-arguments` gave them, not what a wrap
       passed to `next`. A replay runs the wraps again. This goes in the As-built note's limits.
       - **Where wraps run in `run-command*`:** inside the body, under `inside-command?` and, when recording,
         `inside-recorded-command?`. So asking and `before-command` come before any wrap; a wrap's own
         `run-command` calls are nested ones, not recorded, as a body's are today. (Corrected after WRAP's
         report: a nested call *is* noted as recent today, by `note-recent!` in every `run-command*`, and the outer
         command still ends as "last run"; a wrap's nested call is treated exactly as a body's, and WRAP changed
         nothing there); and a cancel a wrap
         raises (or lets through) is a nested cancel, after which the outermost `run-command` still runs
         `after-command`.
  - **Do:**
    - The trampoline, in `define-command`'s expansion. A nullary command still expands to a nullary function.
    - `wrap-command!` in `command.rkt` (still pure): `(wrap-command!* name proc #:priority #:name #:site)`, the
      table, the composed function per command, `register-undo! 'wrap` removing exactly that wrap, and a reader for
      help, `(command-wraps name)`, giving each wrap's extension name (or `#f`), priority and site, outermost
      first.
    - `api.rkt`: one export, `wrap-command!`, a `define-site-alias` macro as `bind-key!` is, so a call records its
      file and line. **Unlike `bind-key!*`, which is a bare function, the function behind it has a contract:** define
      it in `api.rkt` with `define/contract` (name a symbol, the wrap a procedure, `#:priority` a real,
      `#:name` a symbol or `#f`). CONTRACT-LIST counts any macro as a macro, so R3 stays 58 either way; check that
      its test still passes and what it prints under "macros". A comment shows the shape:
      `(lambda (next . args) (apply next args))`.
    - **What a person sees**, in plain words with no "wrap" or "advice" (the owner may reword it):
      - Explain a Command gains one line per wrap, outermost first: `Changed by Deadlines (ext/deadlines.rkt, line
        12)`, or `Changed by live code` for one with no extension.
      - Show Definition of a Command opens the command's own definition, as today. When the command has wraps, the
        echo line adds "Also changed by Deadlines (ext/deadlines.rkt, line 12); Explain a Command lists every
        change." It opens no prompt of its own, so R4 stays 17.
      - The Extensions list's "registered:" line counts wraps as "~a command change(s)", when it has any.
    - **Before you hand back**, list every command name defined by `define-command` in two modules (on `f3c5ce5`:
      `quick-open` in `commands.rkt` and `library/folders.rkt`; `insert-date` in `commands.rkt` and
      `insert-date.rkt`). Grep each name's direct callers. After the trampoline, a direct call runs whichever
      definition registered last. Say what you found in the As-built note. On `f3c5ce5` neither has a direct caller
      in `rackmac/` or `tests/`: the tests reach both by name (`run-command`, `find-command`), which already gives the
      last registered.
    - Write `tests/command-wrap-test.rkt` (new), with no GUI where it can:
      - a command redefined through `eval-string` changes what a direct caller in the test module runs. An
        extension's redefinition, unloaded, gives the first body back to that caller;
      - a wrap from a loaded extension runs on `run-command` and on a direct call; after unload it is gone, and a
        second extension's wrap on the same command stays, in its place;
      - order by priority, and by the order added at equal priority; a wrap that does not call `next` stops the
        command; a wrap that changes the arguments;
      - the four raising cases of point 5;
      - a wrap added before its command is defined applies once the command is;
      - re-wrapping with the same `#:name` replaces the wrap;
      - BUDGET: an extension's wrap that sleeps 50 ms is named once over two runs; a fast wrap around a body that
        sleeps 50 ms is not named; a built-in's slow wrap is not named;
      - Explain's lines, Show Definition's echo line, and the Extensions list's count;
      - the cost: a direct call of a command with no wraps costs under 1 µs more than calling its body, as the
        median of many rounds (BUDGET's method), never one run;
      - a command with arguments (ARGS): a wrap sees the filled values, and a recorded step replays through the
        wrap.
  - **Not:**
    - Nothing but commands can be wrapped. No `define-advisable`, no before or after kinds: a wrap is one shape.
    - No `unwrap-command!` and no Repeat (§6, question 6, comes after you).
    - No CONTEXT (`current-buffer` stays as it is).
    - No argument conversions (ARGS-SWEEP's).
    - No change to `#:when`, hooks or Record Actions' step format.
    - Outside `commands.rkt`'s three places above, no edits to it: ARGS-SWEEP converts five of its commands next.
  - **Owns:** `command.rkt`; `api.rkt` (the one export and its comment); `show-definition.rkt`; `commands.rkt`
    (`command-description`, `show-command-definition`'s body and the Extensions list's line only);
    `tests/command-wrap-test.rkt` (new).
  - **Tests:**
    - the new one;
    - `tests/command-args-test.rkt` and `tests/command-prompt-lint-test.rkt`;
    - every test file that defines or runs a command (grep `define-command`, `run-command` and `register-command!`
      under `tests/`);
    - `show-definition`, `definition-site`, `extension-api`, `launch-extensions`, `hook-budget`,
      `extension-transactions`, the Record Actions and palette tests;
    - the four lints: `layer-lint`, `api-contract-lint`, `textpct-lint`, `platform-lint`.
  - **Done when:**
    - the row's four checks pass: live-eval redefinition reaches a direct caller; an extension's wrap is gone after
      unload; a raising wrap leaves the command working; a slow wrap is named;
    - every command test passes unchanged;
    - R2 stays 15, R3 stays 58 and R4 stays 17;
    - the As-built note in WRAP's row of §4 says what each of the eight points became.

- **ARGS-SWEEP, batch 1 (M, Sonnet; beside WRAP; written 2026-12-18 by wave 6's lead on `7d48df5`).** Commands
  outside `commands.rkt` that open a prompt from their body move to argument specs. The batch is 10 of R4's 17. The
  other two outside `commands.rkt` go to batch 2 with its five, because each needs a new option in `command.rkt`,
  which WRAP owns now.
  - **Read first:**
    - `docs/COMMAND-ARGS-DESIGN.md` §2 (the six spec forms, their options, thunks for what changes over time,
      which values a choice may give), §4 (`#:when` sees no arguments; asking comes before the body) and §7
      (`current-answers`, `call-with-answers`).
    - `rackmac/ext/matters.rkt`'s Set Matter and New Note for Matter, and `tests/matters-test.rkt`: the one
      conversion already done, and how its test answers.
    - `tests/command-prompt-lint-test.rkt`: run it to see each command's path to its prompt.
    - Each command below, its prompt helper or prompt parameter, and that command's tests.
  - **The batch, by the lead's reading on `7d48df5`:**
    - **Clean conversions (7):**
      - `annotation-panel.rkt` `new-comment`: `(ask-text "Comment")`. Today a blank answer does nothing; keep that.
      - `lang-docling.rkt` `docling-go-to-page`: `(ask-number "Page" #:min 1 #:describe "a page number")`.
      - `library/folders.rkt` `remove-library-folder`: `ask-choice` over the folders, label, status and path
        string as `pick-folder-to-remove` builds them.
      - `library/sidebar.rkt` `new-library-folder`: `(ask-text "Name" #:initial <thunk>)`, the thunk giving today's
        unique "New Folder" name.
      - `library/sidebar.rkt` `rename-library-item`: `(ask-text "New name" #:initial <thunk>)`. **Check first** that
        the sidebar's target survives the palette opening and closing: the body reads `target-kind` "now",
        because a refresh clears it. If the target is gone by the time the body runs, it stays on the list, with
        that reason.
      - `saved-searches.rkt` `save-search`: two `ask-text` arguments, the search and then its name, in today's order.
        The example ("#smith TODO or due:week") goes in `#:describe` or the prompt.
      - `toolbar-file.rkt` `add-to-toolbar`: `ask-choice` over the titled commands, values their names (symbols).
    - **Your judgement, then convert or name (3).** Convert each only if nothing a person sees is lost.
      Otherwise leave it on the list with its reason:
      - `saved-searches.rkt` `saved-searches`: the saved search is an argument (`ask-choice`, values the search's
        name as a string, the struct looked up after). Its second list is the search's results, which is not an
        argument and may stay a `pick`. Today an empty list says "No saved searches yet. Choose Save Search… to add
        one"; with a spec it would say "Nothing to choose from".
      - `templates.rkt` `new-from-template`: the same empty-list sentence ("No templates yet…"). The title it then
        asks for (`ask-template-title`, also used by File > New from Template) defaults to the chosen template's
        name, which a spec cannot see.
      - `md-format.rkt` `insert-link`: it asks only in the Formatted view, and offers the current link's address.
        A declared argument would be asked in every view.
    - **Batch 2, not yours:** `library/folders.rkt` `quick-open` (its `pick` takes `#:rank`, and it falls back to
      `commands.rkt`'s Quick Open) and `office.rkt` `import-word` (`ask-file` has no `.docx` filter). Both need a new
      option in `command.rkt` after WRAP.
  - **Do:**
    - Convert each command with a declared argument. The body takes the value and asks nothing. Keep every check
      and message the body has (a blank name, "There is already something named…", the sanitizing).
    - **Drop a prompt parameter when its last user is converted:** `docling-page-prompt`, `pick-folder-to-remove`,
      `ask-library-name`, `ask-new-search`, `ask-toolbar-command`, and `ask-comment-text` if nothing else reads it
      (`ask-reply-text` and `ask-edit-text` stay). Their tests answer through `call-with-answers` instead, as
      `matters-test` does.
    - Each converted command gets a test case that answers it, and one that answers `#f` (Escape): nothing runs.
      Where the old test checked a blank or wrong answer, check it again; a wrong number is now refused by the spec.
    - `tests/command-prompt-lint-test.rkt`: take each converted command off the allow-list. Give every entry left a
      one-line comment, either "batch 2: needs <the option>" or the reason it stays.
  - **Not:**
    - No edit to `command.rkt`, `picker.rkt`, `ui/palette.rkt`, `api.rkt`, `record-actions.rkt` or `commands.rkt`
      (WRAP's, or batch 2's).
    - If a conversion needs a spec option that does not exist, it goes to batch 2: say which option.
    - No other clean-ups in these files. No change to `#:when`, titles, keys or menus.
    - What a person sees changes in one way only: a native text dialog or a `pick` becomes the palette's own field
      (the owner's question 5). Every sentence a person read before is still there.
  - **Owns:** the ten commands and their prompt helpers or parameters, in `annotation-panel.rkt`,
    `lang-docling.rkt`, `library/folders.rkt` (Remove Folder only), `library/sidebar.rkt`, `saved-searches.rkt`,
    `templates.rkt`, `md-format.rkt` and `toolbar-file.rkt`; their tests' answers; the lint's allow-list.
  - **Tests:**
    - every test that runs one of the ten or names a dropped parameter: `annotation-panel`, `docx-comments-edit`,
      `docling-reading`, `lib-folders`, `lib-sidebar`, `saved-searches`, `templates`, `lib-start-screen`,
      `md-format`, `toolbar-layout` (grep again);
    - `command-args`, `command-prompt-lint`, `menu-kinds`, `palette`, `matters`;
    - the four lints: `layer-lint`, `api-contract-lint`, `textpct-lint`, `platform-lint`.
  - **Done when:**
    - R4 falls from 17 to at most 10: the seven clean ones off the list, or each one left named with its reason;
    - every entry left on the list has its comment;
    - the tests above pass, with no LOG;
    - R2 stays 15 and R3 stays 58;
    - the As-built note in ARGS-SWEEP's row of §4 lists what was converted, what stays and why, and batch 2's list
      with the option each needs.
- **Repeat (S, Opus; after WRAP; outside this plan's count, §6 question 6; written 2026-12-18 by wave 6's lead on
  `6ac2768`).** Edit > Repeat (F4, and ⌘Y on the Mac) runs the last command that changed the document again, with
  the values it was given, and asks nothing.
  - **Read first:**
    - `command.rkt`: `note-recent!` and `last-command-run` (a step's shape, set for every `run-command*`, nested
      ones too, so the outer command is last), `run-command*`'s order (asking, `before-command`, the body under
      `inside-command?`, `note-recent!`, `after-command`), and the cancel path, which runs `after-command` with no
      `note-recent!`.
    - `record-actions.rkt` whole: the step shapes, `replay-step!` (asks nothing, re-reads the selection), the
      `excluded` list and how the recorder declines a command so the commands it runs are recorded instead.
    - `input.rkt`'s `dispatch-key-event`: a key runs its command only when `command-enabled?` (#398); Shift runs a
      motion under `extending-selection?`; a key bound to nothing is typed by the view, not by a command.
    - `document.rkt`'s required methods: `edit-version` "changes with every edit", on every kind of document.
    - `commands.rkt`'s Undo and Redo (Edit, menu orders 10 and 11; Redo is `Ctrl-y` on Windows) and the motions
      Word Right, Line Start and Line End, which are commands.
    - `docs/COMMAND-ARGS-DESIGN.md` §6 (what a step stores).
  - **The lead's reading, for you to confirm or change before code.** The owner's answer to question 6 says "run
    the last command again with the same arguments". The lead reads "last" as "last that changed the document",
    because motions are commands here: Bold, then Shift-Option-Right to select the next phrase, then F4 must give
    Bold, not a longer selection. Send the lead a short reply on these points and wait for the answer:
    1. **What counts.** A command run at the top level (not inside another command) that moved the current
       document's `edit-version`. In `before-command` at the top level, note the current document and its version;
       in `after-command` at the top level, if the hook's name is the command noted, the same document's version
       moved, and the name is not Repeat, Undo or Redo, keep `(last-command-run)` as the step to repeat. Confirm
       how a hook tells the top level (`inside-command?` should be `#f` in both hooks there; check it) and that an
       inner command's hooks do not move the mark.
    2. **A cancel.** `after-command` also runs after a cancel, with no `note-recent!`, so `last-command-run` is still
       the command before. Keep the step only when it names the hook's command.
    3. **Until something else edits.** Repeat applies while the document it changed has had no other edit: keep
       that document and its version after the command. Typing, Undo, or a paste with the mouse move the version,
       and Repeat dims. (Word would repeat the typing; typing is not a command here.) In another document Repeat
       still applies, while the first document is unchanged. After Repeat runs, keep the document's new version.
    4. **Enabled.** `run-command` does not check `#:when`. Repeat's `#:when` and its body both check: a step is
       kept; its command is still registered (its extension may have unloaded); and `command-enabled?` holds for it
       now (a read-only document, say). When the body cannot repeat, it says why in a message and changes nothing.
    5. **Recording.** Add Repeat to `excluded`: the recorder declines it, so the command it runs is recorded with
       its values, as the palette's pick is.
    6. **Keys.** F4 on both platforms, and `Mod-y` on the Mac only (`#:keys/mac`). Windows `Ctrl-y` stays Redo.
       Check that a bare `"F4"` parses and nothing has it.
    7. **Home.** The command and its two hooks in `record-actions.rkt`, beside `replay-step!`; `command.rkt` is not
       edited. Title "Repeat", Edit menu, menu order 12, help "Run the last command that changed the document
       again, with the same choices." Confirm that the command's own `note-recent!` (which makes `'repeat` the last
       command run) does no harm here, since the step is kept by the hooks.
  - **Do:**
    - Build what the reading settles. Say in `record-actions.rkt`'s header what Repeat repeats and what it does
      not.
    - **Grep and report:** top-level `run-command` calls that are not a person's action (timers, hooks, launch,
      a document opening). Each would change what F4 repeats if it edits. Report them; fix only one that fires
      during ordinary editing, and say how.
  - **Not:**
    - No title that names the command ("Repeat Bold"): menus have no dynamic titles; say so as a follow-up.
    - No count, no "Repeat N times", no prefix arguments (§7).
    - No change to Redo or its keys; no combined Redo-or-Repeat key.
    - Typing is not repeated. A command that changes something other than the document's text and styles (a
      comment, a matter, a setting) is not repeated if `edit-version` does not move; list any you find.
    - No edit to `command.rkt`, `commands.rkt` (ARGS-SWEEP batch 2's), `input.rkt` or the files ARGS-SWEEP batch 1
      owns.
  - **Owns:** `record-actions.rkt`; `tests/repeat-test.rkt` (new); any menu or key snapshot a new Edit entry
    changes (grep `menu-snapshot`, `menu-kinds`, the cheat sheet's tests).
  - **Tests:** the new test, in a hidden window where it needs a document:
    - Bold (or any style command) then Repeat on a new selection applies it again;
    - Bold, then Shift-Option-Right (Word Right under `extending-selection?`), then Repeat gives Bold;
    - the same with a tab switch between, and with Save between;
    - a command with values (Set Matter or `command-args-test`'s two-argument command) repeats with the same
      values and asks nothing (`current-answers` left empty, so asking would fail);
    - typing (an edit not made by a command) or Undo after the command dims Repeat; Repeat itself, Undo and Redo
      never become the step;
    - a cancelled command leaves the step as it was;
    - a nested command's edit counts once, as the outer command's;
    - Repeat while recording records the command it ran, with its values, and not Repeat;
    - the step's command unloaded (an extension's), or disabled now: Repeat dims, and its body changes nothing;
    - F4 runs it on both platforms' key tables, ⌘Y on the Mac's.
    - Sweep: the new test, `record-actions`, `command-args`, `command-wrap`, `matters`, `palette`, every menu, key
      and cheat-sheet test (grep), `frame-windows`, and the four lints plus `command-prompt-lint`.
  - **Done when:**
    - the tests above pass with no LOG;
    - R2 stays 15, R3 stays 58 (no new export), R4 stays 17;
    - the grep's findings are reported;
    - an As-built note goes in §9 under step 4 (Repeat has no row in §4: it is outside the count), with what is
      not verified by hand.
- **CONTEXT (M, Opus; after WRAP and Repeat, alone in `command.rkt`; written 2026-12-19 by wave 6's lead on
  `de583c4`).** A command edits the tab it started in, even when focus moves while it runs. It finishes
  PLAN-2026-12-13 §2.5 item 4 ("No global current buffer; the focused view decides") for commands. A design note
  first, agreed with the lead before code, as ARGS's was.
  - **Read first:**
    - The row in §4, and PLAN-2026-12-13 §2.5.
    - `docs/TEXT-ENGINE-DESIGN.md` §5.1 whole: the call-site count by kind (document, view, focus, mode), and its
      recommendation. Point 1 rejected a parameter for `current-view` (timers and queued callbacks run outside the
      `parameterize`) and proposed `(call-with-current-view v thunk)` over a private parameter consulted first. E2
      left that wrapper and the names "for later" (its As-built note in PLAN-2026-12-13's table, row 4): this
      piece is that later.
    - `editor.rkt`: `current-buffer` (the global `current`, the placeholder fallback), `current-document`,
      `current-view`, `set-current-buffer!` and `'current-buffer-changed`.
    - `command.rkt`: `run-command`, `run-command*` and their order (asking, `before-command`, the recorder's ask,
      the body under `inside-command?`, the recorder's commit, `note-recent!`, `after-command`). Its comment on
      `command-recorder` ("#f unless a recording is on, so the idle cost is one variable read") is stale since
      Repeat: Record Actions' recorder is always installed. Fix it.
    - `frame.rkt`: the tab strip's three `set-current-buffer!` calls (grep), `select-main-frame!` and
      `enter-window!` (two windows share one current tab, each with its own view of it), the
      `'current-buffer-changed` and `after-command` handlers, `ui-parent`.
    - `record-actions.rkt`'s `document-now` (Repeat reads the current document when a command starts and when it
      commits), and `tests/frame-windows-test.rkt`, `tests/split-view-test.rkt`.
    - `tools/layers.rkt` and `tests/layer-lint-test.rkt`: `command.rkt` is pure and may not require `editor.rkt`.
  - **What the lead checked (2026-12-19, a small `racket/gui` script):** a callback queued and a `timer%` set
    *before* a `parameterize`, then run during a `yield` inside it (a modal dialog's loop), both see the inner
    value. So an event that arrives while a command waits on a dialog (a tab click, a window coming forward, a
    timer) runs inside the command's `parameterize`. A thread made inside it keeps the value for good. Rerun this
    yourself; the note rests on it.
  - **The lead's reading, for the design note to confirm or change.** Send it to the lead and wait:
    1. **Two setters.** A command's own switch must carry it: New Note, Open and Close Tab call
       `set-current-buffer!` and then keep reading `current-buffer`. A focus move by the person must not: the tab
       strip, a window coming forward. One setter cannot tell them apart, since the second runs inside the first's
       `parameterize` when it arrives during a dialog. So: `set-current-buffer!` keeps its name and its meaning in
       code, and sets the command's tab as well as the focused one; the frame's focus paths call a new
       focus-only setter. The row's test is read that way: focus moves the frame's way while a command runs, and
       the command's edit lands in its first tab. (The row says "from a hook"; a hook that calls
       `set-current-buffer!` is the command's own code, as above.) Classify the 51 `set-current-buffer!` calls (29
       files; grep) as command or focus before the note, and list them in it.
    2. **Two readers.** `current-buffer` answers the command's tab while one runs, else the focused one. The chrome
       (the tab strip, the window's shown tab, the title, the status bar, the toolbar) needs the focused tab, even
       while a command waits on a dialog. Say which `frame.rkt` readers switch to a focus-only reader, and which of
       `before-command`, the recorder's ask and commit, `note-recent!` and `after-command` run inside the command's
       context. Repeat must see the command's document both times.
    3. **The mechanism.** `editor.rkt` sets a callback in `command.rkt` (as ARGS's asker and Repeat's recorder are
       set), so the layer rule holds. The outermost `run-command` captures the tab **before** `fill-arguments`, since
       focus may move while the palette asks; nested commands share it, so the palette's pick gets the tab from
       before the palette opened. The context **dies when the outermost command returns**: a thread or a callback
       that runs later reads the focus again, as today, and must close over its tab. Say how it dies (a box
       cleared on exit, say) and test both a thread and a queued callback.
    4. **A tab that closes during the command** (Close Tab, or the person): `current-buffer` must not return a
       closed tab. Say what it returns.
    5. **View and window.** Pinning the tab pins its document and that document's active view, which is shared by
       both windows, not the window. `ui-parent` (the dialog's parent) stays the focused window. Say this in the
       note and test only what it claims.
    6. **The wrapper.** `(call-with-current-buffer b thunk)` in `editor.rkt`, for tests and for running a command
       against a tab, over the same context. Not exported to `rackmac/api` in this piece; if you export anything,
       it gets a contract.
    7. **Not covered: commands that finish later.** Grep for commands that hand work to a thread, a timer or
       `queue-callback` (Docling conversion, export, external change) and report whether each closes over its
       tab. Fix none unless it edits the wrong tab today and the fix is one line.
  - **Do:**
    - The note as `docs/COMMAND-CONTEXT-DESIGN.md` (short: the readings above as decided, the call-site list, the
      test plan), agreed with the lead before code.
    - Build what it settles.
  - **Not:**
    - No rename of `current-buffer`, `current-view` or `current-document`; no change to what a person sees.
    - No `'current-view-changed` hook; no per-window current tab; no change to how splits pick the active view.
    - No edit to `commands.rkt` (ARGS-SWEEP batch 2's next), `record-actions.rkt` (Repeat's, merged) beyond what
      the readers need, or `api.rkt`.
  - **Owns:** `command.rkt`, `editor.rkt`, `frame.rkt` (the focus setters and the chrome's readers only),
    `docs/COMMAND-CONTEXT-DESIGN.md` (new), `tests/command-context-test.rkt` (new). The row's Owns lacked `frame.rkt`;
    the lead added it with this brief, since the focus paths are there. Ask before any other file.
  - **Tests:** the new test, in a hidden window:
    - a command starts in tab A; while it runs, focus moves to tab B the frame's way (from a hook, and from an
      event queued before it and run during a `yield`); its edit lands in A, and the tab strip and the shown tab
      are B's;
    - a command that switches tabs itself (New Note's way) keeps working on the new tab;
    - a nested command (the palette's pick) gets the outer command's tab;
    - after the command returns, a thread and a queued callback it started read the focused tab;
    - a tab closed during the command;
    - Repeat still repeats in the document the command changed (`repeat-test` passes);
    - cost: `current-buffer` outside a command and inside one, median of many rounds, BUDGET's way; under 1 µs
      added.
    - Sweep: the new test, `repeat`, `record-actions`, `split-view`, `frame-windows`, `command-args`,
      `command-wrap`, `palette`, `menu-kinds`, `status-bar`, `session`, `workflow`, every test that calls
      `set-current-buffer!` or runs New Note, Open or Close Tab (grep), and the four lints plus
      `command-prompt-lint`.
  - **Done when:**
    - the note is agreed, and the tests above pass with no LOG;
    - R2 stays 15, R3 stays 58, R4 stays 12;
    - the grep's findings (point 7) are reported;
    - the As-built note goes in CONTEXT's row of §4, with what is not verified by hand (a real dialog and a real
      second window).
- **ARGS-SWEEP, batch 2 (M, Sonnet; after CONTEXT merges, since it adds options in `command.rkt`; written 2026-12-19
  by wave 6's lead on `da839df`).** The rest of R4's list that a spec can take, and the three options they need.
  - **Read first:**
    - `docs/COMMAND-ARGS-DESIGN.md` §2 (the spec forms and options; options may be thunks), §4 and §7.
    - Batch 1's As-built note in ARGS-SWEEP's row of §4, its hand-over `ARGS-SWEEP-1-handover.md`, and its five
      conversions (`git show dc5a650`): the shape to copy.
    - `command.rkt`'s `ask-*` constructors and `arg-spec-option` (it calls a procedure option with no arguments,
      so a ranking procedure cannot be stored as a plain option); `api.rkt`'s contracts for `ask-choice` and
      `ask-file`; `ui/palette.rkt`'s `argument-stage` (the choice and file stages); `picker.rkt`'s `pick`
      (`#:detail-heading`, `#:rank`).
    - `tests/command-prompt-lint-test.rkt`: run it for each command's path to its prompt.
  - **Options to add** (each in `command.rkt`, `api.rkt`'s contract, the palette's stage, and the design note's
    §2):
    - `ask-choice #:detail-heading` (a string): the heading over the detail column, as `pick` has. It restores what
      batch 1 lost: Remove Folder's "Status" and Add to Toolbar's "Menu"; put both back.
    - `ask-choice #:rank` (`(query rows) -> rows`), as `pick`'s. Store it so it is never called as a thunk.
    - `ask-file #:extensions` (a list of strings, such as `'("docx")`): the Open panel offers only those, as
      `ask-import-path` does today (read its `get-file` call and copy its filter).
  - **The commands (7), by the lead's reading on `da839df`:**
    - `commands.rkt` `goto-line`: `(ask-number "Line number" #:min 1 #:describe "a line number")`.
    - `commands.rkt` `set-line-endings`: `ask-choice` over a thunk of today's rows ("current" beside the one in
      use), `#:detail-heading "In use"`. Keep "no change when the same one is chosen", the modified flag and the
      message.
    - `commands.rkt` `set-language`: `ask-choice`, rows as today (check that a row's fourth element, the search
      text, is kept by the choice stage; if not, say so), `#:detail-heading "About"`.
    - `quick-open`, defined twice: `commands.rkt`'s, then `library/folders.rkt`'s, which redefines it and falls back
      to the first one's search. One command name has one argument shape. Give both definitions the same one
      argument (a path string), with a rows thunk and a `#:rank` that choose the Library or the project folder as
      the body does today, and keep the fallback. Keep the title "Quick Open — <root>" as the prompt if a thunk
      prompt is possible; if not, say what is lost. The 2.5 s limit on walking the project stays.
    - `office.rkt` `import-word`: `(ask-file "Word document" #:extensions '("docx"))`; drop `ask-import-path`, and
      `office-test` answers through `call-with-answers`.
    - `commands.rkt` `find`: it asks only when a list has the keyboard, and otherwise opens the find bar. A spec is
      asked every time, so it **stays**, with that reason, as Insert Link does.
  - **Not:**
    - The five that batch 1 left (New Folder and Rename in the sidebar, Saved Searches, New from Template, Insert
      Link) stay, unless one of the three new options alone converts it with nothing lost; then convert it and say
      so.
    - No other clean-ups; no change to `#:when`, titles, keys or menus. What a person sees changes only from a
      native dialog or a `pick` to the palette's own field.
    - No edit to `editor.rkt`, `frame.rkt`, `record-actions.rkt` or `picker.rkt`.
    - **`api.rkt` is shared with wave 7's REGIONS.** Change only the two contract lines for `ask-choice` and
      `ask-file`. If REGIONS has not merged when you start, tell the lead; the second of the two to merge resolves
      those lines.
  - **Owns:** `command.rkt` (the three options only), `api.rkt` (two contract lines), `ui/palette.rkt`
    (`argument-stage` only), `docs/COMMAND-ARGS-DESIGN.md` §2, the five commands in `commands.rkt`, `quick-open` in
    `library/folders.rkt` (and Remove Folder's heading), `toolbar-file.rkt` (Add to Toolbar's heading),
    `office.rkt`'s Import Word and `ask-import-path`, their tests, the lint's allow-list.
  - **Tests:**
    - each converted command: an answered case, a given-value case (`run-command` with the value asks nothing), and
      an Escape case;
    - each option: the palette's choice stage shows the heading and ranks with `#:rank`; the file stage passes the
      extensions (check what reaches `get-file`, without opening the panel);
    - `command-args`, `command-prompt-lint`, `palette`, `menu-kinds`, `matters`, `repeat`, `record-actions`,
      `lib-folders`, `lib-quick-open` (grep), `toolbar-layout`, `office`, `status-bar` (it opens Line Endings),
      `extension-api`, and the four lints.
  - **Done when:**
    - R4 falls from 12 to at most 6, each command left on the list with its one-line reason;
    - R2 stays 15 and R3 stays 58 (the two changed contracts stay contracts);
    - the tests above pass with no LOG;
    - the As-built note in ARGS-SWEEP's row of §4 lists what was converted, the options, and what stays and why;
      the hand-over lists what no test drove in the running app.

### Wave 7's briefs (wave 7 and 8's lead, from 2026-12-19)

Each brief is the lead's answer to the piece's design note, with the row changes read on `da839df`
(`lead-w7-order.md` in the notes folder). §10's "For every piece" applies.

- **MD-LIB (S/M, Sonnet; `local_171e47ac…`, branch `claude/wave7-md-lib-b11487`; answered 2026-12-19 on its note
  `docs/MARKDOWN-API-DESIGN.md`, `cbdc6e9`).** Markdown's pure library is public through one module,
  `rackmac/markdown-api.rkt`, the only door for extensions. The note's §2–§7 are agreed, with these answers:
  1. **Struct accessors and predicates stay bare** (measured: 8 ns bare, 122–156 ns under `contract-out`; the struct
     already names its predicate on a wrong argument). CONTRACT-LIST gains `rackmac/markdown-api` as a second
     target with the note's rule and no name list: every export is under a contract, a macro, a struct accessor or
     predicate checked on the instantiated value (`struct-accessor-procedure?`, `struct-predicate-procedure?`), or
     one of the three `extension-set` values named with a reason; anything else fails. Its counts print on their own
     line; R3 stays 58. The module's header says why accessors are bare.
  2. **`eval.rkt`:** `markdown-api.rkt` is public in the boundary rule and joins `make-editor-namespace`'s attached
     list (a shared instance, so `document?` matches the app's documents and `md-heading-state` registers once).
     **The loader refuses `rackmac-markdown/`** for an extension, with a message naming `rackmac/markdown-api`.
     Write both as data, an attached-module list and a refused-library list, so TEXT-API adds `text-api.rkt` and
     `rackmac-text/` with one entry each. Check that attaching loads nothing new at launch (every module it
     requires is already loaded by the app), and say so in the As-built note. The bundle's names for
     `rackmac-markdown/` are not checked here; the checkout test is the proof, and MD-1's bundle smoke run checks it.
  3. **Front matter goes in the library now:** the two functions (`front-matter-field`, `front-matter-field-edit`)
     move to `rackmac-markdown/edits.rkt`, exported from `rackmac-markdown/main.rkt` under `contract-out`, and
     `markdown-api.rkt` re-exports them, so the module stays re-exports only. Owns grows by those two files (the
     two functions and their provide lines only). Tests first, against `matters.rkt`'s code, as the note says.
  4. **Later:** `document-with-children` (MD-3's brief, with `md-engine-edit`) and `document->html` /
     `document->markdown` (H5's brief, if an export needs them). Add both to `docs/EXTENSION-API-BACKLOG.md`'s
     wave 7 section as open asks.
  5. **README:** one short paragraph in the extension guide that `rackmac/markdown-api` exists, what it holds, and
     that `rackmac-markdown/` is refused. Owns grows by that paragraph.
  - **`md-outline.rkt` and `md-table-model.rkt` (pure, in R1) become public through the door** (the note's later
    revision, `c08dcac`, asked; the lead agreed 2026-12-19): `markdown-api.rkt` re-exports them with the contracts
    on its own provide, so `md-tables`' calls stay uncontracted and the two files are not edited; `eval.rkt` keeps
    refusing them by their own path; the backlog tool stops counting a pure module a public module re-exports (a
    rule or short list in `tools/layers.rkt`, consistent with `eval.rkt`, not `public-module?`). **R1 53 → 51.** No edit to `md-engine-inline.rkt` (REGIONS is in it), `api.rkt`, `command.rkt`,
    `editor.rkt`, `frame.rkt` or `commands.rkt`.
  - **Owns:** `rackmac/markdown-api.rkt` (new), `rackmac-markdown/edits.rkt` and `main.rkt` (the two functions),
    `eval.rkt` (the boundary rule, the two lists), `tools/layers.rkt`'s `public-module?`,
    `tests/api-contract-lint-test.rkt`, `tests/markdown-api-test.rkt` (new), `ext/matters.rkt`, README's paragraph,
    `docs/MARKDOWN-API-DESIGN.md`.
  - **Tests:** the note's §7, plus `matters`, `lang` (the boundary cases), `launch-extensions`, `extension-api`,
    every test of `rackmac-markdown/` and of `md-heading-state`, the four lints and `command-prompt-lint`.
  - **Done when:** the tests pass with no LOG; `ext/matters.rkt` reads and sets `matter:` through the module and
    its own reader is gone; every identifier `md-engine-inline` takes from `markdown-lib.rkt` and `md-links.rkt` is
    exported (a test, from BACKLOG's `uses-of`); an extension requiring `rackmac-markdown/` is refused; R1 is 51,
    R2 15, R3 58, R4 as on `main`; the As-built note goes in MD-LIB's row of §4.

- **REGIONS (L, Opus; `local_cb833dd9…`, branch `claude/wave7-regions-dcae47`; answered 2026-12-19 on its note
  `docs/REGION-KEYMAP-DESIGN.md` as revised in `5858b39`, which replaces `a5b6fb0` and its pass-down rule).** A
  range of text carries keys and click, hover and menu actions. Agreed as the note says:
  - **A region is a name.** Its ranges come from a **region provider asked at the caret** (`register-region-provider!`;
    nothing kept up to date: measured on a 282 KB note, a list-item decoration set maintained per edit costs about
    12 ms a keystroke, the provider nothing per edit and 110 µs per Enter or Tab at the note's end) or from an
    extension's decoration set whose style names it (`#:region`). Markdown's list-item provider uses
    `list-enter-edits`' own rule, so a table or code block inside an item is outside the list region.
  - **Keys:** `bind-key! … #:region` (macros; undone by `keymap-bind!`'s undo); lookup in `get-keymaps`: regions at
    the selection start innermost first, minors, the Language chain, global. No pass-down rule: a disabled binding
    behaves as unbound, as now (#398).
  - **Actions** in the decoration style: `#:click`, `#:command-click`, `#:hover`, `#:menu`, given the tab and a
    position, never `current-buffer`. Click and Command-click: innermost region first, then the view's handlers in
    the order added, **until one takes it** (one action per click; two extensions each handling their own range,
    a decline passing on, and an unload leaving the other, is the row's "both run"). Hover: every handler called,
    the first cursor wins. Menu items through the existing `add-context-provider!` (#351); `ui/context-menu.rkt`
    and its one slot are untouched.
  - **#571:** the view's Command-click and hover slots become `add-view-command-click-handler!` and
    `add-view-hover-handler!` with an `owner.rkt` undo; `md-engine-inline` and `md-engine-folds` move to them and
    the wrap goes; tests send `'leave` before `detach!`. Closes on the registry. **#435** closes on a test that
    clicks a range whose style has `#:click`.
  - **The proof:** Tab and Shift+Tab bind on the list-item region to `markdown-indent`/`-outdent`, whose four
    fall-throughs go and whose `#:when` becomes "in list text"; `md-tables.rkt:80` and `:91` fall through to
    `indent-or-insert` and `outdent-lines`. Enter binds on the region to `markdown-enter`, which keeps its two
    fall-throughs (Formatted's heading and quote Enter, plain Newline, still reached through `table-enter`).
  - **Answers to the revised note's §9:** (1) yes: the five by-name tests (`md-lists-test` :97 :103 :121,
    `md-engine-commands-test` :165, `md-tables-test` :266-273) become key presses with the same text, and
    `workflow-test:540` is updated. (2) yes: a binary search in `structure-at` (`text-engine/structure.rkt`, one
    function), as its own commit, measured before and after, with a test that it agrees with the linear walk over
    many positions. (3) until one takes it. (4) the public style actions are timed here through
    `extension-budget.rkt` (R5 must not rise); the engine-internal `add-view-…` handlers wait for VIEW-API.
    (5) **not accepted as written:** the owner decided Enter and Tab repeat as in Word (§9 step 4). Done-when
    gains "Repeat and a replayed recording behave as today for Enter, Tab and Shift+Tab" (today F4 after Tab
    indents anywhere). Likely by recording a command reached through a region key as a key step that replay and
    Repeat resolve again at the caret, in `record-actions.rkt` (then in Owns) with `input.rkt`; if it needs
    `command.rkt` (CONTEXT's) or changes recordings beyond region keys, the piece stops and the lead puts the
    choice to the owner.
  - **Before code on the proof, two answers in the note:** (d) every change a person sees from Indent and Outdent
    List Item's narrower `#:when` (they dim outside a list in the menus, palette, toolbar, cheat sheet: grep the
    names); (e) what clears the lookup cache on bind, unbind and unload, and on a provider's registration.
  - **Owns:** `buffer.rkt`, `input.rkt`, `text-engine/view.rkt` (the click and hover paths and the registry),
    `text-engine/structure.rkt` (`structure-at` only), `buffer-api.rkt` (the decoration style, the region section),
    `api.rkt` (`bind-key!`/`unbind-key!` `#:region`, the region section), `md-lists.rkt`, `md-tables.rkt` (lines
    80 and 91), `record-actions.rkt` (only per answer 5), `md-engine-inline.rkt` and `md-engine-folds.rkt` (the
    handler registrations only), `docs/REGION-KEYMAP-DESIGN.md`, `tests/region-keymap-test.rkt` (new) and the tests
    named above plus `text-engine-f0b-core-test` and `text-engine-f0-view-test`. Not `command.rkt`, `editor.rkt`,
    `frame.rkt` (CONTEXT), `commands.rkt` (batch 2), `modes.rkt`, `ui/context-menu.rkt`. **Added 2026-12-19 for
    answer 5:** `text-engine/document.rkt` (`route-key`'s callback calls a new `buffer%` method `run-key-command`;
    a key in an engine note never reaches `input.rkt`) and `record-actions.rkt` (a key step `(list 'key "Tab")`
    for a command reached through a region binding, resolved again at the caret by replay and Repeat; the marking
    parameter lives in `buffer.rkt` or a pure module; every other step stays a name; a write/read round-trip
    test).
  - **Tests:** the new test (a key bound on a range from an extension and seen only there; two extensions'
    Command-click handlers each on its own range; a decline passes on; unloading one leaves the other's handler
    and keys; a raising handler is skipped; a slow style action is named; a `#:menu` item appears), every list,
    table, Markdown-command, keymap, input, view (F0 to F3), context-menu, Repeat, Record Actions and workflow
    test, `extension-api`, `launch-extensions`, the four lints and `command-prompt-lint`. Cost: the note's
    measurements before and after, in the As-built note.
  - **Done when:** the tests pass with no LOG; Tab's and Shift+Tab's four fall-throughs are gone; Repeat and
    replay as today for Enter, Tab and Shift+Tab; R2 15, R3 58, R4 12, R5 not raised; the As-built note in
    REGIONS' row of §4 lists every change a person sees and what no test drove in the running app.

- **TEXT-API (S/M, Sonnet; split out of VIEW-API by the lead, 2026-12-19, as VIEW-API's row allows; written on
  `9549192`; starts after MD-LIB merges, when the load allows).** The text model an extension needs becomes public,
  through one module, and "which view is this note in" becomes a public state read. BACKLOG's gaps 1 and 3.
  - **Read first:** VIEW-API's row (its (a) and (b)); MD-LIB's As-built note and `docs/MARKDOWN-API-DESIGN.md` (the
    pattern: re-exports with contracts at the door, struct accessors and predicates bare under a rule, the
    attached-module and refused-library lists in `eval.rkt`, the backlog tool's rule for re-exported libraries);
    `rackmac/text-lib.rkt`; `racket tools/api-backlog.rkt --modules`, section `rackmac/text-lib.rkt` (73 identifiers
    used by 16 feature modules on `da839df`); `md-engine-styles.rkt:555-564` (`state-md-view`,
    `state-source-view?`, `register-page-look!`) and `md-view.rkt`'s `markdown-view`.
  - **Do, part 1: `rackmac/text-api.rkt`.** It re-exports from `text-lib.rkt` exactly the identifiers the feature
    modules take (BACKLOG's list re-run on your base: every family, since the owner's scope moves them all, and
    nothing beyond), with MD-LIB's rule: every function under a contract at this module's provide, struct
    accessors and predicates bare and checked on the instantiated value. `eval.rkt`: one entry in each of MD-LIB's
    two lists (`text-api.rkt` attached, `rackmac-text/` refused, with a message naming `rackmac/text-api`).
    `tools/layers.rkt`: the module is public, and `rackmac-text/` counts as a library re-exported by it.
    CONTRACT-LIST's test reads it as a third target. A test that every listed identifier is exported, and that
    an extension can build a decoration set and a state field from it alone, loaded through `eval.rkt`, and the
    app's state passes its predicates (the shared instance).
  - **Do, part 2: the view a state is shown in.** `state-source-view?` reads `md-engine-styles`' own field, which
    is MD-3's to move. Write a short note first (a section in `docs/MARKDOWN-API-DESIGN.md` or a new
    `docs/TEXT-API-DESIGN.md`), agreed with the lead before code: where "shown as Source or Formatted" lives so
    that the engine core holds it (a small core state field set by the view-switch transaction, say) and both
    `state-source-view?` and `md-view.rkt`'s `markdown-view` answer from it; the public read (state side and tab
    side). `md-engine-styles.rkt` keeps exporting `state-source-view?` (from its new home) so no caller's require
    changes in this piece: `md-engine-inline`, `md-engine-folds` (REGIONS is in their registration lines) and
    `md-engine-edit` switch when MD-1 and MD-3 move them. This settles MD-2 and MD-3's shared edge too (MD-2's
    modules read `markdown-view`).
  - **Contracts' cost:** measure building one note's inline decorations with the contracted names against the
    bare ones (median of many rounds, the load under 20, the load recorded); if the contracted build is more than
    10% slower, say which names cost it and propose the cheaper contract before choosing.
  - **`md-outline` and `md-table-model`:** done by MD-LIB after all (`d4d6ded`: `door-fronted-modules` in
    `tools/layers.rkt`; R1 51). Add nothing for them.
  - **Not:** no edit to `md-engine-inline`, `md-engine-folds`, `md-engine-edit`, `api.rkt`, `command.rkt`,
    `editor.rkt`, `frame.rkt`, `commands.rkt`. No new vocabulary: re-exports only.
  - **Owns:** `rackmac/text-api.rkt` (new), `eval.rkt` (the two list entries), `tools/layers.rkt` (the rule),
    `tests/api-contract-lint-test.rkt`, `tests/text-api-test.rkt` (new), `md-engine-styles.rkt` (the view field
    and `state-source-view?` only), `md-view.rkt` (`markdown-view` only), the engine module that takes the view
    field (the note names it), the note, README's extension guide (one paragraph).
  - **Tests:** the new test, `lang` (the boundary), `launch-extensions`, `extension-api`, every Markdown view and
    style test (`md-view`, the F3 inline and F2 fold tests, `md-engine-*`), the four lints and
    `command-prompt-lint`.
  - **Done when:** the tests pass with no LOG; an extension builds decorations from `rackmac/text-api` alone; an
    extension requiring `rackmac-text/` is refused; `state-source-view?` and `markdown-view` answer from the core
    field; R1 stays 51, R2 15, R3 58; the As-built note goes in VIEW-API's row of §4 under "TEXT-API".

- **VIEW-API-A (L, Opus) and VIEW-API-B (M, Opus)** (brief by the wave 7–9 lead, 2026-12-19, on `main` `68473c6`; split
  per the hard-parts plan §3.4, adopted `9d24342`). **A** starts after REGIONS merges (both own `view.rkt`) and is swept
  and merged **in one train with MD-1**, which may change A's exports on its own branch until that train is green.
  **A** is items 1 to 4 and 6 below for what `md-engine-inline` and `md-links-open` use: replace and widget kinds,
  `register-engine-extension!` with reconfigure of open states, the click given the tab, the drawing words.
  **B** starts after MD-1's train merges and merges in one train with MD-3a: gutter kinds, line styles, page looks
  (style sources went to A, its note's Q3), and **the edit slots** (hard part 2): `view.rkt`'s single slots for the
  edit planner (`delete-planner`) and the three clipboard filters (`view.rkt:203-216` since REGIONS, set by
  `md-engine-edit.rkt:1041-1042`), and a public read of `view-clipboard-owner` (`md-engine-edit` reads it: `:29, 895, 899`)
  become registries keyed by the state's view, with an `owner.rkt` undo, plus a public "what an inactive pane shows"
  hook so `document.rkt:700-712` stops naming Markdown (`'md-inline`, `markdown-deriver`). B takes the same note
  (a section of `docs/VIEW-API-DESIGN.md`) before code. **Item 5 (#407) moves to EXT-LOADER.** The keystroke gate
  in both is KEYSTROKE-AB's: no slower than `main` beyond its A/A spread. The rest of this brief is A's, and B's
  where it names B's registries:
  What Markdown's view side draws with becomes `rackmac/api`, with contracts, unload and an `owner.rkt` undo each.
  - **Read first:** the row in §4 (without its (a) and (b)); `docs/EXTENSION-API-BACKLOG.md` §"What this means for wave 7"
    and its top-10 core table (items 2, 3, 5, 10); REGIONS' As-built note and `docs/REGION-KEYMAP-DESIGN.md` (the
    registry pattern for the view's click and hover handlers, which this piece copies for kinds); `text-engine/view-kinds.rkt`
    (the header comment is the spec), `engine-extensions.rkt`, `ext-transactions.rkt:6-10` (the dispatcher pattern),
    `ui/gfx.rkt`, `ui/tokens.rkt`.
  - **Do, in this order, one commit each:**
    1. **A design note first** (`docs/VIEW-API-DESIGN.md`; send the lead its path, wait for the answer before code on
       2 to 5): per registry, what the dispatcher is and what a registry change asks the open views to do (lay out
       again: through which call), the exact names exported, and the cost of the extra indirection on a keystroke in a
       300 KB note (median of many rounds, the load recorded).
    2. **Kinds under the dispatcher pattern:** `register-replace-kind!`, `register-widget-kind!`,
       `register-gutter-kind!`, `register-style-source!`, `register-page-look!` and `register-engine-extension!`,
       each behind one dispatcher that is in every state and tab from the start and consults its registry when it runs,
       so an extension loaded or unloaded while tabs are open (or after the files given at launch) takes effect at once;
       a registry change asks open views to lay out again. Each registration records an `owner.rkt` undo, so unloading
       the extension removes its kinds and a tab shows the text plain. `register-engine-extension!` on an open tab:
       say in the note what can be done for a state that already exists (add or remove a field by a reconfigure
       transaction) and what only applies to new states; the test shows whichever is true.
    3. **A replace kind's and a gutter kind's click is given the tab** (`view.rkt:1378` `click-replace!` and
       `gutter-at`'s caller): `docling-kinds` stops reading `current-buffer` (MOVE left this step here).
    4. **Drawing vocabulary:** `text-style`, `line-style`, `line-layout`, `line-layout/px`, `style-font`, and the
       `ui/gfx.rkt` drawing subset the kinds use (`draw-text!`, `fill-rect!`, `stroke-line!`, rounded rectangles,
       clip, path: BACKLOG's list), and `ui/tokens.rkt`'s `token` as a public `theme-token`. Drawing is through
       `ui/gfx.rkt` inside the rectangle the layout gives (owner's question 2: yes). Only what BACKLOG's table
       asks for; nothing else is exported.
    5. *(moved to EXT-LOADER, with #407.)*
    6. **README:** the extension guide's view section (what a replace kind is, a worked example that draws a box).
  - **Not:** `command.rkt`, `editor.rkt`, `frame.rkt`, `commands.rkt`, the Markdown feature files (MD-1 moves them),
    `rackmac/text-api.rkt` beyond requiring it in the test. `view.rkt` only at the registry and click paths; CURSORS
    comes after this piece, never beside it.
  - **Owns:** `api.rkt` and `buffer-api.rkt` (a new view section, under contracts), `text-engine/view-kinds.rkt`,
    `text-engine/engine-extensions.rkt`, `text-engine/view.rkt` (the click call and the relayout hook only),
    `ui/gfx.rkt` and `ui/tokens.rkt` (exports only), `rackmac/ext/` docling-kinds' reading of `current-buffer`
    (`docling-kinds.rkt`, that line only), README, `docs/VIEW-API-DESIGN.md`,
    `tests/extension-view-api-test.rkt` (new), `tests/api-contract-lint-test.rkt` (no new bare names).
  - **Tests:** the new test; the F0 to F3 view tests, `text-engine-extensions-test`, the Docling kind tests,
    `extension-api`, `launch-extensions`, `lang`, `api-contract-lint`, the four lints, `command-prompt-lint`.
  - **Done when:** the tests pass with no LOG; an extension in the test registers a replace kind and a widget kind,
    they draw (checked by pixels, as `52f2d06` did) in a tab that was open before the extension loaded, and after
    unload that tab shows the text plain; a gutter kind's and a replace kind's click gets the tab; CONTRACT-LIST
    passes with no new bare names; a keystroke in a 300 KB note is no slower than `main` beyond KEYSTROKE-AB's A/A spread;
    R2 15, R3 58, R4 12, R5 not raised; the As-built note goes in `docs/pieces/VIEW-API-A.md` (or `-B`), and the row
    keeps one line and a link.

- **CURSORS (L, Opus; brief by the wave 7–9 lead, 2026-12-19, on `main` `07576a3`; slice 1 is cut from VIEW-API-A's built branch
  and builds while MD-1 does (all own `view.rkt`: never beside B); before MD-3c).** Several selections in the view at the size Word
  has them, over SEL-MODEL's `rackmac-text/multi.rkt` (merged; its As-built is in §4).
  - **Read first:** the row in §4 (wave 8); SEL-MODEL's As-built and `rackmac-text/multi.rkt`; REGIONS' As-built note
    and `docs/REGION-KEYMAP-DESIGN.md` §"Actions" (Command-click now goes to a region's `#:command-click`, then the
    view's handlers, until one takes it); VIEW-API's As-built; `ui/find-bar.rkt`; the owner's question 4 in §6.
  - **Decided (D2, §6):** Command-click on a link (a region or handler takes it) opens it; anywhere else it adds a
    caret; Command-drag adds a selection, as Word on the Mac. **The edit planner** (hidden markup in a Formatted note)
    is asked once per range, last range first, and the edits join in one transaction (`multi-transaction`); if one
    range's plan fails the whole edit is refused with a message and nothing half-applies. **CURSORS goes before
    MD-3c**, because MD-3c moves `md-engine-edit` onto VIEW-API-B's planner registry; whichever of B and CURSORS slice 1
    lands second rebases the planner's three call sites (`document.rkt:532, 544, 583`). Two slices, one commit each:
    (1) typing, Backspace, paste and undo over N ranges, extra carets drawn as an ordinary mark decoration; first,
    KEYSTROKE-AB with 100 carets on `main`'s model alone, to learn whether 16 ms is reachable; (2) the gestures,
    Escape, Find's button (`select-all-matches` in `buffer-api.rkt`).
  - **A design note first** (`docs/MULTI-SELECTION-DESIGN.md`; send the lead its path and wait for the answer before
    code), settling:
    1. **Command-click** as D2: what a person sees on a link they wanted a caret in (none: they click beside it).
    2. Which commands act on every range (typing, Backspace, Delete, paste, the Format commands, Indent/Outdent) and
       which collapse to the main range first (everything else); where that rule lives (a command flag, read by
       `run-command`, is `command.rkt`'s: if so, stop and ask the lead, since CONTEXT and batch 2 own it).
    3. How Record Actions and Repeat treat a multi-range edit (as one step that replays on the selection at replay).
    4. Drawing: the main caret blinks, the others too; selections drawn as today, several per row.
    5. Cost: a keystroke with 100 carets in a 300 KB note (median of many rounds), and with one (no slower than now).
  - **Do:** the view's drawing and input for several ranges; Escape returns to the main range; Find's "Select All
    Matches" (a command, in the find bar's menu, using `selection-select-matches`); `buffer-selections` and
    `set-buffer-selections!` in `api.rkt` under contracts (a list of `(cons from to)`, main first); a split's other pane
    keeps its own selection. No column selection, no "add caret above" keys (owner, question 4).
  - **Not:** `command.rkt`, `editor.rkt`, `frame.rkt`, `commands.rkt` without the lead; no Emacs names or keys.
  - **Owns:** `text-engine/view.rkt` (selection drawing and input), `buffer-api.rkt`, `api.rkt` (a selections section),
    `ui/find-bar.rkt` (Select All Matches), `record-actions.rkt` (only per note item 3), the note,
    `tests/multi-selection-test.rkt` (new).
  - **Tests:** the new test; F0 to F3 view tests, `region-keymap-test`, find-bar tests, `repeat-test`,
    `record-actions-test`, `extension-api`, `api-contract-lint`, the four lints, `command-prompt-lint`.
  - **Done when:** the test selects three matches, types, and undoes in one step; a split's other pane keeps its own
    single selection; a Command-click on a link still opens it; a keystroke with 100 carets in a 300 KB note stays under
    16 ms and with one is no slower than `main` (A/B); R3 58 (no bare export); the As-built note in CURSORS' row lists
    what a person sees and what no test drove in the running app.

- **SERVICES (S, Sonnet; brief by the wave 7–9 lead, 2026-12-19; starts after TEXT-API merges: same `eval.rkt`,
  `tools/layers.rkt` and contract-test lines).** INVENTORY §2's service set becomes public, so 12 of the 19 feature
  blocks stop reaching into the shell for the same 54 identifiers.
  - **Decided (lead):** a **new public module `rackmac/services-api.rkt`**, MD-LIB's mould, not `api.rkt` additions:
    re-exports with contracts at its own provide, so `editor.rkt`, `command.rkt`, `mode.rkt` and the rest are not
    edited (CONTEXT and batch 2 are in them), R3 is untouched, and `eval.rkt` gains one attached-module entry. Nothing
    is refused (the source modules are core, already refused as private).
  - **The list** is INVENTORY's SERVICES row, re-run on your base with `tools/api-backlog.rkt` (`uses-of` over every
    feature block): `platform` (`mac?`, `windows?`, `config-dir`, `current-platform`), `report-error!`,
    `run-command/safe`, the mode readers (`mode-chain`, `mode-name`, `mode-display-name`, `find-mode`,
    `mode-for-path`), `fileio` (`decode-file`, `decode-text`, `encode-text`, `safe-write-bytes!`), the editor lookups
    (`find-buffer-by-path`, `no-document-open?`, `current-document`, `visible-buffers`, `messages-buffer?`,
    `placeholder-buffer?`, `reload-buffer!`, `buffer-text`, `large-file-threshold`), `store-ref`/`store-set!`, `patch`
    (`edit`, `apply-edits`, `map-position`: if TEXT-API already exports a name, take it from there, never twice), and
    the `owner.rkt` extension handles. An identifier `api.rkt` already exports is not re-exported. Anything that
    mutates the shell beyond these (a setter of a global) is left out and listed in the As-built note.
  - **Owns:** `rackmac/services-api.rkt` (new), `eval.rkt` (one list entry), `tools/layers.rkt` (public module),
    `tests/api-contract-lint-test.rkt` (a fourth target), `tests/services-api-test.rkt` (new), README (one paragraph).
  - **Tests:** the new test (every listed name exported; an extension loaded through `eval.rkt` calls `mac?` and
    `find-buffer-by-path` from this module alone), `lang`, `launch-extensions`, `extension-api`, `api-contract-lint`,
    the four lints, `command-prompt-lint`.
  - **Done when:** the tests pass with no LOG; R1w and R1 unchanged (no feature moved yet); R2 15, R3 58; the As-built
    note in §4's wave 9 table under SERVICES, with the list as built and what was left out.

- **EXT-LOADER (S–M, Opus; brief by the wave 7–9 lead, 2026-12-19, on `main` `494d555`, from the hard-parts plan §3.2;
  starts after SERVICES merges, since both edit `eval.rkt`'s data lists; beside VIEW-API-A, which no longer touches
  `eval.rkt`; MD-1 needs it).** Every Markdown move would otherwise edit the same four lines of plumbing; this piece
  removes them first, and carries #407.
  - **Read first:** hard-parts §3.2 (the table is the task); `eval.rkt` (the built-in list, MD-LIB's attached and
    refused lists, the loader's sibling handling at ~201-203 on `main`), `tools/layers.rkt:253-256` (the rule that
    refuses an extension a sibling), `owner.rkt`, `app.rkt:60-100` (nine `enable-*!` calls before `load-init!`),
    `tests/matters-test.rkt` (loading a built-in through the real loader by hand), #407 and #155.
  - **A short design note first** (`docs/EXT-LOADER-DESIGN.md`; send the lead its path; wait for the answer before
    code), settling: the folder rule; how the built-in list is generated and ordered; what unload undoes and in what
    order; the launch hook's name and when it runs; how a failed built-in is surfaced; and whether `raco exe` embeds a
    folder extension's siblings (the first check: build the bundle with `tools/build-mac-app.rkt --smoke` on a toy
    folder extension).
  - **Do, one commit each:**
    1. **A folder is an extension:** `ext/<name>/main.rkt` is the entry; its modules may require each other and nothing
       else private. Only the lint's rule changes ("same extension folder"). One extension never requires another.
    2. **The built-in list writes itself:** a macro lists `ext/*.rkt` and `ext/*/main.rkt` at compile time, each as a
       `define-runtime-module-path-index` so the bundle still embeds them; order by a declared priority (as
       `engine-extensions.rkt`). A move then edits no shared file.
    3. **Unload and reload one extension (#407):** a custodian per extension; every `owner.rkt` undo runs, last
       registered first; reload instantiates afresh. `load-init!` reloads the person's files without unloading the
       built-ins. Enable/disable stays #155's.
    4. **Tests' helper:** `(with-builtin-extensions '(name …) body …)` loads through the real loader; a test never also
       requires the module statically (two instances). The 54 test files that require Markdown modules by path change
       when those modules move, by a script, not now.
    5. **A launch hook** (`hook-names.rkt`), run once in a real launch after the built-ins load, so an extension can
       enable itself (`enable-markdown-view-memory!` moves to it in MD-3a). Load on first use stays LIFECYCLE's.
    6. **A failed load:** a built-in that fails to load is named in a banner, not only the Activity log; built-ins
       marked essential (Recovery, later; D3) are tried first.
    7. **Baseline:** the launch time `load-builtin-extensions!` takes for Matters and Tags today (KEYSTROKE-AB's
       `launch` mode if merged, else its method), written in the As-built note, so MD-1 starts from it against 50 ms.
    8. **Instance identity:** one test that a decoration set built in an extension's namespace satisfies the core's
       predicate, and that a module on the attached list is one instance on both sides.
  - **Not:** `command.rkt`, `editor.rkt`, `frame.rkt`, `commands.rkt`, `view.rkt`; no Markdown module moves here.
  - **Owns:** `eval.rkt`, `owner.rkt`, `tools/layers.rkt` (the folder rule), `app.rkt` (the launch hook's call only),
    `hook-names.rkt`, a new `tests/` helper and `tests/ext-loader-test.rkt` (new), the note, README's extension guide
    (folder extensions, unload).
  - **Tests:** the new test (a folder extension of two files loads; one file requiring another extension is refused by
    the lint; unload removes its commands, keys, kinds and hooks and reload restores them; a failing built-in shows the
    banner; the launch hook runs once), `matters`, `lang`, `launch-extensions`, `extension-api`, `layers`, the
    bundle smoke run, the four lints, `command-prompt-lint`.
  - **Done when:** the tests pass with no LOG; adding `ext/x/main.rkt` needs no edit to any other file to be a built-in;
    #407 closes on the unload/reload test; the bundle smoke run loads a folder extension; R1, R1w unchanged, R2 15,
    R3 58; the As-built note in `docs/pieces/EXT-LOADER.md`.

- **MD-1 (M, Opus; brief by the wave 7–9 lead, 2026-12-19, on `main` `ee6fa29`; starts when VIEW-API-A's API is agreed
  (its note answered) and TEXT-API, SERVICES and EXT-LOADER have merged; cut from VIEW-API-A's branch; swept and merged
  in **one train with VIEW-API-A**).** The pilot: checkboxes, image previews and links become a first-party extension
  that requires only public modules.
  - **Read first:** MD-1's row in §4 and its INVENTORY edges (§4 after wave 7's table); VIEW-API-A's note and branch;
    the As-built notes of MD-LIB, TEXT-API, SERVICES, EXT-LOADER (`docs/pieces/`); `text-engine/md-engine-inline.rkt`
    (313 lines) and `md-links-open.rkt` (38).
  - **Do:**
    1. `md-engine-inline.rkt` and `md-links-open.rkt` become `rackmac/ext/markdown-inline/` (a folder extension,
       EXT-LOADER's rule), requiring only `rackmac/api`, `rackmac/text-api`, `rackmac/markdown-api`,
       `rackmac/services-api` and what VIEW-API-A exports. Anything still missing goes on VIEW-API-A's branch (the
       train lets you change its exports) or, if it is not a view thing, into `docs/EXTENSION-API-BACKLOG.md`, never a
       workaround through a private module.
    2. **`set-all-buffers!` goes:** `lang-plain-text.rkt:20,27` stops requiring the module; the extension reads the
       open tabs through the public API (an existing reader, or one SERVICES gave).
    3. **`follow-wiki!`:** `md-links-open` calls `library/wiki-ui.rkt` today. It becomes a command (Open Wiki Link,
       given the target) or a hook the extension calls; the Library keeps the code. Say which in the As-built note.
    4. `text-engine/document.rkt`'s require of `md-engine-inline` (LINT's MD-1 entry) goes; the extension registers its
       engine extension and kinds through VIEW-API-A's registries at load.
    5. **The tests** that require the two modules by path switch to EXT-LOADER's `with-builtin-extensions` helper, by a
       script, in this piece (only the files for these two modules).
    6. **Launch cost:** measure the launch time the extension adds against EXT-LOADER's baseline (KEYSTROKE-AB's
       `launch` mode, A/B against `main`). Over 50 ms (question 7): stop and tell the lead (the fallback is compiling
       first-party extensions into the app).
  - **Not:** MD-2's and MD-3's modules (`md-engine-folds`, `md-engine-styles`, `md-engine-edit`, `md-view`, `md-lists` …);
    `command.rkt`, `editor.rkt`, `frame.rkt`; `view.rkt` (VIEW-API-A's).
  - **Owns:** the two modules (moved), `rackmac/ext/markdown-inline/` (new), `lang-plain-text.rkt` (lines 20 and 27),
    `md-engine-folds.rkt:27` (its empty `(only-in "md-engine-inline.rkt")`, kept for load order before REGIONS made
    hover a list: it goes, with its comment at ~412; otherwise a core module would require a built-in extension),
    `text-engine/document.rkt` (the require only), `library/wiki-ui.rkt` (only to make `follow-wiki!` a command or
    hook), the tests of the two modules, `docs/EXTENSION-API-BACKLOG.md` (what is still missing).
  - **Tests:** the F3 inline tests, `md-links` and link-opening tests, `lang`, `launch-extensions`, `extension-api`,
    `ext-loader-test`, `layers`, the bundle smoke run, the four lints, `command-prompt-lint`; a new test that unloads
    the extension with a note open (`- [ ]` shows as text, a link is plain) and reloads it (boxes and links back).
  - **Done when:** the tests pass with no LOG; `eval.rkt`'s import check passes for the extension; unload and reload
    in a running app as the new test; R1 falls by two (51 → 49); launch within 50 ms of `main`; the As-built note in
    `docs/pieces/MD-1.md` lists what a person sees and what no test drove (the live check after MD-1's train:
    hard-parts §3.8).

- **STYLE-WORDS (S, Sonnet; brief by lead w7c, 2026-12-19, on trial `c11f3aa` (TEXT-API, SERVICES, SWEEP-FAST,
  FIX-FM); starts now from that trial; merges alone in the next train).** The style vocabulary Docling and MD-3b both
  use leaves Markdown's styles module, and becomes public through MD-LIB's door, so MD-3b's extension can use it.
  - **Read first:** hard-parts §3.4's STYLE-WORDS row; INVENTORY's MD-3 edge (`docling-page.rkt` takes 12 names);
    `text-engine/md-engine-styles.rkt:51-113` (the fold: `fx`, `plain-fx`, `apply-role`, `stack->fx`,
    `fx->text-style`, `fx->mark-style`, `heading-text-style`); `docling-page.rkt:33-34`; `rackmac/markdown-api.rkt`
    (MD-LIB's module and how it contracts) and `docs/pieces/TEXT-API.md` (bare struct readers, contracted functions).
  - **Do, one commit each:**
    1. **The move:** lines 51-113 become `rackmac/text-engine/role-styles.rkt` (engine core, GUI-free), unchanged but
       for its header. `md-engine-styles.rkt` requires it and keeps re-exporting what it exported (its users don't
       change in this piece), `docling-page.rkt` requires the new module instead.
    2. **The door:** `rackmac/markdown-api.rkt` exports them (they fold rackmac-markdown's role stacks): the struct's
       readers and `plain-fx` bare, the four functions under contracts. One alphabetical block. Check
       `tools/layers.rkt` lets `markdown-api.rkt` require the new module and that R1 and R2 do not move (a library is
       not a feature).
    3. `tests/surface-themes-test.rkt` and `tests/text-engine-f1-styles-test.rkt` take them from `rackmac/markdown-api`.
  - **Not:** anything else in `md-engine-styles.rkt` (MD-3b moves it); `docling-page.rkt` beyond its require;
    `api.rkt`, `text-api.rkt`.
  - **Owns:** `text-engine/role-styles.rkt` (new), `md-engine-styles.rkt` (the cut and a require), `docling-page.rkt`
    (the require), `markdown-api.rkt` (the block), the two tests, `api-contract-lint-test`'s targets if the door needs it.
  - **Tests:** the two tests, the F1 style tests, the Docling page tests, `markdown-api-test`, `surface-themes`,
    `api-contract-lint`, the four lints, `command-prompt-lint`.
  - **Done when:** they pass with no LOG; `md-engine-styles.rkt` is 60 lines shorter; R1 51, R2 15, R3 58 unchanged;
    a one-line As-built in `docs/pieces/STYLE-WORDS.md`.

- **ENGINE-LANGUAGE-lite (S, Sonnet; brief by lead w7c, 2026-12-19, on trial `c11f3aa`; starts now; merges alone,
  before MD-2 starts).** The two registries a Markdown or code Language needs become public, with unload; the rest
  of ENGINE-LANGUAGE (the tab-engine registry, `lang-plain-text.rkt`'s body) is wave 9's.
  - **Read first:** hard-parts §3.6's row; `lang-plain-text.rkt:41` (`register-engine-language!`, its `#:kind` and
    `#:entered`), `recovery.rkt:427` (`register-backup-restorer!`), their callers `lang-markdown-engine.rkt:36,44`
    and `lang-code-engine.rkt:59-62` (code's own `register-undo!` is the pattern), `docs/pieces/SERVICES.md`.
  - **Do:** `rackmac/services-api.rkt` (SERVICES' door: one alphabetical line each) exports `register-engine-language!`
    and `register-backup-restorer!` under contracts, each recording an `owner.rkt` undo (an unregister in its own
    module, added next to the define, never near `lang-plain-text.rkt:20-27`, which MD-1 edits). `engine-mode-name?`
    as a read. `lang-code-engine.rkt` drops its hand-written undo for the wrapper's.
  - **Not:** `engine-extensions.rkt`, `document.rkt`, `view.rkt` (VIEW-API's); `lang-plain-text.rkt` lines 1-30.
  - **Owns:** `services-api.rkt` (its lines), `lang-plain-text.rkt` (the unregister only), `recovery.rkt` (the
    unregister only), `lang-code-engine.rkt` (the undo), a test case in `services-api-test` (an extension registers a
    Language and a restorer; unload removes both).
  - **Tests:** `services-api`, `lang`, `recovery`, the code-engine tests, `extension-api`, the four lints,
    `command-prompt-lint`. **Done when:** pass, no LOG; R2 15, R3 58; As-built in `docs/pieces/ENGINE-LANGUAGE-lite.md`.

- **VIEW-API-B (M, Opus; brief by lead w7c, 2026-12-19; starts after MD-1's train AND CURSORS slice 1 have merged
  (all three own `view.rkt`); swept and merged in one train with MD-3a, which may change B's exports on its branch).**
  The rest of what Markdown's view side needs, so MD-3 moves without a private require: gutter kinds, line styles and
  page looks (A's note §§ that deferred them), **the edit slots** (hard part 2) and **the inactive-pane hook**.
  - **Read first:** VIEW-API-A's brief above (B's names), `docs/VIEW-API-DESIGN.md` and `docs/pieces/VIEW-API-A.md`;
    CURSORS' design note (`docs/MULTI-SELECTION-DESIGN.md`) and As-built: **the planner's per-range call it settles
    is the registry's signature** (answered 2026-12-19: per range on one shared state, last range first, answering
    `(cons edits caret)` or `#f`; joined in one transaction; any overlap refuses the whole keystroke); `view.rkt:203-216` (`delete-planner`, the three clipboard filters,
    `view-clipboard-owner`), `md-engine-edit.rkt:29, 874-899, 1041-1042`; `document.rkt` where it names Markdown:
    `markdown-deriver` and `'md-inline` (~726-740), `md-view-effect`, `state-md-view`, the tab local `'markdown-view`
    and the hook `'markdown-view-changed` (~705-722), and the Formatted copy at ~549.
  - **Do, one commit each:**
    1. **A design note first** (a B section of `docs/VIEW-API-DESIGN.md`; send the lead its path and wait): per slot,
       the registry key (the state's view kind), the dispatcher, the undo, the cost on a keystroke in a 300 KB note.
    2. **The edit slots become registries:** an edit planner (CURSORS' per-range shape), copy and paste filters, a
       "copied" listener, and a public read of `view-clipboard-owner`, each keyed by the **document kind** (`'markdown`;
       a planner answers `#f` where it does not apply, as in Source today), timed and guarded as A's are, with an
       `owner.rkt` undo. Several planners for one kind are tried by priority, the first non-`#f` wins; a planner that
       raises **refuses the edit** and is reported (falling back to the raw edit would delete hidden markup). The
       single slots and their setters go.
    3. **The pane mode:** one registration per document kind says how a pane's mode is read from a state, which
       effect switches it, and what an inactive pane in that mode shows (the deriver: which providers it skips).
       `document.rkt` stops naming `'md-inline`, `markdown-deriver`, `md-view-effect` and `state-md-view`; the note
       says what becomes of the `'markdown-view` local and hook (kept as Markdown's own, registered by MD-3a, is fine).
       Markdown's registration stays in core for now in its own module (`text-engine/markdown-pane.rkt`, not
       `document.rkt`, so the Done-when grep holds); MD-3a moves it. **A public setter:** one contracted call,
       `(set-buffer-note-view! tab view)`, builds `note-view-transaction` and dispatches it, so MD-3a's extension
       never needs `doc-dispatch!` (`text-api` exports only the reads).
    4. Gutter kinds, line styles, page looks (`register-gutter-kind!`, … as A's brief item 2), with the same pixel test.
  - **Not:** the Markdown modules (MD-3a/c move them); `command.rkt`, `editor.rkt`, `frame.rkt`; `view.rkt` beyond
    the slots and the registry paths.
  - **Owns:** `view.rkt` (the slots), `document.rkt` (the pane-mode lines and ~549), `md-engine-edit.rkt` (its two
    setter lines and its owner read only), `api.rkt`/`buffer-api.rkt` (a B view section, contracted), `view-kinds.rkt`,
    the note, `tests/extension-view-api-test.rkt` (B's cases).
  - **Tests:** the new cases (an extension's planner and filters run only in its kind's views and go on unload; a
    second pane of a kind with a registered pane mode shows what the deriver says), the F0-F3 view tests, the
    hide-markup edit tests, CURSORS' test, `extension-api`, `api-contract-lint`, the four lints, `command-prompt-lint`.
  - **Done when:** pass, no LOG; `grep -n "md-\|markdown" text-engine/document.rkt` shows only the requires MD-3
    removes; KEYSTROKE-AB no slower than `main` beyond its A/A spread (15 rounds, formatted and plain); R2 15, R3 58,
    R5 not raised; As-built in `docs/pieces/VIEW-API-B.md`.

- **MD-2 (M, Sonnet; brief by lead w7c, 2026-12-19; starts after MD-1's train and ENGINE-LANGUAGE-lite have merged;
  beside VIEW-API-B and MD-3a, with the seams below).** Lists, formatting commands, tables, the toolbar, the
  Language's registration and Promote/Demote become one first-party folder extension.
  - **Read first:** MD-2's row; INVENTORY's MD-2 edges; `docs/pieces/MD-1.md` (the pattern, the test script),
    `EXT-LOADER.md`, `ENGINE-LANGUAGE-lite.md`, `SERVICES.md` (the kind predicates).
  - **Do:**
    0. **First, split `md-view-commands.rkt`** (Fable's review, 2026-12-19): it also takes `set-markdown-view!`,
       `remember-markdown-view!` and `markdown-long-note?` from `md-view.rkt` (`:6, 21-42`: Toggle Markdown View, the
       long-note text, the save hook). Those three move into `md-view.rkt` (MD-3a's); the three predicates
       (`markdown-document?`, `markdown-text?`, `markdown-text-editable?`, `:7-19`) stay and move with MD-2;
       `status-defaults.rkt:6` then needs only `md-view.rkt`.
    1. `md-lists`, `md-format` (less the shared four, below), `md-tables`, `md-toolbar`, `md-view-commands` (the
       predicates), `lang-markdown-engine`, `outline-structure` become `rackmac/ext/markdown/` (one folder
       extension: they require each other), requiring only public modules. `md-table-model` is a library that stays
       (public through `markdown-api`).
    2. **The seam with MD-3a (`md-view.rkt` is MD-3a's, and one extension never requires another):** the view read
       (`markdown-view`, in `md-lists` and `md-format`) becomes `rackmac/text-api`'s `buffer-note-view` /
       `state-source-view?` of the tab's state (`#f` for a tab with no engine state counts as `'formatted`, as the
       tab local's default did); `lang-markdown-engine`'s `#:entered markdown-engine-view-open!`
       becomes md-view's own listener (MD-2 edits `md-view.rkt` at that function only: a hook the Language runs on
       entering, ENGINE-LANGUAGE-lite's or an existing one). MD-3a merges after MD-2 and restacks over it.
    3. **Bold, Italic, Strikethrough and Insert Link are shared, not Markdown's** (`md-format.rkt:20-33` dispatch on
       the tab's `inline-format` local; a .docx and a Docling page use them): the four commands and the dispatch stay in
       a small core module (`inline-format.rkt`), and Markdown's own branch (`md-format.rkt:162-166`) becomes the
       `inline-format` local the Markdown Language sets, as `docx-inline-format` does. `docx-format.rkt` requires the
       core module. Unloading Markdown leaves ⌘B working in Word documents.
    3b. **The core requirers that stay** get one line each: `lang-engines.rkt` (its require goes; the extension registers itself),
       `tools/keystroke-ab-worker.rkt` (loads the extension through the helper), `status-defaults.rkt` (its
       `md-view-commands` use only; the view segment is MD-3a's), `document-kind.rkt`'s Markdown uses (SERVICES'
       predicates).
    4. **Tests: a generated commit.** Run MD-1's script over the tests that require these modules (about 116 files,
       28 of which also require `md-view`). On any restack conflict, drop that commit and rerun the script; never
       resolve it by hand.
    5. Launch cost against MD-1's figure (50 ms in all, question 7).
  - **Not:** `md-view`, `md-fold`, `md-engine-*` (MD-3's); `view.rkt`, `document.rkt`; `command.rkt`, `editor.rkt`,
    `frame.rkt` (a missing public reader goes into BACKLOG and to the lead).
  - **Owns:** the seven modules (moved), `ext/markdown/`, the five core lines in 3, `md-view.rkt` (one function),
    the generated test commit, BACKLOG.
  - **Tests:** the list, format, table, toolbar, outline-structure and Markdown Language tests (through the helper),
    `lang`, `launch-extensions`, `extension-api`, `ext-loader-test`, `layers`, the bundle smoke run, the four lints,
    `command-prompt-lint`; a new unload/reload case (Markdown's Bold is gone and back while a .docx keeps ⌘B, Enter
    in a list is plain and back, and a note's backup restores with the extension unloaded: `recovery.rkt:433`'s
    fallback, D3's rule).
  - **Done when:** pass, no LOG; R1 falls by seven; launch within 50 ms of `main` in all; As-built in
    `docs/pieces/MD-2.md` with what a person sees and what no test drove.

- **MD-3a (M, Opus; brief by lead w7c, 2026-12-19; refine its names after VIEW-API-B's note; starts with VIEW-API-B's
  build (cut from B's branch), merges in one train with B, after MD-2).** Folds and the view switch move:
  `md-engine-folds`, `md-engine-view`, `md-fold`, `md-view` become `rackmac/ext/markdown-view/`.
  - **Read first:** hard-parts §3.4's MD-3a row; VIEW-API-B's note section (the pane mode); MD-1's and MD-2's As-built.
  - **Do:** the move, requiring only public modules (`state-source-view?` from `text-api`); Markdown's pane-mode
    registration (B's item 3) moves from core into the extension; `md-view`'s setters become commands (Use Formatted
    View / Use Source View, given the tab), which `templates.rkt:204` and the toolbar call; view memory is enabled
    from EXT-LOADER's launch hook (`app.rkt`'s `enable-markdown-view-memory!` call goes); recents through a hook
    (`library/recents.rkt`'s three names; the `library-api` twin comes later); `status-defaults.rkt`'s view segment
    is registered by the extension; the `'markdown-view-changed` hook (non-public today, `hook-names.rkt:55`) becomes
    public in `hook-names.rkt` if the extension runs it; the view switch uses B's `set-buffer-note-view!`; `document.rkt`'s requires of `md-engine-folds` go. Tests: a generated commit,
    as MD-2's (rerun after MD-2 merges).
  - **Not:** `md-engine-styles` (3b), `md-engine-edit` (3c), `view.rkt`.
  - **Owns:** the four modules, `ext/markdown-view/`, `templates.rkt` (one line), `status-defaults.rkt` (the segment),
    `app.rkt` (the memory call), `document.rkt` (the require), the generated test commit.
  - **Tests:** the fold and view-switch tests, `md-view`, status-bar tests, templates, `launch-extensions`,
    `ext-loader-test`, `layers`, the bundle smoke run, the lints; unload/reload with a note open (folds gone and back;
    the view stays what it was).
  - **Done when:** pass, no LOG; R1 falls by four; launch within budget; As-built in `docs/pieces/MD-3a.md`.

- **MD-3b (M, Opus; after MD-3a's train; cut from `main`).** `md-engine-styles` (730 lines, less STYLE-WORDS' cut)
  joins `ext/markdown-view/` (folds and styles share the view field). Same Read first, Do, Tests as 3a for its file;
  `document.rkt`'s require goes; `docling-page.rkt` is already on `markdown-api` (STYLE-WORDS). **Gate:** KEYSTROKE-AB,
  formatted mode, 15 rounds, 300 KB note: within 10% of `main` and no slower than `main` beyond its A/A spread
  (KEYSTROKE-AB's 7% noise makes 10% thin: report the A/A spread with the result). R1 falls by one.

- **MD-3c (M, Opus; after MD-3b and CURSORS slice 1; cut from `main`).** `md-engine-edit` (1,042 lines) joins
  `ext/markdown-view/` (it takes `hidden-spans` from the styles, 3b's) on VIEW-API-B's edit registries (its planner, filters, copied listener and owner read become
  registrations; its two setter lines are gone since B). LINT's two MD-3 entries close; `document.rkt` requires no
  Markdown module. Tests: the hide-markup edit tests, CURSORS' multi-range edit test, copy/paste with hidden markup,
  generated test commit; KEYSTROKE-AB as 3b. **Done when:** R1 for Markdown is 0 (BACKLOG's run), the row's Done when,
  and the live check after MD-3c and CURSORS (hard-parts §3.8) has its script.

- **TWINS (M, Sonnet; one session, one commit per twin, one sweep; brief by lead w7c, 2026-12-19; starts from trial
  `c11f3aa` (SERVICES reformatted `eval.rkt`'s lists one per line) when a build slot is free; merges alone).** The
  libraries Word, Docling, Tables, Comments and Library use become public, each one re-export module on MD-LIB's mould
  (`docs/pieces/MD-LIB.md`), so wave 9's moves (M2, M4, M7) need no private require. Libraries stay in core (not R1).
  - **Read first:** INVENTORY's "LIBRARY TWINS" row and the table rows for Word, Docling, Tables, Comments, Library;
    `wave9-send-survey.md` (notes folder) lines 47-80; `rackmac/markdown-api.rkt` and `services-api.rkt` (the pattern:
    struct readers bare, functions contracted, one alphabetical line each in `eval.rkt`'s public and attached lists,
    `layers.rkt`'s public rule and `api-contract-lint-test`'s targets).
  - **Do, one commit each, in this order:** `annotations-api.rkt`; `table-api.rkt` (`table/model`, `ops`, `delimited`,
    `formats`, `markdown`, `csv-structure`, `table-codec`); `docling-api.rkt` (the eight `docling/*` modules, plus a
    public `local-remove!` for a tab: SEND-SURVEY's pair); `docx-api.rkt` (the 94 identifiers `docx-lib` gives the Word
    feature modules); `library-api.rkt` (`folders`, `recents`, `wiki`, `search`, `index-facts`, and "a tab now points
    at this path": `set-path!`/`set-name!` as one contracted call; exactly what Library pieces 2 and 3 import from
    piece 1, so the three Library pieces can later run side by side). Each list is computed by `tools/api-backlog.rkt`'s
    `uses-of` over the feature modules, not by hand; each module's header says so, and its test holds the list to the
    backlog as `text-api-test` does.
  - **Not:** moving any feature module; `api.rkt` (R3); `frame.rkt`, `command.rkt`, `editor.rkt`; EXT-LOADER's part of
    `eval.rkt` (the built-in list).
  - **Owns:** the five new modules, their tests (`tests/<twin>-test.rkt`), the four lists' lines, README's extension
    guide (one paragraph per twin).
  - **Tests:** the five new tests, `extension-api`, `launch-extensions`, `api-contract-lint`, `layers`, the four lints,
    `command-prompt-lint`; each twin required together with `rackmac/api`, `text-api`, `markdown-api`, `services-api`
    in one module with no clash (TEXT-API's three-module check).
  - **Done when:** pass, no LOG; R1, R1w, R2 15, R3 58 unchanged; As-built in `docs/pieces/TWINS.md` with each twin's count.

- **FIX-LIVE-1 (S, Sonnet; brief by lead w7c, 2026-12-19, from the live check of waves 6 and 7,
  `live-check-w6-w7-result.md` in the notes folder; base: train `e7b0b9a` (TEXT-API, SWEEP-FAST, FIX-FM, SERVICES; not batch 2, whose
  train failed: its `commands.rkt` hunks sit near `palette-items` but do not overlap); merges in the next train).** The live check's two real findings.
  **Triage (lead):** F4 inserting an indent in `a.py` is right: `.py` opens as Plain Text (Rackmac has no Python
  Language) and the recorded key step `(list 'key "Tab")` is Tab at the new caret, which there is Insert Indent with no
  selection. No line and column in that tab is right too: Plain Text is a prose Language and `status-defaults.rkt:78`
  hides them for prose. Live checks that need a code tab use a Language Rackmac has (`.rkt`, `.js` …).
  - **Do, one commit each:**
    1. **The palette shows what does not apply, dimmed.** `palette-items` (`commands.rkt:~1022`) orders inapplicable
       commands last but never marks them, so Indent List Item outside a list looks like any other row, and a recent
       command that no longer applies sits first, lit. Each item carries whether it applies (a sixth field, past
       what `pick-item-fields` searches); `ui/palette.rkt` draws such a row in the disabled ink (`ui/tokens.rkt`'s
       role for disabled text) and the Explain view says "Does not apply here". Choosing one does what running it by
       key does now (check and keep). `md-lists.rkt:11`'s comment then holds.
    2. **`raco make main.rkt` builds the app.** `main.rkt` reaches `rackmac/app.rkt` only by `dynamic-require`, so a
       live check or bundle built from `raco make main.rkt` ran stale code (`tags.rkt`: "instantiate-linklet:
       mismatch"). Add a `compile-deps` submodule to `main.rkt` that requires `rackmac/app.rkt` (never instantiated
       at run time); check whether the built-in extensions (`ext/*.rkt`, loaded through runtime paths) are then
       compiled too, and if not, say so in the As-built: EXT-LOADER's generated built-in list must carry them.
    3. A line in REGIONS' As-built (§4 row) and `docs/REGION-KEYMAP-DESIGN.md` §7: a repeated key step is the key at
       the new caret, so Tab repeated in a Plain Text tab inserts an indent.
  - **Owns:** `commands.rkt` (`palette-items` only), `ui/palette.rkt` (the row's ink and the Explain line),
    `main.rkt`, the doc lines, a test case in the palette test (an inapplicable command's item says so).
  - **Tests:** the palette tests, `menu-kinds`, `command-args`, `launch-extensions`, the four lints,
    `command-prompt-lint`; for 2, delete `compiled/` of `rackmac/app.rkt` in the worktree, `raco make main.rkt`, and
    show the `.zo` comes back. **Done when:** pass, no LOG; As-built in `docs/pieces/FIX-LIVE-1.md`.

- **MULTI-REPARSE (S–M, Opus; lead w7c, 2026-12-19, from CURSORS' first measurement; after CURSORS slice 1; beside
  MD-1).** Several carets in a Formatted 300 KB note cost 354 ms a keystroke (100 carets) and 276 ms with only two far
  apart: the cost follows the span from the first caret to the last. `structure.rkt`'s Markdown update folds every
  replacement into one `md:covering-edit` and reparses all of it. **Do:** reparse each changed block on its own (one
  covering edit per cluster of nearby replacements) in `structure.rkt` and `rackmac-markdown`, with the change report
  listing each block; the per-range restyle and indents then follow in **MD-3b** (its `md-engine-styles.rkt` restyles
  only the reported blocks). **Tests:** the structure tests, `CURSORS-span.rkt`'s case as a test (two far carets:
  no slower than one caret beyond noise, 15 rounds), the F1 style tests, KEYSTROKE-AB formatted. **Owns:**
  `text-engine/structure.rkt` (the Markdown update), `rackmac-markdown/` (the incremental parse). As-built in
  `docs/pieces/MULTI-REPARSE.md`.
