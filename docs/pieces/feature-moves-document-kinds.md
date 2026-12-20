# Feature moves · Document kinds lane (as built so far)

Lane: Tables, Comments, Docling, Word into `rackmac/ext/`. Prompts: `feature-moves-document-kinds-prompt.md` and
`feature-moves-document-kinds-early-prompt.md` (side-session notes, coordinator `local_df37695d…`). Lead: lead fp.

## Status: on `fp/feature-moves-base` v2 (`7e17aa3`), branch `fp/doc-kinds-v2`

Restacked twice: first onto `bfe5f0f` (`fp/doc-kinds-restack`, superseded), then onto v2, rerunning each
generated move (rule 7). On v2: `b9aa9cd` comments cut, `fd89e68` item 4 (F8 141 / 23,987 = v2's 140 / 23,929 + 1 / 58),
`4ac42de` tables generated, `ef304b9` tables hand, `e44ff0f` comments generated, `2a22a0e` comments hand.
The tool's exit code is 1 on both moves (step 6's known `"/main.rkt"` crash; an earlier "exit 0" was a pipe).

The empty tables and docling cut commits were dropped at the restack (lead fp); this note is their record.
Below, the early-cuts history.

## Early cuts (provisional base)

Branch `fp/doc-kinds-early-cuts`, cut from `fp/doc-kinds-provisional-base` at `2b2e498` (main `ca39c38` with
SHELL-CUT + GATE part 1 `9bf7e54` + ENGINE-CUT commit 2 `8dd5a8b`). The move tool (`tools/move-feature.rkt`) and
`fp/feature-moves-base` do not exist yet, so only rule 7's cut commits are here, in the lane's order. They are to
be restacked onto `fp/feature-moves-base`; the generated and hand commits follow there.

| Commit | Feature | What |
|---|---|---|
| `c6283fe` | comments | `annotation-panel.rkt:16`: `(only-in "date-text.rkt" date-time-string)` in place of `insert-date.rkt` |
| `9f790a2` | tables | empty: nothing left to cut (checked) |
| `e5311a3` | docling | empty: nothing left to cut (checked) |

Word's inline formatting (the early prompt's item 4) is held until the lead says go.

## Base results (step 0)

On `2b2e498`, the lane's named tests (the four greps of the lane prompt, `paste-dispatch`, `md-format-test`,
`menu-kinds-test`: 89 files) and the five lints: **94/94 pass**. No base failure to charge.

## comments (cut `c6283fe`)

- **Cut edge:** `annotation-panel.rkt` → `insert-date.rkt` (Templates). The panel used only `date-time-string`,
  which `insert-date.rkt:8` re-provides from the core `date-text.rkt`. Now required from `date-text.rkt`.
- **Owner undo, already in place:** `define-panel` → `register-panel!` (`panel.rkt:161`, `register-undo! 'panel`);
  its commands through `define-command`; its `status-changed` hook through `add-hook!`. No change needed.
- **Inbound:** only `app.rkt` (the tool's line). Tests that require `insert-date.rkt` themselves
  (`docling-comments-edit-test` sets `current-clock` from it) are unchanged: they name it directly.
- **Tests:** `grep -rln annotation tests` (19) + lints: 24/24. `text-engine-spell-test`'s GUI-wait timing check
  failed once at load 36 and passes alone (timing, not this change).

## tables (cut `9f790a2`, empty)

- Inbound: no module outside the feature requires `lang-table`, `paste-table`, `table-codec`, `table-document`,
  `table-view` or `table/csv-structure` but `app.rkt`.
- `paste-table.rkt:275` `add-paste-converter! … #:priority 100` records `register-undo! 'paste-converter`
  (`paste-dispatch.rkt:21`); its `text-copied` hook goes through `add-hook!`.
- `lang-table.rkt` registers no backup restorer (tables are not an engine Language), so `backup-restorers.rkt` has
  nothing to take. Its menu scope (`frame.rkt` `register-menu-scope!`) and `csv-structure.rkt:443`'s structure
  provider (`text-engine/structure.rkt`) record owner undo.
- Its status segment (`status.rkt:32`) and `define-mode table-mode` (`mode.rkt:68`) record owner undo too. The
  native table view is made per tab by `lang-table.rkt`, not registered at load.
- Outbound, all five files checked: `lang-plain-text`, `frame`, `status`, `document-view`, `document`, `input`,
  `platform`, `paste-dispatch`, `pasteboard`, `buffer-api`, `table/delimited`, `table/model`, `table/ops`,
  `text-engine/structure`, `text-engine/view`, `text-lib` and the shell's modules: all core. No feature file.
- **After the move (hand commit):** `tools/csv-structure-bench.rkt:12`; `platform-lint-test`'s `table-view` entry.
- **Not run yet:** bundle smoke after `tables` (risk 1, second proof): needs the move.

## docling (cut `e5311a3`, empty)

- Both leftovers the lane prompt names are already cut by ENGINE-CUT: `docling-page.rkt:33` takes its style
  names from `text-engine/role-styles.rkt`; `lang-docling.rkt:16` registers its restorer with
  `backup-restorers.rkt`.
- Inbound: only `app.rkt` requires `lang-docling.rkt`; the other ten files are required only inside the feature.
- Outbound: `docling/*`, `annotations.rkt`, `lang-plain-text.rkt`, `headings.rkt`, `doc-style.rkt`,
  `text-engine/*`: core. **No `table/*` file** (the lane prompt lists `table/model.rkt` and `table/docling.rkt`;
  grep finds neither in Docling's files). No Tables or Comments file, so F5 with either left out holds.
- Two comments in `docling-page.rkt` (`:155`, `:173`) mention `md-engine-styles.rkt` as history; left as they are.
- **After the move (hand commit):** `tools/docling-render.rkt:21`; `extension-api-test` loader only (drop its static
  require of `lang-docling.rkt`).

## Tests at the tip

Named set + lints at `e5311a3`: 93/94 at load ~74; `docling-structure-law-test` hit the 240 s timeout (188 s on
the base at lower load) and passes alone with `--timeout 900` (load ~47). So the tip is 94/94 with that rerun.

## Not checked here

- `tests/migration-test.rkt` is not in this base (GATE part 2), so no F1–F3 ratchet was run or lowered.

## Live-check list (no test drives these)

- Opening a `.csv` and a `.docx` in `Rackmac.app` (the Library lane's smoke-check registry is not in this base).

## Word's inline formatting (early prompt item 4; taken over from ENGINE-CUT commit 6)

- **New core module `rackmac/inline-format.rkt`** (layer `features`): Bold, Italic, Strikethrough, Insert Link and
  the Format menu's scope, keyed only on the Language's `inline-format` local (`inline-formatter`,
  `has-inline-format?`, `inline-formattable?`). Names, keys, menu orders and help unchanged.
- **`md-format.rkt`** keeps Markdown's side: `md-inline-format` (`'strong 'emph 'strike` through
  `md-toggle-emphasis!`, `'link` through `md-insert-link!`: Formatted asks the address, Source wraps or selects).
  Inline Code stays Markdown's (`#:when markdown-text-editable?`) and calls `md-toggle-emphasis!` directly, off the
  link path. It no longer requires `frame.rkt`.
- **Markdown's Language** (`lang-markdown-engine.rkt`): `(inline-format . ,md-inline-format)` in `markdown-mode`'s
  `#:locals`; two require lines added (`md-format.rkt`, `inline-format.rkt`).
- **Layer choice (option A, sent to lead fp):** `docx-format.rkt` is `formats` (rank 5) and may not require a
  `features` module, so its empty require of `md-format.rkt` is deleted, not repointed. Each Language that names the
  local requires the core module: `lang-markdown-engine.rkt`, `lang-docx.rkt`, `lang-docling.rkt`. (Option B, not
  taken unless the lead says: `inline-format.rkt` in the shell list, `frame.rkt` registering the Format scope.)
- **Lints:** `layer-lint-test`: MD-2's `md-format.rkt -> frame.rkt` entry removed with the edge (R2 15 -> 14).
  `command-prompt-lint-test`: `("rackmac/md-format.rkt" insert-link)` removed. R4 reads 11 **only because the lint
  no longer sees the prompt** (reached through the Language's local); Insert Link was not converted. Its header
  says so.
- **New test `tests/docx-inline-format-test.rkt`:** Word's files and `inline-format.rkt` by path, no `md-*`
  require; a positive control (`docx-format.rkt`, `inline-format.rkt` declared) and every `rackmac/md-*.rkt` plus
  `lang-markdown-engine.rkt` not declared, before and after ⌘B. Mod-b is `toggle-bold` on a `.docx` and bolds the
  run, saved, and toggles back. **Two named exceptions** load with the engine core: `md-heading-state.rkt`
  (`text-engine/document.rkt -> md-engine-styles.rkt`, MD-3) and `md-links.rkt` (`-> md-engine-inline.rkt`, MD-1);
  they go when Markdown moves.
- **Behavior note:** Language locals are inherited (`mode.rkt` `mode-local`), so a child Language of
  `markdown-mode` (none ships; tests make some) now has Bold, Italic, Strike, Link and the Format menu, where
  before `markdown-text?` (exactly `markdown-mode`) gave it none. Inline Code still tests exactly `markdown-mode`.
- `keystroke-ab-worker.rkt . formatted 20` runs (one run, not an A/B).
- **Design change from the prompt (lead fp ruled A, 2026-12-19):** the prompt had `docx-format.rkt:23` require
  the core module; built instead, each Language that names `inline-format` requires it, because the layer lint
  forbids `formats` -> `features` (`docx-format.rkt` is `formats`, `inline-format.rkt` is `features`). No shared file
  edited; R2 15 -> 14 (record for `migration-test`). R4 at 11 accepted (lead fp2); prompts reached through a
  Language's local go on the Closing list.
- **Checks asked by the lead:** `md-format.rkt` compiles without `frame.rkt` (nothing else of it was used);
  `menu-snapshot-test` and `md-engine-commands-test` pass, so Inline Code keeps its Format menu place with Markdown
  loaded. Word's closure (`lang-docx.rkt` + `inline-format.rkt`) loads no `rackmac/md-*.rkt` but the two engine-core
  exceptions above (`text-engine/md-engine-*` files load with the engine too; Markdown's move takes them out).
- **Timing (lead fp's A/B ruling: clean):** `repeat-test` fails on the base too; `code-engine-test` passed 2/2 on
  both trees paired; `docling-structure-law-test` passes alone (`--timeout 1500`).
- **F8 (done at the restack onto `fp/feature-moves-base` `bfe5f0f`):** `inline-format.rkt` is in
  `tools/extension-map.rkt`'s `core-modules`, in the same commit as the module; `migration-test`'s F8 ratchets rise
  by that one module (140 -> 141, 23539 -> 23597 lines), as ENGINE-CUT's five did.
- **At Word's move (risk, Fable reviewer):** once the Languages are extensions, no core module requires
  `inline-format.rkt`, so the first extension to load instantiates it; GATE's rule makes that the app's instance, so
  Bold must survive that extension's unload. Test then: Markdown and Word loaded, unload `markdown`, Bold still
  applies in a `.docx`. Fallback if needed: one require of `inline-format.rkt` in `app.rkt` (lead fp2 allows it;
  say which was used).

## tables (moved; branch `fp/doc-kinds-restack`)

- **Cut:** none left (the empty cut commit was dropped; see "tables (cut …, empty)" above).
- **Move (generated, `4ac42de` on v2):**
  `racket tools/move-feature.rkt --priority 40 tables lang-table.rkt paste-table.rkt table-codec.rkt table-document.rkt table-view.rkt table/csv-structure.rkt`
  6 files into `ext/tables/`, paths rewritten in 20 files (`tools/csv-structure-bench.rkt` included: the tool now
  covers `tools/`), `app.rkt`'s two requires deleted, `main.rkt` at load-order 40. Step 6 (old-path check) crashed on
  a `"/main.rkt"` string literal (known; GATE part 2 fixing); checked by hand: only comments, the extension map's
  names and `platform-lint-test`'s string name the old paths.
- **Hand commit:** `platform-lint-test`'s `table-view` entry -> `rackmac/ext/tables/table-view.rkt`;
  `migration-test` F1 109 -> 103, F3-requires 54 -> 52. `main.rkt` unchanged (no lazy file, no launch function).
- **F5/F6:** pass with `tables` among the built-ins (migration-test's F5/F6 cases). Rule 6: 0.
- **Base issue (fixed by fp2's base v2 `7e17aa3`):** `migration-test`'s F8 failed on `bfe5f0f` (`lang-engines.rkt`
  still listed; F8-lines under-recorded).
- **Bundle smoke after `tables` (risk 1, second proof, ffi `table-view.rkt`): OWED.** Lead fp2 runs it in the train
  once the screen is free (no app launch or `--smoke` from this lane until fp2 says; never against the real home).
- **Live check:** open a `.csv` in `Rackmac.app` (no smoke-check registry in this base).

## comments (moved; branch `fp/doc-kinds-restack`)

- **Cut:** `4e39fe4` (`annotation-panel.rkt` takes `date-time-string` from `date-text.rkt`, not `insert-date.rkt`).
- **Move (generated, `e44ff0f` on v2):** `racket tools/move-feature.rkt --priority 40 comments annotation-panel.rkt`.
  Paths rewritten in 6 tests; `app.rkt`'s require deleted. Step 6 crashed (the known `"/main.rkt"` literal); checked
  by hand: only comments and the extension map name the old path.
- **Hand commit:** `migration-test` F1 103 -> 102, F3-requires 52 -> 51. `main.rkt` unchanged.
- **F5/F6:** pass with `comments` built in. Rule 6: 0. Word's and Docling's comment tests
  (`docx-comments-test`, `docx-review-test`, `docling-comments-edit-test`) now require `ext/comments/annotation-panel.rkt`
  by path, legal beside no loader call.
- **Live check:** View > Show Comments on a `.docx` and on a note; New Comment…; Save Review as Note.

## docling (moved; Document kinds 3, main `305ea44`, 2026-12-20)

- **Cut:** `ae91d36` (from `e180d95`): `table/formats.rkt` becomes a registry (`register-table-format!` with owner
  undo; `registered-formats` a function); `table/docling.rkt` registers Docling's format when required. The nine
  Docling libraries leave F8's core list for Docling's map entry. F9 26 -> 24 (formats.rkt's two Docling requires).
  `table/formats.rkt` keeps its requires of `table/markdown.rkt` and `table/delimited.rkt` (decisions §11: decided when
  F8's final numbers are set).
- **Move (generated, `a4e407e`):**
  `racket tools/move-feature.rkt --priority 40 docling docling-document.rkt docling-edit.rkt docling-kinds.rkt docling-kv.rkt docling-open.rkt docling-page.rkt docling-picture.rkt docling-source-page.rkt docling-table.rkt docling-view.rkt lang-docling.rkt docling/check.rkt:model/check.rkt docling/floats.rkt:model/floats.rkt docling/format.rkt:model/format.rkt docling/json.rkt:model/json.rkt docling/markers.rkt:model/markers.rkt docling/model.rkt:model/model.rkt docling/structure.rkt:model/structure.rkt docling/sync.rkt:model/sync.rkt table/docling.rkt:model/table.rkt`
  Exit 0: 20 files, paths rewritten in 50 files (`tools/docling-render.rkt` included), `app.rkt`'s line deleted,
  old-path check clean. Looked at once: `model/table.rkt`'s `"model.rkt"` (the core table model) became
  `"../../../table/model.rkt"`, not Docling's own `model/model.rkt`; `formats.rkt` likewise.
  The tool's "fix by hand" list, left as is: `tools/move-formats.rkt` (wave 5's record of older moves, history) and
  `migration-test`'s F9 classifier naming `table/docling.rkt` and `^docling/` (dead names now; the map still classes
  them as Docling's).
- **Hand commit:** `ext/docling/main.rkt` without `model/table.rkt`, so loading Docling does not pull in
  `table/formats.rkt`, `delimited.rkt` and `markdown.rkt` at launch (whoever needs table formats requires it; today
  only tests). `tools/layers.rkt`'s `pure-support` loses `docling/markers.rkt` and `docling/floats.rkt` (they class as
  ext like their neighbours). Rule 6: `extension-api-test` loader only (its static require of `lang-docling.rkt`
  dropped; the Docling outline test loads `docling` with `load-builtin-extensions! #:only` and unloads it).
  `migration-test`: F1 94 -> 74, F3-requires 37 -> 36, F9 24 -> 23, F8-lines 22,112 -> 22,111 (`app.rkt`'s line).
  `platform-lint-test`: no Docling entry.
- **F5/F6:** pass with `docling` built in (migration-test, 12 passed). Rule 6: 0.
- **For Closing:** a first require of `model/table.rkt` outside loading records no undo (its format stays
  registered). The Docling view's split-view special cases in `frame.rkt` and `document-kind.rkt`'s names stay
  (hardening items 1 and 4).
- **Owed:** the full sweep and the bundle smoke ride train d (lead fp3). Live check: open a `.docling.json` in
  `Rackmac.app`.

## word (moved; Document kinds 3, main `9fa4014`, 2026-12-20)

- **Cut:** `83a772f`, restacked with Docling's (on `main` since train d): `docx-lib.rkt` walks up to four levels for
  the sibling `rackmac-docx/main.rkt` and requires it by the matching relative string, so it works from `ext/word/`
  with no hand fix; `tests/docx-lib-test.rkt` checks the import is the checkout's file, not the collection.
- **Move (generated, `ca7e1db`):**
  `racket tools/move-feature.rkt --priority 40 word docx-banner.rkt docx-comments.rkt docx-document.rkt docx-format.rkt docx-render.rkt docx-review.rkt docx-theme.rkt docx-view.rkt lang-docx.rkt docx-lib.rkt`
  Exit 0: 10 files into `ext/word/`, paths rewritten in 24 files, `app.rkt`'s `lang-docx.rkt` line deleted,
  old-path check clean. Grep: no module outside `ext/word/` requires `docx-lib.rkt` by its old path.
  `docx-view.rkt` (macOS-only, `NSTextView`) is required statically by `lang-docx.rkt`, so it stays in `main.rkt`;
  not extended here (cross-platform follow-up: F5b, the Word view on the engine).
- **Hand commit:** `tools/layers.rkt:228` loses `docx-lib.rkt` from the libs list (it classes as ext);
  `platform-lint-test`'s `docx-view` entry -> `rackmac/ext/word/docx-view.rkt`; rule 6: `extension-api-test` loader
  only (static `lang-docx.rkt` require dropped; the `.docx` outline test loads `word` with
  `load-builtin-extensions! #:only` and unloads it). `migration-test`: F1 72 -> 62, F3-requires 34 -> 33,
  F9 23 -> 22 (`app.rkt` -> `lang-docx.rkt`), F8-lines 22,115 -> 22,114. Left as is: the F9 classifier's
  `"docx-lib.rkt"` name (dead after the move; the map still classes it as Word's).
- **Bold test:** `tests/docx-inline-format-test.rkt` (Document kinds 2, item 4): Word's files and
  `inline-format.rkt` by path, no `md-*` module loaded, ⌘B makes a `.docx` selection bold. Its probe now looks for
  `ext/word/docx-format.rkt`. **Owed to Markdown's move (item 19):** load `word` and `markdown` through the loader,
  unload `markdown` only, and ⌘B still works (named in the test's header).
- **F5/F6:** pass with `word` built in (migration-test, 12 passed). Rule 6: 0.
- **Owed:** the full sweep and the bundle smoke (ffi `docx-view.rkt`) ride train e (lead fp3). Live check: open a
  `.docx` in `Rackmac.app`, ⌘B on a selection.

## Word's page setting out of the core (hardening item 5, done early; Document kinds 3, 2026-12-20)

- `doc-style.rkt` no longer defines `docx-page-follows-theme` or `docx-page-appearance` and no longer names the
  `docx` kind. `page-paper` asks a small registry, `register-page-paper!` (owner undo), with a plain default:
  the editor surface. `doc-style.rkt` drops its `settings.rkt` require.
- `ext/word/docx-theme.rkt` defines the setting (same name, label, category and default; settings list by name,
  so the Settings dialog's order is unchanged; its stored value is read again when it registers) and
  `docx-page-appearance`, and registers Word's page rule. A person sees nothing change while Word is loaded.
- Tests: `docx-theme-test` and `surface-themes-test` (which now requires `docx-theme.rkt`) show the `.docx` page as
  before with Word loaded; `doc-style-test` checks Word left out (no Word module loaded; a `.docx` kind gets the
  plain default, no error) and that a page rule registered under an extension leaves on its unload.
- `migration-test`: F8-lines 22,114 -> 22,112; F8-modules 137 and F10 42 unchanged (the setting's own
  definition was not counted). `appearance.rkt`'s help text still mentions the Word setting by its label (words a
  person reads, unchanged).
