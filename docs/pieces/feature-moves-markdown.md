# Feature moves: Markdown out of the core, then its move (as built)

Plan 4.1's items 8 (part 1), 15 (part 2) and 19 (Markdown's generated move), one session end to end
(decisions §11). Base: `main` `7d9041d` (train b; train a carries the keyword box as `9d0f552`, train b Spelling's cut). Three things, not two: the core; the `rackmac-markdown/` library
(the pure parser, no editor), shared through the resolver; and the Markdown extension (the editor feature).
The core requires neither.

## Part 1 (item 8)

| Commit | What |
|---|---|
| `9d0f552` (was `52f2394`) | Heading keywords: the configured list lives in a library-level box (`set-heading-keywords!`, `default-heading-keywords`, rackmac-markdown/ast.rkt). `heading-keywords` stays a parameter (default `#f` = the box) so `parameterize` still overrides it. A parameter set by calling it changes only the calling thread's value; the engine's colorers would miss it. |
| `cb63e5f` (was `ef9cff0`, `b3c4ef7`) | `edit`, `normalize-edits`, `apply-edits`, `map-position` → `rackmac-text/edits.rkt`, contracted there; the Markdown library re-exports the same bindings and lists `rackmac-text` in its deps; `patch.rkt` takes them from rackmac-text. Not in `rackmac-text/main.rkt` (rackmac/api has its own `map-position`): required by path. |
| `8b9aa0c` (was `3909589`, `e52aead`) | `document-headings.rkt` → `rackmac-markdown/headings.rkt`, `md-links.rkt` → `rackmac-markdown/links.rkt` (git mv), each its own module, not in `main.rkt`. Core `headings.rkt` defines its own `doc-heading` (every format's outline entry). |
| `7a72966` (was `02ce073`, `4be2617`) | `markdown-structure-provider` → `rackmac/md-structure.rkt` (Markdown's row), registered for `markdown-mode`; the engine's Markdown passes know it by its name `'markdown`; `buffer-api.rkt` and `api.rkt` no longer name it. |
| `477f425` (was `74e9d2f`) | Heading keywords, split (1) of 2: the setting, its sync and hook leave `md-heading-state.rkt`; the library calls listeners (`add-heading-keywords-listener!`) after `set-heading-keywords!` sets the box; Markdown's reparse of open notes is one (`reparse-on-heading-keywords`, owner undo `'heading-keywords-listener`). Library 2's (2) defines the setting under `library/`. |

### Rulings and decisions

- **Heading keywords (lead fp3):** the list's home is the library (default TODO/WAITING/DONE). Library owns the
  setting, its sync and its hook (Library 2's lines) and pushes the list in with `set-heading-keywords!`; Markdown
  never requires Library. **With Library left out, custom keywords fall back to the defaults.**
- **Two `doc-heading` structs.** The core's (`headings.rkt`) is what Word, Docling and the structure outline build;
  the library's (`rackmac-markdown/headings.rkt`) keeps the old name and fields so Library's `index-facts.rkt`
  repoints by path alone. Renaming the library's is open (lead).
- **No Markdown headings provider** (corrects the brief's part 1 item 2, "Markdown registers its headings
  provider (`register-headings-provider!`)"): Markdown never had one. Its Outline comes from its structure provider
  through `headings.rkt`'s `structure-headings`, so none is registered.
- **No value crosses the two `doc-heading` structs** (lead's condition, checked by grep): the only app module that
  builds the library's is `library/index-facts.rkt`, which turns each into its own `heading-fact` locally and never
  requires core `headings.rkt`; `md-structure.rkt` takes only `inlines->text`; `lib-outline-test` and
  `outline-engines-test` take the library's under an `md:` prefix and convert. No producer or consumer of the core's
  (Word, Docling, `structure-headings`, `library/outline.rkt`) imports the library's.
- **The structure provider is not on Markdown's door yet.** `markdown-api.rkt` is core until the move, and
  requiring `md-structure.rkt` from it would be an F2 edge. An extension asks `(structure-provider-for
  'markdown-mode)`, which `rackmac/api` has. A person's code that took `markdown-structure-provider` from
  `rackmac/api` changes (for Closing's README).
- **F1 +1 until the move:** `md-structure.rkt` joins Markdown's row (coordinator's ruling: expected, not red).
  Writing tools' `md-spell-mask.rkt` does the same when Spelling's cut lands.
- **`ext/matters.rkt:14`** (coordinator): keeps requiring `markdown-api.rkt`; the move tool rewrites it to
  `ext/markdown/api.rkt`; Matters is left out together with Markdown (rule 4). Nobody hand-edits it.

### Forwarders (pure re-exports; no lane may require one; each deleted in part 2)

| Old path | Forwards to | For (holder) |
|---|---|---|
| `rackmac/document-headings.rkt` | `rackmac-markdown/headings.rkt` | `library/index-facts.rkt` (Library 2) |
| `rackmac/md-links.rkt` | `rackmac-markdown/links.rkt` | `library/wiki-ui.rkt` (Library 2) |

Both stay on `tools/extension-map.rkt`'s core list until deleted.

### Counts

- F1 82 → 83 (`md-structure.rkt`; the base's 82 already counts Spelling's `md-spell-mask.rkt`). F2 1 (unchanged).
  F8-lines 24979 → 24734 (`9da027f`, measured on train b). layer-lint R2 8 → 7.
- Core modules requiring `markdown-lib.rkt` (grep, F9 not yet on main): 13 at the base → 9 (`git grep -l`, comments included).
- Keystroke A/B (`tools/keystroke-ab.rkt --rounds 10`, 300 KB note; A = `7d9041d` in its own worktree, B = `c0cc7c8`; B per round against the mean of A and A'):
  formatted exit 0, A 3.880 / B 3.788 ms, B leads 7 of 10, median B - A -28.8 µs; plain exit 0, A 1.630 / B 1.627 ms,
  B leads 6 of 10, median B - A -7.8 µs. Neither side leads 8 of 10, so no change by the 8/10, >0.2 µs rule.

### Owed

- One formatted keystroke A/B (Fable's change 4): after train b merges, under the sweep lock; A = my own worktree at train b's `main`, B = my train-c tip; real only if one side leads 8 of 10 rounds by more than 0.2 µs.
- Done: the bundle smoke on `74e9d2f` (with `ef9cff0`'s library-to-library relative require
  `../rackmac-text/edits.rkt`): `build-mac-app.rkt --smoke` exit 0, fresh `RACKMAC_HOME`, `~/.config/rackmac`
  listing unchanged.
- Until Library 2's (2) lands, `lib-index-test:416` fails on the one check that changes the setting.

## Part 2 (item 15)

On `main` `305ea44` (train c: part 1 and Library's keyword half). One commit:

- `text-engine/md-engine-{edit,folds,inline,styles}.rkt`, `md-heading-state.rkt` and `markdown-api.rkt` take
  `rackmac-markdown/main.rkt` by relative path. `markdown-lib.rkt` (the sibling-or-collection gateway) is deleted:
  the bundle and CI install the four packages side by side, so the relative path holds there (part 1's bundle smoke).
  `tools/layers.rkt`, migration's format list, the map's core list and `docs/DEVELOPMENT.md` stop naming it.
- `heading-state-keyword-list` is gone (Library reads its own list); `md-heading-state.rkt` reads `heading-keywords`.
- The smoke's "markdown" line: `lang-markdown-engine.rkt` registers it in `smoke-registry.rkt`; `smoke.rkt` no
  longer requires the library. `tests/smoke-test.rkt` requires that Language (app.rkt does in the app).
- `ext/text-tools/selection-tools.rkt`: its `md-doc.rkt` require was unused; dropped (no Language local needed).
- `library/index-facts.rkt:17` takes `rackmac-markdown/main.rkt` and `headings.rkt` (Library's repoint, one line,
  lead fp3's yes); the `document-headings.rkt` forwarder is deleted.
- **Still standing:** the `md-links.rkt` forwarder, for `library/wiki-ui.rkt:12` (Library's file; it leaves when
  wiki-ui is repointed, at Library's move or train e).

Counts: F8-modules 147 -> 145, F8-lines 24691 -> 24655, F9 26 -> 25, F1 84 (unchanged; falls at the move), F2 1.

## The eval.rkt cut

`c67a03b` + `bb14a5e` (train e): `markdown-api.rkt` leaves eval.rkt's pre-attached list; an extension gets the app's
instance through the resolver on first use. F8-lines - 2.

## Markdown's move (item 19)

Built on `main` `fd4bebd` (train e) as `d792cab` + `d607d3f`, then restacked on train f's tip `f41719c` (Code
languages, and rule 6 reading files as s-expressions) as `0a7f5de` (the tool re-run) + `d3c1aab` (the hand commit;
README and migration's ratchet lines merged with Code languages'). Two commits (rule 7):

- **Generated** (`racket tools/move-feature.rkt --priority 40 markdown ...`): 22 files into `rackmac/ext/markdown/`:
  the map row's 17 (the five `text-engine/md-engine-*` drop their folder), plus `md-doc`, `md-outline`,
  `md-table-model`, `md-heading-state` and `markdown-api.rkt` as `api.rkt` (rule 4's door, `rackmac/ext/markdown/api`).
  95 files rewritten, app.rkt's ten requires deleted, `ext/markdown/main.rkt` written (every file but `api.rkt`).
- **Hand:**
  - The map: the four core-list modules and `markdown-api.rkt` join Markdown's row; they and `md-links.rkt` leave
    the core list. The `md-links.rkt` forwarder is deleted (nothing names it after Library's move).
  - Launch: app.rkt's `(enable-markdown-view-memory!)` is a function on `'launch-enable` in `md-view.rkt` (rule 5).
  - Rule 6: `markdown-api-test` is split; the loader cases (an extension requires the door, the same instance, the
    private list, `rackmac-markdown/` in an extension, the bundle's names) are `markdown-api-loader-test.rkt`, which
    requires no Markdown module and builds its require forms with `format`. `services-api-test`,
    `session-reload-test` and `smoke-test` drop their static `lang-markdown-engine` require (the loader loads
    Markdown there). `text-api-test` required Markdown's view modules and called `load-init!`: two Markdowns once
    Markdown is an extension (its view test failed on the field `md-styles`). Its part 2 (the view a state is shown
    in, three cases) is now `text-api-view-test.rkt`, static only; text-api-test is loader only. Migration's rule-6
    grep did not see it: its require pattern stops at one level of nested parentheses, and that file's require has
    `(only-in (submod ...))`. Reported to the lead, whose rule 6 now reads files as s-expressions (`f41719c`); under it,
    rule 6 is 0 on this move. `ext-loader-test` loads Markdown with Matters.
    The door-fronted list (`tools/layers.rkt`, its test case) is gone: both modules are Markdown's.
  - Paths the tool lists: `platform-lint-test` (`md-links-open.rkt`), `note-view-registries-test`,
    `services-api-test`, `text-api-test`, `matters-test`, `api-backlog.rkt`, `autosave-measure.rkt`,
    `keystroke-ab-worker.rkt` (new path first, the old one kept for a base tree). `layer-lint-test` loses the five
    md-engine placements and the md-engine-styles -> md-heading-state edge (R2 7 -> 1, measured on both trees).
    `docx-inline-format-test` lists `ext/markdown/`'s files; its md-heading-state exception is gone.
  - Stale "markdown-api": `api-contract-lint-test`'s canary match (it would have stopped running), `services-api.rkt`,
    `role-styles.rkt`, `matters.rkt`, the door's own header, the README's extension section. eval.rkt's comments name
    none. `MARKDOWN-API-DESIGN.md` gets a line saying where the module is now; the other dated notes stay as written.
- **Dependents:** Matters requires the door, so Matters depends on Markdown. With `RACKMAC_BUILTINS=-markdown` the
  loader records `("matters" "markdown")` as left out, nothing fails, and the smoke passes. Library takes only
  `rackmac-markdown/` (no `ext/library` -> `ext/markdown` edge).

Counts, from a whole-tree make and migration on both trees (base `fd4bebd`, then the move). On `f41719c` the same
falls, measured: F1 25 -> 8, F3-requires 18 -> 8, F3-launch-calls 1 -> 0, F8-modules 135 -> 129, F8-lines 22045 ->
21477, F9 17 -> 0; F2 0, F10 41, rule 6 0 unchanged.

| Ratchet | Before | After | Why |
|---|---|---|---|
| F1 | 30 | 13 | - 17: Markdown's row (12 rackmac/ modules and the five md-engine-*) |
| F3-requires | 19 | 9 | - 10: app.rkt's Markdown requires |
| F3-launch-calls | 1 | 0 | - 1: the view memory is a `'launch-enable` function |
| F8-modules | 135 | 129 | - 6: markdown-api, md-doc, md-heading-state, md-outline, md-table-model; md-links deleted |
| F8-lines | 22073 | 21505 | - 568: those six (557) and app.rkt (11) |
| F9 | 17 | 0 | - 17: app.rkt -> ten Markdown modules; markdown-api -> main, links; md-doc, md-heading-state, md-outline, md-table-model -> main; md-links -> links |
| F2 | 1 | 1 | unchanged |

Keystroke A/B (formatted, 10 rounds, `fd4bebd` against `d607d3f`, under the sweep lock; exit 0): A 3.540 ms, B 3.547
ms a keystroke, A/A spread 0.071 ms. A leads 6 rounds, B 4: neither leads 8 of 10, so no change (the lead's rule).

Bundle smoke on `d3c1aab` (`racket tools/build-mac-app.rkt --smoke`; exit 0, `ok`): 15 folder built-ins, markdown 107
registered, matters 6 ("Show Matters ran, ... a reload loaded both again"), the markdown check "rackmac-markdown parsed
a note"; the real `~/.config/rackmac` unchanged. Test set on `d3c1aab`: 167 test files and the rackmac-markdown and
rackmac-text test folders, each `raco test` exit 0.
