# Feature moves · Library lane: As-built (early cuts; 2026-12-19)

Branch `claude/library-early-cuts-b0672f`, cut from `fp/early-cuts-base` at `d12f671` (main `ca39c38` with
SHELL-CUT, GATE part 1 `9bf7e54`, ENGINE-CUT commit 3 `b2a4c8b`). The move tool (GATE part 2, step 8) did not
exist yet, so this branch holds only rule 7's **cut commits** (hand-written, files where they sit) for Export,
Publishing and Library part 1. It is restacked onto `fp/feature-moves-base` later.

## Step 0: what already failed on the base

The named tests on `d12f671` before any cut: `racket tools/sweep.rkt --jobs 3`, 70 files: every test that
requires a lane file (the lane prompt's grep), every test that names Quick Open, `smoke-test`, `tags-ext-test`,
`matters-test`, `extension-api-test`, `settings-provenance-test` and the lints (`layer-lint`, `api-contract-lint`,
`command-prompt-lint`, `platform-lint`). `migration-test` is not on this base (GATE part 2's). **67 of 70 passed.**
Three failed on the base; a cut is judged by "the same failures, same messages":

- `smoke-test` :53 and :71: expected strings stale against GATE part 1. The builtins line now prints
  `matters (6 registered)`, not `matters.rkt (…)`, and a broken init reads `init failed: …`, not `init.rkt
  failed`. GATE's file, not fixed here. A failed check ends its test-case, so on this base `smoke-test` gives
  **no pandoc coverage**: `smoke-registry-test` carries step 1.
- `lang-pollen-test` :162 ("present: taking Pollen away again removes the Language"): steady (in the sweep and
  twice alone), not timing. Counted against Publishing; not debugged.
- `code-engine-test` :476: timing (median 20.0 ms against a 20 ms budget, load about 30). A/B rule.

## 1. Export's cut, part 1: the smoke-check registry (`f6ce148`)

- **New core module `rackmac/smoke-registry.rkt`** (Pure, owner undo): `register-smoke-check! name thunk`,
  `smoke-check-names`, `smoke-check-registered?`, `run-registered-smoke-checks`. A thunk returns `(list ok?
  detail)`; a run gives `(list name ok? detail)`, as `smoke.rkt` prints its checks. A check that raises or
  answers wrongly fails with a reason. Registering a name again replaces it in place. Pure by its header, so it
  needs no `tools/layers.rkt` entry; not on the private list.
  **For `migration-test`'s F8 list (core modules added by the fast path): `rackmac/smoke-registry.rkt`.**
- **`pandoc.rkt` joins it** with `"pandoc"`: the same ok rule (found, by absolute path) and the same detail
  strings as `smoke.rkt`'s `check-pandoc`, so the switch below changes no output.
- `smoke.rkt` is unchanged (GATE part 2 edits it now) and still requires `pandoc.rkt` and runs its own
  `check-pandoc`. `office.rkt:8` keeps `library/wiki.rkt` until step 3.
- Export's inbound edges on this base: `app.rkt` (`office.rkt`, `pdf-export.rkt`, deleted by the tool) and
  `smoke.rkt` (`pandoc.rkt`, below). No other module requires an Export file.
- Test: `tests/smoke-registry-test.rkt` (pandoc registered and answering as the smoke does; an extension's check
  goes on unload; a raising or wrong check fails with a reason; a name registered twice is replaced).

**Later, in Export's move (after restacking onto a base with GATE part 2), not done here:**
`smoke.rkt` stops requiring `pandoc.rkt` (its require line `:12`, `check-pandoc` `:147ff`) and runs
`run-registered-smoke-checks` after its own checks instead. The **default smoke (no built-in left out) fails when
`(smoke-check-registered? "pandoc")` is false**, so a bundle where Export did not load cannot pass with one line
fewer; with `export` (or `library`, which Export depends on) left out on purpose by `RACKMAC_BUILTINS`, the missing
line is expected. From then on the loader loads `pandoc.rkt` as part of `ext/export`, so `app.rkt` needs no line.
`smoke-test`'s pandoc cases then need the loader (rule 6: `smoke-test` is "loader only").

## 2. Publishing's cut: nothing left to cut

Only `app.rkt` requires a Publishing module (`:42, :49-51`; the tool deletes those lines). Publishing's own
requires that leave the feature: `scribble-preview.rkt` → `library/folders.rkt` (step 3 repoints it to
`library/api.rkt`), and `lang-pollen.rkt` → `code/colorers.rkt`, `lang-code-engine.rkt`, `lang-scribble.rkt` →
`code/colorers.rkt` (the Writing tools lane's `code-languages` cut repoints those). No launch calls. No commit.
Base failure carried by this feature: `lang-pollen-test` :162 (step 0).

## 3. Library's cut, part 1 (commit "LIBRARY-CUT 1")

The pieces that touch no ENGINE-CUT commit 6 line. Files stay where they are; the tool moves them later.

- **`rackmac/library/api.rkt` (new): the Library's door** (rule 4). It exports only what the five dependents
  compile against: everything `library/index-api.rkt` exports, with its contracts (the index queries,
  `library-folders`, `new-note!`; Tags, Matters, a person's `init.rkt`), `library-folder-paths` (Matters, Scribble
  preview), `selected-library-folder`, `confirm-add-folder-first?` and `sanitize-note-filename` (Templates, so part
  2 adds nothing), and `wiki-export-text` (Export). **Not** recents' or wiki links' names: their only outside users,
  `md-view.rkt:11` and `md-links-open.rkt:8`, go through core registries in ENGINE-CUT's commit 6.
- **Repointed to it:** `office.rkt` (`wiki-export-text`, was `library/wiki.rkt`), `scribble-preview.rkt`
  (`library-folder-paths`, was `library/folders.rkt`), `ext/tags.rkt` and `ext/matters.rkt` (both keep
  `rackmac/api` for the rest). Their "as an outside author would" comments and the import checks in
  `tags-ext-test` and `matters-test` now allow `../library/api.rkt`. **`templates.rkt:18` is left for part 2**
  (ENGINE-CUT edits that file now).
- **Matters is a real dependent of Library:** it calls `library-folder-paths` instead of `(setting-ref
  'library-folders)` (`:58`, `:201`), which closes its "API gap M1". With Library left out it will fail to load
  instead of logging "unknown setting".
- **`api.rkt` no longer exports the Library index** (its require of `library/index-api.rkt` and the
  `(all-from-out …)` with its comment). `api-contract-lint`'s bare list loses the Library's struct-accessor group (R3
  falls by those 39). `extension-api-test` requires `library/api.rkt` statically for the index checks (it already
  required `library/index.rkt`; at Library's move it goes "loader only", lane prompt's table), and gains a check
  that an extension writing `(require rackmac/library/api)` loads through `load-extension!` and gets the app's own
  index (the same binding, the open index's notes).
  **For Closing's README rewrite:** a person's `init.rkt` or extension that used `library-index-*`,
  `index-note-*` (etc.), `library-folders` or `new-note!` from `rackmac/api` now adds `(require
  rackmac/library/api)`. Docs that describe them as `rackmac/api`'s: `docs/PLATFORM-DESIGN.md`,
  `docs/COMMAND-ARGS-DESIGN.md`, `docs/PROFESSIONAL-TOOLS-DESIGN.md` (README names none).
- **`quick-open-fallback!` moved to a new core module `rackmac/quick-open.rkt`** with `project-root` and its
  skip list, gone from `commands.rkt` with no re-export. `commands.rkt`'s Quick Open and `library/folders.rkt`'s
  both call it there. **No Library or Templates file requires `commands.rkt` now.** `folders.rkt` used that require
  also to load after `commands.rkt`, so its `quick-open` redefinition wins and `builtin-command-names` stays clean;
  `app.rkt` requires `commands.rkt` before every Library file, and once Library is an extension the loader runs
  after the core. New `tests/quick-open-test.rkt` requires `app.rkt` first and checks the Library's Quick Open is
  the live one, and `project-root`.
  **For `migration-test`'s F8 list: `rackmac/quick-open.rkt`.** (Features layer by default; it needs no
  `tools/layers.rkt` entry.)
- **The three single slots have owner undo** (`frame.rkt`): `register-sidebar!`, `register-start-screen!`,
  `set-file-drop-handler!`. One an extension fills while it loads goes back to the earlier value when it unloads,
  and only if nothing replaced it since (a reload's fresh registration is never wiped). None of the three is in
  `recents.rkt` or `wiki-ui.rkt`, so none is left for part 2. A `for-test` submodule reads the slots; new
  `tests/frame-slots-test.rkt`. Reloading Library into an already-built frame is still F6's question at the move
  (the frame reads the sidebar slot once).

**Tests changed with it:**
- `rackmac/api` and `library/folders.rkt` no longer bring `commands.rkt` in, so three tests that check its commands
  without requiring it now require it, first, as `app.rkt` does: `ext-loader-test` (Quit), `matters-test` (Undo),
  `lib-sidebar-test` (Show Toolbar, Save All).
- `command-prompt-lint` names `quick-open-fallback!` among the prompting callees. The lint follows calls within a
  module only, so moving the picker out of `commands.rkt` would otherwise have dropped `commands.rkt`'s Quick Open
  from R4 while it still prompts from its body. **R4 stays at 12.** (The lint's "quick-open" entries stay too.)
- R3 (`api-contract-lint`): 58 named bare exports on the base, 19 now.
- Results: the step-3 run (158 files: step 0's 70, every test whose compiled closure has a changed module, the new
  ones) and a rerun of the 16 touched files. Failing, all as on the base: `smoke-test`, `lang-pollen-test`,
  `code-engine-test` (timing), and three found by this wider run and checked on a clean `d12f671`:
  `init-test` :38 and `command-wrap-test` :114, :144, :160 (both fail at the same locations on a clean
  `d12f671`; :114 and :38 read as GATE part 1's names, `filing` for `filing.rkt`; :160's leftover wraps were not
  looked into), `repeat-test` :352 (timing: A/B at the same moment, base 1.79 and 1.63 µs, branch 2.10 and
  1.63 µs; both over the 1 µs budget at load about 30).

**Found, for GATE (not fixed here):** `smoke-test`'s base failure line now reads `matters (12 registered)` where
the base said 6. The 6 more are not Matters' own: in a process that has not loaded the Library index (that test
requires `library/start-screen.rkt`, not `index.rkt`), Matters' require of `library/api.rkt` is the first use of
`library/index.rkt` and its siblings. The resolver instantiates them as the app's, but while Matters is the current
extension, so their registrations (the note source, settings, commands, keys) are counted as Matters', and
unloading Matters would undo them. Through the door `rackmac/api` they were instantiated outside any extension. In
the app nothing changes: `app.rkt` loads `office.rkt`, hence `library/api.rkt` and the index, before the built-ins.
`ext-loader-test`'s "a core module first required by an extension is the app's" probes `rackmac/editor`, which
registers nothing, so it does not cover this.

**Rule-6 list at Library's move, added by this commit:** `tests/quick-open-test.rkt` requires `app.rkt` and
checks that the Library's Quick Open is live, which needs the Library loaded once `app.rkt` drops it (loader, or
check through the built-in); `extension-api-test`'s new static `library/api.rkt` require goes "loader only" with
the rest of it.

**Left for part 2 (needs ENGINE-CUT commit 6, or the move):** `templates.rkt:18` → `library/api.rkt`; the
registries commit 6 makes for recents and wiki links, joined with owner undo; Library's four launch calls
(`app.rkt:75` `enable-recent-tracking!` is in `recents.rkt`; `:82`, `:83`, `:112`) to launch handlers, and
`enable-markdown-view-memory!` if commit 6 leaves it to Library; `tools/paint-snapshot.rkt:15-16` and
`tools/window-render.rkt:41` by hand at the move; the rule-6 tests.

## What no test covered (for the live check)

Nothing a person sees changes. Worth a look at the live check: Quick Open (⇧⌘O) with no Library folder searches
the project folder; with one, the Library. Word export of a note with `[[links]]`. Preview of a `.scrbl` inside a
Library folder runs without asking. The Matters panel with no Library folder says "Add a Library folder to see its
matters."

# Restacked onto `fp/feature-moves-base` `bfe5f0f` (lead fp2)

The early commits replayed cleanly: EXPORT-CUT 1 `714cbc5`, LIBRARY-CUT 1 `cb061b6` (were `f6ce148`, `8dced3c`;
the old tip is kept as branch `claude/library-early-cuts-pre-restack`). Then `c2acd26`: `tools/extension-map.rkt`
gains `library/api.rkt` (library row) and `quick-open.rkt`, `smoke-registry.rkt` (core list), loses
`lang-engines.rkt` (gone since ENGINE-CUT 2; `migration-test` asked for it); F2 falls to 6. **F8-modules is 141
against its ratchet 140** (the two new core modules; F8-lines still passes, since `quick-open.rkt`'s lines left
`commands.rkt`): raising it waits for the lead's word.

## Publishing's move

- **Cut:** none needed (§2 above). `ext/publishing/` keeps requiring `code/colorers.rkt` and `lang-code-engine.rkt`
  where they sit (the Writing tools lane repoints them), and `scribble-preview.rkt` requires `library/api.rkt`.
- **Move (generated), `d63bc77`:**
  `racket tools/move-feature.rkt --priority 50 publishing lang-pollen.rkt lang-scribble.rkt pollen-detect.rkt pollen-server.rkt preview-sanitize.rkt publish-settings.rkt scribble-build.rkt scribble-preview.rkt scribble-worker.rkt`
  Steps 1-5 completed (9 moved, 17 files rewritten, `app.rkt`'s 4 lines deleted, `main.rkt` written). **Step 6
  (the old-path check) crashed** on the string `"/main.rkt"` in `builtin-extensions.rkt` (`build-path` of an
  absolute string; reported to GATE part 2 through the lead). The check was done by grep: only comments, the
  extension map's rows (kept by design) and `platform-lint-test`'s string still name old paths.
- **Hand commit after it:**
  - `ext/publishing/main.rkt` does not require `scribble-worker.rkt`: `scribble-build.rkt` starts it by path in a
    separate process (its work is in `module+ main`), and the app never instantiated it before the move either.
  - `platform-lint-test`: `rackmac/scribble-build.rkt` → `rackmac/ext/publishing/scribble-build.rkt`.
  - **Rule 6, `code-engine-test`: split.** Its Scribble and Pollen cases (the `.scrbl` claimer, Save As to a
    `.scrbl`, a Scribble file, a Pollen file, a Language chosen in an edit group) moved to the new
    `tests/code-engine-publishing-test.rkt`, which requires Publishing's modules by path and never calls the
    loader; `code-engine-test` keeps the loader (extensions' code Languages) and drops Publishing's requires. The
    Writing tools lane handles the rest of it when `code-languages` moves.
  - Ratchets: F1 109 → 101, F3-requires 54 → 49. rule-6 0, F7 0.
  - `menu-snapshot-test` and `menu-kinds-test` require `app.rkt` for every feature's menu items; Publishing's now
    come from the loader, so each also requires `ext/publishing/main.rkt` by path (not `tests/builtins.rkt`, which
    would add Matters' and Tags' items to the snapshot; neither file calls the loader, so rule 6 holds).
  - Tests (29: every test whose closure has a Publishing module, the split pair, the lints, `migration-test`,
    `vocab`, `smoke`, `ext-loader`): all pass but the base's (`smoke-test`, `lang-pollen-test` :162, the 5 MB
    timing check in `code-engine-test`) and `migration-test`'s F8 (above).
- **F5/F6:** `migration-test`'s F5 and F6 pass with `publishing` as a built-in (no exception listed).
- **Live check:** Preview a `.scrbl` in Rackmac.app (the worker is started as a subprocess by path; the bundle smoke
  does not reach it). Pollen's Language appears only with Pollen installed; Start/Stop Pollen Server.

## Export's move

- **Cut 1, `714cbc5`, and cut 2, `876c552`:** `smoke.rkt` no longer requires `pandoc.rkt`. Export registers its
  pandoc check through `smoke-registry.rkt` (core, pure, owner undo). `smoke.rkt` runs every registered check, and
  if the export built-in was wanted but registered none, it reports `smoke: pandoc FAIL no pandoc check
  registered: the export extension did not load`. The pandoc lines are word for word what they were (checked by a
  probe before and after: `ok …/pandoc (version 3.1.2)`, `FAIL not found`).
- **Move (generated), `69c51d9`:**
  `racket tools/move-feature.rkt --priority 50 export office.rkt pandoc.rkt pdf-export.rkt`
  3 moved, 14 files rewritten. Step 6 crashed as before. Grep shows only comments, the map's rows and the lints'
  path strings.
- **Hand commit after it:**
  - `command-prompt-lint-test` and `platform-lint-test`: the paths of `office.rkt` and `pdf-export.rkt` now
    point into `ext/export/`.
  - `menu-snapshot-test` and `menu-kinds-test` also require `ext/export/main.rkt` by path, as for Publishing.
  - **Rule 6, `settings-provenance-test`:** it no longer requires `pdf-export.rkt` statically. `load-init!` loads
    it, so the test is loader only.
  - **Rule 6, `smoke-test`:** it no longer requires `pandoc.rkt` statically. It reaches the loaded instance with
    `dynamic-require` in `eval-namespace`, so `pandoc-candidates` parameterizes the instance the smoke check
    uses. New case: with the export built-in unloaded, the default smoke fails on `no pandoc check registered`;
    the case then reloads it with `load-init!`.
  - Ratchets: F1 101 → 98, F2 6 → 5, F3-requires 49 → 47. rule-6 0, F7 0.
  - Tests: 30 files, every test that names an Export module or the smoke, plus the lints, the menu tests and
    `migration-test`. All pass but the base's (`smoke-test` :58/:76, which were :53/:71 on the base,
    `lang-pollen-test` :162) and F8 (141 against 140; the two new core modules are `quick-open.rkt` and
    `smoke-registry.rkt`; raising the ratchet is the lead's call).
- **Live check:** Export as PDF and Word, and Import Word, in Rackmac.app. In the bundle smoke, the pandoc line is
  unchanged.

## After Export

- `11887a9`, `matters-test`: it compared the full list of loaded built-ins with `'("matters" "tags")`, so
  Publishing's move broke it. My Publishing sweep did not include it. It now checks only its own two.
- `f5517e7`, `library/api.rkt`'s own names are contracted at the door:
  - `library-folder-paths`: `(-> (listof string?))`, the setting's contract.
  - `selected-library-folder`: `(-> (or/c path-string? #f))`; the sidebar's target can be a path.
  - `confirm-add-folder-first?`: `(parameter/c (-> any/c))`; a test that parameterizes through the door sets
    New Note's own parameter.
  - `sanitize-note-filename`: `(-> string? (or/c string? #f))`.
  - `wiki-export-text`: `(->* (string? (or/c path-string? #f)) (#:index any/c) string?)`.
  - `extension-api-test` checks the blame and the shared parameter.
- **Templates' cut** waits on three things, and nothing is edited yet:
  - The `templates.rkt` freeze. Its three Library names are already at the door.
  - ENGINE-CUT commit 6, for `set-markdown-view!`.
  - `insert-date.rkt`, which the core `annotation-panel.rkt` shares; this belongs to the comments cut.

## Templates' cut (Library 2, 2026-12-20, on `main` `7d299f6`)

- **Lane sweep first, on the base:** 89 files, `racket tools/sweep.rkt --jobs 3` exit 0; `raco test tests/migration-test.rkt`
  exit 0 (F1 81, F2 1, F3 37 and 7 launch calls, F7 0, rule 6 0, F8 146 modules / 24,833 lines). `~/.config/rackmac` unchanged.
- **The three things it waited on are gone:** the freeze was lifted; ENGINE-CUT commit 6 replaced `set-markdown-view!` with
  the core `set-buffer-note-view!`; and Comments' cut moved `annotation-panel.rkt` to `date-text.rkt`, so only `app.rkt` and
  `templates.rkt` require `insert-date.rkt`.
- **The cut:** `templates.rkt` requires `library/api.rkt` in place of `library/folders.rkt` and `library/new-note.rkt`. It uses
  `selected-library-folder`, `confirm-add-folder-first?` and `sanitize-note-filename`, all contracted at the door.
- **Checks, `raco test` exit codes:** `templates-test`, `vocab-test`, `command-prompt-lint-test`, `layer-lint-test`,
  `api-contract-lint-test`, `platform-lint-test`, `migration-test` all 0; the ratchets do not move (Templates is still outside `ext/`).
- **Next for Templates:** the move, `racket tools/move-feature.rkt --priority 50 templates templates.rkt insert-date.rkt`,
  after the gate (the Loader session's items 3 and 4 on `main`).

## Library's cut, part 2: the three enables onto `launch-enable` (4a)

- `enable-recent-tracking!` (`library/recents.rkt`), `enable-library-watching!` (`library/watch.rkt`) and
  `enable-library-index!` (`library/index.rkt`, called with no arguments) are added to `'launch-enable` at module level, and
  `app.rkt`'s `main` no longer calls them. F3-launch-calls 7 → 4 (ratchet lowered). `enable-markdown-view-memory!` stays a
  direct call: it is Markdown's to move.
- **Order (lead's ruling):** `hook.rkt`'s `launch-order` runs a point's core functions first, in the order added, then each
  extension's by rank. Until Library's move the three run at the start of `'launch-enable`, before Session and file
  changes' (20), clipboard history's and Spelling's enables; after the move they run at Library's rank (30). Before, they ran
  after every launch-enable function. None depends on another: they only add hooks, a watcher thread and the index's worker.
- **Not in this cut: the start-screen skip (4b).** As a launch function it would run before Session's restore while
  `start-screen.rkt` is still core, so a saved session would open on top of the most recent note. It moves in Library's move
  hand commit, with its `launch-finished?` guard, `app.rkt`'s direct call and a recover → restore → skip test (lead's ruling).
- **New test** `tests/lib-launch-test.rkt`: before `'launch-enable` nothing is tracked, watched or indexed; after it, an
  opened file is a recent, the Library folder is watched and the index finishes its first pass. Checked that it fails
  (exit 1, "an opened file is a recent") with recents' launch line removed.
- **Checks, `raco test` exit 0:** `lib-launch`, `migration` (F3-launch-calls 4), `session-launch`, `ext-loader`,
  `launch-extensions`, `launch-missing-folder`, `lib-start-screen`, `lib-index`, `lib-watch`. The full `launch-*`/`lib-*` sweep
  follows under the lock.

## Library's cut, part 3: registry joins with owner undo (4c)

Every registration and hook in `rackmac/library/`, by when it is made (undo records only while an extension is current,
`owner.rkt:20-24`; until the move every one is the core's, so this commit changes nothing a person sees):

| When | Joins | Undo after the move |
|---|---|---|
| Module load | `register-note-source!` (index), `register-note-view-memory!` (recents), `register-link-opener!` and `'text-changed` (wiki-ui), `register-submenu!` (open-recent), `'after-save` (new-note), `register-sidebar!`, `register-start-screen!` | Each registry's own `register-undo!` (checked: all six call it); `add-hook!` records its own |
| Launch functions (`'launch-enable`, 4a) | recents' three hooks; the watchers' two hooks, threads and exit flush; the index's three hooks, worker and exit flush | Hooks: `add-hook!`'s own. **New:** enabling the watchers records `disable-library-watching!`, enabling the index records `disable-library-index!`. Undos run before the custodian is shut down, so the index's worker stops between files instead of being killed (which can leave the database locked) |
| When the frame builds the window | The sidebar builder's 14 hooks and each section's refresh hooks (`sidebar.rkt`); the start screen builder's two hooks | **New:** the frame runs builders with no extension current, so these record nothing. Each module keeps them in a list (`add-panel-hook!`, `add-view-hook!`) and registers, at load, one undo that removes them. The built panel stays in the window until the frame's slots can drop it (hardening item 3) |

- **No join from a command** was found (the shared rule: callers join only while loading or from a launch function).
- **Test:** `tests/lib-launch-test.rkt`'s third case enables the three with an extension record current (as
  `run-launch-entry` will after the move), unloads it, and checks that the index is closed, every watcher stopped and
  recents no longer tracks. Fails (exit 1, "unloading closed the index") without the index's undo. A launch point
  runs each entry as its own extension, so until the move the test calls the enables directly.
- **Owed at the move (F6):** the sidebar's and start screen's hook undos can only be tested once Library is an extension
  (unload Library with the window built; no hook left that calls into its panel or view).
- **Checks, `raco test` exit 0:** `lib-launch`, `lib-sidebar`, `lib-start-screen`, `lib-index`, `lib-watch`,
  `frame-slots`, `ext-loader`, `layer-lint`, `migration`, `launch-missing-folder`.

## Library's cut, part 4: the `[[` test (4d)

- **What ENGINE-CUT owed:** since commit 6 no core module requires `library/wiki-ui.rkt` (Markdown asks the core's link
  openers), so the app loads it only through the add-only line in `app.rkt`. `lib-wiki-test` requires `wiki-ui.rkt` itself,
  so it could not notice that line going.
- **New `tests/lib-wiki-app-test.rkt`:** requires `app.rkt` and never `wiki-ui.rkt`. It checks, through the core's
  `link-opener-names`, that `'library-wiki` is registered; then (with `choose-wiki-completion` from `dynamic-require`, the
  app's instance) a typed `[` after `[` offers the Library's notes and puts the choice between the brackets; and ⌘-click on
  `[[Engagement letter]]` opens its note. With `app.rkt`'s line deleted the first case fails (exit 1); the other two then
  pass only because `dynamic-require` loads the module, which is why the opener check comes first.
- **At Library's move:** the line goes from `app.rkt`; the test then requires the built-ins (`tests/builtins.rkt`) in
  place of `app.rkt` (rule 6: not both) and keeps its three cases: Library's `main.rkt` must load `wiki-ui.rkt`.
- **Checks, `raco test` exit 0:** `lib-wiki-app`, `lib-wiki`, `note-view-registries`, `quick-open`, `migration`, `layer-lint`.

## The heading-keyword setting comes to the Library (commit (2) of 2, on Markdown's split `74e9d2f`)

- **New `library/heading-keywords.rkt`:** the setting `heading-state-keywords` (category "Library", same doc and
  default), pushed into `rackmac-markdown`'s box with `set-heading-keywords!` at load and on `'setting-changed`. Markdown
  reparses from its own library listener, so this module calls nothing else of Markdown's and Markdown never requires
  the Library. An owner undo puts the library's defaults back when the Library unloads (with it left out, TODO,
  WAITING and DONE hold: lead's ruling, live-check item below).
- **The hook runs first (`#:priority 10`).** `run-hook` runs same-priority functions newest first, and the index adds
  its own `'setting-changed` function later (its launch function), so without the priority it re-read the headings with
  the old words: `lib-index-test:416` failed on exactly that until the priority was set.
- **`library/index.rkt`** requires it in place of `md-heading-state.rkt` and reads `(heading-keywords)` from
  `rackmac-markdown/ast.rkt` (six readers). `index-facts.rkt` already read the library's parameter; its comment now says
  where the list comes from. Its `markdown-lib.rkt` require is B1's repoint, later.
- **Ratchets:** F1 82 → 83 (`heading-keywords.rkt` is a Library module still outside `ext/` until Library's move, where it falls back; lead's
  yes, 2026-12-20). F8-lines 24,585 after merging Markdown's 24,588 with this branch's −3.
- **Checks, `raco test` exit codes:** `lib-index` 0 (was 1), `settings` 0, `migration` 0, `layer-lint` 0, `task-heading` 0,
  `markdown-api` 0, `api-contract-lint` 0, `lib-launch` 0, `lib-sidebar` 0, `vocab` 0, `rackmac-markdown/tests/heading-keywords-test` 0.
  `~/.config/rackmac` unchanged.
- **Live check:** set custom keywords; unload the Library (they fall back to TODO/WAITING/DONE); reload it (they follow
  the setting again).

## Templates' move (Library 2, 2026-12-20, on `main` `305ea44`)

- **Move (generated), `6d2269c`:** `racket tools/move-feature.rkt --priority 50 templates templates.rkt insert-date.rkt`.
  It moved 2 files, rewrote 9 files and deleted `app.rkt`'s 2 requires. It wrote `ext/templates/main.rkt` with load-order 50.
  The old-path check was clean. Two path strings named relative to the root were left to fix by hand.
- **Hand commit after it:**
  - `command-prompt-lint-test` and `note-view-registries-test`: `"rackmac/templates.rkt"` → `"rackmac/ext/templates/templates.rkt"`.
  - `annotations-test` and `docling-comments-edit-test` require core `date-text.rkt`, where `current-clock` and
    `date-string` live, not the extension. `text-engine-features-test` keeps `ext/templates/insert-date.rkt`
    because it runs the `insert-date` command.
  - Ratchets: F1 84 → 82, F3-requires 37 → 35, F8-lines 24,691 → 24,689 (`app.rkt`'s two requires). Rule 6 0, F7 0,
    and F5/F6 pass with `templates` as a built-in. The extension map's row stays, as Export's did.
- **Live check:** New from Template, Edit Templates and Insert Date work as before. With `RACKMAC_BUILTINS=-templates`
  they are gone and nothing else is.

## Library's move (Library 2, 2026-12-20, on `main` `9fa4014`, train e)

- **Move (generated), `e813390`:** `racket tools/move-feature.rkt --priority 30 library` with its 23 files (`library/*`,
  `saved-searches.rkt`, and `ui/outline.rkt`, `ui/start-screen.rkt`, `ui/sidebar.rkt` kept in a `ui/` subfolder, since
  three names collide with `library/*`). It rewrote 67 files and deleted `app.rkt`'s requires. Old-path check clean.
- **Hand commit after it:**
  - `main.rkt` does not require `index-api.rkt`: it and `index.rkt` both export `library-index-field-values`, so the
    generated file did not compile. `index-api.rkt` is the Library's surface for extensions, like `api.rkt`, which
    requires it.
  - **4b:** the skip-start-screen is a function on `'launch-documents-opened`, guarded by `(launch-finished?)`, after
    recovery (core) and Session's restore (priority 20). `app.rkt`'s direct call is gone. `ext-loader-test`'s
    title string only.
  - Markdown's part 2 (lead): `wiki-ui.rkt` requires `rackmac-markdown/links.rkt`, and `index-facts.rkt` requires
    `rackmac-markdown/main.rkt` and `headings.rkt`, written at their post-move paths.
  - `smoke.rkt`: Getting Started is checked only when Library is wanted (F5 `-library`).
  - `migration-test` F6 loads a built-in's owners first (F7's requires → owner walk), keeps them through its cycle
    and checks they are still loaded, with their commands, after it unloads. Tags, Matters, Export, Publishing and
    Templates depend on Library now.
  - Rule 6, one Library instance per test file:
    - static, every built-in a plain module through `builtins.rkt`: `lib-outline`, `lib-sidebar` (its hang was the
      second Library), `lib-linked-tags`, `tags-ext`, `extension-api` (Docling as a plain module), `quick-open` and
      `lib-wiki-app` (`app.rkt` then `builtins.rkt`);
    - loader only: `matters`, `smoke`, and the new `tags-ext-loader-test` (unload and reload Tags) and
      `extension-api-loader-test` (two extensions through the door read the one loaded Library);
    - `ext-loader-test` loads `'(library matters)`.
  - New tests: `lib-launch-order-test`, loader only (recover → restore → skip; no session → skip; a re-run does
    nothing; the keyword setting drives rackmac-markdown's list across the loader and the default comes back on
    unload). `lib-unload-window-test`: F6 with the window built. Each was mutation-checked.
  - Lint strings: `command-prompt-lint` ×4, `platform-lint`, the Tags and Matters allow-lists. Comments in
    `ext/tags.rkt` and `ext/matters.rkt` name `rackmac/ext/library/api`.
  - Ratchets: F1 72 → 49, F3-requires 34 → 22, F3-launch-calls 2 → 1, F8-lines 22,115 → 22,103, F9 23 → 20,
    rule 6 0, F7 0. F5 and F6 pass with no exceptions.
- **Live check:** the sidebar, start screen, Quick Open, `[[` completion and ⌘-click, and Tags and Matters work as
  before. "Skip the start screen" opens the most recent note only when nothing was restored. With
  `RACKMAC_BUILTINS=-library`, the app starts on the core alone: no sidebar, no Library commands, and
  Tags, Matters, Export, Publishing and Templates are left out with it.
