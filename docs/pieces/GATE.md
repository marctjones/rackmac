# GATE (fast path stage 1): as built

Branch `claude/stage1-gate-95c496`, cut from `main` `d3b82be`, with EXT-LOADER's WIP (`35c5cfc`) merged. The plan is
`docs/FAST-PATH-PLAN-2026-12-19.md`; the design this starts from is `docs/EXT-LOADER-DESIGN.md` (its §1–§2 stand; its
§3–§5 are superseded where this note says so). Part 2 (branch `claude/stage1-gate-part2-0aed2e`, from `9bf7e54`, `main` `ca39c38`
merged) did steps 8–9 and the open items: rule 4 proved, first use fixed, launch points ordered and timed,
`migration-test`, the extension map, `move-feature`, the proof moves, the loader's launch cost.

## Rule 2: way (a), the generalised resolver, and why

`eval.rkt`'s `extension-resolver` is installed while any extension loads, in a checkout and in Rackmac.app. It answers
a core module outside `ext/`, a sibling library (`rackmac-markdown`, `-text`, `-docx`, `-lens`) and any collection
library from the app's registry, instantiating it there first if the app has not, and attaching that instance. So an
extension never holds a second instance, and a moved feature that still requires an unmoved one gets the app's.

- **Why not (b) `core.rkt`:** decided by reading. (b) would instantiate every library (`rackmac-docx`, `docling/*`,
  `table/*`) at launch, and it would still need (a)'s machinery in the bundle (below). (a) costs launch nothing that is
  not asked for. The launch A/B is against `main` (below), not against (b).
- **The bundle needed one more thing:** `namespace-attach-module-declaration` (how a built-in's embedded declaration
  reaches the extensions' registry) declares the built-in's imports *uninstantiated*. Any core module outside the four
  pre-attached doors' closure would then be instantiated a second time when the built-in runs, silently (reasoned
  from the API's documentation, not observed: no bundle run went without the walk; the walk stays).
  `declare-from-app!` therefore walks the built-in's phase-0 imports in the app's registry first. It follows the
  extension's own modules, takes another extension's `api.rkt` from that extension (rule 4), and attaches the app's
  instance of everything else. Only then does it attach the declaration.
- **Two-instance tests:** `smoke.rkt`'s `instances` check (a person's extension requires `rackmac/pasteboard`, which
  is outside the doors' closure, and `rackmac/command`: the parameter is `eq?` to the app's, and its command is in the
  app's registry) runs in a checkout and in the bundle. `ext-loader-test` has the same check for a checkout.
- raco exe names `rackmac/app` `'|#%embedded:rackmac/app>:|` (with a `>`); `core-name` strips it, or the private list
  missed app.rkt in the bundle.

## Risk 1: answered yes

A throwaway two-module folder built-in, `ext/gate-probe/` (main + helper; it required `racket/gui/base`,
`ui/gfx.rkt` and `pasteboard.rkt`), drew through `fill-rounded-rect!`, registered a command the app ran, and held the
app's `current-pasteboard-reader`. Inside Rackmac.app: `racket tools/build-mac-app.rkt --smoke` passed 11/11 at
`6e7ff00`. The probe was deleted in `e0983f0`. `ui/gfx.rkt` turned out to be inside the doors' closure, which is
why the probe also used `pasteboard.rkt`. **Fallback (decided, not needed):** instantiate built-ins in the app's own
registry with `current-extension` set. Registrations stay owned and unload still works; reloading a built-in's code
then needs a relaunch. Lane C's `tables` move (ffi) is the remaining proof.

Found on the way: the WIP as inherited was red in the bundle (the person's `init.rkt` and `ext/` were refused,
"private core module owner.rkt"). The rewrite fixed it.

## Rule 1

`eval.rkt` and `tools/layers.rkt` both have `private-modules`: `main`, `app`, `eval`, `smoke`, `no-front`,
`builtin-extensions`. `public-core-modules`, `refused-libraries`, `restrict-to-public-api`, the lint's "only api.rkt
and lang/*" rule and its "one extension never requires another" rule are deleted. The lint's ext rule is now: not the
private list; anything else outside `ext/`; its own folder; another extension's `api.rkt`. R2 holds
(`layer-lint-test` passes). `tools/api-backlog.rkt` keeps the old doors locally (`door-module?`) until step 8 gives
it F1's rows. The tests that asserted the old doors (`lang`, `markdown-api`, `text-api`) now assert rule 1: the
libraries and the pieces behind a door load by their own path, as the app's instance.

## Rule 3 and the names

`rackmac/builtin-extensions.rkt` (the WIP's name; it is on the private list in place of `builtin-list.rkt`) lists
`ext/*.rkt` and `ext/*/main.rkt` at compile time, with `load-order` read from source and baked in. Extension names
carry no `.rkt` (`matters`, `tags`, `init`, a folder's name). A stale `eval_rkt.zo` lists a deleted built-in:
`raco make` does not notice a folder going, so `move-feature` must delete `rackmac/compiled/eval_rkt.*` (seen here
when the probe was removed).

`app.rkt`'s `(builtin-compile-deps)` is the one compile-deps form (`main.rkt`'s FIX-LIVE-1 submodule reaches
`app.rkt`). `ext-loader-test` reads `app_rkt.zo` and checks that the submodule imports every built-in; this replaces
the WIP's delete-and-rebuild, which raced the shared tree. It also checks that requiring the app declares no
built-in in its registry.

## Rules 4–7 in the loader (steps 5–7)

- **A core module instantiated on an extension's first use** is loaded with no `current-extension`, under the
  app's custodian and with the app's own resolver (`app-resolver`), so what it registers and starts is the app's and
  survives the extension's unload. **Part 2 found this broken until `ee92937`:** `share-from-app!` asked the app to
  declare a *resolved* name, which declares nothing and answers `#f`, so a module the app had not loaded was loaded
  again as the extension's (`annotation-panel.rkt`: 5 commands, 2 hooks, a key, a panel counted as the extension's).
  Part 1's test used `rackmac/editor`, already loaded. It now goes by module path; ext-loader-test's first-use test
  picks, when it runs, a core module nobody has declared that defines a command at its top level.
- **Rule 4:** the resolver refuses another extension's module unless it is `api.rkt`. It takes that `api.rkt` from
  the owner's namespace and records the requirer as a dependent. While the owner is not loaded it raises
  `exn:needs-extension` (wrong order, failed, or left out). The lint checks the same edges. The lint's priority
  check (a depended-on built-in has the lower `load-order`) is `migration-test`'s F7. **Proved in part 2
  (`ee92937`, a throwaway pair `ext/rule4-a/{main,api}.rkt` and `ext/rule4-b/main.rkt`, deleted in the next
  commit)**, in a checkout and in Rackmac.app (bundle smoke ok; the built app with `RACKMAC_BUILTINS=-rule4-a` ok):
  it loads, `api.rkt`'s registrations are the owner's, the dependent alone is refused ("needs the extension
  rule4-a"), `reload-extension! "rule4-a"` brings both back with a new `api.rkt` instance, and `-rule4-a` leaves
  `rule4-b` out without recording it as failed (`left-out-builtin-extensions`). Two bugs were on the way: the
  resolver answered the owner's own require of its `api.rkt` by calling `share-from-extension!` again, forever; and
  in the bundle an `api.rkt` the owner's `main.rkt` does not import was unknown in the owner's namespace (now
  declared with the entry's import walk). **An owner's `main.rkt` need not import its `api.rkt`.**
- **Order at launch:** `main` loads the built-ins, runs `launch-enable`, then the nine enables, then makes the frame,
  then `launch-documents! #:launch-points? #t`: `launch-before-extensions`, shortcuts and toolbar files, `load-init!`
  (the person's files), the named files, `launch-documents-opened` (args), recover, restore session, skip start
  screen. Tests call `launch-documents!` without the flag, so no launch point runs in a test. Each launch point
  sits *before* the direct calls it will replace, so a moved feature's handler keeps today's order.
- **Failures:** `failed-builtin-extensions` (name, message); Activity; the non-public hook `extension-load-failed`;
  launch goes on. No banner (that needs `frame.rkt`, SHELL-CUT's).
- **`RACKMAC_BUILTINS`:** unset, all; `none` (F4); `-a,-b` (F5). An extension refused because it needs a left-out
  one is logged as left out, not failed. It is read in `eval.rkt`, so the bundle reads it too.
- **Unload and reload (#407):** each extension has a custodian for what it starts while loading.
  `unload-extension/dependents!` removes the dependents first. `reload-extension!` brings back the extension and
  then its dependents, in a fresh namespace, at their old places. `load-init!` reloads only the person's files and
  loads any built-in not loaded. `owner.rkt`'s undo-error reporter is now a slot, not a parameter: set at load, a
  parameter would not reach the GUI thread. `smoke.rkt`'s reload check uses `reload-extension!`.
- **F4 in `smoke.rkt`:** `core-alone` opens a `.txt`, then inserts, undoes and saves through `insert-text`,
  `document undo` and `save-to!`, running no command. In the `none` mode, smoke skips Getting Started, the built-ins
  and the folder check.

## Launch A/B (owner's budget: 50 ms in all): the loader is over it, 142 ms

`load-builtin-extensions!` alone: a fresh process instantiates `rackmac/app.rkt` (as `main.rkt` does, without
`main`), with a fresh `RACKMAC_HOME`, and times the one call. 20 rounds, this branch and `main` alternating, load
60–110 (not waited on). The script is `time-loader.rkt` in part 2's scratchpad, as given in `GATE-2-handover.md`.

| Tree | Built-ins | Median | Range |
|---|---|---|---|
| this branch (`fb3022f`) | clipboard-history, text-tools, matters, tags | **142 ms** | 110–165 |
| `main` `dd5da95` | matters, tags | 1922 ms | 1788–2238 |

Read both ways, since the owner's budget is "50 ms in all":
- In absolute terms the loader costs 142 ms here, which is over the budget. Even `none` costs 80 ms. These runs were
  at load about 100; an idle machine will be lower.
- As a delta, this branch is about 1.8 s faster than `main`. The cause of `main`'s 1.9 s was not profiled. Likely it is
  the second instance, each batch namespace instantiating its own copy of the core, which rule 2 removes. The `main`
  tree was compiled with `raco make main.rkt` only, though, so in-memory compiles of modules that only the built-ins
  reach cannot be ruled out. On this branch, 7 runs each: all four built-ins 120 ms, `RACKMAC_BUILTINS=none` 80 ms, without text-tools 99 ms,
without clipboard-history 117, without matters 109, without tags 114. **The fixed 80 ms is the budget's problem**, not
the extensions. The profile puts it in `make-editor-namespace` (`eval.rkt`), first call in the process. About 43 ms is
the first instantiation of `api.rkt` (26 ms), `markdown-api`, `services-api` and `text-api` (5–6 ms each), which the
app does not require before the loader. About 25 ms is the first `namespace-attach-module` walk of `racket/class` and
`racket/gui/base`. A second namespace in the same process costs about 9 ms in all. Not changed here: which of these
moves off the launch path (instantiate the api modules lazily, or attach fewer modules) is the lead's call. Each
extension then costs 5–20 ms; text-tools (18 registrations) is the dearest.

**Ruling (lead fp2):** 142 ms is accepted for now. The 50 ms budget is not met and stays open, a **known miss**; the
budget number is not loosened, and the timing stays an A/B check. Hardening item: the ~80 ms first call of
`make-editor-namespace` (the api modules' first instantiation, the first attach walk), to look at with load on first use.

## The real home is refused to smokes and tests

`config-dir` (`rackmac/platform.rkt`) raises when `RACKMAC_SMOKE` or `RACKMAC_TEST` is set and `RACKMAC_HOME` is not,
instead of using the person's real `~/.config/rackmac` (part 2's smoke runs once rewrote the owner's session and recents
that way). Every smoke launcher already sets `RACKMAC_HOME` (`build-mac-app.rkt --smoke`, `keystroke-ab.rkt`,
migration-test's F4/F5). `tests/isolated-home.rkt` sets `RACKMAC_TEST` too, so a subprocess a test starts without
`RACKMAC_HOME` is refused. `tests/real-home-guard-test.rkt` checks it in fresh processes. Open: `RACKMAC_TEST` is opt-in.
155 of 224 test files do not require `isolated-home.rkt`, and 67 of those load `settings.rkt`, `eval.rkt` or `app.rkt`,
so they read the person's real settings today. Once they all require it, `tools/sweep.rkt` can set `RACKMAC_TEST` for
every test.

## F1–F8 today (`tests/migration-test.rkt`, part 2, after the two proof moves and the merge of `main` `4fee2b6`)

| Check | Ratchet | How it is measured |
|---|---|---|
| F1 | 105 | modules `tools/extension-map.rkt` moves that are still outside `ext/` (= api-backlog's R1) |
| F2 | 7 | requires from a core-list module (not `app.rkt`) into a moving module or `ext/`; the test prints each edge |
| F3 | 50 and 13 | `app.rkt`'s requires of moving modules; its direct launch calls (`launch-calls`: 8 enables, 5 steps; a moved name stays on the list, so a call put back counts) |
| F4 | passes | the real app's smoke with `RACKMAC_BUILTINS=none`, in a fresh process |
| F5 | passes | the smoke with each built-in left out (`-name`), one fresh process each (about 10 s each) |
| F6 | passes | per built-in: a warm-up load and unload (the core's first use is the app's), then load, run its launch functions on all three points, unload, and every registry's size is back (commands, keys, Languages, panels, settings, status items, toolbar, context menu, hooks, submenus, menu scopes; not yet view kinds and engine extensions, which have no read-only count and are ENGINE-CUT's files); then load again |
| F7 | 0 | the layer lint's violations from `ext/`, plus rule 4's order: an extension that requires another's `api.rkt` must load after it |
| F8 | 139 modules, 23,892 lines | the core list in `tools/extension-map.rkt`; every module outside `ext/` must be on it or in the map |
| rule 6 | 0 | a test file whose `require` names `rackmac/ext/` or `builtins.rkt` and that calls the loader |

After the merge of `main` `4fee2b6`, F2 fell to 7 and F8 rose to 139 modules / 23,892 lines: ENGINE-CUT's five new core
modules (`backup-restorers.rkt`, `text-engine/{edit-planners,role-styles,state-kind,style-sources}.rkt`) were added in
order, and `lang-engines.rkt` is gone. The plan's F2 of 25 predates SHELL-CUT. F8's target is "at most 135": the list is exactly 135 today, and includes
SHELL-CUT's `list-search.rkt`, `note-source.rkt`, `ui/bench-list.rkt` and §1's "stays core" modules (`search.rkt`,
`docx-lib.rkt`, `text-lib.rkt`, `paste-dispatch.rkt`, `show-definition.rkt`, `definition-site.rkt`,
`ui/definition-menu.rkt`, `cheatsheet.rkt`, `date-text.rkt`). `lang-engines.rkt` is still on it until ENGINE-CUT's
train deletes the file and its line. ENGINE-CUT's new modules (`backup-restorers.rkt`, ...) need a line each.

**Lowering a ratchet:** one number a check, in `ratchets` at the top of `migration-test.rkt`. The test prints
"X fell to N: lower its ratchet" when a count drops. A lane conflict there is two numbers: take the lower.

**F5 and F6 exceptions:** the lists `f5-exceptions` and `f6-exceptions` in `migration-test.rkt`, `(name "reason")`.

## For the stage-2 lanes (asked by lead fp)

**Launch points** (`hook-names.rkt`): `launch-enable` (the built-ins have loaded, before the window),
`launch-before-extensions` (before the person's init.rkt and ext/), `launch-documents-opened` (args: the named
files are open). Only `app.rkt`'s `main` runs them, in that order. **As built in part 2:**
- **Placement:** `launch-documents-opened` runs *between* `restore-session-on-launch!` and
  `maybe-skip-start-screen!`, so recover, restore, skip keep their order whichever of Safety and Library moves first
  (ext-loader-test reads `launch-documents!` and checks the order of whatever calls remain).
- **Order:** a launch point runs its functions in their extensions' load order (the loader's `loaded` list, given to
  `hook.rkt` by `set-launch-rank!`), then in the order they were added; the core's own (no extension) first. Sorted
  when the point runs, not in `add-hook!` or `run-hook`'s other hooks (the keystroke path). Before this, equal
  priorities ran newest first, i.e. in *reverse* load order. Tested with two folder extensions, one adding its
  function later from a `launch-enable` handler.
- **Core entries first (lead fp's ruling):** a function added with no extension loading (a cut commit's, while the
  feature is still core; Safety's recover and restore) runs before every extension's, in the order added. Tested:
  two core functions added after an extension's still run first.
- **Points passed, and re-runs:** `main` runs each point through `run-launch-point!` (`hook.rkt`), which records it
  and its arguments. An extension that loads after a point has passed (a reload, Reload Extensions, the person's
  extensions loaded by `load-init!` after `launch-enable`) has its functions for the passed points run right after it
  loads (`load-extension!` calls `run-passed-launch-points!`), in point order, with the recorded arguments. A plain
  `run-hook` of a launch point (a test) records nothing. `launch-points-passed` reads the list. Tested: clipboard-history,
  reloaded after `launch-enable`, is enabled again; a late load runs only the points that passed.
- **`launch-finished?` / `set-launch-finished!`** (`hook.rkt`, core, never reset): `main` sets it right after the
  first `launch-documents-opened`. A function that must act only at the real launch (restore the session, skip the
  start screen) returns early when it is already set on entry: the re-run after a reload calls it again, and a flag in
  its own module starts over on reload. ext-loader-test checks the placement in `app.rkt` and that a reload keeps it set.
- **Owner records are one-shot:** `register-undo!` under an unloaded record raises (`owner.rkt`). `lang-pollen.rkt`
  re-used one record across its off/on toggle, so its second unload did nothing (lang-pollen-test:162); it now makes
  a fresh record each time it registers. Any feature with an on/off toggle does the same: `make-extension` again.
- **F8-lines re-based 23,229 → 23,278** for these core additions (points passed, launch-finished, the smoke check,
  the owner guard).
- **The smoke fails when a launch function raised** (`check-launch-handlers`, last, so the built-ins' reload re-runs
  are in): it names the extension, the point and the message, as a built-in that did not load is named.
- **Timing:** a launch function of an extension is timed and reported as a slow hook function is
  (`report-slow-hook-function!`, budget and throttle as for any hook). One that raises is recorded, not timed.
- **The tests' helper:** `(run-launch-handlers-of 'safety 'launch-enable)` runs the functions one loaded extension
  added to one launch point, as `main` does (its extension current, its custodian, failures recorded, timed). From
  `tests/with-builtin-extensions.rkt` (re-exported from `hook.rkt`'s `for-tests`). F6 tests: load with
  `with-builtin-extensions`, call it, take the counts, unload, compare.
- **`essential?`:** nothing acts on it yet beyond the load order (essential built-ins load first). It is not in the
  failure record; the Safety lane's two ways stand (look the name up in `builtin-extension-names`' entries, or add
  the flag in `load-builtin!`'s record). A function on a launch point runs **with its own
extension current and under its custodian** (`hook.rkt` `run-launch-entry`). So the hooks, keys, threads and timers
an `enable-*` adds when it runs belong to the extension and go when it unloads (test: ext-loader-test, "a
launch-point function runs as its extension"). Other hooks are unchanged: no parameterize per keystroke. **F6 tests:**
load the extension, then `(run-hook 'launch-enable)` (or the point it uses), then unload, and compare the counts.

**Failures, for Safety's banner.**
- A built-in that fails to load is listed in `failed-builtin-extensions` (`eval.rkt`), as `(name message)`, logged
  in Activity, and runs the hook `extension-load-failed (name message)`.
- A launch-point function that raises is listed in `failed-launch-handlers` (`hook.rkt`), as
  `(extension-name hook message)`, and runs `launch-handler-failed (name hook message)`.
- Launch goes on in both cases. Neither hook is public.
- `essential?` is already read from `load-order` and sorts essential built-ins first (`builtin-extensions.rkt`). It is
  not yet carried into the failure record. Two ways for the Safety lane: look the name up, or add the flag to
  `load-builtin!`'s record (one line in `eval.rkt`, which is now free to edit).
- `RACKMAC_BUILTINS=-name` leaves out any built-in, essential or not, as asked.

**The extension map** is `tools/extension-map.rkt`: `extension-map` (each extension's files, relative to `rackmac/`,
from the four lanes' lists, plus `base` and `recovery-worker.rkt` to `tests/`) and `core-modules` (F8's list).
`migration-test` and `api-backlog` both read it. A lane that finds a file missing or misplaced fixes the row in its
cut commit and says so.

**The generated test module** is `tests/builtins.rkt`: `(require-builtin-extensions "../rackmac/ext")` requires every
built-in's entry statically, found when it compiles. Instantiated with no extension current. Its `.zo` goes stale
when a folder appears; `move-feature` deletes it.

**`move-feature`, as built (`tools/move-feature.rkt`):**

    racket tools/move-feature.rkt [--priority N] <name> <file>[:<dest>] ...

- `<file>` is relative to `rackmac/`. `<dest>` is relative to `rackmac/ext/<name>/` and defaults to the base name, so a
  subfolder is **dropped** unless `<dest>` keeps it: `code/colorers.rkt` → `ext/code-languages/colorers.rkt`;
  `ui/sidebar.rkt:ui/sidebar.rkt` → `ext/library/ui/sidebar.rkt`. Two files on one destination are refused. The
  generated list, the lint's own-folder rule and the bundle accept subfolders (they follow the extension's folder
  and its requires); compile with the fourth glob level, `rackmac/*/*/*/*.rkt`.
- It `git mv`s the files, then rewrites, in **`rackmac/` (ext/ included), `tests/`, `tools/` and `main.rkt`**, every
  string literal that names a moved `.rkt` relative to its own file: requires, `define-runtime-path`,
  `define-runtime-module-path-index`, `dynamic-require`, `lazy-require`, `(file ...)`, `submod`. Also the
  collection form `rackmac/<old>` as a symbol or inside a string. And the moved files' own relative paths for their
  new place (siblings that moved with them, the core, `../rackmac-markdown/`). Comments are left alone. **So
  `tools/*.rkt` need no hand fix**, and a test's `define-runtime-path` to a moved file is rewritten.
  `tests/crash-test.rkt:14` is still the Safety lane's hand fix, because `recovery-worker.rkt` goes to `tests/` by
  hand, not by the tool.
- Not rewritten: path strings relative to something else (`tests/platform-lint-test.rkt` names modules relative to
  `rackmac/`). The final check lists them as "fix by hand" without failing.
- It deletes `app.rkt`'s requires of the moved files (a line with no code left goes with its comment), writes
  `ext/<name>/main.rkt` **only when there is none** (it requires each moved file but `api.rkt`, plus a `load-order`
  submodule with `--priority`, default 100), and deletes the stale compiled files: the moved files', `eval_rkt`,
  `app_rkt` and `tests/compiled/builtins_rkt`.
- It ends with the old-path check: exit 1 if code still names an old path (relative or `rackmac/<old>`).
- Safe to run twice: a second run moves nothing and leaves `git status` clean (`tests/move-feature-test.rkt`, on a
  temporary git checkout).

**Load-order numbers for the lead's ranks:** rank 1 `base` 10; rank 2 `safety` 20; rank 3 `library`,
`code-languages` 30; rank 4 (`markdown`, `find`, `spelling`, `tables`, `docling`, `word`, `comments`,
`text-tools`, `clipboard-history`) 40; rank 5 (`templates`, `export`, `publishing`) 50. `matters` and `tags` keep
the default 100 (they depend on `library`, 30). Within a rank the name decides.

**The three commits of a feature (rule 7, as the proof moves do it):**

1. **Cut (by hand)**, files where they sit: break the inbound and cross edges; turn the `enable-*!` call into an
   `(add-hook! 'launch-enable enable-…!)` at its module's top level, and delete the direct call in `app.rkt` (the
   core runs the launch points too, so this works before the move); the same for the other launch points; any
   `register-undo!` a single slot needs.
2. **Move (generated)**: `racket tools/move-feature.rkt --priority N <name> <files>`, nothing else. Record the line.
3. **Hand, after it**: edits to the generated `main.rkt`, `migration-test`'s lowered ratchets and F5/F6 lines, rule-6
   test fixes, `platform-lint-test`'s strings, `smoke.rkt`, docs. A restack drops commit 2, reruns the tool and
   replays commit 3.

## The proof moves (step 9)

| Feature | Cut | Generated | Hand |
|---|---|---|---|
| text-tools | `f0f63ec`: `record-actions` registers an undo that clears `command.rkt`'s recorder slot; `command-recorder-set?` (read-only). No inbound edge: only `app.rkt` required its files | `c87ef72`: `racket tools/move-feature.rkt --priority 40 text-tools selection-tools.rkt record-actions.rkt tools-menu.rkt` | `8b626d9` |
| clipboard-history | `24d0ceb`: `(add-hook! 'launch-enable enable-clipboard-history!)`; the direct call leaves `app.rkt` | `f3abc79`: `racket tools/move-feature.rkt --priority 40 clipboard-history clipboard-history.rkt` | `fb3022f` |

(`61efa55`, between text-tools' cut and its move, fixes the tool: an absolute path string, such as `"/main.rkt"`,
made its old-path check raise.)

The hand commits:
- `smoke.rkt`'s text-tools check: loaded, and Change Case runs on a scratch `.txt`. It is skipped with `none` or `-text-tools`.
- The ratchets: F1 109 → 105, F3 54/14 → 50/13. F8-lines was re-based once, 23,199 → 23,231, in text-tools' hand
  commit, for the smoke check and the accessor, then fell to 23,229.
- Rule 6's loader pattern leaves out `load-extension!`.
- `settings-provenance-test` reaches selection-tools only through the loader.
- `matters-test` checks matters and tags among the built-ins, not the whole list.
- `command-wrap-test` expects the names without `.rkt`. Part 1 changed them, and this was its last failure.
- `ext-loader-test`:
  - the recorder is cleared on unload;
  - it compiles `tests/builtins.rkt` before reading its `.zo`, which move-feature deletes and nothing requires.

The named sweep at the tip covers 37 files: part 1's, the moved features' tests, and every test that loads
built-ins. 35 pass, with no LOG. The two failures are µs timing budgets under load: `command-context` (1.4 µs against
1) passed on its own at load ~120, and `repeat` is the A/B below. F5 and F6 hold for both moves, with no exceptions. Checkout smoke and bundle smoke are ok with all built-ins.
`-clipboard-history` and `none` were also checked in the checkout. `repeat-test`'s 1 µs recorder budget fails under
load on both sides of the move: an A/B with the cut commit, same load, gave 1.28/2.55/2.05 µs before and
1.37/2.91/2.41 after.

**For the live check (nothing a person sees changes):**
- text-tools' commands work as before: UPPERCASE / lowercase / Title Case, Sort Lines, Swap Words / Lines, Wrap
  to Width, Trim Trailing Whitespace, Start / Stop Recording and Repeat, Scratch Pad.
- With `RACKMAC_BUILTINS=-text-tools`, those commands are gone and nothing else is.
- clipboard-history has nothing a person sees yet: #119's picker is not built. Its check is
  `clipboard-history-test`'s Copy/Cut round trip, plus the smoke's 3 registrations.
