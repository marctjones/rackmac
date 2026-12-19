# GATE (fast path stage 1): as built, steps 1–7 of 9

Branch `claude/stage1-gate-95c496`, cut from `main` `d3b82be`, with EXT-LOADER's WIP (`35c5cfc`) merged. The plan is
`docs/FAST-PATH-PLAN-2026-12-19.md`; the design this starts from is `docs/EXT-LOADER-DESIGN.md` (its §1–§2 stand; its
§3–§5 are superseded where this note says so). **Steps 8 and 9 are not done** (the hand-over says where to pick up).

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

## Launch A/B (owner's budget: 50 ms in all): the loader's cost is not measured yet

`tools/keystroke-ab.rkt --mode launch`, `main` against this branch at the same load: the branch was ~1 s faster
(A 3038 ms, B 2056, A/A spread 152). That number measures the change in the smoke run, not the loader: main's reload
check recompiles the person's init.rkt, and this branch's does not. The isolated timing (`load-builtin-extensions!`
in fresh processes, median of 20, both trees) is still to do.

## F1–F8 today

Not measured yet: that is step 8 (`migration-test`). The plan's figures stand until then: F1 R1 = 51, R1w = 129;
F2 25 in 13 files; F3 55 requires and 14 launch calls; F8 242 modules, 46,300 lines.

## Not done (steps 8–9)

`tools/move-feature.rkt`, `tests/migration-test.rkt` (F1–F8 ratchets, the F6 list, F8's core list, rule 6's grep,
F7's priority check), `api-backlog`'s rows redefined to the extension map, §4's classifications (`paste-dispatch`,
`show-definition`, `definition-site`, `ui/definition-menu`, `cheatsheet`, `date-text` are core), the moves of
`text-tools` and `clipboard-history`, and `smoke.rkt` checking `text-tools` by name. The generated test module
(`tests/builtins.rkt` in rule 6) does not exist yet. The WIP's `tests/with-builtin-extensions.rkt` is the loader
helper, not that module.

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

**The generated test module:** not written yet (step 8). Its name will be `tests/builtins.rkt` (rule 6): it requires
every built-in's `main.rkt` statically. Don't confuse it with `tests/with-builtin-extensions.rkt` (the WIP's
helper), which loads named built-ins through the real loader and unloads them after.

**`move-feature`, as step 8 is to build it** (not written yet; this is the contract):

    racket tools/move-feature.rkt <name> [--priority N] <file>[:<dest>] ...

- `<file>` is relative to `rackmac/`. `<dest>` is relative to `rackmac/ext/<name>/` and defaults to the file's base
  name, so a file keeps a subfolder by naming one: `ui/outline.rkt:ui/outline.rkt` → `ext/library/ui/outline.rkt`.
  Two files with the same base name must each name a `<dest>`.
- It writes `ext/<name>/main.rkt` requiring each moved file (unless one of them is `main.rkt`), with a `load-order`
  submodule (`--priority`, default 100).
- It deletes the moved files' lines from `app.rkt` and rewrites every require and runtime path (rule 7). It deletes
  `rackmac/compiled/eval_rkt.*` and `app_rkt.*`: the compiled built-in list is stale otherwise.
- It ends with the old-path grep, and is safe to run twice.

**Where things go relative to rule 7's two commits:**

1. **Cut (by hand), while the files are still in the core:**
   - break the inbound and cross edges;
   - turn the feature's `enable-*!` call in `main` into `(add-hook! 'launch-enable enable-…!)` at its module's top
     level, and delete the direct call;
   - do the same for the launch steps (`launch-before-extensions`, `launch-documents-opened`).

   This works before the move, because the core runs the launch points too.
2. **Move (generated):** `move-feature` does the `git mv`, writes `main.rkt` and `load-order`, and rewrites the paths.
   Once moved, the handler's `add-hook!` runs while the extension loads, so it is recorded as the extension's and
   runs as it.
