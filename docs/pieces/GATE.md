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

- **A core module instantiated on an extension's first use** is loaded with no `current-extension` and under the
  app's custodian, so what it registers and starts is the app's and survives the extension's unload (advisor's
  review; `share-from-app!`).
- **Rule 4:** the resolver refuses another extension's module unless it is `api.rkt`. It takes that `api.rkt` from
  the owner's namespace and records the requirer as a dependent. While the owner is not loaded it raises
  `exn:needs-extension` (wrong order, failed, or left out). The lint checks the same edges. Not built: the lint's
  priority check (that a depended-on built-in has the lower `load-order`) belongs with `migration-test`'s F7 in
  step 8. No built-in has an `api.rkt` yet, so the dependents test fakes the edge with `add-dependent!`. **Rule 4's success path has never
  run, in a checkout or the bundle:** it needs a throwaway pair (`ext/a/api.rkt`, `ext/b` requiring it) checked as
  gate-probe was (it loads; the wrong order is refused; `-a` leaves `b` out; reloading `a` brings `b` back), in the
  bundle too, before lane B relies on it.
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
