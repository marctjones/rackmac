# The old core's extension rules

How extensions load, register and depend on each other in the old core (`rackmac/`, frozen until the cut;
[DEVELOPMENT.md](DEVELOPMENT.md), "The old core is frozen"). The new core is [ARCHITECTURE.md](ARCHITECTURE.md).

**The shape.** Every feature is an extension under `rackmac/ext/`, a folder with a `main.rkt` or a single `.rkt`
file, loaded by the same loader a person's extensions use (`rackmac/eval.rkt`). What stays outside `ext/` is the core:
what every document needs whatever its format, and what must work with every extension left out (open a window,
show, type, undo, save, back up, quit, load extensions). The text engine, the shell, the window and its own-drawn
controls, the document protocol, plain text, crash recovery (`rackmac/recovery.rkt`) and the loader are core.
Anything that knows one format, or that a person could switch off and still have an editor, is an extension; a format
parser is a library with an owner, and no core module requires it. The core's modules are listed, each with a reason,
in `tools/extension-map.rkt`.

**The rules.**

1. **Three tiers (owner, 2026-12-21, decisions §15).** What an extension may require depends on whose it is.
   - **Stable doors**, for every extension: `rackmac/api`, `rackmac/text-api`, `rackmac/services-api`,
     `#lang rackmac`, and each extension's own `api.rkt`. They are contracted, documented and listed in
     `tools/door-names.rktd`; a name is removed only with notice. A third-party extension may require these and
     nothing else of Rackmac's. When a door is missing, the answer is a new door, not a reach past it.
   - **Internal**: every other module of `rackmac/` outside `ext/`, and the sibling libraries. Built-in extensions
     (`rackmac/ext/`) may require them; they change without notice.
   - **Private**, refused to every extension: main, app, eval, smoke, no-front and builtin-extensions.
     `rackmac/eval.rkt` refuses them and `tools/layers.rkt` lints them; the two lists are the same. Core code that
     needs the loader's reads uses `rackmac/loader-info.rkt` (`extension-infos`, `reload-extensions!`, `eval-string`),
     since `eval.rkt` is private.

   The loader enforces the tiers (A6): a third-party extension (the person's `ext/`, `init.rkt`, anything not loaded
   as a built-in) that requires an internal module fails to load, and the Activity log names the module. The stable
   doors are listed once, in `rackmac/doors.rkt`, for the loader and for `tools/door-names.rkt`. Tests load a
   throwaway extension that stands for a built-in with `load-extension! … #:builtin? #t`.

   **The person's own code (owner, 2026-12-21, #843, decisions §15).** The setting
   `own-extensions-use-internals` ("My own extensions may use Rackmac's internal modules", off by default) gives the
   person's own files, `init.rkt` and `<config>/ext/`, the internal tier. Each one that requires an internal module
   is marked (`extension-uses-internals?` in `rackmac/api`) and labelled "uses internals, may break on update" in
   List Extensions, Explain a Command and What Does This Do?; when one fails to load, the Activity log says it uses
   internal modules. Any other file a third party loads counts as installed and keeps the stable doors with the
   setting on. The private tier stays refused. An installer, when there is one, must not put packages in
   `<config>/ext/`.
2. **One instance.** The loader's resolver answers any core module or sibling library from the app's registry,
   instantiating it there first when needed; an extension never holds a second copy. Inside `Rackmac.app` a
   built-in's imports are declared from the app's embedded modules before it is attached.
3. **The built-in list is found, not written.** `rackmac/builtin-extensions.rkt` reads `ext/*.rkt` and
   `ext/*/main.rkt` when `eval.rkt` and `app.rkt` compile (a checkout also scans at run time), with each `load-order`
   read from the source. Names carry no `.rkt`. Because the list is fixed at compile time, after a merge, rebase or
   checkout that adds or removes an `ext/` folder or file run
   `rm -f rackmac/compiled/eval_rkt.* rackmac/compiled/app_rkt.* tests/compiled/builtins_rkt.*` before `raco make`:
   `raco make` does not see a new folder, and a stale list fails `tests/ext-loader-test.rkt` and drops built-ins from
   the bundle. (In Windows PowerShell: `Remove-Item rackmac/compiled/eval_rkt.*, rackmac/compiled/app_rkt.*,
   tests/compiled/builtins_rkt.*`.)
4. **Extensions depend on extensions through `api.rkt` only.** The resolver refuses any other file of another
   extension and records the requirer as a dependent. The depended-on one has the lower `load-order`; if it is not
   loaded the require raises `exn:needs-extension`, and the loader logs the dependent as left out. Dependents unload
   and reload with it. A function an `api.rkt` makes or re-exports is under `contract-out`; a registration function it
   exports calls `register-undo!`.
5. **Launch work runs on launch points** (`launch-enable`, `launch-before-extensions`, `launch-documents-opened`,
   listed in `rackmac/hook-names.rkt`). Only `main` in `rackmac/app.rkt` runs them; nothing starts itself when its
   file loads, and tests run no launch point. A late-loaded or reloaded extension runs its functions for the points
   already passed; a launch-only function checks `launch-finished?`.
6. **Tests: a static require, or the loader, never both in one file.** A test requires a built-in's modules by
   path, or `tests/builtins.rkt` (every built-in's `main.rkt`), or loads built-ins through the loader
   (`tests/with-builtin-extensions.rkt`, `load-builtin-extensions!`), never both: that would be two instances. A test
   or tool that loads an extension and needs one of its own functions takes it with `extension-ref`.
   `tests/migration-test.rkt` checks this by reading every file of `tests/` and `tools/` as s-expressions: a require
   of `rackmac/ext/` or `tests/builtins.rkt` at any depth, together with a loader call, fails.
7. **Every registration can be undone.** Whatever a person or an extension can register calls `register-undo!`
   (`rackmac/owner.rkt`) so it unloads with its extension.
8. **A feature's hooks are its own** (hardening item 2). `rackmac/hook-names.rkt` lists only the hooks the core
   runs. An extension that runs a hook of its own declares it with `declare-hook!` (name, arguments, what it means,
   `#:public?`) in the module that runs it, so `hook-names`, `hook-description` and `hook-owner` show it while the
   extension is loaded. `tests/seam-test.rkt` checks that each built-in declares every hook it runs and runs every hook
   it declares.
9. **Work an extension starts later is still its own** (hardening item 10). Hooks, commands and wraps run as the
   extension that added them, so what they register, and the threads and subprocesses they start, go at its unload.
   A timer or a GUI callback the extension sets up runs outside all of these: wrap its body in
   `(call-as-extension me thunk)`, with `me` read from `(current-extension)` while the extension loads.
10. **A door's names change on purpose** (hardening item 9). `tests/door-names-test.rkt` compares what rackmac/api,
   the core's other `*-api` modules, `#lang rackmac` and each built-in's `api.rkt` provide with
   `tools/door-names.rktd`. After adding or removing a name, run `racket tools/door-names.rkt write` and say in the
   commit message what changed; a removed name breaks the extensions that use it.

A place an extension fills is a chain, never a single slot (hardening item 3): `make-chain` and `chain-add!` in
`rackmac/owner.rkt` keep the entries newest first and remove each at its own extension's unload, so unloading one
extension never drops or brings back another's entry. The sidebar and the start screen are slots instead
(`rackmac/sidebar-slot.rkt`, `rackmac/start-slot.rkt`): one feature fills each, and its unload takes the registration
away. Other places that are lists with owner undo: the edit planners and clipboard filters keyed by document kind, the
bars and tab notes (`register-bar!`, `register-tab-note!` in `rackmac/window-bars.rkt`), note sources (`rackmac/note-source.rkt`), smoke checks
(`rackmac/smoke-registry.rkt`) and table formats (`rackmac/table/formats.rkt`).

**Load order.** Built-ins load by `load-order` priority, lowest first, then by name: Base 10; Session and file changes
20; Library and Code languages 30; Markdown, Find, Spelling, Tables, Docling, Word, Comments, Text tools and Clipboard
history 40; Templates, Export and Publishing 50; Note Types 90; Matters, Tags, Today, Quick Capture, Explain, Note Fields, Move Section, Time Tracking and Developer Tools the default, 100. A person's files come after every
built-in. At launch, `main` (`rackmac/app.rkt`) loads the built-ins, runs `launch-enable`, makes the window, runs
`launch-before-extensions`, loads the person's `init.rkt` and `ext/`, opens the files named on the command line, then
runs `launch-documents-opened` (crash recovery's offer first, as core, then Session's restore, then Library's
start-screen skip).

**A missing Language.** Under `RACKMAC_TEST`, `new-buffer!` with a mode no Language registered raises, naming it:
a test that opens a tab in a Language must load that Language's extension, or it would pass on a plain-text tab. The
app keeps the fallback. Where a feature opens a tab in another extension's Language (crash recovery, a Comments
review, the Scratch Pad), it asks `known-mode?` (`rackmac/editor.rkt`) and opens plain text when that Language is
left out, on purpose: a backup is never lost because an extension is missing
(`tests/recovery-missing-language-test.rkt`, `tests/fallback-modes-test.rkt`, `tests/new-buffer-unknown-mode-test.rkt`).

**Moving a module into an extension.** `racket tools/move-feature.rkt [--priority N] <name> <file>[:<dest>] ...`
(`<file>` relative to `rackmac/`, `<dest>` to `rackmac/ext/<name>/`, default the file's base name) does the `git mv`,
rewrites every module path naming a moved file in `rackmac/`, `tests/`, `tools/` and `main.rkt`, deletes `app.rkt`'s
requires, writes `main.rkt` with its `load-order` if there is none, deletes the stale compiled files above, and ends
with an old-path check (exit 1 when code still names an old path). It is safe to run twice. A move was three commits:
the cut by hand (break every require into the feature from the core, its launch calls onto launch points), the
generated commit (the tool alone, so a restack drops and reruns it), and a hand commit (rule-6 fixes, the
platform-lint entry, anything the tool lists). A module moves only when no module outside `ext/` still requires it.

**The checks in `tests/migration-test.rkt`.** Each is a ratchet: it may only fall, and a change that lowers one
lowers its number in the same commit.

| # | Check | Value |
|---|---|---|
| F1 | Modules the map gives a feature that are still outside `ext/` | 0 |
| F2 | Requires from a core module into a feature or into `ext/` | 0 |
| F3 | `app.rkt`'s requires of features, and its direct launch calls | 0 and 0 |
| F4 | The core alone (`RACKMAC_BUILTINS=none`) passes the app's smoke | passes |
| F5 | The smoke passes with each built-in (and its dependents) left out | passes; exception list empty |
| F6 | Each built-in loads, runs its launch functions, unloads to the registries' counts, loads again | passes; exception list empty |
| F7 | An extension requires public core modules, its own folder and another's `api.rkt` only, and loads after it | 0 |
| F8 | Every module outside `ext/` is named in `tools/extension-map.rkt`; the core's size is printed, not limited (decisions §14) | no cap |
| F9 | Requires from outside `ext/` into a format library or a format's module | 0 |
| F10 | Places a core module names a feature's command, setting, Language or hook | a recorded list, each entry tied to a hardening item |
| rule 6 | Tests and tools that require an `ext/` module statically and call the loader | 0 |

The layer lint's ratchets (R2 layers, R4 prompting commands, R5 untimed extension time) still hold; R3 (bare exports)
is suspended until hardening. F10 falls to zero in hardening, with the document-kind registry and the hook table.

**Startup.** Loading the built-ins at launch has a 50 ms budget. It is not met yet; the owner accepted the miss until
hardening.

**Benchmarks.** `xvfb-run -a racket tools/bench.rkt` (no `xvfb-run` on macOS) prints absolute numbers for this tree:
launch, the core's require, each built-in's load, memory, and opening and typing in a 300 KB and a 5 MB note, plain
and formatted. Budgets are in `tools/bench-budgets.rktd`, for a fixed machine; CI's latency job reports them in the
run's summary and never fails on them. Relative slowdowns gate through `tools/keystroke-ab.rkt`.

**Idiomatic Racket.** CI's `idiom` job reports and never fails (owner, 2026-12-21): `raco review` over every module,
compared with `tools/review-baseline.rktd` by `tools/idiom-report.rkt`, and Resyntax on the modules a push changed. A
change should not add findings above the baseline in the files it touches. After fixing findings, regenerate the
baseline with `racket tools/idiom-report.rkt --write-baseline`; never regenerate it to hide new ones. review's
"provided but not defined" (re-exports, struct-out) and some "potentially unused require" are false positives.

**The bundle.** Inside `Rackmac.app` modules are embedded: a built-in's declaration reaches the extensions' registry
through `namespace-attach-module-declaration`. Never build a path to a sibling module at runtime; use
`define-runtime-path`. `racket tools/build-mac-app.rkt --smoke` checks the bundle, F4 included. It is the macOS
package; the Windows and Linux packages are not built yet.
