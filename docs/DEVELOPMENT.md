# Developing Rackmac

Rules for anyone (person or agent) changing this repository.

## The old core is frozen (owner, 2026-12-21)

Rackmac's core is being rebuilt on the architecture in [ARCHITECTURE.md](ARCHITECTURE.md)
([DECISIONS.md](DECISIONS.md), entries 1 and 2). Until the old core is deleted ("the cut"):

- **No new feature and no further port lands on the old core or its extension API**: `rackmac/*.rkt`, the modules
  under `rackmac/` outside `ext/`, and `rackmac/ext/` as written against them. The only changes allowed there are
  fixes that unblock the tests on `develop`.
- **The new core is built beside the old one, on `develop`**, as new packages and a second entry point. No adapter
  or compatibility layer between the old API and the new one is written. An extension is ported to the new API or
  deleted.
- **Not frozen**: the format libraries (`rackmac-markdown`, `rackmac-docx`, `rackmac-flow`, `rackmac-lens`, the
  slides libraries), `rackmac-text`, the tools, and everything in the `rally` repository (native hosts, host
  services, `rally-platform`).
- The cut happens when Base, Find, the Library and Tables run on the new API.

The rules below describe the old core where they name its modules; they stay in force for the fixes it still gets.

## Product rules

- **Modern shortcuts only.** Defaults follow macOS, Windows, Microsoft Office and Chrome conventions.
  No Emacs-style key sequences in the defaults; `tests/shortcuts-test.rkt` enforces this. There is no Emacs
  preset (dropped 2026-10-10).
- **A native app, not Emacs.** Nobody using Rackmac must meet Emacs: no Emacs command names in
  `#:aliases`, help text, titles, menus or dialogs, and no Emacs vocabulary ("buffer", "major mode", "kill",
  "yank", `*starred*` names). Use office words ("Document/Tab", "Language", "Activity log", "Cut", "Paste").
  Never rename a command's symbol;
  `tests/vocab-test.rkt` pins them (add new names there).
- **Modern layout.** Follow `docs/PRODUCT.md`, "The interface". Colors come from `rackmac/ui/tokens.rkt`
  (roles, light and dark); spacing from `rackmac/ui/layout.rkt`; icons from `rackmac/ui/icons.rkt`.
- **Fully cross-platform.** macOS, Windows and Linux are equal targets (owner, 2026-12-19); releases are to cover all
  three. A call that exists on one system only lives in a module `tests/platform-lint-test.rkt` lists, behind one
  interface with an implementation or a working fallback on the other two, and a test of the fallback runs in the Linux
  CI job. No new native view: new UI is drawn with `racket/draw`. Specs, help and docs name keys as `Mod` (or
  ⌘/Ctrl) and say "the file manager", not ⌘ and Finder alone. An issue that breaks one system is a bug, not later work
  (label `platform:windows` / `platform:linux` only to sort, never to defer). Today Rackmac is built and tested on
  macOS, Linux has a non-gating CI run plus the owner's manual checks in a Linux VM, and Windows is untested. Until
  Windows CI gates, a change to the GUI or a system service is also checked by hand in the Linux VM, and the commit says
  so or says it was not. Hardening item 12a (Linux CI gating, a Windows job) comes first, and 12b's rework list runs
  beside the other hardening items (decisions §12).
- **Pre-release.** Versions are v0.x. Do not create, plan or mention a v1.0.

## Workflow

- **Develop directly on `main`. Never open a pull request.** Work happens on a branch (own worktree per
  agent/lane), the lead session reviews the diff, reruns the full suite on `main` itself, merges with
  `git merge`, and pushes — the same way every merge to date has happened (`git log` has no "Merge pull
  request" commits; CI's `pull_request:` trigger is dormant, not a workflow to use). Commit and tag often:
  a `vX.Y.Z-alphaN` tag per meaningful chunk of merged work, not just at the end of a milestone.

## Code rules

- Match the surrounding style: short modules, a header comment saying what the module is for, comments
  only where they explain *why*.
- Commands: `define-command` with `#:title`, `#:aliases` (plain words people might type), `#:help`
  (one plain sentence ending in a period), `#:icon` if it appears in a menu, `#:menu`/`#:menu-order`, and keys
  per platform (`#:keys`, `#:keys/mac`, `#:keys/windows`). `#:when` for "does it apply right now".
- Anything a user or an extension can register (commands, keys, hooks, modes, toolbar items, context items,
  status segments, settings) must call `register-undo!` (`rackmac/owner.rkt`) so it unloads with its extension.
- Dialogs that ask the user something are parameters (see `confirm-save-changes` in `rackmac/saving.rkt` and
  `confirm-discard-changes` in `rackmac/ext/base/commands.rkt`) so tests can answer them.
- Painted widgets keep drawing in a pure function of their inputs so they can be tested on a `bitmap-dc%`.
- No new dependencies beyond the standard Racket distribution without asking.
- Security rules (data files, subprocesses, documents that run nothing) are in [SECURITY.md](../SECURITY.md),
  "Rules for anyone changing Rackmac"; extension trust is in [TRUST.md](TRUST.md).

## Architecture and extensions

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

## Tests

- Compile: `raco make -j 2 rackmac-text/*.rkt rally/*.rkt rally/*/*.rkt rally/*/*/*.rkt rackmac/*.rkt rackmac/*/*.rkt rackmac/*/*/*.rkt rackmac/*/*/*/*.rkt tools/*.rkt tests/*.rkt main.rkt`
  (the deeper levels reach folders such as `rackmac/ext/library/ui/`). After a change that adds or removes an `ext/`
  folder or file, delete the three stale built-in lists first (Architecture, rule 3).
- **Green means an exit code.** One file: `raco test tests/<file>.rkt`, never `racket tests/<file>.rkt`, which prints a
  failure and still exits 0. Several: `racket tools/sweep.rkt --log <folder> <files>`; everything:
  `racket tools/sweep.rkt` (`--jobs N` runs N files side by side). The sweep's exit code counts: a file whose log
  holds "send: no such method" is LOG, and LOG is a failure. In a pipe, take the test's own status (`set -o pipefail`), never a summary line or a grep.
- **The sweep's serial list.** Timing tests, the load-sensitive ones (among them `command-context-test`, `code-engine-test`,
  `status-bar-test`, `outline-engines-test`, `docling-structure-law-test`: they pass alone and fail or time out beside
  other files), the Scribble pair and the system-clipboard users run alone after the parallel part, one run each, no
  retry, and that run counts in the exit code (`serial-files` in `tools/sweep.rkt`).
- **Never the real config folder.** A test that reads a setting requires `tests/isolated-home.rkt` right after
  `no-front.rkt` (a throwaway `RACKMAC_HOME`, and `RACKMAC_TEST`), and the sweep sets `RACKMAC_TEST` for every file;
  under `RACKMAC_TEST` or `RACKMAC_SMOKE`, `config-dir` raises when `RACKMAC_HOME` is unset. Set a fresh one for every
  run you start by hand: `RACKMAC_HOME=$(mktemp -d) raco test tests/<file>.rkt` on macOS and Linux;
  `$env:RACKMAC_HOME = (New-Item -ItemType Directory (Join-Path $env:TEMP (New-Guid))).FullName` first in Windows
  PowerShell. A plain app run is not guarded: it uses `~/.config/rackmac` (macOS, Linux) or `%APPDATA%\rackmac`
  (Windows).
- **A test loads the Language it opens a tab in.** Under `RACKMAC_TEST`, `new-buffer!` with an unregistered mode raises
  (Architecture, "A missing Language").
- Docling documents: `tests/data/docling/` holds a few of Docling's own sample files (MIT, see the README
  there). `RACKMAC_DOCLING_CORPUS=<a docling checkout> raco test tests/docling-json-test.rkt` also
  round-trips every ground-truth JSON in Docling's repository. When Python and `docling-core` are installed,
  `tests/docling-oracle-test.rkt` also loads saved documents with `DoclingDocument.load_from_json`; without them it
  says so and skips (a virtual environment works: put its `bin` first on `PATH`).
  `RACKMAC_DOCLING_SAMPLES=<folder>` runs the Reading view and Check Conversion tests on the ten real samples of
  docs/DOCLING-MODE-DESIGN.md §11.1 too (`tests/docling-reading-test.rkt`, `docling-check-test.rkt`).
  `racket tools/docling-render.rkt --out DIR [--theme dark] [--view structure] FILE.json` draws a Docling page into
  PNG tiles without a window, for before-and-after images.
- `rackmac-markdown/` (docs/MARKDOWN-DESIGN.md) is a separate sibling package with its own tests:
  `raco test rackmac-markdown` (no install needed; it also runs unlinked).
- `rackmac-kernel/` (docs/KERNEL.md, Core 1) is the new core: values, transactions, presentations, commands, the registry
  and scope, layers of trust, and time, with no window and no other dependency than rackmac-text. Nothing in `rackmac/`
  may require it, nor it `rackmac/` (`tools/layers.rkt`). `raco test rackmac-kernel` runs its tests; they need rackcheck
  and `rackmac-lens`. Two of them are gates: every export has a contract and a manual entry with a running example
  (`rackmac-kernel/tests/interface-test.rkt`), and the order of the modules and the three boxes of state are fixed
  (`rackmac-kernel/tests/layering-test.rkt`). `racket rackmac-kernel/bench/keystroke.rkt --gate` is the 1 ms keystroke gate, for the
  reference Mac's quick check. The manual: `raco scribble --dest DIR rackmac-kernel/scribblings/rackmac-kernel.scrbl`.
- `rackmac-lens/` (docs/PRESENTATIONS.md §3.6) is a tiny sibling package, `racket/base` only: the
  lens-law property-test helper the app's tests, rackmac-docx and the Docling tests share. `raco test rackmac-lens`;
  the app's tests require it by relative path, as they do rackmac-markdown.
- `rally/` (Rally, named by the owner 2026-12-20: the widget toolkit is its own package, with no dependency on Rackmac or
  on Skia; it draws through racket/draw) is the toolkit grown from Rackmac's own controls: the drawing layer
  (`rally/gfx.rkt`), the theme (`rally/theme.rkt`, colours, fonts and metrics as one immutable value), the shared
  look, the elements and the native hosts (`rally/host/`: Cocoa, GTK, Windows and a headless one for tests). Nothing
  in `rally/` may require `rackmac/` (the layer lint's rule; rackmac-text is the one library it uses), and Rackmac
  never loads racket/gui (`tests/gui-free-test.rkt`, #793). Rackmac's side is `rackmac/rally-app.rkt` (the window
  shell) and `rackmac/rally-host.rkt` (the host services it installs). Tested by `tests/gfx-test.rkt`, the tests on
  `tests/rally-window.rkt` and Rally's own `rally/tests/`.
  Rally lives in its own repository, [marctjones/rally](https://github.com/marctjones/rally), with its milestones,
  issues, CI and its own tests (`rally/tests/`, run here by `raco test rally/tests`); `rally/` here is a git submodule
  pinned to one of its commits. Clone with `git clone --recurse-submodules`, or run `git submodule update --init`
  once in an existing checkout; after pulling a commit that moves the pin, `git submodule update`. A change to Rally is
  made and pushed in that repository (a checkout of it next to this one, or `rally/` itself), then the pin is moved
  here with `git add rally` in a commit of its own. As a submodule, Rally finds rackmac-text as the sibling
  `../rackmac-text`, so the app, its tests and Rally share one instance of it.
- `rackmac-flow/` (#730) is the flowing-text model every flowing document shares (blocks, runs, comment and revision
  layers, operations that return their exact inverse, and the lens interface formats join through), `racket/base`
  only. Its reference is Scribble (`rackmac-flow/scribblings/`); its property tests use rackcheck, a test-only
  dependency (`raco pkg install rackcheck-lib` once), and `raco test rackmac-flow` runs them.
- `rackmac-slides/` (#740) is the slide model (decks, slides, frames of flowing text, builds, layouts, invertible
  operations, the slides lens), in the `models` layer; `rackmac-mdslides/` (#741) reads pandoc and Marp Markdown decks
  into it and writes a new slide order back into the note's text. Both are documented in Scribble and tested with
  `raco test rackmac-slides rackmac-mdslides`; `rackmac/ext/slides/` draws, presents and exports them on Rally.
- **Format libraries and shared models stand alone** (#726, #727). A format library (`rackmac-docx`,
  `rackmac-markdown` and the packages the format split adds) and a shared model (`rackmac-flow`) are usable by any
  Racket program: each requires only the packages its row in `tests/format-layering-test.rkt` names, never
  `gui-lib`, `ffi/unsafe/objc` or anything of `rackmac/`, and `draw-lib` only where its row says so; its
  `info.rkt` declares no more. A format joins its model through a lens over its own tree (owner decision D1),
  whose laws (GetPut, PutGet, the byte round trip) `rackmac-lens/state.rkt` checks; `tests/format-round-trip-test.rkt`
  states each library's round trip. A new library gets a row in the layering test and a corpus in the round-trip
  test in the commit that adds it; `tools/layers.rkt` puts models in the `models` layer, below the libraries.
- Packages (#285): the checkout root is not a package. `rackmac/` is the app package (single
  collection `rackmac`, `rackmac/info.rkt`); `rackmac-markdown/`, `rackmac-docx/` (the Word core,
  docs/RICH-DOCUMENTS-DESIGN.md), `rackmac-text/` (the text engine's model) and `rally/` (the widget toolkit) are the library
  packages it depends on; tests/, tools/ and docs/ are never installed. Install all five in one command from the checkout root, all copied or all
  linked: `raco pkg install --auto ./rackmac-markdown ./rackmac-docx ./rackmac-text ./rally ./rackmac` (or with `--link`);
  `commonmark-lib` is an optional build-only oracle dependency of the library, fetched by `--auto`.
  Then `(require rackmac/api)` and `#lang rackmac` resolve anywhere, and
  `racket -l- rackmac/app [file ...]` launches the installed app. Do not install `.` itself: a
  multi-collection root would install tests/ and tools/ as collections, and its nested
  rackmac-markdown/ conflicts with the library package (if you linked the root under the old
  instructions, `raco pkg remove` it first; `raco pkg show` names it). A `--link`ed app with a copied library
  loads two instances of the library, so link both or copy both. The app requires the libraries
  by relative path (`../rackmac-markdown/main.rkt`), which holds in a checkout and when the packages
  are installed side by side, as `raco pkg install` puts them. Nothing needs installing to work from the checkout: `racket
  main.rkt` puts the checkout on the collection path itself. CI tests the uninstalled checkout,
  then installs both packages and checks `racket -l rackmac/api`.
- CI (`.github/workflows/test.yml`; the gating jobs run on macOS, Apple-silicon Racket 9.3 CS; a `linux` job
  compiles and runs every test file under a virtual display and reports without gating yet; no Windows job yet): `build` compiles once and caches
  every `compiled/` directory under a key of the Racket version, architecture and a hash of all
  sources; `app-tests` runs `tests/**/*.rkt` in 4 shards (sorted files dealt round-robin, so new
  tests are picked up with no list to edit); `library-tests` runs the markdown, lens and docx
  suites; `package-and-app` checks the package install and builds and smoke-tests `Rackmac.app`.
  `ci-ok` needs them all and is the one check to require in a branch ruleset. Each job re-runs
  `raco make`, so a stale cache is rebuilt, never trusted. A newer push to a ref cancels its older
  run. To reproduce a shard locally: `RACKMAC_NO_FRONT=1 raco test <files>`.
- The Mac app (#286; macOS only, the Windows and Linux packages are not built yet):
  `racket tools/build-mac-app.rkt --smoke` builds `dist/Rackmac.app` (not
  committed) from package copies in a private `PLTADDONDIR` (`dist/build/addon`): `raco exe
  --gui` on a generated launcher that requires `(submod rackmac/app main)` (giving app.rkt
  itself by path clashes with `++lib rackmac/api`), then `raco distribute`, `iconutil` and
  `plutil`. Inside the bundle modules are embedded, not files: never build a path to a sibling
  module at runtime (use `define-runtime-path` / `define-runtime-module-path-index`, which raco
  distribute follows), and a library an extension may require must be embedded (`++lib` in the
  build tool; eval.rkt shares the app's embedded libraries with the extension namespace).
  `RACKMAC_SMOKE=1` (rackmac/smoke.rkt) starts the app, runs the startup checks, prints one line
  each and exits without showing the window; CI runs it on the bundle with Racket moved away.
  The icon is drawn by tools/app-icon.rkt; `racket tools/app-icon.rkt assets` rewrites the
  committed SVG masters and preview in assets/icon/ (a drift test compares them).
- Every change adds or updates tests. Prefer behavior tests through the real registry and the app's window on
  Rally's headless host (`tests/rally-window.rkt`: `open-test-window!`, `window-press!` with `#:mods '(mod)` for
  Command on the Mac and Control elsewhere, `window-type!`, `pump-for!`; `tests/md-view-test.rkt` shows how), and
  assert through hooks and state.
- Generated docs have drift tests: the README shortcut table (`rackmac/cheatsheet.rkt`). Regenerate it when it
  changes. `tests/no-emacs-test.rkt` guards the default registry against Emacs vocabulary.
- GUI test files `(require "rally-window.rkt")` (or `"headless-host.rkt"`) FIRST, so Rally's host is the headless one:
  nothing reaches the screen or takes keyboard focus, and racket/gui is never loaded.
- Never launch the GUI (`racket main.rkt`), send keystrokes, or take screenshots from an automated agent.
  Visual checks are done by the maintainer session, announced to the owner first, launched with
  `RACKMAC_NO_FRONT=1` so the window never takes focus. **Exception:** when the owner directs a session to
  do interactive testing (as on 2026-09-26), that session may launch the app and drive it with simulated
  keyboard and mouse input. It announces each launch and why, quits the app after each check, and types
  only test data. Subagents it starts still follow the rule above.

## Finding your way in the code

Two tools answer "what is where, and who uses it" without reading whole files. Both see the expanded
program, so a `require` a macro adds, `prefix-in`, `rename-in` and uses inside macros are all counted,
which grep misses.

- `tools/module-map.rkt` (reads the module list and layers from `tools/layers.rkt`; prints to standard
  output, or `--out FILE`; nothing is written to the checkout). Run `raco make main.rkt` first: a module
  whose compiled file is stale is compiled in memory on every run, which is slow.
  - `racket tools/module-map.rkt map [PREFIX ...]`: one entry per module, with its layer, size, the first
    sentence of its header comment, what it provides, which checkout modules and libraries it requires,
    and who requires it. `map rackmac/ui/` maps one directory. The whole map is large (about 300 KB);
    `map --brief` gives one line per module (path, layer, size, header sentence), about 60 KB, the overview
    to read first.
  - `racket tools/module-map.rkt deps FILE`: the same entry for one module.
  - `racket tools/module-map.rkt impact FILE`: every module that requires FILE, directly or not, with its
    layer: what a change to FILE can break, and what a move has to take along.
  - `racket tools/module-map.rkt who-uses NAME [PREFIX ...]`: where NAME is defined and every use by
    import, as `path:line:col`. It expands only the modules that require a provider of NAME (a second or two
    each), so it is the check before a rename or a move.
  - `racket tools/module-map.rkt unused [PREFIX ...]`: requires a module does not use. Run it after a split.
    A module required only for its effects (one that registers commands, say) is listed too: check before
    deleting. `tests/module-map-test.rkt` covers the map, `impact` and `who-uses`.
- racket-langserver for Claude Code's LSP tool (go to definition, find references, hover, document
  symbols, rename) on `.rkt` files. The plugin is `.claude/marketplace/racket-lsp/`, enabled in
  `.claude/settings.json`. Each machine needs `raco pkg install racket-langserver` once (a development
  tool, not a dependency of the app), then `claude plugin install racket-lsp@rackmac-tools --scope project`
  if Claude Code does not offer it. A new Claude Code session picks it up.
  - Warm-up: `documentSymbol` answers at once, but definition, hover and references need the file
    analysed first (about 40 to 60 s for a large module on a loaded machine; the first diagnostics for
    the file mark the end). "No definition found" or "No hover information" on a file you just opened
    means "not analysed yet", not "no such symbol": wait and retry. If calls keep timing out, kill the
    `racket -l racket-langserver` process; Claude Code starts a new one on the next call.
  - Scope: references cover only files the server has opened and analysed. For a repo-wide answer use
    `racket tools/module-map.rkt who-uses NAME`.

Two more development tools help write and tidy code. Like racket-langserver they are installed per
machine and are not dependencies of the app: `raco pkg install resyntax fmt`.

- Resyntax suggests refactorings from a library of rules (a `let` that can be `define`s, an old form
  with a newer one, a needless `begin`, and so on), each shown with the code before and after.
  `racket -l- resyntax/cli analyze --file FILE` (or `--directory DIR`) only reports; `fix` with the same
  arguments rewrites the files. Use `analyze` on the modules a change touched, and apply a suggestion only
  where it reads better: never `fix` a whole directory in one commit, since parallel sessions edit the same
  files. It expands each module fully, so it is slow: about 2 to 3 minutes a file (82 to 816 lines) on a
  loaded machine, and a `--directory` run over a package did not finish in 23 minutes. Give it one
  `--file` per changed module, several runs in parallel if need be, never a directory; raise
  `--analyzer-timeout 60000` when it says an analyzer timed out. Its suggestions are style (mostly `let`
  to internal `define`), not bugs, and its rewritten code comes out in fmt's layout, so copy the idea into
  the house layout by hand rather than running `fix`. (Its launcher is not on `PATH`, hence
  `racket -l- resyntax/cli`.)
- fmt (`raco fmt FILE` prints the formatted file; `-i` rewrites it) formats Racket code. Its style is not
  this code base's: it puts each `provide` name and `let` binding on its own line and does not keep
  end-of-line comments aligned, so on an existing module it rewrites most lines (picker.rkt: 337 changed
  diff lines of 283). Use it on a new file before its first commit, if at all; never reformat an existing
  module.

## Commits, issues, releases

- Small commits, each with passing tests. Message: a short summary line naming the GitHub issues
  (`(#59, #60)`), a blank line, bullets saying what changed and why, the test count change, then the trailer
  `Co-Authored-By: <model> <noreply@anthropic.com>`.
- Push to `origin main`. Close each finished issue with `gh issue close N --repo marctjones/rackmac
  --reason completed --comment "Done in <sha>. Tests: <file>."`; comment instead if only partly done.
- GitHub issues and milestones are the plan and the source of truth for status. (The generated roadmap file, its data
  file and its tools were removed on 2026-12-21; git history has them.)
- Work is organized in **phases**. Each phase ends with an annotated tag `v0.N.0` on `main` and a GitHub
  pre-release with notes, made by the maintainer after a review. Before a major change of direction, tag
  the current state first so it can always be returned to. Tags so far: `v0.1.0` foundation, `v0.2.0` native
  desktop shell (checkpoint before the office/notes re-plan).
- **Milestone tags.** Between phase tags, each closed GitHub milestone gets an annotated pre-release tag
  `v0.N.0-alpha.K` on `main` (N = the release being built, K counting up from 1), pushed, with a GitHub
  pre-release whose notes name the milestone and its issues. The phase still ends in `v0.N.0`. Versions
  stay v0.x.
- **Handoff.** No dated plan, hand-off note or status board is committed. An owner decision goes into
  `docs/DECISIONS.md`; the architecture is `docs/ARCHITECTURE.md`; the state of the work is the GitHub milestones.
  (The tracks board, the hand-off notes and the dated plans up to 2026-12-19 were removed on 2026-12-21, and
  `docs/HANDOFF.md`, the older per-tag file, on 2026-12-10; `git log -- docs/HANDOFF.md` has it.)
