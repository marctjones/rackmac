# Developing Rackmac

Rules for anyone (person or agent) changing this repository.

## Product rules

- **Modern shortcuts only.** Defaults follow macOS, Windows, Microsoft Office and Chrome conventions.
  No Emacs-style key sequences in the defaults; `tests/shortcuts-test.rkt` enforces this. There is no Emacs
  preset (dropped 2026-10-10).
- **A native app, not Emacs.** macOS and Windows users must never meet Emacs: no Emacs command names in
  `#:aliases`, help text, titles, menus or dialogs, and no Emacs vocabulary ("buffer", "major mode", "kill",
  "yank", `*starred*` names). Use office words ("Document/Tab", "Language", "Activity log", "Cut", "Paste").
  Never rename a command's symbol;
  `tests/vocab-test.rkt` pins them (add new names there).
- **Native controls, modern layout.** Follow `docs/UI-DESIGN.md`. Colors come from `rackmac/ui/tokens.rkt`
  (roles, light and dark); spacing from `rackmac/ui/layout.rkt`; icons from `rackmac/ui/icons.rkt`.
- **Fully cross-platform.** macOS, Windows and Linux are equal targets (owner, 2026-12-19); releases cover all
  three. A call that exists on one system only lives in a module `tests/platform-lint-test.rkt` lists, behind one
  interface with an implementation or a working fallback on the other two. Prefer drawing with `racket/draw` to a
  native view. An issue that breaks one system is a bug, not later work (label `platform:windows` / `platform:linux`
  only to sort, never to defer).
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
- Dialogs that ask the user something are parameters (see `confirm-save-changes`, `confirm-discard-changes`
  in `rackmac/commands.rkt`) so tests can answer them.
- Painted widgets keep drawing in a pure function of their inputs so they can be tested on a `bitmap-dc%`.
- No new dependencies beyond the standard Racket distribution without asking.

## Tests

- Run everything: `raco make rackmac/*.rkt rackmac/ui/*.rkt rackmac/lang/*.rkt rackmac/library/*.rkt rackmac/docling/*.rkt rackmac/table/*.rkt tests/*.rkt main.rkt && raco test tests`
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
- `rackmac-lens/` (docs/TEXT-FIRST-SURFACES-DESIGN.md §9) is a tiny sibling package, `racket/base` only: the
  lens-law property-test helper the app's tests, rackmac-docx and the Docling tests share. `raco test rackmac-lens`;
  the app's tests require it by relative path, as they do rackmac-markdown.
- Packages (#285): the checkout root is not a package. `rackmac/` is the app package (single
  collection `rackmac`, `rackmac/info.rkt`); `rackmac-markdown/`, `rackmac-docx/` (the Word core,
  docs/RICH-DOCUMENTS-DESIGN.md) and `rackmac-text/` (the text engine's model) are the library packages it depends on;
  tests/, tools/ and docs/ are never installed. Install all four in one command from the checkout root, all copied or all
  linked: `raco pkg install --auto ./rackmac-markdown ./rackmac-docx ./rackmac-text ./rackmac` (or with `--link`);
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
- CI (`.github/workflows/test.yml`, macOS, Apple-silicon Racket 9.3 CS): `build` compiles once and caches
  every `compiled/` directory under a key of the Racket version, architecture and a hash of all
  sources; `app-tests` runs `tests/**/*.rkt` in 4 shards (sorted files dealt round-robin, so new
  tests are picked up with no list to edit); `library-tests` runs the markdown, lens and docx
  suites; `package-and-app` checks the package install and builds and smoke-tests `Rackmac.app`.
  `ci-ok` needs them all and is the one check to require in a branch ruleset. Each job re-runs
  `raco make`, so a stale cache is rebuilt, never trusted. A newer push to a ref cancels its older
  run. To reproduce a shard locally: `RACKMAC_NO_FRONT=1 raco test <files>`.
- The Mac app (#286): `racket tools/build-mac-app.rkt --smoke` builds `dist/Rackmac.app` (not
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
- Every change adds or updates tests. Prefer behavior tests through the real registry and the real (hidden)
  window (`tests/window-test.rkt`, `tests/toolbar-test.rkt` show how: `make-main-frame` without `show`,
  drive controls with `command`, synthetic `key-event%`/`mouse-event%`, assert through hooks and state).
- Generated docs have drift tests: the README shortcut table (`rackmac/cheatsheet.rkt`),
  `ROADMAP.md` (`racket tools/roadmap.rkt`). Regenerate them when they change. `tests/no-emacs-test.rkt` guards the default
  registry against Emacs vocabulary.
- GUI test files `(require "no-front.rkt")` FIRST (before racket/gui) so tests never take keyboard focus.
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
- GitHub issues are the source of truth for status. `ROADMAP.md` is the initial plan.
- Work is organized in **phases**. Each phase ends with an annotated tag `v0.N.0` on `main` and a GitHub
  pre-release with notes, made by the maintainer after a review. Before a major change of direction, tag
  the current state first so it can always be returned to. Tags so far: `v0.1.0` foundation, `v0.2.0` native
  desktop shell (checkpoint before the office/notes re-plan).
- **Milestone tags.** Between phase tags, each closed GitHub milestone gets an annotated pre-release tag
  `v0.N.0-alpha.K` on `main` (N = the release being built, K counting up from 1), pushed, with a GitHub
  pre-release whose notes name the milestone and its issues. The phase still ends in `v0.N.0`. Versions
  stay v0.x.
- **Handoff.** Long sessions keep `docs/TRACKS.md` ("Start here") current after every merge: the branch and CI state,
  what is in flight, what waits on the owner and the next work, so a fresh session can pick up. (`docs/HANDOFF.md`, the
  older per-tag file, was removed on 2026-12-10; `git log -- docs/HANDOFF.md` has it.)
