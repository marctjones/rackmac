# The fast path: every feature into extensions in big moves, no compatibility (Fable, 2026-12-19)

_For the coordinator, the lead and the owner. A plan only: no code written, no test run, nothing edited in the
repository. Read on local `main` at `855f931` (the freeze commit). It replaces §4's waves 7 to 9 and §10's unstarted
briefs of `docs/PLAN-2026-12-18-BEYOND-EMACS.md` ("the old plan"); the old plan's command model (waves 4 to 6) is
merged and stays. Numbers marked **(m)** I counted today with a require-graph script
(`edges.py`, string-literal relative requires; it agrees with INVENTORY's Appendix C, which used compiled requires);
**(q)** are quoted. The owner's words: "moves everything to the new architecture quickly instead of a step at a
time with no regard for backwards compatibility"._

## Current state (lead fp3, 2026-12-20): read this first

**`docs/FAST-PATH-DECISIONS-2026-12-19.md` §7–§13 override the body below wherever they differ.** The body is the
morning's plan and is not rewritten. The restart's plan is Fable's restart plan (`fable-restart-plan-2026-12-19.md`
in the session notes): its section 3 says who does what, its section 4.1 lists the code still to write.

- **Base:** `main`. The first merge (the train `b7cd0da` + Document kinds up to `bfe24a6` + four test repairs) is on
  `main` since `ecc1b72`. `fp/feature-moves-base`, the provisional bases and the train are no longer bases; every
  session restacks onto the `main` hash the lead names.
- **Moved so far:** `text-tools`, `clipboard-history`, `publishing`, `export`, `tables`, `comments`,
  `session-and-file-changes`. F1 81.
- **The rule for the core** (§10): the core is what every document needs whatever its format, plus what must work with
  every extension left out (open a window, show, type, undo, save, back up, quit, load extensions). Anything that
  knows one file format, or that a person could switch off, is an extension. A parser is a library with an owner;
  no core module requires it.
- **Formats are extensions:** Word takes `docx-lib.rkt`; Docling takes `docling/*` and `table/docling.rkt`;
  `rackmac-docx/` and `rackmac-markdown/` stay sibling libraries. One **Markdown** session takes Markdown out of the
  core and then moves it.
- **Crash recovery is core.** Session restore, file changes and Compare are the ordinary extension
  `session-and-file-changes` (priority 20, moved). **There is no Safety lane, no `safety` rank and no `essential?`.**
- **Sessions:** Loader and checks, Markdown, Document kinds 3, Library 2, Writing tools 2 work (at most five working
  builders); Base 2 is parked until Writing tools parks after Spelling. One lead runs trains and the screen window;
  the coordinator merges and pushes.
- **The gate:** no generated move (`tools/move-feature.rkt`) until the Loader session's items 3 and 4 (tests off the
  real home and the sweep's load-sensitive list; F9, F10 and the core-list reasons) are on `main`.
- **Green** is an exit code: `raco test <file>`, or the sweep's (decisions §11). Run the app, smokes and tests only
  with a fresh `RACKMAC_HOME`.
- **Ratchets:** F1–F8 as below, plus **F9** (no core module requires a format library or a format's module) and
  **F10** (no core module names a feature's mode, setting, hook or command). F8's core list gives a reason per module.
- **After the moves (owner, 2026-12-20): architecture first.** The order is `docs/PLAN-2026-12-20-BETTER-EMACS.md` §7
  (decisions §13), which supersedes §10's numeric order. Before that change: the hardening order in §10, with item 12 split: **12a** (Linux CI gating, a Windows CI job)
  first, and **12b** (the macOS-only rework list) as its own lane beside items 1–11 (decisions §12).
## 0. Summary

1. **The move was never the slow part; the rule was.** An extension may `require` only a hand-made door (`api.rkt`
   and four `*-api.rkt` files), so every feature waited for each name it uses to be exported and contracted one at
   a time: over 400 private names across the feature rows (q, INVENTORY §2, with overlap) and 481 method sends in Library, Word and Docling alone (q, INVENTORY §7), through SERVICES, MENUS,
   CHROME, ENGINE-LANGUAGE, five TWINS and CONTRACTS. Without compatibility that queue is unnecessary: **once
   features are out, what is left in the core *is* the API**, as in Emacs. An extension may require any core module.
2. **What cannot be skipped is small and countable.** The core requires a feature in **25 places in 13 files**
   (m; plus `eval.rkt`'s two built-ins), `app.rkt` requires 55 feature modules and calls nine `enable-*!` functions (m), and 26 requires cross
   between features (m). Cut those and every move is `git mv` plus a path rewrite done by a tool.
3. **So: cut first, then move.** Three sessions side by side make the core feature-free and build the loader
   (stage 1). Four lanes side by side then move all sixteen features (stage 2). One session closes (stage 3).
   **About 9 building sessions and 8 to 10 trains**, against the old plan's about 45 sessions and 18 to 20 sweeps
   in ten stages one after another (q, HARD-PARTS §0). My estimate, not a measurement: **two working days**.
4. **Two decisions are the owner's** (§7): that the whole remaining core is public to extensions, with contracts
   put back afterwards; and how crash recovery behaves as an extension.

## 1. What "fully migrated" means

"Feature modules outside `ext/` = 0" can be reached by renaming files, so it is only one of eight checks. All
eight live in one new test, `tests/migration-test.rkt`, written in stage 1 with today's numbers as ratchets that
may only fall; the migration is done when every one is at its target.

| # | Check | Today | Done |
|---|---|---|---|
| F1 | Feature modules outside `rackmac/ext/` (`tools/api-backlog.rkt`: R1, and the wider R1w). **GATE redefines the tool's rows** to the extension map below: as it counts today, zero is unreachable, since it counts the root Language, the document protocol, the config-file readers and the `docling/*` and `table/*` libraries, which stay. Every module kept in the core by ruling is named in "What the core is", so the zero is not by fiat | R1 = 51, R1w = 129 (q, today's rows) | 0 and 0 (new rows) |
| F2 | Requires from a module outside `ext/` to a module inside it (the generated built-in list excepted) | 25 core→feature requires in 13 files (m) | 0 |
| F3 | `app.rkt`: feature modules required; launch calls (9 `enable-*!` and the 5 launch steps at `app.rkt:93-99`; decisions §6) | 55; 14 (m) | 0; 0 |
| F4 | **Core alone runs.** Smoke with no built-in extension loaded (`RACKMAC_BUILTINS=none`): the window opens, a `.txt` opens, and text is inserted, undone and saved **through the buffer API, not through commands**: Save, Undo and the other 74 base commands are `commands.rkt:187-547`, which moves to `ext/base/`, so the core alone has no menus or keys beyond typing. In a checkout and inside `Rackmac.app` | cannot be run | passes in both |
| F5 | **Leave one out.** For each built-in extension, the same API-driven smoke passes with that one and its dependents (rule 4) left out, `base` included | cannot be run | passes for every one |
| F6 | **Unload and reload.** For each built-in: load, unload, and the registries (commands, keys, menus, hooks, panels, status items, view kinds, engine extensions, Languages) are back at their counts; load again and its smoke passes. Its dependents unload first and reload after it (rule 4). Extensions that fail sit on a list in the test | not tested per extension | the list is empty |
| F7 | An extension's requires: any public core module, its own folder, another extension's `api.rkt` only (`tools/layers.rkt`) | — | 0 violations |
| F8 | **The core's contents are a list.** Every module outside `ext/` is named in `migration-test`; a new core module needs a line there | 242 modules under `rackmac/`, 46,300 lines (m) | at most 135 modules and 23,000 lines |

**What the core is, when done** (about 127 of today's modules, 21,600 lines (m), plus the few new registry modules):

- The text engine without Markdown, Find or Spelling: `text-engine/` (15 modules, about 4,700 lines) and
  `rackmac-text/`.
- The shell: `buffer*`, `editor`, `command`, `keymap`, `mode`, `hook`, `owner`, `settings`, `store`, `fileio`,
  `input`, `picker`, `status`, `toolbar`, `menu-registry`, `panel(s)`, `context-menu`, `theme`, `appearance`.
- The window and own-drawn chrome: `frame.rkt`, `ui/` (controls, palette, settings dialog, status bar, toolbar,
  panel view, tokens, layout, gfx, icons, `bench-table`, and the generic painted list split out of `ui/sidebar.rkt`,
  whose Library widgets stay Library's).
- The document protocol: `document.rkt`, `document-kind`, `document-view`, `basic-document`, `projection`,
  `text-first`, `headings`, `document-headings`, `annotations.rkt` (the comment model), `patch`, `doc-style`.
- The root Language: `lang-plain-text.rkt` (a plain text tab, and the registry other Languages join).
- Libraries, public: `rackmac-markdown/`, `rackmac-docx/`, `docling/*`, `table/*` (not `csv-structure`),
  `md-doc`, `md-links`, `md-heading-state`, `md-outline`, `md-table-model`, `date-text`, `pasteboard`,
  `paste-dispatch` (the converter registry), `text-engine/role-styles.rkt` (STYLE-WORDS).
- The boundary: `eval.rkt`, `api.rkt` and the other doors, `lang/*`, the `#lang` readers for shortcuts, toolbar
  and settings files.
- Reclassified as core, because the chrome itself calls them: `show-definition.rkt`, `definition-site.rkt`,
  `ui/definition-menu.rkt`, `cheatsheet.rkt` (205 lines together).
- Launch: `main.rkt`, `app.rkt` (about 40 lines when done), `smoke.rkt`, `no-front.rkt`, `version.rkt`.

**The extensions, when done** (17 folders under `rackmac/ext/`, 112 modules, about 24,400 lines (m)):
`markdown` (15 modules, 3,667 lines), `library` (21, 4,621), `word` (9, 2,450), `docling` (11, 2,933),
`tables` (6, 2,149), `code-languages` (5, 779), `publishing` (9, 1,804), `spelling` (6, 905), `find` (4, 548),
`safety` (recovery, session, file-change, Compare: 6, 1,080), `templates` (2, 306), `comments` (1, 266),
`export` (3, 333), `clipboard-history` (1, 75), `text-tools` (3, 569), `base` (`commands.rkt`, the three
`*-defaults`, `shortcuts-file`, `toolbar-file`, `projection-commands`, `read-only-status`: 8, about 1,640), and
today's `matters` and `tags`.

**Ratchets from the old plan.** R1 and R1w are F1. R2 (layer allow-list, 15) and R4 (prompting commands, 12) hold:
no move may raise them. R5 (untimed extension time) holds. **R3 (bare exports, 58) is suspended** until
hardening (§6), because its meaning changes with decision A.

## 2. The rules that replace the old ones

1. **Public by default.** Every module outside `ext/` is public to extensions except a short private list:
   `main.rkt`, `app.rkt`, `eval.rkt`, `smoke.rkt`, `no-front.rkt`, `builtin-list.rkt`. `eval.rkt`'s
   `public-core-modules` and `refused-libraries` lists and the lint's "only `api.rkt` and `lang/*`" rule are
   deleted, and replaced by that private list. No new `*-api.rkt` door is written. The four that exist stay as
   they are, and `rackmac/api` stays what a person's `init.rkt` uses.
2. **One instance.** A module outside `ext/` that an extension requires must be the app's own instance. Today
   only `api.rkt`'s and `markdown-api.rkt`'s closures are attached (`eval.rkt:42-45`); anything else would be
   instantiated a second time. GATE picks between two ways and says why in its note: **(a, preferred)** generalise
   the resolver that already shares embedded libraries (`share-embedded-libraries`, `eval.rkt:71-93`) so that any
   `rackmac/` module outside `ext/`, and the sibling libraries, is answered from the app's registry and attached on
   first use; it costs launch nothing and also covers a moved extension that requires a feature not moved yet;
   **(b)** attach one module `rackmac/core.rkt` that requires the whole public core, which is simpler but
   instantiates every library (`rackmac-docx`, `docling/*`, `table/*`) at launch, against the 50 ms budget. Either
   way `ext-loader-test` has a two-instance test: a registry written by an extension is read back by the app.
3. **An extension is a folder**, `ext/<name>/main.rkt`; the built-in list writes itself (EXT-LOADER's design note,
   §1 and §2, as written). File names do not change when a module moves: `md-format.rkt` becomes
   `ext/markdown/md-format.rkt`. That keeps the move a path rewrite.
4. **Extensions may depend on extensions, through `api.rkt` only.** `ext/templates/` may require
   `ext/library/api.rkt` and nothing else of Library's. The depended-on extension has a lower `load-order`
   priority; the lint checks both. **Dependents go and come back together:** leaving out, unloading or reloading
   an extension does the same to every extension that requires its `api.rkt`, in order, and the loader works that
   set out from the requires. This replaces "one extension never requires another", which would have pushed
   half of Library back into the core. Keep dependencies few: where a feature only needs to be *told* something
   (Markdown's wiki links, its remembered view), use a core hook or registry instead (§4), so Markdown still
   works with Library left out.
5. **Launch work runs on launch points.** An extension that needs to start something for a real run adds a function
   to one of three launch points that GATE declares in `hook-names.rkt` and `app.rkt` runs, each ordered by
   `load-order`: enables before the window; before the person's extensions (today `load-shortcuts-file!`,
   `load-toolbar-layout!`, so the person's code wins); after the named documents open, with args (today
   `recover-on-launch!`, `restore-session-on-launch!`, `maybe-skip-start-screen!`). The 14 direct calls stay until
   each feature moves; the move deletes the call and adds the handler (decisions §6). Tests run no launch point, so recovery timers, watchers and the spell checker stay off in tests, as now. Nothing enables itself at
   load.
6. **Tests: static require, or the loader, never both for one module.** A test that needs a feature requires its
   module by path (`"../rackmac/ext/markdown/md-format.rkt"`) or requires `tests/builtins.rkt`, a generated module
   that statically requires every built-in's `main.rkt`. The 34 test files that call the loader (m) require no
   `ext/` module statically. `migration-test` greps for a file that does both.
7. **Cut, then move, in two commits.** Commit 1 is by hand: break the feature's inbound and cross edges while the
   files sit where they are. Commit 2 is generated: `racket tools/move-feature.rkt <name> <files…>` does the
   `git mv`, rewrites every require of a moved file in `rackmac/` and `tests/` (159 of 226 test files require a
   moving module by path (m)), fixes the moved files' own relative requires and their `define-runtime-path`,
   `define-runtime-module-path-index` and `dynamic-require` strings (`scribble-build.rkt:82` is one), deletes the
   feature's lines from `app.rkt`, removes the stale `compiled/` files, and ends with a grep that fails if any old
   path is still named anywhere. When a restack conflicts in commit 2, drop it and run the
   tool again.
8. **A single slot stays a single slot while it has one user.** `register-sidebar!`, `register-start-screen!`,
   `set-file-drop-handler!`, `set-editor-menu-popper!` each have one caller (Library). They become lists in
   hardening, not now. Only slots two features fight over are converted during the migration: the view's edit
   planner, delete planner and clipboard filters (keyed by document kind), and the bar above the document (Find's
   bar, the file-change banner, Word's banner).
9. **Every session's done line:** compiles; its named tests and the lints pass with no LOG; `migration-test`
   passes with its ratchets lowered to the new counts; F5 and F6 hold for each extension it made (or the extension
   is added to F6's list with the reason); "what a person sees" is "nothing changes", checked by the tests it
   moved and listed for the live check. As-built notes go in `docs/pieces/<SESSION>.md` (the folder does not exist
   on `main` yet: it arrives with train `e7b0b9a`).

## 3. The sessions

Sizes: lines of code changed by hand, not counting the generated move commit.

### Stage 0: stable `main` (in flight; nothing new starts until it is in)

Train `e7b0b9a`, then the bug-fix train, then the one live check, as §9's freeze note orders them. **Every fix
merges before stage 2 cuts its branches**: fix-keys-ci, fix-docling, FIX-LIVE-1 and batch 2 all edit files that
are about to move, and a fix that lands after its file moved must be redone by hand.

### Stage 1: three sessions side by side (disjoint files; all cut from `main` after stage 0)

| Session | Model | Owns | Does | Deletes | Tested by |
|---|---|---|---|---|---|
| **GATE** (EXT-LOADER, rescoped; same session, new prompt) | Opus, M | `eval.rkt`, `owner.rkt`, `hook.rkt`, `hook-names.rkt`, `app.rkt`, `tools/layers.rkt`, `builtin-list.rkt` (and `core.rkt` only if rule 2 goes way (b)), `tools/move-feature.rkt`, `tests/builtins.rkt`, `tests/migration-test.rkt`, `smoke.rkt`'s loader checks, `tools/build-mac-app.rkt` | Rules 1 to 7 of §2. `RACKMAC_BUILTINS=none` and `RACKMAC_BUILTINS=-name` for F4 and F5. Unload and reload of one extension (#407); `load-init!` reloads the person's files without unloading built-ins. the three launch points (rule 5). A failed built-in is recorded and reported, and launch continues. **Built-ins load before the window is made** (`app.rkt:80-81` builds the frame first today, and rule 8 keeps the sidebar, start-screen and menu-popper slots single, read when the frame is built): the order becomes built-ins, frame, the person's `init.rkt`, documents; or GATE proves each slot is re-read. **Proof inside the same session:** moves `text-tools` (3 modules, drawn UI) and `clipboard-history` (1 module, a launch enable) with its own tool | `public-core-modules`, `refused-libraries`, the hand-kept built-in list, the lint's `ext` rule; `.rkt` in extension names | `ext-loader-test` (folder, order, unload, reload, failed load); `migration-test`; **bundle smoke loads a folder extension that draws**, with F4 inside `Rackmac.app`; launch A/B with `tools/keystroke-ab.rkt` |
| **ENGINE-CUT** (from VIEW-API-A's tip `e885d15`, with STYLE-WORDS and ENGINE-LANGUAGE-lite stacked) | Opus, L | `text-engine/document.rkt`, `view.rkt`, `view-kinds.rkt`, `engine-extensions.rkt`, `buffer-api.rkt`, `lang-plain-text.rkt`, `lang-engines.rkt`, `editor.rkt:60-70`, every `md-*` and `md-engine-*` file, `find-marks`, `spell-marks` | Makes the engine and the root Language name no feature. VIEW-API-A's registries, plus what VIEW-API-B listed: planner, delete planner and clipboard filters as registries keyed by document kind (planner signature as CURSORS' note fixed it: per range, last first), the inactive pane's deriver registered by Markdown (`document.rkt:700-712`), match and spelling marks as ordinary registered mark kinds (`view.rkt:451`), the backup-restorer registry in a core module. Markdown registers everything through those from where its files sit. `status-defaults`' Markdown view item becomes Markdown's own registration. Old briefs MD-1, MD-2, MD-3a/b/c and VIEW-API-B are its checklist of known edges, not its steps. **Commits in this order, each compiling and passing Markdown's tests, each a hand-over point:** (1) stack VIEW-API-A, STYLE-WORDS, lite; (2) restorer registry and `lang-engines.rkt` gone, `lang-plain-text.rkt` feature-free; (3) match and spelling marks registered, `view.rkt` and `document.rkt` free of Find and Spelling; (4) planner, delete planner, clipboard filters keyed by document kind; (5) the pane deriver and the last `md-engine-*` requires out of `document.rkt`; (6) Markdown's cross edges of §4 | the 11 requires from `document.rkt` (6), `view.rkt` (1), `lang-plain-text.rkt` (2) and `lang-engines.rkt` (2) into features; `lang-engines.rkt`; `editor.rkt`'s lazy load of it; `md-engine-styles.rkt:580`'s `dynamic-require`; the single-slot setters at `view.rkt:205, 216` | the 116 Markdown test files (q) passing; a test that loses a feature it got through `editor.rkt`'s lazy load or `document.rkt`'s requires (18 require `lang-engines.rkt`, about 44 more open a `.md` file) gets one explicit require of that feature's entry module, about 60 in all (decisions §6). Each feature's entry module requires its parts (`lang-markdown-engine.rkt` the `md-engine-*` files, `find-highlight.rkt` `find-marks.rkt`); ENGINE-CUT does not touch `app.rkt`, which already requires both engine Languages; keystroke A/B on the 300 KB note within noise; a test that a second planner for another document kind does not replace Markdown's |
| **SHELL-CUT** | Opus, M | `frame.rkt`, `commands.rkt` (edges, the four find commands, `find-in-list!`, `launch!`), `ui/palette.rkt`, `ui/sidebar.rkt` (split), `ui/bench-table.rkt` and `ui/outline.rkt` (require lines), `platform.rkt`, `ui/find-bar.rkt`, one add-only line in `app.rkt`. It touches no `md-*` or `lang-*` file and not `api.rkt` (ENGINE-CUT's, for VIEW-API-A's lines) | A bar slot above the document (list, owner undo): the find bar and the file-change banner register in it, and the four find commands (`commands.rkt:633-669`) move into Find's module with the bar, `find-in-list!` going to a core module, so `base` does not depend on `find`. The palette takes its note source from a registry (the cheat sheet is core). `launch!` moves out of `commands.rkt` into a core module (`platform.rkt` if the layer lint allows). `ui/sidebar.rkt` is split: the names `bench-table.rkt` and `ui/outline.rkt` take go to a core module under `ui/`; `bench-table.rkt` stays (every panel is drawn with it). **The kind registry is not stage 1** (`document-kind.rkt` answers by mode symbol and requires no feature: hardening; decisions §6) | the 5 requires from `frame.rkt` (3), `ui/bench-table.rkt` (1) and `ui/palette.rkt` (1, the index) into features (6 more go by reclassifying `show-definition`, `definition-menu`, `cheatsheet` and `date-text` as core, GATE's; `api.rkt`'s two and `smoke.rkt`'s one go with their features' moves, lanes A and B); `frame.rkt`'s exported `find!`, `replace-current!`, `replace-all!`, `show-find-bar!`, `hide-find-bar!` (no re-export) | the find, file-change, palette, panel and status-bar tests unchanged and passing; a test with two bars registered; `commands.rkt` requires no Find module and no Find module requires `commands.rkt` |

When all three are merged, F2 and F3's "55" are at 0 except for `app.rkt`'s list of features not moved yet, and
that list is the only shared file left.

### Stage 2: four lanes side by side (three building at once; all cut from `main` after stage 1)

Each lane is one session moving several features one after another, one pair of commits per feature (rule 7), so a
worker that runs out of context hands over between features. Each feature: its cross edges ruled as in §4, its
launch work on its launch point (rule 5), its `main.rkt`, its `load-order`, and its F5 and F6 lines.

| Lane | Model | Features, in order | Notes |
|---|---|---|---|
| **A: the engine's features** (ENGINE-CUT's session continues, or a fresh one from its hand-over) | Opus | `markdown`, `find`, `spelling`, `code-languages` | Markdown's move is the generated commit only: ENGINE-CUT already cut it. `code-languages` → `spelling` edge (`spell-marks`) becomes a Language property the Spelling extension reads |
| **B: Library and what depends on it** | Opus | `library`, then `templates`, `export`, `publishing` | Library's `api.rkt` exports folders, recents, wiki, search and the index door. `ui/sidebar.rkt`, `ui/outline.rkt`, `ui/start-screen.rkt` move with it. `publishing` also requires `ext/code-languages/api.rkt`: it merges after lane A's `code-languages` |
| **C: the document kinds** | Opus | `tables`, `docling`, `word`, `comments` | Three native views (`table-view` and `docx-view` through ffi). Their libraries are already apart and public (`table/*`, `docling/*`, `rackmac-docx/`). No send survey is needed: under rule 1 a method on a public class is public |
| **D: safety** | Sonnet, after a one-page failure note the lead answers | `safety` (recovery, session, file-change, Compare) | Marked `essential?`; a failed load shows a banner and never deletes a backup (decision B). The test loads a safety extension that raises and checks the backup is still on disk |

### Stage 3: close (one session, alone)

| Session | Model | Does |
|---|---|---|
| **BASE + CLOSE** | Sonnet, M | Moves `base` (`commands.rkt` whole into `ext/base/`; splitting it by theme is hardening). `app.rkt` loses its last feature require. Lowers every ratchet in `migration-test` to its target and deletes the F6 list. Rewrites the README's extension guide and `docs/DEVELOPMENT.md` for rules 1 to 6. Then the live check on the screen: one pass over every feature's main action, and `Rackmac.app` |

## 4. The cross edges, ruled (26 requires between features (m), and the core's inbound ones)

| Edge today | Ruling | Who |
|---|---|---|
| Docling → `md-engine-styles` (12 style names) | Core library `text-engine/role-styles.rkt` (STYLE-WORDS, built) | ENGINE-CUT |
| Code, Docling, Markdown, plain text → `recovery.rkt` (`register-backup-restorer!`) | The registry moves to a core module; `safety` reads it (ENGINE-LANGUAGE-lite, adjusted) | ENGINE-CUT |
| Word → `md-format.rkt` (Bold, Italic, Strike, Link) | Core `inline-format.rkt`, as Fable's earlier review ruled | ENGINE-CUT |
| Templates → `md-view` (`set-markdown-view!`) | `set-buffer-note-view!` in the engine core (TEXT-API's `note-view.rkt`) | ENGINE-CUT |
| Markdown → `library/recents`, `library/wiki-ui` (`md-links-open.rkt:24` `follow-wiki!`; `md-view.rkt:36-42` the remembered view) | No dependency. A core link-opener registry that Library joins for wiki links; a `note-view-changed` hook and a "view for this path" registry in the engine core that Library's recents answers. Markdown works with Library left out | ENGINE-CUT |
| `commands.rkt`, Tables → `paste-dispatch` | `paste-dispatch.rkt` is a core registry; only clipboard history is the extension | GATE |
| `commands.rkt`, `shortcuts-file`, the chrome → `show-definition`, `definition-menu` | Reclassified as core | GATE |
| Comments, `annotations.rkt` → `insert-date`, `date-text` | `date-text.rkt` is a core library; Comments uses it, not `insert-date` | lane C |
| Code → `spell-marks` | A Language property ("check comments and strings only") that Spelling reads | lane A |
| Export, Templates, Publishing → Library | `ext/library/api.rkt` | lane B |
| Publishing → `code/colorers`, `lang-code-engine` | `ext/code-languages/api.rkt` | lane B |
| Library, Templates → `commands.rkt` (`launch!`) | `launch!` moves to a core module (`platform.rkt` or `fileio.rkt`) | SHELL-CUT |
| `commands.rkt` → `frame.rkt`'s find exports (`find`, `replace`, `find-next`, `find-previous`, `commands.rkt:633-669`) | The four commands move into Find's module with the bar; `find-in-list!` goes to a core module, so `base` does not depend on `find` (decisions §6) | SHELL-CUT |
| `status-defaults` → `md-view`, `md-view-commands` | The item is Markdown's own registration | ENGINE-CUT |
| `api.rkt` → `library/index-api`, `code/colorers` | Dropped from `api.rkt` when the feature moves; its `api.rkt` exports them. `ext/tags.rkt` (`library-index-*`, lines 26-51) and `ext/matters.rkt` are rewritten to require `ext/library/api.rkt` in the same commit | lanes B and A |
| `smoke.rkt` → `pandoc.rkt` | The check asks a registry; Export registers it | lane B |

## 5. In-flight work: keep, finish, fold or drop

| Work | Verdict |
|---|---|
| Train `e7b0b9a` (TEXT-API, SWEEP-FAST, FIX-FM, SERVICES) | **Finish and merge.** `--jobs 3` and `keystroke-ab` are used by every later train. `text-api` and `services-api` stay as doors; nothing is added to them |
| Bug-fix train (bundle fix, FIX-LIVE-1, fix-keys-ci, fix-docling, fix-525-540, #591, batch 2 with #548, #589+#590) | **Finish and merge, all before stage 2** |
| VIEW-API-A (`e885d15`, built) | **Keep.** ENGINE-CUT's base; merges with it |
| EXT-LOADER (design note and bundle fix; no loader code yet) | **Keep the session, rescope to GATE.** Its note's §1 and §2 stand. Three answers change: an extension may require another's `api.rkt`; public by default; names without `.rkt` |
| STYLE-WORDS | **Finish; stack under ENGINE-CUT.** It cuts Docling's edge into Markdown. Its `markdown-api` export is no longer needed and is harmless |
| ENGINE-LANGUAGE-lite | **Finish, adjusted; stack under ENGINE-CUT.** Keep the restorer registry (moved to a core module); drop the `services-api` wrappers |
| TWINS (just started, no code) | **Drop.** The libraries are public as they are under rule 1. It returns only if the owner says no to decision A |
| CURSORS slice 1 (note answered, no code) | **Park until done.** It is a new feature that owns `view.rkt` for days. ENGINE-CUT builds the planner with its per-range shape, so it resumes without a reshape. Its D2 question waits with it |
| MULTI-REPARSE | **Park** with CURSORS |
| MD-1, MD-2, MD-3a/b/c, VIEW-API-B (briefs) | **Fold** into ENGINE-CUT and lane A |
| CONTRACTS, MENUS, CHROME, DOC-KINDS, LIFECYCLE, SEND-SURVEY, M1 to M8 | **Replaced.** Their minimum (bar slot, kind registry, launch hook) is in stage 1; the rest is hardening |
| "Fable gates every large brief" (the owner's rule) | Proposed, **for the owner to confirm with decision A**: one review pass over the three stage-1 prompts together, then one over the four lane prompts, instead of a review per brief. Until confirmed the rule stands as it is |

## 6. Order, parallelism and trains

- **Trains** (full sweep `--jobs 3`, about 8 minutes, then `build-mac-app --smoke`; one at a time on the lock):
  1 and 2 stage 0; 3 GATE; 4 ENGINE-CUT (with VIEW-API-A, STYLE-WORDS, lite); 5 SHELL-CUT (3 to 5 may share one
  train if they are ready together: their files are disjoint); 6 to 8 stage 2, each train taking whichever
  features are ready across the lanes, in dependency order (`library` before `templates`, `export`,
  `publishing`; `code-languages` before `publishing`); 9 BASE + CLOSE. A red train drops the branch whose tests
  failed and sweeps the rest again, as now.
- **Building slots:** three at a time (the shared rule). Stage 1 uses exactly three. In stage 2, lane D starts when
  the first of A to C frees a slot, or runs fourth: it is Sonnet and small.
- **While stage 0 sweeps, start the cheap parts now:** the lead writes the three stage-1 prompts from §3; GATE's
  worker may continue now on what does not depend on decision A: the folder rule, the generated list, unload and
  reload, the launch hook and load order, `move-feature.rkt`. Rules 1 and 2 (public by default, one instance) wait
  for the owner's answer.
- **Critical path:** stage 0 → GATE → lane B (`library`, then three dependents) → BASE + CLOSE. **ENGINE-CUT is the
  largest session and the likeliest to run long** (it is the old MD-1 to MD-3c, VIEW-API-B and the mark kinds in
  one): its six commits are hand-over points, and if it is past commit 3 when GATE and SHELL-CUT merge, lanes B, C
  and D start without waiting for it (none of them needs commits 4 to 6).
- **The only shared file in stage 2 is `app.rkt`'s list**, one module per line. Two lanes deleting neighbouring
  lines conflict; the resolution is always "both deletions", and the tool redoes it.
- **Hardening, after done, in any order and never blocking:** contracts on the public core (R3, with a new
  count), the remaining single slots, `commands.rkt` split by theme, loading Word, Docling and Publishing on first
  use if launch needs it, then CURSORS and MULTI-REPARSE. Item 11 (decisions §11, 2026-12-20): feature bindings and
  checks the core still holds move to their owners (Markdown registers its keys; each owner's smoke-registry check
  replaces `smoke.rkt`'s named ones). Item 12 (decisions §11, 2026-12-20): Windows and Linux CI jobs that build, run
  the sweep and the bundle smoke, gating merges like macOS; then the four macOS-only gaps (the .docx view on
  NSTextView, Pages via osascript, the rich pasteboard, Keychain) each get a cross-platform path or a recorded
  per-system fallback.

## 7. Risks, and the owner's two decisions

| # | Risk | Guard |
|---|---|---|
| 1 | **No folder extension has ever loaded inside `Rackmac.app`**, and the bundle has been red since MD-LIB. Embedded modules reach the extension namespace by a second path (`eval.rkt`, `declare-from-app!`) | GATE proves it with a drawn folder extension before anything else moves, and lane C's first move (`tables`, ffi) proves it for native views. **Fallback, decided in GATE and not later:** built-ins are instantiated in the app's own registry with `current-extension` set. Registrations are still owned and unload still works; reloading a built-in's code then needs a relaunch |
| 2 | Two instances of one module (a test requires it and the loader loads it) give silent wrong results | Rule 6 and its grep in `migration-test`; rule 2's single attach |
| 3 | Launch time: 112 modules through the loader. The owner allowed 50 ms | Launch A/B on every stage-2 train. Over budget: the same fallback as risk 1, then load on first use for Word, Docling, Publishing |
| 4 | Menu, toolbar and status order change when load order changes | Every built-in declares a `load-order`; items already carry explicit order numbers; `menu-kinds-test` catches it |
| 5 | A registry call on every keystroke where a direct call was | Keystroke A/B on ENGINE-CUT's train, same load, median of many rounds |
| 6 | A bug fix lands on a file after it moved | Stage 0 merges every fix first; after that, fixes are written against the new paths |
| 7 | A large session runs out of context mid-move | One pair of commits per feature; hand-over at 75% between features |
| 8 | With everything public, an extension can break the editor in ways a contract would have named | Accepted for now (decision A). R5's timing still names a slow extension; a failed load is reported and launch continues |
| 9 | Between trains `main` is green but not shippable (unload incomplete, order unchecked by eye) | No release is cut until BASE + CLOSE and its live check |

**Decision A (needed before GATE writes rules 1 and 2; nothing else waits).** May an extension use *anything* left in the core, with
contracts and a tidied public surface put back after the move? Recommended: **yes**. It is what makes the path
fast, and nothing outside this repository depends on the API yet. Saying no keeps the curated doors, brings back
TWINS, MENUS, CHROME and CONTRACTS, and roughly triples the work.

**Decision B (needed before lane D).** Crash recovery and session restore move out of the core like everything
else, but cannot be switched off, and if they ever fail to load the app shows a banner and keeps every backup for
the next launch. Recommended: **yes**. The alternative is to leave "never lose work" in the core as the one
exception, which is defensible for this audience and costs F1 six modules.

**Owner's answers (2026-12-19):** Decision A **yes**: an extension may use anything left in the core; contracts and a
tidied public surface come back after the moves. Decision B **yes**: crash recovery and session restore move out like
everything else, cannot be switched off, and a failed load shows a banner and keeps every backup. The Fable gate stays
**per brief**: each large or risky brief gets its own Fable review before its prompt goes out (not one pass per stage).

Unchanged and still the owner's: pushes to origin, and the old plan's open questions 3 and 8.

## 8. Not checked

- I ran no build, sweep or bundle. The graph numbers come from source text, cross-read against INVENTORY's
  Appendix C; `tools/api-backlog.rkt` was not rerun (R1 = 51 and R1w = 129 are the coordinator's figures).
- Whether attaching one module that requires the whole core costs launch time: GATE measures it.
- Whether `namespace-attach-module-declaration` carries a folder extension's ffi modules inside the bundle: risk 1.
- The paused branches' code beyond their diffstats (VIEW-API-A 710 lines, STYLE-WORDS 89, lite 64).
- The module and line targets in F8 are from today's files; GATE sets the real list.
