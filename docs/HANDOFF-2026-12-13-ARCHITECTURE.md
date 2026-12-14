# Handoff: an architecture beyond Emacs's (written 2026-12-13)

For the next lead session. The owner asked for a fresh session that **focuses on the improvements that make
Rackmac's architecture better than Emacs's**, not on the surface. Read this, then `docs/TRACKS.md` ("Start here"),
then `docs/TEXT-ENGINE-DESIGN.md` §4 (the model as built) and §8 (every phase as built, and the plan).

## State of the repo

- `main` at `46abe77` (or later), pushed; the only branch; no worktrees. All 174 test files pass, one at a time,
  2,104 tests (combined run, 2026-12-13). CI was green on `aa83ab6`; later pushes not checked.
- Merged in the last two days (each a `--no-ff` merge; issues closed):
  - **Phase 0**, the seam (`rackmac/buffer-api.rkt`): core and features stop calling `text%` (#532, #533).
  - **Phase 1**, `rackmac-text/`: a pure, immutable model. Rope of 1 KB UTF-8 chunks, change sets, markers,
    **selections with several ranges**, range sets, properties, decorations, an **undo tree** (`history.rkt`:
    an edit after an undo starts a branch), and an editor state changed only by transactions, with **state fields,
    transaction filters and listeners** (`state.rkt`) (#534).
  - **Phase 2**, the drawing layer `rackmac/ui/gfx.rkt` over `racket/draw`, and a spike view that passed the
    speed criteria; the owner accepted its one edge case and chose no Skia for now (#535).
  - **Phase 3, steps 1 to 3**: plain text opens in the new engine behind Settings → Experimental
    (`text-engine-plain-text`), with no `text%` copy; the seam works on the engine's state, so line tools and text
    commands work there; Find's matches are `mark` decorations the view draws (#537, #539, #543).
  - **Phase 3, steps 4 and 5 (Wave C, merged later on 2026-12-13; see `docs/PLAN-2026-12-13-MERGE-AND-ARCHITECTURE.md`
    §1.0)**: step 4, spell check on a worker thread in engine tabs, reading immutable snapshots in chunks, its
    results mapped forward through edits made meanwhile, with the view's mark styles made general (#545,
    `ff7e4c6`); step 5, markers, decoration sets and document providers in `rackmac/api`, the same on both engines
    (#544, `387a4d7`; an extension's underline on an engine tab checked by pixels in `52f2d06`).
  - **The chrome, step 4 (Wave C)**: the palette, pickers and Library search on Rackmac's own controls, with a
    columned list (#546, `42b2fde`).
  - **The chrome, steps 1 to 3**: Rackmac's own controls in `rackmac/ui/controls/` (seven controls, an icon
    button, a toolbar button, a Tab order of its own); Settings, the find row, banners, the recovery dialog and the
    toolbar use no native control (#536, #538, #542).

## Owner decisions (2026-12-12 and 13), all recorded in TEXT-ENGINE-DESIGN §6, §8, §10

- Seam first, then the model, then the renderer. Custom controls drawn with `racket/draw` replace native controls,
  the chrome included; "the accessibility features are not worth it". The chrome moves after the spike (done).
- Reuse `racket/gui`'s windows, panels, canvases, events, menu bar, Open/Save panels, clipboard and printing; keep
  right-click menus and alert boxes native; each control a `canvas%` subclass (§8 "The chrome").
- Accept Phase 2's one slow case; `racket/draw` stays, Skia only behind the layer if ever needed.
- The engine goes into the extension API (#544, §8 Phase 3 plan item 6).

## Where Rackmac aims to beat Emacs, and how far it has got

DESIGN.md §1 keeps Emacs's architecture (a small core, commands, modes, a live extension language, docs built in)
and replaces the surface. The engine lets it go further than Emacs in these places. Each row says what exists.

| Beyond Emacs | Why Emacs can't easily | In Rackmac today | Next |
|---|---|---|---|
| **Immutable snapshots for background readers** | Buffers are mutable; Lisp runs on one thread | The state is immutable; spell check reads snapshots on a worker thread in engine tabs (step 4, #545) | Autosave on a worker (item 4), the Library index and export reading snapshots |
| **Transactions as the one edit path, with filters and listeners** | `after-change-functions` see edits one at a time, after the fact, with no way to refuse or rewrite them | Built in `state.rkt`; the seam's edit groups become one transaction and one undo step | Expose filters and listeners to extensions (#547), with contracts |
| **Positions and decorations that follow edits, for everyone** | Emacs has markers and overlays too: this row is parity, made stronger by living in an immutable state mapped through transactions | Markers and `mark` decorations in the model; Find and spell check use them; markers, decoration sets and document providers are in `rackmac/api`, the same on both engines (step 5, #544) | Filters, listeners and state fields for extensions (#547) |
| **An undo tree in the core** | `undo-tree` is a package; core undo is linear with undo-as-edit | `history.rkt` is a tree | A way to see and choose branches (none yet) |
| **Several selections and several views of one state** | Multiple cursors and indirect buffers are add-ons | The selection holds several ranges; two views of one state are tested | Splits in the app; several cursors in the view |
| **Large files and long lines** | Very long lines were slow for years; recent versions mitigate it | 100 MB opens in 0.44 s; a keystroke in a 5 MB line costs 3 µs in the model | Measure in the real app (the owner's week) |
| **Lawful, tested projections** | Nothing comparable | `rackmac-lens` property tests | Use them for Markdown on the engine (Phase 4) |
| **Contracts at the API boundary** | Elisp has none | Contracts on `rackmac/api`'s plain functions; #544's markers and decoration functions are exported without `contract-out` | Contracts on #544's exports and on #547's filters and listeners |

**What still breaks DESIGN.md's own principles:** two text engines (principle 5) until code files (plan item 5)
and Markdown (Phase 4) move; core features extensions can't reach (principle 4) until #544. DESIGN.md §1 still says
surfaces are "drawn by native controls"; that wording is out of date since the owner's decision.

## Suggested order for the next waves (each piece in its own session, the lead merges)

Pieces in one wave touch different files. Briefs must name the files the other sessions own.

1. **Wave C** (merged 2026-12-13, §1.0 of the plan): (a) **#544, the engine in the extension API** (Opus, high): the principle-4 gap, and the test of
   whether the model's API is right. (b) **Spell check on a worker** (Opus, high; §8 Phase 3 plan item 3): the first
   reader of an immutable snapshot off the GUI thread. (c) **The chrome's palette and pickers** (Sonnet; §8 "The
   chrome", order item 4), which needs the list with columns. #544 touches `rackmac/api.rkt` and the seam; spell
   check touches `spell*.rkt`, a new worker, and the view's decoration drawing; the palette touches `picker.rkt`,
   `palette.rkt`, `library/search-ui.rkt` and `rackmac/ui/controls/`.
2. **Wave D**: autosave and recovery on a worker (plan item 4); splits (several views in the app); the sidebar's
   filter row (chrome item 5).
3. **Then**: code files on the engine (plan item 5), the document tabs and start screen (chrome items 6, 7), and
   Phase 4 (Markdown) once the owner's week of use finds no lost text. When Phase 4 lands, `text%` can go.

## Working method that held up

- The lead merges each branch with `git merge --no-ff`, no pull requests, then archives the session and deletes
  the branch and worktree. File an issue per piece as a sub-issue of epic E20 (#350), labelled `model:*`, `size:*`,
  `track:0`.
- Start sessions fresh with a short brief that points at the issue and the design doc. The app often ignores the
  requested effort at start: set it with `set_session_effort` right after.
- **Before any test sweep, compile every module under `rackmac/` and `tools/`**
  (`raco make $(find rackmac tools -name '*.rkt' -not -path '*/compiled/*' -not -name info.rkt)`); a stale `.zo`
  shows as `instantiate-linklet: mismatch`, twice mistaken for a failure on 2026-12-13.
- Run tests one file at a time with a 240 s alarm, never the whole suite at once. After merging two branches, run
  every file on the combined code before pushing. A branch whose merged tree equals its tested tip can be pushed on
  its own sweep.
- Live checks: `RACKMAC_HOME=<scratch> RACKMAC_NO_FRONT=1 racket main.rkt FILE` with a scratch `settings.rkt`
  (`#lang rackmac/settings` then e.g. `(text-engine-plain-text #t)`); Stage Manager is on, so a window that never
  takes focus lands in the strip. For full-size images use `tools/window-render.rkt` (`--find`, `--settings`).
  Announce every launch and capture; send no keystrokes; stop the instance after.

## Waiting on the owner

- **#541**: a week of real use with the new engine on, and checking Settings, the find row and the toolbar by hand
  (scroll wheel over a control, Tab, Return, Escape, first focus). A wheel that does not scroll needs a fix.
- **Full Keyboard Access**: Tab reaching checkboxes and buttons in the main window (now click-only).
- Whether the system Open/Save panels stay the system's (assumed yes).
- `docs/PRODUCT.md`'s "Native controls" line (only the owner edits it); issue #249 (Skia) in the icebox.
- TEXT-ENGINE-DESIGN §10 question 4 and PLATFORM-DESIGN §7 questions 1, 3 to 5, §10.5 question 6.
- #540 (`picker-test.rkt`'s rare crash) is open, not reproduced.
