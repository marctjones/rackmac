# Handoff: the platform designs and Phase 0a of the text engine (written 2026-12-12)

_From the session that assessed the codebase, wrote PLATFORM-DESIGN §10 and TEXT-ENGINE-DESIGN, and built Phase 0a.
Start the next session from this page, then `docs/TEXT-ENGINE-DESIGN.md` §8 (the plan, with Phase 0a's status) and
`docs/PLATFORM-DESIGN.md` §10. The earlier `docs/HANDOFF-2026-12-13.md` still holds for everything not mentioned here._

## State of the repo

- **`main`** is at `ce1c5a1` (plus this page's update), pushed, in sync with `origin/main`. On it since the last
  handoff: `c21817e` (PLATFORM-DESIGN §10, the two hosts), `5d1dd10` (TEXT-ENGINE-DESIGN plus links from DESIGN.md,
  PLATFORM-DESIGN and TRACKS), and **Phase 0a, merged 2026-12-13** as `ce1c5a1` (branch `phase0-seam`: `671193d`, the
  code, and `ae0b1a0`, this page). The branch is deleted; it was never pushed. `main` had not moved since the branch was
  cut, so the merged tree is the tested one.
- Full local test run on `main` at `665eb23` (this session, one file at a time): 167 files, **1,878 tests, all passing**.
- Full run on `phase0-seam` at `671193d` (one file at a time, the Scribble files with `-j 1`): 168 files, **1,890 tests,
  all passing** (1,878, plus 13 in `seam-test.rkt`, less the one Matters test removed).
- `dist/Rackmac.app` is still the build from `70c3d2a` (older than Matters and this work): rebuild with
  `racket tools/build-mac-app.rkt --smoke`.

## Owner decisions made in this session

- **The order of the text-engine work (TEXT-ENGINE-DESIGN §10 question 1): approved.** The seam first (Phase 0), the
  pure model package `rackmac-text/` alongside it (Phase 1), the renderer spike last (Phase 2).
- ~~Native controls stay for the window's chrome (no Skia toolkit).~~ **Reversed 2026-12-13** (the owner, 2026-12-13: "We definitely want to move to a skia base[d] rendere[r] instead of using native controls. the accessibility features are not wor[t]h it.")
  Later the same day the owner settled the drawing library: "Yes, use racket/draw". Rackmac moves to **custom controls
  drawn with `racket/draw`** (Cairo and Pango, cross-platform, shipped with Racket) behind a drawing layer of its own, in
  place of native controls; Skia stays possible later, behind that layer, only if the Phase 2 spike shows `racket/draw` is
  too slow. Accessibility (VoiceOver, the native text services) is not a reason to keep native controls. This settles TEXT-ENGINE-DESIGN §10 questions 2 and 3 and changes its §6;
  PLATFORM-DESIGN principle 3 and UI-DESIGN's scope rule carry a note.

Still waiting on the owner: PLATFORM-DESIGN §7 questions 1, 3, 4, 5 and §10.5 question 6; TEXT-ENGINE-DESIGN §10
question 4 (question 5 is decided: "Chrome too", and the chrome moves "After the spike", TEXT-ENGINE-DESIGN §8); `docs/PRODUCT.md`'s "Native controls" line,
which only the owner edits.

## What was done

1. **An assessment** (in conversation, not a doc): it compiles cleanly and runs; the off-screen render
   (`tools/window-render.rkt`) and smoke mode (`RACKMAC_SMOKE=1 racket main.rkt`) both work without touching the screen.
   Smoke reports "init FAIL" with an empty `RACKMAC_HOME`: by design, it checks an `init.rkt` loads.
2. **PLATFORM-DESIGN §10**: both hosts half-exist. `make-sidebar-panel-view` is built and tested but nothing calls it;
   `document-view<%>` plus codecs already put a model's view in the canvas's place but are not exported. Proposes the
   compact sidebar panel, `bench-table%`'s missing methods, `basic-document%`, `#:kind` on `define-mode`, documents with no
   derived `text%` copy, and conformance tests as the definition of done.
3. **TEXT-ENGINE-DESIGN**: a text engine of Rackmac's own in five layers (immutable chunk tree; change sets that markers,
   selections and undo map through; text properties and four kinds of decoration; immutable state with fields,
   decoration providers, transaction filters and listeners; views separate from state), a renderer spike between a
   painted canvas and TextKit 2 with fixed criteria, and Phases 0 to 4.
4. **Phase 0a, built** (branch `phase0-seam`; conformance test `tests/seam-test.rkt`, 13 tests passing):
   - `rackmac/buffer-api.rkt` (new), exported from `rackmac/api`: `text-buffer?`, `buffer-path`,
     `buffer-read-only-reason`, `buffer-length`, `buffer-substring`, `replace-range!` (one undo step; `#f` when the
     document refuses), `call-with-edit-group`, `buffer-selection`, `set-buffer-selection!`, `buffer-line-count`,
     `buffer-position->line`, `buffer-line-start`, `buffer-line-end`. The first API exports under `racket/contract`.
   - Markers in the same module: `make-marker` (`#:side 'before|'after`), `marker-position`, `marker-buffer`,
     `marker-side`, `delete-marker!`. Moved by the `text-edited` hook, so never by a decoration swap; held weakly; checked
     against a plain-string model over 20 runs of 40 random edits, then undo.
   - `document-supports?` in `rackmac/document.rkt`; `buffer%` answers `'(text)` from `document-capabilities`. The four
     `is-a? … text%` tests (`document-kind.rkt`'s `text-document?`, two in `commands.rkt`, one in `ui/find-bar.rkt`) now
     ask the capability, so the 25 gates built on `text-document?` follow unchanged.
   - `rackmac/hook-names.rkt` (new): the 47 hooks the core runs, with arguments, public or internal, and when they run;
     exported as `hook-names`, `hook-description`, `hook-public?`. The test fails if a `(run-hook '...)` in `rackmac/` is
     missing from it, or an entry is run nowhere.
   - `rackmac/ext/matters.rkt` uses only the seam: no `send` left. `tests/matters-test.rkt` lost the one test that pinned
     the dead "folded" check.
   - Docs: TEXT-ENGINE-DESIGN §8 has "Phase 0a" and "Phase 0b" paragraphs and §10 records the decision;
     PLATFORM-DESIGN M3 is marked "did not hold".

## Findings to know

- **M3 did not hold.** With a real Formatted view and a canvas, a closed front-matter block's text is in `buffer-string`
  (`fold-snip%`'s `get-text` is the source); an edit inside it applies, the fold stays closed and re-summarizes, and
  undo is clean. An edit inside a collapsed **section** opens that fold. The old guess came from headless buffers, which
  have no snips. Lesson: test fold behaviour with a canvas attached (see `tests/seam-test.rkt`'s `folded-note`).
- **The API had no contracts at all** before this work, and no buffer functions beyond six helpers; extensions reached
  `text%` through `send`. `buffer-api.rkt` now lists in `api.rkt` which `buffer%` methods are public.
- **Racket's Cocoa backend**: input methods are minimal (`setMarkedText:` is treated as a dead key, the candidate window
  is placed, no inline composition), and canvases publish no accessibility tree, so today's `text%` editor gives
  VoiceOver nothing. Both matter for the renderer choice.
- **The `.docx` view is already an `NSTextView`** (`docx-view.rkt`): the precedent for renderer option (B).

## What is next

1. ~~**Merge `phase0-seam` into `main`**~~ Done 2026-12-13 (`ce1c5a1`, pushed).
2. ~~**Phase 0b**~~ Done 2026-12-13 (#532, merged at `49eaf09`; what was left on `text%` is in TEXT-ENGINE-DESIGN §8). Was: (TEXT-ENGINE-DESIGN §8): route `commands.rkt`'s ~90 buffer calls and the other core modules through the
   seam; contracts on the rest of `rackmac/api`; move `library/linked-from.rkt` onto the seam. Phase 0's "done when" is
   met only after this.
3. **Phase 1 can start alongside** in its own session: `rackmac-text/` as a pure package beside `rackmac-markdown/`,
   sharing no files with the app. Brief: TEXT-ENGINE-DESIGN §4 and §8 Phase 1.
4. **A baseline benchmark of `text%`** (small): a 100 MB file of short lines, one 5 MB line, typing latency at the end,
   the numbers the Phase 2 spike must beat, recorded in TEXT-ENGINE-DESIGN.
5. Then the hosts: G2 (sidebar sections; Tags and Linked From) with the G3 index readers listed in PLATFORM-DESIGN
   §10.2, and G1 (document providers, including a document with no derived copy).
6. From the earlier handoff, still open: the live-app pass (owner away from the Mac), the Outline listing a level-2
   heading, Tags showing "No tags yet" for front-matter tags (seen again in this session's render, for a note outside any
   Library folder, so probably not indexed rather than a bug), the possibly dropped fifth v0.4 fix, and the README and
   GitHub description still saying "Emacs-style desktop editor".

## How to run things (learned here)

- Tests one file at a time with a timeout. In zsh, `-j 1` must be passed as two words, not through an unquoted
  variable, or `raco` reports "invalid jobs" and the file does not run:
  `perl -e 'alarm 240; exec @ARGV' raco test -j 1 tests/scribble-build-test.rkt`.
- See the window without the screen: `RACKMAC_HOME=<scratch> racket tools/window-render.rkt --out DIR --size 1400x900 FILE.md`.
- A fold-sensitive check needs `set-markdown-view! b 'formatted` and an `editor-canvas%` on the buffer, as in
  `tests/seam-test.rkt` and `tests/front-matter-fold-test.rkt`.

## Standing rules (unchanged)

macOS first *(Superseded 2026-12-19: Rackmac is fully cross-platform; see `docs/PRODUCT.md`.)*; pre-v1.0 only; modern shortcuts only; nothing named after Emacs in anything a user sees; announce GUI
actions; never click Allow; develop on a branch and merge to `main` without pull requests; run test files one at a time.

## Choosing a model for the next sessions

Sonnet is enough for Phase 0b (mechanical routing through the seam, with `tests/seam-test.rkt` as the pattern) and the
benchmark. Use Opus for Phase 1 (the change-set algebra and the chunk tree are where design mistakes are expensive)
and for the G1 document-provider interface.
