# Fable (gate): two decisions, and corrections to the fast-path plan (2026-12-19)

_For lead w7c and the coordinator. Read on `main` at `e6c7bc8` (stability train 2 merged). Nothing was run. The plan
is `docs/FAST-PATH-PLAN-2026-12-19.md`; the owner answered A yes, B yes, and kept the gate per brief (`2722179`)._

## 1. ARGS-SWEEP batch 2: keep the work, park the branch, do not hold stage 1

- **What it is:** `claude/wave6-args-sweep-2-4e2a9e`, three commits (`757aab1`, `049fa8f`, `d34108d`: six commands ask
  through the palette, R4 12 → 6) and a WIP commit `c41392a`. 316 lines in 16 files (counted against its trial base
  `1963d3d`).
- **Why not now:** it edits `commands.rkt` (79 lines) and `ui/palette.rkt` (20), which SHELL-CUT owns in stage 1,
  `api.rkt` (ENGINE-CUT's), and `library/folders.rkt` and `office.rkt` (lane B's). Its one red test, `workflow-test`
  case 8 (a mouse drag: "no pixel of the engine's view is over position 6"), has no known cause, so nobody can say how
  long the fix takes. It is feature work, not a bug a person meets. Stage 1 should not wait on it.
- **Why not drop:** the three commits are finished and lower a ratchet. Git follows the renames when a commit is
  cherry-picked after the moves, because the plan keeps file names.
- **So:** one small session **after BASE + CLOSE**, first on the hardening list. It cherry-picks the three commits
  onto `ext/base/commands.rkt` and the moved Library and Export files, and resolves the `commands.rkt` and
  `palette.rkt` hunks by hand against SHELL-CUT's changes. It drops `c41392a`. Before touching the drag failure it
  runs `workflow-test` on `main` and on the branch back to back (train 2 swept 216 of 216, so `main` passes today).
- **#548** (a click on a picker row does not choose it) was queued behind batch 2 for the same files. It rides the
  same session, after the cherry-pick. Until then R4 stays 12, and `migration-test` holds it there.

## 2. #589 + #590 (a refused or rewritten edit group leaves markers and effects on text never committed): after stage 2, beside BASE + CLOSE, before the final live check

- **Not before stage 1.** The fix is in `text-engine/document.rkt`'s group code (`:126-137`, `:376-490`) and
  `buffer-api.rkt`'s marker section and `rewrite-transaction`. ENGINE-CUT is the single writer of both files and the
  longest session; a correctness fix ahead of it costs a piece and a train on the critical path. The owner also said
  no new bug fixes before the bulk moves.
- **Not inside ENGINE-CUT.** It is subtle (two maps in turn, not one composition; restore at untell, not only on
  refusal) and deserves its own tests and its own review. Mixed into a 3,000-line cut it would be reviewed by nobody.
- **Not beside stage 2 either,** though its core files do not move then: four lanes already share three building
  slots, and lane A's generated commit moves `find-marks.rkt`, one of the three files the fix gives a `#:map`.
- **After stage 2 it is written once, against the final shape.** ENGINE-CUT turns Find's matches and the spelling
  marks into ordinary registered mark kinds, so the three effects the earlier review named by file
  (`find-marks-effect`, `ext-marks-effect`, the field set) will not be the same three. BASE + CLOSE owns
  `commands.rkt` and the docs; the fix owns the group code. They share no file, so they build side by side and ride
  the closing train, and the final live check covers the fix.
- **Two lines this puts into ENGINE-CUT's prompt** (I will check for them):
  1. ENGINE-CUT changes nothing in the group code beyond what registering the mark kinds needs, and its as-built
     note lists every effect `end-group-now!` attaches when it is done, with file and line.
  2. **Any effect type ENGINE-CUT adds or reshapes that holds text positions declares a `#:map` from the start**
     (`rackmac-text/state.rkt:67-75` already takes one; no effect type in the app declares one today). That costs a
     few lines now and is most of #590 later.
- The parked prompt `fix-edit-group-prompt.md` keeps the earlier review's five changes (`fix-edit-group-review.md`);
  it comes back through the gate once more when ENGINE-CUT's as-built note exists, because its line numbers and
  effect names will have changed.

## 3. Corrections to the plan's §5 (the coordinator's branch states arrived after it was written)

| Work | The plan says | Correct |
|---|---|---|
| EXT-LOADER | "design note and bundle fix; no loader code yet" | **WIP code exists** at `35c5cfc`: the generated built-in list, unfinished, with three tests that may be half-edited. GATE's prompt starts from that tip and its first step is to get those three tests compiling or revert them. The bundle fix is merged (train 1) |
| ENGINE-LANGUAGE-lite | "finish, adjusted" | **Complete** at `eaa02cc`. ENGINE-CUT stacks it and makes the one adjustment itself (the restorer registry leaves `recovery.rkt` for a core module; the `services-api` wrappers go) |
| STYLE-WORDS | "finish" | **Complete** at `4324938`; #591 is on its own branch. ENGINE-CUT stacks `4324938` |
| TWINS | "just started, no code" | One of five done, two half-done (`1536904`). **Still dropped** (decision A is yes); leave the branch, delete nothing |
| ARGS-SWEEP batch 2 | in the bug-fix train | §1 above |
| #589 + #590 | in the bug-fix train "if Fable clears it" | §2 above |

## 4. Pace: wait less (from the previous Fable's order note, which the plan did not have)

A piece builds in about an hour and a sweep is 7.6 minutes, so the long pole is waiting, not building. Three rules
for the fast path follow:

- **"Built", not "merged", wherever the next piece only needs the code.** Stage 2's lanes are cut from a trial that
  stacks the three stage-1 tips as soon as all three are *built* and compile together; they do not wait for the
  stage-1 train to merge. If ENGINE-CUT is past its commit 3 when the other two are built, lanes B, C and D are cut
  from GATE + SHELL-CUT + ENGINE-CUT's commit 3.
- **Have the four lane prompts written and through the gate while stage 1 builds,** so each lane starts the minute
  its base exists.
- **Small trains, run as soon as one piece is ready.** A red train should name its piece.

## 5. What the gate will check in each stage-1 prompt (so the lead can get there first)

**All three:** the files it owns match §3 of the plan and overlap no other building session; rule 9's done line is in
it word for word (compile, named tests, lints, `migration-test` with lowered ratchets, F5 and F6 lines, "what a
person sees"); hand-over points are named; the base commit and what is stacked on it are named; it says what is
deleted, not only what is added (no shim, no old path kept beside the new).

**GATE:** starts from `35c5cfc`'s state (§3). Rule 2's choice between (a) the generalised resolver and (b) `core.rkt`
is decided in its design note with a launch A/B, and the two-instance test exists either way. Built-ins load before
`make-main-frame`. The dependents rule (rule 4) is in the loader, not only the lint. `RACKMAC_BUILTINS` is read in
the bundle too. `move-feature.rkt` rewrites runtime paths and ends with the old-path grep. The proof moves
(`text-tools`, `clipboard-history`) are inside the session, and the bundle smoke loads the drawn one. **The fallback
for risk 1 is decided here** and written down. `migration-test` exists with today's numbers. `api-backlog`'s rows are
redefined to the plan's extension map.

**ENGINE-CUT:** the six commits in order, each passing Markdown's tests. The two lines of §2 above. The planner's
signature is CURSORS' (per range, last first, `(cons edits caret)` or `#f`, overlap refuses). The link-opener
registry and the `note-view-changed` hook exist so Markdown has no require of Library. Keystroke A/B on the 300 KB
note by `tools/keystroke-ab.rkt`, same load, median of many rounds. It adds only VIEW-API-A's lines to `api.rkt`.
`md-engine-folds.rkt:27`'s empty require goes. The four shared format commands land in a core `inline-format`
module, so Command-B works in a Word document with Markdown left out.

**SHELL-CUT:** touches no `md-*` file and not `api.rkt`. The bar slot is a list with owner undo and a two-bars test.
`document-kind.rkt` names no feature when done. `launch!` leaves `commands.rkt`. `frame.rkt`'s four exported find
functions are gone, not re-exported.

## 6. Errors in the plan found while reviewing the stage-1 prompts (for the plan's §1, §3 and §4 on `main`)

Read on `main` at `e6c7bc8`. The three reviews themselves went to lead w7c by message.

| Where the plan is wrong | What is true (file and line) | What changes |
|---|---|---|
| §3 SHELL-CUT: "`bench-table.rkt` moves to `tools/`" | `ui/bench-table.rkt` is the painted table every panel is drawn with (`ui/panel-view.rkt:31` requires it). The edge is `bench-table.rkt:22` requiring `ui/sidebar.rkt`, which holds both Library's sidebar widgets and the generic painted list | SHELL-CUT splits `ui/sidebar.rkt`: the names `bench-table.rkt` and `ui/outline.rkt:21` take go to a core module under `ui/`. `bench-table.rkt` stays. §1's core list gains that module; `ui/sidebar.rkt` stays Library's |
| §3 SHELL-CUT: "kind predicates as an open registry, so `document-kind.rkt` names no feature" | `document-kind.rkt:48-53` answers by mode symbol and requires no feature module. It is no F2 edge | The kind registry leaves stage 1 and joins hardening. No Language file is shared between the two cuts |
| §3, §4: the find exports "become Find's" | Their callers are four commands in `commands.rkt:633-669`, which also call `find-in-list!` (`:568`) | The four commands move into Find's module in SHELL-CUT; the list search goes to a core module. Otherwise `base` depends on `find`. SHELL-CUT adds one line to `app.rkt`'s list for `ui/find-bar.rkt` |
| §2 rule 5 and F3: one hook, 9 calls | `app.rkt:93-99` has five more feature calls in a fixed order around `load-init!` and the opening of files | GATE declares three launch points; F3 counts 14 calls |
| §3 ENGINE-CUT: silent on who loads what the cut orphans | `document.rkt` is the only requirer of `find-marks.rkt` and `md-engine-edit.rkt` | Each feature's entry module requires its parts (`lang-markdown-engine.rkt`, `find-highlight.rkt`, `spell-engine.rkt`) |
| §3 ENGINE-CUT: "the 116 Markdown test files unchanged" | 18 tests require `lang-engines.rkt`; about 44 more open a `.md` file and get Markdown only through `editor.rkt`'s lazy load or `document.rkt`'s requires (rough grep) | Such a test gets one explicit require of the feature's entry module. No lazy load comes back |
| §5: "ENGINE-CUT adds two Language lines to `app.rkt`" (the lead's addition) | `app.rkt:45-46` already requires both | ENGINE-CUT does not touch `app.rkt` |

## 7. Feature moves (stage 2): corrections from the lane-prompt reviews (lead fp and the Fable gate, 2026-12-19)

The owner renamed the stages and lanes: stage 1 is **Core cut**, stage 2 is **Feature moves**, and stage 3 is
**Closing** (Base and close, then the Live check). Lanes A to D are the **Writing tools**, **Library**,
**Document kinds** and **Safety** lanes. The four lane prompts and their shared file
(`feature-moves-*.md`) and the gate's four reviews live in the session notes, not in the repository. The changes to the
plan:

| Where the plan is wrong | What changes |
|---|---|
| §3 stage 2, §6: features within a lane move in the listed order, and the depended-on feature goes first | **A feature moves only when no module still outside `ext/` still requires it.** Dependents move first: a moved extension may require an unmoved feature by path (rules 1, 2(a)). The depended-on feature's cut makes its `api.rkt` where its files sit, and repoints the dependents that have already moved. Library lane: `export`, `publishing`, `templates`, then `library`. Writing tools lane: the `dirty->regions` cut, `find`, `spelling`, `markdown`, then `code-languages` (after `publishing`) |
| §6: lanes B, C, D start from ENGINE-CUT's commit 3 | They start then, but `library`, `templates` and `word` move only after commit 6 (`md-view.rkt` → `library/recents`, `md-links-open.rkt` → `library/wiki-ui`, `templates.rkt` → `md-view`, `docx-format.rkt` → `md-format`) |
| §4: Code → `spell-marks` is "a Language property Spelling reads" | It is one generic helper, `dirty->regions` (`code/colors.rkt:27` from `spell-marks.rkt:225`), which moves to a core text-engine module |
| §4: Comments → `insert-date` belongs to lane C | Right, and it must land before `templates` moves (`annotation-panel.rkt:16` → `date-text.rkt`) |
| §1: Find is 4 modules with `search.rkt` | `search.rkt` (the matcher) stays core: `library/search-ui.rkt` requires it too |
| §1: `safety` is 6 modules | 5. `recovery-worker.rkt` is a test driver; it moves to `tests/` (it requires `no-front.rkt`, private) |
| §2 rule 8: Word's banner is a bar-slot user | `docx-banner%` is a child of `docx-view`, not a bar above the document |
| (new) `smoke.rkt` is private, so Export cannot register its pandoc check | A core registry of smoke checks; the default smoke fails without the pandoc check |
| (new) `quick-open-fallback!`, `reveal-argv` in `commands.rkt` are required by Library and Templates | They move to core in the Library lane, so `base` has no dependents at Closing |
| (new) Tests that require a feature by path and call the loader | Each breaks rule 6 when its file moves. Each lane names them and fixes them in the hand commit after the generated one |
| (new) Launch handlers add hooks, timers and threads | They must run with their extension current, or unload leaves what they added (asked of GATE) |
| Decision B, applied | A backup whose restorer did not load is kept and not offered that launch. The failure banner shows whenever Safety is not running in a real run |
