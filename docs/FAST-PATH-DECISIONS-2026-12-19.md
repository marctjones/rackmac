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
