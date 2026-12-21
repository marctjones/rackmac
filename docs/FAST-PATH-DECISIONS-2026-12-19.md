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

## 8. Shortening the critical path: early cut commits, split sessions, rulings (lead fp and the Fable reviewer, 2026-12-19)

The owner raised the build cap from three sessions to five ("yes, raise the cap to five and start both"). The Fable
session is now called **the Fable reviewer**, so it is not confused with GATE. Every change below was checked by the
Fable reviewer before a session acted on it.

| What the plan said | What changes |
|---|---|
| §6: a Feature moves lane starts from `fp/feature-moves-base`, after the Core cut and the move tool | **Early cut commits.** The Document kinds, Library and Writing tools lanes start early on provisional bases (`fp/doc-kinds-provisional-base` `2b2e498`; `fp/early-cuts-base` `d12f671` = main `ca39c38` + GATE `9bf7e54` + ENGINE-CUT commit 3 `b2a4c8b`). They make only rule 7's hand-written cut commits, and run their tests on the base first so a base failure is not charged to a cut. They restack onto `fp/feature-moves-base` when the move tool exists. Found: the tables, docling, publishing and probably Find cuts are empty; nothing was left to cut |
| §3: GATE and ENGINE-CUT are one session each | Each hit its context limit and continues as a part 2 (GATE part 2 from `9bf7e54`; ENGINE-CUT part 2 from `a90d93a`, after commit 4 `835d97f`). The lead re-issues the ownership lists in the part 2 prompts |
| ENGINE-CUT owns the Find and Spelling mark files and commit 6's Word item | **Released.** `find-highlight.rkt`, `find-marks.rkt`, `spell-engine.rkt` and `spell-marks.rkt` go to the Writing tools lane. Word's inline formatting goes to the Document kinds lane: Bold, Italic, Strikethrough, Insert Link and the Format menu move to a core `inline-format.rkt` keyed only on the Language's `inline-format` local. Markdown's branch stays in `md-format.rkt` as `md-inline-format`. Inline Code stays Markdown's. Word no longer waits on ENGINE-CUT commit 6 |
| (new) Where `inline-format.rkt` sits in the layers | In `features`. Each Language that names the local requires it (Markdown, Word, Docling); `docx-format.rkt`'s require of `md-format.rkt` goes. `md-format.rkt` drops `frame.rkt`, so R2 is expected to fall from 15 to 14. Once the Languages are extensions, a test checks that Bold survives unloading the extension that first loaded the module |
| (new) Where ENGINE-CUT's new core modules sit | One that needs no GUI goes under `text-engine/` (engine layer, below the formats); one that needs the GUI goes in `shell`, with one `tools/layers.rkt` line |
| (new) Launch functions and the launch order | They run as their extension (GATE `9bf7e54`), in load order and then the order added (GATE part 2, `4b893e7`). Functions added by a core module, before its feature moves, run first in the order added. `launch-documents-opened` runs between session restore and the start-screen skip, so recover, restore, skip holds whichever of Safety and Library moves first. Reload and a late load re-run an extension's functions for points already passed |
| (new) Safety's failure note | **Banner:** armed by `main` only; each part of Safety (backups, session, file changes, recovery offer) marks itself started with `safety-part-started!`, and the banner shows one true line for each part with no mark. **Kept-and-not-offered** applies only on a launch where some built-in failed or was left out, read from a public core built-in status (GATE part 2); otherwise today's fallback. A restore that raises on such a launch keeps its file. **Refusal:** essential extensions refuse unload and reload in `unload-extension/dependents!` and `reload-extension!` only; `smoke.rkt` skips reloading them. No re-adoption code: Safety goes on F6 for reload with the reason "essential: reload is refused" |
| (new) Library's `api.rkt` before ENGINE-CUT commit 6 | Made early, exporting only what its five dependents compile against; never recents' or wiki-ui's names, which commit 6 removes from Markdown through core registries |
| (new) `smoke.rkt`'s pandoc check | The core smoke-check registry is made in Export's cut; `smoke.rkt` switches to it at Export's move, after GATE part 2 |
| (new) Base failures from GATE part 1 | `lang-pollen-test:162` (unload became one-shot; `lang-pollen.rkt` re-uses its extension object) and `smoke-test:53, :71` (message text changed). GATE part 2 fixes both |
| (new) ENGINE-CUT's notes for the reviewers | Both edit-group changes pass rule 1. `find-marks-effect` gets no `#:map` now (that is the parked #590). A structure provider on a plain-text tab no longer gets Markdown's planner: accepted, with a line for Closing's README |
| (new) For Closing | `frame.rkt:356, :373, :389, :395` listen to the Markdown-named hook `markdown-view-changed` |

## 9. The Fable re-plan's top three (coordinator, lead fp, 2026-12-19)

The Fable re-plan (read-only; its write-up is `fable-replan-2026-12-19.md` in the session notes) proposed three
changes, and the coordinator adopted them.

| What the plan said | What changes |
|---|---|
| §6: Feature moves start from `fp/feature-moves-base` after GATE finishes | **Move tool first.** GATE part 2 commits `tools/move-feature.rkt` and the `text-tools` proof move before the rest of its work, and sends the hash at once. `fp/feature-moves-base` is stacked on that commit, so the lanes run their generated moves while GATE part 2 finishes `migration-test`, `tests/builtins.rkt`, `clipboard-history` and the launch-cost measure. Until `migration-test` lands, each lane records its counts, and the train checks the ratchets once it does |
| ENGINE-CUT's commits run in order, 5 then 6 | **Commit 6 before commit 5.** Commit 6's edges (`md-view.rkt:11, :28-42`; `md-links-open.rkt:8, :24`; `templates.rkt:16, :204`; `status-defaults.rkt:6, :113-117`) are not in `document.rkt`. The Library lane, the longest, waits on commit 6; commit 5 unblocks only Markdown and is on the keystroke path. Commit 6 also switches `frame.rkt`'s four `markdown-view-changed` listeners (`:356, :373, :389, :395`) to the core `note-view-changed` hook, which takes that item off §8's Closing list |
| §3: `base` moves in BASE + CLOSE | **A Base lane now** (Sonnet), so Closing is only the ratchets, the docs and the live check. Its cut commits start at once; its move waits for the base and for the Library lane's commit that moves `quick-open-fallback!` out of `commands.rkt`. `load-shortcuts-file!` and `load-toolbar-layout!` become `launch-before-extensions` functions |
| (new) `commands.rkt:7` requires `eval.rkt`, which is on rule 1's private list | Base takes its three names from a small public core module, **`rackmac/loader-info.rkt`**, beside the loader (`api.rkt` and `eval.rkt` untouched; under rule 1 a core module is public, so this is ordinary core, not a door). GATE part 2 creates it with the public built-in status Safety needs; Base adds its exports. `eval-string` is re-exported. `reload-extensions!` wraps `load-init!` and raises when called while an extension is loading (otherwise an `init.rkt` calling it recurses). `extension-infos` is a read-only list of immutable hashes (name, meta, path, counts; copies all the way down): **nothing public returns an extension record**, since `owner.rkt`'s public `unload-extension!` could then switch Safety off around the essential refusal. (Lead's ruling, checked by the Fable reviewer) |
| (new) With `base` left out the app cannot quit | The last window's close and Cmd+Q call the Quit command by name. The quit sequence (confirm unsaved, run `before-quit`, exit) becomes a core function that `frame.rkt`, `app.rkt` and Base's Quit command call, so the window closes and Safety's session save runs without Base (Fable reviewer) |
| §2: at most three sessions build at once | Five (owner), counting **working** sessions only. A lane parked waiting for its base holds no slot |
| Library lane: `export` first | `publishing` first (its cut is empty, and `code-languages` waits on it), then `export` |

## 10. What is core: formats are extensions, crash recovery is core (owner, Fable boundary review, 2026-12-19)

The owner asked: "Isnt it weird that markdown and word parsers or file format parsers are core? Wouldnt we want the
ability to add new file formats as extensions?" The Fable re-plan reviewed the boundary
(`fable-core-boundary-2026-12-19.md` in the session notes), and the coordinator adopted it. On Safety the owner
decided: "yes, keep crash recovery in core and make the rest an extension." That replaces decision B and §7's and
§8's Safety rows.

| What the plan said | What changes |
|---|---|
| Plan §1, §4: the format libraries are public core | **The rule:** the core is what every document needs whatever its format, plus what must work with every extension left out: open a window, show, type, undo, save, back up, quit, load extensions. Anything that knows one format, or that a person could switch off and still have an editor, is an extension. A parser is a library with an owner, and no core module requires it |
| Document kinds lane: `docx-lib.rkt`, `docling/*`, `table/docling.rkt` stay core | `docx-lib.rkt` moves with `word` (Word's cut makes its sibling lookup independent of depth). The eight `docling/*.rkt` files and `table/docling.rkt` move into `ext/docling/model/`, after `table/formats.rkt`'s closed list becomes a registry with owner undo. `rackmac-docx/` and `rackmac-markdown/` stay on disk as sibling libraries shared through the resolver. `table/model.rkt` and `table/ops.rkt` stay core; `table/delimited.rkt` is Tables' (later) |
| Markdown's helpers sit in the core | **A Markdown out-of-core session** (Opus, after ENGINE-CUT commit 5, in two parts so it waits on no lane): `text-engine/structure.rkt`'s Markdown provider moves to Markdown and registers. `document-headings.rkt`, `md-links.rkt` and `md-heading-state.rkt`'s parse go into the `rackmac-markdown/` library, so Library needs only the library, not the Markdown extension, and the load order does not change. `md-doc`, `md-outline`, `md-table-model`, `markdown-lib` and `markdown-api` go to `ext/markdown/` (the door becomes its `api.rkt`; `eval.rkt` stops naming it). `patch.rkt`'s `edit` struct moves to `rackmac-text/`. Smoke's Markdown check goes through the smoke registry. Spelling's Markdown mask becomes a Language local |
| Decision B: Safety is one essential extension | **`recovery.rkt` (writing, keeping and offering backups) stays core.** `session.rkt`, `external-change.rkt`, `ui/change-banner.rkt` and `compare.rkt` become one ordinary extension (the "Session and file changes lane"). No `essential?`, no unload refusal, no armed failure banner, no F6 exemption, no built-in status. A backup whose format's extension is missing is kept until that extension loads |
| §9: GATE part 2 creates `loader-info.rkt` with the built-in status | Dropped with the essential machinery. The Base lane creates `loader-info.rkt` with its own three names |
| `migration-test`'s ratchets F1–F8 | **F9:** no module outside `ext/` requires a format library or a module the map gives to a format. **F10:** no core module names a feature's mode, setting, hook or command by symbol or string. Both start at today's count. F8's core list carries a one-phrase reason per module; `recovery.rkt` is named core |
| (new) Core for convenience, found by the audit (§7 of the review) | Into the lanes as each meets it: the Base lane also handles the literal command names `close-tab` and `new-note` (`frame.rkt:240-241`), `customize-with-code` (`ui/settings-dialog.rkt:126`) and `show-matters`, `open-getting-started` in `smoke.rkt`. `racket-mode` (`modes.rkt:14-17`) moves with `code-languages`. Contracts on extensions' `api.rkt` (already adopted) |
| (new) Hardening, after the moves, in this order | 1. a document-kind registry (`document-kind.rkt` names Docling, Word and tables 14 times; `services-api`'s `markdown-note?`, `docx-document?`, `table-document?`); 2. `hook-names.rkt`'s closed table of feature hooks; 3. the four single slots; 4. `frame.rkt`'s Docling split-view special cases; 5. `doc-style`'s Word page setting; 6. `eval.rkt`'s named library list; 7. the `commands.rkt` split; 8. an F6 leak test that asks the garbage collector whether an unloaded extension is gone; 9. a checked list of each door's names; 10. "run this as that extension" for work an extension starts after load (Fable's extension-model write-up §2.1, §1.5, §1.7). **"Load Word, Docling and Publishing on first use"** (re-plan 4.5) depends on the loader fix in that write-up's §1.7 (the resolver's rules applying after load), so it comes after item 10 |
| (new) F8's "at most 23,000 lines" target, with recovery core (24,578 at the Session and file changes lane, 142 modules) | Neither raised nor cut for now. F8-lines stays a ratchet at the measured value: it only goes down, and each lane records it lower when its move shrinks the core. The final target is set once Markdown out-of-core part 2 and Docling/Word have landed (their pieces still count today and leave by F9): the measured core then, with `recovery.rkt`, written here with that reason. If it is still well above 23,000, the coordinator decides from the five largest core modules that name no format. The owner is asked only if the final number surprises (coordinator, 2026-12-19). **Final at Closing (2026-12-20, `9c41ebe`): 127 modules and 20,914 lines**, below the old 135 and 23,000, so no decision from the five largest modules was needed. F8 stays a down-only ratchet at those numbers. `recovery.rkt` is named core: writing, keeping and offering backups must work with every extension left out, and a backup is never lost because its Language's extension is missing (it is kept on a launch where a built-in is missing, and comes back as plain text when its Language is gone, through `known-mode?`) |

**F10 at Closing (2026-12-20):** 31 places, recorded in `tests/migration-test.rkt`'s `f10-recorded` as (file, name,
count, hardening item); a place not listed, a count that differs, or a listed name no longer found fails the test. Ten
of the 41 counted before were core operations spelled like a feature's command (the Save dialog's answers, the
engine's edit operations) and moved to `f10-not-feature` with their reasons.
- Hardening item 1, the document-kind registry: 9 places (`document-kind.rkt`'s five kind names, 6; `doc-style.rkt`'s
  `heading-1` to `heading-3`, Markdown's and Docling's role names, 3).
- Hardening item 7, the `commands.rkt` split: 7 places (the core naming Base's commands: `app.rkt`'s `about`,
  `command.rkt`'s `command-palette`, `frame.rkt`'s `new-note`, the settings dialog's `customize-with-code`).
- Hardening item 11 (§11): 15 places (`modes.rkt`'s seven Markdown key pairs, `smoke.rkt`'s eight feature checks).

## 11. Restarting after the stop (owner, Fable restart plan, coordinator, 2026-12-19 evening)

The restart plan is `fable-restart-plan-2026-12-19.md` in the coordinator's notes folder: the first merge, tomorrow's
sessions and the charter for the code still to write. `docs/HANDOFF-2026-12-19-FAST-PATH.md` has the state at the stop.

| Question | Decision |
|---|---|
| Start-up: loading the built-in extensions takes 142 ms against the 50 ms budget (main took 1,922 ms) | **Owner:** accepted until hardening; the 50 ms budget is a hardening item |
| What "done" means for F10 (the core names no feature) | **Owner:** Closing's F10 target is the recorded count, with each remaining name tied to a hardening item; zero belongs to hardening items 1 and 2 |
| Timing checks and the sweep's exit code | **Owner:** the sweep takes a named list of load-sensitive tests, runs them alone at the end, and its exit code counts their alone result. Green is still the exit code, never a summary line |
| The first merge | main + the train `fp/train-2026-12-19` (`b7cd0da`) + `claude/doc-kinds-2-af98ea` up to `bfe24a6` (Tables, Comments and `inline-format.rkt`, which Markdown needs), verified by compile, `raco test tests/migration-test.rkt`, the full sweep, the app smoke and a before/after listing of `~/.config/rackmac`. The `repeat-test` A/B does not hold it: it is measured on three trees right after, on a quiet machine |
| Slot order | **Coordinator:** Writing tools ahead of Base for the fifth slot (reverses §9's ruling: Markdown's part 2 waits on Spelling's cut) |
| Markdown | **Coordinator:** one session owns Markdown end to end (out of the core, then its move); Spelling's Markdown mask goes in Spelling's own cut. The prompt's new section gets a Fable review first |
| Generated moves | **Coordinator:** none until the Loader session's wide edits are on main |
| F8 | **Coordinator:** the module target and the line target are set together, after the formats have left |
| `table/markdown.rkt`, `table/delimited.rkt` | **Coordinator:** by the core rule they go to Markdown and Tables, each registering its format; done when F8's final numbers are set (not on the critical path) |
| Restart sessions (2026-12-20) | One lead (lead 3) and six builders: Loader and checks, Markdown, Document kinds 3, Library 2, Writing tools 2 (Opus), Base 2 (Sonnet). Briefs are `restart-*-prompt.md` in the coordinator's notes folder, with a seven-line correction header and Fable's review fixes (`fable-restart-briefs-review.md`) |
| Builder cap | **Owner:** five work at a time; Base 2 stays parked until the first slot frees (expected when Writing tools parks after Spelling) |
| Machine load from other projects | **Owner:** nothing CPU-heavy (compiles, sweeps, app runs) while the excise project's performance benchmarks run; the coordinator asks excise's coordinator and relays the go to the lead |
| Pushes | **Owner:** the coordinator pushes each verified merge to origin without asking; other pushes still need the owner's word |
| The `repeat-test` A/B rule | **Coordinator:** if the newest tree leads in 8 of 10 paired rounds and by more than 0.2 µs, it is real and its cause is found before Closing; otherwise it is closed here with the numbers |
| Cross-platform | **Owner:** Rackmac is fully cross-platform, not macOS first (`docs/PRODUCT.md`, commit `3b80982`); line 6 of the correction header |
| The `repeat-test` A/B, result (2026-12-20) | **Closed: no regression.** Lead fp3, 12 rounds, three trees started together on a quiet machine, `raco test tests/repeat-test.rkt` with a fresh `RACKMAC_HOME`, all 36 runs exit 0. Recorder cost per command, median of rounds: `d3b82be` 0.629 µs, main `3b80982` 0.645, first merge `9e65b9d` 0.605. First merge minus main: −0.014 µs, higher in 4 of 12; minus `d3b82be`: −0.019 µs, higher in 5 of 12. The rule (8 of 10 and over 0.2 µs) is not met; ENGINE-CUT part 2's 5 of 6 was measured under load. Raw data: `lead-fp3/recorder-ab.tsv` in the coordinator's notes folder |
| First merge (2026-12-20) | **Merged** as `ecc1b72` (verified at `9e65b9d`): train `b7cd0da` + Document kinds `bfe24a6` + four test-side repairs and the `RACKMAC_PANDOC` seam in `ext/export/pandoc.rkt`. The train had never been swept; its red tests were five that still took built-ins from `app.rkt`, one reusing a one-shot extension record, and the smoke test reaching pandoc through the wrong namespace |
| F8's one raise (2026-12-20) | **Coordinator, an exception to the down-only ratchet:** Base 2 needs `loader-info.rkt` and `saving.rkt` in the core until its move (the app must quit without `commands.rkt`). Train b (`fdfcda8`) sets F8 to 148 modules and 24,979 lines (from 146 and 24,833). Conditions: it is the only raise; Base's move must take F8-lines below 24,833 before that train merges; if Base stalls, these two modules are Closing's first item |
| Hardening item 11 (2026-12-20) | **Coordinator, on lead fp3's proposal from Closing's F10 list:** "Feature bindings and checks the core still holds move to their owners (Markdown registers its keys; each owner's smoke-registry check replaces smoke.rkt's named ones)." It follows item 10 in §10's hardening order. It covers 15 of F10's 31 places at Closing (`modes.rkt`'s markdown-mode key pairs, `smoke.rkt`'s per-feature checks) |
| Hardening item 12 (2026-12-20) | **Coordinator, on Fable's Closing docs review:** "Windows and Linux CI jobs that build, run the sweep and the bundle smoke, gating merges like macOS; then the four macOS-only gaps (the .docx view on NSTextView, Pages via osascript, the rich pasteboard, Keychain) each get a cross-platform path or a recorded per-system fallback." It follows item 11. Until it is done the README says Rackmac is built and tested on macOS, Linux has a non-gating CI run and Windows is untested |
| Hardening item 13 (2026-12-20) | **Coordinator, on lead fp3's notes from the closing trains:** three small items, none blocking. (a) A test that one person's extension may require another's `api.rkt` (loads, and unloads with it), is refused any other file of it (the error names the file), and is left out when the other is left out, in a fresh `RACKMAC_HOME`'s `ext/` (rule 4 is tested for built-ins only; Fable's Closing docs review M2). (b) The shortcut table's column generator heads its column "Windows and Linux", not "Windows", and the README's table is regenerated. (c) The leftover `essential?` is removed from `rackmac/builtin-extensions.rkt` and `tests/ext-loader-test.rkt`; nothing sets it since §10 dropped Safety's essential machinery |
| Developer tools and no-code modes (2026-12-20) | **Owner**, on the plan "a home for extension developers, friendlier modes for everyone" (Claude Doc, linked from `docs/PRODUCT.md`): (1) the IDE is an extension, off by default and never loaded for an office worker; (2) hardening items 2, 8, 9 and 10 move ahead of items 3 to 7, because the developer live-reload loop, Explain Hook and the API reference depend on them; (3) Racket language smarts come from in-process libraries (check-syntax, the indenter, the documentation index) in a worker, not racket-langserver; (4) no stepping debugger in the first pass; (5) note types are `#lang rackmac/note-type` files, editable by form or as code |

## 12. Cross-platform in the plan, not only in the goal (owner, 2026-12-20)

The owner asked whether it is clear that Windows, Linux and macOS are the primary platforms while testing happens on
macOS only, and what that means for new and existing features. A review of the tree at `1ad1c3e` found:
- The goal is stated in `docs/PRODUCT.md`, `docs/DEVELOPMENT.md` and the README.
- Only macOS CI gates a merge. Linux has a CI job that does not gate, and Windows has no job.
- The owner's manual testing in a Linux VM on the Mac was not written down anywhere.
- `docs/PRODUCT.md` described the product in Mac terms.
- Most of the audience (professional office workers) works on Windows.

The owner asked for the plans to be updated with the review's recommendations. This section records them.

| Question | Decision |
|---|---|
| Where hardening item 12 goes | **Split, and its first part moves to the front.** **12a** (before item 1): the Linux CI job gates merges as macOS's does. Anything it finds is fixed, not marked to skip. A Windows CI job builds, runs the sweep and the core smoke (`RACKMAC_BUILTINS=none`), then the full smoke. It starts as non-gating and gates once it is green. **12b** is the rework list below. It runs as its own lane beside items 1–11, because its files (`pasteboard.rkt`, the platform modules, the two native views) barely overlap theirs. Items 1–11 and 13 keep their order |
| Rules for new work (also in `docs/DEVELOPMENT.md`) | (1) No new native view. New UI is drawn with `racket/draw`, on the engine or as an own-drawn control. (2) A system service goes behind one interface, with an implementation or a fallback on each system, and a test that exercises the fallback runs in the Linux CI job. (3) Specs, help and docs say `Mod`, or ⌘/Ctrl, and "the file manager", not ⌘ and Finder alone. (4) Until Windows CI gates, a change to the GUI or to a system service is also checked by hand in the Linux VM, and the commit or as-built note says so (or says that it was not checked) |
| What "done" means for a feature until 12a lands | Works on macOS, passes the Linux CI job, and has a recorded Windows path: either code that uses no system service, or a fallback named in `tests/platform-lint-test.rkt`. Anything else is `platform:windows` work tied to 12b, never "later" |
| The rework list (12b), in order | 1. **Rich clipboard** (`rackmac/pasteboard.rkt`): Paste from Word and Copy as Rich Text need HTML/RTF on the Windows clipboard and `text/html` on Linux. Today every rich type is absent there, so the Word handoff (PRODUCT job 4) is plain text. 2. **Word view** (`ext/word/docx-view.rkt`, NSTextView, off elsewhere): onto the engine (F5b). 3. **Table grid** (`ext/tables/table-view.rkt`, NSTableView, off elsewhere): a grid drawn by the engine. 4. **Spelling** (`ext/spelling/spell-mac.rkt`): today it marks no word on Windows or Linux. It needs the Windows spell-checking API and Hunspell or Enchant on Linux, behind Spelling's existing interface. 5. **Packaging**: `tools/build-mac-app.rkt` makes only `Rackmac.app`. Add a Windows installer and a Linux package, each with its bundle smoke in CI. 6. **Recovery's process check** (`rackmac/recovery.rkt`, `kill -0`): on Windows the answer is always "not running". Recovery still works, but another running Rackmac's backups can be offered to a second window. It needs a Windows process check. 7. **Small ones:** Trash (`ext/library/sidebar.rkt`, osascript; Recycle Bin on Windows, `gio trash` on Linux, otherwise the current "delete permanently" question); Reveal after export (`ext/export/office.rkt`: Explorer's `/select`, the Linux file manager); dark mode (`theme.rkt`, `appearance.rkt`: Windows' app theme, the desktop portal on Linux); paper size (`ext/export/pdf-export.rkt`); the Scribble build's memory check (`ext/publishing/scribble-build.rkt`, `ps`); the toolbar's native look (`ui/toolbar-panel.rkt`). 8. **Designed, not built:** the assistant's key in the Keychain (`docs/ASSISTANT-DESIGN.md`) is designed with Credential Manager on Windows and libsecret on Linux from the start. Pages through osascript stays a Mac-only extra with a recorded fallback |
| The Skia work in the sibling repos | Not on Rackmac's path now: Rackmac draws with `racket/draw` (UI-DESIGN §5.1). It is recorded so that it is not forgotten: before racket-gui's `skia` platform could carry Rackmac on all three systems, it needs a Win32 host (it has Cocoa, GTK, iOS, Android and headless) and a GPU path other than Metal |
| `docs/PRODUCT.md` | The product description is made system-neutral: a note that ⌘ means Ctrl on Windows and Linux, "the system's file manager", the print dialog, sync folders "on this computer", and the audience being mostly on Windows |

## 13. Architecture first: a better-designed Emacs (owner, 2026-12-20)

The owner set the priority: make Rackmac's architecture a better, more modern Emacs, and lean into what Racket offers
rather than copy Emacs. The audience is professional office workers in general, not lawyers first. The research, the
principles and the order of work are in `docs/PLAN-2026-12-20-BETTER-EMACS.md`.

| Question | Decision |
|---|---|
| What comes first after Closing | **Owner:** the architecture. Office-worker usability counts as one of its requirements (a developer's extension must come out usable by someone who never reads its code), not as a separate track |
| The audience | **Owner:** professional office workers. `docs/PRODUCT.md` is updated, and lawyers are one example among several |
| The order of hardening | **Proposal, adopted as the working order unless the owner changes it:** the plan's §7 stages A0 to A7. A0 is §12's 12a. A1 is items 1, 2 and 11. A2 is items 10, 8 and 9, plus contracts on every door and the bundle boundary. A3 adds new work (typing never waits). A4 adds new work (nothing changes behaviour invisibly). A5 is items 3 to 7. A6 adds new work (capabilities). A7 is ARGS-SWEEP. This supersedes §10's numeric order. **Owner (2026-12-20, developer-tools plan, decision 2): items 2, 8, 9 and 10 come before items 3 to 7.** A1 and A2 do exactly that |
| 12b and the developer-tools and no-code-modes plan | Beside the architecture, at lower priority. They build on A2 and A4. **Owner (2026-12-20, that plan's decision 1):** the IDE is an opt-in extension for developers, which an office worker working with Markdown and Word documents never loads |
| Capabilities for third-party extensions (A6) | **Owner (2026-12-20):** yes, with a grant in Settings. Built-ins stay trusted |
| The plan's other §8 questions | Taken as recommended unless the owner says otherwise: a slow extension is offered for disabling, and disabled automatically only after it has blocked typing three times; one shared worker place, measured before adding more |

**Progress on the order (2026-12-20, branch `claude/project-thread-nogf02`):**
- **A0, started.** The Linux CI job gates, against `tools/linux-known-failures.rktd`. The recorded failures still run;
  a new failure fails the job, and a recorded one that passes fails it too until its line is removed. The macOS
  shards run each file in its own process. A Windows job reports and does not gate. 25 Linux failures turned out to be
  tests reading settings before their throwaway home was set; those are fixed.
- **Item 2, done.** Each feature declares its own hooks with `declare-hook!` (`rackmac/hook-names.rkt`), and
  `tests/seam-test.rkt` checks each built-in against the hooks it runs.
- **Item 11, done.** Markdown binds its own keys. Matters, Tags, Text tools and Library's Getting Started register
  their own smoke checks (`register-smoke-check!` is now in `rackmac/api`).
- **Item 1, done.** Each built-in Language names its document kind (`define-mode #:kind`), and Markdown and Docling
  register their views (`register-kind-view!`), so `document-kind.rkt` names no Language. F10 is 11 places.
- **Item 10, done (A2's first).** A command's body runs as the extension that registered it, and a wrap as the one that
  added it (`call-as-extension`, `rackmac/owner.rkt`, also in `rackmac/api` for timers and callbacks). What they
  register or start after load is undone and shut down at that extension's unload. `tests/run-as-extension-test.rkt`.
  A core command still runs in its caller's context. F8 is 20,856 lines.
- **Item 8, done.** `tests/unload-leak-test.rkt` loads an extension that registers through the main doors (a command,
  a hook, a wrap, a Language, and a hook added by a command after load), unloads it, and asks the garbage collector:
  its record and its own values must be gone. They are.
- **Item 9, done.** `tools/door-names.rktd` records each door's names (rackmac/api, the core's other `*-api` modules,
  `#lang rackmac` less racket/base, and each built-in's `api.rkt`), read from compiled code. `tests/door-names-test.rkt`
  fails on a name added or gone; `racket tools/door-names.rkt write` records a change made on purpose.
- **A3, part 1: an extension that holds typing up.** A callback over `blocking-ms` (50 ms) is a strike against its
  extension (`rackmac/extension-budget.rkt`). The first strike offers Turn Off Extension in the status bar (a new Base
  command); at the third, a person's own extension is turned off until restart or Reload Extensions. A built-in is only
  offered (decisions in the plan's §8, point 2). `tests/slow-extension-test.rkt`.
- **Item 7, done.** The app's own places run roles (`register-command-role!` in `rackmac/command.rkt`, also in
  `rackmac/api`): app-about, tab-strip-new, palette and edit-settings. Base and Library fill them with About, New Note,
  Command Palette and Customize with Code, so the core calls no feature's command by name. F10 is 3 places (the heading
  roles in `doc-style.rkt`). `tests/command-role-test.rkt`.
- **Item 1's last places.** `doc-style.rkt`'s heading-1 to heading-3 are the shared style sheet's roles, which every
  kind maps its headings to, as it does heading-4 to heading-6; they share a name with Markdown's commands and now sit
  on F10's not-a-feature list with that reason. F10 has no recorded places left. `quick-open.rkt` (project file
  search, used by Base and Library) and `cheatsheet.rkt` (the shortcut table from the command registry, used by the
  palette and `rackmac/api`) name no feature and stay as shared services.
- **12b, first item.** Pandoc is looked for where each system's installer puts it, and the install hint names the
  system's own way (brew, winget, apt). The Windows smoke had failed on it.
- **Windows, first full sweep (2026-12-20).** The smoke passes with every built-in and with none. The sweep failed 84 of
  271 files, then 75 once the checkout kept LF line ends. Fixed since: crash recovery could not make its folder (Windows
  refuses the 0700 and 0600 modes, so no backup was ever written), and a dropped file's Markdown link used `\`. What is
  left, by cause, for 12b and for the Windows known-failures list that lets the job gate:
  - tests and tools that compare paths with `/` (layer-lint, module-map, migration, seam, platform-lint, docs-paths,
    move-feature, show-definition, definition-site, command-wrap, lib-index's fixtures);
  - the Mac's key rules and faked Command keys, as on Linux; the Word view (macOS-only), as on Linux; text measured
    with macOS fonts (the text-engine pins, typography, pdf-export's page count);
  - to look into as possible product bugs: Library search and saved searches find nothing (lib-search,
    saved-searches, lib-linked-tags), a loaded extension's file cannot be deleted (ext-loader: an open port?), a
    rename reported as a delete (change-banner), and the Scribble and Pollen builds.

- **2026-12-21, A5 finished, A2 and two A3 pieces (same branch).** Item 4: the window asks a document why it keeps one
  view (`one-view-reason`; Docling's page answers) instead of naming Docling. Item 3: `owner.rkt`'s `make-chain` and
  `chain-add!`; the sidebar, the start screen and the file-drop handlers are chains, so unloading one extension never
  drops or brings back another's entry; the menu popper slot had no users and is gone. Item 6: `eval.rkt` finds the
  sibling libraries (each directory beside `rackmac/` whose `info.rkt` names it its own collection) when it compiles.
  A2: every function a door exports is under a contract (R3 is 11: a value, classes and struct accessors, each with
  its reason; the lint now also checks `buffer-api`, Library's and Code languages' `api.rkt`). Rule 4 now holds between
  a person's own extensions: their files had no name, so one could require any file of another, unrecorded. The
  bundle boundary (#642) was already done on 2026-12-18 (`docs/BUNDLE-BUILD-NOTE.md`). A3: Stop (`rackmac/stop.rkt`;
  a command past a second gets a Stop window in its own event loop, and its document is rolled back) and a
  keystroke-latency CI job against main (fails only past 25% slower beyond the A/A spread). Loading Word, Docling and
  Publishing on first use is put to the owner: the three are 27% of the built-ins' load here, Library 21% and Base 12%,
  and until A7 their commands and settings would be missing before first use.
- **2026-12-21, Windows product bugs found and fixed.** Library search found nothing on Windows: Racket's own
  libsqlite3 there (3.36) has FTS3 and FTS4 but not FTS5; the index uses FTS4 there and LIKE where there is no
  full-text search at all. A deleted file was reported renamed: Windows' stat has inode 0 for every file; rename
  detection uses `file-or-directory-identity`. The Scribble preview's memory ceiling read `/bin/ps`, which Windows
  lacks (tasklist there). ext-loader's Windows failure was its own cleanup deleting the open Library index.

## 14. No limit on the core's size; Rally is the widget framework's name (owner, 2026-12-20)

**Owner:** "Remove the limits on the size of rackmac core. [We aren't] going to arbitrarily limit its size. It should be
as large as it needs to be to be a better emacs than emacs. Rally is a good name for the modern widgets/GUI framework."

- The F8 ratchets on the core's module and line counts are gone. `tests/migration-test.rkt` prints the size and no
  longer fails on it. Hardening items no longer need to offset their lines.
- What stays checked is architecture, not size: every module outside `ext/` is named in `tools/extension-map.rkt`
  (F8's first check), and the core names no feature (F10's recorded places). A feature still belongs in an extension;
  the core grows by what a better Emacs needs from its platform (registries, isolation, contracts, workers).
- **Rally** names the modern widgets and GUI framework: the own-drawn controls on racket/draw that the architecture
  plan proposes pulling out into a reusable library.

## 15. The core's last mile: tiers, native formats, performance, idiom (owner, 2026-12-20 and 2026-12-21)

- **Three require tiers (owner, decision card, 2026-12-21: "Stable doors only").** Third-party extensions may require
  only the stable doors: `rackmac/api`, `rackmac/text-api`, `rackmac/services-api`, `#lang rackmac` and each
  extension's `api.rkt`. Built-ins keep full access to the internal modules. The private modules are refused to all.
  This replaces "public by default" in `docs/DEVELOPMENT.md` rule 1 for third parties. Enforcing it in the loader is
  part of A6 and is approved; until then it is a rule of review. The stable doors must grow to cover what extensions
  need: a missing door is filed, not worked around.
- **The person's own code may use internals, behind a setting (owner, decision card, 2026-12-21, #843).** Stability
  (which modules Rackmac promises to keep) and trust (whose code runs) were one rule; they are two now. The setting
  `own-extensions-use-internals`, off by default, gives the person's own `init.rkt` and `<config>/ext/` files the
  internal tier that built-ins have. Each such file that requires an internal module is labelled "uses internals,
  may break on update" in List Extensions and Explain, and a load failure says so by name. Installed extensions from
  others keep the stable doors either way, and the private modules stay refused to all. "Own" is decided by folder
  until extensions can be installed (tech-debt #848); only the person should change the setting (#849). This
  restores the 12-18 plan's measure for the person's own code ("an extension can do anything a built-in does")
  without widening any promise: the doors are still the only stable API. Built in `rackmac/eval.rkt`
  (`internal-tier-loading?`); checked by `tests/ext-loader-test.rkt`.
- **Formats are native (owner, 2026-12-20).** Every file format Rackmac reads or writes is implemented in Racket.
  pandoc, LibreOffice, Apple's apps and excise are reference renderers for tests and benchmarks only (milestone 106),
  never a runtime path. In-process FFI to a C library is decided case by case; it is approved for PDF rendering.
- **Rally is its own repository** (`marctjones/rally`), included in Rackmac as the submodule `rally/`. Rackmac's
  own-drawn controls are to move there, so there is one widget set, not two.
- **Finish the core, with a performance pass (owner, 2026-12-21).** Absolute benchmarks in `tools/bench.rkt`
  (start-up phases, memory, opening and typing in 300 KB and 5 MB notes), budgets in `tools/bench-budgets.rktd`,
  reported on every CI run and never gating, since shared machines vary; the relative keystroke check (25% against
  main) does gate. Then the order: the shared worker (A3, #616), A4, #618, A6.
- **Load on first use (#618) comes after A7 (owner, 2026-12-21).** A7 is done (R4 is 0), so it is unblocked.
- **Idiomatic Racket is measured (owner, 2026-12-21).** CI's `idiom` job runs `raco review` against
  `tools/review-baseline.rktd` and Resyntax on the changed modules. It reports only; making it gate is the owner's
  call once the baseline is worked down.
- **The extension API's release gates (owner, decision cards, 2026-12-21).**
  - A Scribble reference for the stable doors is a release gate for the extension API (#699).
  - rackcheck is a test-only dependency, for property tests (#700).
  - Extensions use tabs through plain functions over a contracted tab value, not `buffer%` objects; classes stay
    only for providers of a new kind of document, and the built-ins migrate to the functions (#701).

## 16. Typing speed: normal notes gate, huge notes are best effort (owner, 2026-12-21)

Owner: "Don't block on laggines[s] for huge files but do it for small files or normal size files."

- **Normal note:** up to 512 KB. Typing in one stays within 16 ms a key, keystroke to frame (one 60 Hz refresh).
  A change that breaks this does not merge.
- **How it is gated:** CI's `latency` job runs `tools/bench.rkt --gate` on a 512 KB note (the 300 KB fixture and
  more of it), plain and formatted. It checks what one keystroke allocates against `tools/bench-budgets.rktd`'s
  `gate` entries, not its time: allocation does not change with a shared machine's load (#717). The budgets are
  calibrated so that they sit just under 16 ms at the measured rate (Linux, 2026-12-21: 512 KB plain 1185 KB and about
  4 ms a key, formatted 6470 KB and about 10 ms).
- **Huge notes** (the 5 MB benchmark): best effort. Their numbers are reported on every run and never block a
  merge or a stage. #698 step 2 and the A3 worker still aim to bring them down.
- Times stay reported against their 16 ms budget, and the A/B check against main still fails a change that makes
  typing more than 25% slower.
