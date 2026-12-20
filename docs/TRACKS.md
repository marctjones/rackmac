# Parallel tracks: status board

_Updated 2026-12-18 by the lead for wave 3's rest and beyond-Emacs waves 4 and 5. Read "Start here" first; each track's design
doc has the detail in its "Status and next steps" section; this page says where everything is, what waits on the
owner, and how the sessions work together._

## Start here (2026-12-13)

- **Fast path, stopped 2026-12-19 evening: read `docs/HANDOFF-2026-12-19-FAST-PATH.md` first.** Every session is
  stopped and archived; the final train `fp/train-2026-12-19` is unverified and not merged; lanes wait on their
  branches with hand-over notes.

- **Where things are (2026-12-18, wave 6's lead `local_40a7bd23…`, after `local_81b457c7…`, which led wave 3's rest and waves 4 and 5):**
  - **Wave 3, beyond-Emacs waves 4 and 5, ARGS and WRAP are merged**, each with the owner's yes: U (`c35d495`), G9
    (`50c0d80`), R (`373aecd`), LINT (`13b1033`), BACKLOG (`cfe8751`, R1 = 52), CONTRACT-LIST (`bfa17ca`), HM2
    (`d0173d4`, the Formatted view hides markup; known limits in its PLAN-2026-12-13 row), MOVE (`a2b9382`), then
    BUDGET (`0605aff`), SEAMS (`633e86b`), BUNDLE (`bef5415`) and ARGS (`da34520`, commands declare what they ask
    for; `docs/COMMAND-ARGS-DESIGN.md`). The last four swept together 204 of 204. **R2 = 15, R3 = 58, R4 = 17.**
    ARGS merged without the owner trying the staged palette by hand (`docs/PLAN-2026-12-18-BEYOND-EMACS.md` §9 lists
    what is not verified). **WRAP is merged** (`b2bbc69`, 2026-12-18, owner's yes: swept stacked on `main`, 205 of
    205; redefinition reaches direct callers, and `wrap-command!` changes one named command, listed in help and gone
    on unload). Not checked by hand in the running app. Pushed with the owner's yes.
  - **Next (`docs/PLAN-2026-12-18-BEYOND-EMACS.md` §9 steps 3 and 4):** CONTEXT (alone: `command.rkt`,
    `editor.rkt`, `frame.rkt`'s focus paths), then ARGS-SWEEP batch 2 (`commands.rkt`'s five, Quick Open in the
    Library, Import Word; it needs `command.rkt` options); Focus beside wave 7. WRAP is merged (above). **Repeat is merged** (`2a89b6e`, 2026-12-19, owner's yes "Merge Repeat": 206 of 206 stacked on `main` `287f481`; F4, and ⌘Y on the Mac, runs the last command that changed the document again; Enter and Tab repeat as in Word; not tried by hand). **ARGS-SWEEP batch 1 is merged** (`dc5a650`, owner's yes, 205 of 205 stacked on `main`; R4 17 → 12; five commands stay, with reasons, §9). **CONTEXT is merged** (`aafdb8c`, 2026-12-19, by the coordinator on a clean sweep: train `1963d3d` with MD-LIB, 208 of 208; a command keeps the tab it started in, and events that arrive while it waits run outside it; R2 15, R3 58, R4 12). **Wave 7: MD-LIB is merged** (`ee6fa29`, 207 of 207; R1 51) **and REGIONS is merged** (`5f43ed6`, train `b67c875` with CONTEXT, 210 of 210; ranges of text carry keys and click/hover actions; Tab in a list repeats as in Word; #571, #435). Next in wave 7: TEXT-API, SWEEP-FAST, a front-matter fix (one train), then SERVICES, VIEW-API-A + MD-1 (`docs/PLAN-2026-12-18-BEYOND-EMACS.md` §9, the waves 7–9 lead's status). **ARGS-SWEEP batch 2** is running (`local_395c198a…`, from `1963d3d`). The live-check list is in §9 step 4. **Wave 6's lead** is the successor of `local_40a7bd23…` (retired 2026-12-19 at 60%).
    It is a side session and cannot start sessions while the owner is on Remote Control: starts go through
    `local_df37695d…`.
  - **Follow-ups worth issues:** HM2's known limits; a keystroke in a 20,000-item note takes about 41 ms; a checkout
    test for BUNDLE's bundle-only loader path.
  - Owner's open questions: the plan's §6 2, 3, 7 and 8. Nothing merges without the owner's yes.
  - The main checkout's compiled files can be stale (other branches built there): compile before running a tool.
- **Wave 3, stage 3 and the gaps merged (2026-12-18, owner's yes):** `ed512fa` (K + K2 + E-b + E-c, 192/192),
  `a80a82c` (undo across Language switches, K's gaps; 195/195; pushed), `6323df6` (Markdown formatting gaps; all three
  swept together 195/195). Running: **Formatted view hides all markup** (`local_aab5594e…`, from `wave3/gaps-all`; the
  owner's decision, replacing UI-DESIGN §5.3's "de-emphasized"). Next: U, R, G9.
- **Wave 3, stage 3 swept clean (2026-12-18):** `wave3/stage3-base` (`0074900`: K + K2 + E-b + E-c on `main`) passed
  192 of 192 with the log gate (load 4.7 at start). Waiting on: the owner's #577 live check on it, then the owner's yes
  to merge it into `main`. The gap sessions' branches merge after it, each swept.
- **Wave 3, gap sessions (2026-12-18, owner's request):** from `wave3/stage3-base` (`0074900` = `main` + K2 `70aa19c`
  + E-b `76c3c15` + E-c `5cf6c7f`), three sessions in parallel, each reporting to the lead: **undo across Language
  switches** (`local_4a99e7ca…`), **Markdown formatting gaps** (`local_5367da69…`: list/quote indents #575, Source
  view, prose spacing, document styles, heading keywords), **K's gaps** (`local_10d4572c…`: drop-to-link, views per
  window, extension child keymaps). K2 (`local_592bd473…`) is finishing its review fixes. Then one sweep of all of it,
  the owner's #577 live check, the owner's yes; then U, R, G9.
- **Wave 3, new lead (2026-12-18, owner's request and confirmation):** session `local_369c32a3…` ("Lead: wave 3,
  text% removal") leads wave 3 from here; the previous lead (`local_21a6a1d3…`) stood down. Its state is in
  `docs/HANDOFF-2026-12-18-WAVE3-LEAD.md` (`4234301`). Branch tips, each also pinned as `keep/*`: **K** `642cf52`
  (reports done; 45 test files pass alone), **E-b** `0aa17e1` (done), **E-c** `5cf6c7f` (done; alone 189 of 190 at
  `15ed8c9`, `lib-linked-tags` waits on K). Next: an independent review of K, the K + E-b + E-c trial-merge sweep, the
  owner's #577 live check, the owner's yes; then U, R, G9. For U: an inert `'text-edited` listener in
  `library/wiki-ui.rkt:110` (in no piece's row) and the inert `'paint-document` listeners K's cut left.
- **Wave 3, K0 merged; K, E-b, E-c running (2026-12-17, owner's yes; `main` at `6c9820a`, not pushed):** K0 swept
  alone 190 of 190 (log gate), review clean; `app.rkt` keeps `md-fold` and `spell` for their live commands. K's
  session (`local_c84c892c…`, Opus) is on its probe cut (`c8d48ba`, the lead sweeps it for K's work list) and then K
  proper; E-b (`local_c65748e0…`) and E-c (`local_4c9944ab…`), Sonnet, empty their rows in place from K0. Each reports
  to the lead. Before K merges: the owner's 15-minute live check (#577).
- **Wave 3, stage 1 merged (2026-12-17, owner's yes; `main` at `e7d90a2`, not pushed):** T1 (`667d2f6`), #584
  (`fcd6dac`) and T2 (`e7d90a2`) are in; their sessions are archived, branches and worktrees gone. Also in: generated
  Markdown tabs are styled from the start (`5ad5e38`, the `'document-attached` hook) and two tests that passed only
  through that bug (`c8706f6`). The merged tree equals the swept trial tree `24381fd`: 187 of 190 with the log gate,
  the two corrected tests passing after, and `code-engine-test`'s "still coloring while we type" check failing on a
  quiet machine (from E1; the lead makes it robust before K needs a quiet sweep). **Next: K0.**
- **Wave 3, the owner's answers (2026-12-17):** a binary file opens no tab after the cut (a message); history comments
  may keep `text%` (done = no `text%` in code; G9 is the lint test only); a 15-minute live check (#577) before K
  merges; no per-view rework for splits in wave 3. **Done:** the Scratch Pad fix (`662b0e6`: it opened empty), the
  #583 comment. **T1 swept** at `789878a`: 197 of 198 with the engine (`fileio-test`'s 600 ms decode bound at a load
  of 20 to 25; 3 of 3 alone), `--text%` failing exactly T1's 22; its 7 files changed since pass at `96cc565`; no
  "no such method" in any log. #584's sweep (with the gate) next, then T2's.
- **Wave 3 revised 2026-12-17 (owner's yes, after Fable's review; `main` not pushed):** the pieces after #584, T1 and
  T2 are now {L0} → K0 → {K, E-b, E-c} → {U, R, G9}: K closes every entry point and makes `buffer%` a plain object in
  one piece (the document owns "modified"), E-b and E-c empty the old editor's modules in place beside it, U unlinks,
  R renames the engine Languages to the old names last. **L0, the sweep's log gate, is in (`99b6679`):** a swallowed
  "send: no such method" fails a file (LOG), and `--text%`/`--engine` are gone, so sweeps run one way. Found: **the
  Scratch Pad opens empty today** (its starter text goes into the tab's locked `text%`; K fixes it), and binary files
  and unregistered Languages still open on `text%`. Owner's questions (plan, end of "Wave 3"): binary files after the
  cut; strict-zero comments; a live check (#577) before K merges; splits' per-view rework. Status: #584 reviewed and
  fixed (`ab54a5c`), T1 reviewed and fixed (`96cc565`), T2 fixing its review; sweeps one at a time, then the owner's
  yes for each merge.
- **Wave 3 planned 2026-12-17 (new lead session; `main` at `55fd3c0`, not pushed):** #584 and G, in
  PLAN-2026-12-13's "Wave 3: #584 and G" (inventory, entry points, decisions, done commands, briefs). Seven pieces:
  **#584**, **T1** and **T2** (the 96 test files off the old editor) side by side; then one at a time **G6** (entry
  points closed, the engine Languages take the old names, the switch and `--text%` go, a tripwire in `buffer%`),
  **G7** (the old editor's code deleted), **G8** (`buffer%` stops being a `text%`; #592), **G9** (comments, the done
  check). Found while planning: Docling's `give-back-text!` and the table's `show-as-text!` still put text into the
  tab's `text%` on live paths (G6 gives them an engine target). **Started 2026-12-17 (owner's yes), from `b884f39`:**
  #584 (Opus), T1 and T2 (Sonnet), side by side, each in its own worktree; started by the session that started the
  wave 3 lead (this lead's own starts are refused while the owner is on Remote Control). The lead reviews, sweeps
  and asks the owner about each merge; each piece leaves `<piece>-handover.md` in the lead's notes folder. Decisions
  standing: the engine Languages take the old names; done means no `text%` in `rackmac/`, comments included.
- **Wave 2 (G5) merged 2026-12-17 (lead, owner's yes, `2200191`):** a `.docx` tab keeps no `text%` mirror; its
  document claims `own-text`, so word count, the Library index, extensions and PDF export read the model, and
  `reproject!` runs `'text-changed` itself. Swept: 203 of 204 both ways (`panel-chrome-test`, #540). Left for G: the
  save-as and change-Language fallbacks into a `text%` (`basic-document.rkt`, `lang-plain-text.rkt`), which serve only
  the old-editor Languages. **Next: #584, then G (`text%` removed), planned from a fresh lead session.**
- **Wave 1 finished 2026-12-17 (lead, owner's yes):** #558 (`b56d955`: filters may rewrite edits, a refused edit
  group puts markers and anchors back, field values inside a group, a refused patch says so) and E2 (`0f69a66`:
  View > Split and Close Pane, two views of one engine document; Docling pages refuse). Swept as one tree: 203 of 204
  files both ways (the one failure `panel-chrome-test`, #540), rackmac-text 41 of 41. Open, in their As-built notes:
  splits untried in the live app; panes in different views restyle the other pane's whole note per edit (~175 ms at
  300 KB); folds shared between panes; no key to switch panes; a marker inside text a refused group deleted stays at
  its edge; `md-engine-styles.rkt`'s `spec-cache` is not cleared on a style-sheet change. Next: G5, then G.
  **Filed 2026-12-17:** wave 1's open items are issues #577-#592 (live checks #577; Docling #578-#581; code files
  #582, #583; splits #585-#588; edit groups #589, #590; #591; dead code #592), with notes on #562 (code keystrokes),
  #563, #540 and #574. **#584 (extension code Languages need an engine colorer) must land before G.**
- **Wave 1 merged 2026-12-17 (lead, owner's yes):** F4's rest (`3da085c`), F5+F5b the Docling page on the engine
  with its text% page and snips removed (`1b6b030`), E1 code files on the engine (`db288fd`). Swept as one tree
  before merging: 201 of 202 files both ways, the one failure `panel-chrome-test` crashing in racket/gui's menu-bar
  load (#540, depends on the worktree path; 0 of 5 elsewhere); rackmac-text 41 of 41. Open from wave 1, in E1's and
  F5's As-built notes: live-window clicks unchecked for code tabs and Docling tables/pictures; a keystroke on a
  colored 5 MB code file peaks near 150 ms (lazy run index, now unblocked); the rope's slow `text-offset->line`;
  Docling super/subscript on the baseline and no redraw on a style-sheet change. Next: E2 and #558 (wave 1's last
  two), then G5, then G.
- **Plan to finish the engine (2026-12-17): `docs/PLAN-2026-12-13-MERGE-AND-ARCHITECTURE.md`, "Finishing the
  engine".** `main` at `9e4390c` (a long engine note says why it opens in Source; a refused view switch records
  nothing), 199 of 199 test files both ways. Left, in waves: **1** E1 (code files), E2 (splits), #558, F4's rest
  (spell check skipping Markdown code), F5 (Docling Reading view), side by side; **2** F5b (Docling Edit) after F5,
  G5 (mirrors) after F4; **3** G (`text%` removed). Each piece has a brief, the files it owns and a "done when"
  there; the lead sweeps every branch in a detached worktree of its own before merging. **Started 2026-12-17
  (owner's go-ahead), from `1ec73b3`:** E1, F4's rest and F5, each in its own session and worktree; E2 and #558 wait
  until one of them is merged (machine load). Pieces run only their affected tests; the lead runs full sweeps. Owner question for E1: light code support, or a parser per code Language later?
- **Merged 2026-12-16 (lead, owner's yes), one at a time, both sweeps after each:** the Wave G map (`a455d70`), D5a
  #560 (`842bcc7`), G3 the Library index API with Tags as `ext/tags.rkt` (`72d58e2`; the index format is now version 2,
  so an existing index rebuilds once), F0 (`949642a`), S4 #561 (`06a7073`). On `06a7073`: 191 of 191 files with the
  engine off and on. Started next: F1, F2, F3 (TEXT-ENGINE-DESIGN §8 "Phase 4, F0" briefs). Compile `rackmac/ext/*.rkt`
  and `rackmac/text-engine/*.rkt` too (CI's line lacks them; a stale `ext/matters.rkt` failed a sweep).
- **Proposed 2026-12-16, not started: Focus** (`docs/FOCUS-NOTES-DESIGN.md`): park and resume interrupted work,
  tiny first steps, paste-to-capture, no notifications or overdue counts, optional local-model drafts (§7). Waits
  behind the priority path; owner's questions in its §9; the research behind it in `docs/research/FOCUS-EVIDENCE.md`.
- **Fully cross-platform (owner, 2026-12-19; was "macOS first" with a cross-platform guard, 2026-12-17):** macOS,
  Windows and Linux are equal targets. A
  macOS-only call (Objective-C, a framework, a `/usr/bin` program, AppleScript, racket/gui's Cocoa code) lives only in
  the modules `tests/platform-lint-test.rkt` lists, each guarded with a fallback; that test fails on any other. CI's
  `linux` job compiles everything and runs the sweep under `xvfb`; it reports and does not gate until its failures
  are fixed or filed.
- **Priority path (owner, 2026-12-16): the text engine first.** Development now goes first to the pieces that put
  Rackmac's own text engine in place of `text%` across the code base; the order is the table "Priority path" at the top
  of `docs/PLAN-2026-12-13-MERGE-AND-ARCHITECTURE.md` (now: S4 #561 and D5a #560 side by side, then D5b part 2 and #558;
  the `text%` classification, E1, E3; then E2). Other feature work waits unless it fixes lost text, a crash or the build.
  **No gate, no backwards compatibility (owner, 2026-12-16):** each kind of file switches to the engine as soon as
  its MVP is merged, and its `text%` path is deleted soon after; bugs are fixed as they come. Plain text switched
  2026-12-16 (default on); Markdown switches when F1, F3 and G3 are merged. The plan's "Priority path" has the rules.
  Also 2026-12-16: Markdown tables are one mono block in the Formatted view (`f53743d`);
  `main` pushed at `b6c7e2e`; H2 and H3 (the Library index API, Tags as an extension) running in their own session.
- **Merged 2026-12-16, second round (lead, owner's yes):** core view G1 + F0b (`3a7c428`), F2 (`2bdf6cf`), F1
  (`cd75350`), G3 (`ae09150`), D5b part 2 (`a24cc1c`), G2 (`bda7b10`); each branch passed both sweeps before merging.
  `main` after all six: 196 of 197 test files pass both ways; the one failure is `text-engine-f0b-core-test` line 291
  (style sources that don't register force a full restyle), fixed by F3's patch and F2's follow-up.
  The engine's language is now "Plain Text" and the old editor's "Plain Text (old editor)" (`05bd7b2`). **Next:** F3
  merges `main` and applies its `F3-after-F0b.md` patch, then sweeps; F2's follow-up (style source, transaction clicks,
  gutter disclosure) from `main`; then Markdown switches to the engine by default.
  **Owner, 2026-12-16:** the fold triangles beside headings show on hover only; a folded section keeps its "…" chip.
- **Markdown is on the engine by default (2026-12-17, merged `a43c9e4`; owner: "Wire up, then switch").** F3
  (`a21c64a`) and F2's follow-up (`04173a7`) merged first. Engine Markdown notes are Markdown notes everywhere: kind
  `markdown`, Show Markdown Source and its status segment and toolbar button, the Export button, dropped links, table
  paste, and the `[[` picker (from `'text-changed` until F4). 45 test files now drive notes through `rackmac/api`; tests
  that read `text%`'s own drawing are pinned to the old editor, each naming its engine test. Bugs found and fixed: paste
  over a selection, Option+Up/Down (Move Section), `--smoke`. Sweeps: 199/199 engine on and 199/199 `--text%`.
  **Still missing on the engine:** Find's highlights and spell check (F4). The old editor stays as "Markdown (old
  editor)" until G. **Next:** F4 (the engine sends `'text-edited` with positions), then E1 (code files).
- **Cross-platform (2026-12-17):** `tests/platform-lint-test.rkt` and the `linux` CI job are on branch
  `claude/platform-guard` (pushed, not merged); Linux passes 168/199 (#573). Flaky macOS CI checks: #574.
- **Racket's `bin/racket` vanished mid-sweep twice** (2026-12-16 16:57, 2026-12-17 00:01; reinstalled with
  `brew reinstall --cask racket`). `tools/sweep.rkt` now stops and names the test file that ran when it disappears.
- **Wave C is finished (2026-12-13, the lead after the merges).** #546, #544 and #545 are merged (`42b2fde`,
  `387a4d7`, `ff7e4c6`), closed, and `main` was pushed at `f68751b`; the commits after it are local until the owner
  says to push. **Sweeps**, every `tests/*.rkt` one at a time (`racket tools/sweep.rkt [--engine]`, new;
  `RACKMAC_TEXT_ENGINE=1` turns the engine on for tests that do not set it): with the engine on, 179 of 179 files,
  2,124 tests; with it off, the same. Since then 2 files and 3 cases were added (`launch-extensions-test`, one case
  each in `text-engine-spell-test` and `context-menu-test`): full sweeps again from `e39aea5`: off, 180 of 180 files and 2,127 tests; on, 179 of 180 files, 2,089 tests,
  `context-menu-test`'s new case failing once on timing (it now waits up to 2 s for the queued menu, `83674d6`;
  38 of 38, 15 runs in a row under load).
  **The live checks of PLAN-2026-12-13 §1.5 are done** (its §1.0 has the results): the right-click menu was never
  shown on any tab (popped up inside its own mouse event; fixed in `d96e477`, `d84e96a`); a file whose Language an
  extension defines opened as plain text at launch (fixed in `06beebe`); still open: **#548** (a click on a picker
  row does not choose it, keys work; cause located: the borderless picker dialog's mouse coordinates, for D4) and **#549** (Command-S while a provider's panel list has focus).
  **Wave D started (2026-12-13, a new lead session, owner's yes):** D0, S1, D3, and D4 with #548 and #549, side
  by side in their own worktrees; then D1 (#547), D2 and S2 after D0 (plan §2.3, "Wave D as started"). Owner
  decided plan question 10: a Language with no structure provider gets paragraphs.
- **Plan for merging Wave C and for the waves after it (2026-12-13):
  `docs/PLAN-2026-12-13-MERGE-AND-ARCHITECTURE.md`.** Wave C is merged as it planned and finished (§1.0, with the live checks' results).
  Waves D to H, with the structure field (TEXT-ENGINE-DESIGN §4.5) as S1 to S5 in Wave D; the owner's questions in
  Part 3 (decided: 2, the API keeps its names; 9, the CSV grid becomes a view over the text).
- **Latest hand-off (2026-12-13): `docs/HANDOFF-2026-12-13-ARCHITECTURE.md`.** Read it first: the state after the
  text engine's Phases 0 to 3 (step 3) and the chrome's steps 1 to 3, where Rackmac aims to beat Emacs's
  architecture, and the next waves (C: #544, spell check on a worker, the palette).
- **Wave C (started 2026-12-13 by the new lead, owner's yes):** #544 (the engine in `rackmac/api`), #545 (spell
  check on a worker, Phase 3 step 4; owns the view's mark styles) and #546 (the chrome, step 4: palette, pickers,
  Library search), side by side; #547 (filters, listeners and state fields for extensions) follows #544. Document
  providers describe a panel, not a view of their own (owner; PLATFORM-DESIGN §10.5 question 6).
  **Lead changed 2026-12-13 (owner):** the two earlier lead sessions are archived; a fresh lead session in the
  main checkout supervises Wave C, merges its branches (`claude/te-api-544-5ee058`, `claude/te-spell-545-d1aba4`,
  `claude/chrome-4-546-0ee899`) and then starts #547 and Wave D.
- **Platform direction (2026-12-12, proposals awaiting the owner):** `docs/PLATFORM-DESIGN.md` §10 (the sidebar
  section host and document providers) and `docs/TEXT-ENGINE-DESIGN.md` (a text engine of Rackmac's own: a seam over
  `text%` first, then a pure model, then a renderer chosen by a spike). The latest hand-off is
  `docs/HANDOFF-2026-12-12-PHASE0.md` (Phase 0a of the text engine, merged into `main` 2026-12-13 at `ce1c5a1`;
  Phase 0b, #532, merged 2026-12-13 at `49eaf09`; Phase 0 finished by #533 at `667dbf8`, 1,895 tests; Phase 1,
  `rackmac-text/`, #534, merged at `627f211`, 40 tests; Phase 2, the drawing layer `rackmac/ui/gfx.rkt` and the `racket/draw` spike, #535, merged at `a17a4af`, 1,918 tests: criteria 2, 4, 6 pass, 1 passes on a quiet machine except page-a-frame scrolling through a wrapped 5 MB line (accepted by the owner 2026-12-13; no Skia now), 3 recorded only; next is the chrome or Phase 3, TEXT-ENGINE-DESIGN §8), after
  `docs/HANDOFF-2026-12-13.md`. **Decided 2026-12-13 (owner):** custom controls drawn with `racket/draw` instead of native controls, the
  window's chrome included, the chrome after the Phase 2 renderer spike (Skia only later, if the spike shows `racket/draw` too slow);
  accessibility is not a reason to keep them (TEXT-ENGINE-DESIGN §6).

- **Text engine and chrome, 2026-12-13 (lead).** Merged and pushed: the chrome, step 1 (#536, `e771afd`: seven controls
  in `rackmac/ui/controls/`, Settings rebuilt on them, 1,949 tests on the branch) and Phase 3, step 1 (#537, `a2f774a`:
  plain text in the new engine behind Settings → Experimental, `text-engine-plain-text`, no `text%` copy, 1,982 tests on
  the branch). Combined on `main`: all 169 test files pass one at a time, 2,013 tests (`lang-test.rkt` needed `raco make` over every
  module under `rackmac/` first: a stale `.zo` gives `instantiate-linklet: mismatch`). Their write-ups and plans are TEXT-ENGINE-DESIGN §8 "The chrome" and "Phase 3".
  **Wave A merged 2026-12-13:** the chrome, step 2 (#538, `b972426`: the find row, both banners and the recovery dialog
  on Rackmac's own controls; Command-key routing settled from gui-lib's source; an icon button for the toolbar) and
  Phase 3, step 2 (#539, `beac859`: the seam on the engine's state; line tools and text commands open on engine tabs;
  zoom, print, spell check and Find's highlights stay gated). #540 (the picker crash) was not reproduced and stays
  open. Combined on `main`: all 172 test files pass one at a time, 2,085 tests (`raco make tools/*.rkt` too: a stale
  tool `.zo` failed `window-render-test`). Open for the owner: Full Keyboard Access (Tab reaching checkboxes and
  buttons), to settle with the toolbar.
  **Wave B merged 2026-12-13:** the chrome, step 3 (#542, `0d62760`: the toolbar on Rackmac's own
  `toolbar-button-control%`, no native control left) and Phase 3, step 3 (#543, `d8a507a`: Find's matches as `mark`
  decorations the engine's view draws, the current match outlined). Combined on `main`: all 174 test files pass one at
  a time, 2,104 tests. Next (not yet filed): the chrome's palette and pickers; Phase 3's spell check on the same
  decorations; and exporting markers, decorations and document providers in `rackmac/api` (DESIGN principle 4; #544, TEXT-ENGINE
  §8 Phase 3 plan item 6, added by the owner 2026-12-13; it can run beside the others).
  **Next steps**, in waves; within a wave the pieces touch different files and can run side by side:
  - *Wave A.* (1) **The chrome, step 2: the find row and the banners** (#538) (`ui/find-bar.rkt`, `change-banner.rkt`,
    `docx-banner.rkt`, `recovery.rkt`): the first text field in the main window; settles Command keys reaching a field
    under the menu bar and focus moving between the field and the document. Opus. (2) **Phase 3, step 2: the seam
    dispatches to the state** (#539) (`buffer-api.rkt` on a `text-model<%>` document, markers through `changes-map-pos`, an
    edit group as one transaction; then the line tools' gate opens). Opus. (3) **`picker-test.rkt` crashes** (#540) with
    "invalid memory reference" in some runs under `~/Documents/…/.claude/worktrees/` paths, `main` included, and
    passes under `/private/tmp`: find the cause. Sonnet.
  - *The owner, any time* (#541): turn on Settings → Experimental and use plain-text files in the new engine (the week of use
    that ends Phase 3); in Settings, check the scroll wheel over a control, Tab, Return and Escape, and which control has
    the focus when it opens. A wheel that does not scroll makes its fix the first job of Wave B.
  - *Wave B, after Wave A merges.* The chrome, step 3: the toolbar (an icon button; controls that take no focus), with
    the wheel fix if needed; Sonnet. Phase 3, step 3: Find's highlights as a `mark` decoration, after the find row has
    moved (both touch `find-bar.rkt`); Opus.
  - *Then,* alternating so no two sessions share files: the chrome's palette and pickers, the sidebar's filter row, the
    document tabs, the start screen; Phase 3's spell check, session restore and recovery, code files. Phase 4 (Markdown)
    starts once Phase 3 is done and the owner's week found no lost text.

- **One branch.** `main` is the only long-lived branch, locally and on GitHub (`origin/main` at `7e0d860`, pushed
  2026-12-08). There are no open track branches and no sibling worktrees; a session starts from `main`, works on
  its own branch, and the lead merges it and deletes the branch. CI is green on `7e0d860` (run 48125528167, 18 minutes).
  Last combined local run (2026-12-10, `7e0d860` plus the Scribble guard and `open-clean-test.rkt`, committed the same day): app 1,787, library 316
  (`rackmac-markdown` 156, `rackmac-lens` 5, `rackmac-docx` 155), no failures once the two Scribble files run apart. Under
  `raco test -j 4`, `scribble-preview-test.rkt:193` ("no worker processes are left behind") fails if
  `scribble-build-test.rkt` runs at the same time, because it scans the whole machine's `ps` output for the worker
  path; run those two files with `-j 1` (CI deals test files round-robin over four runners, so they are on shards 0 and 1, never one machine). Follow-up: make that check count only
  workers this test started.
- **Checking `.docx` output without Word:** `racket tools/validate-docx.rkt` (Open XML SDK validator plus pandoc, 33
  before/after file pairs; all pass as of 2026-12-10). Not part of CI. Word's own checks (#505, #506) still wait on the owner.
- **CI** (`.github/workflows/test.yml`, about 16 minutes): jobs `build` (compile and cache), `app-tests` (four
  shards), `library-tests`, `package-and-app`, and the aggregate `ci-ok`, which is the one check to require.
  Follow-ups: balance the shards by measured time; find why `library-tests` takes about 12 minutes on CI against
  about 1 locally.
- **The built app.** `racket tools/build-mac-app.rkt --smoke` builds `dist/Rackmac.app`; `open dist/Rackmac.app`
  runs it.
- **Merged into `main` on 2026-12-08:** typing in the `.docx` view (#448, `cfc9c1a`); Windows-1252 decoding (#434);
  Docling comment edit and delete (#457); tabular formats in Markdown tables and Docling JSON (#469–#472);
  `.docx` formatting commands with tracked formatting changes (#449); notes: wiki links, Linked From and Tags in
  the sidebar, Search Library ⇧⌘F (#304, #305, #296, #306); the parallel cached CI; and a fix to the flaky
  label-drawing test in `docx-view-test.rkt` (the view now counts distinct labels, not draw passes).
  Earlier merges (to 2026-10-23) are listed below.
- **Epic E3 "Never lose work" (merged into `main` 2026-12-08, `7e0d860`; branch deleted):** #79 file stamps and a check
  when the window comes back (`rackmac/external-change.rkt`); #80 the non-modal banner (Reload, Keep Mine, Compare…;
  `rackmac/ui/change-banner.rkt`, a row in `frame.rkt`); #81 deleted and renamed files keep their text and mark the
  tab; #82 Compare with Disk (`rackmac/compare.rkt`, a read-only unified diff tab); #89 session restore
  (`rackmac/session.rkt`, setting "Restore Previous Session", `session.rktd`). Shared files touched: `frame.rkt`,
  `app.rkt`, `editor.rkt` (an `after-reload` hook), `commands.rkt` (a `before-quit` hook). Live-app checks for the owner:
  edit a note in another program while it is open (clean: reloads; edited: banner), delete and rename an open file,
  quit and relaunch to see the tabs and cursors come back.
- **Still waiting on the owner** (label `waiting:owner`): #461, #463, #464 (Track 3); #445 the other markup views;
  #522 the PDF renderer comparison; #494/#492 Pollen preview; #467 Excel and Sheets files;
  docs/PROFESSIONAL-TOOLS-DESIGN.md (epic E24); ASSISTANT-DESIGN.md §11. Checks only the owner can make: #466
  (grid), #529 (menus), #505 (keyboard in the `.docx` view), #506 (Word); also look at the new notes features, the
  `.docx` formatting and the Docling comment editing in the live app. Not decided: a LICENSE, the repository
  description (it still says "Emacs-style desktop editor"), a GitHub ruleset requiring `ci-ok`, and "Delete branch
  on merge".
- **Recommended next work** (each its own session from `main`, briefed with its track's status section):
  1. ~~`rd-track` (#497)~~ (merged at `a9f6a80`); `rd-surface-edit`'s follow-ups;
     ~~`rd-comments-edit` (#499)~~ (merged at `d78fa0a`), then `rd-protection-ui` (opening in track mode from the file's own setting, Edit
     Anyway), `rd-footnotes`, `rd-tables`.
  2. Docling: #528's Docling part and #453 if docling-core is installed; `dl-table-edit` on Track 4's model.
  3. #525's second half: what runs New Note at launch (not reproduced; the missing-folder half is merged).
  4. Notes: the app wiring of the new library (#521); the rest of v0.4's issues.
  5. Track 3: `tfs-panels-sidebar` (#460) and Show Definition behind its setting (Opus, medium).
- **Direction restated 2026-12-12 (owner):** the platform is the product's base. Rackmac is a modern replacement for
  Emacs (small core, commands, modes, hooks, live Racket extensions), and the lawyer and professional features are to be
  implemented as extensions on it. Today they are core modules. [PLATFORM-DESIGN.md](PLATFORM-DESIGN.md) lists the
  gaps (G1–G8), proposes the boundary and the order of work, and waits on the owner's decisions in its §7.
- **How to lead cheaply.** One fresh session per piece; the lead merges after one combined run with the owner's
  go-ahead, closes issues, updates this page, and hands over before its context gets large.

## How the tracks work

- **One set of shared rules:** DESIGN.md §1, "Shared foundations" (approved by the owner on 2026-10-17): one owner
  per document, the bytes-first codec, the names `document<%>` and `text-projection<%>`, one anchor, one patch
  library, one annotation model and Comments panel, one strike painter, and who owns which shared file.
- **Branches.** Each track works on its own branch cut from `main`. The lead session merges a track into `main` as a
  merge commit, after a combined test run, and only with the owner's go-ahead; each track then merges `main` back.
  Nothing is pushed unless the owner says so.
- **Compile before testing,** with CI's line (`.github/workflows/test.yml`, the Compile step) plus the settings
  folders, which CI's line lacks: `rackmac/settings/*.rkt rackmac/settings/lang/*.rkt` and `rackmac/keymap/*.rkt` `rackmac/keymap/lang/*.rkt`. Then compile the libraries, which CI's line does not cover: `raco make
  rackmac-markdown/*.rkt rackmac-markdown/tests/*.rkt rackmac-lens/*.rkt rackmac-lens/tests/*.rkt rackmac-docx/*.rkt
  rackmac-docx/tests/*.rkt`. Then run `RACKMAC_NO_FRONT=1 raco test tests`, `raco test rackmac-markdown`,
  `raco test rackmac-lens` and `raco test rackmac-docx`. Stale compiled files fail with "instantiate-linklet:
  mismatch".
- **Test counts.** After the Docling Reading view merge (2026-10-19, `6233d1f`), compiled, with the ten Docling
  samples (`RACKMAC_DOCLING_SAMPLES`) and docling-core 2.102.0 first on `PATH`: app 1,472, rackmac-lens,
  rackmac-markdown and rackmac-docx 286 together, no failures. After the third round of merges (2026-10-19, `81d970f`), compiled, with the owner's uncommitted
  Scribble edits and tests/open-clean-test.rkt in the checkout: app 1,425, rackmac-markdown 156 (CommonMark
  652/652), rackmac-lens 5, rackmac-docx 125, no failures; the 200-page `.docx` budget is now load-tolerant (#437).
  Earlier: committed `main` at `3b80380` had 1,203 app tests (the 1,206 recorded earlier counted the owner's
  uncommitted tests/open-clean-test.rkt). After the second round of merges (below), compiled: 1,238 app tests,
  rackmac-markdown 158, rackmac-lens 5, rackmac-docx 103. One failure, environmental: docx-view-test.rkt:288, a 2 s
  budget for opening a 200-page `.docx`, took 2.4–2.7 s with the machine's load average at 7–8 (other sessions'
  suites running), and fails the same way on Track 1's own branch tip; it measured 1.4 s on a quiet machine. Count
  the merge's own changes, not the timing, until the budget is made load-tolerant (Track 1's next session).
- **Owner decisions** are quoted when they are relayed between sessions. Only the owner edits DESIGN.md §1 and
  docs/PRODUCT.md.
- **Reviews.** Before a large merge, one read-only review of all the plans together (done on 2026-10-17 with Fable:
  it produced the Shared foundations).

## Where each track stands

| Track | What | Plan (status section) | On `main` | Next, in order | Waits on the owner |
|---|---|---|---|---|---|
| 0 | Shared foundations: codec and sniffing, recovery through the codec, `document<%>`, anchors, read-only with a reason, one strike painter, `author-name` | DESIGN.md §1; DOCLING-MODE-DESIGN.md §10.4 | `28d2e4b` (684262e, 900c303); `56a8a58` (e67ec8f) | Windows-1252 decoding (#434), approved 2026-10-21 | — |
| 1 | `.docx` editor | RICH-DOCUMENTS-DESIGN.md, "Status and next steps (2026-10-17, second session)" | `09534c5` (cfe7471): the core; `91f4618` (20fa2d4): `rd-surface`, `rd-view-read`, `rd-banner`, `rd-open`, `rd-comments-pane`, a `.docx` opens read-only in a native view; the app depends on `rackmac-docx` | E23.M2's `rd-ops`, `rd-save` and `rd-view-budget` merged at `eb72411` (2026-10-19). `rd-view-edit` (#448, typing in the `.docx` view) and `rd-surface-edit` (#449, formatting) merged 2026-12-08. `rd-track` (#497, the Track Changes toggle: command ⇧⌘E, Edit ▸ Track Changes, toolbar button, status-bar indicator, tests) is **merged** at `a9f6a80` (RICH-DOCUMENTS-DESIGN.md, "rd-track (#497) built"; #497 stays open until the owner checks Word, #505 and #506). `rd-comments-edit` (#499: reply, resolve, reopen, edit, delete for `.docx` comments in the shared panel; `rackmac-docx/comment-ops.rkt`) is **merged** at `d78fa0a` (RICH-DOCUMENTS-DESIGN.md, "rd-comments-edit (#499) built"; #499 stays open until the owner checks Word, #506). Next: `rd-save-copy-reason` (#523); the read-side rows (`rd-protection-ui`, `rd-fields-ui`, `rd-scrub-ui`, `rd-stories-view`, `rd-tabs-view`, `rd-page-estimate`, `rd-compare-ui`) and the markup choices in between. The plan for all of `.docx` is the issues labelled `epic:E23` | keyboard checks; checks that need Word; the release slot (RICH-DOCUMENTS decision 8) |
| 2 | Docling editor | DOCLING-MODE-DESIGN.md §10 | `56a8a58` (79f0e51): the read-only viewer; `74aee6e` (9cfdcf2): `dl-sync`, `dl-format`, `dl-oracle` (never yet run against a real docling-core), `dl-comments-view`, `dl-outline-source`; the 2026-10-18 merge (branch `claude/charming-bose-9b6ab2`): `dl-structure`, `dl-lists`, `dl-open-with` (never run against a real `docling`), `dl-source-page`, a Paragraph menu and toolbar group | The Reading view (DOCLING-MODE-DESIGN §11; R1–R7 decided) is **built and merged** at `6233d1f` (#508–#520, left open for whoever closes issues; §11.10 lists the commits). `dl-oracle` has now run against a real docling-core and found one save-half bug, fixed (#453). `dl-comments-edit` (#457) merged 2026-12-08 (§10.7). Next: `dl-table-edit` on Track 4's model | — |
| 3 | Text-first surfaces, panels, small languages | TEXT-FIRST-SURFACES-DESIGN.md §13 | `de558ad`, `e20719d` (ca9f8f4); `8c314b9` (5ab7847): the `'sidebar` place and bench table, the Read-only segment, hidden capabilities, `#lang rackmac/keymap`, the provider `#:quote`, §11's later list | §13.3: the sidebar host, the Keyboard Shortcuts rows, menus for the new commands, per-Language settings; `tfs-activity-log` waits on #341 | decided 2026-10-21 (sidebar.rkt is Track 3's; Show Definition behind a setting; panel API experimental); left: #461, #463, #464 |
| 4 | Tabular (CSV, TSV) editor | TABULAR-MODE-DESIGN.md, "Status and next steps (2026-10-17)" | `d7e63d3` (6844ae7): design; `2b73db4` (b2d7454): the grid spike (19 PASS, 1 FAIL A1, 8 NOT RUN; GO `NSTableView`, provisional on B5's native key pass) and the corpus (Numbers files) | `tab-model` merged at `defd371` (#468); `tab-delimited`, `tab-docling`, `tab-markdown` and `tab-formats` (#469–#472) merged 2026-12-08; `tab-codec` and the first `tab-grid` (merged at `39516f5`): a `.csv`, `.tsv` or `.tab` opens as a grid on `NSTableView` (`lang-table.rkt`, `table-document.rkt`, `table-view.rkt`, `table-codec.rkt`), with in-cell editing, the Table menu and byte-exact Save; **never yet driven by a person at a real window**; next: the live checks in docs/spikes/table-grid.md plus TABULAR-MODE-DESIGN.md's list of what the first grid does not do (filter, find scope, fill, range clipboard from Excel, Show as Text, column types, merged cells, Save As/Export), Excel and Sheets files | design, ownership rows, grid (provisional) and Windows-1252 approved 2026-10-21; left: the live checks #466, Excel and Sheets files #467 |

**Track 0, Windows-1252 (#434), merged 2026-12-08:** `fileio.rkt`
decodes a non-UTF-8 file that has any byte 0x80–0x9F as `'windows-1252` (curly quotes, dashes, €); otherwise it is still
`'latin-1`. The five undefined bytes map to U+0081, U+008D, U+008F, U+0090, U+009D, so every byte sequence round-trips; Save
writes the same bytes; a character with no cp1252 byte (including U+0080) raises the usual `exn:fail:rackmac-encoding`.
The status bar and File info show "Windows-1252" through `encoding-label`. API unchanged (the new symbol is one more
`encoding` value; callers that test for `'latin-1` by name: none in `rackmac/`). Tests: `tests/fileio-test.rkt`.

Also on `main` from 2026-10-17: `1ff2900` (5110adc, the extension guard on an uncompiled checkout); `a2e47f9`
(0724672, the Pollen page preview proposal in docs/PUBLISHING-DESIGN.md); `a87237d` (1345011, Start Pollen Server
listens on this Mac only); `db866ab` (Shared foundations) and `cf07c97` (the Pollen tests no longer open a real
dialog; the server question says "not in your Library" only when that is true).

Merged 2026-10-19 (third round, lead session, after one combined run): `7edfae3` the rackmac-markdown library lane
(E20: CommonMark 652/652, `document->markdown`, the commonmark-lib oracle, `index-document`, layout boxes and a
`pdf-dc%` renderer; adds `draw-lib` to the library's deps; app wiring is #521 and #522); `eb72411` Track 1's editing
core (E23.M2); `81d970f` the Docling Reading view design. Track 2's own merges `132cfd3` and `56f8118` landed before.
The 63 Emacs-preset issues (epic E13, release v0.8) were closed as not planned on 2026-10-19; docs/roadmap.rktd and
ROADMAP.md no longer list v0.8, and E13 is kept as an icebox epic so RM-N numbers stay aligned with GitHub.

Merged 2026-10-19 (Track 2's Reading view session, on the owner's request, after a combined run): `6233d1f`, the
Docling Reading view (DOCLING-MODE-DESIGN §11.10). **Shared files it touched, for their owners:**
- **Track 3 / shared shell:** `rackmac/buffer.rkt` (`measure-width` adds a `measure-lead` local: pixels of margin
  left of the text, such as a label gutter); `rackmac/frame.rkt` (`fit-measure!` centers the text column without
  that lead via `ui/layout.rkt` `lead-inset`; a `'measure-changed` hook refitted it until F5+F5b moved the page to the engine and removed the hook); `rackmac/ui/layout.rkt`
  (`lead-inset`); `rackmac/appearance.rkt` (an "Always Use a Light Page" palette command = View ▸ Editor Theme ▸
  Light); `tests/menu-snapshot-test.rkt` (View ▸ Show Structure in both goldens, dimmed outside Docling pages).
- **Markdown (notes) / the library lane:** `rackmac/md-style.rkt` now takes its heading sizes, code size and named
  styles from the new `rackmac/doc-style.rkt` (the document style sheet, keyed by role, shared with Docling;
  decision R4); values unchanged, note tests pass; it drops its cached styles on `'document-styles-changed`.
- **Track 1 (`.docx`):** `rackmac/docx-view.rkt` asks `doc-style.rkt` `page-paper` for its page color (still white:
  rule C, decision R5) and takes its placeholder-label color from the sheet (686860 for 6B6B6B). Unstyled `.docx`
  text keeps Word's own default; the sheet does not touch it.
- **Docling's own:** `docling/sync.rkt` got two fixes (dangling `captions` after a merge; Enter in an inline group
  wrote an invalid text item), and the law tests' random documents now have captioned tables and pictures.

Merged 2026-10-20 (fourth round, lead session, after one combined run: app 1,500, rackmac-markdown 156,
rackmac-lens 5, rackmac-docx 128, no failures): `d7a5259` Rackmac.app builds again (show-definition.rkt's runtime
path crashed `raco distribute`) and About Rackmac and Settings… work in the application menu; `96c52d2` toolbars,
page layout and Track Changes for .docx and Docling (#498, #527; open: #526, #528, #531, #497 for the on/off toggle,
#445 for the other markup views); `b2ca329` menus follow the active tab's kind (UI-DESIGN §2.10.1; #398's first
item; live check #529); `afc2ee3` the Emacs preset removed from the roadmap and docs. The dark `.docx` page, as an opt-in setting, merged on 2026-10-21 (below). New: #525 (New Note at launch into a missing Library folder).

**2026-10-20, light and dark for every mode, and the side-panel review** (branch `claude/distracted-newton-f33b3b`, merged into main on 2026-10-21): the
`.docx` page can follow the appearance through an opt-in setting, **Dark Word pages in Dark Mode** (`docx-page-follows-theme`, off: white stays the default, rule C/R5; `rackmac/docx-theme.rkt`,
UI-DESIGN §1.6; touched Track 1's `docx-view.rkt`, `docx-render.rkt` comment, `doc-style.rkt` `page-paper`, Track 2's
`DOCLING-MODE-DESIGN.md` §11.7 note). `tests/surface-themes-test.rkt` and `tests/docx-theme-test.rkt` check every surface in both
appearances. docs/SIDEBAR-PANELS-DESIGN.md decides which options get an Inspector tab (twelve `sp-*` issues proposed in §7,
to be filed; nothing built). **Track 1:** when `rd-view-edit` rebuilds `fill!`, keep `adapt-run-colors` on every run and `retheme!`
on `'theme-changed`; `rd-tabs-view` should take table colors from `table-palette`. Owner: look at a `.docx` in Dark Mode with the setting on.

## Waiting on the owner

0. **New, 2026-10-19:** ~~the four editing rules `rd-ops` chose (#524)~~ confirmed 2026-10-21; the side-by-side check of the new PDF renderer
   before Export as PDF… switches (#522).

1. ~~**Comments and tracked changes in files**~~ (Shared foundations item 8): approved as worded on 2026-10-18 and
   recorded in DESIGN.md §1 and docs/PRODUCT.md. `rd-ops` (Track 1) and `dl-comments-edit` (Track 2) can start.
2. ~~**Track 4's design**~~ approved 2026-10-21, its ownership rows now in DESIGN.md §1.
3. ~~**Windows-1252**~~ approved 2026-10-21 (#434).
4. ~~**Track 3's three**~~ decided 2026-10-21: sidebar.rkt is Track 3's; Show Definition behind a setting; panel API
   experimental.
7. **Files no track owns:** `library/sidebar.rkt` (item 4), `library/index.rkt` (Track 1 asks for `.docx` indexing
   through `docx-search-text`), `ui/palette.rkt` and `cheatsheet.rkt` (Track 3's shortcuts rows in Help > Keyboard
   Shortcuts). Track 1's merge already changed `ui/palette.rkt` and `ui/find-bar.rkt` for Track 3's requests.
8. **The Pollen preview proposal:** remembered trust per project (it recommends option B, Preview only, never the
   server), and whether to use an HTML parser instead of closing void elements before the strict reader.
9. ~~**Track 4's grid choice**~~ `NSTableView`, provisional on B5 in the live checks (#466), 2026-10-21.
5. **Checks at the keyboard** (Track 1): input methods, dictation, autocorrect and smart quotes in the `.docx` view;
   ⌘S and ⌘W reaching the menus while it has focus. Checks that need Word, which the development Mac lacks.
6. ~~DESIGN.md:593, "never writes to a `.docx`"~~: updated 2026-10-19 with the owner's go-ahead, with §1 item 9
   (R4 and R5). **DESIGN.md:877 and §14.1** still describe surfaces "built on the same buffer/panel machinery", against §1.

A Pollen page preview like Scribble's is now a proposal in docs/PUBLISHING-DESIGN.md ("Pollen page preview"),
with one owner decision (remembered trust per project) and a follow-up fix (Start Pollen Server is open to the local
network).

## Known issues

- **Uncompiled checkout** (fixed in 5110adc, merged as `1ff2900`). The extension guard refused Rackmac's own language modules when they
  were compiled on demand ("extensions may only use rackmac/api, not the private core module version.rkt"): a module
  still being compiled is named `'rackmac[N]` to the resolver, not by its file, so the guard took it for an extension.
- **racket/gui startup crash,** intermittent, only in multi-file `raco test` runs (TEXT-FIRST-SURFACES-DESIGN §13.5).
  CI's macOS runner never hit it in 60 recorded runs (Track 3, 2026-10-17).
- **Timing budgets under load.** docx-view-test.rkt's 2 s budget fails while other sessions' suites run (above).
- **Pollen** is installed on the development Mac since 2026-10-17 (`raco pkg install --auto pollen`). Rackmac's
  Pollen support was checked end to end with it: detection in process and through `racket`, the Language, Start
  Pollen Server, the address read from Pollen's output, the rendered page, and Stop. CI does not install Pollen; its
  tests use stand-ins.

## Paused on 2026-10-17

The owner asked to bring every session to a stable point, merge, and archive them. `main` is at the merge of all of
it (not pushed); every track branch is merged and its worktree clean; no work is half done. Each remaining work item
is a GitHub issue labelled `track:0` to `track:4` (Pollen preview: `epic:E22`), with `waiting:owner` where a decision
or check of the owner's gates it. Last combined run, compiled: 1,343 app tests, rackmac-markdown 158,
rackmac-lens 5, rackmac-docx 103, no failures (docx-view-test.rkt's 2 s budget passes on a quiet Mac but not under
load: issue `rd-view-budget`). To resume: start a lead session from this page,
then one session per track from `main`, briefed with its status section and its issues.

## Continuing a track in a new session

Start one fresh session per track from `main`, briefed with this page, the track's status section and DESIGN.md §1.
Write the status section before a session passes about half of its context, then hand off; a long transcript costs
on every turn, a status section only once.

| Session | Model | Effort | Why |
|---|---|---|---|
| Lead: coordination, merges, verification | Opus 5.5 | high | judgment about merges and relayed decisions; a session can start others only at its own effort or lower |
| Track 1, `.docx` | Opus 5.5 | high | a Cocoa view through the FFI, and `document<%>` across the app's busiest files |
| Track 2, Docling | Sonnet 5.5 | high | well-specified items with property tests; move to Opus if `dl-sync`'s laws will not hold |
| Track 3, text-first | Opus 5.5 | medium | Racket macros and a settings file that people edit |
| Track 4, tabular | Sonnet 5.5 | high | a measured spike against a written plan |
| Cross-plan review | Fable 5.1 | default | read-only coherence check before a large merge |
