# The hard parts of the rest of the beyond-Emacs plan, and how to do them (2026-12-19)

_For the waves 7–9 lead, wave 6's lead and the coordinator. A plan only: no code, no test run, no GUI driven, no
existing file edited. Read on local `main` at `07576a3`; MD-LIB, REGIONS and CONTEXT are not on `main`, so facts
about them are from their branches (`claude/wave7-md-lib-b11487` at `86b2fc0`, `claude/wave7-regions-dcae47` at
`520ccb6`, `claude/wave6-context-9b45b4` at `fe1cfcf`). It continues `docs/PLAN-2026-12-18-BEYOND-EMACS.md` ("the
plan") and `docs/FEATURE-INVENTORY-2026-12-19.md` ("INVENTORY"). Each number says **(m)** measured or counted by
me today, or **(q)** quoted from a document or a log._

## 0. Summary

1. **The longest pole is the sweep queue, not the building.** About 45 pieces are left; a full sweep is 20 to 40
   minutes and only one runs at a time, and every merge makes every other ready trial stale. Stack ready branches
   into one swept trial (a merge train) and make the sweep run files side by side: about 15 sweeps instead of 45.
2. **Two gaps no piece owns block Markdown's move**, each found in the code: the Formatted view's editing hangs
   on single slots in `view.rkt` (an edit planner, three clipboard filters) and on `document.rkt` naming Markdown,
   none of it in VIEW-API's six registries; and the layer lint refuses an extension a second file, while Markdown's
   pieces require each other and 54 test files require them by path (the loader itself already allows siblings).
3. **Every move edits the same four lines of plumbing** (`eval.rkt`'s built-in list, `app.rkt`'s requires,
   `document.rkt`'s requires, the platform lint's list). One small piece (EXT-LOADER) removes that before MD-1.
4. **No shared tool measures a whole keystroke.** Three briefs gate on 5%, 10% and 16 ms; the figures so far
   (12 to 30 ms, 12 ms, 41 ms) each came from a one-off method at load 14 to 35. An interleaved A/B harness is
   piece zero.
5. **Where an API's shape is new, it merges with its first user**, in the same train: VIEW-API's first half with
   MD-1, its second with MD-3a, CHROME with the change banner. Re-exports (SERVICES, the twins) merge alone.
6. **CURSORS collides with what exists**: Command-click already follows a link, and the edit planner takes one
   range. Both need a rule before the brief.
7. Critical path: REGIONS → VIEW-API-A + MD-1 → MD-3 (three pieces) → CHROME → Library (three pieces) → the core
   split. **Ten stages in a row**, **about 45 building sessions**, **18 to 20 full sweeps**, 3 to 4 screen sessions.

## 1. The candidates, tested

| Candidate | Verdict | Evidence |
|---|---|---|
| VIEW-API freezes the wrong shapes | **Confirmed, and wider than named** | The engine-extension registry is read only when a state is made and relies on `document.rkt` requiring every registering module (`engine-extensions.rkt:22-25`, `document.rkt:22-23`) (m). The Formatted view's editing uses slots VIEW-API does not list (row 2 below) |
| MD-3's styles hot path | **Smaller as a cost risk, larger as a size and measuring risk** | Styles are a state field's `update` (`md-engine-styles.rkt:507, 551`) (m), so a contract at registration costs nothing per keystroke. But a Markdown keystroke in the 300 KB note is already 12 to 30 ms, from the parse (`TEXT-ENGINE-DESIGN.md:368-372`) (q): 10% is inside the noise. `md-engine-edit.rkt` is **1,042 lines** (m); the plan's row says 387. The five `md-engine-*` files are 2,565 lines (m) |
| MD-2 / MD-3 shared edge | **Confirmed** | INVENTORY §6 (q); and `document.rkt:700-712` builds Markdown's inactive-pane view itself and names `'md-inline` (m) |
| CURSORS in `view.rkt` | **Confirmed, with two unnamed clashes** | `view.rkt` is **1,492 lines** (m; the plan says 1,302) with 33 uses of the main range (m). Command-click is taken (`view.rkt:1465`). The planner is called with one range (`document.rkt:532, 544, 583`) |
| Wave 9's API pieces in parallel | **Mostly yes** | Collision table in §3.6. The shared files are small data lists, not logic |
| Library, Docling, Word last | **Confirmed; their API need is under-counted** | `(send …)` uses are in no "takes" count: Library 205, Word 144, Docling 132 (q, INVENTORY §7). The lint lets no 20-module feature be one extension (row 6) |
| Single-writer files | **Confirmed, and the list is longer** | Add `eval.rkt`'s `builtin-extensions` (hand-listed by design, `eval.rkt:85-96`), `app.rkt`'s require list, `document.rkt`'s requires, `tests/platform-lint-test.rkt`'s paths |
| Sweep time | **Confirmed as the bottleneck** | 101 files in 603 s (q, `WRAP-sweep-101.txt`); 53 files in 367 to 404 s, of which `menu-kinds-test` alone is 105 to 120 s (q, `/tmp/g5-sweep*.txt`). 206 `*-test.rkt` files today (m). `tools/sweep.rkt` runs one file at a time, each its own process (m) |
| Live checks nobody ran | **Confirmed** | "Live-check list (wave 7–9): none driven yet" (q, `lead-w7-handover.md`) |

## 2. The hard parts, ranked

Ranked by expected wall-clock cost and rework. "Not named" means neither the plan nor INVENTORY has it.

| # | Hard part | Why it is hard (evidence) | Named? |
|---|---|---|---|
| 1 | **The merge and sweep queue** | 45 pieces × one 20-to-40-minute sweep, one at a time, is 15 to 30 hours of lock time. The coordinator merges only when `git diff <trial> main` is empty, so each merge sends every other ready branch back for a new trial | The sweep, yes; the stale-trial effect, no |
| 2 | **MD-3's view slots** | `md-engine-edit.rkt:1041-1042` sets the view's edit planner and its three clipboard filters (copy, paste, copied) through two setters, and reads the clipboard owner; each is one slot "set once, at load" (`view.rkt:166-185`; still one slot on REGIONS' branch, `view.rkt:203` at `520ccb6`). `document.rkt:700-712` (`markdown-deriver`) builds Markdown's inactive pane and names `'md-inline`. None is among VIEW-API's six registries (replace, widget, gutter, style source, page look, engine extension). #591, folded into MD-3, is the style cache, not this | No |
| 3 | **VIEW-API's shapes and live load** | Fields join a state only when it is made; an extension loaded with tabs open needs `state-reconfigure` (`rackmac-text/state.rkt:103`) and a first build over the whole note. `load-init!` unloads **every** extension and drops the namespace (`eval.rkt:292-295`), so reloading one's own `init.rkt` would also unload Markdown in every open tab | Partly (the brief asks the note to say) |
| 4 | **CURSORS** | Two clashes (§3.5), 33 main-range sites, a pane's own selection (`view.rkt:609-613`), the find bar shared with CHROME, and a 16 ms bound with no baseline | Partly |
| 5 | **No shared whole-keystroke measurement** | Figures exist, each from its own one-off: 12 to 30 ms (`tools/structure-bench.rkt`, the state only), REGIONS' 12 ms on a 282 KB note (plan §10), 41 ms on a 20,000-item note (plan §9, HM2's review) (q). Nothing in `tools/` times the view (m). VIEW-API gates on 5%, MD-3 on 10%, CURSORS on 16 ms, each to be measured by its own session at whatever load it meets | No |
| 6 | **An extension of several files, and its tests** | The loader already allows it: `core-module?` excludes `ext/` (`eval.rkt:201-203`). The lint does not: an `ext/` module may require only `api.rkt` and `lang/*` (`tools/layers.rkt:253-256`). Markdown's pieces need each other; Docling is 20 modules, Library 21. The lint skips `tests/` (`layers.rkt:59`), so tests may keep a static require, but then a module loaded by the loader too exists twice; 54 test files require a moving Markdown module by path (m), and `matters-test` shows the loader way (`define-runtime-path`) | No |
| 7 | **The big three and CHROME** | Method sends uncounted; native views (`docx-view.rkt` 833, `docling-view.rkt` 1,070, `table-view.rkt` 483 lines) (m); CHROME is designed for six features at once | Yes, without the survey |
| 8 | **Recovery, session and Compare as extensions** | A failed load must not cost a person their recovered work. `recover-on-launch!` runs after `load-init!` (`app.rkt:95-98`), so order is fine; failure is not designed | Yes (INVENTORY §5) |
| 9 | **Move plumbing** | Each move edits `eval.rkt` (the list and a `define-runtime-module-path-index`), `app.rkt`, often `document.rkt`, and the platform lint's path list: four shared files × about 25 moves | Partly |
| 10 | **Live checks and the bundle** | None driven. The bundle loads built-ins as embedded modules by another path (`eval.rkt:259-270`), and nothing rebuilds it per wave | Partly |

## 3. The efficient approach, part by part

### 3.1 The queue (hard part 1)

| Step | What | Owns | Model, size |
|---|---|---|---|
| **TRAIN** (a rule, no code) | The lead stacks every ready branch on `main` in one trial, in dependency order, and sweeps once. Green: the coordinator merges them in that order (the last diff against the trial is empty). Red: drop the branch whose tests failed, sweep the rest again; a failure nobody can attribute is bisected by halves. A piece still merges only on a clean full sweep stacked on `main`, which is what the owner agreed to | the two leads' procedure | none |
| **SWEEP-FAST** | `tools/sweep.rkt --jobs N`: files side by side, with a serial list for the timing tests (`hook-budget`, `repeat`, `command-wrap`'s cost), the Scribble pair (the tool's own comment) and anything that uses the pasteboard; a `--times FILE` output so the slow files are known. Then look at `menu-kinds-test` (105 to 120 s) | `tools/sweep.rkt`, one new test of the tool | Sonnet, S |
| **Affected-first** (inside a piece, as now) | A worker runs the tests that require what it changed; `--affected <files>` computes that from the compiled dependencies instead of by grep, so nobody guesses | `tools/sweep.rkt` | with SWEEP-FAST |
| As-built notes out of §4's rows | Two leads edit adjacent table rows of one file, and MD-LIB's row already conflicts (`resolve-rows.py` exists for it). New As-built notes go in `docs/pieces/<PIECE>.md`; the row keeps one line and a link | the leads | none |

At a mean of 6 s a file, `--jobs 3` gives a sweep of about 8 to 12 minutes plus the compile, `--jobs 2` about 12 to
18. A `--jobs N` sweep counts as N of the three building slots (the cap is a CPU share), so the lead picks N by what
is building; with jobs, raise `--timeout` (`menu-kinds-test` already takes half of the 240 s). The train needs no new
permission: each piece still passes a full sweep stacked on `main` before it merges ("merge on a clean sweep"), so
it is the leads' and the coordinator's procedure, and D1 only tells the owner. Until the coordinator agrees, stage 0
sweeps piece by piece as now. **Not proposed:** merging on an affected-tests sweep only; that would change what the
owner agreed to.

### 3.2 Extensions of more than one file, and tests (hard parts 6 and 9): piece **EXT-LOADER**

One piece, before MD-1, beside VIEW-API-A (different files), after SERVICES (same data lists). Opus, S to M, a
short design note first.

| Item | What | File |
|---|---|---|
| A folder is an extension | `ext/<name>/main.rkt` is the entry; its modules may require each other and nothing else private. Only the lint's rule changes ("same extension folder"); the loader already allows it. One extension never requires another: what two features share stays a public library in core (the twins) | `tools/layers.rkt` |
| The built-in list writes itself | A macro lists `ext/*.rkt` and `ext/*/main.rkt` at compile time and makes each `define-runtime-module-path-index`, so the bundle still embeds them and a move edits no shared file. Order by a number in the file name or a declared priority, as `engine-extensions.rkt` does | `eval.rkt` |
| Unload and reload one extension | #407, taken out of VIEW-API's item 5 (same files: `eval.rkt`, `owner.rkt`). `load-init!` reloads the person's files without unloading the built-ins | `eval.rkt`, `owner.rkt` |
| Tests | One helper, `(with-builtin-extensions '(markdown-inline) body ...)`, loads through the real loader, as `matters-test` does by hand; a test never also requires the module statically (two instances). The 54 files change their require line by a script when their modules move, not before | a `tests/` helper |
| A launch hook | `app.rkt`'s `enable-*!` calls run before `load-init!` (`app.rkt:63-71, 95`). A hook run once in a real launch, after the built-ins load, lets an extension enable itself (`enable-markdown-view-memory!` in MD-3a). LIFECYCLE keeps only "load on first use" | `app.rkt`, `hook-names.rkt` |
| A failed load | A built-in that fails to load is named in a banner, not only the Activity log; `essential` built-ins (Recovery later) are tried first | `eval.rkt` |
| Launch cost, measured | The time `load-builtin-extensions!` takes today for Matters and Tags is the fixed cost per extension; record it (A/B harness below) so MD-1 starts with a baseline against the 50 ms | the note |
| Instance identity | One test: a decoration set built in the extension namespace satisfies the core's predicate, and a module on the attached list is the same instance on both sides. MD-LIB's lists (`eval.rkt:42-53` on its branch) are the mechanism; this pins it for `text-api` | the new test |

VIEW-API's brief then loses item 5; MD-1's row loses "how a first-party `ext/` file loads at launch". Now that
only the lint, the list and a helper change, the piece is S to M; #407 is its largest part.

### 3.3 Measuring (hard part 5): piece **KEYSTROKE-AB**, with SWEEP-FAST

`tools/keystroke-ab.rkt <worktree A> <worktree B>`: types into the 300 KB note through a real view (no window
shown, as the pixel tests do), in rounds that alternate A and B so both meet the same load; prints the two medians
and the A/A spread (the same tree twice), which is the noise floor. A gate then reads "no slower than `main` beyond
the A/A spread", the rule `shared-rules` already states, with one tool instead of three. Modes: plain typing;
Formatted Markdown; N carets (for CURSORS); launch (time to first tab). Sonnet, S. It owns only new files, so it
starts now. Run it on `main` once and write the baseline into `docs/pieces/KEYSTROKE-AB.md`.

### 3.4 VIEW-API and Markdown (hard parts 2 and 3)

**Rule: where an API's shape is new, it is swept and merged in the same train as its first user.** The user may
change the slice's exports in its own branch until that train is green. This covers VIEW-API-A, VIEW-API-B and
CHROME. It does not cover re-exports of functions that already have callers (TEXT-API, SERVICES, the twins,
ENGINE-LANGUAGE-lite): their shapes are already tested by use, so they merge when ready.

| Piece | Is | Carries | Merges with | Model, size |
|---|---|---|---|---|
| **VIEW-API-A** | the brief's items 1 to 4 and 6, for what `md-engine-inline` and `md-links-open` use: replace and widget kinds, engine extension with reconfigure of open states, the click given the tab, the drawing words | the note says what a registry change costs an open 300 KB tab (one build) | MD-1 | Opus, L |
| **MD-1** | as its row, minus the loader question | `set-all-buffers!`, `follow-wiki!` | VIEW-API-A | Opus, M |
| **VIEW-API-B** | gutter kinds, line styles, style sources, page looks, and the **edit slots**: an edit planner, copy and paste filters and a clipboard owner as registries keyed by the state's view, plus a public "what an inactive pane shows" hook so `document.rkt:700-712` stops naming Markdown | hard part 2 | MD-3a | Opus, M |
| **STYLE-WORDS** | `fx`, `plain-fx`, `fx->text-style`, `apply-role` and the other names `docling-page.rkt` takes move from `md-engine-styles.rkt` to an engine-core module. A pure move, after TEXT-API (same file) | INVENTORY §6's MD-3 edge | alone | Sonnet, S |
| **MD-3a** | folds, the view switch, `md-fold`, `md-view`, `md-engine-view` | the `md-view` setters as commands; view memory enabled from EXT-LOADER's launch hook; recents through a hook (the `library-api` twin comes later) | VIEW-API-B | Opus, M |
| **MD-3b** | `md-engine-styles` (732 lines). Gate by KEYSTROKE-AB | | after 3a | Opus, M |
| **MD-3c** | `md-engine-edit` (1,042 lines) on VIEW-API-B's edit registries | | after 3b | Opus, M |
| **MD-2** | as its row plus `outline-structure.rkt`; needs **ENGINE-LANGUAGE-lite** (the engine-Language registry and `register-backup-restorer!` only) and the kind predicates, which go in SERVICES as read-only readers | | beside MD-3a | Sonnet, M |

Dispatcher cost: the field's `update` must be found once when the state is built or reconfigured, never looked up
per transaction. VIEW-API-A's note says so and KEYSTROKE-AB checks it.

### 3.5 CURSORS (hard part 4)

| Question | Proposed rule (the lead's to settle; D2 tells the owner) |
|---|---|
| Command-click follows a link today | As Word on the Mac: Command-click **on a link** follows it; elsewhere it adds a caret; Command-drag adds a range. REGIONS' action list already answers "did a region take the click" |
| The planner takes one range | In a Formatted note with hidden markup, an edit over several ranges asks the planner once per range, last range first, and joins the edits in one transaction (`multi.rkt`'s `multi-transaction`). If a range's plan fails, the whole edit is refused with a message; nothing half-applies |
| Order against MD-3 | CURSORS before MD-3c, so the planner's per-range call exists when it becomes a registry. CURSORS never beside VIEW-API-A or -B (`view.rkt`) |
| The find bar | CURSORS adds `select-all-matches` to `buffer-api.rkt` and one button; CHROME moves the bar afterwards |

Slices, one session each or one L session with two commits: (1) typing, Backspace, paste and undo over N ranges with
no new drawing (extra carets drawn as an ordinary mark decoration), proven by the test in the row; (2) the gestures,
Escape, Find's button. First measurement: KEYSTROKE-AB with 100 carets on `main`'s model alone
(`multi-transaction`), before any view code, to learn whether 16 ms is reachable at all. Opus.

### 3.6 Wave 9's API pieces (which can run side by side)

All of them add a line to the same data lists (`eval.rkt`'s public and attached lists, `layers.rkt`'s public rule,
`api-contract-lint-test`'s targets). Keep those lists one entry per line in alphabetical order, so two pieces'
lines land apart and stack without a conflict; SERVICES, the first to touch them after TEXT-API, does that reformat.

| Piece | Logic files it owns | Not beside | Model |
|---|---|---|---|
| **SERVICES** (plus read-only kind predicates; the lists' reformat) | a new `services-api.rkt` | TEXT-API (finish first); EXT-LOADER starts after it | Sonnet |
| **TWINS**: `annotations-api`, `table-api`, `docx-api`, `docling-api`, `library-api` in **one** session, one commit each, one sweep | five new files | nothing | Sonnet |
| **MENUS** | `frame.rkt`'s registrars, the single slots in `library/sidebar.rkt`, `start-screen.rkt`, the drop handler | CHROME, CONTEXT's merge (`frame.rkt`) | Sonnet |
| **ENGINE-LANGUAGE-lite**, then the rest | `lang-plain-text.rkt`, `recovery.rkt` (the restorer registry), the tab-engine registry | VIEW-API-A/B (`engine-extensions.rkt`), MD-2 waits for lite | Opus |
| **DOC-KINDS + LIFECYCLE** (one session) | `document-kind.rkt`; load on first use of a file kind or command (the launch hook is EXT-LOADER's) | EXT-LOADER (finish first: `eval.rkt`, `app.rkt`) | Opus |
| **CHROME** | `ui/controls/main.rkt`, `frame.rkt`'s rows, `ui/find-bar.rkt`, sidebar and start-screen sections; merges with its first user, Compare's change banner (M5's small half) | MENUS, CURSORS, VIEW-API-B | Opus, L, note first |
| **CONTRACTS** | contracts on today's 58 bare names only; every new API piece arrives contracted, so it need not wait for wave 9 | any piece mid-edit in `api.rkt` | Sonnet |

So three can build at once from the day SERVICES merges: for example TWINS, MENUS and M1.

### 3.7 The moves, grouped (hard parts 7 and 8)

| Group | Features (INVENTORY's order) | Needs | Sessions, model |
|---|---|---|---|
| **M1** | Publishing, Clipboard and paste, Text tools (selection tools, Record Actions) | SERVICES, EXT-LOADER | 1, Sonnet |
| **M2** | Templates and dates, Comments panel, Export (with H5) | MENUS, TWINS | 1 to 2, Sonnet |
| **M3** | Code Languages, Spelling | ENGINE-LANGUAGE (all of it), VIEW-API-B; Spelling after MD-3c (`view.rkt`, `document.rkt`) | 2, Opus then Sonnet |
| **M4** | Tables and CSV | `table-api`, ENGINE-LANGUAGE, DOC-KINDS | 1, Opus |
| **M5** | Compare and file-change (with CHROME, as its first user); Recovery and session | CHROME, LIFECYCLE; the rule in D3 | 2, Opus |
| **M6** | Show Definition, Find and Replace | CHROME, after CURSORS | 2, Sonnet |
| **M7** | Library ×3 (one after another), Docling, Word: three lanes at once, since `library/*`, `docling*` and `docx*` share no file | CHROME, the twins, LIFECYCLE; the survey below | 5 to 7, Opus |
| **M8** | core Languages, the defaults, config files, `commands.rkt` in themed files | everything | 3 to 4, Sonnet |

**SEND-SURVEY, now, read-only (Sonnet, no build slot):** for Library, Word, Docling, Tables and Find, every
`(send obj method …)` sorted by receiver (frame, document, view, own class) and by whether `buffer-api.rkt` already
has an equivalent. Its table is CHROME's and ENGINE-LANGUAGE's real input, and it tells whether M7 is five sessions
or ten before anyone is committed to it.

**Safety features (M5):** design the failure first. Backups and the session file are deleted only by a restore the
person saw succeed; if the Recovery extension fails to load, the app says so in a banner and the files stay for the
next launch. A test loads a Recovery extension that raises and checks the backup is still on disk.

### 3.8 Live checks and the bundle (hard part 10)

| When | What | How |
|---|---|---|
| With every train | `tools/build-mac-app.rkt --smoke`: the bundle starts and every built-in is in `loaded-extensions` | no screen; in the lead's sweep worktree after the sweep |
| After REGIONS, MD-LIB and CONTEXT merge | the list in `lead-w7-handover.md` and `wave6-live-check-context-prompt.md`, in one screen session | the screen lock, pdfe told |
| After MD-1's train | unload and reload Markdown with a note open; checkboxes and links; launch felt | one session |
| After MD-3c and CURSORS | typing in a long Formatted note; several carets; copy and paste with hidden markup; an input method | one session |
| After M7 | open a `.docx`, a Docling file, the Library sidebar and search in the built app | one session |

Three to four screen sessions in all, each a script written by the piece that needs it and run together.

## 4. Critical path and schedule

Limits: three workers building or testing at once (a `--jobs N` sweep takes N), one sweep at a time.
A "stage" is build, review, train, merge. Sessions marked ° are read-only or documents and take no slot.

**The longest chain** (each needs the one before): REGIONS (built) → VIEW-API-A + MD-1 → VIEW-API-B + MD-3a → MD-3b →
MD-3c → CHROME → Library 1 → Library 2 → Library 3 → M8. **Ten stages.** `view.rkt`, `frame.rkt` and Library's own
files are what make it a chain; everything else is fitted beside it. Two L pieces (VIEW-API-A, CHROME) are on it.

| Stage | Lane 1 (the chain) | Lane 2 | Lane 3 | Trains |
|---|---|---|---|---|
| 0, now | train (or three sweeps): REGIONS, MD-LIB, CONTEXT | TEXT-API | SWEEP-FAST + KEYSTROKE-AB; SEND-SURVEY° | 1 to 3 |
| 1 | VIEW-API-A (note, then build) | SERVICES, then EXT-LOADER | ARGS-SWEEP batch 2, then STYLE-WORDS | 2 (TEXT-API; then SERVICES, batch 2, EXT-LOADER, STYLE-WORDS) |
| 2 | MD-1 | CURSORS slice 1 (cut from VIEW-API-A's branch) | M1, then ENGINE-LANGUAGE-lite | 2 (VIEW-API-A + MD-1; the rest) |
| 3 | VIEW-API-B, then MD-3a | MD-2 | TWINS, then MENUS; CHROME's note° | 2 |
| 4 | MD-3b | CURSORS slice 2, then CONTRACTS | M2; DOC-KINDS + LIFECYCLE | 2 |
| 5 | MD-3c (Markdown's R1 is 0) | ENGINE-LANGUAGE (rest) | H5 with Export; M4's `table-api` reading° | 2 |
| 6 | CHROME + Compare | M3 Code Languages | M3 Spelling, then M4 | 2 |
| 7 | Library 1 (services, index) | Docling | Word | 2 |
| 8 | Library 2 (sidebar, start screen) | M5 Recovery and session | M6 Find, Show Definition | 2 |
| 9 | Library 3 (search, wiki links, new note) | M8 (Languages, defaults, config files) | DOCS°; VERSIONS if Q3 is yes | 1 |
| 10 | M8: `commands.rkt` in themed files | final live check | | 1 |

**Estimate.** Building sessions: 41 to 44 (wave 7: 11, wave 8: 5, wave 9: 25 to 28), about 45 with DOCS and VERSIONS.
Full sweeps: 18 to 20 with trains, against about 45 one per piece. Screen sessions: 3 to 4. Lead time: ten stages;
at one stage per half day when the lanes are kept full, **five to seven days of wall-clock**, set by the chain's
Opus pieces and not by the slot limit. The estimate is mine, from piece sizes; no stage has been timed, and
SEND-SURVEY may show M7 to be larger.

**What shortens it:** nothing on lanes 2 and 3; only the chain. (1) CHROME's design note is written at stage 3
from SEND-SURVEY, so stage 6 is build only. (2) If SEND-SURVEY shows Library's three pieces share no file, they
become lanes of one stage and the chain is eight.

## 5. Where this contradicts today's rows, for the lead to fold in

I edited no existing file (the task's "rows named below" named none). Proposed changes:

| Row or brief | Change |
|---|---|
| VIEW-API (§10 brief) | Split into A and B; item 5 (#407) moves to EXT-LOADER; add the edit slots and the inactive-pane hook to B; the 5% gate becomes KEYSTROKE-AB's A/A rule |
| MD-1 (§4) | Needs: VIEW-API-A, TEXT-API, MD-LIB, SERVICES, EXT-LOADER; merges in one train with VIEW-API-A; the loader question leaves |
| MD-3 (§4) | Three pieces; size from 1,042 lines of `md-engine-edit`, not 387; needs STYLE-WORDS and VIEW-API-B; gate by KEYSTROKE-AB |
| MD-2 (§4) | Needs ENGINE-LANGUAGE-lite and SERVICES' kind predicates |
| CURSORS (§4) | The Command-click and planner rules of §3.5; before MD-3c; `select-all-matches` in `buffer-api.rkt` |
| CONTRACTS (§4, and `lead-w7-order.md` row 7, "alone at the end") | After CURSORS and MD-3a (the last pieces adding bare names); it does not wait for wave 9, whose API pieces arrive contracted. Still alone in `api.rkt` while it runs |
| Wave 9 (§4) | TWINS as one session; DOC-KINDS with LIFECYCLE; groups M1 to M8; SEND-SURVEY first |
| §7 Risks | `view.rkt` is 1,492 lines; add hard parts 2, 5, 6 and the two CURSORS clashes |
| Rules (§4's head, `shared-rules`) | TRAIN; As-built notes in `docs/pieces/`; "a new shape merges with its first user" |
| `lead-w7-order.md` "Not different files: MD-2 and MD-3" | Agreed: the view read is TEXT-API's; MD-2 runs beside MD-3a only because `md-view`'s setters are commands by then (MD-3a's first commit, which MD-2 rebases on) |

## 6. Decisions for the owner

Short, and none blocks a stage: D2 is needed by CURSORS' brief (stage 2), D3 by M5 (stage 8).

| # | Question | Recommended |
|---|---|---|
| D1 (to tell, not to ask) | Several ready pieces are stacked and swept **together**, then merged in order. Each still passes a full sweep stacked on `main` before it merges, so this is inside "merge on a clean sweep"; the owner may say no | It is the same guarantee with under half the sweeps. Merging on a partial sweep is **not** proposed |
| D2 | Command-click already opens a link. For several carets: Command-click on a link opens it, anywhere else adds a caret, Command-drag adds a selection, as Word does on the Mac? | Yes |
| D3 | If the crash-recovery extension ever fails to load, the app shows a banner and keeps the recovered files for the next launch, rather than starting silently without recovery? | Yes |
| — | Questions 3 (Earlier Versions) and 8 (DOCS wording) are still open, unchanged | |

## 7. Not checked

No test, sweep, compile or timing was run for this document; the sweep times are from two logs of partial sweeps
(101 and 53 files) at unknown load. REGIONS' `view.rkt` was read only by search: at `520ccb6` the Command-click slot is a list
(`view.rkt:149, 1435-1437`) and `delete-planner` is still one slot (`:203`); other line numbers above are `main`'s. Whether `state-reconfigure` keeps the
undo history when a field is added was not read. Whether `raco exe` embeds an extension folder's sibling modules
without a path index each is assumed from how it embeds any dependency, and is EXT-LOADER's first check. The
recompile time a worktree pays after `api.rkt` or `command.rkt` changes was not measured. The session and stage
counts are estimates.
