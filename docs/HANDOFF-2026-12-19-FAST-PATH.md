# Fast path hand-off (2026-12-19, end of day)

The fast path moves every feature out of the core into `rackmac/ext/`, with no backwards compatibility. It stopped
for the day on the owner's word, with every session at a stable point. This page says where everything is and what
comes next. Read with `docs/FAST-PATH-PLAN-2026-12-19.md` (its "Current state" section first) and
`docs/FAST-PATH-DECISIONS-2026-12-19.md` §7–§10, which override the plan body where they differ.

Session notes, hand-over files and prompts for every lane are in the owner's side-session notes folders
(`local_df37695d-…` and `local_6a4097a2-…`): `coordinator-2-handover.md` and `lead-fp2-handover.md` first.

## Decisions made today

- **The core/extension rule.** The core is what every document needs whatever its format, plus what must still
  work with every extension left out: open the window, show and type text, undo, save, keep a crash backup, quit,
  load extensions. Anything that knows one file format, or can be switched off and leave a working editor, is an
  extension. Parsers are libraries their format's extension owns; no core module may require one (check F9), and no
  core module may name a feature's mode, setting, hook or command (check F10).
- **Formats are extensions:** Markdown, Word and Docling leave the core, parsers included.
- **Crash recovery is core** (decision B revised). Session restore, file-change watching, the change banner and
  Compare are one ordinary extension, `session-and-file-changes`.
- Plain sentence-case names. Stages: Core cut, Feature moves, Closing. Lanes: Writing tools, Library, Document kinds,
  Session and file changes, Base.
- Up to five working building sessions at once.
- F8's core size is a down-only ratchet; the final target is set after Markdown and Docling/Word leave the core.
- Extensions depend on each other only through the other's `api.rkt`; there are no optional requires ("use it if
  present" is a hook, a Language setting or a small bridge extension). Design notes: the Fable extension-model review.

## Where the code is

**On `main`:** Core cut's SHELL-CUT, GATE part 2 up to `1a937f1` and ENGINE-CUT part 1 (`a90d93a`).

**Final train** `fp/train-2026-12-19`: see "Merge" below for whether it reached `main`. It holds base v3 (GATE part 2
to `c042da2` plus `ce94b15`, the guard that refuses the real home folder in smokes and tests), Library `d94c3e3`
(Publishing and Export moved), Writing tools `16f3fdc` (Find's cut), Session and file changes `1c78c7a` (all five
steps) and ENGINE-CUT part 2 `7fb2d06` (commit 6 and most of 5).

**Left out of the train, on their branches:**

| Branch | Lane | Tip | State and next step |
|---|---|---|---|
| `claude/writing-tools-early-cuts-45bc73` | Writing tools | `5d3fcc9` | Find's move WIP. Next: finish Find, then Spelling; Code languages after the three-extension test; Markdown after Markdown out-of-core part 2. |
| `claude/doc-kinds-2-af98ea` | Document kinds | `83a772f` | Docling registry and Word parser cuts done, moves not yet. Next: Docling's move (lead's go), then Word's. |
| `claude/base-cuts-157ec4` | Base | `59ddd72` | Cuts 1–2 done (rerun after rebase); 2b (`saving.rkt`) WIP, does not compile. Next: fix its requires, then 2c/2d (the chrome's literal command names). |

## Next, in order

1. If the train is not on `main`: run `raco test tests/migration-test.rkt`, the full sweep and
   `racket tools/build-mac-app.rkt --smoke` on `fp/train-2026-12-19`, then merge it.
2. GATE part 3: verify and finish the real-home guard (`ce94b15`), the three-extension dependency test (before
   Library's or Code languages' moves) and the submodule-gap ruling. Prompt: `GATE-3-prompt.md`.
3. Restack the lanes on the new base and resume them, one per slot, from their hand-over notes.
4. Markdown out-of-core (two parts), once ENGINE-CUT part 2's commit 5 is finished. Prompt:
   `markdown-out-of-core-prompt.md` (cleared by the reviewer).
5. GUI checks owed (the screen was held by another project all afternoon): Core cut live check and launch-time
   A/B; bundle smokes for Publishing, Tables, the ffi proof, Session and file changes (loaded and left out), Writing
   tools. Every run with a fresh `RACKMAC_HOME`.
6. Closing: Base and close, the live check, the docs rewrite (`docs-rewrite-draft.md`).
7. Hardening, in the order of decisions §10.

## Rules learned today

- A test is green only on its own exit code (with `pipefail`); summary lines and `tail` output don't count.
- Never run the app, a smoke or a GUI test against the real `~/.config/rackmac`: use a fresh `RACKMAC_HOME` and
  compare a listing of the folder before and after. (Two smokes wrote to it today; repaired.)
- Before removing a worktree, check that no session's worktree is that folder: the app reuses worktree folders.
- Only the lead and the coordinator give a session work. Sessions report after each commit and re-read the plan's
  "Current state" and their prompt before each step.

## Merge

**Not merged.** The final train `fp/train-2026-12-19` (tip `b7cd0da`) is unverified: the lead's sweep was stopped
from outside about 70 files in, and the coordinator's own verification run was cut off when the machine restarted.
Known about the train: full compile exit 0; `raco test tests/migration-test.rkt` exit 1 at `28f7591` only because
ENGINE-CUT part 2's counts weren't recorded (F2 1, F3-requires 40, F8-lines 24,778); `b7cd0da` records them and has
not been run; `~/.config/rackmac` was unchanged. Next step 1 above verifies it. Run nothing heavy while the excise
project's performance benchmarks hold the machine (`~/.claude/screen-owner`).

**Open before merging:** ENGINE-CUT part 2 reports `repeat-test`'s command-recorder cost higher on its branch than on
`main` in 5 of 6 side-by-side rounds. The test fails its 1 µs budget on `main` too, under load, but 5 of 6 suggests a
real, small regression. Run the A/B on a quiet machine and decide before or right after the merge.

**Branches.** Deleted (merge commits only, nothing else): `fp/doc-kinds-provisional-base`, `fp/early-cuts-base`,
`fp/safety-early-base`, `claude/doc-kinds-early-cuts-851781`, `fp/base-cuts`, `fp/core-cut-trial`. Kept but
superseded, to delete once the rebased lanes are verified: `fp/doc-kinds-early-cuts`, `fp/doc-kinds-restack`,
`fp/doc-kinds-v2` (pre-rebase copies of Document kinds' work) and `claude/safety-lane` (the old safety design,
replaced by decision B revised).
