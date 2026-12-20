# Feature moves: Session and file changes lane, as built (2026-12-19)

Branch `fp/session-and-file-changes`, cut from `fp/feature-moves-base` v2 (`7e17aa3`). Owner's decision: crash recovery stays
core; session restore, file-change watching and Compare are one ordinary extension, `session-and-file-changes`
(loads at priority 20; no `essential?`, no refusal, no banner). Old design (marks, banner, `essential?`) was built once and dropped.

## `session-and-file-changes`

- **Move command (rule 7):** `racket tools/move-feature.rkt --priority 20 session-and-file-changes session.rkt external-change.rkt compare.rkt ui/change-banner.rkt:ui/change-banner.rkt`
  (the tool's final old-path-check crashed on the string "/main.rkt" in `builtin-extensions.rkt:80`; GATE part 2 has it; the old-path
  grep was done by hand: nothing left but `tools/extension-map.rkt`'s row, fixed in the hand commit).
- **Cut commits, in order:**
  1. `STUB` (drop at restack once GATE part 2's is in the base): `hook.rkt` `launch-finished?` / `set-launch-finished!`, set by `app.rkt` after the first `launch-documents-opened` run.
  2. Step 1, the launch functions: `recovery.rkt` (core) adds `enable-autosave-recovery!` (`launch-enable`) and `recover-on-launch!`
     (`launch-documents-opened`), so core functions run first; `session.rkt` adds `enable-session-saving!` and
     `restore-session-on-launch!`, `external-change.rkt` adds `enable-external-change-detection!`. Every `enable-*` is all-or-nothing
     (`add-hooks-or-none!`, in `recovery.rkt`): a raise takes back what it added and is recorded by the launch runner in
     `failed-launch-handlers`. `restore-session-on-launch!` restores only while `(launch-finished?)` is unset; a re-run (reload, late load, F6)
     only sets `session-ready?`. `app.rkt` lost five direct calls (F3-launch-calls 14 to 9).
  3. Step 2, `recovery.rkt`: on a launch where a built-in failed to load or was left out (`failed-builtin-extensions`, `builtins-wanted`, read from `eval.rkt`;
     no cycle, layer lint passes), a backup whose Language cannot restore it (a payload backup with no restorer, an older one with no Language)
     is not offered and stays on disk, with one status line; a restore that raises keeps its file. On every other launch today's behaviour stands
     (fallback Language or plain text; a raising restore is moved aside). `ids` is set only after a restore succeeded.
  4. Step 3: `session.rkt` asks `find-setting 'library-folders` first (works with Library left out).
- **`main.rkt` and `load-order`:** generated; requires the four files; priority 20 (restore runs before Library's skip-start-screen).
- **Hand commit:** `tools/extension-map.rkt` (the row renamed to `session-and-file-changes`; `recovery.rkt` and `recovery-worker.rkt` are core lines, the `tests/` row gone;
  recovery-worker stays where it is), `tests/migration-test.rkt` (ratchets: F1 103, F3-requires 50, F3-launch-calls 9, F8-modules 142, F8-lines 24,578: crash recovery's
  two files are core, which is why F8 rose by 2 modules and about 650 lines against base v2; F2 7 unchanged; the launch-call list lost the five).
  `platform-lint-test` needs nothing: `recovery.rkt` did not move. Rule 6: 0 (no test required both by path and with the loader).

## Tests (exit codes)

`raco test tests/migration-test.rkt` with a temporary `RACKMAC_HOME`: exit 0, 10 tests, which includes F5 and F6 for this extension.
Sweep of 21 files, exit 0, "21 of 21 files passed": `session-launch-test` (new: all-or-nothing, a launch function that raises is recorded,
recover then restore, no second restore after launch-finished), `recovery-missing-restorer-test` (new, 5 checks: left out, every built-in loaded,
offered once the extension loads, a raising restore kept and moved aside, closing the leftover tab keeps the file), `session-no-library-test` (new),
`session-test`, `external-change-test`, `compare-test`, `change-banner-test`, `bar-slot-test`, `recovery-test`, `recovery-engine-test`,
`crash-test`, `workflow-test`, `ext-loader-test`, `launch-extensions-test`, `layer-lint-test`, `platform-lint-test`, `api-contract-lint-test`,
`command-prompt-lint-test`, `find-row-test`, `table-grid-test`, `text-engine-plain-text-test`. Every run used a temporary `RACKMAC_HOME`;
`ls -lT ~/.config/rackmac` was unchanged before and after.

## Owed (screen busy; lead batches them)

- Bundle smoke with the extension loaded, and with `RACKMAC_BUILTINS=-session-and-file-changes`.
- Live check: a crash, then relaunch, offers the document back in `Rackmac.app`; a `.docx` backup with Word left out is kept, then offered once Word loads;
  the last session's tabs and cursors come back at launch (and not a second time after Reload Extensions); a file changed behind an open document shows
  the banner above it, with its buttons; Compare with Disk works.

## Not covered

No test drives the real `launch-finished?` (the stub's, until GATE's replaces it). Order recover, restore, skip-start-screen is pinned only for recover before restore.
