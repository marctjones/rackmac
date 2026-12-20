# Feature moves · Writing tools lane (as built so far)

Early cuts on `fp/early-cuts-base` `d12f671` (main `ca39c38` + GATE part 1 `9bf7e54` + ENGINE-CUT commit 3 `b2a4c8b`).
Branch `claude/writing-tools-early-cuts-45bc73`. Cut commits only (rule 7, by hand, files where they sit); the moves
come after the restack onto `fp/feature-moves-base`.

## Step 0: what already fails on the base

`racket tools/sweep.rkt --jobs 3` over 24 files: steps 1–3's tests (`code-engine-test`, `text-engine-spell-test`,
`spell-test`, `run-code-only-test`, `lang-pollen-test`, `lang-scribble-test`, `find-highlight-test`,
`find-replace-docling-test`, `find-row-test`, `lib-search-test`, `saved-searches-test`, `search-test`,
`structure-at-search-test`, `text-engine-find-marks-test`, `bar-slot-test`, `status-bar-test`,
`read-only-status-test`, `platform-lint-test`, `ext-loader-test`), the lints (`layer-lint-test`,
`api-contract-lint-test`, `command-prompt-lint-test`, `textpct-lint-test`) and `repeat-test`. Load ~27.

- **22 of 24 pass.**
- `repeat-test`: "the recorder costs under 1 µs a command" (1.9 µs under load). Known; not chased.
- **`lang-pollen-test.rkt:162`** ("present: taking Pollen away again removes the Language"): `pollen-mode` is still
  found after `refresh-pollen-languages!` unloads `pollen-ext`. Deterministic (fails alone). **Known base failure,
  not this lane's:** the lead confirmed it passes on main `ca39c38` and fails on GATE `9bf7e54` (likely `owner.rkt`'s
  unload becoming one-shot when `lang-pollen.rkt` re-uses its extension object); GATE part 2 fixes it.
- `migration-test.rkt` does not exist on this base: the F8 line for the new core module waits for the restack.

## 1. The `dirty->regions` cut — done, `3e30b26` + follow-up `f5cee23`

- New core module `rackmac/text-engine/dirty-regions.rkt` (pure): `dirty->regions`, with its own `merge-ranges`
  (the copies in `code/colors.rkt:98` and `spell-marks.rkt:95` stay, each used by its own field).
- `3e30b26`: `code/colors.rkt:27` requires it in place of `(only-in "../text-engine/spell-marks.rkt" dirty->regions)`.
  Code requires nothing of Spelling, so leaving Spelling out leaves code colored (F5).
- `f5cee23` (after the lead's go on the four files; a follow-up, not an amend, so `ac84309` stays stable):
  `spell-marks.rkt` drops its copy and its provide; `spell-engine.rkt` and `tests/text-engine-spell-test.rkt`
  require the core module. **`spell-marks.rkt`'s own `(register-style-source! 'spelling 'none #:kinds '(mark))`
  stays in it** (ENGINE-CUT's warning: moving it to the entry module sends a 5 MB code keystroke to ~170 ms); the same
  holds for `find-marks.rkt` at the moves.
- Side effect: `lang-code-engine.rkt` no longer loads `spell-marks.rkt` at all (it came in only through
  `code/colors.rkt`). `run-code-only-test` and `code-engine-test` show nothing changed.
- Tests: `code-engine-test`, `text-engine-spell-test`, `spell-test`, `run-code-only-test`, `lang-scribble-test`,
  `find-highlight-test`, `text-engine-find-marks-test`, `bar-slot-test`, `status-bar-test`, `ext-loader-test` and
  the platform, layer, API, command-prompt and text% lints. `lang-pollen-test` fails as on the base.
  `code-engine-test`'s 5 MB check fails as on the base: paired with a `d12f671` tree, both fail every round (3), with
  medians while coloring base 16/17/22 ms, branch 14/15/21 ms; once colored base 26/22/22, branch 23/21/26. No
  move toward 170 ms.
- **Keystroke A/B** (`tools/keystroke-ab.rkt`, A = `d12f671` tree, B = this branch at `f5cee23`): plain 9 rounds
  B 5.707 ms, A' 5.716, B − A 0.033 (spread 0.113): no slower. Formatted 9 rounds B − A 0.243 (spread 0.244), on the
  edge, so rerun with 15 rounds: B 13.6, A' 13.8, B − A −0.246 (spread 0.277): no slower. Load 28–47 throughout.
- F8 line (`migration-test`, at the restack): `text-engine/dirty-regions.rkt`.

## 2. Find's cut — empty (confirmed after the release; no commit)

Outside Find's own three files, the only require into Find is `app.rkt:21` (`ui/find-bar.rkt`), which the move tool
deletes. The core names Find only by symbol (`context-defaults.rkt:9` `'find`, the toolbar). `search.rkt` and
`list-search.rkt` stay core. `find-highlight.rkt` requires `find-marks.rkt`. Hand fixes at the move: `tools/`
`structure-bench.rkt:13`, `keystroke-ab-worker.rkt:63`, `window-render.rkt:38`.

**Rule-6 scan for Find and Spelling (this base):** 24 tests require a Find or Spelling file by path. Four also name
`unload-extension!` (`bar-slot-test`, `context-menu-test`, `text-engine-spell-test`, `toolbar-test`), but only on
extension objects they make themselves; none calls the loader (`load-extension!`, `load-init!`, `load-builtin…`).
So neither move has a rule-6 case yet. Rerun on the restacked base.

## Plan for steps 2–3 (written while the four files are held; no edits yet)

**Who requires Find and Spelling on this base** (real requires, comments left out; outside the features' own files):
`app.rkt:21` (`ui/find-bar.rkt`), `app.rkt:31` (`spell.rkt`), `code/colors.rkt:27` (cut in step 1), and in `tools/`:
`structure-bench.rkt:13` (`find-marks`, `spell-marks`), `keystroke-ab-worker.rkt:63` (`find-highlight`,
`spell-engine` by path string) and **`window-render.rkt:38` (`ui/find-bar.rkt`), not on the prompt's hand-fix
list**: fix it by hand at Find's move with the other two. `library/search-ui.rkt` no longer requires
`ui/find-bar.rkt` (SHELL-CUT's `list-search.rkt`). Every mention in `document.rkt`, `layout.rkt`, `mark-style.rkt`,
`style-sources.rkt`, `ext-marks.rkt`, `lang-markdown-engine.rkt`, `lang-code-engine.rkt`, `commands.rkt` and
`list-search.rkt` is a comment.

### 2. Find's cut
- Nothing left to cut from the core: `app.rkt:21` goes with the move (the tool deletes `app.rkt`'s lines), `search.rkt`
  and `list-search.rkt` stay core, the match marks are a registered kind. `find-highlight.rkt` already requires
  `find-marks.rkt`; `ui/find-bar.rkt` requires `find-highlight.rkt`, so the generated `main.rkt` reaches all three.
- So step 2 is likely an empty cut: no commit, or only this note. Confirm once the files are released (that ENGINE-CUT
  left nothing new in them), then tell the lead.
- At the move (later): `tools/structure-bench.rkt:13` Find line, `keystroke-ab-worker.rkt:63` Find path,
  `window-render.rkt:38`; F8 line for `search.rkt`; F5 (no Base module requires Find; ⌘F does nothing) and F6 checks.

### 3. Spelling's cut — done, `ac84309` (before step 1's remainder, by the lead's word)
- As built: `(add-hook! 'launch-enable enable-spell-checking!)` at `spell.rkt`'s top level, below the definition;
  `app.rkt`'s direct call deleted; `spell.rkt`'s header says where it is turned on. No held file touched.
- Tests: `spell-test`, `text-engine-spell-test`, `ext-loader-test` (confirmed unaffected), `platform-lint-test`,
  `status-bar-test`, the layer, API, command-prompt and text% lints pass. `code-engine-test`'s 5 MB timing check
  failed at load 52–58; its static closure has neither `spell.rkt` nor `app.rkt`. Paired A/B against the base
  (`d12f671` tree, both at the same moment, 3 rounds, load 27–47): **both trees fail it every round**; once colored,
  keystroke median base 25/21/26 ms, branch 22/23/23 ms. Load, not this lane.
- Restack: `app.rkt`'s `enable-clipboard-history!` line (GATE part 2's proof move deletes it) sits beside the deleted
  line: keep both deletions.

Plan as written before the cut:
- `spell.rkt`: `(add-hook! 'launch-enable enable-spell-checking!)` at module top level, below the definition (it
  already requires `hook.rkt`). Delete `app.rkt:81`'s direct call. `spell.rkt` is not one of the four held files;
  `spell-engine.rkt` and `spell-marks.rkt` are touched only by step 1's remainder.
- **Order change, checked:** `run-hook 'launch-enable` is `app.rkt:74`, so spell checking now starts before
  `enable-recent-tracking!` … `enable-clipboard-history!` instead of after them. `enable-spell-checking!` only sets
  `current-spell-checker` and resets the engine's spelling for open notes (none yet). No order dependence found. It
  does not depend on GATE part 2's load-order sorting or timing: as a no-extension entry it runs first, in the order added.
- **`ext-loader-test`, checked before the cut: expected no effect.** The test's `app.rkt` load (`:102`) is in a fresh
  `make-base-empty-namespace` (only `racket/gui/base` attached), so the handler goes onto that namespace's own
  `hook.rkt` instance. After the whole test runs, `spell.rkt` is not declared in the test's namespace, so `:193`'s
  `(run-hook 'launch-enable)` cannot reach it. Rerun `ext-loader-test` after the cut to confirm.
- Tests: `spell-test`, `text-engine-spell-test`, `platform-lint-test`, `ext-loader-test`, the lints. Live-check list:
  a misspelled word is underlined in the app (the handler is now the only thing that turns on the system checker).
