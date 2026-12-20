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

## 4. Spelling's Markdown mask cut — done, `e80d41b` on `main` (branch commit `543fcbb`; Writing tools 2, 2026-12-20)

Spelling requires nothing of Markdown. The mask code (`skip-roles`, the style-runs blanking) left `spell-checker.rkt`
for a new Markdown module, `md-spell-mask.rkt`, which Markdown's Language names as its `spell-mask` local
(`lang-markdown-engine.rkt`, two added lines: the require and the local). `spell-engine.rkt` reads
`(mode-local mode 'spell-mask #f)` on the GUI thread and no longer requires `md-doc.rkt` or `rackmac-markdown/`;
`spell-checker.rkt`'s `markdown-lib.rkt` require is deleted, not repointed (lead fp3 and the coordinator, over the
restart brief's repoint). The local: tab and text length in, `#f` or a mask out; the mask takes text and its start
and gives the ranges to leave unchecked (a plain contract, so Markdown's move carries it unchanged).
`md-spell-mask.rkt` is in Markdown's map row (one added line), so F1 rose by one until Markdown's move.

## 5. `find` moved — `5946a40` (generated) + `255b7d3` (hand), on `main` `9fa4014`

- **Command:** `racket tools/move-feature.rkt --priority 40 find find-highlight.rkt text-engine/find-marks.rkt ui/find-bar.rkt`
  (exit 0; 3 files to `ext/find/`, 29 files rewritten, `app.rkt`'s line deleted, `main.rkt` written at priority 40).
- **Hand commit:** `tools/keystroke-ab-worker.rkt` looks a moved module up at its old and new path (`tree-module`;
  neither is an error) and prints the path it loaded; `command-prompt-lint-test`'s entry names `ext/find/find-bar.rkt`.
- **Cut edges:** none left (Find's cut was empty: §2). No core module requires Find after `app.rkt`'s line went.
- **Rule 6:** none. The four tests that name Find's files (bar-slot, context-menu, toolbar, text-engine-spell) use
  `owner.rkt`'s `make-extension`, not the loader.
- **Ratchets (measured):** F1 72 → 69, F3-requires 34 → 33, F8-lines 22115 → 22114. F5/F6 pass in `migration-test`.
- **Tests:** 35 `raco test` runs, all exit 0 (Find's tests, every test the tool rewrote, the lints, `ext-loader`,
  `status-bar`, `migration`).

## 6. `spelling` moved — `5466fd5` (generated) + `2149290` (hand), on Find's

- **Command:** `racket tools/move-feature.rkt --priority 40 spelling spell-checker.rkt spell-engine.rkt spell-mac.rkt spell.rkt text-engine/spell-marks.rkt text-engine/spell-worker.rkt`
  (exit 0; 6 files to `ext/spelling/`, 11 files rewritten, `app.rkt`'s line deleted, `main.rkt` at priority 40).
- **Hand commit:** `spell-mac.rkt` out of `ext/spelling/main.rkt` (`spell.rkt` lazy-requires it on macOS only; nothing
  loads it statically, so Windows and Linux never load AppKit); `platform-lint-test` `:30`, `:99` and the A/B worker's
  `spell-engine.rkt` entry by hand.
- **The "spelling" smoke check** (`spell.rkt`, through `smoke-registry.rkt`; lead fp3's ruling). On macOS it fails
  unless the system checker flags the made-up word "zqxva" and, once `launch-enable` has run, unless the system checker
  is the current one. In `Rackmac.app` main runs `launch-enable` before the smoke, so this proves the lazy
  `spell-mac.rkt` load end to end. "teh" is not used: this machine's NSSpellChecker flags neither "teh" nor "speling".
  With no launch point (`tests/smoke-test.rkt`) the line says the checker was not made current instead of failing.
  Elsewhere it passes and names the checker, or says "no checker: no word is marked". Probe of four states: no launch
  ok, after `launch-enable` ok, launch passed with the checker reset FAIL, checker back ok.
- **Open:** a spell checker for Windows and Linux. Today only macOS has one; elsewhere no word is marked.
- **Launch:** `enable-spell-checking!` is on `launch-enable` (§3), so F6 runs it with the extension current.
- **Ratchets (measured):** F1 69 → 63, F3-requires 33 → 32, F8-lines 22114 → 22113. F2 1, F8-modules 137, F9 23,
  F10 42, rule-6 0 unchanged.
- **Tests:** all `raco test` exit 0, including `smoke-test` (it failed on the first form of the check, which required a
  current checker with no launch point), `smoke-registry`, `spell`, `text-engine-spell`, `platform-lint`,
  `migration`, and every test the tool rewrote. `~/.config/rackmac` unchanged throughout.

### Keystroke A/B after both moves (under the sweep lock, 2026-12-20)

`tools/keystroke-ab.rkt --rounds 10`, A = `main` `9fa4014` (a detached tree), B = `2149290`. Each tree, run once
alone, loaded the same two modules at its own path: A `rackmac/find-highlight.rkt`, `rackmac/spell-engine.rkt`;
B `rackmac/ext/find/find-highlight.rkt`, `rackmac/ext/spelling/spell-engine.rkt`.

| Mode | A (ms) | B (ms) | B − A | Spread used | Rounds B slower than both A's | Verdict |
|---|---|---|---|---|---|---|
| plain, run 1 | 1.627 | 1.693 | +0.066 | 0.033 | 6 of 10 | tool: slower |
| plain, run 2 | 1.696 | 1.687 | −0.009 | 0.034 | 6 of 10 | no slower |
| formatted | 4.525 | 4.574 | +0.049 | 0.091 | 3 of 10 | no slower |

By the lead's rule (real only if B leads in 8 of 10 rounds and by more than 0.2 µs) neither mode shows a slowdown.
Plain run 1's slow rounds were 4–7, while the load average rose; run 2, at a higher load, had B 9 µs faster.

### For the live check
- A misspelled word is underlined in `Rackmac.app` (Spelling's lazy load; the smoke's "spelling" line covers it).
- Command-F opens the find bar below the document; matches are highlighted; Escape closes it.

## 7. Code languages — cut `3fdd323`, moved `7dfd659` (generated) + `1b41957` (hand), for train f, on `main` `fd4bebd`

First made on `9fa4014` (`3e6eb35`, `8713247`, `c49f621`). It was rebased onto train e's `main`, and the generated move was run again with the same command and gave the same output.

**Cut (`3fdd323`).**
- The door is `rackmac/code-languages-api.rkt`. It re-exports `register-code-colorer!`, `lexer-colorer`, `whole-text-colorer` and `token-type-key` with the contracts `rackmac/api` gave them.
- It sits outside `code/` because the layer lint refuses a `code/` (formats) module that requires `lang-code-engine.rkt` (features).
- `rackmac/api.rkt` dropped the colorer, which closes F2's last edge (1 → 0). On `fd4bebd`, F8-lines went 22073 → 22046 (−27).
- `racket-mode`'s `define-mode` moved from `modes.rkt` to `lang-code-engine.rkt`. F10 went 42 → 41 after `modes.rkt` stopped naming prog-mode.
- Publishing's two Languages require the door. F1 went 30 → 31 for the door; the lead said yes, and it falls in the move.

**Move.**
- The command: `racket tools/move-feature.rkt --priority 30 code-languages code/colorers.rkt code/colors.rkt code/worker.rkt highlight.rkt lang-code-engine.rkt code-languages-api.rkt:api.rkt`. The door becomes `rackmac/ext/code-languages/api`.

**The hand commit.**
- **F6:** Publishing → Code languages is the first dependency between two built-ins. It passes under Library's `owners-of` (train e), unchanged. The F6 change in this commit's first version was dropped at the rebase.
- **Rule 6:** `lang-test` and `settings-provenance-test` lost their static require of the engine, since `load-init!` loads it.
- **The split:** `code-engine-test`'s four extension cases (#584) are now `tests/code-language-extensions-test.rkt`. That file uses the loader only and reads the colors through `extension-ref`, and `ext/code-languages/main.rkt` provides those readers. An extension gets the door from the loaded instance, so the static instance never saw its colorer.
- **Docs:** README's "Coloring a code Language" now says to require `rackmac/ext/code-languages/api` beside `rackmac/api`. Its public-API list names a built-in's `api.rkt`, and the docs example requires the door. Of the other `docs/` mentions, `PLAN-2026-12-13` rows and `FEATURE-INVENTORY` are dated records and were left alone.
- **Ratchets,** from a real run after a whole-tree make:
  - F1 31 → 25 (the five modules and the door)
  - F3-requires 19 → 18 (`app.rkt`'s `lang-code-engine.rkt`)
  - F8-lines 22046 → 22045 (that require's line)
  - rule-6 is 0, now counting `tools/` too

**Tests,** on `fd4bebd`. `raco test` exits 0 for all 73: every test that names a Code languages module, Spelling or the loader (`eval.rkt`, `with-builtin-extensions`), and the layer, API-contract, platform and command-prompt lints, smoke, ext-loader, menu-kinds and vocab. The home listing was unchanged.

**Known false positive (fix at Closing).** Rule 6's scan in `migration-test` reads `(require ...)` forms as text, so it also matches string literals. A test that writes an extension requiring the door is counted as a static require. `code-language-extensions-test` builds the door name as a separate string to get past it; the lead accepts this for now.

**At the rebase onto train e (done).** Library's F6 and `owners-of` are kept. Its assertion holds for Publishing: after the target unloads, its owners stay loaded with their command counts unchanged.

**For the release notes.** A person's extension that colored a code Language through `rackmac/api` must now also require `rackmac/ext/code-languages/api`.

**For the live check.**
- A `.rkt` file opens colored.
- A Scribble or Pollen file opens colored: Publishing loads after Code languages.
