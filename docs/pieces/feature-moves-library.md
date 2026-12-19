# Feature moves · Library lane: As-built (early cuts; 2026-12-19)

Branch `claude/library-early-cuts-b0672f`, cut from `fp/early-cuts-base` at `d12f671` (main `ca39c38` with
SHELL-CUT, GATE part 1 `9bf7e54`, ENGINE-CUT commit 3 `b2a4c8b`). The move tool (GATE part 2, step 8) did not
exist yet, so this branch holds only rule 7's **cut commits** (hand-written, files where they sit) for Export,
Publishing and Library part 1. It is restacked onto `fp/feature-moves-base` later.

## Step 0: what already failed on the base

The named tests on `d12f671` before any cut: `racket tools/sweep.rkt --jobs 3`, 70 files: every test that
requires a lane file (the lane prompt's grep), every test that names Quick Open, `smoke-test`, `tags-ext-test`,
`matters-test`, `extension-api-test`, `settings-provenance-test` and the lints (`layer-lint`, `api-contract-lint`,
`command-prompt-lint`, `platform-lint`). `migration-test` is not on this base (GATE part 2's). **67 of 70 passed.**
Three failed on the base; a cut is judged by "the same failures, same messages":

- `smoke-test` :53 and :71: expected strings stale against GATE part 1. The builtins line now prints
  `matters (6 registered)`, not `matters.rkt (…)`, and a broken init reads `init failed: …`, not `init.rkt
  failed`. GATE's file, not fixed here. A failed check ends its test-case, so on this base `smoke-test` gives
  **no pandoc coverage**: `smoke-registry-test` carries step 1.
- `lang-pollen-test` :162 ("present: taking Pollen away again removes the Language"): steady (in the sweep and
  twice alone), not timing. Counted against Publishing; not debugged.
- `code-engine-test` :476: timing (median 20.0 ms against a 20 ms budget, load about 30). A/B rule.

## 1. Export's cut, part 1: the smoke-check registry (`<step-1 hash>`)

- **New core module `rackmac/smoke-registry.rkt`** (Pure, owner undo): `register-smoke-check! name thunk`,
  `smoke-check-names`, `smoke-check-registered?`, `run-registered-smoke-checks`. A thunk returns `(list ok?
  detail)`; a run gives `(list name ok? detail)`, as `smoke.rkt` prints its checks. A check that raises or
  answers wrongly fails with a reason. Registering a name again replaces it in place. Pure by its header, so it
  needs no `tools/layers.rkt` entry; not on the private list.
  **For `migration-test`'s F8 list (core modules added by the fast path): `rackmac/smoke-registry.rkt`.**
- **`pandoc.rkt` joins it** with `"pandoc"`: the same ok rule (found, by absolute path) and the same detail
  strings as `smoke.rkt`'s `check-pandoc`, so the switch below changes no output.
- `smoke.rkt` is unchanged (GATE part 2 edits it now) and still requires `pandoc.rkt` and runs its own
  `check-pandoc`. `office.rkt:8` keeps `library/wiki.rkt` until step 3.
- Export's inbound edges on this base: `app.rkt` (`office.rkt`, `pdf-export.rkt`, deleted by the tool) and
  `smoke.rkt` (`pandoc.rkt`, below). No other module requires an Export file.
- Test: `tests/smoke-registry-test.rkt` (pandoc registered and answering as the smoke does; an extension's check
  goes on unload; a raising or wrong check fails with a reason; a name registered twice is replaced).

**Later, in Export's move (after restacking onto a base with GATE part 2), not done here:**
`smoke.rkt` stops requiring `pandoc.rkt` (its require line `:12`, `check-pandoc` `:147ff`) and runs
`run-registered-smoke-checks` after its own checks instead. The **default smoke (no built-in left out) fails when
`(smoke-check-registered? "pandoc")` is false**, so a bundle where Export did not load cannot pass with one line
fewer; with `export` (or `library`, which Export depends on) left out on purpose by `RACKMAC_BUILTINS`, the missing
line is expected. From then on the loader loads `pandoc.rkt` as part of `ext/export`, so `app.rkt` needs no line.
`smoke-test`'s pandoc cases then need the loader (rule 6: `smoke-test` is "loader only").

## 2. Publishing's cut: nothing left to cut

Only `app.rkt` requires a Publishing module (`:42, :49-51`; the tool deletes those lines). Publishing's own
requires that leave the feature: `scribble-preview.rkt` → `library/folders.rkt` (step 3 repoints it to
`library/api.rkt`), and `lang-pollen.rkt` → `code/colorers.rkt`, `lang-code-engine.rkt`, `lang-scribble.rkt` →
`code/colorers.rkt` (the Writing tools lane's `code-languages` cut repoints those). No launch calls. No commit.
Base failure carried by this feature: `lang-pollen-test` :162 (step 0).
