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
  found after `refresh-pollen-languages!` unloads `pollen-ext`. It fails alone too (deterministic), so it is not
  load. Not caused by this lane; not chased. Likely the loader's `unload-extension!` changes in GATE part 1
  (`lang-pollen.rkt:143` unloads an extension object it made itself), but unconfirmed.
- `migration-test.rkt` does not exist on this base: the F8 line for the new core module waits for the restack.

## 1. The `dirty->regions` cut (in progress)

- New core module `rackmac/text-engine/dirty-regions.rkt` (pure): `dirty->regions`, with its own `merge-ranges`
  (the two copies in `code/colors.rkt:98` and `spell-marks.rkt:95` stay where they are, each used by its own field).
- `code/colors.rkt:27` requires it in place of `(only-in "../text-engine/spell-marks.rkt" dirty->regions)`: Code
  requires nothing of Spelling.
- **Held:** `spell-marks.rkt` keeps its own `dirty->regions` until ENGINE-CUT releases the file; then it requires
  the core module, drops its copy and its provide; `spell-engine.rkt:105` (also held) and `text-engine-spell-test`
  take it from the core module.
- Tests so far (colors switch only): `code-engine-test`, `run-code-only-test`, `lang-scribble-test`,
  `text-engine-spell-test`, `spell-test`, the layer, API and platform lints pass; `lang-pollen-test` as on the base.
- F8 line (`migration-test`, at the restack): `text-engine/dirty-regions.rkt`.
- Keystroke A/B: after the whole step, both trees at the same moment.
