# ENGINE-CUT: as built (2026-12-19)

Piece of `docs/FAST-PATH-PLAN-2026-12-19.md` (stage 1). Branch `claude/stage1-engine-cut-cc0006`, cut from `main`
`d3b82be`. The engine and the root Language name no feature; Markdown registers everything through registries from
where its files sit. No file moved into `ext/`; nothing a person sees changes.

Test runs: `racket tools/sweep.rkt --jobs 3 --log …` over the files each commit can affect (`sweep --affected --list`
of the changed sources) plus every test naming Markdown (124) and the five lints. A LOG result counts as a failure;
there were none.

## Commit 1: the stack (`1db3e75`, `06cea93`, `bc869f5`)

VIEW-API-A `e885d15`, STYLE-WORDS `4324938`, ENGINE-LANGUAGE-lite `eaa02cc` merged in that order. Only `README.md`
conflicted (main's `text-api`/`services-api` sections and VIEW-API-A's "Drawing inside a note": both kept). 130 files
pass (`status-bar-test` stalled once under `--jobs 3` at load 14, 7 s alone).

## Commit 2: the restorer registry; `lang-engines.rkt` gone (`8dd5a8b`)

- **`rackmac/backup-restorers.rkt`** (new, Pure): `register-backup-restorer!` (records its owner undo; text-mode's is
  never removed), `unregister-backup-restorer!`, `backup-restorer-ref`, `backup-restorer-registered?`. `recovery.rkt`
  keeps `restorer-for` and reads the registry; it no longer provides the registry's names. Recovery becomes lane D's
  `safety` and reads this module.
- **The undo moved into the core registrations:** `register-engine-language!` (`lang-plain-text.rkt`) and
  `register-tab-engine!` (`editor.rkt`, which puts back the entry it replaced) record their own undo. lite's
  `services-api` wrappers are gone: `services-api.rkt` is as on `main`. Its test changed by one line, a Markdown
  require. lite's test is now `tests/engine-language-registry-test.rkt`.
- **`editor.rkt`** lazily loads `lang-plain-text.rkt` only, under `(parameterize ([current-extension #f]))`, so a first
  tab made while an extension loads does not record the root Language's registrations as that extension's.
- **`lang-plain-text.rkt`** requires no feature: `set-all-buffers!` (Markdown's inline field) is handed over by
  `lang-markdown-engine.rkt`.
- **Tests that lost a Language:** the 18 that required `lang-engines.rkt`, and 28 more found as the tests whose
  compiled closure includes `editor.rkt` but not `lang-markdown-engine.rkt` or `lang-code-engine.rkt` (152
  candidates run). Each got one explicit require of the Language it uses.

## Commit 3: Find's and Spelling's marks are registered mark kinds (`b2a4c8b`)

- **`mark-style.rkt`:** `register-mark-kind! name #:style #:current? #:print? #:ranges #:set-effect` (owner undo).
  `spec->mark-style`, `current-mark-spec?` and `printed-mark-spec?` read it. `find-marks.rkt` registers `'match`
  (a `match` wash, drawn as current when the selection is exactly on it, not printed, with its ranges and
  set-effect); `spell-marks.rkt` registers `'spelling` (a wavy `error` underline, not printed).
- **`view.rkt`:** no `spell-marks` require and no re-export of `spell-marks-extension`. The current match and Print's
  filter ask the registry.
- **`document.rkt`:** `set-kind-marks! name ranges` and `kind-mark-ranges name` replace `set-find-marks!` and
  `find-mark-ranges`. `end-group-now!`'s Find-only carry (`group-marks?`) is now `group-mark-kinds`: the same logic
  for every kind set inside a group. It requires neither `find-marks` nor `spell-marks`.
- **`text-engine/style-sources.rkt`** (new, pure): the change notifier and the text-style sources, split out of
  `view-kinds.rkt` (which re-exports them). This was needed because `lang-code-engine.rkt` loads `spell-marks.rkt`
  without `spell-engine.rkt`: with the marks-only registration (`'none #:kinds '(mark)`) in the features' entry
  modules, a keystroke in a 5 MB code file rose to about 170 ms (`code-engine-test`). Each field module now registers
  its own; `layout.rkt` names neither.
- **Who loads what the cut orphans:** `find-highlight.rkt` (Find's entry) requires `find-marks.rkt`;
  `spell-engine.rkt` already required `spell-marks.rkt`.
- `tools/keystroke-ab-worker.rkt` loads `find-highlight.rkt` and `spell-engine.rkt` when the tree has them, so both
  trees' states carry the same fields.
- **Keystroke A/B against `main` `d3b82be`** (300 KB note): plain, 9 rounds: B−A 0.031 ms, spread 0.176: no slower.
  Formatted, 15 rounds (load 12→7): B 4.771, A' 4.917, B−A 0.075, spread 0.319: no slower. (A first formatted run
  during a 196-file sweep read B−A 0.650 against a spread of 0.141, with the load falling from 20 to 15.)
- `repeat-test`'s under-1-µs recorder check fails under `--jobs 3` load. Run alone back to back it reads
  0.74/0.67 µs on `main` and 0.72/0.76 µs on the branch.

## Commit 4: the edit planner and clipboard filters, keyed by document kind

- **`text-engine/edit-planners.rkt`** (new, pure): `register-edit-planner! kind name planner #:priority` and
  `register-clipboard-filter! kind name #:copy #:paste #:copied #:priority`, each with an owner undo that puts back
  what it replaced. Planners for one kind are tried by priority and the first non-`#f` answer wins. A planner or
  filter that raises is reported (`planner-error-reporter`), and a raising planner **refuses the edit**.
- **The planner's shape is CURSORS':** `plan-edit kind state op ranges str` asks per range on the one shared state,
  the last range first. It joins the answers into one list of edits (a range no planner answered gets the raw edit)
  and refuses the whole keystroke when two ranges' answers overlap. It returns `#f` (no planner answered: the view
  edits as usual), `'refused`, or `(cons edits carets)`. The view passes one range today. The planner itself keeps
  the signature it had: `(state op from to str) -> (cons edits caret) | #f`.
- **The key** is the engine document's kind, read from the state. **`text-engine/state-kind.rkt`** (new, pure) is a
  field that `document.rkt` puts in every engine state (`kind-extensions`; `make-engine-state` sets it through
  `current-state-kind`) and that `set-kind!` sets with `state-kind-effect` (also on a pending group's state). It is
  in the state, not the document, so a view of a bare `make-shared-doc` of a Markdown state finds Markdown's planner.
  Tests, `tools/keystroke-ab-worker.rkt` and the spike tools build views that way. A state without the field (a
  table's, a bare `make-editor-state`) has no kind and gets no planner.
- **Deleted:** `view.rkt`'s single slots and setters (`set-view-delete-planner!`, `view-delete-planner`,
  `set-view-clipboard-filters!`, `view-copy-filter`, `view-paste-filter`, `view-copied!`). `view-clipboard-owner`
  stays public in `view.rkt`. `document.rkt`'s copy, cut, paste and `replace-visible!` ask the registries with the
  document's kind. `md-engine-edit.rkt` registers its planner and its filters for `'markdown`.
- **Behaviour kept:** Markdown's copy filter used to run for every document and set its "last copy" to `#f` on a
  copy from a non-note. Now it runs for notes only; a later paste still checks the clipboard's owner, so a copy
  elsewhere still ends "own Markdown".
- **Test:** `tests/edit-planners-test.rkt` (a second planner for another kind does not replace Markdown's; priority;
  a raise refuses; per range, last first, joined, overlap refused; filters by kind; unload; the state's kind).
  `md-hide-markup-test` reads Markdown's planner from the registry.
- **Tests:** 196 files pass but `repeat-test`'s timing check (load). **Keystroke A/B, 15 rounds, at load 44–56:**
  plain B 5.534, A' 5.581, B−A −0.035 ms, spread 0.111; formatted B 12.5, A' 12.7, B−A −0.131 ms, spread 0.279.
  Both no slower.

## Notes for the reviewers and the next commits

- **Fable rule 1 (edit-group code):** commit 3 generalized `end-group-now!`'s Find-only carry to every mark kind (the
  same logic). Commit 4 also touched `set-kind!`'s edit-group branch: `group-start` and `pending` get the
  `state-kind-effect`, an effect-only transaction with no change, so no undo step. Both go beyond the narrowest reading
  of "what registering the mark kinds needs".
- **Fable rule 2 (`#:map`):** no new effect type holds positions (`state-kind-effect` holds a symbol).
  `register-mark-kind!`'s `#:set-effect` is a new path by which a feature's effect reaches `end-group-now!`.
  `find-marks-effect` (ranges) has no `#:map`, as on `main`; it was not reshaped, only registered. Whether that counts
  is the reviewers' call.
- **The planner's reach:** before, the one global planner ran wherever a state had Markdown's structure and was not
  in Source. Now it runs where the state's kind is `'markdown`. The app installs Markdown's structure only on
  Markdown tabs, which are of kind `'markdown`. The one case that differs: an extension installing
  `markdown-structure-provider` (exported by `rackmac/api`) on a plain-text tab no longer gets Markdown's planner.
- **For CURSORS:** `plan-edit`'s raw edit for a range no planner answered does nothing for `'backward` and `'forward`,
  whose range is empty. It is reachable only with several ranges.
- **F8:** the new core modules need lines in GATE's `migration-test` list: `rackmac/backup-restorers.rkt`,
  `text-engine/style-sources.rkt`, `text-engine/edit-planners.rkt`, `text-engine/state-kind.rkt`.
- **Not checked:** `tools/autosave-measure.rkt` and `tools/docling-render.rkt` open files through `editor.rkt` with no
  Language but plain text's loaded. A note or code file they open would now open as plain text; neither is a test.
