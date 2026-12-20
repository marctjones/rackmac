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

## Commit 6: Markdown's cross edges go through core registries (part 2; built before commit 5)

Built before commit 5 (the Fable re-plan's order: the Library lane waits on it). Word's Bold/Italic/Strike/Link went to
the Document kinds lane and is not here.

- **Link openers** (`text-engine/link-openers.rkt`, new, engine, no GUI): `register-link-opener! name open
  #:priority`, `unregister-link-opener!`, `link-opener-names`, `open-link-by-openers b target`. Owner undo; a name
  registered again replaces the old one and the undo restores it. `md-links-open.rkt` asks the openers first and opens
  the link itself when none answers; it no longer requires `library/wiki-ui.rkt`. `wiki-ui.rkt` registers
  `'library-wiki` (every `[[...]]` target, by the Library's titles). With the Library left out, `[[Title]]` opens a
  note of that name beside this one (`md-links.rkt`'s `resolve-link`, as before for a note outside the Library).
- **A tab's view** (`text-engine/note-view.rkt`): `set-buffer-note-view! b view` goes through the setter its mode
  registered (`register-note-view-setter!`; Markdown's is `md-view.rkt`'s `set-markdown-view!`), #f for a mode with
  none. `templates.rkt` calls it and no longer requires `md-view.rkt`.
- **"View for this path"** (`note-view.rkt`): `register-note-view-memory! #:ref #:set`, `remembered-note-view path`,
  `remember-note-view! path view`. `library/recents.rkt` registers its entries' view; `md-view.rkt` asks and tells it
  (still gated by `enable-markdown-view-memory!`, which `app.rkt` calls) and no longer requires `library/recents.rkt`.
  Both ask and tell, not a hook alone: the view is written on a switch and on a note's first save (`md-view-commands`'
  `remember-on-save`), and read at open.
- **Hook `note-view-changed`** (core; `hook-names.rkt` gains one line; in commit 6 `markdown-view-changed` was kept
  for `headings.rkt`, and deleted after commit 5, below): run once per switch beside `markdown-view-changed`, by `md-view.rkt`'s `set-markdown-view!` and by
  `document.rkt`'s `set-active-view!` (a pane taking focus in another view). `frame.rkt`'s four listeners (status bar,
  toolbar, menus) listen to it.
- **The status segment** `'markdown-view` moved from `status-defaults.rkt` to `md-view-commands.rkt` (Markdown's).
  Segments draw in the order they were added, so `status.rkt`'s `add-status-segment!` gained `#:after name`: the
  segment sits right after its anchor once both are there, whichever loaded first (the order is computed when the
  segments change; `status-segments` returns the stored list). Markdown's is `#:after 'language`
  (as before: after the Language, before the zoom). `status-defaults.rkt` requires no Markdown module.
- **Docling:** no `md-engine-styles` require left (only two comments name it). Nothing to do.
- **Layer lint:** two allow-list entries gone with their edges (`md-links-open.rkt -> library/wiki-ui.rkt`,
  `md-view.rkt -> library/recents.rkt`).
- **Who loads `library/wiki-ui.rkt`:** nothing else in `app.rkt`'s closure did (the `[[` picker and wiki following).
  Commit 6 put a marked stand-in require in `library/recents.rkt`; the lead chose one add-only line in `app.rkt`
  instead (part 2's last commit), and the stand-in is gone.
- Tests: new `tests/note-view-registries-test.rkt` (7 cases: closure of `md-view`/`md-links-open`/`md-view-commands`
  has no `library/` module; Templates and status-defaults require no Markdown view module; openers by priority,
  replace and undo, none answering; the setter per mode; the memory; `#:after`; commit 5 adds an eighth, Markdown's
  deriver on a state without its fields). `tests/layer-lint-test.rkt`: the two
  entries above deleted.
- Ran: `sweep --affected --list` of the 12 changed sources (177) ∪ the Markdown set ∪ the five lints ∪ seam-test (195
  files), then the status-segment tests again after `#:after`. All pass but timing: `md-view-test` failed on the
  segment order (fixed by `#:after`); `repeat-test`'s <1 µs check fails on both trees at this load (A/B, 3 paired
  rounds at load ~40: main 2.30/2.34/2.15 µs, branch 2.80/2.41/2.11: no slower within noise); `command-context-test`
  failed once under load, passes alone; `outline-engines-test` timed out at 240 s in the sweep, passes alone (224 s).

## Commit 5: Markdown's panes registered by Markdown; `document.rkt` requires no `md-engine-*` file (part 2)

- **Kind views** (`text-engine/note-view.rkt`): `register-kind-views! kind #:deriver #:visible-text #:switched`,
  `kind-views-ref` (owner undo). `document.rkt` asks its kind's registration for the inactive pane's deriver
  (`pane-deriver`, was `markdown-deriver`), for `visible-text` (the find bar's; the method keeps its name), and after a
  pane taking focus switched the view (`#:switched`: the tab's record; then `document.rkt` runs `'note-view-changed`
  itself). A kind with none: no deriver, `visible-text` #f, no record. The view itself is the core's: `view-mode-of` is
  `state-note-view`, the switch is `note-view-effect` (the same effect object `md-view-effect` was, so
  `md-engine-styles.rkt`'s copy follows as before).
- **Markdown registers `'markdown`** in `md-engine-view.rkt`: `markdown-deriver` moved there with its guard (`view-of`:
  `state-md-view`, #f for a state without Markdown's field, as `document.rkt`'s `view-mode-of` was; reachable when
  Markdown's fields go while a pane still holds its deriver; `note-view-registries-test` pins it), skips the
  `'md-inline` set, `#:visible-text md-visible-text` (`md-engine-edit.rkt`),
  `#:switched` sets the tab local `'markdown-view`. Names kept: `visible-text`, `markdown-view`.
- **One hook** (re-plan §4.1, part 2's last commit): `markdown-view-changed` is deleted with no alias. The core runs
  `note-view-changed` (`md-view.rkt`'s switch, `document.rkt`'s pane switch); `frame.rkt` and `headings.rkt` listen;
  `hook-names.rkt` loses its line (GATE part 2's file: at the train); `md-engine-wiring-test` counts the new name.
  Older design docs (`UI-DESIGN.md`, `TEXT-API-DESIGN.md`, `COMMAND-CONTEXT-DESIGN.md`) still name it: Closing's
  docs rewrite.
- Ran for the last commit: `sweep --affected --list` of the six changed sources ∪ wiring, seam, lints, lib-wiki,
  md-links (126 files): 123 pass; `text-engine-spell-test`'s GUI-wait timing failed under load and passes alone;
  `code-engine-test` and `repeat-test` as A/B'd above.
- **Who loads Markdown's engine parts:** `lang-markdown-engine.rkt` requires `md-engine-styles`, `-folds`, `-edit` and
  `-view` (added lines; it already required `-inline`). `document.rkt` requires none of them.
- **Deletes:** `md-engine-styles.rkt`'s `dynamic-require` of `register-style-source!` (now a plain call, `#:kinds
  '(mark)` as before); `md-engine-folds.rkt`'s empty `(only-in "md-engine-inline.rkt")` (hover handlers are a list
  that all run, first cursor wins, folds' returns #f: order does not matter, #571); the layer lint's four
  `document.rkt -> md-engine-*` entries.
- **The Fable rulings:** `mark-style.rkt`'s `register-mark-kind!` comment says a `#:set-effect`'s effect holds
  positions and must declare `#:map`, with `'match` the known exception (#590); no check in code.
  `tools/autosave-measure.rkt` loads `lang-markdown-engine.rkt` (it opens a note).
- **Tests that lost Markdown through `document.rkt`** got one require of `lang-markdown-engine.rkt` each:
  `md-hide-markup-test`, `text-engine-row-geometry-pin-test` (found by running affected ∪ Markdown set: 100 affected
  tests reach `document.rkt` without the Language; only these two needed it. The ten others that name
  `'markdown-mode` without the Language never had an engine note: unchanged. Tools: `docling-render.rkt` and
  `paint-snapshot.rkt` reach `document.rkt` without it and open no note).
- Ran: `sweep --affected --list` of the 7 changed sources (182) ∪ the Markdown set ∪ the five lints ∪ seam and the
  registries test (196 files): 191 pass; the two above fixed and pass; three timing checks, A/B'd against `main`
  `d3b82be` (scratchpad tree) at the same moment, 3 rounds at load 85–123. That base lacks commits 1–4 and the three
  stacked branches too, so each delta is all of ENGINE-CUT's (part 1 measured these equal at commit 3):
  - **Keystroke A/B, 300 KB note, 15 rounds** (`tools/keystroke-ab.rkt`, load 41–86): plain B 5.751 ms, A' 5.590,
    B−A +0.080, spread 0.113: no slower. Formatted B 12.4, A' 12.6, B−A −0.101, spread 0.250: no slower.
  - `code-engine-test` 5 MB keystroke (fails its 20 ms budget on both at this load): while coloring main 17/16/17 ms,
    branch 16/16/18; once colored main 21/27/22, branch 24/26/26. Overlapping.
  - `command-context-test` while waiting: main 1.50/1.17/1.84 µs, branch 1.41/1.22/1.42. Equal.
  - `repeat-test` recorder, paired diff: main 1.75/1.95/2.11 µs, branch 2.18/2.95/2.58 (both fail <1 µs at this
    load); the recorder alone is equal (main 1.12/1.04/1.09, branch 1.16/1.03/1.07). Branch higher in all three
    paired rounds here, and in 2 of 3 at commit 6 (load ~40: main 2.30/2.34/2.15, branch 2.80/2.41/2.11).
    `record-actions.rkt` is untouched; `status-segments` returns a stored list again (placement is computed when the
    segments change, not on each read). Reported to the lead as the A/B rule says.

## Done-when checks (part 2)

- The 11 requires into features: gone. `document.rkt` requires no `find-marks`, `spell-marks` or `md-engine-*`;
  `view.rkt` no `spell-marks`; `lang-plain-text.rkt` no feature; `lang-engines.rkt` deleted.
- **F2** (GATE part 2's `migration-test` is not on this branch; counted with its `tools/extension-map.rkt` at
  `6277b5d` over this tree's compiled requires): **7**, none ENGINE-CUT's: `api.rkt -> library/index-api.rkt`,
  `api.rkt -> code/colorers.rkt`, `frame.rkt -> external-change.rkt`, `frame.rkt -> ui/change-banner.rkt`,
  `frame.rkt -> ui/find-bar.rkt` (SHELL-CUT's, not merged into this branch), `smoke.rkt -> pandoc.rkt`,
  `ui/bench-table.rkt -> ui/sidebar.rkt`.
- **F8:** not in that map's `core-modules` yet: `backup-restorers.rkt`, `text-engine/edit-planners.rkt`,
  `text-engine/link-openers.rkt`, `text-engine/state-kind.rkt`, `text-engine/style-sources.rkt` (ENGINE-CUT's) and
  `text-engine/role-styles.rkt` (STYLE-WORDS').
- What a person sees: nothing changes. Not driven live (screen held): the status bar's view segment after the
  Language; ⌘-click on `[[Title]]` (Library's opener) and on a link; New from Template opening Formatted; a split
  note's inactive pane in the other view; Find in Formatted.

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
- **Part 2, for Closing's README rewrite:** "Markdown's editing rules follow the document kind, not the structure
  provider" (the planner's reach, above).
- **F8 (part 2):** one more new core module, `text-engine/link-openers.rkt`. `note-view.rkt` grew (the setter, the
  memory, kind views) but is not new.
- **`tools/autosave-measure.rkt`:** done (part 2). `tools/docling-render.rkt` opens Docling only; unchanged.

## What `end-group-now!` attaches (Fable rule 1; for the parked #589 + #590)

`text-engine/document.rkt:480` `end-group-now!` dispatches one transaction (`:512`) whose `#:effects` are, in order:

1. the `#:set-effect` of every mark kind set in the group (today only `'match`: `find-marks-effect`,
   `find-marks.rkt:48`): `document.rkt:490`, each kind's ranges read from the group's end state. No `#:map` (#590).
2. `ext-marks-carry` of the end state (`ext-marks.rkt:75`; effect type `ext-marks-effect`, `ext-marks.rkt:21`, value
   `(list 'carry sets)`), when an extension's decoration set was made inside the group: `document.rkt:494`. No `#:map`.
3. `set-field-effect f v` (`ext-transactions.rkt:177`; type `set-field-type`, `:176`) for each extension field set
   inside the group, at its end value: `document.rkt:501`. No `#:map`.

Commits 5 and 6 added nothing to it.
