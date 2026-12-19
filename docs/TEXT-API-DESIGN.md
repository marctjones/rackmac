# TEXT-API: the text model becomes public API (design note, 2026-12-19)

_Piece TEXT-API of `docs/PLAN-2026-12-18-BEYOND-EMACS.md` (§10's brief, wave 7). Part 1 follows MD-LIB's pattern
(`docs/MARKDOWN-API-DESIGN.md`); part 2 (the view a state is shown in) is the section this note exists for, agreed
with the lead before code. Base: `main` at `c4171af`._

## 1. Part 1: `rackmac/text-api.rkt` (summary; the as-built numbers go in §4 when it is built)

- **The list is BACKLOG's, re-run on this base:** `uses-of` over every feature module, keeping uses whose nominal
  module is `rackmac/text-lib.rkt`: **74** identifiers (the plan's 72/73 plus `state-decorations`,
  `editor-state-length`, `sel-range-head`, which feature modules took since). Every family, nothing else. Added
  beyond the 74, because a contract has to name the type: the **predicates** of the structs whose accessors are
  exported (`text?`, `changes?`, `decoration?`, `decoration-set?`, `editor-state?`, `transaction?`, `effect?`,
  `effect-type?`, `annotation-type?`, `state-field?`, `selection?`, `sel-range?`, `history?`,
  `decoration-provider?`, `transaction-filter?`). They are not new vocabulary (the structs are the ones the
  accessors read) and an extension needs them to test a value it was handed.
- **MD-LIB's rule:** every function under `contract-out` at this module's provide; struct accessors and predicates
  bare (checked on the instantiated value by the lint); named values (`empty-decoration-set` and the three
  annotation types) bare. The four struct **constructors** the features take (`effect`, `sel-range`,
  `decoration-provider`, `transaction-filter`) are wrapped by functions of the same name defined here (as MD-LIB
  did for `edit` and `run`), so a constructor is never bare.
- `eval.rkt`: `text-api.rkt` in `public-core-modules` and `attached-core-modules`; `rackmac-text` in
  `refused-libraries` (door `rackmac/text-api`). `tools/layers.rkt`: `public-module?`. The lint test gets a third
  target (a rule, no name list).

## 2. Part 2: where "Formatted or Source" lives, and how it is read

### What is there today

- The truth is `md-engine-styles.rkt`'s field `md-styles` (struct `md-styles`, its `view` slot), changed by
  `md-view-effect` / `md-view-transaction` (`md-engine-styles.rkt:409-412`), read by `state-md-view` and
  `state-source-view?` (`:556-561`, the latter with an `exn:fail?` handler for a state without the field).
- `md-engine-inline`, `md-engine-folds` and `md-engine-edit` require `md-engine-styles.rkt` only for
  `state-source-view?`; so MD-1 (the pilot extension) and MD-3's folds cannot leave Markdown's styles module while
  that is where "is this note shown as Source" lives. `register-page-look!` and `md-indents-dirty` read it too.
- `md-view.rkt`'s `markdown-view` does not read the state at all: it reads a **tab local** (`'markdown-view`) that
  `set-markdown-view!`, `markdown-engine-view-open!` and `document.rkt`'s view activation (`:695`) write after the
  state changed. Two copies of one fact, kept equal by hand; `md-engine-wiring-test` pins that a refused switch
  (inside an edit group) leaves both unchanged.

### Proposal

1. **A new engine-core module `rackmac/text-engine/note-view.rkt`**, requiring only `text-lib.rkt` and
   `engine-extensions.rkt` (no Markdown, no GUI; layer `engine`). It holds:
   - `note-view-effect` (an `effect-type`, value `'formatted` or `'source`) and
     `(note-view-transaction state view)` (the transaction `md-view-transaction` is today);
   - `note-view-field`, a state field: init `'formatted`, update = the last `note-view-effect` in the transaction,
     else the old value. Registered with `register-engine-extension! 'markdown 'note-view ... #:priority 150`
     (before the styles at 200; `'markdown` is the one document kind that has two views, the registry already
     names it, and DOC-KINDS can widen the kind later);
   - the reads: `(state-note-view s)` → `'formatted`, `'source`, or `#f` for a state without the field (a plain
     text note, a code file), and `(state-source-view? s)` → `(eq? 'source (state-note-view s))`.
2. **`md-engine-styles.rkt` loses only the view's home:** `md-view-effect` becomes the same value as
   `note-view-effect` and `md-view-transaction` delegates to `note-view-transaction` (so `document.rkt`, which uses
   `(effect md-view-effect mode)`, and every test keep working with no edit); its `md-styles` field keeps reading
   the effect as it does (it needs the new view to rebuild in the same update, and a field cannot read another
   field's value of the same transaction). Two derived copies of one fact in one update, both set by the one
   effect, cannot differ; the tab-side copy below is the one that goes. `state-source-view?` is **defined in
   `note-view.rkt` and re-exported unchanged by `md-engine-styles.rkt`**: no `require` in `md-engine-inline`,
   `-folds`, `-edit` changes in this piece. `state-md-view` (the field's own view, used by `md-engine-view.rkt` and
   `document.rkt`) stays where it is.
3. **`md-view.rkt`'s `markdown-view` answers from the core field:** `(or (let ([d (engine-markdown-note b)])
   (and d (state-note-view (send d get-state)))) <the tab local, as today>)`. The tab local remains only as the
   answer for a tab with no engine document yet (before `markdown-engine-view-open!`, a note in text%). Writers
   are untouched (they still set the local; it simply stops being the truth). `markdown-view-label` follows
   because it calls `markdown-view`.
4. **The public read.** State side: `state-note-view` and `state-source-view?` exported from `rackmac/text-api`
   (re-exports of a core engine module beside the `rackmac-text/` ones: `(-> editor-state? boolean?)` and
   `(-> editor-state? (or/c 'formatted 'source #f))`). Tab side: `markdown-view` (an existing name, `md-view.rkt`)
   exported from `rackmac/text-api` too, as `(-> text-buffer? (or/c 'formatted 'source))`, since the brief forbids an
   `api.rkt` edit and an extension that draws needs both sides in the module it already requires for decorations.
   **Answered (lead): `buffer-note-view`, see §4. The question was:** is that the right door for the tab side (`rackmac/text-api`), or should it be
   `rackmac/markdown-api` (MD-LIB's, which this piece does not own)? Nothing else changes: the setters
   (`set-markdown-view!`, `enable-markdown-view-memory!`) stay private; the plan (§4 VIEW-API's row, line 193) makes
   them a command later.

### What does not change, and the risk

- No character, undo step or hook changes: the effect is the same effect. `markdown-view-changed` is still run by
  `set-markdown-view!` and `document.rkt`.
- A split pane keeps its own mode (`view-modes` in `document.rkt`): the state holds the **active** pane's mode, as
  it does today, so `markdown-view` now answers the active pane's, which is what the tab local was set to.
- `markdown-view` costs one `local-ref`, one method-arity check pair and one field lookup more per call
  (md-lists and md-format call it once per command): measured in §4.
- Tests that drive this: `md-engine-wiring-test`, `md-view`-style tests (`md-format-test`, `lib-outline-test`,
  `md-links-test`, `menu-kinds-test`), `text-engine-f0-view-test` (the F0 to F3 view tests), and a new case in
  `tests/text-api-test.rkt`: the field is set by the transaction alone (no `markdown-view` call), `state-source-view?`
  and `markdown-view` follow it, a refused switch (in an edit group) leaves both, a state without the field answers
  `#f`.

## 3. Open questions for the lead

1. The tab side's door: `rackmac/text-api` (proposed) or `rackmac/markdown-api`.
2. The field is registered for kind `'markdown` only (the one kind with two views today).

## 4. As-built

**As-built (2026-12-19, TEXT-API; branch `claude/wave7-text-api-1f7db2`, design note `docs/TEXT-API-DESIGN.md`):** `rackmac/text-api.rkt` re-exports 85 names: 54 functions under `contract-out`, 27 struct accessors and predicates (bare), 4 named values (`empty-decoration-set`, the three annotation types). The list is BACKLOG's re-run on this base: 74 identifiers the feature modules take from `text-lib.rkt`, plus the predicates of the structs they read (`text?`, `changes?`, `decoration?`, `decoration-set?`, `effect?`, `effect-type?`, `annotation-type?`, `state-field?`... see the note) and the view reads. **Four names are left to `rackmac/api`** (`editor-state?`, `editor-state-length`, `transaction?`, `state-field?`: it already exports them contracted, and a module requiring both would clash); the test checks they are on api. The four struct constructors the features take (`effect`, `sel-range`, `decoration-provider`, `transaction-filter`) are wrapped here, never bare. `text-ref-string`, `text-line->offset` and `text-line-end` are **bare on purpose** (named with a reason in the lint's value list): they run per line in decoration builds. `eval.rkt` (`public-core-modules`, `attached-core-modules`, `refused-libraries`) and `tools/layers.rkt` (`public-modules`) are one entry a line, alphabetical; an extension requiring `rackmac-text/` is refused naming `rackmac/text-api`. The lint has a third target with a rule and no name list. **Cost** (a synthetic 3000-line note, 9000 calls, median of 41-61 rounds, load 14-26): all contracted +14% to +25% (bare about 25-40 ms); after leaving the three readers bare and `decoration-set` on `list?`, +11% to +17% (the 3 runs: 1.14, 1.11, 1.17). **Part 2:** new engine-core `text-engine/note-view.rkt` holds the effect, the state field (kind `'markdown`, priority 150), `state-note-view` and `state-source-view?`; `md-engine-styles.rkt` re-exports `state-source-view?` and its `md-view-effect` is the same effect (no caller's require changed); `md-view.rkt`'s `markdown-view` answers from the field (the tab local only for a tab with no engine document); `text-api.rkt` also holds `buffer-note-view` (its one definition beyond re-exports; it cannot live in `note-view.rkt`, which `document.rkt` would cycle through) and exports `state-note-view`, `state-source-view?` and `buffer-note-view`. `markdown-view` costs about 0.5 µs a call (was 0.05 µs), once per command. R1 51, R2 15, R3 58 unchanged by design (R1 not re-run). **Not checked:** no GUI was driven; the bundle's names for `rackmac-text/` (checked only with the embedded-name convention, as MD-LIB's).

The lead's answers (2026-12-19): the tab side lives in `text-api.rkt` as `buffer-note-view`, not a re-export of `md-view.rkt`'s `markdown-view` (a module MD-3a moves); the kind `'markdown` only; hot readers bare.
