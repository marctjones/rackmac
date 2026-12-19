# VIEW-API design note (piece VIEW-API-A, wave 7; written 2026-12-19)

Base: `train/w7-context-regions` (`b67c875`: `main` `aafdb8c` + CONTEXT + REGIONS). Brief: plan §10, "VIEW-API-A and
VIEW-API-B"; hard-parts plan §3.4. This note covers **A**: what `md-engine-inline` and `md-links-open` need so that MD-1
can move them into `rackmac/ext/markdown-inline/`. B's section is at the end, empty until B starts.

Questions for the lead are numbered **Q1–Q6**, collected in §8.

## 1. What MD-1 needs, by name (from the tool, not from reading)

`racket tools/api-backlog.rkt --modules` on this base: `md-engine-inline` takes 82 private identifiers, and
`md-links-open` takes 4. Each one has an owner:

| Private identifiers (module) | n | Who makes them public |
|---|---|---|
| `text-lib.rkt`: `decoration-*`, `decoration-set*`, `decorations-in`, `state-field`, `state-field-ref`, `decoration-provider`, `transaction-changes`, `changes-empty?` | 17 | TEXT-API (part 1) |
| `md-engine-styles.rkt`: `state-source-view?` | 1 | TEXT-API (part 2) |
| `markdown-lib.rkt` (36), `md-links.rkt`: `link-target-at`, `resolve-link` | 38 | MD-LIB (merged) |
| `platform.rkt`: `mac?`, `windows?` | 2 | SERVICES |
| `library/wiki-ui.rkt`: `follow-wiki!` | 1 | MD-1 (a command or a hook) |
| `view-kinds.rkt`: `register-replace-kind!`, `register-widget-kind!` | 2 | **A** |
| `view-kinds.rkt`: `register-style-source!` | 1 | **A or B? (Q3)** |
| `engine-extensions.rkt`: `register-engine-extension!` | 1 | **A** |
| `view.rkt`: `add-view-command-click-handler!`, `add-view-hover-handler!` | 2 | **A** (given the tab, §5) |
| `view.rkt`: `shared-doc-state` | 1 | not needed: the handlers get the tab, and `buffer-structure` already reads the tab (§5) |
| `ui/gfx.rkt`: 13 drawing calls; `ui/tokens.rkt`: `token` | 14 | **A** (§6) |
| `structure.rkt`: `state-has-structure?`, `structure-provider`, `structure-last-report`, `structure-report-ranges`, `structure-report-detail` | 5 | **nobody yet (Q4)** |
| md-engine-inline's own `set-all-buffers!`, `view-tab` | – | go with MD-1: a click or handler that is given the tab needs no tab list |

So A adds the **bold** rows and nothing else. `text-style`, `line-style`, `line-layout`, `line-layout/px`,
`style-font`, `register-gutter-kind!` and `register-page-look!` are in the brief's item 2 and item 4, but
`md-engine-inline` uses none of them. They belong to MD-3 and Docling, so they go to **B (Q2)**.

## 2. The pattern: three registries, one rule

The brief asks for "one dispatcher per registry, in every state from the start". There are two ways to make a
registration reach tabs that are already open, and the right one differs by registry:

- **Looked up when used (kinds).** The view already finds a replace, widget or gutter kind by name each time it lays
  out or draws (`replace-kind-of` is a `hash-ref`, `layout.rkt:390`, `view.rkt:338,413,424`). A kind registered late
  is used at the next layout. The lookup *is* the dispatcher. What is missing: an undo, and a nudge so open views lay
  out again now, not at the next edit.
- **Reconfigured (engine extensions).** A state field or decoration provider lives in the state's configuration, which
  is fixed when the state is made. Hard-parts §3.4 rules out a per-transaction lookup ("the field's update must be
  found once when the state is built or reconfigured"). A per-transaction lookup is what `ext-transactions.rkt`'s one
  field does. One merged provider would also lose the layout's per-provider shortcuts: `register-style-source!
  #:kinds` lets the layout skip a 45 000-mark style set when it gathers replaces. So an engine extension
  **reconfigures the open states**, with the path `set-kind!` already uses for a Language change
  (`document.rkt:258`): `state-reconfigure`. That keeps every field the state still has, starts a new field from
  its init, and drops a removed one. It also handles a pending edit group, inactive panes and an undo boundary.
  (Measured cost in §7.)

**Every registration** records an `owner.rkt` undo that puts back **what was there before**: a built-in, an earlier
registration, or nothing (`ext-transactions.rkt`'s `register!` does the same). So an extension may register a name a
built-in has. MD-1's extension registers `'checkbox`, which the built-in does today. Unloading the extension restores
the built-in; reloading it replaces it again. A built-in's own registration (no `current-extension`) records nothing,
as now.

**Every change asks open views to lay out again** through one new call. `view.rkt` keeps a weak set of its live views.
`view-kinds.rkt` and `engine-extensions.rkt` (pure) each get a change notifier that `view.rkt` and `document.rkt` set
once at load. They follow the pattern of `set-engine-message!`. A live view's new `kinds-changed!` does what
`set-line-spacing!` does (`view.rkt:701-704`): `L-key #f`, a new row index, the text-style runs dropped when a style
source changed, `invalidate!` (a whole frame, so the row-by-row frame comparison cannot skip a row whose spec is
`equal?` but whose kind changed), and `refresh`. This only sets flags, and the layout is rebuilt once at the next
paint. So an extension that registers five things costs one relayout per view, and no coalescing is needed.

## 3. Kinds (replace, widget; style source if Q3 says A)

Public, in `buffer-api.rkt`'s new view section, re-exported by `api.rkt`, under contracts:

```
(register-replace-kind! name #:draw draw [#:width width] [#:size size] [#:click click]) -> void
   name   symbol: the decoration spec's kind (view-kinds.rkt's header: a symbol, or a list or vector headed by one)
   width  (spec font) -> real           how wide the replaced range is drawn
   size   (spec ctx max-w) -> (values w h)   optional: a box standing in the text (F5)
   draw   (g spec x y w h ctx) -> any   draws inside the box (x y w h), and nowhere else
   click  (tab spec from to) -> a click result (view-kinds.rkt's header: #f, a list of edits and effects, or a
          transaction made from the tab's state)
(register-widget-kind! name #:size size #:draw draw) -> void
(register-style-source! name dirty #:kinds kinds) -> void            ; Q3
```

- **The door wraps the procedures.** Each call is guarded (one that raises is reported and treated as declining:
  width 0, nothing drawn, click not taken) and timed by the shared reporter (`extension-budget.rkt`'s
  `report-extension-problem!`, kind `'slow`, item `"replace kind checkbox draw"`). R5 does not rise. This follows
  REGIONS' `region-action`. Built-in kinds register through `view-kinds.rkt` directly and pay nothing.
- **`ctx` becomes public contract.** It is a hasheq holding `'font` (the view's `font%`), `'resource-dir` (the note's
  folder or `#f`) and, while painting, `'ink` and `'quiet`. The README names these four. Anything else in it is not
  API.
- **Drawing is inside the rectangle the layout gives** (owner's question 2). `g` is a `gfx` (`ui/gfx.rkt`) and nothing
  else. A canvas or `dc<%>` is never passed, so an extension draws only with §6's words. Clipping to the box is
  *not* enforced. It would cost a clip push per call on every row. The README states the rule instead. If the lead
  wants it enforced, the door can wrap `draw` in `call-with-clip` (a clip pushed and popped per call: not measured) (Q6).

## 4. Engine extensions

```
(make-engine-field name #:init init #:update update) -> state-field?     ; new, see below
(register-engine-extension! kind name parts #:priority [p 100]) -> void
   kind   'plain-text, 'markdown, … (engine-extensions.rkt's kinds); parts: one or a list of
          engine fields (make-engine-field) and engine providers (make-engine-provider; as built,
          not text-api's decoration-provider, whose procedure the door cannot reach)
```

- **Guarding without breaking the field's identity.** An extension reads its field with `state-field-ref s f`, so the
  field object it holds must be the one in the state. The door therefore cannot wrap a field after the extension made
  it. `make-engine-field` builds the field with its init and update already guarded and timed, named by the extension
  loading when it was made. A raised update keeps the old value, as `ext-transactions.rkt` does. `register-engine-
  extension!`'s contract refuses a raw text-api `state-field`, so every extension field is timed (as built: on a
  keystroke; an init and an effect-only update are guarded, not timed: docs/pieces/VIEW-API-A.md). A decoration
  provider's procedure is wrapped by the door (only the provider's name matters to the view). MD-1's change is one
  line: `(state-field 'md-inline …)` becomes `(make-engine-field 'md-inline …)`. (Q5: or accept raw fields untimed.)
- **Which open states change.** On a registration or its undo, `engine-extensions.rkt` calls its change notifier
  with the kind. `document.rkt` keeps a weak set of its live engine documents and, for each one whose kind takes that
  kind's extensions (every document for `'plain-text`), calls `set-kind!` with the document's own kind. That
  reconfigures to the new list, with no change of kind, so the views' restyling is a no-op. (As built: not `set-kind!`,
  which ends the undo step and gives an inactive pane the active one's view, but `engine-extensions-changed!`, which
  reconfigures the state and an open edit group and keeps each pane's view and selection; docs/pieces/VIEW-API-A.md.) **What can be done for a
  state that exists:** adding a field (its init runs on the current state: one build) and removing one (its value is
  dropped). Both are shown by the test. A field's *update* never runs for edits made before it was added. What
  applies only to new states: nothing. **This needs `text-engine/document.rkt`** (a weak set and one module-level
  registration, about 12 lines beside `set-kind!`). It is not in A's Owns (Q1). MD-1 edits the same file's require
  block in the same train.
- **The inactive pane** (`document.rkt:706-708`, B's hook) skips the provider by its name, `'md-inline`. **MD-1 must
  keep the provider name `'md-inline`** until B replaces that hook. I tell MD-1's worker in the hand-over.

## 5. The click and the handlers are given the tab

- `view.rkt`'s `click-replace!` (`:1412`) and `click-gutter!` (`:1429`) pass the view as one more argument.
  `view-kinds.rkt`'s registrars adapt a click that does not take it, once, at registration, so the folds' clicks and
  Docling's second click are unchanged. The public door's wrapper turns the view into the tab with `buffer-api.rkt`'s
  `view-buffer` (REGIONS'), and calls `(click tab spec from to)`.
- **`docling-kinds.rkt:146`** stops reading `current-buffer`. Its click takes the view and calls `(view-buffer view)`.
  That is the line, plus `(only-in "buffer-api.rkt" view-buffer)` in place of `(only-in "editor.rkt" current-buffer)`
  (Q1: the require is a second line).
- **Gutter clicks get the view too** (brief item 3 and Done when). Only the internal path changes in A, since
  `register-gutter-kind!`'s public door is B's (Q2). The test checks the folds' gutter click with a gutter kind
  registered internally.
- **Handlers:** `add-view-command-click-handler!` `(tab pos) -> boolean` and `add-view-hover-handler!`
  `(tab pos mods) -> cursor or #f`, each with a remover. They are wrapped by REGIONS' `region-action`
  (view → tab, timed, guarded) and recorded through `view.rkt`'s add (which already records the owner undo). The
  remover finds the wrapper by the extension's procedure. MD-1 reads the link at `pos` from `(buffer-structure tab)`,
  so `shared-doc-state` stays private.

## 6. Drawing words

Exactly what the kinds MD-1 moves draw with, under contracts on `buffer-api.rkt`'s provide (`ui/gfx.rkt` and
`ui/tokens.rkt` change in their exports only, if at all):

`gfx?`, `draw-text!`, `fill-rect!`, `stroke-line!`, `stroke-rounded-rect!`, `fill-rounded-rect!`, `make-path`,
`path-move-to!`, `path-line-to!`, `path-close!`, `fill-path!`, `call-with-clip`, `draw-image-scaled!`,
`gfx-set-smoothing!`, and `theme-token` (`ui/tokens.rkt`'s `token`: role → `color%`, so drawing follows Appearance).

That is 13 calls, the predicate, and the token. Docling and MD-3 use `text-extent`, `stroke-rect!`,
`path-curve-to!` and `draw-image!`; they come with B, which has those users. Images are loaded with `racket/draw`'s
`read-bitmap`, which an extension may already require.

## 7. Cost

Measured in a scratch script (not committed: `view-api-cost.rkt`, `view-api-wrap-cost.rkt`). The figures are for the
**state only**, run on the main checkout's compiled tree (`afbfb06`, before REGIONS; `md-inline`'s field is identical
there), on the 292 KB benchmark note (`notes-300k.md`) with plain text's extensions plus `md-inline`, Markdown's
structure installed. Load 40–52 for the first script and 17–19 for the A/B. The absolute milliseconds are loaded;
the ratios are the evidence.

| What | Median |
|---|---|
| A keystroke mid-note, with `md-inline`'s field (41 rounds) | 0.606 ms |
| The same, without it | 0.551 ms |
| **Registering an engine extension on the open note** (reconfigure adding `md-inline`: one build of its field; 15 rounds) | **5.2 ms**, once |
| Reconfigure that changes nothing, or removes a field | 0.002 ms |
| A keystroke with the field **guarded and timed** as the door wraps it (81 interleaved rounds) | 0.620 ms, against 0.611 / 0.619 for bare A/A |
| One guarded, timed width or draw call (21 × 10⁶) | 0.29 µs more than bare |

- **The indirection on a keystroke:** none for engine extensions, since the field is a real field of the state and
  is never looked up. The door's guard is within the A/A spread. Kinds keep the `hash-ref` they have today.
- **Guarded kind calls** cost about 0.3 µs each, paid only for replaced units on rows being laid out or painted.
  The benchmark note has no tasks or pictures. A note with 1,000 checkboxes all on rows laid out at once would pay
  about 0.3 ms per full layout. Built-in kinds pay nothing.
- **A registry change** costs one relayout per open view (§2) plus, for an engine extension, one build of each new
  field per open tab of that kind: about 5 ms for `md-inline` on a 300 KB note.
- **The gate** is KEYSTROKE-AB's tool, "no slower than `main` beyond the A/A spread", through a real view. It is not
  in this tree yet, so the As-built note runs it if it has merged by then. Otherwise I run this script's A/B on the
  branch and say so.

## 8. Questions for the lead

1. **Owns:** may A edit `text-engine/document.rkt` (a weak set of engine documents, and one registration that
   calls `set-kind!` with the document's own kind; about 12 lines, §4), and `docling-kinds.rkt`'s require line
   besides line 146 (§5)?
2. **Split:** A exports only what `md-engine-inline` and `md-links-open` use (§1). `register-gutter-kind!`'s public
   door, `register-page-look!`, `text-style`, `line-style`, `line-layout`, `line-layout/px`, `style-font` and the
   four further drawing calls go to B, with MD-3 and Docling as their users. A still makes the gutter *click* carry the
   view internally (§5). Agreed?
3. **`register-style-source!` in A**, though the brief's B list names style sources: `md-inline` registers
   `'md-inline 'none #:kinds '(replace widget)`. Without it the layout sweeps its set whole after every change, on
   every keystroke. My proposal: A exports it (with the undo restoring the prior entry, and `kinds-changed!` dropping
   the runs).
4. **The structure's change report** (`state-has-structure?`, `structure-provider`, `structure-last-report`,
   `structure-report-ranges`, `structure-report-detail`) is in no piece. `md-inline` needs it to update
   incrementally; otherwise it rebuilds on every keystroke. It is read-only and sits beside the structure queries
   `api.rkt` already exports, in the same file (`buffer-api.rkt`). Proposal: A exports the five under contracts, and
   `structure-report-detail`'s value is MD-LIB's `change-report` (already public).
5. **Engine fields:** `make-engine-field` (guarded and timed, §4), with raw text-api fields refused by the door, so R5
   holds. The alternative accepts raw fields untimed, which raises R5. Proposal: the first.
6. **Clipping:** the rule "draw inside the box" is stated, not enforced (enforcing it costs a clip per draw, not measured).
   Proposal: stated only.

## 9. What A builds, in order (once answered)

1. This note (commit 1).
2. Kinds and engine extensions under the pattern: undo, change notifiers, `kinds-changed!`, the document
   reconfigure, the door's wrappers, `make-engine-field`.
3. The click given the view or tab; `docling-kinds` off `current-buffer`; the two handlers.
4. Drawing words and `theme-token`; the structure reads (if Q4).
5. README: the extension guide's view section, with a worked example that draws a box.
6. `tests/extension-view-api-test.rkt`: an extension loaded through `eval.rkt` builds its decorations from
   `rackmac/text-api` alone. It registers an engine extension (a field and a provider), a replace kind and a widget
   kind, in a tab opened before it loaded. Pixels show the box and the widget (as `52f2d06`). A click on the replaced
   range gets the tab and toggles the text as one undo step. Unload: the tab shows the text plain (pixels), the
   field is gone and a built-in kind of the same name is back. Reload: back again. A raising draw is reported, not
   fatal. A gutter click gets the view. Plus CONTRACT-LIST with no new bare names, and the brief's test list.

TEXT-API is not merged on this base. Until it is, the test builds decorations through `text-lib.rkt` and switches
to `rackmac/text-api` when the train has it. That is the brief's "beyond requiring it in the test".

## B (VIEW-API-B)

Empty until B starts: gutter kinds, line styles, style sources (if not A), page looks, the edit slots, and the
inactive-pane hook.
