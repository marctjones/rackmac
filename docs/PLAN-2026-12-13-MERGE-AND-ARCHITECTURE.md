# Plan: merging Wave C, and finishing the architecture (written 2026-12-13)

_Written by a planning session (Fable 5.2) on branch `claude/arch-merge-plan-41c044`, from `main` at `aad0c61`.
Planning only: nothing was merged, built or run, and no other session's worktree was changed. The three open
branches were read with `git log`, `git diff` and `git merge-tree` (a trial merge in memory). Part 1 is for the lead
session that merges Wave C. Part 2 is the order of work after it. Part 3 lists what only the owner can decide._

_**Updated 2026-12-13, later the same day, at the lead's word:** Wave C is merged on `main` (§1.0); owner question 2
is decided (Part 3); the structure field of `docs/TEXT-ENGINE-DESIGN.md` §4.5 is added to Wave D as S1 to S5 (§2.3).
§1.1 to §1.4 are kept as written before the merge, as the record of what was planned._
_**Updated again the same day:** owner question 9 is decided, "View over text", so the CSV and TSV grid becomes a
view over the tab's text and its structure field; D5 is split into D5a and D5b (§2.3)._

## Priority path: the text engine throughout the code base (owner, 2026-12-16)

**The owner set the order of development on 2026-12-16:** first come the pieces that put Rackmac's own text engine
in place of `text%` across the code base. Feature work that does not move a reader, a view or a document onto the
engine comes after it, unless it is a fix for lost text, a crash or a broken build. When a lead chooses the next
piece, it takes the first unblocked row below.

**Switch as soon as it is usable; no trial period, no backwards compatibility (owner, 2026-12-16, later the same
day).** The owner's words: "switch to the new text engine as soon as we think it is usable so we can fix the bugs as
we go along and not worry about backwards compatibility... Just switch when we have the MVP... no backwards
compatibility." So:
- **No week-long gate.** The owner's week in the engine (#541) no longer gates anything; the owner uses the engine
  day to day once a kind of file switches, and bugs are filed and fixed as they turn up.
- **Each kind of file switches when its MVP is merged**, by making the engine its default (the lead's call, said in
  the merge). Its `text%` path is then deleted soon after, not kept working: no piece spends effort keeping a
  switched kind working on `text%`, and no setting is kept to go back.
- **The MVPs:** *plain text*: **switched 2026-12-16** (default on in `lang-plain-text.rkt`; printing and zoom are
  missing until G1). *Markdown*: F1 (styles, tables in mono), F3 (checkboxes, links) and G3 (Enter continuing lists,
  Tab in tables, the Format commands) merged; F2 (folds) and the rest follow on the engine. *Code files*: E1.
  *Tabs the app makes itself* (Compare, templates, Messages): G2. *The CSV grid*: D5b part 2.
- **Tests:** `racket tools/sweep.rkt` now runs with the engine on (the default); `--text%` runs what is still on
  `text%`, only while something is. A piece tests the engine path; it does not add tests for a switched kind's
  `text%` path, and it may delete them.

**2026-12-17:** what is left is planned in "Finishing the engine" below the table (waves, briefs, file ownership,
how the lead merges); the rows here keep their history.

| Order | Piece | Why it is on the path | Can start |
|---|---|---|---|
| 1 | ~~**S4**~~ (#561) **merged 2026-12-16** (`06a7073`): the Outline and Move Section read the structure queries on both engines | done | done |
| 1 | ~~**D5a**~~ (#560) **merged 2026-12-16** (`842bcc7`): `define-mode #:kind` (major or minor is now `#:minor? #t`), the `document<%>` methods, `buffer-outline` | done | done |
| 2 | **D5b part 2**: the CSV and TSV grid as a view over the text | the first document whose model goes away, replaced by the text and its structure field | after D5a |
| 2 | **#558**: D1's follow-ups (filters that rewrite edits; a refused edit group restores markers). **As built (2026-12-17, branch `claude/i558-dispatch-57198b`, `6e4b585`, `7e0e497`, `4be6b93`, `3675e79` after the lead's review, not merged):** *(1) Rewrites.* `rackmac-text/state.rkt` gains `state-dispatch/filtered` (additive: the new state and the transaction the filters let through). `view.rkt`'s `doc-dispatch!` runs the filters once and tells views and watchers the filtered transaction. This also fixed a live bug: Docling's page guard already rewrote edits (a line break to a space; typing over a selection across heads to an insertion), and markers and comment anchors were mapped through the edit from before it. `ext-transactions.rkt`'s `run-filters` takes a transaction a filter returns, made from the state it was given, as the rewrite the next filters see. One made from another state is reported in Messages by the extension's name and skipped. `rackmac/api` exports `rewrite-transaction` (`buffer-api.rkt`, contracted: ranges in the state's text; the selection maps as `text-replace!` maps it, or `#:caret`; effects are kept unmapped, so position-bearing ones, such as a rewritten group's find marks, extension marks or field values, are for text never committed, as its doc says), and the filter docs in `buffer-api.rkt`, `api.rkt` and `ext-transactions.rkt` say so. *(2) A refused group.* `document.rkt`'s `end-group-now!` keeps each edit's text, and when the group's transaction is refused, tells the changes watchers each edit's inverse, newest first (each change in turn, not the composition, which merges touching ranges). When a filter rewrote it, the inverses and then the committed set, told in `on-change` before `'text-changed` runs, so comment anchors (carried on that hook by `annotations.rkt`) are right at once (`4be6b93`). It says "The edit was refused, so nothing was changed." in the status bar only if the refuser said nothing (Docling's guard), and keeps the reason for `group-refusal`: the guard's, or the refusing extension filter's string (`ext-transactions.rkt` records it), never a guess from the status bar (`3675e79`). *The review's blocker (`3675e79`):* a dispatch made while the group's end commits (the find bar's `'text-changed` hook sets its marks; a hook may make a group) re-entered the group's bookkeeping and took its edits back from the markers (Replace All, or a patch with matches highlighted). Each group end now has a flush record (its start state, edits, composition), taken and cleared by the commit whose old state is the group's start, before `'text-changed` runs; a group made there has its own. *Limit:* a position that was inside text the group deleted goes to that text's edge and stays there; restoring it exactly needs the markers (`buffer-api.rkt`) and anchors (`annotations.rkt`) to snapshot at a group's start. The code colorer listens on `'text-changed`, which a refused group never runs, so its marks stay. *(3) Fields.* `set-buffer-field-value!` inside a group sets the pending state (reads back at once). The group's transaction sets each such field to its value at the group's end; a refused group sets none. The raise is gone. Fields have no undo history (said in the doc). A field's set is found by `effect-of?` (`set-field-effect-field`). *`patch.rkt` (the lead's addition):* `apply-edits!` returns `#f` when its group is refused at the end, and the status bar says "The patch was refused, so nothing was changed: …" with the refuser's reason, or "the document refused one of its edits" (wired in `buffer-api.rkt`, since `patch.rkt` cannot require `editor.rkt`). *Tests:* new `tests/edit-group-refusal-test.rkt` (11 cases: refused groups on plain text, a Docling AI patch across a head refused whole with marker, comment and message, a code tab's colors, text%; rewrites on plain text and Docling; a filter's transaction for another state; fields in a group, refused and alone). `state-test` checks `state-dispatch/filtered`; `extension-transactions-test`'s in-group raise became a set. Without the fixes the item 1 and item 2 cases fail. Results at `3675e79`: `raco test rackmac-text` 41/41. 62 affected files (`text-engine-*`, `docling-*`, `md-engine*`, `code-engine*`, `extension-*`, `seam-test`, `patch-test`, `annotation*`, `table-docling*`, `settings*`, `spell*`, `saved-searches*`, `find-highlight-test`, `find-row-test`, the new file with 14 cases): 62/62 with the engine and 62/62 with `--text%`, at a load average of 9 to 10. `code-engine-test`'s keystroke-median bound (20 ms) is at the edge under that load: earlier runs failed it at 20 to 24 ms, and `main` (`4c73244`), run alternately with this branch, crossed it too (19 to 22 ms on `main`, 19 to 23 on the branch). Both show the same ~150 ms pause, a GC by its timing. (`sweep.rkt`'s default log folder is shared by every running piece; use `--log`.) Not run: the running app. | every edit as a transaction (§2.5 item 2) | after D5a (`api.rkt`) |
| 3 | ~~**G-map**~~ done 2026-12-16: the map is `docs/TEXT-ENGINE-DESIGN.md` §8 "Wave G map" (48 modules, one row each; 23 more modules call `text%` methods without naming it) | it found the unowned pieces below: G1, G2, G3, F5b, G5 | done |
| 3 | **G2** _(to file)_: generated tabs and direct sends: `new-buffer!` can make an engine tab; Compare, the Pollen note, Scribble's newline, templates, recovery, Show Definition, projection commands, the annotation panel and `patch.rkt`'s `apply-edits!` go through the seam (`editor.rkt`, `patch.rkt`, `compare.rkt`, `lang-pollen.rkt`, `lang-scribble.rkt`, `templates.rkt`, `recovery.rkt`, `show-definition.rkt`, `projection-commands.rkt`, `annotation-panel.rkt`) **As built (2026-12-16, branch `claude/intelligent-euler-f95eec`, merged 2026-12-16):** `new-buffer!` makes a tab of the engine Language registered for its mode (`register-tab-engine!`; `editor.rkt` loads `lang-markdown-engine.rkt` at the first tab, since it cannot require the engine). Plain text always goes to the engine, with no setting; every other Language's generated tabs go where its files go, through the same choice (`claimed-engine-mode`, no path; the lead's call), so Markdown's move with Markdown's MVP and the code Languages' (Scratch Pad, Pollen, Scribble) with E1, with no change in `editor.rkt`: until then they are `text%`, waiting for E1. `#:text` starts a tab holding text, unmodified. `open-file!` uses a bare tab, so a file's own Language decides its engine. Activity is a locked engine page (`append-text!` on the engine document: no undo step, no filters). Compare, the Pollen note, Scribble's newline, templates, Show Definition, Open as Document and the review note go through the seam. Recovery restores into an engine tab through that tab's own Language and no longer leaves the engine on a mode switch. `apply-edits!` edits the engine document as one transaction and returns #f when the document refuses edits (`text-first-write!` then raises). Annotations read and anchor in the engine document and carry their anchors through its change sets. Leaving the engine for a code Language now colors at once. Choosing Plain Text on an engine tab keeps it in the engine (undo included). A new file that does not exist yet opens where its kind opens. Paste asks the paste converters on an engine tab (a spreadsheet range becomes a Markdown table in a note), and Copy and Cut are enabled only with a selection (`document.rkt`'s `can-do-edit-operation?`). Tests of app behaviour run on engine tabs; tests of `text%`'s own features (its mouse handling, painting, the codec) take `new-text%-tab!` (tests only; it goes with `text%` at G). Still `text%` on an engine tab: zoom and print (G1), Markdown's view commands (Markdown is on `text%` until its MVP). | Phase 3 claims a file by path, but 13 callers of `new-buffer!` always make a `text%`; `apply-edits!` writes into an engine tab's empty `text%`. Sonnet for the seam calls, Opus for `new-buffer!` and `recovery.rkt` | the seam calls now; `new-buffer!` after the lead's call on #541 |
| 3 | **G3** _(part of Markdown's MVP: engine only, no `text%` parity needed)_: Markdown's editing commands through the seam (`md-doc.rkt`, `md-links.rkt`, `md-lists.rkt`, `md-tables.rkt`, `md-view.rkt`). Sonnet. **As built (2026-12-16, branch `claude/trusting-fermat-d25cd0`, merged 2026-12-16):** `md-doc.rkt` is the one switch: `current-md-document` is the root of `buffer-structure` (the engine's structure field; on `text%`, `buffer-api.rkt` now holds the Formatted view's cached-parse logic itself), `apply-md-edits!` is `replace-range!` inside one `call-with-edit-group`, the selection is `buffer-selection`. `md-doc.rkt` sits below `editor.rkt` (`md-checkbox.rkt`, so `modes.rkt`, require it) and `buffer-api.rkt` above it, so it `lazy-require`s the seam. Lists, tables, the Format menu (Bold, Italic, Inline Code, Strikethrough, Insert Link, Horizontal Rule, Table, Heading 1 to 3, Body Text, the lists, Quote, Mark Done), the toolbar's formatting buttons, and Promote/Demote and Move Section (S4's, `apply-md-edits!` now) run on an engine note: their gates are `markdown-text?` / `markdown-text-editable?` (`md-view-commands.rkt`, either Language), `markdown-engine-mode` binds `modes.rkt`'s `markdown-key-pairs` and names a `link-at` read from the structure (`md-links.rkt`'s `link-target-at`). Mark Done on the engine applies `toggle-task-edits` directly (no snips). Kept `text%`-only, going with it: `markdown-document?`, `markdown-editable?` and `markdown-note?` (the view toggle, folds, snips; F2's `md-fold.rkt` still gates on `markdown-editable?`), `markdown-link-at`'s Source-view line parse, `md-view.rkt` (the two views), Export in the toolbar (G1). Tests: `tests/md-engine-commands-test.rkt`, 41 cases: the list, table and format cases of the three `text%` files (all but the Source view, the Racket-tab scoping and the pure table-model checks) on a note opened in the engine, driven and read through `rackmac/api` and keys sent to the engine's view, plus Mark Done's heading keyword and Promote/Demote. Left for the switch: `library/drop-link.rkt`, `library/wiki-ui.rkt` and `paste-table.rkt` still ask for `'markdown-mode`, and a person's shortcut overrides for `markdown-mode` do not reach `markdown-engine-mode`'s keymap. Sweeps: 192 of 192 with the engine off and with `--engine` | F1 to F3 name styles, folds and checkboxes, not these commands; done first, they make F smaller and work on both engines | now; not beside F1 to F3 (`md-view.rkt`) |
| 3 | **E1**: code files on the engine (coloring as `mark` decorations, off the GUI thread) **As built (2026-12-17, branch `claude/e1-code-files-811f1d`, not merged):** *Languages:* `lang-code-engine.rkt` makes an engine Language for every code Language (prog-mode and below: Racket, Scribble, Pollen, an extension's) as it is registered, as its **child** (`racket-engine-mode` under `racket-mode`), labelled as the parent was (the text% ones now say "(old editor)"); a claimer (setting `text-engine-code`, default `engine-default`) sends their files and generated tabs there (the Scratch Pad too). Unlike Markdown (a sibling plus `share-user-entries!`), a child keeps every chain-based gate with nothing renamed: the code keymap and Run (`#:mode 'racket-mode`), Toggle Comment and the line commands (`prog-mode`), a person's shortcuts and toolbar entries, the locals. Per-Language settings are keyed by name, not by chain, so each child also calls `share-user-entries!` and `publish-settings.rkt`'s `publish-setting` reads a Language's values under `mode-user-twin`'s name (a Scribble file's output folder set for `scribble-mode` reached no engine tab; `publish-settings-test` found it). **G folds it** by merging each child's parts (codec, kind `'code`) into its parent, which keeps the familiar name, and drops the children's `share-user-entries!` and `publish-setting`'s use of `mode-user-twin` with them. *Audit of what a child inherits (lead's check):* the text% highlighter (`find-highlighter` walks the chain; Scribble's and Pollen's would read the engine's text and style the empty text%): overridden by a no-op in the child. `#:on-enable`/`#:on-disable`: none on prog, Racket, Scribble or Pollen, and `set-mode!` runs only the Language's own. Keymap commands: Run Selection/Document read `buffer-string`/`selection-string` (engine-aware), `scribble-newline` edits through the seam and its gate now walks the chain. Locals (`comment-start`, `indent-string`, `runs-in-app`, `wrap-lines`) are data; no `link-at` or `restyle-edit`. Not audited: an extension's own code Language whose keymap or on-enable sends text% methods. *Coloring:* a state field of `text-style` marks for documents of kind `'code` (`text-engine/code-colors.rkt`), fed by a worker thread on a snapshot (`code-worker.rkt`), as spell check is; the worker builds the new decoration set, so the GUI thread only maps it through the edits made meanwhile, and the view re-sweeps only the windows each batch restyled. The seam for a parser per Language (owner question 10) is `code-colorers.rkt`: `register-code-colorer!` and a colorer protocol (text, regions, old marks, emit!); the light colorers are an incremental `lexer-colorer` (racket-lexer: restart and stop at line starts no old or new token crosses; uncolored tokens holding a line break kept as invisible `'plain` marks) and a `whole-text-colorer` that restyles only the window that differs (Scribble's and Pollen's scanners). Racket's token keys are `highlight.rkt`'s `racket-token-key`, shared by both editors. A file over `large-file-threshold` (500k characters) opens uncolored with the large-file message, as on text%: buffer%'s `large?` now measures the engine document on an engine tab (it measured the empty text%), and the colorer is none for such a tab. *View:* code face, unwrapped and scrolled sideways (Scribble and Pollen wrap at the view's width, as on text%); no gutter, as today. *Outside E1's files, approved by the lead:* `buffer.rkt` (engine claimers are a list), `text-engine/document.rkt` (the code face and layout by kind; not `doc-dispatch!`), `text-engine/view.rkt` (`=` to `eqv?`: a decorated unwrapped view crashed), `lang-engines.rkt` (new; `editor.rkt`'s loader points at it), `app.rkt` (one require); after the lead's review: `commands.rkt` (Save As's Language, `save-as-mode`), `buffer.rkt`'s `large?`, `text-engine/layout.rkt`'s `text-style-runs-update` (its own commit: a restyle that changes no length shares the runs past its windows; `layout-row` and `make-row` untouched), `rackmac-text/rangeset.rkt` and `decorations.rkt` (`rangeset-remove-starting`, `decoration-set-remove-starting`: O(log n + k), with a property test in `layer3-test`); not asked first: `publish-settings.rkt` (one line, above). *Review fixes (the lead's review, 2026-12-17):* a recolor ran to the end of the text after every edit, for three reasons, all fixed: the colorer's next-line-start cache began valid for every offset; a blank-space token holding a line break and the next line's indentation carried the stop a line further at each line; and, once stops fired, a pass could restart before the last stop over an old mark ending exactly there and repeat for ever (a pass now never restarts before the last stop). A test asserts where a recolor stops (one line). A pass copies a 64K window of text from its restart, growing fourfold when lexing nears its end, not the rest of the file. The worker replaced a window's marks with `decoration-set-filter`, O(n), 250 ms per batch on 5 MB on the OS thread the GUI shares; it now removes them in O(log n + k). Save As keeps a code tab in the engine (`save-as-mode`: a tab in an engine child of the file's Language stays in it, and the claimers' child is taken; Markdown's engine Language, a sibling, is not, since it does not take over a plain-text document on a mode change). Choosing an engine code Language for a text% tab moves its text into the engine. Smaller: a Language change inside an edit group waits for the group's end; only a job's own final batch ends it; a colorer that raises clears its regions' marks; a code Language with its own highlighter and no colorer stays on text%; an extension's code Languages take their colorer and shared entries with them (Pollen registers its colorer with its Language). *Measured (tests/code-engine-test.rkt, a 5 MB file of racket/base's source, 182k colored tokens, typed as a person types: a keystroke, then 50 ms of the event loop with a 2 ms heartbeat, so the worker runs and its batches are applied):* the whole file colored about 3.2 s after typing began (40 keystrokes meanwhile); while it colors, a keystroke 11 to 12 ms median, 16 to 24 ms max, and the GUI held up to 127 to 150 ms (cause unverified: applying a large batch or a GC); once colored, a keystroke 12 to 15 ms median, 144 to 150 ms max, the GUI held at most 3 to 8 ms between keystrokes, and a keystroke's line colored again 37 to 41 ms after it (median; 20 ms is the idle delay; about 170 ms max). The test's bounds: keystroke median 20 ms, keystroke to colored median 200 ms. **The keystroke maximum is over 50 ms:** what remains per keystroke is O(runs): `text-style-runs-update` copies every run after the edit into a new vector of shifted runs (182k on this file), and the GC that follows; the colorer stop fix and the sharing for coloring results do not help a keystroke, which changes the length. **Open follow-up: a lazy run index after F5** (runs that shift by an offset kept per index range, so an edit costs O(log runs); it changes `make-lay`'s `#:styles`, which F5's row code reads). The colorer asks the string it lexes, not the rope, whether a token crosses a line and where the next line starts (an edit at the start of a 1 MB line stays linear: tested). Why: the same code took 2.4 to 2.9 s for the first coloring all morning, then 26 s in every run late on 2026-12-17, nearly all of it in `rackmac-text/rope.rkt`'s `text-offset->line` (four calls per token, each scanning up to a 1 KB chunk); the cause of the jump is unknown: **open, for the lead** (other users of the rope's line lookups may want a look; `rope.rkt` not changed here). Fuzzes of 1,000 seeds of random edits (one with edits made while a job runs, one with a 48-character window so the window grows) agree with a fresh lex of the whole text (the test keeps 30 rounds). *Also open:* choosing Markdown's engine Language for a plain-text engine tab (Set Language) leaves a plain-text document in it (not E1's; found while fixing Save As). *Tests:* `tests/code-engine-test.rkt` (claimers, a .rkt, a Scribble and a Pollen file, commands, read-only, Scratch Pad, plain-to-code, Save As, Racket chosen for a text% tab, where a recolor stops, a long line, a raising colorer, a highlighter-only Language, a Language change in an edit group, Pollen's unload, 5 MB). Tests that built a code tab with `text%` calls now go through the seam (`editing`, `generated-tabs`, `lang-scribble`, `lang-pollen`, `md-copy`, `md-format`, `md-lists`, `p0-regression`, `show-definition`, `status-bar`, `shortcuts-file`, `ui-harness`'s code rendering waits for the colors), read coloring through the engine's marks (`files`), or expect the "(old editor)" labels (`vocab`). Sweeps after a full compile, on this branch (2026-12-17, after the review fixes): 82 of 82 affected files with the engine on and 82 of 82 with `--text%` (the 71 earlier, plus the tests that use Save As, `large?`, decoration sets or the runs update, and `files`, `shortcuts-file`, `toolbar-layout`, `settings-file`, `init`); `rackmac-text/tests` 41 of 41. Not checked in the running app. | the largest set of tabs after plain text; with it, Scribble, Pollen and text-first files can follow | now |
| 3 | **E3**: one-line text fields on the engine's state. **By the Wave G map, already delivered in effect** (`field-model.rkt` is a `rackmac-text` state and `text-field-control%` is what Settings, the pickers and library search use; #536); close it, or narrow it to "the engine's single-line view replaces the field's drawing" | no native `text-field%` is left in the code | closed unless narrowed |
| 4 | **E2**: splits, two views of one state; the current view replaces the global current buffer **As built (2026-12-17, branch `claude/e2-splits-d71ed3`, not merged; three commits, `document.rkt`'s on its own):** *View ▸ Split* (`frame.rkt`) puts the current document's view and a second view of it, one above the other, in a panel in the tab's place; the tab strip lists the document once; the split is kept per document across tab switches, and both views are released when the tab closes or its document is replaced. *View ▸ Close Pane* closes the focused pane; the other stays, active, with its own caret. Neither has a shortcut. Split is offered only for a document that keeps several views (the engine's); a Docling page is refused with a message ("A Docling page can't be split."), not disabled as §5.1 point 6 says, because its edit guard and Backspace handler act on one page view. *Per pane* (`text-engine/view.rkt`, outside `doc-dispatch!`; §5.1 point 4): the shared state's selection and Markdown's Formatted/Source are always the active view's, the one last clicked, typed in or focused. An inactive view keeps its own selection, mapped through each change, and draws from `(view-state)`. For plain text and code that is the shared state. For Markdown it is the shared state with the pane's own selection, and its own Formatted/Source when that differs (`document.rkt`'s `markdown-deriver`), so the inline markup Formatted shows around the caret (`md-inline`) follows each pane's own caret. Text, decorations (code colors, spell marks, Find's matches, extensions' marks) and the structure field are read from the shared state, never copied. The derived state is made lazily, when the pane draws or is read, and the view's text-style runs are carried from one derived state to the next with the composed changes. Re-applying the pane's view after a shared change builds nothing unless the text or the parse changed: `md-engine-styles.rkt`'s `build` keeps its last result per view, compared by `eq?` on the parse and the text, held by an ephemeron on the parse, and forgotten on `'document-styles-changed`, `'setting-changed` and `'theme-changed`. So spell check's, Find's and extensions' marks, a heading's hover and caret moves rebuild nothing. A click, a key or focus in an inactive view calls `on-activate` before the view acts; the mouse wheel only scrolls it. An inactive view asks no hover handler, since one may dispatch (a heading's triangle) and an inactive view never does. Scroll was already per view. *Activation* (`text-engine/document.rkt`: only the view field and its users): `make-view` adds a view (a second starts inactive, with the active one's selection and view); `set-active-view!` swaps them in one transaction that changes no text, so no undo step, no modified flag, no `'text-changed`, no change watcher told (it runs `'status-changed`; with a view switch, the tab's `'markdown-view` local and `'markdown-view-changed`); `release-one-view!`; Word Wrap and theme/zoom reach every view. **While an edit group is open** the switch and the release are refused (`release-one-view!` answers `#f`); an inactive pane then drops the click or key that asked (it never dispatches), and Close Pane is dimmed, or says so when run. The group code itself is untouched (#558's). `current-view` keeps its name and means the active view (no rename to `active-view`). Undo is one history per document and lands in the pane where it is chosen. *Current buffer* (`editor.rkt`): `current-buffer` is unchanged. The window shows one tab at a time, so the focused pane is always a view of the current tab, and the seam's selection is the active view's. A new `current-view` reads the current document's active view. No new public hook and no `call-with-current-view` (§5.1 point 5 and the API names are left for later). `frame.rkt`'s unused `measure-lead` read is dropped; `buffer.rkt`'s remains (not this row's file). *Tests:* `tests/split-view-test.rkt`. Panes are activated through a real `on-event` button-down (keyboard focus through `on-focus` is checked once). An open edit group: a click and a key in the other pane change nothing, Close Pane is dimmed and refused, the document refuses the release, and after the group the switch works. Hover: the pointer over an inactive pane dispatches nothing, over the active one it does. The memo: with the panes in different views, a Find change and a hover call no `build`, an edit does, and after a theme change a mark change does. Scrolling: the wheel scrolls the other pane without focusing it; each pane's top is its own; an edit above the other pane's top keeps it on its text. Split leaves the keyboard in the pane that was there; a reload with a split open attaches a new document, releases the old one's panes, shows one pane, and can split again. Plain text: one tab, one document, two views; an edit in one pane shows in the other and maps its selection; activating a pane adds no undo step, sets no modified flag, runs no `'text-changed` and tells no watcher; a click in the other pane activates it before placing its caret; Undo across panes lands in the pane chosen; the seam's selection and edits are the focused pane's; closing the focused pane (either one) leaves the other active with its own caret; a tab switch keeps the split; closing the tab releases both views. Markdown: each pane keeps Formatted or Source, the status and View's checkmark follow the focused pane, an edit shows in both, each pane's kept runs equal a fresh sweep of the state it draws, and the Source pane draws with its own selection. Code: after a split, one edit starts exactly one coloring job (request transactions counted through a watcher), and it finishes. Docling: the page is on the engine, Split is offered, and running it is refused with the message. Under `--text%`, a tab not on the engine cannot split. *Measured headless* (`set-current-buffer!` and the commands on a hidden window, a Markdown note, 5 edits averaged, a busy machine). With both panes in the same view, an edit costs about what it does unsplit: 2, 10 and 28 ms at 10, 100 and 300 KB. A caret move in the focused pane costs about 1 to 4 ms including the other pane's styles. **With the panes in different views, each edit restyles the other pane's note whole** (lazily, once per frame drawn): about 10, 60 to 75 and 175 ms at 10, 100 and 300 KB. Spell, Find, extension marks, hover and caret moves no longer rebuild (the memo). Making an edit's restyle incremental needs `md-engine-styles.rkt` to update a detached value: a follow-up. *Not checked in the live app:* the panes' look and the 2 px gap; focus moving by click and keyboard in a real window (tests call `on-focus`, `on-event` and wheel key events); both panes draw a caret (an inactive pane's is not dimmed). *Known gaps:* no command moves the keyboard between panes; hovering in the inactive pane shows no link target, pointing hand or heading triangle (it asks no hover handler), though a Command-click works (the click activates the pane first); a mouse event that is not a button (motion, the wheel) never activates a pane, so a drag that begins in the other pane begins with its click; `md-engine-styles.rkt`'s older `spec-cache` (role stack to specs) is not cleared when the style sheet changes, which is before E2 and not fixed here; the rebase onto `main` after #558 merges is still to do. *Left for later:* a draggable divider; folds keyed by view (§5.1 step 3: Markdown's folds are in the shared state, so folding in one pane folds both); Find's current match per pane; the `current-view-changed` hook; Docling and `.docx` splits; two different documents side by side (owner question 3). *Also changed:* `text-engine/md-engine-styles.rkt` (the `build` memo, with the lead's yes; F1's file, no running piece); `tests/menu-kinds-test.rkt` lists Split and Close Pane as lit by the split state (`environment`, and its volatile labels). *Results* (after the lead's review fixes): the full compile line is clean; 53 test files that exercise the changed files (`doc-style`, `docx-theme`, `lib-index`, `surface-themes`, `task-heading`, `change-banner`, `docx-view`, `docx-view-edit`, `find-highlight`, `find-row`, `table-grid`, `table-document`, `split-view`, every `text-engine-*` and `md-engine-*`, `docling-edit`, `docling-edit-law`, `docling-view`, `code-engine`, `menu-kinds`, `toolbar-kinds`, `icons`, `seam`, `extension-api`, `document-surface`, `vocab`, `no-emacs`, `context-menu`, `recovery-engine`, `workflow`, `md-view`, `status-bar`, `session`, `lang`, `palette`, `md-format`, `md-tables`) pass with the engine and with `--text%`. The full sweep was not run. | §2.5 item 4; D3's design is merged | now; not beside E4 (`frame.rkt`) |
| 4 | **G1** _(to file)_: print, zoom and PDF export from the engine; the 4 `text%-document?` gates (Print, Zoom In, Out, Reset) become capability checks and `text%-document?` goes (`commands.rkt`, `pdf-export.rkt`, `document-kind.rkt`, `text-engine/view.rkt`, `text-engine/layout.rkt`). Opus. **As built (branch `claude/blissful-herschel-6da779`, not merged):** *Zoom:* `text-view%`'s `set-font!` drops the per-character widths, the layout and the row index, keeps the top on the row holding its text and draws the next frame whole; the engine's document answers `'theme-changed` (which the zoom commands run) with the font at the new size (`engine-view-font`, one `font%` per size, so the same size is no relayout), and Markdown's `text-style` sizes, multiples of it, scale with it. *Print and Export as PDF:* `view.rkt`'s `paint-state-pages!` lays the state out at the page's width less its margins and draws it a page at a time with the view's own row painter (moved out of the class, so the screen and paper share it): the light appearance's ink at 12 pt (`engine-print-font`, as a `text%` export prints), no caret, selection, Find's matches, misspellings or gutter (F0b: mark-styles print); a row never splits, and one taller than a page gets a page of its own. An engine tab's Export as PDF draws its live state (`export-engine-pdf!`; the footer as before; no hidden `editor-canvas%`, which stays only for tabs still on `text%`), and its Print draws on a `printer-dc%` made at 100% (racket/gui's default page setup prints at 80%, and its Cocoa printer needs the scale as floats: an exact `1` raised). *Gates:* `zoomable-document?` (the `'zoom` capability: `buffer%` and the engine's document) on Zoom In, Out and Actual Size; Print sends every document `print-document!` (`buffer%` gained one: `text%`'s own print); `text%-document?` is deleted. Outside the row's files: `buffer.rkt` (capabilities, `print-document!`), `document.rkt` (its comment), `text-engine/document.rkt`, `tools/window-render.rkt` (`--zoom N`). Tests: `tests/text-engine-print-zoom-test.rkt` (zoom through the commands on an engine tab; the top kept; Markdown's headings scale; Export as PDF from a plain-text engine tab paginated and read back on Letter and A4, an empty note one page, pages exactly as many as the rows need; dark ink under the dark appearance; a Markdown tab's PDF with the body at 12 pt and the heading larger; the command; Print on a recording dc, at 100%); `text-engine-features-test.rkt` now expects zoom on both engines. Checked by hand: `racket tools/window-render.rkt --set text-engine-plain-text --zoom 4` draws the note larger and rewrapped (status 129%); a real `printer-dc%` records the pages (`end-doc`, which shows the print panel, not run). Not checked: the running app and the print panel. Sweeps after a full compile, on 22426c2 (with F0b): 193 of 193 files pass with the engine on and 193 of 193 with it off. | the only `text%`-only gates in the code base (the other 25 `text-document?` uses are already capability checks); `pdf-export.rkt` hosts a hidden `editor-canvas%` | now; not beside E2 (`view.rkt`) |
| 5 | ~~**F0**~~ **merged 2026-12-16** (`949642a`): `replace` decorations, widgets, proportional text; Markdown in the engine behind Settings → Experimental; TEXT-ENGINE-DESIGN §8 "Phase 4, F0" has the measurements, who owns which file, and the F1, F2, F3 and F0b briefs | done | done |
| 6 | **F1, F2, F3** side by side, behind Settings → Experimental (F0 says who owns `text-engine/view.rkt`); then F4, F5, plus **F5b** _(to file)_: the Docling Edit mode on the engine (`docling-edit.rkt`, `doc-text.rkt`, `docling-source-page.rkt`, `lang-docling.rkt`, `annotations.rkt`; Opus; F5 narrows to the Reading view) | §2.3 | after F0; F5b after F5 |
| 7 | **G5** _(to file)_: the derived-text mirrors go (`lang-docx.rkt`, `basic-document.rkt`, `lang-plain-text.rkt`'s save-as fallback, `docx-document.rkt`, `buffer-caret.rkt`; Sonnet), then **G** (one engine, `text%` removed; now a list of deletions and 42 reworded comments, Opus) | Wave G map | G5 after G2, D5b part 2 and F4; G after F1 to F5, F5b, G1, G2, G3, G5 **As built (2026-12-17, branch `claude/g5-mirrors-defed1`, not merged):** the `.docx` tab's `text%` is empty and locked: `lang-docx.rkt` no longer inserts the text and `docx-document.rkt`'s `mirror-to-tab!` is gone. `docx-document%` claims `own-text` (`document-capabilities`), so `buffer-text` reads the model (word count, Library index, extensions). The mirror's edit also fired `'text-changed` on the tab, which the word count's cache, autosave and the annotation watchers hear; `reproject!` now runs that hook itself (a test pins the word count after typing). `buffer-caret.rkt`'s `buffer-text` keeps its `(send b document-text)` branch only for tabs whose document is the `text%` itself (old-editor Languages); G deletes it with them. **Item 3 left for G:** the `basic-document.rkt` and `lang-plain-text.rkt` `mode-changed` fallbacks only run when a tab leaves its Language for another one, and their target is the tab's `text%` for that (old-editor) Language; no other path writes into a `text%`, so they go with those Languages. Tests: the docx, basic-document, word-count and seam files (53) pass with `--text%`; with the engine all but `code-engine-test.rkt` (a 5 MB keystroke-latency timing check, nothing of G5's; it failed twice, once alone, and was not compared against `main`). Not verified in the live app: a real `.docx` open in the window (typing, Library index after edit, print, export). |

Chrome steps 6 to 8 run beside, as before, when they share no file with a row above.

## Finishing the engine (plan of 2026-12-17)

**Where it stands.** On `main` at `9e4390c`: plain text (2026-12-16) and Markdown (2026-12-17, `a43c9e4`) open in
the engine by default; generated tabs, the CSV grid, printing, zoom and PDF export are the engine's. Sweeps on
`9e4390c`: 199 of 199 test files with the engine on and 199 of 199 with `--text%`. Still on `text%`: code files
(`prog-mode` and its children: `racket-mode`, `scribble-mode`, Pollen, Scratch Pad), the Docling Reading and Edit
views, the derived-text mirrors (`.docx` and the save-as fallback), and `text%` itself. 71 modules under `rackmac/`
still name `text%`, many in comments only (the Wave G map, TEXT-ENGINE-DESIGN §8).

**The pieces left, in waves.** Within a wave the pieces own different files and run side by side, each in its own
session and worktree from `main`. A piece's session may read any file; it edits only the files its row owns, plus its
own tests and its row of this table, and asks the lead before touching another row's file.

| Wave | Piece | What | Owns | Model |
|---|---|---|---|---|
| 1 | **E1** | Code files on the engine | `highlight.rkt`, `lang-scribble.rkt`, `lang-pollen.rkt`, `prog-mode`'s and `racket-mode`'s `define-mode`s in `modes.rkt`, new `lang-code-engine.rkt` and `text-engine/code-*.rkt` | Opus |
| 1 | **E2** | Splits: two views of one state; the focused view replaces the global current buffer | `frame.rkt`, `editor.rkt`'s current-buffer, new split code | Opus |
| 1 | **#558** | D1's follow-ups: filters that rewrite edits, a refused group restores markers, field values in a group | `api.rkt`, `text-engine/document.rkt`, `text-engine/view.rkt`'s `doc-dispatch!` only | Opus |
| 1 | **F4** (rest) | Spell check skips Markdown code and link targets on the engine; audit the remaining readers. **As built (2026-12-17, branch `claude/f4-readers-4f0a6a`, not merged):** a check takes the note's Markdown document with the snapshot on the GUI thread (`spell-engine.rkt`'s `markdown-doc-for`: `current-md-document` from the structure field, used only in `markdown-engine-mode` and when its text is the snapshot's length) and passes it to `check-text-mask`; the worker's mask also gets the chunk's offset (`spell-worker.rkt`'s `mask-chunk`; a one-argument mask still works), so code spans, code blocks and link targets are blanked as on `text%`, for the typing check and Check Document Now alike. The Markdown setting's description and comment no longer say spell check checks code. Test in `text-engine-spell-test.rkt` (prose and link text flagged; a code span, code block, link target and URL not; it fails without the document). **Audit:** already on the state or the seam, nothing to fix: the Outline (`headings.rkt`'s structure, S4), word count (`status-defaults.rkt` reads `buffer-text`), Find (`find-bar.rkt` reads the document's `document-text`; highlights are the engine's find marks), spell check (Phase 3), PDF export and Print (`export-engine-pdf!`, the engine document's `print-document!`; G1); the Library index reads files from disk. Not run: the running app. | `spell-engine.rkt`, `text-engine/spell-*.rkt` | Sonnet |
| 1 | **F5** | The Docling Reading view on the engine | `docling-view.rkt`, `docling-table.rkt` | Opus |
| 2 | **F5b** | The Docling Edit mode on the engine | `docling-edit.rkt`, `doc-text.rkt`, `docling-source-page.rkt`, `lang-docling.rkt`, `annotations.rkt` | Opus |
| 2 | **G5** | The derived-text mirrors go | `lang-docx.rkt`, `basic-document.rkt`, `lang-plain-text.rkt`'s save-as fallback, `docx-document.rkt`, `buffer-caret.rkt` | Sonnet |
| 3 | **G** | One engine: `text%` removed; the `--text%` sweep goes; 42 comments reworded. **Planned 2026-12-17; revised the same day (owner's yes, after Fable's review): {#584, T1, T2, L0} → K0 → {K, E-b, E-c} → {U, R, G9}, in "Wave 3: #584 and G" below** | everything left | Opus |

**Overlaps to watch.** E1 and E2 run together only if E2 stays out of `text-engine/view.rkt`'s drawing and E1 out of
`frame.rkt` (§2.3 Wave E). #558 owns `doc-dispatch!` in `view.rkt` and nothing else there; E2 adds a second view
over one state and may need `document.rkt`'s view list: E2 asks the lead before editing `document.rkt` while #558
is open, and #558 merges first if both need it. Chrome step 6 (E4, tabs) waits until E2 is merged (`frame.rkt`).
F5b starts when F5 is merged; G5 when F4 is merged (G5's row in the Wave G map); G when every row above is merged.

### The briefs

Each session starts from `main`, reads this section, its piece's rows in TEXT-ENGINE-DESIGN §8 (the Wave G map
names every module it moves), and the owner's rules in "Priority path" above: switch each kind as soon as its MVP is
merged, no `text%` compatibility, no trial gate. Tests go on the engine path; a switched kind's `text%` tests may be
deleted. Before handing back: compile everything (`raco make -j 4 rackmac/*.rkt rackmac/*/*.rkt rackmac/*/*/*.rkt
tools/*.rkt tests/*.rkt`; CI's line misses `ext/` and `text-engine/`), run **only the test files the piece touches or
that exercise its files**, both ways (`racket tools/sweep.rkt tests/a-test.rkt tests/b-test.rkt`, then the same with
`--text%`), commit on the piece's branch, and write an "As built" note in its row of the "Priority path" table.
**A piece never runs the full sweep:** several pieces run at once on one machine, and full sweeps side by side give
false failures (`scribble-preview-test` scans the machine's `ps`; several tests are timing-sensitive). The lead runs
the full sweeps, one branch at a time (below). A piece's session does not merge, push or delete branches.

- **E1, code files.** The code face, unwrapped, with horizontal scrolling; syntax coloring as `mark` decorations
  from `highlight.rkt`'s lexers over the changed lines, computed off the GUI thread on a snapshot (as spell check
  does: `spell-engine.rkt`, `text-engine/spell-worker.rkt`); indentation and Toggle Comment through the seam; the
  gutter, Run and read-only review as today. Generated tabs of the code Languages follow automatically
  (`claimed-engine-mode`, G2). **Done when** a `.rkt`, a Scribble and a Pollen file open in the engine by default
  with coloring, gutter, Run and review; typing in a 5 MB code file does not wait on the lexer; both sweeps pass.
  Open for the owner (plan question 10): light code support, or a real parser per code Language later? Build the
  light one; leave a seam for a parser.
- **E2, splits.** View ▸ Split shows one document twice; an edit in one appears in the other; each pane keeps its
  own caret, selection, scroll and Formatted/Source choice (owner, D3); Undo is one history per document (owner,
  D3); closing one pane leaves the other. No command reads a "current buffer" that is not the focused view's.
  Design: TEXT-ENGINE-DESIGN §5.1 (D3, merged). **Done when** those hold on plain text and Markdown, and both
  sweeps pass.
- **#558.** Issue #558's three items: (1) `doc-dispatch!` passes the filtered transaction on, and `rackmac/api`'s
  contract allows a filter to rewrite; (2) a group refused at its end tells watchers the inverse of its composed
  change set, so markers return (test: a refusing filter leaves a marker where it was); (3) the group's closing
  transaction carries field values, so `set-buffer-field-value!` works inside a group. **Done when** the issue's
  tests pass both ways and it is closed by the merge.
- **F4, the rest.** On the engine, `spell-engine.rkt` masks only web addresses (`check-text-mask` gets `#f` for
  the document): give it the note's Markdown document from the structure field (`buffer-structure`), so code spans,
  code blocks and link targets are skipped as on `text%`; then audit the readers §2.3 lists for F4 (outline, word
  count, Library index, Find, spell check, PDF export, print) and record which already read the state (the Outline
  by S4, Find and spell by Phase 3, PDF and print by G1; the Library index reads files) and fix any that do not.
  Then the Markdown setting's description (`lang-markdown-engine.rkt`) drops "spell check also checks code".
  **Done when** a misspelled word in a code span is not underlined in an engine note; both sweeps pass.
- **F5, the Docling Reading view.** Today a locked `text%` with a label gutter, paragraph spacing and `table-snip%`
  (1,403 lines). It moves onto the engine's view with F1's style machinery and F0's widgets (a table as a widget),
  or gets a view of its own if F0's measurements say so (§8 "Phase 4, F0"). **Done when** a Docling file reads as
  today in the engine, with its gutter labels and tables; both sweeps pass.
- **F5b, the Docling Edit mode.** `docling-edit.rkt`'s head and source snips become widgets or `replace`
  decorations; `editor-blocks` reads the state; `doc-text.rkt`, `docling-source-page.rkt`, `lang-docling.rkt` and
  `annotations.rkt`'s Docling fill follow. After F5.
- **F5+F5b as built** (branch `claude/f5-docling-reading-2d0ceb`; one piece by the lead's decision of 2026-12-17).
  *The finding that merged them.* The brief assumed a locked Reading view separate from an Edit mode. The code
  has neither: the Docling page is one editable `text%` (only a schema newer than the mode reads is read-only).
  Reading and Structure differ only by the `docling-show-labels` setting (the label gutter, page furniture,
  text inside pictures), and "Edit mode" is `docling-mode`'s `edit-guard` and `restyle-edit` on that same `text%`.
  The document's state *is* the `text%`'s snips: a head snip starts every paragraph and carries its block, join
  snips carry the runs, break snips are line breaks inside an item. Save, Rerender, Show JSON, leaving the
  Language, comments, Check Conversion, the Outline and Go to Page all read the blocks back out of those snips
  (`editor-entries`). `docling-view.rkt` also holds the editing commands (format, split, merge, set type, move)
  and the comment edits, and 16 of the 24 Docling test files drive the `text%` directly. So the Reading view
  could not move alone: one tab would have had to be both an engine document and a `text%` with snips.
  *The view decision:* one view, the engine's `text-view%`, no view of its own (as F0 decided). The page's look
  is decorations: heads, breaks and floats (tables, pictures, key-value regions) as `replace` decorations,
  run styles as `text-style` and `mark-style` marks, paragraph spacing and the Structure labels as `line-style`s,
  list indents as the new `line-layout`. What the core lacked was added, additively: `line-layout` (indent,
  hanging indent, alignment) and a replace kind with `#:size` (a unit drawn as a box of its own height).
  *Merge point.* `9317c07` is a safe place to stop: the core additions (`69cfb28`, `28c335d`) plus
  `tests/text-engine-row-geometry-pin-test.rkt`, which pins a Markdown note's rows (700 and 320 px, wrapped and
  not) to what the pre-F5 `layout.rkt` drew. Rows without a `line-layout` or a sized box stay byte for byte as
  before. Main keeps working there: Docling is still on `text%`. One more `layout.rkt` change comes *after* the
  merge point: `5acee12` stops rounding a `line-layout` indent. It too changes only rows with a `line-layout`,
  and the pin test still passes. E1 never made contact, so no split of `layout-row`/`make-row` was agreed.
  *What changed after it* (`faec70f`..`83a1c74`). The engine is Docling's only page: there is no `text%` path and
  no switch. `RACKMAC_TEXT_ENGINE=0` (`sweep.rkt --text%`) changes only plain text, as the "switch at MVP, no
  compatibility" rule asks.
  - **The page is engine state.** `text-engine/docling-page.rkt` holds the page field: entries (the blocks), units
    (a head, join, break or float on each position that stands for one), options (Reading or Structure,
    furniture), and the decorations built from them. A transaction filter is the edit guard. Typing in a run is
    allowed; typing that would break an item's shape is refused, and a stray line break becomes a space. The
    caret never rests before a head. Positions match the old `text%` (a head is one character, a join one space),
    so the commands' arithmetic did not change.
  - `text-engine/docling-kinds.rkt` holds the replace kinds (head, rule, table, picture, key-value) and the label
    gutter's margin labels. A float right after its head is one replace from the head through it, since layout
    joins replaces that touch.
  - `text-engine/docling-document.rkt` (`docling-document%`, the tab's engine document) has two jobs:
    `backup-source` returns the JSON, so recovery restores the file and not the page's words; `lang-docling`
    registers the restorer.
  - **Ported to the page:** `docling-view.rkt` and `docling-edit.rkt` (the commands read and write the entries;
    each is one `page-edit!`, so one undo step) and `docling-table.rkt` (a grid drawn and measured for a replace
    box). Also `lang-docling.rkt` (the Outline is a headings provider refreshed on `'text-changed`; Go to Page;
    Show JSON) and `docling-source-page.rkt`.
  - **Removed:** `picture-snip%`, `kv-snip%` and every head, join and break snip.
  - **Additive outside Docling:** `rackmac-text/state.rkt` exports `transaction-with-selection` (a filter that
    moves the caret); `layout.rkt`'s indent is no longer rounded (`5acee12`); `view.rkt` is untouched.
  - **Not touched:** `annotations.rkt` (its session store is format-neutral, and Docling fills it from the entries
    as before) and `doc-text.rkt` (Markdown's checkbox and fold snips still need it). Its `head-snip<%>` interface
    now has no implementer; delete it in G.
  - *Tests.* All Docling tests now drive the page's engine document through `tests/docling-page-util.rkt`:
    - `pg`, `page-string`, `page-chars`, `page-caret` and `style-at`, for the text and its styles;
    - `page-view`, a headless `text-view%` per width, for `x-of-pos`, `replace-seg-at`, `page-rows`, `text-top`
      and `row-starts`.

    No test file was deleted: none tested only `text%`. What the checks now measure:
    - "Locked" is `read-only-reason`; the `text%` stays locked behind an engine tab by design.
    - Structure's labels sit in the left margin, so the text moves right only when the margin is too narrow, and
      Reading and Structure keep the same x and line breaks.
    - Backups hold the JSON.
    - The large-file case only checks that the page opens; the engine has no coloring limit.
    - `menu-kinds-test` selects through `set-buffer-selection!`.

    Results, both with the engine and with `--text%`:
    - at `83a1c74`, the named set passes 61/61 (`docling-*`, `doc-style`, `recovery*`, `text-engine-*`,
      `md-engine*`, `table-docling`, `docx-*`, `extension-api`, `toolbar-kinds`, `menu-kinds`);
    - a second set of 23 that reach Docling, comments, find, the outline, export, menus or the seams passed 22.
      `seam-test` found `'measure-changed` in the hook table with nothing running it (the old page ran it).
      The entry is removed from `hook-names.rkt`. `frame.rkt`'s listener for it is now never called; it is E2's
      file, so it is left for E2 or G. `seam-test` and `extension-api` then pass;
    - `rackmac-text/tests` pass under `raco test`.

    The full sweep was not run.
  - *Visual check.* `tools/docling-render.rkt` draws the engine page. Against `1ec73b3`'s `text%` render, the
    2305.03393 page and the formatting fixture read the same, with small differences: a smaller top inset, lines
    about 3 px taller, a slightly deeper bullet indent, and the caret drawn in renders.
  - *Regressions against the `text%` page:*
    - superscript and subscript sit on the baseline (only their size changes);
    - open pages are not redrawn when the style sheet changes (they are on the next edit or rerender).
  - *Left for later:*
    - the spacing differences above;
    - the design docs still describe the snips (history; reword them in G).
  - *Unverified:* the live app was not driven. The real mouse path is untested: the tests call the view's
    `click-replace!` directly. Tables, pictures and key-value regions are now one replace from the item's head, so
    a click, the caret and selection around them in a real window need a look before the engine counts as
    "working". Keystrokes and scrolling in a real window were not tried either; only tests and headless renders
    back this up.
  - *Review fixes* (the lead's review of `824d097`; commits `3441cfd`, `1435129`):
    1. **Formatting rewrote whitespace** (also on main). `format-runs` in `docling/format.rkt` dropped the
       character before and after the selected words as the join, whatever it was. A run now splits only at a
       plain U+0020. Next to a tab, a no-break space or a line break, the formatted part widens to the nearest
       plain space, so the character stays. Tests: `docling-format-test` (headless) and `docling-linebreak-test`
       (bold after a soft return, saved).
    2. **Fix This dropped text past a soft return** (also on main). `docling-map-paragraph!` wrote the `"\n"` a
       break reads as into the page, past the guard, and the tail lost its head at save. It now maps each span
       between breaks, so a break's position and unit are never written. Test: `docling-check-test` (a flagged
       paragraph with a soft return, fixed, saved, one undo). The new tests fail without the fixes.
    3. **Not this piece's, reachable from Docling:** an edit group skips the transaction filters, and a refused
       group leaves annotation and marker shifts behind (`text-engine/document.rkt` `apply-tr!`; #558 item 2). An
       AI patch hunk that touches a join, a head or a table goes through that path on a Docling page.
    4. **Backspace's join acted on the front tab.** The guard now passes the state and the head's position. The
       handler joins on the tab whose page that state is, and only when its caret is just after that head, as
       Backspace leaves it; any other delete of a head (a script's) is only refused. Test: `docling-edit-test`
       (two tabs; a script delete on the background tab joins nothing; Backspace's edit joins there only).
    5. `frame.rkt`'s `'measure-changed` listener is removed, and `DOCLING-MODE-DESIGN.md` and `TRACKS.md` say so.
       `buffer.rkt` and `frame.rkt` still read the `measure-lead` local, which nothing sets now (always 0): E2 or
       G may drop it.
    6. **Performance.** The page field keeps a units generation (`state-units-gen`): it moves on a reset, added
       units or undo/redo to another node, never on typing.
       - The comment scan (`page-comment-key`) runs only when the generation moves.
       - The Outline refreshes on a new `'docling-headings-changed` hook, run when the generation moves or the
         edit at the caret is in a title or heading. Before, it ran on every document's `'text-changed`,
         Markdown notes included.
       - What is left: a script's edit of a heading's words away from the caret shows in the Outline at the
         next structure change.
    7. **Typing over a selection the guard won't delete** (one crossing a join, a head or a table) now inserts the
       typed text at the selection's start and leaves the selection's text, as on `text%`, instead of being
       refused whole. Test: `docling-edit-test`.
    Results at `1435129`: both sets (84 files) pass with the engine and with `--text%`; the full compile line is
    clean. The full sweep was not run.
- **G5, the mirrors.** The tab's `text%` stops holding a copy: `lang-docx.rkt` (derived locked text),
  `basic-document.rkt`'s and `lang-plain-text.rkt`'s save-as fallback (a target that is not a `text%`),
  `docx-document.rkt`'s text methods read the model, `buffer-caret.rkt`'s `buffer-text` loses its `text%` branch.
  After F4.
- **G, one engine.** Planned in detail on 2026-12-17 as six pieces: "Wave 3: #584 and G" below.

### Wave 3: #584 and G (planned 2026-12-17, lead)

**The inventory, on `main` at `55fd3c0`.** Re-run it before each piece: `zsh "<notes>/G-inventory/inventory.sh" <out-dir>` from
the repo root, where `<notes>` is the lead's shared notes folder
(`~/Library/Application Support/Claude/side-session-notes/local_e2774e42-7640-4dd4-82a3-a8eded2715ed`). It writes
`textmethods.txt`, `sends.txt` (every send of a `text%` method name, with its receiver), `textpct.txt`,
`appfiles.txt` (the 96 app modules G touches), `owners.txt` (each one's piece, from `owners.py`, which holds the rows
below) and `tests-all.txt` (the 96 test files); the lead's run is in `G-inventory/out/`. "A tab" in the counts is the
receivers `b`, `tab`, `b2`, `big-note`; a piece reads its own hits, since a `document<%>` (an engine, `.docx` or
table document) keeps `get-start-position`, `set-position`, `insert` and the rest, and a send to one is not G's.
- `grep -rl 'text%' rackmac --include='*.rkt'` finds **74 modules**; about 45 lines name it in code, the rest in
  comments. The literal grep is not the work: `send` is late-bound, so a `(send b insert …)` left on a tab that is no
  longer a `text%` compiles and fails only when it runs. **Every piece greps by method name**, with the names Racket
  gives: `racket -l racket/base -l racket/gui/base -l racket/class -e '(for ([m (interface->method-names
  (class->interface text%))]) (displayln m))'` (259 names), for `send`, `send*`, `send/apply` and `dynamic-send`,
  with a variable receiver and with an expression receiver (`(send (current-buffer) …)`).
- **About 1,630 such sends**, 904 of them to a tab (`b`, `tab`). In `rackmac/`: 33 modules send a tab a `text%`
  method. Leaving out the modules G deletes, what app code still sends a tab is `is-modified?` (17) and
  `set-modified` (9), which stay, as the tab's own (below), and about 30 selection and edit sends (`get-start-position`,
  `set-position`, `insert`, `position-paragraph`, `erase`, `clear-undos` …) in `editor`, `recovery`,
  `recovery-worker`, `session`, `buffer-caret`, `buffer-api`, `lang-code-engine`, `library/outline`, `ui/find-bar`,
  which go through the seam. In `tests/`: 82 files send a tab 662 `text%` methods (59 files more than
  `is-modified?`/`set-modified`), and 81 files name `text%`, `new-text%-tab!`, `RACKMAC_TEXT_ENGINE`, the three
  engine settings or "(old editor)"; together **96 test files**.
- **The rest of the old editor:** `editor-canvas%` (`frame.rkt`'s `context-canvas%`, `pdf-export.rkt`'s hidden
  canvas), `snip%` subclasses (`md-checkbox`, `md-fold`, `md-front-matter`, `doc-text`, `buffer`), `style-delta%` and
  `style-list%` (`strike`, `md-strike`, `md-style`, `highlight`, `theme`).
- **Where a tab's `text%` can still hold text** (the entry points; each needs an engine target or goes):
  1. the six old-editor Languages, "(old editor)": `text-mode`, `prog-mode`, `racket-mode`, `markdown-mode`
     (`modes.rkt`), `scribble-mode` (`lang-scribble.rkt`), Pollen (`lang-pollen.rkt`);
  2. the switch: `RACKMAC_TEXT_ENGINE` and the settings `text-engine-plain-text`, `text-engine-markdown`,
     `text-engine-code` (their claimers), `sweep.rkt --text%` and `--engine`;
  3. a code Language with only a `#:highlighter` (`lang-code-engine.rkt`'s fall-through): #584;
  4. **live paths, not old-editor Languages:** Docling's `give-back-text!` (`docling-view.rkt`: a file that does not
     parse, Show JSON) and the table's `show-as-text!` (`lang-table.rkt`: a quote that never closes, a workbook);
  5. the `mode-changed` fallbacks that put the text into the tab's `text%` when it leaves a Language
     (`basic-document.rkt`, `lang-plain-text.rkt`, `lang-table.rkt`);
  6. `new-buffer!`'s and recovery's `text%` branches, `pdf-export.rkt`'s hidden canvas for `text%` tabs;
  7. tests: `new-text%-tab!` (`editor.rkt`, tests only);
  8. **a Language neither registered with an engine nor claimed** (found in T2's review, 2026-12-17):
     `tab-engine-for` (`editor.rkt`) and the claimers give the engine only to registered or exactly claimed modes, so a
     non-code Language an extension or a test defines (a child of `text-mode` or `markdown-mode`) still opens on
     `text%`. The inventory's test list missed `annotation-panel-test`, `toolbar-test` and `run-code-only-test` for
     this reason (given to T2). G6 makes every Language's tabs the engine's (a child inherits its parent's engine).
- **Mode names:** the old names are used far more (`markdown-mode` in 29 modules and 64 test or tool files,
  `text-mode` in 27 and 50; `markdown-engine-mode` in 10 and 15) and are saved by name (`toolbar-file.rkt`'s entries,
  shortcut overrides, per-Language settings). **So the engine Languages take the old names** (E1 already said so for
  code: each engine child folds into its parent). Labels lose "(old editor)": Plain Text, Code, Racket, Markdown,
  Scribble, Pollen. `share-user-entries!`, `mode-user-twin` and `publish-setting`'s use of it go. Nothing saved needs
  migrating.
- **Renaming flips old-name checks.** Once the engine Languages take the old names, every `(eq? … 'markdown-mode)`
  or chain check that meant "the `text%` Language" means the engine's: `md-format.rkt:276` would run the `text%`
  checkbox path on an engine note. G6 reads every use of an old name before the rename and fixes those.
- **The modified flag** (superseded by the revision below: the document owns it): the tab keeps it. `buffer%`'s `text%` holds it today and the engine, `.docx` and table
  documents push theirs into it (`send tab set-modified`); `frame.rkt`, `commands.rkt`, `recovery.rkt`, `session`
  and the Library read it (about 290 sites with the tests). After G `buffer%` holds a boolean of its own behind the
  same two methods, and runs the same `'buffer-modified-changed` hook.

**Revised 2026-12-17 (owner's yes), after Fable's review** (`fable-textpct-proposal.md`, a read-only review of `main`
at `ca21e4e`; the lead checked its citations and the #584, T1 and T2 branches against it). What changed and why:
- **The cut and the entry points are one piece, K,** with `buffer%` made a plain object at once. A missed path then
  fails as "no such method" instead of writing into a hidden `text%`, and no list of entry points has to be complete.
  G6's tripwire was the weak form of that.
- **Deleting is leaf work, in parallel beside K:** a leaf empties a module's `text%` half in place and keeps every
  export another piece's file requires; unlinking (`git rm`, moving survivors, require lines) comes at the end (U).
  A small first commit of K (K0) unhooks the old editor from `modes.rkt` and `app.rkt` so the leaves can start.
- **The rename comes last (R),** when no `text%` branch is left for an old name to fall onto (the `md-format.rkt:276`
  hazard above disappears: E-b deletes that branch).
- **The document owns the modified flag** (Fable §2.1): today it is copied both ways in eight places
  (`text-engine/document.rkt:513-517`, `table-document.rkt:429`, `docx-document.rkt:148`, `basic-document.rkt:105,169`,
  `lang-plain-text.rkt:113`, `lang-table.rkt:96`, `lang-docx.rkt:142`). The tab's `is-modified?`/`set-modified` ask
  its document and run the hook; every tab always has a document. This replaces "the tab keeps a boolean" above.
- **The log gate (L0) is in** (`99b6679`): `run-hook` and the event loop print an exception and go on
  (`hook.rkt:24-27`), and the sweep read only exit codes, so `tools/sweep.rkt` now fails a file whose log holds
  "send: no such method" (LOG). `--text%` and `--engine` are gone: **every sweep is one way from now on.**
- **E-a (the as-text targets) is folded into K,** a change to Fable's split: moving the flag into the document
  deletes the mirror hooks in `lang-table.rkt` and `basic-document.rkt`, so those files are K's, and Fable's K needed
  E-a's work to pass anyway.
- **Entry points found since:** 8 above (unregistered Languages, T2's review and Fable); 9, **binary files**
  (`buffer.rkt:301-314`: `load-path!` never lets an engine take a `'binary` file and inserts its Latin-1 text into the
  tab's `text%`); 10, **the Scratch Pad** (`tools-menu.rkt:21-22` sends the starter comment to the tab, `nb`, whose
  `text%` is locked: **a live bug today, checked by running the command headless: the Scratch Pad opens empty**).
  The inventory now lists every receiver (`receivers.txt`, `appfiles-any-receiver.txt`); a grep still cannot tell a
  tab from a document, since `document<%>` keeps `text%`'s names, so **K's probe cut (below) is the work list.**

**Decisions.** One engine; no `text%` compatibility; each piece rewords the comments in the files it owns; tests go on
the engine path, and a `text%`-only test is deleted when an engine test covers it (named in the commit message), while a
case that fails on an engine gap is kept, skipped, and listed. **Each stage is swept as one tree** (a trial merge of its
branches in a detached worktree) and merged with one owner's yes.

**Done when** (the lead runs it on `main` after the last merge; G9 turns the first two into a permanent lint test):
```
grep -rnE 'text%|editor-canvas%|snip%|style-delta%|style-list%' rackmac --include='*.rkt'   # prints nothing
grep -rnE -e '--text%|RACKMAC_TEXT_ENGINE' --include='*.rkt' tools rackmac                  # prints nothing
racket tools/sweep.rkt --log <dir>                                                          # every file passes, no LOG (#540 aside)
```
**Code only** (the owner's answer 2): a comment that explains history may name `text%`, so the first command's hits
must all be comments; G9's lint test checks code with comments stripped. `docs/` keeps its history.

**The order.** {#584, T1, T2, L0} → K0 → {K, E-b, E-c} → {U, R, G9}. Three stages after the tests, each one sweep and
one owner's yes (K0 may merge alone, a fourth). Inside a stage the pieces own different files.

| Order | Piece | What | Owns | Model |
|---|---|---|---|---|
| 1 | **#584** | Extension code Languages get an engine colorer. **As built (2026-12-17, branch `claude/i584-ext-colorer-f2b478`, `eed516b`; **merged 2026-12-17 as `fcd6dac`**):** `rackmac/api` exports `register-code-colorer!`, `lexer-colorer` (classify now optional, default `token-type-key`, new in `code-colorers.rkt`), `whole-text-colorer` and `token-type-key`, with contracts. `lang-code-engine.rkt`'s claimer claims every code Language (the highlighter gate is gone); one with a `#:highlighter` and no colorer opens on the engine uncolored and says so once per Language in the Activity log (`tell-uncolored!`, from `colors-changed!`; it asks the Languages the engine child comes from, and the registration, not `colorer-of`, so a large file says nothing). No example had a code Language to convert: new `docs/examples/ini-language.rkt` (a hand-written stateless lexer, `racket/base` and `rackmac/api` only). Guide: README.md "Coloring a code Language". Tests in `code-engine-test.rkt`, loaded with `load-extension!` through the `rackmac/api` collection: the example opens as `ini-engine-mode` with its tokens as marks, before and after an edit, and unloads with its colorer; a `whole-text-colorer` extension; a highlighter-only extension opens uncolored, twice, said once; the old "stays on text%" case flipped. Run both ways: `extension-api`, `extension-transactions`, `text-engine-extensions`, `launch-extensions`, `lang-pollen`, `lang-scribble`, `init` pass; `code-engine-test` fails one check both ways, the 5 MB case's "the first coloring is still running while we type", which fails the same on `b884f39` (checked: main's files and test, same machine, load average 8). Not done: a tab open when an extension's colorer registers is not recolored (Pollen's is the same); `extension-*-test` and `code-engine-test` still drive `text%` in places (`new-text%-tab!`, both-engine loops), which no brief converts. Not run: the running app. **Then (lead's follow-up, `00bec81`):** `extension-api-test`, `extension-transactions-test` and `code-engine-test` are off the old editor by T1/T2's rule: engine-only cases, no setting toggled; deleted with engine coverage named in the commit (the `text%` drawing case, Markdown on `text%`) or as tests of the `text%` path and switch (`text%` tab with filters, a `text%` tab given an engine code Language, the setting-off claimer checks, the "(old editor)" label). The forbidden-names grep finds nothing in them; the method grep finds only sends to `(doc b)`, the engine document. All three pass with the engine (`code-engine-test` in full this time, the 5 MB check included); none passes with `--text%` (`code-engine-test` times out there). No engine gap found. **Review fixes (`3be3f13`):** an extension's `make` that raises is no colorer, said once per Language (`code-colorer-for`'s `#:on-error`), so the open and the coloring timer survive it; a key outside the drawn set is no color (`'plain` across a line, left out by `whole-text-colorer`); the docs say a raising colorer uncolors its lines until the next edit, and that 7-value mode lexers are not supported; tests for a raising `make`, two highlighter-only Languages said once each, and the twin gone on unload. Seen meanwhile, not changed: a code tab with no colorer keeps its dirty lines, so `code-colors-idle?` never holds for it, as for a large file. | `lang-code-engine.rkt`, `text-engine/code-colorers.rkt`, `api.rkt`'s exports for it, the extension guide, examples, `code-engine-test`, `extension-*-test` | Opus |
| 1 | **T1** | Markdown and engine tests off the old editor. **As built (2026-12-17, branch `claude/t1-md-tests-e7da83`; **merged 2026-12-17 as `667d2f6`**):** all 35 files of the row pass with the engine; the method-name grep and the plan's `grep -nE` line find nothing in them (a send to a view, a document or a control is not a tab's). *Deleted, with the engine test that covers them:* `checkbox-test`, `fold-test`, `front-matter-fold-test` (`text-engine-f3-inline-test`, `text-engine-f2-folds-test`); `md-render-test`, `md-restyle-test` (`text-engine-f1-styles-test`, `text-engine-print-zoom-test`); `doc-text-test` (a snip mechanism; nothing in the engine); the text% mouse cases of `md-links-test` (`text-engine-f3-inline-test`'s command-click, click and hover cases); `find-highlight-test`'s three painted cases (`text-engine-find-marks-test`); `spell-test`'s text% cases (`text-engine-spell-test`; what is never flagged, the setting and the menu were ported to engine tabs in `spell-test`); the 'preference off' and `RACKMAC_TEXT_ENGINE` cases (the switch) of `text-engine-f0-view-test` and `text-engine-plain-text-test`; `text-engine-spell-test`'s two text% cases; `md-copy-test`'s copy-with-extend; `outline-engines-test`'s text%-Source case. *Rewritten onto the engine:* `md-view-test`, `typography-test`, `doc-style-test`, `task-heading-test`, `md-links-test`, `md-copy-test`, `headings-provider-test`, `find-row-test`, `outline-*`, `md-tables/lists/format/toolbar`, and the seam, features, find-marks, plain-text, spell and print-zoom tests (their `text%` runs are gone; the engine run stays). Added: Source-view cases in `text-engine-f2-folds-test` and `text-engine-f3-inline-test`. *Engine gaps kept as skipped cases* (gaps 1, 4 and 8 below are tracked as #575, and their skip text says so) (`gap-test-case`: the body compiles, runs nothing, prints `SKIPPED (engine gap: …)`): (1) the engine's Source view still draws folds and the front-matter summary (`text-engine-f2-folds-test`) and has checkboxes in its structure field (`text-engine-f3-inline-test`); (2) a code engine tab switched back to plain text keeps the code document and mono font (`typography-test`); (3) Save As from plain text to a `.md` name hands the text to the earlier editor's tab (`mode-changed` fallback; `text-engine-plain-text-test`; G6's entry point 5); (4) `md-engine-styles.rkt`'s `spec-cache` is not cleared by `'document-styles-changed`, so a note's headings keep their size after `set-document-style!` (`doc-style-test`; cause read from the code, not proved); (5) an open engine note is not reparsed when `heading-state-keywords` changes (`task-heading-test`); (6) the engine view centers Source too, where the earlier Source view was not centered (`md-view-test`); (7) prose has the same row-height multiple as code, where the earlier editor gave prose 4 points of line spacing and code 1 (`typography-test`); (8) list and quote indents: no line-layout for Markdown, so a quote and a list item start where a paragraph does (`text-engine-f1-styles-test`, restored from `md-render-test`; `md-engine-styles.rkt` says it cannot draw them). Gaps 6 to 8 were confirmed by running the body. Added after the lead's review: engine tests of restyle locality and speed (`text-engine-f1-styles-test`), zoom on a code tab (`typography-test`), the Activity log and no-guess spell cases (`spell-test`), and the heading-size check of a long note formatted on request (`md-view-test`). *Left for later pieces:* `text-engine-f1-styles-test` still takes its oracle from `md-style.rkt` (`markdown-style-for`), and `task-heading`, `doc-style` and `headings-provider` still name `markdown-mode`, `text-mode` or `'plain-text-engine-mode`; G6 and G7 own those. *Fail with `--text%` (22 of the 35):* `md-engine-commands`, `md-engine-wiring`, `md-format`, `md-links`, `md-lists`, `md-tables`, `md-view`, `outline-engines`, `outline-structure`, `spell`, `split-view`, `text-engine-f0-view`, `-f2-folds`, `-f3-inline`, `-features`, `-find-marks`, `-plain-text`, `-print-zoom`, `-seam`, `-spell`, `-structure-tab`, `typography` (`-test.rkt` each). | test files: `md-*`, `text-engine-*`, `fold`, `front-matter-fold`, `checkbox`, `task-heading`, `typography`, `doc-style`, `doc-text`, `outline-*`, `headings-provider`, `split-view`, `spell`, `find-highlight`, `find-row`, `md-render`, `md-restyle` (`-test.rkt` each) | Sonnet |
| 1 | **T2** | All other tests off the old editor | every other test file in `tests-all.txt` except `code-engine-test` and `extension-*-test` (#584's), and the helpers `ui-harness.rkt`, `docling-page-util.rkt` **As built (2026-12-17, branch `claude/t2-other-tests-4e6ee8`; **merged 2026-12-17 as `e7d90a2`**):** 60 files (58 tests and the two helpers; `annotation-panel-test`, `toolbar-test` and `run-code-only-test` were added in review because their test Languages gave `text%` tabs) now pass with the engine and none sends a tab a `text%` method other than `is-modified?`/`set-modified`; nothing outside `tests/` changed. *How cases moved.* Tabs come from `new-buffer!` (an engine tab) and are read and edited through the seam (`buffer-text`, `buffer-substring`, `replace-range!`, `set-buffer-selection!`, `buffer-word-wrap?`); undo goes to `(engine-document-of b)`. A Language a test defines itself is made an engine Language with the new helper `tests/engine-test-language.rkt` (`register-tab-engine!` and `register-engine-mode!`); `new-engine-buffer!` in the same file makes a tab and fails if it is not an engine tab (a test Language that is a child of `text-mode` gets a `text%` tab unless registered), and `gap-test-case` keeps a case that states what must hold but cannot yet: it prints `SKIPPED gap case …` and is not run. A test that opens a file and requires no engine module now requires `lang-engines.rkt` (such a tab was a `text%`). *Deleted (the commit message of the last T2 commit lists each against its covering test):* in `context-menu-test` the "text% has no built-in click" case (switch-only) and both canvas cases (`text-engine-plain-text-test` "the mouse ...", `text-engine-spell-test` "a right-click pops the menu up ..."); the double click, triple click, the streak's timeout and distance, and a right-click at coordinates are ported onto a fixed-size engine view in the same file; in `window-test` typing, a shortcut and Undo through the canvas (`text-engine-plain-text-test`, `text-engine-features-test` line commands); the margins and the measure are ported onto the window's real engine view (same file); in `seam-test` the old folded-note cases (an edit through the seam inside a closed front matter is ported: it stays closed and re-summarises); in `codec-test` the strike cases (words-not-tildes: `text-engine-f1-styles-test`; a struck range that wraps is ported as a pixel check), the style/decoration version case (ported with a decoration set and `anchor-stale?`) and the `call-with-write-access` half of the read-only case; in `pdf-export-test` the text% style case is ported onto the engine export, read back from the PDF's text runs (bold, sizes, colours, the link's rule under its run, the screen's appearance kept; list indents are gap (f)); only "the copy is never modified" has no engine form (there is no copy; the tab is checked unmodified); the switch itself in `generated-tabs-test`, `recovery-engine-test` ("with the engine's setting off"), `edit-group-refusal-test` (the `text%` group case) and `crash-test` (`RACKMAC_TEXT_ENGINE`, the "setting off" case); the "(old editor)" labels in `vocab-test`, `lang-pollen-test`, `lang-scribble-test`, `status-bar-test`; `docx-*-test`'s "the tab's own text% holds no copy". The highlighter cases of `files-test`, `lang-pollen-test` and `lang-scribble-test` read `code-color-spans`. *Gap cases, kept and skipped (`gap-test-case`):* (a) `codec-test`: "a backup of a codec document holds the save half's bytes and comes back through the load half" (`recovery.rkt`'s `engine-capture` snapshots the text, `restore-snapshot!` raises "no way to restore a backup into a ~a tab" for a Language with no restorer); (b) `codec-test`: "an extension's codec fills the tab through the contract": the stand-in codecs in the file use the internal `engine-load!`, NOT the codec contract extensions use (whose load half sends `text%` methods), so the file does not test the contract; (c) `seam-test`: after `detach-document!` an engine tab is left on its own empty `text%` (two cases: its text and its `(4 . 7)` selection); (d) `vocab-test`: `prog-mode`'s label is still "Code (old editor)" (G6); (e) `pdf-export-test`: a Markdown tab made by `new-buffer!` exports (and shows) unstyled, a product bug: `new-buffer!` calls `set-mode!` (`editor.rkt:88`) before `new-tab!` attaches the engine document, so `'mode-changed` finds no document, `install-structure-provider!` installs nothing, the paragraph provider stays and `md-styles-field` builds nothing, until the first edit fires `'buffer-modified-changed`; the page-count cases open a `.md` file for this reason; (f) `pdf-export-test`: a first-level list item is indented from the body in the Formatted view and not in the engine (#575, `md-engine-styles.rkt`). *Other gaps, kept as they are:* (1) `tests/ui-harness.rkt` still holds `render-document` (an `editor-canvas%`, `print-to-dc` on a `text%` tab) because T1's `checkbox-test`, `md-render-test` and `task-heading-test` still call it; it has `render-tab` beside it (the engine's view frame); delete `render-document` when T1 has moved to `render-tab`. (2) `workflow-test` still sends keys and mouse events to `(main-canvas)` when no tab is open (the start screen), the way the global shortcuts are reached: `frame.rkt`'s canvas is G8's. (3) `docx-view-test` "an unreadable .docx" checks that the window shows `(main-canvas)`: a tab that is a `text%` showing the failure; G6 (entry point 4) decides what shows it. (4) `docling-view-test` "after switching to Plain Text, Undo does not bring the page back" and `docling-edit-test` "a Docling file that did not parse is plain text" run through `run-command 'undo` and the seam, so they hold before and after G6 moves `give-back-text!` into a plain-text engine document; the same for `table-grid-test`'s unclosed-quote CSV. (5) Not checked on the engine and so not in any test: a Language re-rendering a read-only document through `call-with-write-access` has no engine form (it uses `set-buffer-text!`).  (6) `render-tab` fails a test when the code colors are not ready after 20 s. *Clipboard history:* `clipboard-history-test` already drove the engine (Copy and Cut through the commands on a note) and passes. *Not passing with `--text%` any more (23 files):* `codec-test`, `crash-test`, `edit-group-refusal-test`, `editing-test`, `files-test`, `generated-tabs-test`, `insert-date-test`, `lang-pollen-test`, `lib-drop-link-test`, `lib-new-note-test`, `menu-kinds-test`, `paste-table-test`, `recovery-engine-test`, `recovery-test`, `selection-tools-test`, `settings-file-test`, `show-definition-test`, `status-bar-test`, `table-markdown-test`, `templates-test`, `ui-harness-test`, `window-test`, `workflow-test`. | Sonnet |
| 1 | **L0** | The log gate; `--text%` and `--engine` gone | `tools/sweep.rkt`, `tests/sweep-log-gate-test.rkt` | lead, done `99b6679` |
| 1 | **(fix)** | Markdown tabs the app makes styled from the start: `attach-document!` runs `'document-attached`, which installs the structure provider (`5ad5e38`); two tests that passed only through the bug corrected (`c8706f6`). Stage 1 swept as one tree (`24381fd` = `main` after T2): 187 of 190, the two corrected tests then passing, and `code-engine-test`'s "still coloring while we type" check failing on a quiet machine (from E1, `8d13e26`; made robust next, by the lead) | `document-view.rkt`, `hook-names.rkt`, `text-engine/structure-install.rkt`, three tests | lead, done |
| 2 | **K0** | K's first commit: `modes.rkt` and `app.rkt` stop naming the old editor (the old-editor `define-mode`s lose their `text%` locals, highlighters and enable hooks, `modes.rkt:56-66` and the like; the requires of modules that empty whole) | `modes.rkt`, `app.rkt` | Opus (K's session). **Done 2026-12-17: `6c9820a`, on `main` (fast-forward, owner's yes).** Swept alone 190 of 190 with the log gate; review clean. Deviation: `app.rkt` keeps `md-fold.rkt` and `spell.rkt` (live Collapse/Expand Section and spelling commands: E-b and E-c keep or move them); `md-strike` and `md-front-matter` are required by nothing now |
| 3 | **K** | The cut: every tab has a document; `buffer%` is a plain object; the document owns "modified"; every entry point closed (1-10 above); the switch, `new-text%-tab!`, `render-document`, `#:highlighter`, `context-canvas%`, the `text%` key path, #592 go. **As built (2026-12-17, branch `claude/k-the-cut-1cf095`, `6c9820a` K0 … `e05e580`; not merged):** `buffer%` is `(class object% …)` with 27 methods; the only names it shares with `text%` are `is-modified?` and `set-modified`, which ask the document (item 3), so G9's lint should allow them. Every tab has a document (`make-tab!` attaches an empty plain-text engine one); `buffer-document` never falls back to the tab, and the tab is not a `document<%>`. The document owns modified: the four documents call the tab's `modified-changed!`; the mirror hooks, `mirroring?`, `mark-modified-by-tab!` and the documents' `save-to!` are gone; a model's document with no modified flag reads as unmodified. Entry points: `give-back-text!` and `show-as-text!` attach engine documents; the `mode-changed` fallbacks call `lang-plain-text.rkt`'s new `move-into-engine!`; a binary file raises `exn:fail:cannot-open`, so `open-file!` opens no tab and logs and echoes "Rackmac can't open …". **Old names and children:** `buffer.rkt`'s `old-name?` (a claimer maps the mode exactly to another engine Language: `text-mode`, `markdown-mode`, the code Languages' old names) resolves to the engine Language, in `new-buffer!`, `load-path!` and `editor.rkt`'s `mode-changed` listener. Any other codec-less Language (an extension's child of `text-mode`) keeps its own name, kind and keys and loads and saves through `tab-codec`, its nearest claimed ancestor's codec. The kind hook asks the Language's own registered kind first (Docling's). Gone: the three settings, `RACKMAC_TEXT_ENGINE`, `new-text%-tab!`, `render-document`, `#:highlighter` (and `highlight-scribble!`/`highlight-pollen!`), `context-canvas%` (now `blank-canvas%`, whose keys go to `dispatch-key-event`), `pdf-export.rkt`'s host `editor-canvas%`, the `text%` halves of `buffer-api.rkt` and `buffer-caret.rkt`, and #592's `head-snip<%>`. `editor.rkt`'s `buffer-string` and `selection-string` take a tab or a document (Find passes the document). The hook error reporter sends an error raised while it logs to stderr; before, a listener failing on every edit re-ran itself through the Activity log forever. Item 7: the three removed settings load from an old file with no report (an undefined entry is kept and ignored, as `settings-file-test` already checks), and saved old Language names resolve. T1's Save-As-to-`.md` case and `pdf-export-test`'s app-made-Markdown case run again and pass. **Not done:** `doc-text.rkt` stays (only E-b's and E-c's files require it: U); `theme.rkt`'s `editor-style-list` stays (`md-style`, `highlight`, two tests); dropping a file to link it does nothing on an engine note (`frame.rkt`'s `drop-position` returns `#f`). The lead's answers (`e05e580`): `docx-comments.rkt` anchors on the document, `appearance.rkt`'s `rehighlight!` loop goes, and `'text-edited` leaves `hook-names.rkt`. So do the private `'paint-document` and `'paint-document-background`, which only `text%` ran. Their listeners in other files are inert, since `add-hook!` takes any name; `ui/find-bar.rkt:211`'s and `library/wiki-ui.rkt:110`'s are left for U. `make-anchor` given a tab anchors on its document. `frame.rkt`'s `view-for!` remakes a view made for another main frame. On this branch, `spell.rkt`'s and `md-fold.rkt`'s LOG lines are expected (fixed on E-c's and E-b's branches), and `headings-provider-test:52` fails on E-c's `headings.rkt` handing a provider the tab. Tests run: see `K-handover.md`. Review fixes (K2): a restored .docx is modified again (the document keeps `set-modified #t`); `open-file!` returns `#f` for a file it opens no tab for and `set-current-buffer!` takes `#f` as no change, so session restore and the other callers no longer take the current tab for it; a file that becomes binary while open is said once, keeps its text marked modified and is not tried again (`reload-buffer!` returns `'cannot-open`, new internal hook `'reload-refused`); a codec load that raises puts the tab's old document and Language back (`buffer.rkt`'s `keeping-document`); a backup comes back in its own Language through the nearest engine ancestor's restorer (`recovery.rkt`'s `restorer-for`); the old-name `'mode-changed` listener runs last, as the comments now say; `read-only-status-test` checks opening a newer Docling schema says its reason once. From the trial merge's sweep (K + E-b + E-c): tests that sent the tab removed `text%` methods (`link-click-at!`, `get-text`, `insert`, `set-position`) go through the engine or the seam; `docx-edit-test`'s and `table-document-test`'s stand-in tabs follow the document-owns-modified protocol; `'document-restyled` leaves `hook-names.rkt`, and `headings.rkt`'s providers refresh on `'text-changed` by default (with the lead's yes). `editor.rkt`'s old-name listener no longer sets a tab's own Language again (a Language registered as its own tab engine and also claimed as an old name looped for ever: `run-code-only-test`'s hang). An engine-to-engine Language switch still drops undo (reported to the lead). See `K2-handover.md`. | `buffer.rkt`, `editor.rkt`, `frame.rkt`, `input.rkt`, `mode.rkt`, `modes.rkt`, `app.rkt`, `document.rkt`, `document-view.rkt`, `buffer-api.rkt`, `buffer-caret.rkt`, `document-kind.rkt`, `lang-*.rkt`, `basic-document.rkt`, `docling-view.rkt`, `docling-edit.rkt`, `doc-text.rkt`, `recovery.rkt`, `recovery-worker.rkt`, `session.rkt`, `pdf-export.rkt`, `clipboard-history.rkt`, `tools-menu.rkt`, `commands.rkt`, `external-change.rkt`, `text-first.rkt`, `scribble-preview.rkt`, `library/outline.rkt`, `library/sidebar.rkt`, `text-engine/document.rkt`, `table-document.rkt`, `docx-document.rkt`, `theme.rkt`, the settings' definitions, `tools/window-render.rkt`, `tools/autosave-measure.rkt`, `tests/ui-harness.rkt`, tests it breaks | Opus |
| 3 | **E-b** | Markdown's old editor emptied in place | **As built (2026-12-17, branch `claude/eb-md-old-editor-60017c`):** the row holds no `text%`, `snip%` or `style-delta%` code, and the method-name grep finds only the tab's own methods (`get-path`, `get-mode`, `local-ref`, `rehighlight!`). *Emptied to a comment:* `md-front-matter`, `md-checkbox`, `strike`, `md-strike` (nothing requires them; U `git rm`s). *Cut down:* `md-style` to its kept exports (below), `md-view` (no old-editor view switch, locals, highlighter or scroll code; `markdown-long-note?` and `set-markdown-view!` work on engine notes only), `md-links` (`markdown-link-at` gone), `md-format` (the `markdown-mode` branch of Mark Done and the `md-checkbox` require), `md-fold` (kept IN PLACE: only the four commands Collapse/Expand Section and Collapse/Expand All Sections, engine notes only; `app.rkt` still requires it; moving them into `text-engine/md-engine-folds.rkt` is U's choice). `md-view-commands`, `md-toolbar`, `md-lists`, `md-tables`, `md-doc`, `status-defaults`, `templates`: comments only. *Kept for files outside the row, dead:* `md-style`'s `render-markdown!` (`pdf-export.rkt:118`, now a no-op), `markdown-style-for` (`pdf-export.rkt:98`, returns #f), `markdown-parser-document` (returns #f; `buffer-api.rkt`, `spell.rkt`), `note-style-names` (re-export), `indent-step`, `hang-indent` (`text-engine-f1-styles-test`); `md-view`'s `markdown-view`, `set-markdown-view!`, `markdown-view-label`, `view-memory-enabled?`, `enable-markdown-view-memory!`, `remember-markdown-view!`, `markdown-engine-view-open!`, `markdown-long-note?` (live, engine); `md-view-commands`' `markdown-document?`, `markdown-editable?`, `markdown-text?`, `markdown-text-editable?`; `md-links`' `link-target-at`, `resolve-link`. *Tests:* deleted `codec-test`'s sub/superscript case (`script-delta`, a `style-delta%`; no engine form) and `text-engine-f1-styles-test`'s two oracle cases (the engine's styles against the `text%` style sheet; the table-size check stays as its own case, `doc-style-test` holds the sheet); `surface-themes-test`'s notes case now reads the engine's `fx->text-style` and `fx->mark-style`. 41 test files that require a module of the row pass (`tools/sweep.rkt`). Not done: `md-format.rkt`'s `rehighlight!` on every tab when `heading-state-keywords` changes is a `buffer%` method K may drop (the engine does not reparse on it: task-heading gap 5); `markdown-mode` names in the modules stay for R. | `md-style`, `md-view`, `md-view-commands`, `md-links`, `md-toolbar`, `md-format`, `md-fold`, `md-front-matter`, `md-checkbox`, `strike`, `md-strike`, `md-lists`, `md-tables`, `md-doc`, `status-defaults`, `templates` (`.rkt` each), their tests | Sonnet |
| 3 | **E-c** | Spell, Find, marks, colors emptied in place | `spell.rkt`, `spell-engine.rkt`, `spell-checker.rkt`, `find-highlight.rkt`, `extension-marks.rkt`, `ui/find-bar.rkt`, `highlight.rkt`, `headings.rkt`, `outline-structure.rkt`, `text-engine/structure.rkt`, their tests | Sonnet |
| 4 | **HM2** | Hide-markup's review fixes (the wave 3 lead's `HM2-brief.md`, items 1-7 and two added cases). **As built (2026-12-18, branch `claude/wave3-hm2-d4e512`, from `claude/md-hide-markup-2158a3` with `main` merged in at `cd387ad`; not merged):** *Deleting in Formatted* (`text-engine/md-engine-edit.rkt`'s `visible-deletion`, which Backspace, Delete, a selection, Cut, typing or pasting over one and Replace all use): typing over a selection keeps only the span the text goes into, and other emptied spans go whole; an empty replacement keeps none, so no `****` is left (alone on a line it would be a rule). A space left at an emphasis, strong or strike edge moves out of the delimiters (`** word**` becomes ` **word**`), through nested spans too; what shows is unchanged and the caret stays on the same side of the moved space. A `_` span left touching a letter takes `*` (`_c_e` is not emphasis). An escaped character goes with its hidden backslash. Command-Backspace stops after the line's hidden prefix, as Home does (`view.rkt`). A range of hidden markup alone, which no drag or Shift-arrow makes, is deleted as asked (F3's test selects a bare `- `). *Paste* (the owner's decision 6 above): text from another app is escaped (`*`, `_`, the backtick, `~`, `[`, `]`, `<`, `|`, `#`, the backslash, an entity's `&`, a line's `> - + =` and `1.` or `1)`), and an indent of four columns becomes no-break spaces, since it would be a code block. Into a code block or span the characters go as they are, including at the text's end after a fence never closed; Source pastes as is. Dates and URLs are still recognized: they come from plain text, not markup characters. Rackmac's own copy keeps its Markdown only while the clipboard still holds it. `view.rkt`'s default writer uses its own `clipboard-client%`, and `view-clipboard-owner` (`same-clipboard-client?`, which on the Mac checks the pasteboard's change count) sees any later copy, even of the same text, from another app. Checked once on the real clipboard: the copy, the own paste, then another copy of the same word. A Source copy from a Markdown note counts as Rackmac's own. *Copy*: a code fence cut by the selection is opened or closed again; lines inside one code block copy as a code block, a piece of one line as text. Own Markdown pasted into a span of its kind drops the redundant delimiters (`**bc**` into a bold word). *Tests:* `md-hide-markup-test.rkt` has the brief's cases, Enter at a span's edges, Shift-arrows across hidden text, a sweep over every selection of seven inline fixtures (what shows afterwards equals what showed, less the selection, with the typed text in place), and a paste corpus of 21 texts at a line's start and mid-line (shows as pasted, no node beyond paragraphs and text). Replace with nothing is in `md-hide-markup-app-test.rkt`. Old tests moved to the new rules: `paste-table` (a pasted tab indent) and `outline-engines`, which compares Formatted with Source run from Formatted's own caret stop; it had failed since hide-markup, and now takes 77 s. *Bench* (`generate-notes 5000 1`, 5/50/95%, three alternating pairs against `main` `fa0c3f0`): before the fixes, field 1.01/0.65/0.55 ms against `main`'s 1.01/0.63/0.51, frame 5.39/3.88/3.96 against 5.71/4.05/3.96; after, on a busier machine, field 1.15/0.74/0.64 against 1.20/0.76/0.57, frame 6.39/4.47/4.54 against 6.70/4.77/4.65. **The frame is within noise** of `main` (it already was at the merge). The field's mean at 95% stays 0.04-0.07 ms higher in every pair, and its **cause is not established**. The profile puts about +77 ms per 1,500 keystrokes in the styles update's `restyle`. A plain paragraph at 95% shows the gap and a dense one at 5% does not, so it is not markup density. Min-of-7 timings with each extension left out are too noisy to resolve it (`main`'s own runs differ by 0.06 ms). Allocation is about 1.8 MB per keystroke in both trees, the branch +1%. `outside-hidden` costs 3-7 µs per transaction, so it is not cached. Affected tests: 69 files (keys, copy and paste, Find and Replace, the Markdown engine) were swept on the final code. 68 passed with no LOG at `8ab9cde`; `md-hide-markup-test` (a wrong position in a new test) passed after the fix in `d1991df`. After `main` (`50c0d80`, U and G9) was merged in again (`4f70e94`), all 71 files passed with no LOG, `textpct-lint-test` included. UI-DESIGN §5.3 and §2.2.1 state the new rules (`a018865`). `lib-outline-test` now expects a jump in Formatted to land after the hidden heading prefix, with a Source check (`959638e`). **The lead's review** (`HM2-review.md`) was fixed in `961312e`, each fix with a test that failed first: spans of a kind that meet join (`**a****b**` becomes `**ab**`, nested too); a fenced block partly selected keeps its fences; Rackmac's own block copy pasted mid-line drops its first line's prefix and puts a fence on its own line; Option-Delete and Option-Backspace go by visible words; typed and pasted text follows the edge-space rule, and a paragraph break splits a span; web addresses paste unescaped; a line whose first word is deleted never becomes a block (escaped, or a no-break-space indent); a literal `*` is escaped when `_` becomes `*`. Of the minor items, a heading's closing `##` and hard breaks go on a join, and a paste after leading spaces is escaped. Left as is: an emptied list item after a paragraph shows `1. `, since Markdown cannot hold it and removing the marker would change the structure. The selection sweep has the review's fixtures and now checks each untouched character's formatting. The four paste choices are decided (2026-12-18). After R, `main` `373aecd` was merged in; the rename script changed `md-format.rkt` (`396548c`), and `--check` reports 0. 72 affected files, `textpct-lint-test` and `lib-outline-test` included, passed with no LOG. A second pass, each fix with a test that failed first: an own copy drops only a block prefix it carried (`last-copy`'s `prefix?`); only the stretch the parser links pastes unescaped (`https://x.y/a*b*c` escapes `*b*`); typing over a selection from a paragraph into a fence goes where it starts; a paragraph break pasted at a span's edge moves its edge spaces out; a deleted first word after leading spaces is covered. Bench, a typed space: the planner went from about 3 µs to 23-49 µs, under 1% of a 3-4 ms frame, which swings ±1 ms between runs. Final sweep: 71 of 72 passed; `workflow-test` timed out twice at 240 s with other sessions loading the machine (load 10-12), then passed alone (14 s, 19 s under `raco test`, 18.5 s under the sweep), with the same code. Not established why it stalls. After wave 4, `main` `2312354` was merged in cleanly. LINT's allow-list has `md-engine-edit.rkt` as a `placement` and as `document.rkt`'s require, both **MD-3**: no wave 7 row names the file, and MD-3 holds the Formatted view's styles and view switch, which this editing is built on (`hidden-spans`). R2 is now 38 (MD-3 10). `layer-lint`, `api-contract-lint` and `textpct-lint` pass. No code changed with the merge. `recovery-engine-test`'s pre-rename case now inserts at the document's end, not at the caret (whose place depends on the view). **Third pass**, after the second independent review (`HM2-review-2.md`), each with a test that failed first: (A) a code fence in typed or pasted text splits the span it goes into, like a paragraph break, so Rackmac's own code-block copy pasted into or over a bold word leaves no `` ```** ``; (B) a line-start escape's `\` (`\- 2026`) is not a block prefix for caret stops (`caret-stops.rkt`'s `line-text-start`), so Home, a click or the arrows stop before it and typed text hides it; (C) an insert at a caret with no hidden text next to it is the view's own again, and the planner reads only the top-level blocks and a paragraph's inlines near the edit (binary search over an index made once per parse; `hidden-spans` gets a cut-down document); (D) `_` made `*` escapes literal stars only in the paragraph's own text, never code, autolinks, wiki-link targets or HTML; (item 4) Option-Backspace and Option-Delete over only hidden text, at the note's edges, delete nothing. Planner bench (mean µs per call, `2740790` → this branch; 1,000 / 5,000 / 20,000 items): a space in prose 3-4 → 3-4 at every size; a space at a bold word's end 10-13 / 14-19 / 25-35 → 19-24 / 28-34 / 36-38; Backspace in prose 17-26 / 25-40 / 50-71 → 34-42 / 34-38 / 20; one 20,000-line paragraph: space 2.4 → 2.5-2.7, bold end 298 → 327-357, Backspace 882 → 319-389. The bold end and Backspace inside one paragraph still grow with that paragraph's length on both trees (one walk of its inlines in `hidden-spans`). **Known limits, for the owner** (from the second review, not fixed here): E, a letter typed right next to `_view_` (`re_view_`) shows the underscores; F, Tab at a paragraph's start inserts a tab and makes code; G, "Q\n\nR" pasted into a numbered item or a quote leaves the rest outside it, and over a `## T ##` heading the `##` shows; code spans that meet (`` `a` `b` `` minus the space shows the backticks) and mixed tildes (`~~a~~ ~b~`) don't join; an email in a paste (`john_smith@firm.com`) is escaped and no longer a link; Enter before `- 2026` or `1. item` makes a list item; deleting up to `<div>` makes an HTML block, and up to `[^1]: note` or `[r]: url` hides the line; a pasted `<url>` is escaped and no longer a link. **Fourth pass**, after the third review (`HM2-review-3.md`), each with a test that failed first: (1) a break typed or pasted next to a space inside a multi-word span, with nothing typed on that side, puts the space (or a line break there) after the closing delimiters, before the break, stepping over an inner span's hidden delimiter but not out of the span: `x **a** \n\n**b** d`, not `**a **` or `** b**`; (2) in a task item the escape's `\` is looked for after the checkbox, so Home in `- [ ] \- 2026` stops before it; (3) `_` made `*` escapes literal stars in the whole paragraph, not only the lines read. The review's probes ran as they are: its sweep probe gave 42 shown-text mismatches on `cc00fab` and 32 now, none new, undo exact in all 1,500 cases; the rest are known limits or an invisible space placed differently. The review's performance numbers (bold end and Backspace in a long list 1.4-3× `2740790`, all under 0.3 ms) were accepted by the lead. More known limits, pre-existing on both trees: Enter inside bold (a single Enter next to a soft line break in a span, or twice, shows the stars); Enter inside `[[wiki]]` breaks the link; a space typed right after a heading or list prefix vanishes; code copied from a fence inside a list item pastes with the list's indent. **Fifth pass**, after the fourth review, with a test that failed first: a break pasted over a selection inside a span (`x **a bc d** y`, `bc` or `a` replaced by `Note.\n\n`, `\n\n` or Rackmac's own code) moves the space after the selection outside too, as the walk for edge spaces now steps over the replaced selection; a hard break's hidden spaces next to the caret go out with its line break (`x **a  \nb** d`). Also a known limit: a bare URL with a `*` before a `_` span made `*` (`https://x.y/a*b x _c_ d` minus the space shows `https://x.y/ab xc* d`), beside `<url>`: escaping the star would change the address. Hand-over: `HM2-handover.md` in the lead's notes folder. | `md-engine-edit.rkt`, `caret-stops.rkt`, `view.rkt`'s clipboard and Command-Backspace, `md-hide-markup*` tests | Opus |
| 4 | **U** | Unlink: `git rm` the emptied modules, move survivors to honest names, drop dead exports and require lines. **As built (2026-12-18, branch `claude/wave3-u-61eef8`, from `fa0c3f0`; not merged):** `git rm` of `md-front-matter`, `md-checkbox`, `strike`, `md-strike`, `md-style` (no source file required it any more: `pdf-export`, `buffer-api` and `spell` had already lost their uses; three tests did) and `extension-marks` (its `text%-*-marks` stubs and `paint-underline!` had no caller but one test case, which went; `map-position`, its 5-argument marker rule, was used only as a test model, so it is now `marker-model-position` in the new `tests/marker-model.rkt`, which `seam-test` and `text-engine-seam-test` require in place of `buffer-api`'s `test-internals` submodule, also gone). *Survivors:* `indent-step` and `hang-indent` (the Formatted view's margins, UI-DESIGN §2.2) now live in `doc-style.rkt` and `text-engine-f1-styles-test` reads them there; `racket-token-key` stays in `highlight.rkt` (the two no-ops are gone, and `lang-pollen` and `lang-scribble` no longer require it); `md-fold` stays in place. *Dropped:* `text-structure` and `markdown-document-structure` (`text-engine/structure.rkt`), `md-view`'s `view-memory-enabled?`, `md-view-commands`' `markdown-editable?`, and the `'text-edited` listener in `library/wiki-ui.rkt` (its engine twin on `'text-changed` stays). No `'paint-document` listener was left in any `.rkt` file (`tests/seam-test.rkt` checks the hook is gone). Comments naming the removed files fixed outside `md-engine-*`. Compile line clean; all 105 test files that require a changed module pass with no LOG line (the 26 named here were run first, then the whole set; `view-kinds.rkt` was left as it was, HM2's) (`seam`, `text-engine-seam`, `extension-api`, `doc-style`, `pdf-export`, `text-engine-f1-styles`, `templates`, `code-engine`, `lang-pollen`, `lang-scribble`, `find-highlight`, `lib-wiki`, `md-view`, `md-format`, `md-engine-wiring`, `split-view`, `vocab`, `workflow`, `outline-structure`, `headings-provider`, `text-engine-structure`, `text-engine-structure-tab`, `md-lists`, `md-toolbar`, `platform-lint`, `text-engine-extensions`). *For HM2's files (not edited):* `text-engine/md-engine-styles.rkt` lines 417-418 define `indent-step` and `hang-indent` again and could require them from `doc-style.rkt`; its header, `md-engine-folds.rkt` (lines 4, 141) and `md-engine-inline.rkt` (lines 7, 9, 176, 191) still name `md-style.rkt`, `md-front-matter.rkt` and `md-checkbox.rkt` in comments. *Not done:* exports used only inside their own module (`spell.rkt`, `spell-engine.rkt`, `structure.rkt`'s `para-node` and `structure-reparse-effect`, `find-bar.rkt`'s `find-field%`, `templates-dir`, `md-links-open`'s `follow-link!`, `md-table-model`'s `table-at`, `headings`' `structure-headings`) stay; DESIGN.md and the older design docs still describe the removed files. | the emptied modules and every require line | Sonnet |
| 4 | **R** | The rename: the engine Languages take the old names, by a re-runnable script; `share-user-entries!`, `mode-user-twin`, the twin tables, "(old editor)" labels go. **As built (2026-12-18, branch `claude/wave3-r-491672`, on `main` `50c0d80` after U and G9, not merged):** commits `58c0187` the script `tools/rename-engine-languages.rkt`; `356c27f` `buffer.rkt`'s one line (below); `c6b9ee7`, `f6c20f4`, `4c7333b` and `4002cf7` the hand edits; `cd45a11` crash backups (below); `e2c6957` the script's output (46 files); the Plan notes around it. **To rebase (after HM2):** `git rebase --onto <output>~1 <output>` (drops the script's output commit, the last "R: run …" one), `git rebase main` (this row conflicts with its neighbours' notes: keep `main`'s rows and this one), run `racket tools/rename-engine-languages.rkt` from the top folder, commit its output; `--check` lists any `*-engine-mode` left (exit 1), and a second run changes nothing. `--check` is not enough: read the run's diff in the files HM2 and U changed for a name now doubled (the collapse rules catch adjacent pairs only). The script, on every tracked `.rkt` but itself (not `docs/`): `plain-text-engine-mode`→`text-mode`, `markdown-engine-mode`→`markdown-mode`, `X-engine-mode`→`X-mode` (the tests' own code Languages too); `claimed-engine-mode(/ancestors)`→`claimed-engine-language(/ancestors)`, `register-engine-mode!`→`register-engine-language!`, `code-engine-mode?`→`code-engine-language?`, `*-engine-mode-name`→`text-mode-name`/`markdown-mode-name`, `(code-engine-mode-of 'x)`→`'x`; a list naming both (`'(markdown-mode markdown-engine-mode)`, `paste-table.rkt`'s two `memq`s) keeps one. **By hand:** `mode.rkt`: `text-codec`, a subtype of `codec` for a file that is its text (the engine's three); `share-user-entries!`, `mode-user-twin`, `set-mode-engine-resolver!` and `mode-keymaps`' borrowing gone (a Language's keys are its chain's). `modes.rkt` keeps `code-keymap`, `markdown-key-pairs`, `racket-mode` ("Racket"); `text-mode`, `markdown-mode` and `prog-mode` are defined with their codecs: `text-mode` the root (no parent; its locals, "Plain Text") in `lang-plain-text.rkt`; `markdown-mode` (`#:files`, the old doc, its keymap) in `lang-markdown-engine.rkt`; `prog-mode` ("Code", `code-keymap`, the code codec every code Language inherits) in `lang-code-engine.rkt`, where the twins (`twins`, `twin-names`, `make-twin!`) became one set, `code-languages`: each code Language registered under its own name (tab engine, backup restorer, kind `'code`), undone with an extension's; its claimer answers the Language itself. Word, tables and Docling are text-mode's children with codecs of their own, which win. `lang-engines.rkt`: the resolver gone. `lang-scribble.rkt`, `lang-pollen.rkt`: labels plain. `publish-settings.rkt`, `toolbar.rkt`: the twin lookups gone. **Outside the row (granted by the lead, 2026-12-18, as were the function renames above):** `buffer.rkt`'s `load-path!` decodes a file whose Language's codec is a `text-codec`, so a binary `.txt`, `.md` or `.rkt` is still refused. **Tests by hand:** `shortcuts-file`, `toolbar-layout` (the twin cases now plain), `code-engine` (`code-engine-language?`), `engine-child-keymap` (text-mode, Markdown's parent, is a note's last layer), `vocab` (the prog-mode label gap closed), `docling-view` (markdown-mode's site), `lang-scribble` and `md-toolbar` (load `lang-engines.rkt`, as `app.rkt` does: markdown-mode is defined there now), `context-menu` (the same, for prog-mode). **Swept:** on `main` `50c0d80` (after U and G9), 107 of 107 at `0f831b9`, `textpct-lint-test` included; after the review's fixes, the recovery, crash, session and structure-tab tests at `e2c6957`, 5 of 5 (the new recovery case fails without its fix). Before: 73 of 73 at `51f4a4c` (every test the script or the hand edits touched, every test requiring `modes.rkt`, and the Language, keymap, toolbar, publishing, recovery and opening tests); then 33 more that name a Language or ask its chain (and `platform-lint-test`): 32 of 33, `context-menu-test` the same class, fixed after and passing. **Left for a cleanup (the lead's call, 2026-12-18):** the claimers answer the Language itself, so `old-name?` (K's "old names" note) is now always #f and what branches on it (editor.rkt's 'mode-changed listener, new-buffer!, tab-codec's fallback) does nothing. **Saved names:** entries naming the old names (shortcuts, toolbar, per-Language settings) work as before; an entry naming an engine Language (`markdown-engine-mode`, which the twins honored, e.g. a button added from a note during the switch) silently stops applying; **Crash backups** (the lead's request after review, outside the row): one written before R names its engine Language by its name then, and `restorer-for` found none, so even a file-backed note or code file came back as Plain Text. `recovery.rkt`'s `read-snapshot` now reads `<x>-engine-mode` as `<x>-mode` (`plain-text-…` as `text-mode`) unless a Language of that name exists; read-time only, nothing on disk changes (the suffix is built from parts, so the script leaves it alone); `recovery-engine-test`: a `.md` backup so named comes back as markdown-mode. **For the release notes:** a person's own `init.rkt` or extension that named an engine Language must name the old one: e.g. `(define-mode memo-mode #:parent 'markdown-engine-mode …)` now finds no codec, and its files fail to open with "no Language with a codec takes …". The engine names were public for days and releases are v0.x: no alias. No migration (the brief). Also left: `adopt!`'s undo forgets the code Language but not its tab engine, restorer or kind (as the twins' were left before). Hand-over: `R-handover.md` in the lead's notes folder. | `mode.rkt`, `modes.rkt`, `lang-*.rkt`, `publish-settings.rkt`, `toolbar.rkt`, the scripted edit everywhere | Opus |
| 4 | **G9** | The lint test (code only) and the done check **As built (2026-12-18, branch `claude/wave3-g9-e5ccd7`; not merged):** `tests/textpct-lint-test.rkt` reads every module of `rackmac`, the four libraries, `tools`, `main.rkt` and `tests` as syntax (`read-syntax`, so `;`, `#| |#` and `#;` comments are gone) and runs three checks. (1) No identifier, keyword or string naming `text%`, `editor-canvas%`, `snip%` (so `string-snip%`), `style-delta%` or `style-list%`; in `tests/` only identifiers count, because a test message may still say `text%` (the done command greps `rackmac` and `tools`, strings included). (2) No `--text%` or `RACKMAC_TEXT_ENGINE`, anywhere. (3) No `send`, `send/apply`, `send*` or `dynamic-send` of a method only `text%` has (from the class itself, less the names any other `racket/gui` or `racket/draw` class has) unless a class in the scanned code defines it (`define/public` and the other `define/…`, `public` … , `interface`); `is-modified?` and `set-modified` are the two kept (K). Rule 3 goes by name, not by receiver type, so a document that defines `insert` hides a stray `(send tab insert …)`. `docs/` and the test file itself are not read. Self-checks: planted `(new text%)`, the family, `--text%`, `RACKMAC_TEXT_ENGINE`, a `text%` method sent (also through `send*` and `dynamic-send`) fail; comments, the two kept names and a method of ours pass; a module planted in `rackmac/` is caught on its code line, not its comment line. **On `main` it failed with 25 name hits and 3 sends; the lead's yes (2026-12-18) put the five leftovers in G9's row, and they are fixed (`841886f`): `rackmac/doc-text.rkt` removed (nothing required it; no test); `theme.rkt`'s `editor-style-list`, `standard-style`, `prose-style` and `apply-base-style!` removed (only the old editor read them; `set-theme!` and `set-font-size!` no longer call it); `surface-themes-test`'s "Standard and Prose carry the text color" case dropped (the engine's colors stay checked by its "notes: heading, link, quote and code styles are re-derived from the tokens" case; the canvas case stays, now its own case); `patch.rkt`'s dead `is-locked?` probe; `tools/structure-bench.rkt`'s message; `rackmac-text/bench/bench.rkt`'s `text%` arm (bench stays scanned, and `rackmac-text` needs no `racket/gui`). On a scratch merge of this branch with U's `da6fc63` the lint passes (7 of 7 files: textpct, platform-lint, surface-themes, patch, typography, doc-style, seam), and the compile line is clean. HM2 and R have no hits.** Not run: the done command 3 (the full sweep). | `tests/textpct-lint-test.rkt` (new), `rackmac/doc-text.rkt` (removed), `rackmac/theme.rkt`, `rackmac/patch.rkt`, `tools/structure-bench.rkt`, `rackmac-text/bench/bench.rkt`, `tests/surface-themes-test.rkt` | Sonnet |

**The briefs.** Each piece follows "The briefs" above (compile line, affected tests only, never the full sweep,
As-built note in its row here, no merge or push) and asks the lead before editing a file outside its row. Each
leaves a hand-over note, `<piece>-handover.md`, in the lead's notes folder (branch, commits, tests run and their
results, what it did not do), as E1 did: a session the owner starts does not report to the lead by itself. **Tests run
one way** (`racket tools/sweep.rkt --log <own dir> <files>`), and a LOG result is a failure.

- **#584, extension code Languages get an engine colorer** (`gh issue view 584`). Let an extension's code Language
  give a lexer (or a colorer) through `rackmac/api`, registered with `register-code-colorer!`, so it opens on the
  engine and colors there as the built-ins do (read `lang-code-engine.rkt`, `text-engine/code-colorers.rkt`,
  `mode.rkt`'s `#:highlighter`, and `lang-pollen.rkt`, which registers its colorer with its Language). One with only a
  `#:highlighter` opens on the engine uncolored, says so once in Messages, and never falls back to `text%` (the
  highlighter machinery itself is G6's and G7's to delete). Document it in the extension guide (`docs/DEVELOPMENT.md`
  or wherever it lives) and convert any example extension; say if there is none. **Done when** a test loads an
  extension's code Language the way extensions load and it opens on the engine with its tokens as marks, and a
  highlighter-only one opens uncolored without error. Ask before editing `mode.rkt`, `buffer.rkt` or
  `text-engine/view.rkt`.
- **T1 and T2, the tests off the old editor.** No app code changes. For each test file in your row: a case that
  drives a tab's `text%` (`new-text%-tab!`, a tab sent a `text%` method other than `is-modified?`/`set-modified`, an
  `editor-canvas%`, `on-event`/`on-char` on the tab, a setting or `RACKMAC_TEXT_ENGINE` set to reach `text%`, an
  "(old editor)" label, an old-editor Language chosen to get `text%`) is rewritten onto the engine through
  `rackmac/api` and the seam, or deleted when an engine test already covers it (name that test in the commit
  message). **A rewritten case that fails because the engine lacks the behaviour is kept, failing or skipped with
  a comment naming the gap, and listed in the As-built note; it is never deleted** (clipboard history's engine path,
  for one, was never checked). A case that tests the switch itself is deleted (G6 deletes the switch). Where a test needs the engine
  Language by name, use the engine's current name (`markdown-engine-mode`); G6 renames them all at once. T2 owns
  `ui-harness.rkt` and `docling-page-util.rkt`: T1 asks T2 (through the lead) for a helper it needs. **Done when** the
  method-name grep above, run over your row's files, finds no `text%` method sent to a tab except
  `is-modified?`/`set-modified`; `grep -nE "new-text%-tab!|RACKMAC_TEXT_ENGINE|text-engine-(plain-text|markdown|code)\b|old editor|editor-canvas%|text%"`
  finds nothing in them; and they pass with the engine. They need not pass with `--text%` any more: list the files
  that no longer do, so the lead's `--text%` sweep of the branch expects exactly those.
- **K0, unhook.** K's session makes it its first commit, from `main` after T1, T2 and #584 merge: `modes.rkt`'s
  old-editor `define-mode`s keep their names but lose every reference into the old editor's modules (the `text%`
  locals, highlighters, enable hooks: `markdown-edit!`, `markdown-flush!`, `markdown-link-at`, `markdown-highlight!`,
  `markdown-view-enable!` at `modes.rkt:56-66` and the like), and `app.rkt` and `modes.rkt` drop the requires of
  modules E-b and E-c empty whole (`md-fold`, `md-front-matter`, `md-checkbox`, `md-strike`, `spell`). **Done when** the
  compile line is clean and no hub names an export of a module in E-b's or E-c's row except the survivors E-b and E-c
  keep. The lead sweeps it alone and may merge it alone; E-b and E-c branch from it.
- **K, the cut.** Opus. Read Fable's proposal §1.3, §2.1 and §3 first (in the lead's notes folder:
  `fable-textpct-proposal.md`).
  1. **Probe cut first:** on K0, make `buffer%` `(class object% …)` with only its own methods, stub
     `frame.rkt:400`'s `set-editor`, compile, and ask the lead to sweep it. Its failures and LOG lines (method, class,
     file) are K's work list; put the list in your hand-over.
  2. **Every tab has a document, never `#f`:** `make-tab!` (`editor.rkt:33`) attaches an empty plain-text engine
     document at once through the registry `tab-engine-for` uses; a Language's codec or `set-mode!` replaces it.
     `buffer-document`'s fallback to the tab (`document-view.rkt:29`), `buffer%`'s `document<%>`, `pdf-export.rkt:111`'s
     bare `buffer%` and every `(eq? d b)` / `text-buffer?` "the tab is its document" branch go (about 20, e.g.
     `buffer-caret.rkt:10-13`, `buffer-api.rkt:466-490`); read each, since they flip without an error.
  3. **The document owns "modified":** the tab's `is-modified?`/`set-modified` ask the document and run
     `'buffer-modified-changed`; the eight mirror sites above, `mark-modified-by-tab!` and `mirroring?` go. One save path,
     the tab's (`buffer.rkt:330-338`); check the engine document's `save-to!` has no caller and drop it from `document<%>`.
  4. **Entry points 1-10 closed:** Docling's `give-back-text!` and the table's `show-as-text!` attach a plain-text
     engine document; the `mode-changed` fallbacks (`basic-document`, `lang-plain-text`, `lang-table`) move the text
     into the new Language's engine document (T1's skipped Save-As-to-`.md` case then passes); a Language neither
     registered nor claimed opens as its parent does on the engine; a binary file opens no tab and says Rackmac can't open it (the owner's answer 1);
     the Scratch Pad's starter text through `#:text`; the three settings, their claimers' checks,
     `RACKMAC_TEXT_ENGINE`, `new-text%-tab!`, `ui-harness.rkt`'s `render-document`, `mode.rkt`'s `#:highlighter` slot.
  5. **The old names between K and R** stay as hidden parents with no behaviour: choosing one resolves to its engine
     Language, as `generated-tab-mode` (`editor.rkt:65`) and Save As (`commands.rkt:113`) already do, without a setting.
  6. **The tab's surviving sends** go through the seam (Fable §3's table: `buffer-selection-or-false`,
     `set-buffer-selection!`, `replace-range!`, `buffer-text`, `buffer-length`, `call-with-edit-group`; `erase`,
     `lock`, `clear-undos` on an engine tab are deleted). `context-canvas%` and `input.rkt`'s `text%` key path go;
     `clipboard-history` takes its history from the engine's copy; `doc-text.rkt` goes; #592. From T2:
     `workflow-test` and `docx-view-test` use `(main-canvas)`.
  7. Check what is saved under a removed key (recovery snapshots, session files, settings files with the three
     settings): an old value is ignored without an error.
  **Done when** `buffer%` is `(class object% …)` and implements no `text%` method; on the trial merge of K, E-b and E-c
  the sweep passes with no LOG; the probe list is empty. **Before K merges, the owner's 15-minute live check (#577)**
  in the real app, which the lead arranges. Ask the lead before editing a file in E-b's or E-c's row.
- **E-b, Markdown's old editor emptied.** Sonnet. From K0. Delete in place the `text%` halves of `md-style`, `md-view`,
  `md-view-commands`, `md-links`, `md-toolbar`, `md-format` (including every old-name check that guards one, such as
  `md-format.rkt:276`), and empty `md-fold`, `md-front-matter`, `md-checkbox`, `strike`, `md-strike`. **Keep every export
  a file outside your row requires**, even if dead (`md-style`'s `markdown-parser-document`, `note-style-names`,
  `indent-step`, `hang-indent`; `pdf-export.rkt:98`'s `markdown-style-for`; what `lang-markdown-engine.rkt` takes from
  `md-view`): U removes or moves them. List in your hand-over each kept export and who requires it. **Done when** these
  modules send no tab a `text%` method, subclass no `snip%`, use no `style-delta%`, and their tests pass.
- **E-c, spell, Find, marks, colors emptied.** Sonnet. From K0. Delete in place the `text%` halves of `spell.rkt`
  (`:228-341`), `find-highlight.rkt`, `extension-marks.rkt` (`text%-set-marks!` and friends), `ui/find-bar.rkt`,
  `highlight.rkt` (the `text%` highlighter; `racket-token-key` stays), `headings.rkt`, `outline-structure.rkt`,
  `text-engine/structure.rkt` (the `text%` tab's structure). `buffer-api.rkt`'s `text%` branches are K's. Same rule:
  keep every export another row's file requires, and list them. **Done when** as E-b.
  **As built (2026-12-17, branch `claude/ec-spell-find-marks-289d1f`):** every `text%` half is gone from the ten files.
  `spell.rkt` is the engine-only layer (system checker, setting, suggestions, Learn, Ignore, Check Document Now, Edit >
  Spelling; the idle-timer path, paint hook and per-tab state are gone; `app.rkt`'s commands work unchanged);
  dropped exports: `spell-checkable?`, `spell-flush!`, `spell-pending?`, `spell-held`, `spell-release-held!`,
  `spell-ticks`. `find-highlight.rkt` keeps `set-find-highlights!`, `clear-find-highlights!`, `find-highlight-ranges`
  (engine documents only) and the two pure painters. `ui/find-bar.rkt` lost its `'text-edited` hook and the snip
  placeholder strip. `headings.rkt` lost the `text%` size gate and the `'document-restyled` hook. **Kept for other rows (U
  drops them):** `extension-marks.rkt`'s `text%-set-marks!`, `text%-clear-marks!`, `text%-mark-ranges`,
  `text%-mark-style`, `text%-mark-names` (stubs; `buffer-api.rkt` calls them in its `text%` branch: K deletes it);
  `text-engine/structure.rkt`'s `text-structure` and `markdown-document-structure` (stubs that raise; same caller);
  `highlight.rkt`'s `apply-highlight-spans!` and `highlight-markdown!` (no-ops; `lang-scribble`, `lang-pollen`,
  `md-view` call them), `racket-token-key` is real. `find-highlight-test` now uses a stand-in engine document. 29 test
  files pass (spell, Find, marks, headings, outline, structure, extension-api, window, vocab and the rest of the list in
  `E-c-handover.md`).
- **U, unlink.** Sonnet. After stage 3 merges. `git rm` what E-b and E-c emptied; move the survivors into modules
  with honest names (e.g. `md-style`'s parser helpers); drop dead exports and their require lines. **Done when** the
  compile line is clean and nothing requires a removed module.
- **R, the rename.** Opus. After stage 3 merges (beside U; touch different files or run after it). A script, kept in
  `tools/`, renames `plain-text-engine-mode` to `text-mode`, `markdown-engine-mode` to `markdown-mode`, and each code
  child to its parent, in code and tests, so it can be re-run on a newer `main`; by hand: the `define-mode`s (fold each
  engine Language's codec, view, keymap into the old name; `text-mode` is the root, so check no child inherits a codec
  or claimer it should not), labels without "(old editor)", `share-user-entries!`, `mode-user-twin`,
  `publish-setting`'s use of it, the twin tables. Saved names (`toolbar-file.rkt`, shortcuts, per-Language settings)
  then need no migration. **Done when** no `*-engine-mode` name is left and the affected tests pass.
- **G9, the lint test and the check.** Sonnet. `tests/textpct-lint-test.rkt`: on each module's code with comments
  stripped (read it as syntax), no `text%`, `editor-canvas%`, `snip%`, `style-delta%`, `style-list%`, `--text%` or
  `RACKMAC_TEXT_ENGINE`, and no `send` of a `text%` method name that no surviving class defines (in the spirit of
  `platform-lint-test`). No comment rewording (the owner's answer 2). Mark the Wave G map done, run the done commands,
  report.

**Engine work placed (Fable §2, the lead's order).**
- **#563, range removal in decoration sets:** may run beside stage 3 as its own piece (`rackmac-text/rangeset.rkt`,
  `decorations.rkt`, one line per caller: `md-engine-styles`, `md-engine-inline`, `line-decorations`, `spell-marks`,
  `docling-page`, `md-engine-folds`, `layout`; none in K's, E-b's or E-c's row). `8d0f113` did the code worker only.
- **#562, style runs** (`layout.rkt:236-243`, confirmed): after G; with it #585 and the 5 MB code keystroke.
- **#583, `text-offset->line`:** not reproduced by Fable (0.9 to 3.1 µs a call at 5.6 MB); said on the issue
  (2026-12-17, the owner's yes). Measure inside the colorer, then close.
- **#590:** small (`state.rkt:65-74` has an unused map slot); after G.
- **Per-view state for splits:** not in wave 3 (the owner's answer 4). **Edit groups, one background-job mechanism:** wait.

**The owner's answers (2026-12-17, "Yes" to the lead's recommendations).**
1. **A binary file, after the cut, opens no tab:** a message says Rackmac can't open it (no read-only page of its
   bytes). K does it.
2. **Comments that explain history may keep `text%`.** Done means no `text%` in code; G9 is the permanent lint test,
   on code only, and no rewording piece.
3. **A 15-minute live check in the real app (#577) before K merges:** the lead asks the owner when K is ready.
4. **No per-view rework now:** #585-#587 stay later polish, outside wave 3.
Also approved and done: the #583 comment (posted); the Scratch Pad fix ahead of K (`662b0e6`, entry point 10 closed:
`new-buffer!` `#:text`, with `tests/scratch-pad-test.rkt`, which fails without it).

**The owner's answers (2026-12-18, relayed by the beyond-Emacs lead's parent session).**
5. **The rest of wave 3 runs side by side:** HM2 (hide-markup's review fixes), U, R and G9, each in its own worktree,
   led by the beyond-Emacs lead (`local_81b457c7…`); the wave 3 lead stands down when the owner confirms it there.
   Merge order: HM2, U, R (re-runs its script), G9, then the beyond-Emacs plan's wave 4. Briefs: the rows above and
   `wave3-rest-briefs.md` in the lead's notes folder.
6. **Text pasted from another app appears exactly as pasted** (HM2's item 5): Markdown-active characters are escaped
   so a paste never turns into formatting, as in Word; only Rackmac's own copy keeps its Markdown.
7. **HM2's four paste choices are kept as built** ("Keep all four paste choices as built"): a pasted indent of four
   columns becomes no-break spaces; dates and web addresses are still recognized (an address pastes as it is);
   `#` is escaped anywhere in a pasted line; a copy from Source view counts as Rackmac's own. UI-DESIGN §5.3.
8. **HM2 merges with its known limits listed** (the owner's "yes" to the lead's questions; the lead's own check of
   the fourth review's last item stood in for a fifth review: "Your review is good enough"). The limits are in
   HM2's row above; they wait for a follow-up. Merged as `d0173d4` after four independent reviews
   (`HM2-review.md`, `-2`, `-3` and the fourth, in the lead's notes folder); swept 200 of 200 at `68bac21`.

### How the lead merges

Learned on 2026-12-16 and 17: a sweep is only evidence for the commit it ran on, when nothing else touched the
checkout during the run.
1. A piece's session says it is done; the lead reads its diff against the brief.
2. The lead sweeps the branch tip, both ways, in a **detached worktree of its own** at that commit (`git worktree
   add --detach`), never in the piece's worktree (its session may still be editing) and never in the main checkout.
   It records the commit and `git status` after the run.
3. With the owner's yes, it merges (a fast-forward when `main` has not moved; otherwise a merge, then a sweep of the
   merge commit), deletes the branch and the worktree, and updates the piece's row here and `docs/TRACKS.md`.
4. One merge at a time. A session that needs `main`'s newer work merges `main` into its own branch.

If `bin/racket` vanishes again (it did twice, 2026-12-16 16:57 and 2026-12-17 00:01; `brew reinstall --cask racket`
restores it), `tools/sweep.rkt` stops and names the test that was running; that sweep is void.


**Lower on the order now:** Wave H (the platform's hosts and the professional features as extensions; H2 and H3,
the Library index API with Tags as an extension, were started on 2026-12-16 at the owner's click and are finished, not
stopped); the `.docx`, Docling, Pollen and tabular feature issues; the v0.4 to v0.7 issues that touch neither the
engine nor a reader of it.

~~**The one gate no session can pass: the owner's week in the engine (#541).**~~ **Removed (owner, 2026-12-16):**
there is no gate on the owner's use. Wave F runs now (Part 3 question 11), and Markdown switches to the engine by
default as soon as its MVP (above) is merged; the owner's daily use from then on is how its bugs are found.

## The short version

- **Wave C is merged on `main`, in the planned order, and not pushed** (§1.0): #546, #544, #545, then a test that
  an extension's underline is drawn in its colour on an engine tab. The live checks of §1.5, the sweeps with the
  setting on and off, and the housekeeping of §1.6 were done later the same day (below, "Finishing Wave C").
- **After Wave C, the restructure has five waves left** (§2.3): D (the model's remaining readers, the document's
  structure as a state field, and the API's second half), E (code files and the panel views), F (Markdown on the
  engine, the largest, made smaller by the structure field), G (`text%` removed), H (the platform's hosts and the
  professional features as extensions). Chrome steps run beside each wave.
- **Questions for the owner** (Part 3): question 2 is decided (the API keeps its names). Seven of the first eight
  are open. Questions 9 and 10 came from §4.5: question 9 is decided too ("View over text": the CSV grid becomes
  a view over the tab's text and its structure field, piece D5b), and question 10 is open. The one that blocks work soonest: whether to push `main`.

---

## Part 1. Merging the open work into `main`

### 1.0 What happened (added after the merge; from the lead's report and `git log main`)

| Step | Commit on `main` | Note |
|---|---|---|
| #546 | `42b2fde` | merged first |
| #544 | `387a4d7` | merged second |
| #545 | `ff7e4c6` | merged third. Conflict 1: `text-engine/document.rkt` keeps both `spell-marks-extension` and `ext-marks-extension`. Conflict 2: spell check stays "Phase 3, step 4" and #544 became step 5 |
| The integration | `52f2d06` | `tests/extension-api-test.rkt` checks that an extension's underline is drawn in its colour on an engine tab; it fails against a broken style reader |
| The structure proposal | `207cc47` | docs only: TEXT-ENGINE-DESIGN §4.5 (see §2.3, S1 to S5) |

- **The mark-style mismatch of §1.3 was closed on #545's own branch before the merge** (`d906a44`: its view reads
  #544's `hasheq` as a `mark-style`), so the integration commit is the test alone, not the mapping in
  `ext-marks.rkt` that §1.3 proposed. Points 2 and 3 of §1.3's list (one public word for a straight underline;
  refusing an unknown colour name when a style is made) were not checked by this session after the merge; they
  are small and belong to D1 or D5a if still open.
- **The sweep after #545: 178 of 179 files passed** of `tests/*.rkt` (177 files before the merges, 179 after: one new test
  file each from #544 and #545). The four library packages were run apart and all passed, `rackmac-text`'s 6 test
  files among them. 179 + 6 = 185, which agrees with the branches' own 184 and 186 (§1.2): those counts took in
  `rackmac-text/tests/` and, for #545, two files in subfolders of `tests/`. Nothing dropped out (the lead's
  account). The one failure, `docx-view-test`, is older than these merges
  (it fails the same way at `aad0c61`) and has a session of its own. This session ran none of it.
- **Not done yet (when this bullet was written; done since, see "Finishing Wave C" below, except this plan's own
  branch and the push):** the live checks of §1.5, the real macOS checker on the worker among them (#545's last commits
  say it is now covered by a test; a shown window is still owed); the one sweep with the setting on for every
  test; §1.6 (issues closed, sessions archived, `docs/TRACKS.md` brought up to date); this plan's own branch, step 5 of §1.4, which is
  not on `main`; the push, which is the owner's (Part 3, question 1).

- **Finishing Wave C (the next lead, later on 2026-12-13).** The sweeps of §1.5's last row, from `fb30df0`:
  `RACKMAC_TEXT_ENGINE=1` makes `text-engine-plain-text` default on (a settings file or a test that sets it still
  wins), and `racket tools/sweep.rkt [--engine]` runs every `tests/*.rkt` file one at a time under a 240 s alarm,
  a log per file. **With the engine on for every test: 179 of 179 files, 2,124 tests, no failures. With it off:
  179 of 179, 2,124.** Again from `e39aea5`, after the fixes below (the two right-click test files changed mid-run, `83674d6`): off,
  180 of 180 files, 2,127 tests; on, 179 of 180 files, 2,089 tests passed, the one failure a timing race in a new
  case of `context-menu-test` (its wait went from 100 ms to up to 2 s; 38 of 38, 15 runs in a row under load). A probe confirmed that a test opening a `.txt` through `isolated-home.rkt` gets an engine
  document under the switch. What this covers is bounded: 39 test files name a `.txt`, and a test that builds a
  `buffer%` itself never goes through the plain-text claimer, so it tests `text%` either way. #544, #545 and #546
  are closed. The live checks found two bugs: a file whose Language an extension defines opened as plain text when
  named at launch or restored, because `main` opened files before loading extensions (fixed in `06beebe`, a test,
  `tests/launch-extensions-test.rkt`); and the right-click menu is built and tracked by macOS but never seen on screen,
  on engine tabs and on `text%` tabs alike, because it was popped up from inside the right-click's own `on-event`
  (fixed by queuing it: `d96e477` for the engine's view, `d84e96a` for the editor canvas, each with a test).
- **The live checks of §1.5, done (2026-12-13, owner's own runs, then driven by the lead with the owner's word;
  scratch `RACKMAC_HOME`, Dark Mode, after `d84e96a`):**
  - *#545:* a two-finger click and a Control-click on a flagged word show the suggestions, Learn and Ignore, and
    the editing items; choosing a suggestion replaces the word and its underline goes. The real checker on the
    worker and the underlines were confirmed at `f68751b`. Passed.
  - *#546:* the palette, Quick Open and Search Library open with the focus in the field; typing filters; Up, Down,
    Return, Tab and Escape work; the wheel scrolls the palette's list. **A mouse click on a row does not choose it
    and a double-click does not open it** (Quick Open, Search Library): #548. Cause located: in the pickers'
    `'(no-sheet no-caption)` dialog (a borderless window) the click reaches the list with coordinates measured
    from the main window, so no row is found; the recovery dialog, which has a title bar, gets them right. The
    fix belongs to D4 (options on the issue).
  - *#544:* both examples load from `ext/`; Set Bookmark ("Bookmark set.") and Highlight Selection Everywhere
    ("3 highlighted", the selection keeps its own fill) work on an engine tab; a `.kv` named at launch opens as
    the table (after `06beebe`); a row click and Sort by Key work; File ▸ Save writes the sorted bytes. **Command-S
    does nothing while the panel's list has focus** (File ▸ Save works): #549; likely the native list taking the
    key, as #538 found for fields (plan item 12 replaces it), not yet confirmed.

_§1.1 to §1.4 below are the plan as written before the merge._

### 1.1 What is open

`main` is at `aad0c61`, one commit ahead of `origin/main` (`22e8f75`), not pushed. All three branches were cut from
`22e8f75`; `main`'s one later commit is a `docs/TRACKS.md` edit that none of them touch.

| Branch | Issue | Commits | Size | Session | Worktree |
|---|---|---|---|---|---|
| `claude/chrome-4-546-0ee899` | #546 the chrome, step 4 | 3 | 10 files, +234 −89 | idle | clean |
| `claude/te-api-544-5ee058` | #544 the engine in the extension API | 4 | 13 files, +1,229 −21 | idle | clean |
| `claude/te-spell-545-d1aba4` | #545 spell check on a worker | 3 | 12 files, +1,431 −69 | **working** | **5 files changed, not committed** |
| `claude/arch-merge-plan-41c044` | this plan | 1 | docs only | this one | clean |

The main checkout (the session "Project chat sessions and architecture handoff") is on `main`, clean; its last commit
is `aad0c61`. See §3, question 8.

### 1.2 Each branch

**#546, the chrome's palette, pickers and Library search.** Complete against its issue. `picker.rkt`,
`ui/palette.rkt` and `library/search-ui.rkt` use no native control; `list-control%` gained columns and a header;
`label-control%` can stretch. It also fixed a real bug (Library search asked for an event name `list-box%` never
sent, so a double click did nothing).
- *Its own tests:* `controls-test`, `palette-test`, `lib-search-test` updated; `picker-test` and `projection-test`
  unchanged. Its write-up records no whole-suite sweep.
- *Not verified by it:* the dialogs were never used with a pointer or keys in the running app; the modal `pick`
  dialog was never drawn; hover, the scroll wheel and a long list's scroll bar were not looked at.
- *Overlap:* none in code. `docs/TEXT-ENGINE-DESIGN.md` merges cleanly with both other branches (its section sits
  near line 995, theirs near 1202).

**#544, markers, decorations and document providers in `rackmac/api`.** Complete against its issue, with its gaps
written down. Decorations are named sets of ranges (`set-buffer-decorations!` and five others), the same on both
engines; document providers are exported (`codec`, `document<%>`, `document-view<%>`, `attach-document!`,
`basic-document%`), their view described as a panel, as the owner decided. Two example extensions under
`docs/examples/` and `tests/extension-api-test.rkt` (29 cases, each text case on both engines).
- *Its own tests:* a whole-suite sweep with the setting off, 184 files, 2,130 cases, all passing.
- *Left out on purpose, named in its write-up:* `define-mode #:kind` (a provider's tab answers `'text` to the menus);
  the CSV grid moved onto the exported names; the three unchecked methods added to `document<%>` itself. These are
  taken up in §2.3 (Wave D, D5).
- *Not verified by it:* nothing was seen in a shown window; a provider's view was never focused or clicked.
- *Overlap with #545:* `text-engine/document.rkt` and the design doc (§1.3), and the mark style (§1.3).

**#545, spell check on a worker in engine tabs.** Built and tested, **but not final**: the session is still working
and its worktree holds uncommitted changes to `spell-engine.rkt`, `spell.rkt`, `mark-style.rkt`, the test file and
the design doc (about +138 −25). What is committed: a pure state field for misspellings, a worker thread that reads
an immutable snapshot in chunks, results mapped forward through the edits made meanwhile, the right-click menu on
engine views, and the view's mark styles made general (`text-engine/mark-style.rkt`).
- *Its own tests:* `tests/text-engine-spell-test.rkt` (22 cases), including "typing never waits on the checker"
  two ways; a whole-suite sweep with the setting off, 186 files, 2,123 cases. Two files failed once in the sweep and
  passed alone (`docx-view-test`, `window-render-test`).
- *Not verified by it:* **the real macOS checker has never run on the worker**; every test uses a fake one. The
  underline was never seen in a shown window, and the right-click menu was never popped up.
- *Overlap with #544:* as above.

### 1.3 Conflicts and overlaps

A trial merge of each pair, in memory:

| Pair | Result |
|---|---|
| #546 with #544 | clean |
| #546 with #545 | clean |
| #544 with #545 | **two conflicts**: `rackmac/text-engine/document.rkt`, `docs/TEXT-ENGINE-DESIGN.md` |

**Conflict 1, `text-engine/document.rkt`, line 29.** Both add one extension to the list in `make-engine-state`.
Keep both:
`(list (history-extension) fold-extension find-marks-extension ext-marks-extension spell-marks-extension)`.
#544's other changes to the file (the `require`, `current-state`, `dispatch-effects!`, two lines in
`end-group-now!`) do not collide. Update the comment above the list, which names only undo, folds and Find.

**Conflict 2, `docs/TEXT-ENGINE-DESIGN.md`.** Both insert a write-up at the same place and both call it "Phase 3,
step 4". Keep both write-ups. **Numbering: #545 stays step 4** (its issue title and `docs/TRACKS.md` already say
so); **#544 becomes step 5**. Change #544's heading and its "Built as step 4, above" under plan item 6; its code comments name
"plan item 6", which stays (check with `grep -rn "step 4" rackmac tests docs/examples` after the merge).

**The overlap no test catches: what a mark's style is.** This is the main risk of the merge.

| | #544 (`extension-marks.rkt`, `ext-marks.rkt`) | #545 (`text-engine/mark-style.rkt`, `view.rkt`) |
|---|---|---|
| A style is | an immutable `hasheq` with `'kind 'extension` | a `mark-style` struct |
| Underline | `'line` or `'wavy` | `'straight` or `'wavy` |
| Its color | `'color` | `underline-color` |
| Unknown role | accepted | refused when the style is made |

#545's view draws any spec that is not `'match`, `'spelling` or a `mark-style` struct **as a Find-style wash**. So
after both merge, an extension's underline or color on an engine tab is drawn as a plain wash, silently. Both test
suites still pass: #544 tests its hash, #545 tests its struct with a hand-made "extension" style. #544's write-up
expected this ("mapping this hash onto it is one function in `ext-marks.rkt`").

**The integration commit (the lead's, after both are merged):**
1. In `text-engine/ext-marks.rkt`, turn the extension's style into a `mark-style` (`make-mark-style`) where the
   decoration set is built, so the view receives a struct. `text%` tabs keep reading the hash.
2. Settle one public word for a straight underline. Recommended: keep the API's `'line` (it is what #544 exports
   and documents) and map it to `'straight` inside; or rename one side. Either way, one spelling in `rackmac/api`.
3. Settle role checking: `decoration-style` in the API should refuse an unknown color name when the style is made,
   as `make-mark-style` does, using `mark-style.rkt`'s `known-style-role?`.
4. Add one test through `rackmac/api` on an engine tab that checks **pixels**: a set with `#:underline 'wavy
   #:color 'error` draws an underline and no wash. This is the test that fails today on the merged tree.
5. Confirm #544's "visible gap" is gone: #545 limits the "current match" look to Find's marks, so Highlight
   Selection Everywhere should keep the selection's fill. Remove that paragraph from #544's write-up if so.

**To check by eye, though nothing overlaps:** #545 gives the engine's view a right-click and changes
`ui/context-menu.rkt`, which no other branch touches. Check a right-click in an engine tab in the live pass.

### 1.4 The order, and why

1. **#546 first.** No shared code with the others, a clean merge, and it puts the columned list on `main` before
   later chrome work leans on it. Wave C's decision ("side by side with #544") allows any order; this one costs
   nothing.
2. **#544 second.** It is idle and finished, and #547 can only start once it is on `main` (owner: "#547 after it").
   Merging it before #545 also means the mark-style reconciliation is written once, against #545's final shape.
3. **#545 third, when its gate is met:** its session idle, its worktree clean, its final tip re-read
   (`git log main..`, `git diff --stat main...`), and the trial merge re-run. The lead resolves the two conflicts of
   §1.3 in the merge commit.
4. **The integration commit** (§1.3), on `main`, by the lead.
5. **This plan's branch**, docs only (it adds one file and one bullet to `docs/TRACKS.md`).

Each merge is `git merge --no-ff`, no pull request, as the earlier waves were. If #545 is not ready when the first
two are done, steps 1 and 2 can be verified and (with the owner's word) pushed on their own, and #547 can start.

### 1.5 Verification before each merge is pushed

The house rules apply: compile first
(`raco make $(find rackmac tools -name '*.rkt' -not -path '*/compiled/*' -not -name info.rkt)`, then the four
libraries, `rackmac-text` included), then every test file **one at a time** under a 240 s alarm, the two Scribble files with `-j 1`.

| After | Run | Why |
|---|---|---|
| #546 merged | The merged tree equals the branch's tip plus one docs commit, so its code is as tested; but its write-up records no full sweep. Run the whole sweep once here; it is also the baseline for the next two. `picker-test` three times (#540). | #540 is open and this branch rewrote the picker |
| #544 merged | `extension-api-test`, `seam-test`, `text-engine-seam-test`, `matters-test`, `init-test`, `palette-test` (the pickers now sit under an API that grew) | no code overlap with #546, so a targeted run is enough before #545 |
| #545 merged, conflicts resolved | **The whole sweep, mandatory.** | #544's engine-view tests draw through the `view.rkt` #545 rewrote; neither branch has run against the other |
| The integration commit | the new pixel test, `extension-api-test`, `text-engine-spell-test`, `text-engine-features-test`, `spell-test` | |
| All of Wave C | **One sweep with the setting on for every test**, by whatever means the tests honour (a changed default kept out of the commit, or an environment switch; which works is to be found out, and is worth a small tool). Record which files fail and why. | Phase 3's "done when" says the suite passes "with the setting on and off"; so far every sweep ran with it off and only the files that turn it on themselves cover it |

**Live checks** (the owner away from the Mac; announce each launch and capture; scratch `RACKMAC_HOME`; no
keystrokes while the owner is active; never click Allow):
- **#545, a gate, not a nicety:** open a plain-text file with the engine on and **the real macOS checker**. Look
  for the underline, type through a flagged word, right-click it. The `badPop` crash of 2026-12-12 in
  `spell-mac.rkt` was never explained, and this is the first time that code runs off the GUI thread. If it aborts,
  #545 stays behind the setting (it already is) and the crash becomes Wave D's first job.
- **#546:** the palette, Quick Open and Search Library with pointer and keys: Up, Down, Return, Escape, Tab, a
  double click, the wheel over the list, first focus in the field.
- **#544:** load `docs/examples/bookmark-and-highlights.rkt` and `key-value-document.rkt` from a scratch `ext/`
  folder; set a bookmark, highlight a selection, open a `.kv` file, click a row, Save.

### 1.6 After the merges

- Close #544, #545, #546. Archive the three sessions; delete the branches and worktrees. Take their "not done" and
  "not verified" lists into `docs/TRACKS.md` (they are folded into §2.3 here).
- Update `docs/TRACKS.md` "Start here": Wave C merged, the test count, the next wave. Its Track 1 and Track 4 rows
  are also stale: they say `rd-track-497`, `rd-comments-edit-499` and `tab-grid` are "not merged", and `git log
  main` shows all three merged (`a9f6a80`, `d78fa0a`, `39516f5`).
- Add the engine's steps 4 and 5 to `docs/HANDOFF-2026-12-13-ARCHITECTURE.md`'s table, or write the next hand-off.
- Pushing `main` is the owner's (§3, question 1).

---

## Part 2. Finishing the architecture

### 2.1 What "better than Emacs" means here, in one paragraph

Emacs's core is a mutable buffer, one thread, a global "current buffer", hooks that are bare names, and a display
engine nobody outside C can extend. Its strengths are the ones Rackmac keeps: a small core, commands, a live
language, self-documentation. Rackmac's design replaces the weak half: **text is an immutable value; every edit is
one transaction that extensions can refuse, rewrite or observe; positions and decorations are values that map
through edits; undo is a tree; views are separate from state; background work reads snapshots; the API has
contracts.** All of it serves the product, not programmers: a lawyer's note never freezes while it is spell-checked,
indexed, autosaved or exported; nothing typed is lost; a firm's extension cannot corrupt a document, because it
can only propose transactions. None of it appears in the product under an Emacs name.

### 2.2 Where the code still has Emacs's shape (read on `main`, 2026-12-13)

Each row is a place where the old design is still what runs, with what replaces it and the wave that does it.

| # | Emacs-shaped today | Evidence | The better design | Wave |
|---|---|---|---|---|
| 1 | **The document is a mutable buffer.** `buffer%` is a subclass of `text%`; Markdown, code, and the mirrors of `.docx` and CSV all live in it | `buffer.rkt:38`; 39 files name `text%`; 29 uses of `text-document?` gate features by engine | One immutable state per document, changed only by transactions | E, F, G |
| 2 | **Two text engines** (against DESIGN principle 5) | the engine opens only plain text, behind `text-engine-plain-text` | One engine; the setting removed | F, G |
| 3 | **Work on the GUI thread, on timers.** Autosave encodes the whole text on the GUI thread; `text%` spell check runs in slices on it; Markdown restyle and syntax coloring run on it | `recovery.rkt:149,187`; `spell.rkt`; `md-style.rkt`; `highlight.rkt` | Readers take a snapshot and work off the GUI thread; results come back as effects mapped forward | C (#545), D, E, F |
| 4 | **A global "current buffer".** One mutable variable; a placeholder buffer exists so it "always returns something" | `editor.rkt` `current-buffer`; 165 calls of `(current-buffer)` | A current **view** per window pane; `current-document` as a parameter (REPLAN §6, deferred "with panes") | D (design), E (splits) |
| 5 | **Hooks are bare symbols with no contract.** 47 names fire; 120 `add-hook!` calls in core; a mistyped name does nothing | `hook.rkt`, `hook-names.rkt` (a table and a test, added for M7) | For edits: transaction filters and listeners (#547). For the rest: hook values with contracts (REPLAN §6 `hooks-registry`) | D (#547), H |
| 6 | **Edits are seen one at a time, after the fact.** `'text-changed` and `'text-edited` are the only way a feature learns of an edit on `text%` | callers of those hooks | A listener gets the whole transaction; a filter can refuse it (replaces `typing-refusal`, read-only-by-`is-a?`) | D (#547) |
| 7 | **Buffer-local variables.** `#:locals` on modes | 7 files | Settings resolved document → Language → global (REPLAN §6, adopted, migration unfinished) | H |
| 8 | **A closed list of document kinds.** `active-kind` is a fixed `cond` over Language names | `document-kind.rkt` | `define-mode #:kind`, a registered kind for menus (PLATFORM §10.3 point 3) | D |
| 9 | **Core features extensions cannot reach** (against principle 4). The sidebar's five sections are fields of one class; the Library index is private; export is hard-wired | `library/sidebar.rkt` (625 lines); PLATFORM G2, G3, G5 | Hosts and registries: sidebar sections, index readers, an export registry | H |
| 10 | **A pseudo-document for messages** | `messages-buffer?`, 7 uses | Racket loggers feeding an Activity list (REPLAN §6 `loggers`) | H |
| 11 | **Linear habits over a tree.** Undo is a tree in the model, but nothing shows or chooses a branch | `rackmac-text/history.rkt`; no UI | A plain "Version history of this session" list, office wording | E or later; needs the owner (§3, q. 6) |
| 12 | **Native controls left in the window** | `ui/panel-view.rkt` (button, field, choice, checkbox, label), `panels.rkt` (button), `frame.rkt` (`tab-panel%`), `docx-document.rkt` and `table-document.rkt` (labels). The sidebar has none: its filter row is already painted | Rackmac's own controls (chrome steps 5 to 8) | D to F, beside the engine |

Not Emacs-shaped but stale, and they mislead new sessions: DESIGN.md §1 principle 1 ("buffers, keymaps, commands,
and a redisplay loop") and its "drawn by native controls"; `docs/PRODUCT.md`'s "Native controls" and "returns as an
opt-in preset later"; `docs/UI-DESIGN.md` §0's "v0.8 preset". See §3, question 3.

One thing to say exactly, because the plan depends on it: **a Racket thread gives responsiveness, not a second
core.** #545's worker is a Racket thread; the GUI stays live because the work is chunked and the scheduler
preempts, and a foreign call still runs to its end. That is right for spell check. For autosave of a 100 MB file,
the Library index and export, whether a thread is enough or a place (a real OS thread, with the text copied or
shared as bytes) is needed is a **design decision each of those pieces must make and measure**, not an assumption.

### 2.3 The waves after Wave C

Rules that held and still apply: one fresh session per piece, briefed with its issue and design section and the
files the other sessions own; pieces in one wave touch different files; the lead merges with `--no-ff` after a
combined sweep; every engine piece runs its tests with the setting on and off. Issues below marked _(to file)_ do
not exist yet; this plan files nothing.

**Chrome track (beside every wave; Sonnet unless said).** One step per wave so no two sessions share files.

| Step | What | Files it owns | Done when |
|---|---|---|---|
| 5 | **`panel-view.rkt` on Rackmac's controls**; the right slot's button. (The design's list also names the sidebar's filter field; on `main` that row is already painted, `filter-row%`, so nothing is left there) | `ui/panel-view.rkt`, `panels.rkt` | no native control in a panel; panel golden tests pass in light and dark. **Opus**: `panel-view.rkt` is what every described view, the Comments panel, Matters and #544's providers draw through |
| 6 | The document tabs | `frame.rkt`'s `tab-panel%` → a `tabs-control%` | close buttons, dragging, the tab menu; menu and window goldens pass |
| 7 | The start screen | `ui/start-screen.rkt` | drawn through `gfx.rkt`; its boxes are `button-control%` |
| 8 | The rest | `docx-document.rkt`, `table-document.rkt` labels | the chrome's "done when": no `racket/gui` control in the window but canvases, layout panels, the menu bar, right-click menus, alert boxes and system panels |

---

**Wave D: the model's remaining readers, the document's structure, and the API's second half.** #544 is on
`main`, so it can start.

**Wave D as started (2026-12-13, the Wave D lead, owner's yes).** What Wave C changed for this wave:
- **D4 takes #548 and #549.** #548: a click on a picker row does not choose it, because the borderless
  (`no-caption`) picker dialog gets mouse coordinates measured from the main window (`ui/palette.rkt`).
  #549: Command-S does nothing while a provider panel's list has focus (File ▸ Save works); likely the native
  list taking the key, which chrome step 5 replaces. Both are in files no other Wave D piece touches.
- **Startup order:** extensions and `init.rkt` now load before the files named at launch open, and before recovery
  and session restore (`06beebe`, `launch-documents!` in `app.rkt`). D2 (restore on the state) builds on that order
  and must keep it; `tests/launch-extensions-test.rkt` guards it.
- **Sweeps:** `racket tools/sweep.rkt` runs every `tests/*.rkt` one at a time; `--engine` (or
  `RACKMAC_TEXT_ENGINE=1`) turns the engine on for every test that does not set it. The lead runs both after each
  merge; each piece runs its own tests both ways.
- **Owner question 10 is decided:** a Language with no structure provider gets paragraphs (S2).
- **D3 merged** (`71704b3`, TEXT-ENGINE-DESIGN §5.1). Owner, 2026-12-13: Undo works across both panes of a split
  (one history per document); Source and Formatted are chosen per pane. §5.1's questions 3 and 4 are open.
- **Merged:** D3 `71704b3`, S1 `2d6c764`, D0 `a2bdb3e` (issues closed, sessions archived).
  Then D4 `8dcfdaa` (#549 fixed), #556's flaky render fix `fa63733`, S2 `0f59a97`, D1 `4da5b5c` (at the merge
  `extension-transactions` moved to priority 110, after the structure field's 100), D2 `63e47fd` (a Racket thread
  suffices for a 100 MB backup; no place). D1's follow-ups are #558. **Started:** D5b part 1 (#557, the CSV and TSV
  provider) and S3 (#559). Then D5b part 1 `f45e687`, S3 `63336b6`. Sweeps
  on `main` after D1, D2 and S2: 186 of 186 both ways. **Filed, not started:** D5a #560 and S4 #561 (both can start now,
  side by side); D5b part 2 after D5a; #558 after D5a (both touch `api.rkt`). **Started from `a2bdb3e`:**
  D1 (#547), D2 (#554), S2 (#555); D4 (#553) still running. #548: a real click on a Quick Open row works (owner), so
  the live check's synthetic click was the likely cause; Search Library and the Command Palette are to be clicked
  live after D4. D1 and S2 may each add one require line to `text-engine/document.rkt`, which D2 owns (D0's registry
  needs its modules loaded).
- **Filed:** D0 #550, S1 #551, D3 #552, D4 #553, D2 #554, S2 #555.
- **Started now, side by side, each in its own worktree:** D0, S1, D3, and D4 with #548 and #549. Then D1, D2 and
  S2 after D0 (S2 also after S1), and on through the table below.

| Piece | What | Files it owns | Depends on | Model |
|---|---|---|---|---|
| D0 _(to file; small, first)_ | **State extensions register; nobody edits the list.** Wave C's one code conflict came from two branches each adding to the list in `make-engine-state`. D1, D2 and E1 would each do it again. A small registry (`register-engine-extension!`, in order, per document kind) so a feature adds its field from its own file | `text-engine/document.rkt` and a new small module | Wave C merged | Sonnet |
| D1, #547 | Transaction filters, listeners and state fields in `rackmac/api` | `api.rkt`, `buffer-api.rkt`, a new module under `text-engine/` (name to choose), a new example and test | #544 merged; D0 | Opus, high |
| D2 _(to file)_ | Autosave, recovery and session restore on the state (Phase 3 plan item 4) | `recovery.rkt`, `session.rkt`, `recovery-worker.rkt`, `lang-plain-text.rkt` | D0 if it needs a field | Opus |
| D3 _(to file)_ | Design only: the current view. A short section in TEXT-ENGINE-DESIGN §5: what `current-buffer` means with two views of one document; which of the 165 callers want the document, which the view; the `current-document` parameter | docs only | none | Opus or Fable |
| D4 | Chrome step 5 | above | #546 merged | Opus |
| D5a, #560 | Close two of #544's three gaps: `define-mode #:kind` and a registered kind in `active-kind`; the three unchecked methods stated in `document<%>`, and with them §4.5's outline query for document providers. **As built (branch `claude/peaceful-kowalevski-58ec94`, not merged):** (1) `#:kind` was already `register-mode!`'s keyword for major/minor; that is now `#:minor? #t` (the struct field `mode-role`), `#:kind 'major` / `'minor` raise naming it, and `#:kind` is the document kind (a symbol; `'start` refused). `mode-document-kind` reads it through the Language's ancestors; `active-kind` answers it before its fixed `cond` (`registered-kind`), so `kind-signature`, the menus' shape, `register-menu-scope!` and every `#:when` that asks `active-kind` follow it. The built-in predicates (`table-document?`, `docx-document?`...) stay keyed on Language names, since core sends those documents their classes' methods: D5b's `table-mode #:kind 'table` changes nothing there. `rackmac/api` exports `active-kind`; `docs/examples/key-value-document.rkt` says `#:kind 'key-value` and adds a "Key-Value" menu command gated on it. (2) `document<%>` states `begin-edit-sequence`, `end-edit-sequence`, `can-do-edit-operation?` (`docx-document%` lacked the edit sequences: no-ops added); `document-view<%>` gains `document-outline` (a list of `structure-heading`, offsets in `document-text`), implemented by `basic-document%` (none), `table-document%` (none), `docx-document%` (its outline-level paragraphs; `lang-docx.rkt`'s headings provider now maps from it) and the engine's document (its state's structure). The query is `buffer-outline` in `buffer-api.rkt` (beside S3's, so one file outside the row's list): a text tab's `structure-outline` of `buffer-structure`, a provider's through `document-outline`, and first a Language's `outline` local when it sets one (Docling's, whose page is a text tab but whose headings come from its model; `lang-docling.rkt` maps them from `docling-headings`). The API's `attach-document!` refuses a document that is not a `document-view<%>`, naming the methods it lacks (core's stays lenient: tests attach bare models). `headings.rkt` and the Outline sidebar are untouched (S4); moving the sidebar onto `buffer-outline` is S4's or later. Tests: `tests/extension-api-test.rkt` (kinds through the real registry and menu bar, both engines; the old meaning refused; the missing-method errors; `buffer-outline` for the example, a test provider with headings, text tabs on both engines, and a `.docx` and a Docling page agreeing with the Outline's reader), `tests/menu-kinds-test.rkt` (a registered kind, inherited, with a scoped menu) | `document-kind.rkt`, `mode.rkt`, `document.rkt` | #544 merged; after D1 and S3 (all three touch `api.rkt`, unless the lead applies D5a's few export lines); after S2 (both touch `mode.rkt`) | Opus |
| D5b _(to file)_ | **The CSV and TSV grid as a view over the text** (owner, 2026-12-13: "View over text"; TEXT-ENGINE-DESIGN §4.5 and §10 on `main`, `69bd991`). Two parts, the first usable alone: **(1) a CSV and TSV structure provider**: records and fields with their ranges in the text, quoting included, updated per transaction like Markdown's. **(2) the grid reworked**: it keeps no model of its own; it draws from the structure field, each cell edit is a change set on the tab's text, undo is the text's, and `mirror-to-tab!` goes. This replaces #544's third gap ("the grid moved onto the exported names as it is"): the grid stops being a provider with a model, and `docs/examples/key-value-document.rkt` stays the proof of the exported provider names. **As built, part 2 (branch `claude/recursing-bhabha-2c9f94`, not merged; 2026-12-16):** settled as the owner's 2026-12-16 rule says (switch at MVP, no compatibility): a CSV or TSV tab is on the engine always, with no setting and no `text%` path for the grid. `table-document%` holds an editor-state (undo and the structure field only) in view.rkt's `shared-doc`, its text the file's characters exactly (`decode-text` in, `encode-text … "\n"` out), the provider pinned by extension at open (`table-structure-provider-for-extension`; it has no `dispatch-effects!`, so `structure-install.rkt` leaves a `.tsv`'s tie-break to tab alone). The table model, its undo stacks, `mirror-to-tab!`, the TSV projection and `rebase-table!` are gone; `rackmac/table/*.rkt` stays for Docling and Markdown tables, and exports its quoting rules (`needs-quotes?`, `quote-text`, `numeric?`, `sniff-style`). `table-codec.rkt` is now pure edits: each grid command is a list of replacements on the text (a cell edit is its field's characters only; row commands replace the span they reorder, keeping each record's bytes, with line endings staying at their positions and a missing final line ending kept missing; column commands rewrite only the records whose fields move), dispatched as one transaction, so Undo and Redo are the state's history: an edit made through the shared document by any view is undone by the grid and the other way round (`table-document-test`, "one history"). The grid redraws from a watcher on the shared document. The cell selection is mirrored into the state's selection (the selected fields' text range), so Find reads text positions, Replace inside a field edits that cell through the quoting rules, Replace All over the text is trimmed to what differs, and Undo gives back the cells the edit was made from. The header row is now the document's flag (on at open), not an undo step. `table-mode` has `#:kind 'table`; leaving the Language puts the text into the tab's `text%`. Empty, binary, workbook and unclosed-quote files still open as text, as before. Measured (one cell edit, median of 20): 0.4 ms at 10k rows, 2.5 ms at 100k, 27 ms at 1M rows (53 MB): no whole-file reparse, but linear in the record count (the provider copies the record starts; the column count is recomputed): for S5. Before and after images of `matters.csv` from `tools/window-render.rkt` are identical in the grid. **One core change, approved by the lead:** `buffer-caret.rkt`'s `buffer-text` read the tab's `text%` for any document that is not a `text-model<%>`, so with the mirror gone a CSV tab's word count read 0. A document now claims the `own-text` capability (`document.rkt`'s capability list) when its `document-text` is the tab's text and the tab holds no copy; `buffer-text` asks it. Only the grid claims it; the `.docx` tab is still read through its mirror, which **G5 should know**: once G5 removes a mirror, that document claims `own-text` too. **Changed for a person:** the word count of a CSV tab counts runs of non-space in the file's text, so `Acme,Open,10` is one word (the TSV mirror counted cells: 33 words for the sample, now fewer); counting cells would be a change to `status-defaults.rkt`'s word count, left for the lead. Recovery needs nothing: a table tab's backup is still its codec's bytes. After a full compile, `tools/sweep.rkt --engine` and `tools/sweep.rkt` passed 191 of 191 files each on `7d95f13` (2026-12-16). Not checked in the running app | `lang-table.rkt`, `table-document.rkt`, a new provider module, their tests | **S2** (the field and the provider registry); D5a (the registered kind, so the grid's tab still answers "table" to the menus); D3 helps (a grid and a text view of one document are two views of one state). Not beside chrome step 8, which changes `table-document.rkt`'s labels | Opus, high |
| S1 _(to file)_ | **The structure field, step 1: a pure reparse in `rackmac-markdown`** (TEXT-ENGINE-DESIGN §4.5). `(reparse old-document old-text new-text edit memo)` beside today's `parser-reparse!`, correct from any old document, not only the last one parsed | `rackmac-markdown/parser.rkt` and its tests | none: it can start beside D0 | Opus |
| S2 _(to file)_ | **Step 2: `structure-field` and the provider registry.** An immutable state field holding the Language's tree and the last change report; Markdown and paragraphs as the first two providers; installed on engine tabs by Language | a new module under `text-engine/` (name to choose), `mode.rkt` (a Language names its provider) | D0 (it registers through it, and stays out of `text-engine/document.rkt`), S1 | Opus |
| S3 _(to file)_ | **Step 3: the queries in `rackmac/api`**, with contracts, on both engines: `state-structure`, `structure-at`, `structure-outline`, `structure-node-range`, children; an extension's Language can register a provider. On `text%` they read `markdown-parser-document` | `api.rkt`, `buffer-api.rkt`, `tests/extension-api-test.rkt` | S2; after D1 (`api.rkt`) | Opus |
| S4 (#561) | **Step 4: the first consumers.** The Outline and Move Section read the queries on both engines; the `formatted?` checks they needed go. **As built:** a Language with no headings provider has its structure's outline (`headings.rkt`'s `structure-headings`; paragraphs have none), so Markdown registers no provider and `library/outline.rkt` no longer reads `markdown-parser-document`. The Outline refreshes on `'document-restyled` on `text%` (asking on `'text-changed` would reparse before the restyle, per keystroke), on `'text-changed` on engine tabs, and on `'markdown-view-changed`; the Source view of a `text%` note is not refreshed per keystroke, as before, but now shows the text's headings, not the Formatted view's old parse, when asked. A `text%` note too large to style keeps an empty Outline, as before. The Outline's selection follows the caret (`'status-changed`, every caret move) from the rows it already holds (`row-at-caret`), so moving the caret never asks for a parse. Promote/Demote and Move Section read `structure-outline` (fed to `md-outline.rkt`'s model) and `structure-root` (the parsed document `set-heading-level-edits` needs), and edit through `replace-range!` in one `call-with-edit-group`, with no parse of their own and no `md-doc.rkt`. They run on any tab whose structure is Markdown's (`markdown-structure`); the commands' gates (`markdown-editable?`, Markdown's keymap) are unchanged, so on an engine tab they are reached by `move-section!` and `retarget-headings!` until Markdown opens in the engine (Wave F). `tests/outline-engines-test.rkt`: headings equal to a fresh parse, and every caret position's Move Section and Promote/Demote the same, in Source, Formatted and an engine tab with Markdown's structure. App tests 2,206 passed; `tools/sweep.rkt` and `--engine` 189 of 189 each (2026-12-16). Not checked in the running app. | `headings.rkt`, `outline-structure.rkt`, the Outline's reader | S3. In Wave D if a session is free, else Wave E | Sonnet or Opus |

- **D1 is done when** (its issue's words, plus three things the edit path needs): an example extension refuses
  edits in a range and logs committed transactions on engine tabs, tested with the setting on and off; **a filter
  that raises is reported and skipped, never losing the keystroke**; **a slow filter is measured and named** (a
  budget per transaction, a message naming the extension that exceeds it); unloading the extension removes its
  filters, listeners and fields; what `text%` tabs can honour is documented, and the rest raises a clear error
  there. Listeners are the only place side effects belong, and the contracts say so.
- **D2 is done when** the autosave of an engine tab does no encoding on the GUI thread; a Latin-1 file's backup
  cannot fail (text and encoding kept apart); restore builds a state with the caret; `crash-test` passes with the
  setting on and off; and the piece **states and measures** whether a Racket thread suffices for a 100 MB file or
  a place is needed.
- **D3 is done when** the owner has read the section and D-wave sessions can cite it; no code.
- **S1 is done when** (§4.5's words) property tests pass for reparse against a fresh parse over random edit
  sequences, over edits applied to an older document than the last one, and over several ranges collapsed to one
  edit; and the cost per keystroke on the 300 KB benchmark note is no worse than `parser-reparse!`'s.
- **S2 is done when** a state built, edited, undone and redone always carries the structure a fresh parse of its
  text gives (a property test), and a worker can read it from a snapshot.
- **S3 is done when** `extension-api-test` covers each query on both engines.
- **S4 is done when** the Outline and Move Section give the same results as today in the Source and Formatted
  views, on both engines, with no `formatted?` check of their own.
- **D5b is done when** a CSV or TSV file opened, not edited and saved is byte for byte the same; a cell edit
  changes only that cell's characters (unchanged rows keep their bytes and their quoting); Undo in the grid and in
  the text view is one history; no `mirror-to-tab!` and no second model remain; the grid's tests and goldens pass
  with the setting on and off; and typing in a large CSV does not wait on a whole-file reparse (or the piece says
  at what size it does, and hands that to S5).
- **D5b must settle first, in its brief:** the structure field exists only on engine tabs (S2), and a CSV tab's
  text is a `text%` mirror today (by reading; not checked in the running app). So either CSV and TSV text moves
  onto the engine as part of D5b (it is plain text, which the engine already opens behind the setting), or the
  old model stays for `text%` tabs until Wave G and the grid has two paths meanwhile. Recommended: the first, with
  the grid on the new path only when the setting is on, and the old grid untouched when it is off, so no path is
  half-moved. Which is the lead's call, or the owner's if it changes what a person sees.
- **Wave D is done when** D0 to D4, D5a and S1 to S3 are merged (S4 and D5b too, or explicitly carried to Wave E:
  D5b is the largest piece after D1 and sits at the end of the longest chain in the wave), a whole sweep passes on
  and off, and the owner's week (#541) has either happened or been explicitly carried forward.

**The order inside the wave.** D0 goes first and is small; S1 can start at the same time, because it is pure code
in `rackmac-markdown` and touches nothing else. Then D1, D2, D3, D4 and S2 run side by side:
**`text-engine/document.rkt` has one owner in the wave, D2** (restore builds a state there), and D1 and S2 reach
it only through D0's registry. **`api.rkt` is taken in turn: D1, then S3, then D5a.** `mode.rkt` is S2's, then D5a's.
D5b comes last: after S2 and D5a, beside S3 and S4 (it touches neither `api.rkt` nor the Outline's files). Its
first part, the CSV and TSV provider, can start as soon as S2 is merged; its second part needs D5a.

| Runs side by side | After |
|---|---|
| D0, S1 | Wave C (merged) |
| D1, D2, D3, D4, S2 | D0 (S2 also after S1) |
| S3, and D5b part 1 (the CSV and TSV provider) | S2; S3 also after D1 |
| D5a, S4 | S3 |
| D5b part 2 (the grid) | D5a and D5b part 1 |

**What the structure field is, and what it changes in this plan** (§4.5 is a proposal on `main` at `207cc47`,
nothing built; its three open questions are the owner's, Part 3, questions 9 and 10):
- The text stays plain and knows no format. Each structured text format (Markdown; XHTML or XML; CSV and TSV; front
  matter) is a **structure provider** that a Language registers, and the structure is an immutable state field:
  computed once per transaction, carried in every snapshot, undone with the text, readable from a worker.
- This is row 3 and row 9 of §2.2 for the parse: today `markdown-parser-document` is a mutable object owned by the
  Formatted view's styling, outside undo and snapshots, so features check `formatted?` (18 uses) or parse again.
- S2 uses the engine's state fields directly, so it does not wait for D1 (which exports fields to extensions).
  S3 does wait for D1, only because both edit `api.rkt`.
- **S5, large files** (the size threshold measured; above it the parse runs on a worker and the field carries the
  version it describes) comes after S4, in Wave E or later, when a file above the threshold is opened in an engine
  tab. It should share D2's measurement of whether a Racket thread is enough or a place is needed.
- The providers after Markdown (CSV and TSV, XHTML and XML, front matter as Markdown's child) are each a small
  piece of their own, after S2; the CSV and TSV one is part 1 of D5b.

*A change from the hand-off:* `HANDOFF-2026-12-13-ARCHITECTURE.md` put splits in Wave D. They are in Wave E here,
after D3, because a second view makes "the current buffer" ambiguous in 165 call sites, and that should be
designed once before any session builds on a guess. If the owner wants splits sooner, D3 can be done in a day and
E2 started inside Wave D (§3, question 8).

---

**Wave E: code files, and several views.**

| Piece | What | Depends on |
|---|---|---|
| E1 _(to file)_ | Code files on the engine (plan item 5): the code face, unwrapped, with horizontal scrolling; syntax coloring as `mark` decorations from `highlight.rkt`'s lexers over changed lines, **computed off the GUI thread on a snapshot**; indentation and Toggle Comment through the seam | Wave C's mark styles; D1 helps (coloring as a state field) but is not required |
| E2 _(to file)_ | Splits: two views of one state in the app, each with its own selection and scroll; the current view replaces the global | D3's design; E1 not required |
| E3 _(to file)_ | One-line text fields on the engine's state (the chrome's fields use a model of their own today; §8 "The chrome" says they should use the engine's once Phase 3 exists) | E1 not required; touches `ui/controls/text-field.rkt` only |
| E4 | Chrome step 6 (tabs). **Must not run beside E2**: both change `frame.rkt` | E2 merged, or before it starts |

- **E1 is done when** a `.py` and a `.rkt` file open in the engine behind the setting with coloring, the gutter,
  Run and read-only review as today; typing in a 5 MB code file does not wait on the lexer; tests on and off.
- **E2 is done when** View ▸ Split shows one document twice, an edit in one appears in the other, each keeps its
  caret, and closing one leaves the other; no command reads a "current buffer" that is not the focused view's.
- **Phase 3 is done when** (the design's words) the whole suite passes with the setting on and off and the owner's
  week finds no lost text. **Wave F does not start before that.**

E1 and E2 can run side by side if E2's brief keeps out of `text-engine/view.rkt`'s drawing and E1's out of
`frame.rkt`. E3 beside either.

---

**Wave F: Markdown on the engine (Phase 4). The largest wave; split it.** About 3,400 lines of `md-*.rkt`,
`highlight.rkt`, `doc-text.rkt` and friends are written against `text%` styles and snips. The model has `replace`
decorations and widgets; the view draws none yet.

**The structure field (S1 to S4, Wave D) makes this wave smaller.** Each Markdown feature on the engine starts
from the field instead of a parser of its own: F1 draws `mark` decorations for the field's change report and needs
no incremental parse of its own; F2's fold is a `replace` decoration over a section node's range; F3's checkboxes
and links, list continuation and front matter read nodes; of F4's readers the Outline is already moved by S4, and
spell check skips code spans by asking the structure. What stays F's alone is the drawing: `replace` decorations,
widgets and proportional text in the view (F0).

| Piece | What | Depends on |
|---|---|---|
| F0 _(to file)_ | Design and spike: `replace` decorations and widgets in the view (a fold, a checkbox, an image), proportional text with headings of several sizes, the centered measure. One document, one page of notes, measured against Phase 2's speed criteria | Phase 3 done |
| F1 | Formatted styles as `mark` decorations from `rackmac-markdown`'s parser, incremental, off the GUI thread; Formatted and Source as two decoration sets over the same text; the lens property tests (`rackmac-lens`) as the oracle | F0 |
| F2 | Folds and the front-matter summary as `replace` decorations (a fold then survives an edit inside it, which fixes the class of bug Matters' M3 pointed at) | F0 |
| F3 | Checkboxes (a `replace` decoration with a click), image previews (widgets), links (⌘-click) | F0 |
| F4 | The readers: outline, word count, Library index, Find, spell check, PDF export and print read the state, not a `text%` | F1 |
| F5 | **The Docling Reading view.** It is a styled, locked `text%` today (`docling-view.rkt`), with a label gutter and paragraph spacing, so it is the third thing drawn by `text%` after notes and code. It moves onto the engine's view with F1's styles, or gets a view of its own; F0 should say which | F0, F1 |

- **Wave F is done when** a Markdown note opens in the engine by default with every feature UI-DESIGN §2.2 lists,
  the byte-for-byte round-trip test passes, the menu and window goldens pass, and the owner has used it for notes
  for a week with no lost text. F1, F2 and F3 can run side by side after F0 if F0 fixes who owns `view.rkt`.

---

**Wave G: one engine.** **The classification is done (2026-12-16; `docs/TEXT-ENGINE-DESIGN.md` §8 "Wave G map"), and its result differs from the guesses below:** the Compare tab and the other generated tabs are *not* Phase 3's (`new-buffer!` always makes a `text%`), 23 modules use `text%` methods without naming it, only 4 of the 29 `text-document?` lines are real `text%` gates, and G1, G2, G3, F5b and G5 are new pieces. The text as written before it: before it starts, **classify every file that names `text%`** (39 on `main`; the heaviest
are `buffer.rkt`, `commands.rkt`, `buffer-api.rkt`, `document.rkt`, `docling-edit.rkt`) as moved by E1, by F1 to
F5, or still unowned. By reading, the Compare tab, text-first files, Scribble and Pollen sources are plain text or
code and go with Phase 3 and E1; that is to be confirmed by the classification, not assumed. Anything unowned gets
its own piece before G. Then: `buffer%` stops being a `text%`; the `.docx` and Docling tabs (the CSV grid has had no model since D5b) read their models with
no mirror; the 29 `text-document?` gates become capability checks or go; `find-highlight.rkt`'s and `spell.rkt`'s
`text%` paths, `extension-marks.rkt`'s `text%` half and the seam's `text%` half are deleted; the setting is removed.
`pdf-export.rkt`'s `editor-canvas%` use is replaced. **Done when** `grep -r 'text%' rackmac` finds nothing but the
`.docx` view's native text view (which is Cocoa's, not `racket/gui`'s `text%`; whether it stays is RICH-DOCUMENTS'
question, not this plan's) and DESIGN principle 5 is true again. One session, Opus, after Wave F; nothing runs
beside it.

---

**Wave H: the platform's hosts, and the professional features as extensions** (PLATFORM-DESIGN §5 steps 3 to 6).
Most of H does not depend on F or G and **can start beside Wave D or E** if sessions are free; it is listed last
because the owner asked the lead to focus on the engine first, and because H1 and H4 draw through the
`panel-view.rkt` that chrome step 5 rewrites.

| Piece | What | Depends on |
|---|---|---|
| H1 | The sidebar section host (G2; PLATFORM §10.2): `bench-table%`'s missing methods, then one section per `'sidebar` panel | chrome step 5 merged |
| H2 | Read access to the Library index in the API (G3), reading on a snapshot of the index, not blocking typing | none |
| H3 | Tags and Linked From moved out of `sidebar-panel%` into first-party extensions under `rackmac/ext/` | H1, H2 |
| H4 | The Inspector's slot (SIDEBAR-PANELS §5 items 1 to 4): several panels in the right slot, richer form fields, edits through the document's undo, now as transactions | chrome step 5 |
| H5 | An export registry (G5); Word, PDF and Markdown export as entries | none |
| H6 | Hook values with contracts; settings replace `#:locals`; loggers replace the Messages pseudo-document | D1 (so edit hooks are already listeners) |
| H7 | The docs say it (PLATFORM step 6): DESIGN.md §1, the README, the two layers | the owner (§3, q. 3) |

- **Wave H is done when** the conformance tests PLATFORM §10.2 and §10.3 describe pass; Tags, Linked From and
  Matters are extensions written only against `rackmac/api`; and no built-in professional feature requires a core
  module an extension could not.

### 2.4 Dependencies at a glance

```
Wave C  #546 ──┐
        #544 ──┼─► integration ─► Wave D  D0 registry ─► D1 #547 ─► S3 ─► D5a kinds ─┐
        #545 ──┘  (all merged)            S1 pure reparse ─► S2 structure field (after D0) ─► S3 queries ─► S4 Outline
                                                             └► D5b CSV/TSV provider ─────────► D5b the grid as a view ◄┘
                                          D2 autosave on the state                                  └► Wave F, smaller
                                          D3 current-view design ─► Wave E  E2 splits ─► E4 tabs (chrome 6)
                                          D4 chrome 5 ─► H1, H4             E1 code files
                                                                            E3 fields on the engine
        owner's week (#541) ──────────────────────────────► Phase 3 done ─► Wave F  F0 ─► F1 ─► F4
                                                                                        ├► F2
                                                                                        └► F3   ─► Wave G (text% removed)
        Wave H (H2, H5 any time; H1, H4 after chrome 5; H3 after H1+H2; H6 after D1)
```

The longest chain is C → D3 → E → the owner's week → F0 → F1 → F4 → G. **The owner's week (#541) is on that chain
and has not started**; it is the one step no session can do.

### 2.5 What "the restructure is finished" means

1. One text engine; no `text%` document; the experimental setting gone (principle 5).
2. Every edit, by a person, a command or an extension, is a transaction; nothing mutates text any other way.
3. No reader of a document's text runs a whole-document pass on the GUI thread: spell check, autosave, coloring,
   Markdown styling, the index, export.
4. No global current buffer; the focused view decides.
5. No native control in the window beyond the list in "The chrome"'s done-when.
6. What core features use, extensions can use, through `rackmac/api`, with contracts (principle 4); Tags, Linked
   From and Matters prove it.
7. Nothing the user sees carries an Emacs name; DESIGN.md §1 and PRODUCT.md describe what was built.
8. Still pre-v1.0, macOS first. *(Superseded 2026-12-19: Rackmac is fully cross-platform; see `docs/PRODUCT.md`.)*

---

## Part 3. Questions only the owner can decide

Nothing below was guessed in the plan above; where the plan needed an answer it says "recommended" and waits.

1. ~~**Push `main`?**~~ **Done (owner, 2026-12-16): pushed at `b6c7e2e`.** Wave C was merged on it and not pushed (§1.0); the live checks of §1.5 and the sweeps are done.
   TRACKS says nothing is pushed unless the owner says so: waiting on the owner's word.
2. **Decided (owner, 2026-12-13): no API rename.** "No Emacs names" covers only user-facing names and labels.
   Internal and extension API names such as `current-buffer`, `set-buffer-decorations!` and `define-mode` stay.
   Emacs having used a name is never a reason to choose it, and never a reason to avoid it. _(The question was:
   does "no Emacs names" reach the extension API's vocabulary?)_ Nothing in §2.3 renames anything.
3. **Three owner-only texts are out of date.** `docs/PRODUCT.md` says "Native controls" (reversed 2026-12-13) and
   that the Emacs flexibility "returns as an opt-in preset later" and "until someone turns the preset on" (the
   preset's 63 issues were closed as not planned on 2026-10-19 and it was removed from the roadmap, `afc2ee3`;
   `docs/UI-DESIGN.md` §0 and `docs/REPLAN.md` §8 still mention a "v0.8 preset" too). DESIGN.md §1 says surfaces are "drawn by native controls" and describes the core
   as "buffers ... and a redisplay loop". Will the owner edit them, or approve wording a session proposes?
4. ~~**The owner's week in the new engine (#541)** gates Phase 3's end and all of Wave F.~~ **Decided (owner,
   2026-12-16): no gate.** Switch each kind of file as soon as its MVP exists; fix bugs as they come; no backwards
   compatibility ("Priority path"). The rest of this item is kept as it was written: Spell check in engine
   tabs is on `main` now, so the week need not be spent without it. When does it start: now, or after the live
   checks of §1.5?
5. **If the real macOS checker crashes on the worker** in the live check (§1.5): #545 is merged (`ff7e4c6`). Does
   it stay on `main` behind the experimental setting, with the crash as Wave D's first job, or is it reverted?
6. **Should the undo tree be visible?** The model keeps every branch. A person could be shown "earlier versions
   from this session" in office wording, or the tree can stay an invisible safety net. This is product, not
   architecture.
7. **The carried questions**, still open: PLATFORM-DESIGN §7 questions 1, 3, 4, 5 (the boundary; Tags and Linked
   From first; where first-party extensions live; priority against v0.4 work), which decide whether Wave H may run
   beside Waves D and E; TEXT-ENGINE-DESIGN §10 question 4; Full Keyboard Access (Tab reaching checkboxes and
   buttons in the main window); whether a painted provider view ever comes ("later, if ever").
8. **Unwritten decisions in the main-checkout session.** Its checkout is clean and its last commit is the TRACKS
   note handing Wave C to a fresh lead; a read-only search of its transcript found nothing that is not already in
   the docs. That is not proof. Before that session is archived, please confirm nothing was agreed there that is
   not written down, in particular about Wave D's contents.
9. **Decided (owner, 2026-12-13): "View over text."** The CSV and TSV grid becomes a view over the tab's text and
   the CSV/TSV structure field; it keeps no model of its own, and `mirror-to-tab!` goes (recorded on `main` in
   TEXT-ENGINE-DESIGN §4.5 and §10, `69bd991`). _(The question was: one truth or two, the grid's own model kept in
   step with the text, or the grid as a view over the text and the field?)_ It is piece D5b in §2.3, which now
   depends on S2 and a CSV and TSV structure provider.
10. **§4.5's other two questions.** ~~Should a Language with no structure provider get paragraphs (proposed there)
    or nothing?~~ **Decided (owner, 2026-12-13): paragraphs** (S2 builds it). Still open: is a real parser per code Language wanted later, or
    does code support stay light (an office app, not an IDE)? Nothing in S1 to S5 depends on that one; E1 would
    like to know.

11. **Decided (owner, 2026-12-16): yes, start F0 to F3.** _(The question was:)_ **Wave F before the week ends?** With the engine first on the path ("Priority path" above), may
    F0 (the design and spike for `replace` decorations, widgets and proportional text) and F1 to F3, all behind
    Settings → Experimental, start before the owner's week in the engine (#541) ends, so that only making the
    engine the default for Markdown waits on the week? Recommended: yes, because nothing changes for a person who
    leaves the setting off, and F0 is the step that unblocks the most.

## Verified and not verified

**For the update:** `git log main` (the five commits of §1.0 and #545's last commits, by their subjects),
`main`'s `text-engine/document.rkt` line 30 and the step 4 and step 5 headings in the design doc, `52f2d06`'s file
list, and §4.5 in full. The sweep's numbers, the `docx-view-test` note and the owner's answer to question 2 are the
lead's report, not checked here. Nothing was compiled or run for the update either.

**Read (for the plan as first written):** the three branches' commit lists and file lists against `main`, their design write-ups in full, and
the code where they meet (`text-engine/document.rkt` on both, #544's `api.rkt` diff, `ext-marks.rkt` and style
contracts, #545's `mark-style.rkt`, its `view.rkt` changes around the current match, its worker's header); trial
merges of every pair and of each with `main`; #545's uncommitted diff (names and size, and two files' content).
Docs: both 2026-12-13 hand-offs and `TRACKS.md` in full; `TEXT-ENGINE-DESIGN.md` §5, §7, §8 (the chrome's plan,
Phase 3's and Phase 4's), §9 to §11; `PLATFORM-DESIGN.md` §2 to §5, §7, §8, §10; `PRODUCT.md` in full;
`UI-DESIGN.md` §0, §1.1, §5.1 only; `SIDEBAR-PANELS-DESIGN.md` §3, §5, §6 only; `REPLAN.md` §6, §8, §9 only;
DESIGN.md's principles; issue #547. `rackmac/` by `grep` for the counts in §2.2. **Not verified:** nothing was compiled or run; no test count here is
this session's own (they are the branches' write-ups'); the counts in §2.2 are `grep` counts, approximate; #545's
final shape (it was still changing); that the integration in §1.3 is "one function" as #544's write-up says; the
sizes of Waves F and G, which are judgments from line counts, not from a spike (F0 exists to replace that
judgment with a measurement).
