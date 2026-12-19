# Regions: behaviour on a range of text (REGIONS, wave 7; design note, 2026-12-19)

_For wave 7's lead. A design note only: nothing here is built. Read on `main` at `da839df`. It answers
`docs/PLAN-2026-12-18-BEYOND-EMACS.md` §4's REGIONS row, and covers issues #571 and #435. §9 holds the
questions that change the design: they need answers before I write any code._

## 1. What the code does today

- **Keys.** `buffer%`'s `get-keymaps` (`buffer.rkt:101-102`) is the minors, then the Language chain (the person's
  keymap, then the Language's own, for each Language: `mode.rkt:117-121`), then global. `lookup-key`
  (`keymap.rkt:126-132`) returns the first layer that has anything for the key.
- **Two paths read it.** An engine note's keys never reach `input.rkt`: the view (`view.rkt:1268-1287`) handles
  letters, motion keys and Backspace itself. It passes on to `on-key` only Return, Tab, keys held with Command or
  Control, and symbol keys held with Option. Its `on-key` is `route-key` (`text-engine/document.rkt:745-753`): a
  single key, `lookup-key` over `get-keymaps`, and the command queued, then run only if `command-enabled?`. The
  only callers of `input.rkt`'s `dispatch-key-event` are the frame and other canvases (`frame.rkt:299`, the blank
  canvas, the find bar, panels, the start screen, the sidebar). The .docx and table views do their own lookup over
  `get-keymaps` (`docx-view.rkt:639`, `table-view.rkt:429`). **So a region layer belongs inside `get-keymaps`:
  every caller gets it without being changed.**
- **The list keys.** `modes.rkt:33-36` binds Enter, Tab and Shift+Tab in Markdown to `table-enter`, `table-tab`
  and `table-shift-tab`. Outside a table each of these runs, by name, `markdown-enter`, `markdown-indent` or
  `markdown-outdent` (`md-tables.rkt:80, 91, 107`). Outside a list those run `newline-and-indent`,
  `indent-or-insert` or `outdent-lines` by name (`md-lists.rkt:60, 71, 79, 90, 98, 109`: the row's six
  fall-throughs; three of them handle a tab that is not Markdown at all). `markdown-enter` also does more than
  lists. In Formatted it splits a heading or continues a quote (`formatted-enter-edits`, `md-lists.rkt:20-44`).
  With a selection it runs plain Newline.
- **Click and hover.** There is one slot each (`view.rkt:144-155`). `md-engine-inline.rkt:300` sets the
  Command-click slot and `:313` the hover slot. `md-engine-folds.rkt:428` reads the hover slot and wraps it, which
  works only because it loads second (#571, BACKLOG). `tests/text-engine-f0b-core-test.rkt:309/343` and
  `tests/text-engine-f0-view-test.rkt:159` set and restore the slots.
- **Decorations.** An extension's decoration set is name → (style . decoration-set) in one state field
  (`text-engine/ext-marks.rkt`). The style is an immutable hasheq that `decoration-style?` checks
  (`buffer-api.rkt:381-394`). A set is a persistent interval tree (`rackmac-text/rangeset.rkt`), so
  `decorations-in` costs O(log n + k). An extension's set is cleared in every tab when the extension unloads
  (`buffer-api.rkt:403-411`).
- **Structure.** Every engine state carries its text's structure (`text-engine/structure.rkt`). For Markdown
  that is the block tree (`list-item`, `table`, `heading`, `block-quote`, `code-block`…). `structure-at`
  (`structure.rkt:382-391`) returns the nodes holding a position, innermost first; a node's end counts as inside
  it. At each level it walks the children in order, up to twice.

## 2. The model: a region is a name

**A region is a name (a symbol). Its ranges come from either of two places:**
1. **Structure nodes of that kind.** `list-item`, `table` and so on, in a tab whose structure has them. Nothing
   is set or kept up to date: the structure field already describes every state's text.
2. **An extension's decoration set whose style names the region.** `(decoration-style #:region 'my-region)`, or
   with no `#:region` given, the set's own name. The ranges move with edits as decorations already do.

**Keys bind to a region the way they bind to a Language:**
`(bind-key! "Enter" 'my-command #:region 'my-region)`, optionally also with `#:mode 'markdown-mode` (then only in
tabs of that Language or its children).
- **Where the keymap lives.** It belongs to the region's name, so it is per set and never per range, as the row
  asks.
- **Why a name and not a keymap object in the style.** I propose this over the row's wording. The style stays an
  immutable value of symbols, and the public API has no keymap objects (it binds with `bind-key!` today). Each
  binding records an `owner.rkt` undo (`keymap-bind!`, `keymap.rkt:88`), so unloading the extension removes it.
  The code-site record ("Set by init.rkt, line 12", `api.rkt:220-224`) works as it does for `#:mode`.
- Inside `buffer.rkt` the keymaps are a table of (region . Language-or-#f) → keymap, like `mode-user-keymap`.

**Actions go in the decoration style**, as new keywords: `#:click`, `#:command-click`, `#:hover`.
- They are given the tab and a position: `(lambda (buffer pos) …)` → `#t` when it took the click;
  `(lambda (buffer pos mods) …)` → `'hand`, `'arrow`, `'ibeam` or `#f`.
- `buffer-api.rkt` wraps each one when it makes the style. The view calls the wrapper with itself, and the
  wrapper finds the tab whose document shows that view. It never reads `current-buffer` (the VIEW-API row's
  concern with `docling-kinds`).
- A style that has actions or a region but no background or underline draws nothing. Today an empty style
  draws a wash.
- Only decoration regions take actions. Structure regions take only keys: nothing asks for more.
- **#435** (a decoration kind that takes clicks, for Docling's checkboxes) is `#:click` on a style. The
  `doc-text.rkt` it names is gone, so I would close it as covered.
- **Context-menu items** (`#:menu`, a list of command names) need `ui/context-menu.rkt` to ask the regions at
  the click. That file is not mine (Q5).

**The view's own registry (#571).** The two slots become lists in `view.rkt`:
`add-view-command-click-handler!` and `add-view-hover-handler!`. Each returns nothing and records an `owner.rkt`
undo that removes it. They stay engine-internal: VIEW-API decides what goes public. The old setters go (no
compatibility shims, the owner's rule), and their five callers move to `add-…` (Q4).

## 3. Lookup at the caret

- **Order.**
  1. Regions holding the caret, innermost first. Innermost means the shortest range; on a tie, a decoration set
     comes before a structure node, since an extension's explicit range is the more deliberate one.
  2. Minors.
  3. The Language chain (the person's keymap, then the Language's, for each Language).
  4. Global.
- **Within one region**, the keymap scoped to the tab's Language (and its ancestors) comes first, then the
  unscoped one.
- **"Holds the caret"** means from ≤ p ≤ to, with both edges counted. This matches `structure-at`: Enter at the
  end of `- one` is in the item.
  - Decoration sets need a wider query, `decorations-in set (p−1) (p+1)`, then a filter, because
    `decorations-in p p` leaves out a range that ends at p.
  - **p is the selection's start.** `md-lists` tests the start (`in-list-item? doc s`). The start keeps Tab over
    several items working.
- **Which keys a region can bind.** Only keys that reach a keymap:
  - in an engine note, Return, Tab, Shift+Tab, Escape, function keys, and keys held with Command or Control
    (`view.rkt:1278-1286`);
  - not letters, arrows, Home and End, or Backspace and Delete. The view handles those itself (#576 for the
    motion keys).
  - REGIONS does not touch #576. The new test binds Return and a Command key.
- **Cost.** The region layer is computed only when `get-keymaps` is called. In an engine note that is on Return,
  Tab or a modified key, never on a typed letter. It costs:
  - one hash lookup to skip a tab whose Language chain has no structure-region bindings and whose decoration
    sets name no bound region (plain text, code);
  - otherwise `structure-at` once, plus one interval query per decoration set that names a bound region. That is
    a few sets, never a scan of ranges.
  - The result is cached on the state and the caret (`eq?` on the state). `input.rkt` asks `get-keymaps` up to
    three times for one event; the cache makes that one computation.
  - **Risk.** `structure-at` walks each level's children in order. At the root of a 300 KB note that is a few
    thousand blocks. If the median is over 100 µs, `structure-at` needs a binary search (`structure.rkt` is not
    mine: Q6).
- **Measured before and after** (the done-when):
  - the median of 500 rounds, after 50 warm-up rounds, of `get-keymaps` plus `lookup-key` for Enter, at the end
    of a 300 KB note and inside a list item in it;
  - the median of 200 full Enter keystrokes through the view (`on-char`, then the queued command);
  - the method follows `tests/hook-budget-test.rkt`. The numbers go in the As-built note and the hand-over.

## 4. A key whose command does not apply passes to the next layer

- **The rule.** Regions alone cannot remove the fall-throughs. Some positions the structure calls a list item
  are not ones where list Enter applies. Enter with a selection runs plain Newline today. Formatted's heading
  Enter ends in plain Newline at the heading's end. So I propose a second rule, in the lookup itself: **a
  binding whose command's `#:when` is false is skipped, and the next layer's binding for the key is tried.**
- **What it replaces.** #398's "the key behaves as unbound" (`input.rkt:76-79`). That is the same thing when no
  lower layer binds the key, which is the case for almost every key.
  - The bindings that shadow another layer are in `modes.rkt` (Markdown's six, with `md-lists`, `md-tables` and
    `outline-structure`) plus Scribble's and Docling's Enter.
  - The heading commands' `#:when` is `markdown-text-editable?`, the same as what they fall to, so nothing
    changes for them. I will list every shadowing binding and its `#:when` in the As-built note.
- **Where it lives.** One function for both paths: a `buffer%` method, `(send tab key-binding keys)` →
  `(values kind name)`. It skips disabled commands. `buffer.rkt` (shell) may require `command.rkt` (pure).
  - `input.rkt` calls it.
  - `route-key` changes one line to call it (`text-engine/document.rkt`, not mine: Q3).
  - `docx-view` and `table-view` stay as they are.
- **Cost.** One `#:when` per layer tried, and only for keys bound in more than one layer.
- **The precise `#:when` for lists comes from the structure, not a parse.** `list-enter-edits`
  (`rackmac-markdown/edits.rkt:926-937`) applies where the innermost block is a list item, or a paragraph or
  heading directly in one. That is two node kinds from `structure-at` at the caret.
  - **Checked by a differential** (the scratch script `diff-list.rkt`, not committed): over every position of
    10 notes (259 positions: nested lists, loose items, blank lines, empty items, tasks, items in a quote, a
    heading and text around a list), "the structure has a `list-item`" agreed with `list-enter-edits` everywhere
    except in **a fenced code block inside an item** and **a table inside an item**.
  - The precise `#:when` handles both, and the table case is why tables become a region too (§5).

## 5. The proof in `md-lists.rkt`, and what it costs outside my files

**What I would build:**
- `md-lists.rkt` binds Enter, Tab and Shift+Tab to its three commands on the `list-item` region, scoped to
  `markdown-mode`. It binds Enter also on `heading` and `block-quote`, for Formatted's Enter.
- Each command's `#:when` says exactly where it applies:
  - Enter: an empty selection in list-item text, or Formatted's heading or quote case;
  - Tab and Shift+Tab: the selection's start in list-item text.
- All six fall-throughs go, including the three "not Markdown" branches, which no key can reach: the `#:when` is
  already `markdown-text-editable?`.
- Outside a list the key passes down to the global `newline-and-indent`, `indent-or-insert` or `outdent-lines`.
  Those are what the fall-throughs ran, so a person sees the same text.

**This breaks the row's "the existing list tests pass unchanged" (Q1).**
- These tests run a list command **by name** outside a list and expect plain Newline or Indent. They pin the
  fall-through, not what a key does:
  - `md-lists-test.rkt`: "Enter with a selection…" (:68), "Enter outside a list item…" (:74), "Tab outside a
    list…" (:97), "Shift+Tab outside a list…" (:103), "outside Markdown, all three…" (:121);
  - `md-engine-commands-test.rkt`: "Source: Enter after a heading…" (:122), "Enter with a selection…" (:129),
    "Enter outside a list item…" (:135), "Tab and Shift+Tab outside a list…" (:165).
- I propose rewriting those nine as key presses with the same text before and after: what a person does. The
  list tests that press keys or run a command inside a list stay unchanged. The other choice is to keep the
  fall-throughs, which leaves nothing proved.

**The chain through tables must change, or Enter breaks in plain Markdown text.**
- Once `markdown-enter` stops falling through, `table-enter`'s by-name call (`md-tables.rkt:107`) would do
  nothing outside a list.
- So `md-tables.rkt`'s three commands bind on the `table` region, with a `#:when` of "in a table", and lose their
  three by-name fall-throughs. Innermost-first makes a table inside a list item behave as today, table first.
- `modes.rkt` drops its three Enter, Tab and Shift+Tab pairs.
- Neither file is mine (Q2).
- **Tests that pin the old chain:**
  - `workflow-test.rkt:540` expects `'(table-shift-tab markdown-outdent)` → `'(markdown-outdent)`;
  - `repeat-test.rkt:370-374` expects Enter outside a table to be `table-enter` → `newline-and-indent`;
  - `md-tables-test.rkt:266-270` ("Outside a table, Tab/Shift-Tab/Enter still behave like…") → a key press.

## 6. Record Actions, Repeat, rebinding

- **Record Actions and Repeat record the command that ran.** That becomes `markdown-enter` in a list and
  `newline-and-indent` outside one, where today it is `table-enter` in both.
  - Repeat checks `#:when` (`record-actions.rkt:136`), so F4 after a list Enter adds an item. Elsewhere it says
    "Continue List does not apply here". It used to add a line.
  - A recorded list Enter replayed outside a list runs `markdown-enter` by name. `run-command` does not check
    `#:when`, so it does nothing.
  - Recording what the key resolved to, so a replay resolves it again at the caret, would fix both. That is
    `record-actions.rkt` and `command.rkt`, outside this piece: a follow-up for the lead, not done here.
- **Rebinding.**
  - `bind-key! … #:region` works in init files and extensions, and its "Set by" record shows in Keyboard
    Shortcuts' data.
  - The shortcuts file and the dialog do not yet read or write region bindings: a follow-up. Until then a person
    cannot rebind a region key from the dialog.
  - A Language-wide rebinding of Enter (`#:mode 'markdown-mode`) is shadowed inside a list item by the region's
    binding. That is the lookup order the row asks for.
- **#576** (motion keys skip the keymap) is untouched and noted in §3.

## 7. Clicks and hovers: who runs, in what order, how they go

- **Command-click** (only in a decorated view, as now):
  1. the `#:command-click` actions of decoration regions at the position, innermost first;
  2. then the view's registered handlers, in the order they were added.
  - **All of them run.** The click is taken (the caret stays) if any returns `#t`. This is the row's "both
    run".
  - Plain `#:click` runs in the same order. It comes after the gutter's and a replaced range's own clicks, and
    before the caret is placed.
- **Hover.** The same order, every one called (handlers have side effects: the link's target in the status
  line, a fold's triangle). The first cursor that is not `#f` wins (#571).
- **Errors and time.**
  - Each handler runs under `with-handlers`. One that raises is reported in the Activity log, once, by owner,
    and skipped; the others still run.
  - Each is timed as `ext-transactions.rkt` times filters, so one over its budget is named (R5).
  - If giving view callbacks budgets is VIEW-API's job, I will leave R5's naming to it. I am asking the lead,
    not deciding.
- **Unload.**
  - The registry's `add-…` functions record an `owner.rkt` undo.
  - A decoration region's actions live in its style, so they go when its set is cleared on unload
    (`buffer-api.rkt:406-410`).
  - Its key bindings go through `keymap-bind!`'s undo.
  - The test unloads one of two extensions and checks that the other's handler and keys remain.

## 8. API names and contracts (R2, R3, R4 must not rise)

- `buffer-api.rkt` (under `contract-out`):
  - `decoration-style` gains `#:region (or/c symbol? #f)`, `#:click`, `#:command-click`
    (`(or/c #f (-> any/c exact-nonnegative-integer? any/c))`) and `#:hover`
    (`(or/c #f (-> any/c (or/c exact-nonnegative-integer? #f) (listof symbol?) any/c))`);
  - `decoration-style?` accepts the new keys;
  - no new export.
- `api.rkt`:
  - `bind-key!` and `unbind-key!` gain `#:region`. They are macros over plain functions, so no bare name is
    added; R3 stays 58.
  - `api.rkt` requires nothing new: the region keymap table is reached through `buffer.rkt`, which `api.rkt`
    already requires.
- **Layers (R2 = 15).**
  - `buffer.rkt` gains `command.rkt` (shell → pure: allowed) and reads the state through a provider procedure
    that `buffer-api.rkt` installs once, so `buffer.rkt` requires nothing from `text-engine/`.
  - `md-lists.rkt` (formats) binds through `buffer.rkt`'s table (shell: allowed), never through `api.rkt`
    (features: an upward edge).
  - I will run the layer lint before committing anything.
- **R4 = 12.** No command gains a prompt.

## 9. Questions for the lead

1. **The test conflict (§5).** Do I rewrite the nine by-name fall-through tests as key presses with the same
   text, and update `workflow-test.rkt:540`, `repeat-test.rkt:370-374` and `md-tables-test.rkt:270`? Or do I
   keep the fall-throughs, which proves nothing?
2. **Files outside my Owns that the proof needs:** `md-tables.rkt` (the table region, three fall-throughs out),
   `modes.rkt` (three pairs out) and those three tests.
3. **`text-engine/document.rkt`:** one line in `route-key`, for the pass-down rule (§4). Without it, a disabled
   region command swallows the key in an engine note.
4. **The handler registry (#571):** `md-engine-inline.rkt` (two lines), `md-engine-folds.rkt` (the wrapper
   becomes an `add-`), `text-engine-f0b-core-test.rkt` and `text-engine-f0-view-test.rkt` (set and restore
   become add and remove).
5. **Context-menu items:** take `ui/context-menu.rkt` (one call to ask the regions at the click), or leave
   `#:menu` for later?
6. **`structure-at`'s cost:** may I add a binary search to `structure.rkt` if the median at a 300 KB note's end
   is over 100 µs?
7. **R5 for view callbacks:** time and name them here, or leave that to VIEW-API?
8. **Record Actions and Repeat after the change (§6):** accept as written, with the follow-up noted? Or does the
   lead want Repeat's message checked with the owner first?
