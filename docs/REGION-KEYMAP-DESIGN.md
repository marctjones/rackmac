# Regions: behaviour on a range of text (REGIONS, wave 7; design note, 2026-12-19, revised)

_For wave 7's lead. A design note only: nothing here is built. Read on `main` at `da839df`._

_Revised for the lead's seven changes to the row (`lead-w7-order.md`, "Changes to REGIONS' row"). Each heading
below names the change it answers. The first version proposed a rule that passes a disabled command's key down to
the next layer, plus edits to `modes.rkt` and `text-engine/document.rkt`. The narrower proof does not need either,
so both are gone._

_§9 is what I still need answered._

## 1. What the code does today

- **Keys.**
  - `buffer%`'s `get-keymaps` (`buffer.rkt:101-102`) is the minors, then the Language chain, then global. For
    each Language in the chain it gives the person's keymap first, then the Language's (`mode.rkt:117-121`).
  - `lookup-key` (`keymap.rkt:126-132`) returns the first layer that has anything for the key.
- **Who reads it.**
  - An engine note's keys never reach `input.rkt`. The view (`view.rkt:1268-1287`) handles letters, motion keys
    and Backspace itself. It sends `on-key` only Return, Tab, keys held with Command or Control, and symbol keys
    held with Option.
  - Its `on-key` is `route-key` (`text-engine/document.rkt:745-753`): one key, `lookup-key` over
    `get-keymaps`.
  - `input.rkt`'s `dispatch-key-event` serves the frame and other canvases. The .docx and table views do their
    own lookup over `get-keymaps`.
  - **So the region layer goes inside `get-keymaps`, and every caller gets it unchanged.**
- **The list keys.**
  - `modes.rkt:33-36` binds Enter, Tab and Shift+Tab in Markdown to `table-enter`, `table-tab` and
    `table-shift-tab`.
  - Outside a table, those run by name `markdown-enter`, `markdown-indent` and `markdown-outdent`
    (`md-tables.rkt:80, 91, 107`).
  - Each of those has two fall-throughs, by name, to `newline-and-indent`, `indent-or-insert` and
    `outdent-lines` (`md-lists.rkt:60, 71, 79, 90, 98, 109`). One is for a tab that is not Markdown, one for
    outside a list.
  - `markdown-enter` also does Formatted's Enter on a heading or a quote (`md-lists.rkt:20-44`). With a
    selection it runs plain Newline.
- **The three view slots** (`view.rkt:138-155`):
  - context: set by `ui/context-menu.rkt:65`, the app's one menu builder;
  - Command-click: set by `md-engine-inline.rkt:300`;
  - hover: set by `md-engine-inline.rkt:313`, then read and wrapped by `md-engine-folds.rkt:428`, which works
    only because it loads second (#571);
  - tests set and restore them: `text-engine-f0-view-test.rkt:158-162`, `text-engine-f0b-core-test.rkt:309/343`,
    `text-engine-spell-test.rkt:384-394`.
- **Decorations.**
  - An extension's decoration sets live in one state field (`text-engine/ext-marks.rkt`), name → (style .
    decoration-set).
  - The style is an immutable hasheq that `decoration-style?` checks (`buffer-api.rkt:381-394`).
  - A set is an interval tree (`rackmac-text/rangeset.rkt`): `decorations-in` costs O(log n + k).
  - A registered set is cleared in every tab when its extension unloads (`buffer-api.rkt:403-411`).
- **Structure.**
  - Every engine state carries its text's structure (`text-engine/structure.rkt`): for Markdown, the block tree.
  - `structure-at` (`:382-391`) gives the nodes holding a position, innermost first, a node's end counting as
    inside it.
  - At each level it walks the children in order, up to twice.
- **Context-menu providers already exist** (#351, `context-menu.rkt:66-80`).
  - `add-context-provider!` takes a procedure from the tab to groups of items, shown before the registry's
    groups. Spelling uses it (`spell.rkt:98`).
  - It records an `owner.rkt` undo, and a provider that fails is reported and skipped.

## 2. Where a region's ranges come from (lead's change 3)

**A region is a name** (a symbol). Its ranges come from either of two places.

**1. A region provider, asked at the caret.**
- `(register-region-provider! name proc #:mode lang)` registers one.
- `proc` gets the structure, the nodes `structure-at` gave for the position (innermost first) and the position.
  It returns the region's range there, `(cons from to)`, or `#f`.
- `structure-at` runs once per lookup; every provider shares its answer.
- Markdown's list-item provider is "the innermost block is a list item, or a paragraph or heading directly in
  one". That is the exact rule `list-enter-edits` uses (`rackmac-markdown/edits.rkt:926-937`).

**2. An extension's decoration set whose style names the region.**
- `(decoration-style #:region 'name …)`; with no `#:region`, the set's own name.
- Its ranges move with edits, as every decoration's do. This is how an extension puts behaviour on ranges it
  chooses itself: the new test does this.

**The two ways compared, for list items** (median of many rounds; the scratch script `cost.rkt`, not committed).
The note is 282 KB: 6,000 top-level blocks and 6,000 list items.

| | per edit (every keystroke) | per key lookup (Enter, Tab, a modified key) |
|---|---|---|
| A decoration set of list items, kept up to date | walking the tree for list items: **1.3 ms**; building the set: **11 ms**. Avoiding that means an incremental update driven by the structure's change report: new code, and a second copy of what the tree already says | one interval query, O(log n): about 1 µs |
| A provider asked at the caret | **nothing** | `structure-at` at the note's end: **110 µs**; in a list item near the end: 57 µs; near the start: under 1 µs |

**I pick the provider.**
- It costs nothing on the keystrokes that type text.
- It costs at most 110 µs on Enter or Tab at the end of a 282 KB note, and almost all of that is `structure-at`'s
  linear walk of the root's children.
- A binary search there (the children are in text order) would make it O(depth · log n), about 1 µs. That is
  `structure.rkt`, not mine: Q2.
- The result is cached on (state, caret) with `eq?` on the state. `input.rkt` asks `get-keymaps` up to three
  times per event; the cache makes that one computation.
- A tab whose Language has no providers, and whose decoration sets name no bound region, pays one hash lookup.
  That covers plain text and code.

**Checked: the provider rule agrees with today's list check.**
- Before settling on the rule, I compared "`structure-at` has a `list-item`" with `list-enter-edits` at every
  position of 10 notes (259 positions: nested lists, loose items, blank lines, empty items, tasks, items in a
  quote, a heading and text around a list).
- They differed only in a fenced code block inside an item and in a table inside an item.
- The provider rule leaves both out, so it matches `list-enter-edits` exactly.
- **A pipe table inside a list item:**
  - the caret in the table is not in the list region;
  - so the Language's `table-tab` and `table-enter` run there as today, and the table behaves as a table;
  - innermost-first never has to choose between the list and the table.
  - A code block inside an item is likewise outside the region, and Tab there inserts an indent as today.

## 3. Keys on a region

- **Binding.** `(bind-key! "Tab" 'markdown-indent #:region 'list-item #:mode 'markdown-mode)`.
  - Inside `buffer.rkt`, region keymaps are a table of (region . Language-or-#f) → keymap, like
    `mode-user-keymap`.
  - A keymap belongs to a region's name, never to a range. The style holds that name, a symbol, not a keymap
    object, so the style stays an immutable value.
  - `keymap-bind!` records an `owner.rkt` undo (`keymap.rkt:88`), so unloading the extension removes the binding.
  - The "Set by init.rkt, line 12" record works as it does for `#:mode`.
- **Lookup order.**
  1. Regions holding the caret, innermost (shortest range) first. On a tie, a decoration region comes before a
     provider's: the extension chose that range.
  2. Minors.
  3. The Language chain.
  4. Global.
  - Within one region, the keymap scoped to the tab's Language chain comes first, then the unscoped one.
- **What "holds the caret" means.**
  - from ≤ p ≤ to: Enter at the end of `- one` is in the item.
  - For decoration sets that means querying (p−1, p+1), then filtering, because `decorations-in p p` leaves out a
    range that ends at p.
  - p is the selection's start, which is what `md-lists` tests today, so Tab over several items works.
- **Which keys a region can bind.** Only keys that reach a keymap.
  - In an engine note: Return, Tab, Shift+Tab, Escape, function keys, and keys held with Command or Control.
  - Not letters, arrows, Home and End, or Backspace and Delete: the view handles those itself (#576, untouched).
  - The new test binds Return and a Command key.
- **When a region's command does not apply.** It runs and does nothing; the key does not pass to a lower layer.
  - The narrower proof needs no pass-down: the provider is exact, and Enter keeps its fall-throughs.
  - So `route-key` and #398's rule stay as they are, and `document.rkt` and `command.rkt` are not touched.

## 4. The proof in `md-lists.rkt` (lead's change 2)

- **Tab and Shift+Tab.**
  - `md-lists.rkt` registers the list-item provider and binds Tab and Shift+Tab on the `list-item` region (scoped
    to `markdown-mode`) to `markdown-indent` and `markdown-outdent`.
  - **Their four fall-throughs go** (`md-lists.rkt:79, 90, 98, 109`).
  - Their `#:when` becomes "editable Markdown, and the selection's start is in list-item text", so the palette
    dims them outside a list.
  - Outside a list the key reaches `table-tab` or `table-shift-tab` through the Language. Their two by-name
    fall-throughs (`md-tables.rkt:80, 91`) become `indent-or-insert` and `outdent-lines`, the core commands.
- **Enter.**
  - Enter is bound on the same region to `markdown-enter`: its list half is reached from the range.
  - Its Formatted heading and quote half, and plain Newline, are still reached through `table-enter` →
    `markdown-enter`, so **`markdown-enter` keeps its two fall-throughs** (`md-lists.rkt:60, 71`).
  - Splitting it into a list-only command and a Formatted one would gain nothing a person sees. Its list tests
    call it by name for list cases, so they stay unchanged.
- **What a person sees: nothing new.** Each key does what it did, in and out of a list, in tables, and in tables
  inside list items.

**Tests that pin the old wiring, and would fail unchanged (Q1).**

These run a command by name somewhere a key no longer sends it:
- `md-lists-test.rkt`: "Tab outside a list…" (:97), "Shift+Tab outside a list…" (:103), "outside Markdown, all
  three…" (:121, runs `markdown-indent` in a Racket tab). With the fall-throughs gone, `markdown-indent` by name
  outside a list does nothing.
- `md-engine-commands-test.rkt`: "Tab and Shift+Tab outside a list…" (:165). Same cause.
- `md-tables-test.rkt:266-273`: runs `table-tab` by name inside a list item and expects the list indent. Under
  the new rule the key never runs `table-tab` there (the region's `markdown-indent` does), and `table-tab` by name
  now gives a plain indent.
- `workflow-test.rkt:540` expects Shift+Tab in a list to run `'(table-shift-tab markdown-outdent)`. It now runs
  `'(markdown-outdent)`.

I propose rewriting the first five as key presses with the same text before and after (what a person does), and
updating the sixth's expected list.

**Tests that stay unchanged:**
- every list test that runs a command inside a list, or presses keys;
- the Enter tests (`markdown-enter` is unchanged);
- `repeat-test.rkt:370-374` (Enter outside a list is still `table-enter`). It stays in my sweep.

## 5. One rule per action (lead's change 4)

**Command-click and plain click.**
- The handlers are asked innermost first: the `#:command-click` (or `#:click`) actions of decoration regions at
  the position, then the view's registered handlers in the order they were added.
- **Each is asked until one takes the click** (returns `#t`).
- **A person sees one thing happen per click: the innermost range's action.** The caret stays where it was. If
  nothing takes the click, the caret is placed as for any click.
- Plain clicks run after the gutter's and a replaced range's own clicks, which are unchanged.
- **How this meets the row's "both run".** The row's point is that a second extension's handler is no longer lost
  when another sets the slot. The test shows:
  - two extensions' handlers on different ranges each run on a click on their own range;
  - a click where the first declines reaches the second;
  - after one is unloaded, the other still runs.
  - "Every handler runs on every click" would make one Command-click do two things (open a link *and* an
    extension's action), which no office application does.
- If the lead or the owner means "every handler runs on every click", it is a one-line difference. Q3.

**Hover.**
- **Every handler is called on every move and on `'leave`**, in the same order. Hover handlers act as they are
  called: the link's target goes to the status line, a heading's fold triangle shows and hides.
- The first cursor that is not `#f` wins (#571).
- A person sees: Command over a link shows the hand, and a heading's triangle appears on hover. The two work
  together without either knowing the other's load order.

**Context-menu items.**
- A decoration style's `#:menu` is a list of command names.
- On a right-click, every region holding the selection gives its items, innermost first, one group each, before
  the app's own groups (where spelling suggestions go).
- They come through the existing provider registry (`add-context-provider!`), which `api.rkt` (it already
  requires `context-menu.rkt`) installs once. A disabled command shows dimmed, as every menu row does.
- **The context slot does not join the registry.** It stays one slot: it is the app's only menu builder
  (`ui/context-menu.rkt`), and one right-click must pop up one menu. Extensions add to that menu through items
  and providers, never by setting the slot.
- So `ui/context-menu.rkt` and `text-engine-spell-test.rkt` need no edit. I will not touch them unless the lead
  wants the slot changed.

**Errors.** Every handler and action runs under `with-handlers`. One that raises is reported in the Activity log
by its extension and skipped; the next is asked.

## 6. The registry, #571 and #435 (lead's changes 1, 5, 7)

**`view.rkt`.**
- `view-command-click-handler`, `set-view-command-click-handler!`, `view-hover-handler` and
  `set-view-hover-handler!` give way to `add-view-command-click-handler!` and `add-view-hover-handler!`.
- Each records an `owner.rkt` undo that removes the handler. Each returns void (as built: returning the handler
  printed it at a module's top level); a test keeps its own reference and removes it with
  `remove-view-…-handler!`.
- No compatibility setters (the owner's rule).
- The view also asks the decoration regions at the position: it reads the extension-marks field, which is engine
  code.
- The registry stays engine-internal: VIEW-API decides what of it goes public.

**#571.**
- `md-engine-inline.rkt:300, 313` become `add-…`.
- `md-engine-folds.rkt:428` becomes `add-view-hover-handler!` with its own handler, and the wrap goes.
- The two tests change set and restore into add and remove, and send `'leave` before `detach!` (the issue's
  note).
- Those are the registration lines only. Close #571 on that.

**#435.** REGIONS supplies the clickable range: a decoration style's `#:click`. The test clicks a range and sees
the action, and #435 closes on it. Docling's checkbox interaction stays in `docling-kinds.rkt` as a replaced
range's click.

**Unload.**
- Every registration records an `owner.rkt` undo: region providers, region key bindings (through
  `keymap-bind!`) and view handlers.
- A decoration region's actions and `#:menu` live in its style, so they go when its set is cleared on unload.
- The test unloads one of two extensions and checks that the other's keys and handler remain.

## 7. Record Actions, Repeat, rebinding

- **Record Actions and Repeat** record the command that ran. In a list, Tab and Shift+Tab become
  `markdown-indent` and `markdown-outdent`, where today they record `table-tab` and `table-shift-tab`. Enter is
  unchanged.
  - Repeat checks `#:when` (`record-actions.rkt:136`). So F4 after Tab in a list indents again while the caret is
    in a list. Elsewhere it says "Indent List Item does not apply here", where it used to insert an indent.
  - A recorded list Tab replayed outside a list does nothing: `run-command` does not check `#:when`, and the body
    finds no list item.
  - Recording what the key resolved to, so a replay resolves it again at the caret, would fix both. That is
    `record-actions.rkt` and `command.rkt` (CONTEXT's now): a follow-up, not done here.
  - **Superseded by the lead's answer 5 (as built).** The owner decided Enter, Tab and Shift+Tab repeat as in Word,
    so Repeat and a replayed recording behave as before regions:
    - A command a region's key starts is kept as the key, `(list 'key "Tab")`, with the key spelled as `parse-key`
      reads it on any platform. Every other step is unchanged; a list command run by name, from the palette or a
      menu, is still kept by name.
    - A repeated key step is the key at the new caret, so Tab repeated in a Plain Text tab (no list, no table: `.py`
      opens as Plain Text) is Insert Indent with no selection, and inserts an indent. That is right, not a bug.
    - `replay-step!` and Repeat resolve a key step at the caret (`buffer%`'s `key-binding`) and run that command by
      name, as `replay-step!` runs any step. The run stays a key step, so F4 after a Repeat that ran `table-tab`
      on a plain line still indents a list item afterwards.
    - In a list, Tab gives Indent List Item; on a plain line, an indent; in a table, the next cell: what
      `table-tab` gave before.
    - How the recorder knows: `buffer.rkt`'s `region-key` (a plain variable, set around the command and holding
      the key and the command it started) is set while a region's key runs its command. `input.rkt` sets it, and the
      engine's key path, `text-engine/document.rkt`'s `route-key`, calls `buffer%`'s `run-key-command`, which sets it
      in the tab that got the key (the lead's yes).
- **Rebinding.**
  - `bind-key! … #:region` works in init files and extensions.
  - The shortcuts file and the Keyboard Shortcuts dialog do not read or write region bindings yet: a follow-up.
  - A Language-wide rebinding of Tab is shadowed inside a list item by the region's binding. That is the lookup
    order the row asks for.
- **#576** (motion keys skip the keymap): untouched.

## 8. API names and contracts (R2, R3, R4 must not rise)

**A region section of its own in `buffer-api.rkt`, under `contract-out`:**
- `register-region-provider!`:
  `(->* (symbol? (-> structure? (listof any/c) exact-nonnegative-integer? (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))) (#:mode (or/c symbol? #f)) void?)`.
- `buffer-regions-at`: `(->* () (exact-nonnegative-integer? any/c) (listof symbol?))`. The regions at a position
  (default: the selection's start), innermost first, for a command's `#:when` and for tests.
- `decoration-style` gains:
  - `#:region (or/c symbol? #f)`;
  - `#:click` and `#:command-click`: `(or/c #f (-> any/c exact-nonnegative-integer? any/c))`, given the tab and
    the position, `#t` when the action took the click;
  - `#:hover`: `(or/c #f (-> any/c (or/c exact-nonnegative-integer? #f) (listof symbol?) any/c))`;
  - `#:menu`: `(listof symbol?)`.
- `buffer-api.rkt` wraps each action when it makes the style. The view calls the wrapper with itself, and the
  wrapper finds the tab whose document shows that view, as `ui/context-menu.rkt:57-60` does. It never reads
  `current-buffer`.
- A style that has a region, actions or menu items, but no background or underline, draws nothing. Today an
  empty style draws a wash.

**`api.rkt`:**
- re-exports the two new names in a region section;
- `bind-key!` and `unbind-key!` gain `#:region`. They are macros over functions, so no bare name is added;
- it installs the menu provider.
- ARGS-SWEEP batch 2 may touch `api.rkt` later. My edits stay in that new section and in `bind-key!*` and
  `unbind-key!`.

**R3 stays 58:** both new exports are contracted.

**R2 stays 15:**
- `buffer.rkt` reaches the state through a procedure that `buffer-api.rkt` installs once, so it requires nothing
  new;
- `md-lists.rkt` (formats) registers through `buffer-api.rkt` and `buffer.rkt` (shell), never `api.rkt`;
- `view.rkt` requires `owner.rkt`, as `structure.rkt` already does.
- I run the layer lint before every commit.

**R4 stays 12:** no command gains a prompt.

## 9. What I need from the lead

1. **The six tests in §4** (five rewritten as key presses with the same text, `workflow-test.rkt:540`'s list
   updated): may I edit them? They pin the fall-throughs your change 2 removes.
2. **`structure-at`'s binary search** in `structure.rkt`: one function, measured before and after. Without it,
   Tab or Enter at the end of a 282 KB note costs 110 µs of lookup, under 1% of a frame but linear in the note.
   May I, or should it stay a measured note?
3. **Command-click:** innermost first until one takes it (my pick, §5), or every handler on every click?
4. **R5 for view handlers:** time and name a slow one here, or leave that to VIEW-API?
5. **The Repeat and Record Actions change in §7:** accept, with the key-level recording as a follow-up?

## 10. Addendum (the lead's (d) and (e), 2026-12-19; the brief in §10 of the plan at `9549192`)

**(d) Where Indent and Outdent List Item now dim.**
- Their `#:when` narrows from "editable Markdown" to "editable Markdown, and the selection's start is in list
  text".
- I searched for `markdown-indent`, `markdown-outdent` and their titles across `rackmac/`, `README.md` and
  `docs/`. **No menu, toolbar file, context-menu default or README line names them.**
  - The cheat sheet (`cheatsheet.rkt`) lists only commands with a default key, and they have none (`modes.rkt`
    binds Tab and Shift+Tab to the table commands).
  - The only by-name callers are `md-tables.rkt:80, 91`, which this piece changes to the core commands.
- So a person sees two changes, both outside a list:
  1. **The command palette** (`commands.rkt:1022-1031`) lists Indent List Item and Outdent List Item with the
     commands that do not apply here, after the ones that do. Today they are listed as applying, and running one
     inserts or removes an indent.
  2. **Repeat** (`record-actions.rkt:138`) would say "Indent List Item does not apply here". The lead's answer 5
     replaces this: a step reached through a region key is recorded as the key, and Repeat and replay resolve it
     again at the caret. So F4 after Tab indents anywhere, as today.
- Tab and Shift+Tab themselves are unchanged everywhere: outside a list they reach `table-tab` and
  `table-shift-tab` through the Language, then the core commands.

**(e) What clears the lookup cache.**
- **The cache.** `buffer-api.rkt`'s `regions-at` keeps one entry:
  - the key is the state (`eq?`, held weakly), the position, the tab's Language, and `region-generation`;
  - the value is the region names, innermost first.
  - It holds **names, not bindings**. `buffer.rkt`'s `get-keymaps` reads the region keymaps afresh on every lookup.
- **Binding and unbinding a key** (`bind-key!` or `unbind-key!` with `#:region`, or their undo on unload) change a
  keymap and nothing cached. The next lookup sees the change; nothing needs clearing.
- **A provider registers, or is unregistered** by its extension's unload: `region-generation` goes up, so every
  cached key misses.
- **A decoration set is set, changed or cleared** (by `set-buffer-decorations!`, an edit mapping it, or unload
  clearing it in every tab). Sets live in the state (the extension-marks field), so any such change is a new
  state, and the `eq?` test misses.
- **The tab's Language changes:** the Language is in the key.
- **The caret moves:** the position is in the key, and a selection-only transaction also makes a new state.
- **Not covered:** a provider whose answer depends on anything but the structure, the nodes and the position. The
  contract says a provider must read only those, as structure providers must be pure readers.
