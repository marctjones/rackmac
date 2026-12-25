# Rich documents (.docx, .odt, .pages): design

_This page names `DESIGN.md`, which was deleted on 2026-12-24: git history has it, and [DECISIONS.md](DECISIONS.md), "Carried over", has what Marc decided in it._

_[RICH-TEXT-DESIGN.md](RICH-TEXT-DESIGN.md) (2026-12-23) changes this page: the text, and not the file's model, is the open
document, and tables with merged cells can be edited ([DECISIONS.md](DECISIONS.md), entries 19 and 20). Where the two disagree, that page wins._

_Proposal for the owner, 2026-10-17; since the owner's reorganization of the work the same day, the design of
Track 1, the `.docx` editor (status below). It answers two questions the owner asked: how Rackmac could edit Word,
OpenDocument and Pages documents natively, covering the formatting lawyers use most plus redlining and comments; and
whether IBM's Docling could be the native format for human and AI collaboration. Adopting it reverses three standing
decisions, whose text stands until the owner records the decisions there (§0, §10): [PRODUCT.md](PRODUCT.md)`:83`
("Not a Word replacement. No page layout, styles galleries, tracked changes or comments"),
DESIGN.md (git history)`:595` (in-app `.docx` editing "Not planned. Word for the web is the editor (decided)") and
The old re-plan (line 344) (#225 "Word read, index, compare" in the icebox). Downstream it would change
The old re-plan (line 98) (`import-docx` accepts tracked changes and drops comments) and the Assistant's rule that comments are
never written into a file ([ASSISTANT-DESIGN.md](ASSISTANT-DESIGN.md)`:79-80` and `:131`), which exists only because
of PRODUCT.md:83. Owner decisions recorded here: build the `.docx` editor as Track 1, on the Shared foundations
(both 2026-10-17); comments and tracked changes written into files wait on foundations item 8. DESIGN.md line numbers
here are main's as of `db866ab`._

**Status (2026-10-17).** This design follows the Shared foundations the owner approved on 2026-10-17
(DESIGN.md (git history) §1, "Shared foundations", main at `db866ab`) and does not repeat them: one owner per
document (for a `.docx`, the core model), the bytes-first codec for load, save, detection and recovery, the names
`document<%>` and `text-projection<%>`, one anchor, one patch library, one annotation model and native panel, one
`author-name` setting, shared painting and the read-only-with-a-reason state, and who owns which shared file. Where
an earlier draft of this document said otherwise, the foundations win, and the sections below now say so. Still open:
foundations item 8, the wording of `PRODUCT.md:83` on comments and tracked changes in files; until it is decided,
`rd-ops` and Phase 4 wait (§8). The core of Phases 1 and 2 is built (§8, "As built").

## Status and next steps (updated 2026-12-10)

### rd-comments-edit (#499) built: reply, resolve, reopen, edit and delete (2026-12-10)

**Branch `claude/rd-comments-edit-499-781401`** (cut from `main` at `a9f6a80`; not merged, not pushed; #499 stays
open until the lead merges it and the owner checks Word, #506). Add was already there as a top-level comment; this
adds the rest of Shared foundations item 8, in the core and in the shared Comments panel:

1. **The core: `rackmac-docx/comment-ops.rkt`**, exported through `main.rkt` with contracts: `reply-to-comment`,
   `set-comment-done`, `edit-comment`, `delete-comment`. Each is an operation like `add-comment` (one undo step; a
   refusal is `exn:fail:docx-op`; the same in track mode, where `track.rkt` installs the plain versions, as Word
   comments with Track Changes on and writes no revision). What they write:
   - **Reply:** a new `w:comment` (its own `w:id`, a `w14:paraId` on each paragraph) and a `w15:commentEx` whose
     `w15:paraIdParent` is the thread's **top** comment's last-paragraph `paraId` (a reply to a reply stays flat, as in
     Word). Its body markers go beside the top comment's: `commentRangeStart` and `commentRangeEnd` right after the
     top's, a reference run right after the top's, so the reply is anchored where its parent is. `commentsExtended.xml`
     (relationship and content type) is created when the file has none; a comment written by another program with no
     `w14:paraId` gets one, because the thread is named by it. A reply to a comment with no reference in the text is
     refused.
   - **Resolve and reopen:** `w15:done` on every comment of the thread (Word marks the replies too), creating the
     entries or the part when missing; an operation that changes nothing returns the same state.
   - **Edit:** the comment's paragraphs are replaced; id, author, date, anchor and the last paragraph's `paraId` stay,
     so replies and the resolved state stay attached.
   - **Delete:** a top comment goes with its replies, a reply alone. The `w:comment`, its `commentRangeStart`,
     `commentRangeEnd` and reference run (found in paragraphs, table cells, hyperlinks and revisions, and at block
     level) and its entries in `commentsExtended.xml`, `commentsIds.xml` and `commentsExtensible.xml` (the last through
     the `durableId` that `commentsIds.xml` names for the comment's paragraph) are removed; the commented text stays.
2. **The app.** `rackmac/docx-comments.rkt`'s provider is now editable: `#:add!`, `#:update!` and `#:delete!` call the
   core through `docx-document%`'s `apply-op!` (so the view, the tab, the Comments panel and the undo log follow),
   with capabilities `add edit delete reply resolve` (no `suggest`: a Word suggestion is a tracked change). A read-only
   tab still lists every action, shown disabled with the reason. The shared model hands `#:update!` a whole changed
   annotation; the provider reads which change it is (new text, one more reply, a new state). The author is the
   `author-name` setting, as for Track Changes. **Shared change:** `annotations.rkt` gained an optional
   `#:selection` on providers (and `annotation-selection`), because a `.docx` tab's selection lives in its native
   view, not in the tab's mirrored text; Edit ▸ New Comment… reads it through that.
3. **No new commands, menu items, toolbar buttons or shortcuts.** Reply…, Edit…, Delete, Resolve and Reopen are the
   panel's own actions (shown for a format that stores them, as for Docling's #457); Edit ▸ New Comment… and the
   toolbar's Comments button were already on a `.docx`. So there is no README shortcut row and no menu or toolbar
   golden change.
4. **Tests.** `rackmac-docx/tests/comment-ops-test.rkt` (reply and its markers, a reply to a reply, a comment with no
   `paraId`, resolve and reopen across a thread, edit, delete of a reply, a thread, and markers in a hyperlink and a
   table cell with the three newer parts pruned, track mode, undo back to the original package) and
   `tests/docx-comments-edit-test.rkt` (the capabilities, New Comment on the view's selection, reply, resolve, reopen,
   edit, delete, undo and redo, Track Changes on, a read-only tab, Save and a re-read finding the same threads).
5. **Not checked, needs Word (#506):** Word's own view of the threads and the resolved state; that Word opens a file
   with a reply (its form of the reply markers: start and end right after the parent's, a reference run after the
   parent's) and one with an edited or deleted comment without a repair prompt; the newer parts
   (`commentsIds.xml`, `commentsExtensible.xml`) are pruned on delete but never created or extended by add or reply
   (Word tolerates a comment without entries there). Nothing was validated against the OOXML schemas (the docx skill's
   validator needs `defusedxml`, not installed). Not checked live in the running app either.
6. **Left:** a comment's text keeps no run formatting after an edit (plain text, as `add-comment` writes); a reply to
   a comment whose markers sit at block level (outside any paragraph) is refused; replies on a comment inside a
   header, footer, footnote or text box (the ops edit the body only).

### rd-track (#497) built: the Track Changes toggle (2026-12-10)

**Branch `rd-track-497`** (cut from `main` at `baf18e8`; not merged, not pushed). The rules of §3.3 were already
in the core (`track.rkt`, rules 1 to 5 and 7; `track-format.rkt`, rule 6; `revisions.rkt`, rule 8) and the
document had `set-track-changes!`; what was missing was the person's control of it, which this adds:

1. **The command.** `docx-track-changes` in `rackmac/docx-review.rkt` (it was dimmed with no body): a checked
   toggle, **⇧⌘E** (Word for Mac's key; bound in `docx-keymap`, so a note's ⇧⌘E is untouched; category "Edit"),
   aliases "track changes", "turn on/off track changes", "record changes", "redline mode". It says "Track Changes is
   on: your edits are recorded as changes by you." or "...is off: your edits are made directly." Dimmed with the
   other editing commands wherever typing is refused or the tab is read-only (`typing-refusal`).
2. **Where it is.** First item of the Edit ▸ Track Changes submenu, a checkable item that follows the state
   (the group's own menu group, 60), and the first button of the Track Changes toolbar group ("Track", an editing
   button, so it goes with Accept and Reject on a read-only tab). The toolbar does not show the on state (no
   toolbar button does; the design's "Left" list in #449 says so). **The status bar does:** a "Track Changes"
   segment (priority 70, `rackmac/status.rkt`) while the open `.docx` records; clicking it turns it off, its hint
   says what on means.
3. **The state.** Per document (the tab's `docx-document%`), off when a file opens, not saved in the file, not an
   undo step and not a modification (toggling it leaves the tab unmodified; Undo undoes the edit and leaves the
   mode as the person set it). Typing, deleting (Backspace, Delete, a selection), typing over a selection,
   Return and formatting all go through the core's tracked handlers when it is on; the author is the `author-name`
   setting read at each edit and the date is the time of the edit. Accept, Reject and comments are the same on or
   off, as in Word.
4. **Tests.** `tests/docx-track-test.rkt` (new: the command, key, checked state, indicator, per-document state,
   plain edit off and recorded edit on with author and date, typing over a selection and Return, the saved file
   read again, Reject All restoring the original text, Accept All while recording, Undo, dimming, the menu item,
   the toolbar), a whole-session test in `rackmac-docx/tests/track-test.rkt` (all rules, two authors, accept gives
   the edited text, reject the original, reject by author restores the other author's text), and the changed
   goldens: `toolbar-kinds-test.rkt` (the `.docx` bar), `docx-review-test.rkt` (the toolbar group and the submenu's
   labels), the README shortcut table.
5. **Not built (still owned by `rd-protection-ui`, §8):** opening in track mode when the file's own
   `w:trackRevisions` setting is on or its protection is "tracked changes only" (the core reads it,
   `protection.rkt`; nothing turns the toggle on from it, and a protected document still opens as the banner says),
   **Edit Anyway** for protected documents, and writing `w:trackRevisions` back on Save so Word opens the file with
   Track Changes on. The Markup choices other than All Markup wait on #445. Deleting a field or an object with
   Track Changes on is refused with a sentence (§3.3 as built). Link edits are refused in track mode (#449, item 5).

**Checks only the owner can make** (not done; the headless tests run the command, the menu and the model, not the
keyboard in the live app, and not Word):
- [ ] #505 ⇧⌘E reaches the command while the text view has the focus; the status bar's "Track Changes" appears and
  clicking it turns it off; typing and Backspace in the live view show underlined and struck text in the author's colour.
- [ ] #506 Word opens a file saved after tracked typing, deleting, Return, a join and formatting without a repair
  prompt, shows each change as authored by the `author-name` with the time, and **Accept All and Reject All in Word
  give the same text as Rackmac's** (the issue's acceptance line; Rackmac's own results are tested, Word's are not).
- [ ] The toolbar's Track button and the submenu's check mark look right at the window's usual width.

### rd-surface-edit (#449) built: formatting commands on the `.docx` (2026-12-08)

**Branch `claude/agitated-faraday-64a2f4`** (cut from `main` at `1fc6c2f`, `main` merged in; not merged, not pushed).
Every command is a core operation (`rackmac-docx/format.rkt`, new), run inside one `edit-group` and re-projected
per paragraph: one undo step, the patched view equals a full fill, and the file saved
and read again has the property.

1. **Characters.** Bold, Italic, Strikethrough and Underline toggle against what the text shows (the projection's
   spans): all of the selection on means off, else on. Off removes the direct property and, when a style still
   makes the text bold (a heading), writes `w:val="0"` (`w:u "none"`), as Word does. ⌘B, ⌘I, ⌘K and Strikethrough
   are Markdown's commands: `docx-mode` sets the `inline-format` local, as Docling does, so no second command and
   no key clash. ⌘U is `docx-underline`. With nothing selected the word at the caret is formatted; pending
   formatting at a bare caret is not built.
2. **Paragraphs.** Alignment (Align Left ⌘L, Center ⌘E, Align Right ⌘R, Justify ⌘J), Increase and Decrease Indent
   (⌘] ⌘[; half an inch on `w:ind`, or a list level for a numbered paragraph), single, 1.5 and double line spacing,
   and space before and after (12 pt, toggling). `w:ind` and `w:spacing` are merged into the attributes the
   paragraph has, so a hanging indent survives a change of spacing. ⌘L, ⌘] and ⌘[ belong to other commands in the
   registry (Select Line, Indent Lines, Outdent Lines), so a `.docx` binds them in its own mode keymap
   (`docx-keymap`); they are not in the README table. ⌘E, ⌘R, ⌘J and ⌘U are.
3. **Styles.** Normal, Title, Heading 1, 2 and 3, found by name in the document's `styles.xml` (a style id is not its
   name); a command is dimmed where the document does not define the style. Normal removes the direct `w:pStyle`.
   A picker over every style the document defines is not built.
4. **Lists.** Bulleted and Numbered toggle: an existing `w:num` whose first level is the wanted kind is reused,
   else an `abstractNum` and a `num` are added to `numbering.xml` (the part, its relationship and its content type
   are made when the file has none). Taking a paragraph out of a list renumbers the later ones, in the patched view
   too (tested). Tab and Shift-Tab to change a list level while typing are not built; ⌘] and ⌘[ do it.
5. **Links.** `set-hyperlink` wraps whole runs of one paragraph in `w:hyperlink` with an external relationship (one
   per address), changes the address of a link the selection is exactly, or removes it with an empty address. Runs
   get the document's "Hyperlink" character style, or blue and underlined when it has none. It refuses a range
   that holds a field, another link or a tracked change, and **in track mode** (Word does not record a link as a
   formatting revision; the default here is to refuse with a sentence).
6. **Track mode (§3.3 rule 6).** `rackmac-docx/track-format.rkt`, merged into `tracking-handlers`: a run property
   written with Track Changes on keeps the old `w:rPr` in a `w:rPrChange`, a paragraph property (alignment,
   indent, spacing, style, numbering) the old `w:pPr` in a `w:pPrChange`. A record by the same author is kept, so
   Reject restores the first state; one by another author is replaced (a `w:rPrChange` cannot nest). Accept and
   Reject are `revisions.rkt`'s, unchanged. **`rd-track` (#497) was not needed first**: it owns the on/off command
   and indicator on top of `set-track-changes!`, and the banner cases; it need not touch rule 6 any more
   (`track.rkt`'s header said formatting was its job).
7. **Menus and toolbar.** The Format menu is now on the bar for a `.docx`: Bold, Italic, Strikethrough, Insert Link,
   then groups 7 to 10 (Underline and alignment; indents and spacing; lists; styles), hidden everywhere else
   (`register-menu-group-scope!`). Markdown's groups 3 to 6 (headings, lists, Mark Done, table rows) are hidden on a
   `.docx`. **Inline Code, Insert Horizontal Rule and Insert Table remain, dimmed**, because they share groups 1 and 2
   with Bold and Insert Link (as on a Docling page); hiding them takes a change in `md-format.rkt`'s orders, which
   belongs to the notes session. The toolbar's Format group on a `.docx`: B, I, U, link, Styles, Alignment, bullets,
   numbers, all dimmed with the tab. Commands are dimmed while typing is refused.
8. **Tests.** `rackmac-docx/tests/format-test.rkt` (core: each property, style-derived bold, merged attributes,
   lists with and without a numbering part, links, track mode accept and reject, undo to the original bytes) and
   `tests/docx-format-test.rkt` (the commands by name in the hidden window: storage, file, undo, keys, labels,
   menu and toolbar). The kind goldens (`menu-kinds-test`, `toolbar-kinds-test`) and the README shortcut table
   changed for the new Format menu and keys.

**Left:** Tab and Shift-Tab in a list; a style picker; pending (caret) formatting; font, size and colour (not in
this issue); the toolbar buttons do not show their on state (the Bold button does not light for bold text; ⌘B
state needs `#:checked` on Markdown's commands); links in track mode; Inline Code, Horizontal Rule and Table in a
`.docx`'s Format menu (see 7).

**Checks only the owner can make** (not done; the headless tests call the commands, not the keyboard or Word):
- [ ] #505 the keyboard in the live view: ⌘B ⌘I ⌘U ⌘E ⌘R ⌘J ⌘L ⌘] ⌘[ reach the commands while the text view has the
  focus, and ⌘L does not select a line in a `.docx`.
- [ ] #506 Word opens a saved result without a repair prompt after: a new numbered and bulleted list in a file that
  had no `numbering.xml`; a link; bold, alignment and a heading with Track Changes on (and Word's Reject All gives
  the original formatting).
- [ ] The Format menu and toolbar group look right at the window's usual width (the toolbar row has the Track Changes
  group after them).

### rd-view-edit (#448) built: typing in the `.docx` view (2026-12-08)

**Branch `claude/rd-view-edit`** (cut from `claude/xenodochial-northcutt-f7b5f3`, whose two commits `bbfed23` projection
cache and `9613fb2` track handlers it keeps, with `main` at `20ba9b7` merged in; merged into local `main` as `cfc9c1a` on 2026-12-08; not pushed). What it does, in the brief's order:

1. **Per-paragraph re-projection.** `docx-document%` projects with the cache and `line-window` finds the lines that
   differ (`equal?` on the line fields, `eq?` for an untouched paragraph's view); `project!` returns the window
   `(os oe ne first old-end new-end)`. The tab's mirror is patched in that window (delete, insert), and the view
   (`refill!`, `patch!`) replaces only that storage range with the same per-line builder the full fill uses, so
   `adapt-run-colors` stays on every run and `retheme!` is unchanged. It falls back to a full fill when who-is-which-colour
   changes, when a comment highlight reaches outside the window and differs there, or when the storage is not the
   document's (marked text under way). Two core changes make the cache hit: `diff-documents` compares aligned
   paragraphs pairwise, and `resolve-para` returns an untouched paragraph as itself. Measured on 4,000 paragraphs
   (tests/docx-edit-test.rkt prints them): a keystroke about 10 ms against about 50 ms for a projection from scratch;
   one Accept about 14 ms (it was 0.65 s). The tests compare ratios, so load does not fail them.
2. **Interception.** The delegate's `shouldChangeTextInRange:replacementString:` calls `docx-view%` `text-edit!`, which
   gives the document `replace-text!` (start, length, string, the caret as the view has it) and answers NO. One
   `edit-group`: the string goes in at the range's end (Return is `split-paragraph`), then the range is deleted;
   untracked or tracked (`set-track-changes!` installs `tracking-handlers` with the `author-name` setting: the seam
   for #497, not its toggle). The caret comes from the result, not from arithmetic: after the new text, or, for a
   tracked deletion, before it for Backspace and after it for Delete or a selection. Typing a single character that
   continues the last typed one merges into one undo step (`merge-last-undo`); a move of the caret ends the run.
   The model and the native view are updated in the callback; everything that may wait (the tab mirror, hooks,
   messages, the modified flag) is queued in order, because ObjC callbacks run in atomic mode. `insert`, `delete`,
   `cut`, `paste` of `document<%>` are now `replace-text!` calls; undo and redo are the core's.
3. **Marked text.** `setMarkedText:`, `insertText:` and `unmarkText` are overridden: while composing, the storage is
   edited by the text system and the model hears nothing; the commit puts the storage back as the document has it over
   the lines touched (`restore-lines!`) and makes one `replace-text!`. A refill during composition is deferred.
4. **Autosave, restore, flip.** The tab mirror's edits fire `'text-changed`, so autosave is scheduled by typing
   (no change to recovery.rkt, Track 0's). A tab marked modified from outside (a restore from a backup) now makes its
   document say so until Save (`mark-modified-by-tab!`, lang-docx.rkt). `docx-editing-enabled` is on by default; after
   Save a Copy of a tab that was read-only because Word had the original open, the copy is editable.
5. **Tests.** tests/docx-edit-test.rkt (model: typing, Return, join, paste, caret, coalescing, track mode, refusals, a
   random oracle against a projection from scratch, the 4,000-paragraph timings) and tests/docx-view-edit-test.rkt
   (**spike checks 6, 7 and 8, through the `NSTextView`**: `insertText:`, `deleteBackward:`, `setMarkedText:`,
   `unmarkText`; the patched storage equals a full fill). Tests of the editing-off state now say so
   (`(parameterize ([docx-editing-enabled #f]) ...)`).

**Left, in order:** ~~`rd-surface-edit` and #449~~ (built, see above); ~~`rd-track` (#497)~~ (built 2026-12-10, see
above; the banner's "Edit Anyway" and the tracked-changes-only case are `rd-protection-ui`'s); `rd-comments-edit` (#499); `rd-footnotes`; `rd-tables`;
Backspace at a table cell's start and a delete across cells are refused by the core with its sentence (not tested in
the view); the read-side rows of the earlier brief. Known limits: an input method's composition that replaces a
selection restores correctly only for a selection inside the lines it touches; typing in a header, footnote or
comment text is not offered (the view shows the body); drag-and-drop of text inside the view goes through the same
`replace-text!` as a delete and an insert (two steps).

**Checks only the owner can make** (not done; the headless tests drive the view's methods, not a keyboard):
1. Japanese or Chinese input, the accent popup, dictation, autocorrect, smart quotes and text replacement in the
   `.docx` view (#505): marked text shows, the commit lands once, ⌘Z undoes it as one step, nothing odd in the status
   bar.
2. ⌘S, ⌘W, ⌘Z, ⇧⌘Z reach the menus while the view has focus (#505); a real click into the text and out again.
3. Word opens a file saved after typing, Return, deleting and tracked typing without a repair prompt (#506).
4. A long document (the 200-page one): typing feels immediate; scrolling after an edit does not stall.

### Hand-over (2026-10-21): start here

**Branch `claude/doc-toolbars-review-03ad50`, clean, not pushed.** `main` has the work up to `11d1c62` (merged as
`96c52d2`); these commits on the branch are not on `main` yet, each after a green full run (last: app 1,546,
rackmac-markdown 156, rackmac-lens 5, rackmac-docx 128):

| Commit | What | Where it is written up |
|---|---|---|
| `973f048` | #526, option (b): a `.docx` refuses only typing; Accept, Reject, Undo and Save work | below, "Owner decision (#526)" |
| `79a3ad1` | merge of `main` (menus follow the document); Find and Replace asks `typing-allowed?` | — |
| `8094155`, `86e0c1b` | the toolbar looks like a macOS toolbar and follows the tab's kind; Edit ▸ Track Changes scoped to `.docx` (#528) | docs/PRODUCT.md, "The toolbar" |
| `0aef3f9`, `427a0ea` | the whole app follows View ▸ Editor Theme (native controls through NSApplication's appearance; the sidebar's bench light in Light; the API's `set-theme!`) | docs/PRODUCT.md, "Look" "Paper and bench" |
| `02a0d4a` | found in the running app: Editor Theme filled before it is opened (works with no document; `register-submenu! #:eager?`), the Comments panel's detail box follows the theme, the `.docx` banner no longer widens a 1,100 pt window | the commit message |

**Next, in order** (each is small unless marked):
1. Merge the branch into `main` (the lead session's job), then continue fresh sessions from `main`.
2. The `.docx` banner's sentence is cut off in a 1,100 pt window with the Comments panel open: shorten it or let it
   wrap (a two-line `message%`, or a painted label).
3. #448 `rd-view-edit` (L, Opus): typing in the view (unblocked: the owner confirmed #524's four rules on 2026-10-21); per-paragraph re-projection first (one Accept on 4,000
   paragraphs re-projects everything in 0.65 s).
4. #527 leftovers: an author-colour swatch (needs a painted list), a When column (changes every panel; Track 3's call).
5. #528 leftover (Track 2's files): the docling-* commands' `#:when` from `rackmac/document-kind.rkt`.
6. #445 (owner): Simple Markup, No Markup, Original. #497 (after #448): Track Changes on/off.

**How to look at the running app** (what this session learned): `racket main.rkt FILE` runs as a bare `racket`
process with no bundle id, so the computer-use tools cannot target it. What works: `osascript` System Events,
`tell process "racket"`, clicking menu items and toolbar buttons by name (every toolbar button has its accessibility
label), and `screencapture -x` for the real screen. Send no keystrokes while the owner is using the Mac: they go to
whatever window is in front. A first `screencapture` may raise macOS's screen-recording prompt; never click Allow
for the owner. Put the owner's settings back afterwards (`~/.config/rackmac/settings.rkt`). For before/after images
without the screen, `tools/window-render.rkt` (`--setting light|dark|system` sets the theme as a person does;
`--comments`, `--start`).


### Toolbars, page layout and Track Changes (2026-10-20, branch `claude/doc-toolbars-review-03ad50`)

_Asked by the owner: "fix the tool bar layout and visual layouts in docling and docx mode", "add toolbar buttons
related to track changes and add a side bar related to track changes". Parts 1 to 3 are on `main` (`96c52d2`)._

**Part 1, the audit (`cab3ba5`).** Real documents were drawn in the hidden window by a new tool,
`tools/window-render.rkt` (the whole window: toolbar, tabs, document, panels, status bar; light and dark; never
shown, never focused). Before and after images are in the session notes folder, `doc-toolbars/`. Found and fixed:
1. **The `.docx` page filled the window** and its lines were as wide as the window. The view now lays the text at
   the width Word wraps it (the last section's page less its margins: `rackmac-docx/page.rkt`
   `docx-page-geometry`), on white paper centred on the window's background; in Dark Mode the desk goes dark and
   the paper stays white (R5). A window narrower than the page narrows the text column and keeps the margins.
2. **The toolbar set the window's minimum width**: notes needed 1,224 pt, Docling 1,336, the default window is
   1,100. Buttons that do not fit now fold into a More (…) menu (`ui/toolbar-panel.rkt`); the palette button
   always shows.
3. **Docling's Format group had eleven buttons**; Move Up, Move Down and Show Source Page are not formatting and
   stay in the Paragraph menu and the palette (DOCLING-MODE-DESIGN §11.10).
4. **The Outline told a .docx document to "start a line with #"**: a `.docx` now registers a headings provider
   (Word's outline levels, as its Navigation pane lists them), choosing a heading selects it in the view, and a
   document with none says "No headings in this document."
5. **The Comments panel truncated each comment** while "By" took the width: the first column now takes the rest.

Seen and left: tables are still a stack of one-line cells (`rd-tabs-view`); the tab strip draws no title in the
offscreen images (an artefact of drawing a never-shown window, not checked on screen); the Library sidebar is dark
in both appearances (Track 3's bench, by design).

**Part 2, Track Changes (`12835f8`, #498's toolbar half).** `rackmac/docx-review.rkt`: a Track Changes toolbar
group for `docx-mode` only (Previous Change, Next Change, Accept, Reject, a Markup popup), Edit ▸ Track Changes
(Next Change, Previous Change | Accept, Reject, Accept All, Reject All | All Markup, Simple Markup, No Markup,
Original) and the palette, with Word's names; not called Review. Docling has no group (its format has no tracked
changes).
- Next and Previous Change work on today's read-only tab, wrapping with a message as Word does.
- Accept and Reject act on the changes the selection touches (or the one around the caret), through
  `ops.rkt`'s `accept` and `reject`, as one core undo step, then select the next change (Word's Accept and Move
  to Next). Accept All and Reject All resolve every change. They need a tab that is not read-only, which since
  #526 (below) is every `.docx` that Word does not have open. With `docx-editing-enabled` on they work end to end: `docx-document%` `apply-op!` takes the core's new
  state, projects the whole document again (`reproject!`: the view's storage, the tab's derived text, the
  Outline, the Comments panel), marks the tab modified; Undo and Redo step through the core's log; Save writes
  through rd-save's refusals. Timing on the 4,000-paragraph document: one Accept 0.65 s, Undo 0.63 s, Accept
  All 0.52 s, all of it whole-document re-projection: per-paragraph re-projection is #448's item 1 and worth it.
- The Comments panel's Accept and Reject do the same (`docx-comments.rkt`); its cache is keyed by projection.
- Track Changes itself (recording edits) was left off the toolbar and the menu until #448 and #497 (a dead button
  has no tooltip to say why); it is now the first item of the group and the submenu (2026-12-10, "rd-track" above).
- Simple Markup, No Markup and Original are dimmed, with #445 named in their help: each hides text the storage
  holds, so each needs its own projection and position map, which is the decision #445 waits on.

**Owner decision (#526, 2026-10-20): option (b).** _"Make 'editing is not available yet' a typing-only refusal so
Accept, Reject, Undo and Save work on .docx tabs without an owner file."_ Built: a `.docx` is read-only only when
Save must refuse too (Word's owner file beside it; a file that could not be read). Otherwise the document holds a
typing refusal (`docx-document%` `typing-refusal`, set by `lang-docx.rkt` while `docx-editing-enabled` is off), the
banner says "Typing is not available yet. Accept or reject changes, then Save." (kept short: the banner's
`message%` is as wide as its text and a wider one widened the window), and `can-do-edit-operation?` keeps Cut,
Paste and the typing commands off while Undo, Redo and Copy work (`commands.rkt` `can-edit?` asks it). The tab's
own derived text stays locked. The status bar's Read-only segment now shows only for the real reasons. Save keeps
rd-save's refusals (owner file, changed on disk) and is explicit; autosave snapshots through the codec after each
accept or reject. On an editable tab the Comments panel hides Reply, Resolve and Reopen (the provider offers no
comment capabilities until #499), which bends the panel's rule that hidden means "the format can never store it".

**Part 3, the changes sidebar (#527, `rd-changes-pane`), built into the shared Comments panel**, not a second panel
(DESIGN.md §1, item 6). Every tracked change is a row: Word's word for its kind and the text it is on ("Inserted
“…”", "Deleted “…”", "Formatted “…”", "Moved “…”", with the specific ones for paragraph breaks and table rows) and its
author; the detail below the rows gives author, time, and "Shown in red." (the colour the view draws that author's
changes in: `list-box%` draws text only, so the colour is a word, not a swatch). The filter offers "Changes by
<author>" for each author with changes, asked again for each document. Clicking a row selects the change in the
view; moving the selection into a change selects its row (both were already there). Accept and Reject per row, and
two new actions, Accept All by Author and Reject All by Author, on the selected change's author (one core operation,
`(cons 'author name)`, one undo step). Like the toolbar's, they need a tab that is not read-only. The rows are a
native list and the actions native buttons, reached by Tab and the arrow keys and read by VoiceOver from their text.
The Track Changes toolbar group has the panel's button (Show Comments), as Word's Review tab has its Reviewing Pane.
Additive changes to Track 3's panel API, for its owner: `#:filters` may be a thunk, asked again on each refresh
(`panel.rkt` `view-filter-list`; `ui/panel-view.rkt` rebuilds the choice and keeps the chosen label while offered;
`ui/bench-table.rkt` reads it the same way); `annotations.rkt` gains `suggestion-authors`, `resolve-by-author!` and an
optional provider field `#:resolve-author!` (default: one suggestion at a time); `annotation-panel.rkt` gains the
per-author filters and the two actions. Left for later (#527): a swatch of the author's
colour, a When column (it would change every document's panel), grouping under author headings.

**Files outside Track 1's, each hunk small** (for their owners): `panel.rkt`, `ui/panel-view.rkt`,
`ui/bench-table.rkt`, `annotations.rkt`, `annotation-panel.rkt` (Part 3, above), `ui/toolbar-panel.rkt` (overflow; a
`container-size` override), `ui/panel-view.rkt` (column widths), `library/outline.rkt` (the jump goes to the
document a tab holds; the empty-state text for Languages with their own headings), `annotations.rkt`
(`reject-suggestion!` tolerates a provider that removed the suggestion), `lang-docling.rkt` (three toolbar items
off), `tests/menu-snapshot-test.rkt` (Edit ▸ Track Changes in both goldens), `tests/docling-menu-test.rkt`,
`tests/panel-test.rkt`, `tests/toolbar-test.rkt`.

### The editing core (2026-10-18, third session)

The brief for the session that continues Track 1: **E23.M3, `rd-view-edit` (#448), on Opus.** Read the old tracks board and
DESIGN.md §1 first. The editing core (E23.M2) is built and tested; nothing in the view edits yet.

**Built and merged to main** (`09534c5`, then the app side at `91f4618`): the `rackmac-docx` core (pure Racket: reader,
writer, numbering, revisions, comments, compare, projection, report, protection, fields, scrub), the view spike
(the old spike `docx-view.md`, GO with conditions), and the read side in the app: `rd-surface` (a tab stays a `buffer%`;
a Language whose model owns the document attaches it, `rackmac/document-view.rkt`; `current-document`), `rd-view-read`,
`rd-banner`, `rd-open`, `rd-comments-pane` (`docx-document.rkt`, `docx-render.rkt`, `docx-view.rkt`,
`docx-banner.rkt`, `docx-comments.rkt`, `lang-docx.rkt`; the Mac app declares `.docx`; `docx-search-text`). Details of
those rows are in the files' headers and in `git log`.

**Built on branch `claude/docx-editing-core-545ed8`** (cut from `claude/angry-wing-f0de99` at `d8cd58a`, which holds
`rd-view-budget`, `0d350a2`; **not pushed, not merged**). At `d721dea` the app suite (1,412 tests, 8 of them new) and
`raco test rackmac-docx` (125, 22 new) passed; rackmac-markdown and rackmac-lens were not run (untouched). Commits: `dbaaf95` **rd-ops** (#447), `d721dea` **rd-save** (#452).

- **rd-ops: `rackmac-docx/ops.rkt`, exported through `main.rkt` with contracts.** An immutable `edit-state` (the
  `docx`, an anchor version counter, undo and redo stacks of earlier `docx` values, a track hook). Every operation is
  `state args -> (values state changes)`, `changes` being `(changed removed)` paragraph ids: `insert-text`,
  `delete-range`, `split-paragraph`, `join-paragraphs`, `set-run-property`, `set-paragraph-property`, `apply-style`,
  `set-list-level`, `add-comment`, `accept`, `reject`; plus `undo`, `redo` (both bump the version), `edit-group` (several
  operations as one undo step) and `merge-changes`. An operation that changes nothing returns the same state. Places
  are `(para-id . offset)` and ranges `(start . end)` in the projection's text (`paragraph-length` counts as
  `project-para` does; `projection.rkt` now exports `marker-names` and `island-text` for it). A refusal raises
  `exn:fail:docx-op` with a sentence; the view should catch it, re-project and say it. Rules, fixed and documented in the
  file's header: a position at a boundary goes to the earliest slot after the preceding text (so typing continues that
  character's run, link and comment range) and never inside a field (inside one, or a range cutting through one, is
  refused; a range holding a whole field deletes it); inside a `w:ins` it splits the wrapper (fresh `w:id`), inside a
  `w:del` it goes to the nearest edge, inside a hyperlink it stays; untracked deletion removes whatever text is in the
  range, revisions included, keeps zero-width markers, drops emptied wrappers; when paragraphs join (join, or a delete
  across paragraphs) the **later** paragraph survives with its id and properties (as an accepted deleted mark does in
  `revisions.rkt`); a split keeps the first half's id and gives the new paragraph a fresh `w14:paraId` (or `rdN` when the
  document does not declare w14), the section break moving to the second half; `set-run-property`,
  `set-paragraph-property`, `apply-style` and `set-list-level` are primitives (an element name and a value: `#f`
  removes, `'()` adds a bare one, a string is its `w:val`, an alist its attributes; toggling against the effective
  formatting is #449's job) and put new children in schema order; `add-comment` creates `word/comments.xml`, its
  relationship and content type when absent. **Track mode is the other branch of `run-op`**: `set-tracking` takes a hash
  from operation name to a handler `(state args ...) -> (values state changes)` built on `commit-docx`; an operation with
  no handler is refused in track mode (rd-track, #497). Nothing writes `w:ins` or `w:del`.
- **rd-ops acceptance: `rackmac-docx/tests/ops-test.rkt`.** Hand cases per operation, the offsets law (insert at every
  offset of a rich paragraph splices the projection's text), and 60 random documents x 30 random operations
  (generated there, in the manner of compare-test's, with a `w14:paraId` on every paragraph): after every operation save
  and reload equal the model (`docx-body` and `docx-comments`), the reported `changed` and `removed` ids are true,
  paragraph widths equal the projection's, each operation's text law holds; then undo of each step equals the
  previous state, redo the next, parts the operations never touch are byte-identical and paragraphs they never touched
  are equal and `canonical=?`. Not exercised: fields are generated only whole, drawings and tables' rows are not edited.
- **rd-save: `lang-docx.rkt`, `docx-document.rkt`, `commands.rkt` (all Track 1's), no change to Track 0's files.** The
  codec's save half is `docx-save` (`file-bytes` of the document's current edit state); recovery snapshots hold those
  bytes in the config folder and restore through `docx-load!`. Save is explicit only: nothing writes the file on its
  own, and `autosave-buffer!` leaves the original and its folder alone (tested). The refusals live in `save-buffer!`,
  not the codec (the save half also feeds recovery and must never refuse): it asks the document's `save-refusal`
  (set by `lang-docx.rkt` through the `docx-save-check` parameter) and, when there is one, says why and offers Save a
  Copy (`confirm-save-a-copy`, `choose-save-path` are parameters so tests answer without dialogs); the tab then
  continues on the copy, the original untouched. Reasons, in order: read-only with the tab's reason; Word's owner file
  beside the file now (also checked when the file opens, where it makes the tab read-only and names who has it, and
  that reason replaces "editing is not available yet" and stays once editing is on); the file's modify time (ns) and size
  differ from the stamp taken at load and refreshed after each save (`'after-save` hook). `docx-editing-enabled` is a
  parameter, off: **rd-view-edit flips its default.** The owner file is matched as `~$` plus the name, or the name
  without its first one or two characters (Word's rule is from memory; the design said "verify"); its user name is read
  from its length-prefixed first bytes. Tests: `tests/docx-save-test.rkt` (a test per refusal, Save a Copy, a save
  reopened equal to the model with other parts untouched, autosave and a restore through the load half).
- `docx-document%` now holds the edit state: `get-edit-state`, **`set-edit-state!` (the one door for operations; it
  marks the tab modified, so the Save command's `#:when`, which reads the tab, works)**, `edit-version`,
  `is-modified?`, `note-saved!`, `file-bytes`, `get-model` (the current model).

**For rd-view-edit (#448), in order:**
1. The document's projection is read once: `proj`, `lines`, `text`, `starts`, `by-id` in `docx-document%` are constants.
   Make them re-derivable per changed paragraph (`changes-changed`/`changes-removed` say which; ids that now exist and
   differ, ids that are gone, new ids after a split) and keep positions = storage indices.
2. The view's delegate refuses the text system's own edit and sends the matching operation through `set-edit-state!`
   (the spike's refuse-and-reproject), with marked text (IME) and dictation; `document<%>`'s `insert`, `delete`, `undo`,
   `redo`, `cut`, `paste` are still `(void)` and become core calls (`undo`/`redo` of the state).
3. Autosave is scheduled only from the `'text-changed` hook (recovery.rkt), which `set-edit-state!` does not run: run it
   (or agree a better hook with Track 0) so a crash loses at most one interval; tests call `autosave-buffer!` directly.
4. A restore from a backup builds a fresh edit state (version 0, an empty undo log): recovery.rkt marks the tab modified
   but the document's `is-modified?` is #f until the next edit; make the restored document modified.
5. Flip `docx-editing-enabled`. After Save a Copy from a tab that was read-only because of the original's owner file,
   `read-only-reason` still describes the old path: clear it for the copy when flipping the default; the banner's "Edit Anyway" for protected documents and the tracked-changes-only case
   (edit in track mode) wait for rd-track.
Then, as §8 lists: `rd-surface-edit`, `#449` (editing commands: toggles against `run-format`), `rd-track` (#497),
`rd-comments-edit` (#499, built 2026-12-10: replies, resolve, reopen, edit, delete; `add-comment` makes top-level comments only), `rd-footnotes`, `rd-tables`
(row and cell operations; ops edit body and cell paragraphs only, not headers, footnotes or comment text), and the
read-side rows still open from the earlier brief: `rd-protection-ui`, `rd-fields-ui`, `rd-scrub-ui`, `rd-stories-view`,
`rd-tabs-view`, `rd-page-estimate`, `rd-compare-ui`, and the Markup choices (All Markup is the only one).

**Requests to other owners** (not Track 1's files): `library/index.rkt` should index `.docx` through `docx-search-text`
(today it skips them); Track 3's panel `annotation-quote` reads only offset ranges (a provider `#:quote` would let a
suggestion read "Replace “…” with “…”"). Files outside Track 1's table touched earlier: ui/palette.rkt,
tests/lib-sidebar-test.rkt, tests/app-icon-test.rkt, .github/workflows/test.yml, tools/build-mac-app.rkt,
docs/DEVELOPMENT.md, rackmac/info.rkt. This session touched none of Track 0's or Track 3's files.

**Open decisions and checks for the owner:**
1. ~~Judgement calls in rd-ops~~ **confirmed by the owner on 2026-10-21 (#524), all four as built** (each is one rule
   in `ops.rkt`): the later paragraph's properties survive a join; an untracked deletion also removes text inside
   existing revisions; text typed inside someone else's insertion lands outside it, attributed to the person typing;
   a comment may be attached to a single point. No test changes. `rd-view-edit` (#448) can start.
2. Checks at the keyboard, in the real view (unverified): input methods, dictation, autocorrect and smart quotes;
   ⌘S/⌘W while the view has focus; a real click in and out; trackpad scrolling.
3. **Checks that need Word** (unverified; Word is not installed on the development Mac): Word opens our saved files, and
   a file after rd-ops edits, without a repair prompt; the schema order used for new children of `w:rPr` and `w:pPr`
   (`rpr-order`, `ppr-order` in ops.rkt, written from the ECMA-376 sequences from memory: check them against the
   schema); comments written by `add-comment` (a `w14:paraId` on each comment paragraph, an `annotationRef` run, no
   `CommentText` or `CommentReference` styles) show as threads; a run holding a field's structure is never extended
   with typed text; the owner-file name and layout; numbering matches Word's PDF; REF's `\n` and `\w`; toggle properties
   within `basedOn` chains.
4. Not checked yet: rd-view-read's goldens at 1× and 2×.

**Gotchas:**
- **`docx-lib.rkt` re-exports the whole core**, whose names (`insert-text`, `undo`, `redo`, `accept`, `reject`,
  `changes`) clash with the app's (`editor.rkt` exports `insert-text`): require it with `only-in` or `prefix-in`.
- **Compare `docx-body` (and `docx-comments`) after a save and a reload, not the `docx` struct**: its `pkg` and `body0`
  differ by design. Paragraph ids survive a reload only when the paragraph carries a `w14:paraId`; the reader numbers
  the rest `rdN` by reading order.
- **Resolving revisions leaves a last paragraph's mark** (revisions.rkt: with no paragraph after it, only the mark's
  revision is cleared), so a final newline can differ between a view's text and the resolved document's.
- **Autorelease pools.** Cocoa work runs atomically in an autorelease pool of its own (`cocoa` in docx-view.rkt), and
  what is kept is retained (racket/gui's `cocoa/README.txt:12-16`). Cocoa callbacks (`-a` methods) run atomically:
  do quick work only and `queue-callback` anything that runs hooks, commands or `#:when` thunks.
- **`define-objc-class` chains `dealloc` itself**: a `dealloc` method that also calls `super-tell dealloc` frees
  twice ("invalid memory reference" on the next yield).
- **`(/ 0 255.0)` is exact 0**, which `_double` refuses: `exact->inexact` colour components.
- **TextKit takes metrics from the storage's font**, not from `setGlyphs:…font:`: small caps put the smaller font on
  the lowercase letters in the storage and only swap glyphs in the delegate.
- **`delete-child` needs an active child**: `change-children` alone removes a view from the tab panel.
- **A hidden window's host panel starts at 0 × 0**: the scroll view's frame follows the panel's `on-size`.
- **Never `raco make` (or edit sources) while a suite runs**: tests load the half-built tree, and `raco test` loads
  a source newer than its .zo from source.
- **Stale compiled files**: run the second `raco make` line (the libraries) too, or `instantiate-linklet: mismatch`.
- **Small caps** are synthesized always, as Word does; **numbering labels** are drawn, never stored, so storage index
  = document position.
- **Merging main**: `git merge main` (the sync tool fetches origin and misses local merges), after checking no
  protected `.claude` path changed.

**The short answers.** (1) Yes, as a second kind of document beside notes: a pure-Racket core package that reads,
models and writes `.docx` (later `.odt`), and a native Cocoa text view in front of it. It is larger than the Markdown
library, and it can ship in stages; the first useful stage, compare, needs no editor at all. (2) No: Docling has no
tracked changes, no comment threads, no numbering definitions, no stable IDs and no DOCX writer. So `.docx` stays the
native format, the assistant reads a projection of our model, and it writes back only as tracked changes and
comments (§6).

**Standing rules honored.** No new dependency ([DEVELOPMENT.md](DEVELOPMENT.md)`:41`): the core uses `xml`,
`file/zip` and `file/unzip` from the base distribution; the view uses `ffi/unsafe/objc`, as `rackmac/spell-mac.rkt`
and the web-view spike already do; Pages is driven with `osascript` through `racket/system`. Only the fallback view
(§4.3) would add a dependency, and it says so. Fully cross-platform (owner, 2026-12-19), office vocabulary,
v0.x, tests with every issue. **Cross-platform gap:** the `NSTextView` view (§4.2) and driving Pages with `osascript`
are macOS-only; Windows and Linux need their own view (the `WKWebView`/ProseMirror fallback of §4.2, on each system's
web view, is the natural candidate) and their own converter (LibreOffice or pandoc).

## 0. Decision gate

The proposal splits into three gates the owner can take one at a time. Each gate needs the ones before it and none
after it.

| Gate | What it allows | What it reverses |
|---|---|---|
| **A. Read and compare** | Open a `.docx` read-only with its redline, comments and numbering visible; compare two versions into a **new** redline `.docx` or PDF (§1) | Only the icebox entry for #225 (the old re-plan, line 344). `DESIGN.md:589` and `:592` already describe both features, and `DESIGN.md:595` allows generated documents ("Generated documents are new files"). PRODUCT.md:83 is untouched: nothing is authored in an existing file. |
| **B. Edit the subset** | Edit and save a `.docx` in place, within the subset of §3 | `DESIGN.md:595` ("Rackmac never writes to a `.docx` you're editing") and, in part, the "Not a Word replacement" half of PRODUCT.md:83: still no page layout and no styles gallery |
| **C. Review in the file** | Tracked changes and comments authored in Rackmac, and the Assistant's edits and comments written into the file as revisions authored "Assistant" (§6) | The "tracked changes or comments" half of PRODUCT.md:83, `ASSISTANT-DESIGN.md:79-80` and `:131`. the old re-plan (line 98) stays true for Import Word Document…, which still makes a Markdown note. |

What does not change at any gate: notes are Markdown files and the notes experience is untouched; Word stays the
tool for page layout, section setup, editing styles and anything outside §3; nothing talks to Microsoft 365 through
an API (PRODUCT.md, "What it is not"). "The file is the truth" (`PRODUCT.md:65-66`) carries over, but "round-trips
byte for byte" cannot hold for a zip that is rewritten; §2.3 proposes the equivalent the owner is asked to accept.
Recording a gate in PRODUCT.md and DESIGN.md is the owner's (both files are the owner's under the foundations'
table of who owns which file); the old re-plan follows.

`DESIGN.md:595`'s reason for the rule is real and stays a requirement at gate B: Rackmac must not clobber a co-author.
A `.docx` is written only on an explicit Save, never by autosave (which writes recovery copies elsewhere); Save
refuses to overwrite a file that changed on disk since it was read (the #79 watcher) and offers Save a Copy instead;
a document with Word's owner file beside it (`~$…`, verify) opens read-only, through the shared read-only-with-a-reason
state, whose reasons already include "a `.docx` open in Word" (foundations item 7): `buffer%`'s `read-only-reason`
and `set-read-only!` in Track 0, not the older `file-note` local. Merging a co-author's concurrent
changes is out of scope.

**Restrictions a document carries, and overriding them** (`rackmac-docx/protection.rkt`, built). Word's Restrict
Editing (read only, comments only, tracked changes only, forms only), Mark as Final and "recommend read-only" are flags
in the file, not encryption, and Word itself lets them be stopped. Rackmac shows them in the banner and honours them by
default. The person can override them in one of two deliberate ways:
- **Edit anyway, keeping the restriction in the saved file.** This is a session decision and writes nothing. For
  "tracked changes only", Rackmac simply edits in track mode, as Word does.
- **Remove protection…** This is a separate command that rewrites `settings.xml` and the Mark as Final property. For
  "tracked changes only" it shows the override warning first. Sending back changes the other side cannot see can be
  taken as misleading them, so the action is recorded in the Activity log and a banner stays while it is in effect.

Three related cases:
- A password on a restriction is detected and reported; verifying it is later work.
- Word's own "track changes on" setting is ordinary: it turns track mode on when the file opens, and it can be turned
  off without any override.
- A digitally signed document is broken by any save, so its protection is never removed. A file encrypted with a
  password to open, like an old binary `.doc`, is refused at opening with a plain message.

**Recommendation:** run the two spikes of §7 first (about two weeks), decide gate A with their results, and decide
gates B and C with the read view in hand.

## 1. Redlining is two features with one model

Lawyers say "redline" for two different things:

- **Live tracked changes.** Edits are recorded as they are typed, with author and time, and the other side accepts or
  rejects them. Gate C.
- **Compare.** Two versions (ours and the one that came back) produce a redline. `DESIGN.md:592`: "Two versions
  produce a **redline**: output is a `.docx` with real tracked changes, or a PDF." Gate A.

In the file they are the same thing: `w:ins` and `w:del` around runs, `w:delText` for deleted text, `w:rPrChange` and
`w:pPrChange` for formatting, and insertions or deletions on paragraph marks. So the core has **one revisions model
with two producers**: the editor in track mode turns user operations into revisions (§3.3), and compare turns a diff
into revisions. Accept and reject are pure functions over the model and serve both.

Compare needs a reader, a diff and a writer; it needs no view and no editor, which is why it can ship first. The diff
aligns paragraphs by an LCS over their text (the same core as the pure diff module planned for `compare-view`,
The old re-plan (line 191)), then diffs aligned pairs word by word and compares run properties to find formatting-only changes.
Moved-text detection (`w:moveFrom`/`w:moveTo`, named in `DESIGN.md:592`) comes later; until then a move is a
deletion plus an insertion. The result is a new file whose revisions carry the shared `author-name` setting (foundations
item 6) and the compare time. The PDF form is the read view printed. If the view spike slips, compare can
still ship alone: it writes the redline and reveals it in Finder for Word to open.

## 2. Core and view

### 2.1 Two halves

The **core** is a pure-Racket package beside `rackmac-markdown`, called **`rackmac-docx`** (collection
`"rackmac-docx"`, `deps '("base")`, no `gui-lib`), for the reasons MARKDOWN-DESIGN §6.1 gives: other programs can use
it, and its tests run headless. It holds the document model, the OOXML reader and writer, the numbering engine,
revisions, comments, accept and reject, compare, and the projection for the assistant (§6). The ODF reader and writer
join it later (§5.2).

The **view** lives in the app (`rackmac/docx/`). It hosts a native text view, projects the model into it, and turns
user input into core operations (§4). Neither half knows the other's types. The view receives a projection
(paragraphs of attributed runs, with stable IDs) and sends operations: `insert-text`, `delete-range`,
`split-paragraph`, `join-paragraphs`, `set-run-property`, `set-paragraph-property`, `apply-style`, `set-list-level`,
`add-comment`, `accept`, `reject`. The core applies each one, writes revisions when track mode is on, and answers
with the paragraphs to re-project. Every operation is one undo step in the core's log. This is foundations item 1
for a `.docx`: the core model is the document's one owner, undo lives with it, and the view's text storage and the
file are derived from it and never edited on their own.

### 2.2 Model, reader and writer

The model is immutable `#:transparent` structs, as in `rackmac-markdown`:

- a **package**: the zip's parts by name, in their original order, with content types and relationships;
- a **body** of `paragraph`s and `table`s. A paragraph has a stable ID; its properties (`ppr`: style, alignment,
  indents, spacing, keep with next, page break before, numbering); its mark's revision; and inline content: `run`s
  (`rpr` plus text), `ins` and `del` wrappers (author, date, `w:id`), `rpr-change`, comment range starts and ends,
  footnote references, hyperlinks, breaks and `island`s (§2.4);
- `styles.xml`, `numbering.xml`, `comments.xml` with `commentsExtended.xml`, `footnotes.xml` and `settings.xml`
  parsed into their own structs. Every other part is kept as bytes.

Paragraph IDs are seeded from `w14:paraId` when the file has them and assigned otherwise. They never change while the
document is open, whatever is inserted or deleted; §6 depends on that.

The reader uses `read-zip-directory` and `unzip-entry` from `file/unzip`, and `read-xml` from `xml`. That reader does
no namespace processing, so `w:p`, `w14:paraId` and `mc:AlternateContent` stay symbols with their prefixes, which is
what a faithful writer wants. The writer uses `file/zip`'s `zip-entry` (Racket 9.2.0.5 and later), which takes
per-entry content and compression level and writes entries in the order given. Only parts the model changed are
serialized again. Every other part's bytes are written back unchanged; they are deflated again, so the compressed
stream may differ while the content is identical.

### 2.3 The round-trip requirement

A hard requirement, tested from the first issue: **open, then save with no edits, gives a canonically equal
`word/document.xml`, and every part the core did not change is byte-identical after unzipping.**

"Canonically equal" means: the same element tree with the same qualified names (prefixes as in the source); the same
attributes on each element, order ignored; identical text, with whitespace inside `w:t` and under
`xml:space="preserve"` kept exactly, and whitespace-only text between elements ignored; the same XML declaration,
`standalone="yes"` included; comments and processing instructions kept. The same test applies to each part the core
parses (`styles.xml`, `numbering.xml`, the comment parts, `footnotes.xml`) when nothing in it was edited.

The test is about our writer, not Word's. Word rewrites `w:rsid*` attributes and settings on its own saves, so a
file that Word saved and then we saved is compared with Word's copy, not with an older original. This is the `.docx`
form of `PRODUCT.md:66`'s byte-for-byte test (decision 5 in §10).

These checks, here, in §7.2 and in `rd-write`, run through the one shared lens-law test helper that Track 3 defines
for every format with a codec (load then save without an edit gives the file back; an edit, saved and loaded again,
reads back as made). `rackmac-docx/tests/roundtrip-test.rkt` is the `.docx` instance today and moves onto the helper
when it exists.

### 2.4 Islands

Anything the model does not understand is kept as an **island**: the original element, verbatim, in its place,
showing its text if it has any (a field's cached result, a content control's content) and a placeholder glyph
otherwise. The view draws it, the caret steps over it, a deletion removes it whole (as a `w:del` in track mode), and
the writer puts back exactly what was read. This is the idea behind `source-snip<%>`
([rackmac/doc-text.rkt](../rackmac/doc-text.rkt)`:17`): an object that stands for source it does not interpret, so
positions and saving stay right. Islands make "preserve-only" in §3 cheap. Preserving is the default for everything,
and a feature moves from island to model only when it becomes editable.

**Nothing is hidden silently** (built: `objects.rkt`, `content.rkt`, `report.rkt`). Every run item, inline element
and block the projection cannot show as text is classified, labelled and given one of three statuses:
- `read-only`: shown, not editable (a picture, a content control's text).
- `placeholder`: a labelled placeholder stands in and the content is not shown (a chart, a text box, an OLE object
  named by its program, an equation, a check-box form field).
- `not-shown`: nothing appears (imported altChunk content).

An element the classifier does not know becomes an "Unsupported item" placeholder that names the element; it is
never dropped. The content report lists every such item with where it is and a snippet of its text, so a text box's
"DRAFT — Privileged" is readable from the list. It also lists hidden text, headers and footers (shown read-only),
unusual page layout, revisions the core cannot resolve, the document's restrictions and its stale fields.

The view opens with a banner whenever the report has anything a reader does not see as editable text (placeholder,
not shown, hidden, restricted or stale): "4 things in this document need your attention", with Show Details and Open
in Word. Every item is kept unchanged when saved. `racket rackmac-docx/report.rkt file.docx` prints the same report
from the command line today.

## 3. The legal subset

### 3.1 What is in

This is what contracts, briefs, opinions and memos use. **Editable** means shown, edited and written.
**Preserve-only** means shown well enough to read and kept exactly in the file, but not editable. **Out** means a
placeholder in the view, with the element kept in the file as an island.

| Feature | OOXML | Status |
|---|---|---|
| Bold, italic | `w:b`, `w:i` | editable |
| Underline, single and double | `w:u w:val="single"` / `"double"` (other underline styles preserve-only) | editable |
| Strikethrough | `w:strike` (`w:dstrike` preserve-only) | editable |
| Small caps, all caps | `w:smallCaps`, `w:caps` | editable |
| Superscript, subscript | `w:vertAlign` | editable |
| Highlight | `w:highlight` | editable |
| The document's own styles | `w:pStyle`, `w:rStyle` against `styles.xml`; applying them only, `styles.xml` itself is not edited | editable |
| Alignment, including justify | `w:jc` `left` / `center` / `right` / `both` | editable |
| Indents: left, right, first line, hanging | `w:ind` | editable |
| Line spacing per paragraph | `w:spacing w:line w:lineRule` | editable |
| Space before and after | `w:spacing w:before w:after` | editable |
| Keep with next | `w:keepNext` | editable |
| Page break before | `w:pageBreakBefore` | editable |
| Bullets and multilevel numbering (Article I / Section 1.01 / (a) / (i)) | `w:numPr` against `numbering.xml` (§3.2) | editable |
| Tab stops and leaders (signature lines, captions) | `w:tabs`, merged across style layers (built) | editable |
| Font, size and colour, including theme fonts and colours | `w:rFonts`, `w:sz`, `w:color`, through the theme (built) | editable |
| Paragraph borders and shading, run shading | `w:pBdr`, `w:shd` (built) | shown; editing later |
| Endnotes | `w:endnoteReference`, `endnotes.xml`, like footnotes (projected, built) | editable |
| Footnotes | `w:footnoteReference`, `footnotes.xml` | editable |
| Simple tables | `w:tbl` without merged or nested cells: text, rows, columns. Merged cells (`w:gridSpan`, `w:vMerge`) are projected and shown (built); in such tables cell text is editable and the structure preserve-only | editable |
| Page breaks | `w:br w:type="page"` | editable |
| Links | `w:hyperlink` with a relationship or an anchor | editable |
| Tracked insertions, deletions and formatting changes | `w:ins`, `w:del` with `w:delText`, `w:rPrChange`, `w:pPrChange`, paragraph-mark revisions | shown at gate A, editable at gate C |
| Comments with replies and resolved state | `comments.xml` plus `commentsExtended.xml` (`w15:commentEx`, `w15:paraIdParent`, `w15:done`). Newer Word versions also write `commentsIds.xml` and `commentsExtensible.xml`, which are kept consistent (verify in the core spike) | shown at gate A, editable at gate C |
| Accept and reject: one, all, by author | model functions (§3.3) | gate C |
| Compare | §1 | gate A |
| Headers and footers | `header*.xml`, `footer*.xml`: projected per section as read-only stories (built); editing their text is planned | preserve-only, to become editable |
| Sections, page size, margins | `w:sectPr` | preserve-only |
| Fields and cross-references | `w:fldSimple`, `w:fldChar` and `w:instrText`; the stored result is shown, every field is checked, and stale cross-references and SEQ numbers are updated where unambiguous (built, §3.4) | shown, checked, updated where safe |
| Table of contents | a field or content control; the stored result is shown and reported as Word's to rebuild | preserve-only |
| Content controls | `w:sdt` | preserve-only |
| Images | inline `w:drawing`: shown, not resized | preserve-only |
| Moves | `w:moveFrom`, `w:moveTo`: shown as moved text; accepted and rejected like deletions and insertions, range markers removed (built) | editable at gate C, accepted and rejected now |
| Text boxes, shapes, equations, charts, SmartArt, embedded objects, legacy form fields, columns | | out |
| `.doc` (binary), `.docm` (macros), encrypted or rights-managed files, Strict OOXML | | out: refused with a plain message |

### 3.2 Numbering is the hardest part

A lawyer's outline is numbering, and numbering is where other implementations disagree with Word. A paragraph's label
comes from `w:numPr` (`w:numId`, `w:ilvl`), directly or through its style: a `w:pStyle` whose style carries a
`w:numPr`, and abstract definitions tied to styles by `w:numStyleLink` and `w:styleLink`. A `w:numId` names a
`w:num`, which points at a `w:abstractNum` and may override levels (`w:lvlOverride`, `w:startOverride`). Each
`w:lvl` has:

- a start value and a format (`upperRoman`, `decimal`, `decimalZero`, `lowerLetter`, `lowerRoman`, …);
- a template (`w:lvlText`, such as `Section %1.%2`);
- restart rules (`w:lvlRestart`);
- `w:isLgl`, which shows every level in Arabic numerals (how "Section 1.01" can follow "Article I");
- the label's justification, the tab or space after it, and its own indents.

The engine computes every label in one pass over the body and the view draws labels as uneditable text before the
paragraph. Some cases cannot be settled by reading the specification: which counters continue across two `w:num`
instances of one abstract definition, how a restart interacts with overrides, and what a tracked deletion of a
numbered paragraph does to the count. So the engine is tested against an oracle, Word's own PDF of each test document
(§7.2). One rule protects the reader: when the engine meets a numbering feature it does not model, the paragraph shows
a visible "?" label and the status bar says why. It never guesses a number. Editing (indent, outdent, restart at 1,
continue) changes `w:ilvl` and, for a restart, adds a `w:num` with a `w:startOverride`; the core spike checks that
Word writes restarts the same way.

### 3.3 Track-change rules

In track mode every operation becomes a revision with the person's name and the time. The rules follow Word's
behavior, so a counterparty sees what they expect:

1. **Typing** wraps the new runs in `w:ins`. Consecutive typing by one author extends the same `w:ins`.
2. **Deleting original text** wraps it in `w:del` and turns its `w:t` into `w:delText`. The text stays visible,
   struck through.
3. **Deleting your own insertion** removes the text outright. No revision is left, as if it had never been typed.
4. **Deleting someone else's insertion** nests a `w:del` (yours) inside their `w:ins`. Rejecting your deletion
   restores their insertion; rejecting their insertion removes the text whatever you did.
5. **Enter** inserts a paragraph mark, recorded as a `w:ins` in the mark's run properties (`w:pPr/w:rPr/w:ins`).
   **Joining two paragraphs** (Backspace at the start, Delete at the end) deletes a mark, recorded as
   `w:pPr/w:rPr/w:del`; the two paragraphs stay separate in the file until the deletion is accepted.
6. **Formatting** writes `w:rPrChange` holding the previous run properties. Paragraph properties (alignment, indents,
   spacing, style, numbering) write `w:pPrChange`.
7. **Deleted text cannot be edited.** The caret steps over it, and typing at its edge inserts beside it.
8. **Accept and reject.** Accepting an insertion unwraps it, accepting a deletion removes the content, and accepting a
   format change drops the old properties. Rejecting does the opposite (a rejected deletion's `w:delText` becomes
   `w:t` again). Accepting a deleted paragraph mark merges the two paragraphs; which properties the merged paragraph
   keeps is checked against Word on the corpus.

With track mode off, operations edit the text directly and existing revisions are left alone. An untracked edit
inside someone's revision splits it; how Word attributes such an edit is checked on the corpus.

### 3.4 Fields: checked, and updated only where it cannot be wrong

A renumbered contract whose "Section 2.01" references were not updated says something it does not mean. Word stores
each field's last result, and `rackmac-docx/fields.rkt` (built) checks every one. Each field gets one of these
statuses:
- **current:** the stored result is still right.
- **stale:** a REF to a renumbered paragraph or to bookmarked text that changed, or an out-of-order SEQ number.
- **missing-target:** the field refers to a bookmark that is gone.
- **page-dependent:** PAGE, NUMPAGES, PAGEREF. Rackmac does not paginate, and Word updates these when it prints.
- **word-updates:** TOC, TOA, INDEX, which Word rebuilds.
- **not-checked:** anything else.

Following the numbering engine's rule, nothing is guessed. A numbered cross-reference counts as stale only when its
stored text is recognisably a label of the target's numbering level: the whole label ("Section 1.01") or its number
alone ("1.01"). `update-fields` changes only stale REF and SEQ results of that kind, each into the same form it had,
optionally as tracked changes. It touches only fields whose begin, separator and end sit in runs of their own at the
top level of one paragraph, with no tracked change in the result. Every other stale field is listed in the banner
for the person to fix or to update in Word. Still to verify against Word: what `\n` and `\w` produce, which are left
not-checked meanwhile.

### 3.5 Before sending

`rackmac-docx/scrub.rkt` (built, #440) makes the copy that goes to somebody else, and File > Prepare to Send opens it. The document itself is never changed.
- **Tracked changes and comments** are what the person chooses: the finished text without either, the tracked changes, or both. There is no choice made
  beforehand, because accepting changes the text. Whoever wants the changes rejected does that first.
- **What only concerns the writers always goes:** their names (what stays says "Author"), when changes and comments were made, the author, company and like properties, editing-session
  identifiers (rsids), the path of the template, the source of a mail merge, a digital signature, and parts that nothing in the file uses.
- **What stays and may matter is said, not removed:** hidden text, the title and subject, other programs' properties (a firm's document-management ID lives
  there) and data, files inside the document, photos that say where they were taken, links to files on a computer.

## 4. The view

### 4.1 Why not `text%`

`buffer%` is a `text%` ([rackmac/buffer.rkt](../rackmac/buffer.rkt)`:30`) and the notes view works well inside it.
But three of the subset's basics are out of its reach. Read in Racket 9.3's `gui-lib` and `snip-lib`:

- **No justify.** `set-paragraph-alignment` accepts `left`, `center` and `right` only
  (`gui-lib/mred/private/wxme/text.rkt:5897`). Legal documents are usually justified.
- **Line spacing is per editor.** `set-line-spacing` sets one value for the whole editor (`text.rkt:2692`,
  initialized at `:370`; `rackmac/buffer.rkt:59` sets it once per buffer). A paragraph's own state is only
  `left-margin-first`, `left-margin`, `right-margin` and `alignment` (`gui-lib/mred/private/wxme/mline.rkt:174`), so
  there is no per-paragraph line spacing and no space before or after.
- **No strikethrough, double underline or small caps.** The fields of `style-delta%`
  (`snip-lib/racket/snip/private/style.rkt:148-171`) have a boolean `underlined-on` and nothing for strikethrough,
  underline style or caps. Its `alignment` is vertical placement, not super- or subscript. The notes view already
  lives with this: strikethrough is markup only ([rackmac/md-style.rkt](../rackmac/md-style.rkt)`:62`).

Each gap could be worked around, with snips that draw their own runs or a fork of `wxme`. But a redline is mostly
colored strikethrough and underline, so the workaround would be the whole renderer.

### 4.2 The lean: `NSTextView` in a `panel%`

Cocoa's text system has all of it: `NSTextAlignmentJustified`; `NSParagraphStyle` with a line-height multiple,
spacing before and after, and head, tail and first-line indents; strikethrough and underline styles with their own
colors, double underline included; small caps through font features; superscript and baseline offset; `NSTextTable`
blocks. It also brings what a Mac user expects: input methods, dictation, the system spell checker (the one
`rackmac/spell-mac.rkt` already uses), VoiceOver and printing to PDF.

It is hosted the way the old spike `webview-embed.md` hosted `WKWebView` (spike #422, GO):
the view is a subview of a `panel%`'s client handle (a `RacketPanelView`) with autoresizing mask 18; everything
already runs on the main thread; every delegate callback takes `#:async-apply`; and the pane releases the view
explicitly on close, because hiding frees nothing.

Its costs are real, and they are why the spike comes first:

1. **`document<%>`.** Commands, keymaps, toolbars, the status bar, the find row and context menus all assume the
   current document is a `text%`: `current-buffer` appears 107 times in 26 files of `rackmac/` (counted on
   2026-10-17). A `.docx` tab needs the `document<%>` interface of foundations item 3: selection, insert, delete,
   undo, find, copy, select all, word count, print, modified state, save, focus. It is the interface behind the old re-plan
   §6's `current-document` (the old re-plan, line 223). `buffer%` implements it first, by delegating to itself, and
   `docx-document%` implements it over the core. Commands that apply to both are ported to it; the rest say they do
   not apply through their existing `#:when` thunks. This is the largest change outside the core and it touches the
   app's busiest files, so it is split by area (§8).
2. **The Racket model is the truth, and `NSTextStorage` is a projection.** The view's delegate answers
   `textView:shouldChangeTextInRange:replacementString:` (and its plural form for multiple selections) with NO,
   sends the edit to the core as an operation, and re-projects the paragraphs the core reports. This is required, not
   a preference. In track mode a deletion must not delete: the text has to become struck-through text with an author.
   Letting the text system edit and diffing afterwards would lose what the person did. `NSTextView`'s own undo is
   off (`setAllowsUndo:` NO) and ⌘Z goes to the core's log, one step per action.
3. **Input methods are the main risk.** While an input method composes (marked text, through `NSTextInputClient`'s
   `setMarkedText:selectedRange:replacementRange:`), the text system edits the storage provisionally. Refusing those
   edits breaks Japanese, Chinese and Korean input, the accent popup and dictation. The plan: marked text lives in the
   storage unmodelled, and only the commit (`insertText:replacementRange:`, `unmarkText`) becomes one core insert.
   Autocorrect, smart quotes and text replacement take the same path. The spike checks each one, and the live checks
   need the owner at the keyboard.
4. **Keys while the native view has focus.** racket/gui's keymaps do not see keystrokes that the `NSTextView` takes
   as first responder. Menu shortcuts go through the menu bar, but whether ⌘S and ⌘W reach racket/gui's menus while
   a foreign view has focus is still open: the web-view spike left it as a live check (its item 6), and this spike
   checks it too.
5. **Tables.** `NSTextTable` belongs to TextKit 1, so the view builds its TextKit 1 stack explicitly (storage, layout
   manager, container), as the spike does, rather than relying on a fallback. Editing inside a cell, Tab between
   cells and adding rows are done by the core, not by the text system.

**Spike result (`rd-spike-view`, 2026-10-17, macOS 27.0.1): GO, with conditions.** The old spike `docx-view.md` has
the numbers. All ten checks pass on the automated side, and real input methods plus menu shortcuts while the view has
focus are left for a live check. Three findings bind the production view:
- every stretch of Cocoa calls runs atomically in its own autorelease pool, which is racket/gui's own rule and the
  cause of the spike's two crashes;
- command keys that no menu takes arrive in the view's `keyDown:`;
- small caps need synthesizing for fonts that lack the feature, Times New Roman among them.

### 4.3 The fallback: `WKWebView` with ProseMirror

If the `NSTextView` spike fails, the fallback is a `WKWebView` pane (the hosting is proven by spike #422) running
ProseMirror, an editor toolkit with a schema-defined document model in which revisions and comments can be modelled.
It is not native: WebKit's text, selection and menus sit inside an office-looking window. It adds a vendored
JavaScript dependency the owner must approve (`DEVELOPMENT.md:41`). And the model then lives on both sides of a
message channel. The Racket core and every rule in this document stay the same; only the projection changes. The
owner decides this only if the spike says FAIL (§10).

### 4.4 UI that needs designing whichever view wins

- **Comments**: the one native annotation panel on the right that every kind of document shares (foundations item
  6, built by Track 3), showing threads, replies, author and time, with Resolve. A `.docx` stores what the panel
  shows in `comments.xml` and `commentsExtended.xml`; the commented range is highlighted in the text, and selection
  stays in sync both ways. Word's margin balloons are not needed for v0.x.
- **Footnotes**: the reference mark in the text, and the note's text in an editable pane below the document, as in
  Word's Draft view.
- **Revisions**: one color per author; toolbar and Edit menu items named as Word names them (Track Changes, Next
  Change, Previous Change, Accept, Reject, Accept All, Reject All); and a markup choice (All Markup, Simple Markup, No
  Markup, Original). The group must not be called "Review": that word already names the read-only toggle for code
  (UI-DESIGN.md, deleted 2026-12-21; now PRODUCT.md, "Code documents").
- **Formatting**: a Format group for `.docx` registered with `add-toolbar-item! #:mode` like the Markdown group, with
  a Styles popup listing the document's own styles.

docs/PRODUCT.md, "The interface" gets a section for these once gate A is taken.

## 5. Formats

### 5.1 `.docx` first

Every colleague sends `.docx`, and Word for the web, Pages and LibreOffice all read and write it. The target is
Transitional OOXML (ISO/IEC 29500), which is what Word writes.

### 5.2 `.odt` second

The same model, with a second reader and writer in the core. Two differences matter.

**Tracked changes are out of line.** ODF keeps them in a `text:tracked-changes` element made of
`text:changed-region`s. A deletion's text lives there, inside `text:deletion`, and only a `text:change` point is left
in the body; insertions and format changes are ranges between `text:change-start` and `text:change-end`. So the
reader moves deleted text into inline `del` nodes and the writer moves it back out.

**Packaging.** The `mimetype` entry must come first, stored uncompressed, with no extra field. Racket 9.3's public
`file/zip` API can do this. A `zip-entry` with level 0 is stored (`compression-method`, `collects/file/zip.rkt:177`),
entries are written in the order given, and the local header's extra-field length is always 0 (`zip.rkt:266`). One
trap: writing to a non-seekable port makes `zip->output` set bit 3 and put the sizes in a data descriptor after the
data (`zip.rkt:246`, `:272`), so the writer always writes to a file path.

Comments are `office:annotation`. How replies and resolved state are stored (LibreOffice extensions) is checked when
the phase starts.

### 5.3 `.pages`: import only

Pages has no public specification, and Apple changes its private format between versions, so Rackmac never writes
`.pages`. When Pages is installed, importing asks Pages to export a Word copy. Pages 14.4's scripting dictionary has
`export <document> to <file> as Microsoft Word` (the `export format` enumerator `Microsoft Word`,
`com.apple.iWork.Pages.exportWord`; read with `sdef` on 2026-10-17), driven with `osascript` through `racket/system`.
Four consequences to design for:

- Pages opens the document in its own window while it exports. Whether that window can stay hidden is a check.
- The first run brings up macOS's Automation permission prompt for Rackmac controlling Pages.
- Whether tracked changes and comments survive Pages' Word export is unverified.
- The result is a new `.docx` beside the original, which then opens like any other.

Without Pages, the command explains how to export from Pages or iCloud.

## 6. AI collaboration, and why not Docling

### 6.1 What Docling is

IBM's Docling converts documents (PDF, DOCX, HTML, images) into a `DoclingDocument`, a JSON tree built for retrieval
and for feeding models, and it does that well. As a native editing format for legal documents it falls short
everywhere §3 depends on. Findings from the source of docling-core 2.101.1 and docling 2.140.0, read by an earlier
session on 2026-10-17:

- **Comments** are `TextItem`s in the `NOTES` content layer, attached to their target by a `FineRef`, with author and
  time stored as a prefix of the text. There are no threads, no replies and no resolved state.
- **No tracked changes.** The Word reader keeps inserted text and drops `w:delText`, so a document with pending
  changes reads as if every change had been accepted, with no sign that anything was proposed. For a contract under
  negotiation, that is the most dangerous possible reading.
- **Formatting** is limited to bold, italic, underline, strikethrough, subscript and superscript. There are no
  paragraph properties (alignment, indents, spacing), no styles and no numbering definitions. `ListItem.marker` is the
  literal label ("1.01"), so renumbering is impossible.
- **No stable IDs.** `self_ref` is a positional JSON pointer (`#/texts/12`) that is renumbered after a deletion, so an
  edit addressed by it can land on the wrong paragraph.
- **No DOCX serializer.** It cannot write the document back.

### 6.2 The design: `.docx` native, a projection for the assistant

`.docx` stays the native format: it is what the other side's Word opens, and it carries revisions and comments. The
assistant ([ASSISTANT-DESIGN.md](ASSISTANT-DESIGN.md)) reads a **projection** of our model, produced in Racket by
`rackmac-docx`, with no Python and no Docling dependency. The projection contains:

- the text in reading order, with numbering labels computed and style names given;
- pending revisions shown explicitly with their author, never silently accepted;
- comment threads with their state;
- our stable ID on every paragraph (§2.2), never a position.

An illustration of the Markdown form (the syntax is decided with `rd-assistant`):

```
[p:41] Section 1.01 "Affiliate" means any entity {--a person--}[del: J. Roe] {++that controls++}[ins: J. Roe]…
[c:7 on p:41, open] J. Roe: Narrower than the term sheet. ↳ A. Doe: Agreed, fix in the next turn.
```

The projection can also take Docling's JSON shape or DocLang. That choice is decision 7 in §10. The recommendation is
Markdown with IDs first, because it is the cheapest for the model to read and for us to test; Docling-shaped JSON can
be added if an outside tool needs it.
A separate proposal, [DOCLING-MODE-DESIGN.md](DOCLING-MODE-DESIGN.md), opens and edits Docling files themselves as a Language, using only what Docling can express.

The assistant writes back **only** through `propose_edit` and `add_comment` (`ASSISTANT-DESIGN.md:129`, `:131`). In a
`.docx` these become real tracked changes and comments authored "Assistant", with the time. They are always tracked,
even when the person's own track mode is off, so every machine edit shows in the redline and in Word, and accepting or
rejecting is the same gesture for a colleague's change and the model's. For `.docx` documents, `propose_edit`'s range
is the shared anchor of foundations item 4, `(anchor document version locator)`, whose locator in a model-owned
document is `(block-id . offset)`, the block id being the paragraph's stable ID (§2.2); an anchor whose version no
longer matches is stale. One undo step per proposal stays as `as-tools-edit` specifies (`ASSISTANT-DESIGN.md:449`),
and comments and suggestions are the shared annotation model (item 6). For Markdown notes nothing changes: comments stay in the panel
and in Save Review as Note (`ASSISTANT-DESIGN.md:79-80`).

## 7. Spikes

Both follow the convention of the old spike `webview-embed.md`: a script and a write-up; one `PASS` or `FAIL` line per
check; exit 0 only when every check passes; nothing judged by looking (values are read back from the text storage,
the layout manager, `firstResponder`, `-dealloc` counters and the parsed files); the no-front process global;
watchdogs; and a GO or NO-GO verdict with its conditions. Checks that need a person are listed separately and done
with the owner.

### 7.1 `rd-spike-view`: `NSTextView` in a `panel%`

The old spike `docx-view.rkt`, on macOS 26, Apple Silicon, Racket 9.3:

1. **Hosting and focus.** An `NSScrollView` holding an `NSTextView`, in a `panel%`'s client handle beside an
   `editor-canvas%`. The frame follows window and split resizes, and focus moves in and back
   (`makeFirstResponder:`, `(send canvas focus)`). Live: a real click in and out, and ⌘S and ⌘W reaching racket/gui's
   menus while the text view has focus.
2. **Justify with mixed line spacing.** Three paragraphs: justified single-spaced, justified double-spaced, and left
   at 1.5 lines with 12 pt before and 6 pt after. Every line fragment of the justified paragraphs except the last
   ends at the container width (within 0.5 pt), and fragment heights and paragraph gaps match the styles.
3. **Colored strikethrough and double underline.** The attributes read back from the storage, and pixels from
   `cacheDisplayInRect:toBitmapImageRep:` show a red strike line and two underline lines.
4. **Small caps.** Through the font feature, the glyphs differ from both lowercase and capitals. What happens with a
   font that lacks small caps is recorded.
5. **A 3×3 editable table.** Built from `NSTextTable` blocks. Typing in the middle cell lands in that cell's paragraph
   in the model, Tab moves to the next cell, and a row added by the core is projected again.
6. **Track-mode interception.** The delegate refuses every change and forwards it. Typing "abc" yields one `w:ins` of
   three characters in the model. Delete over original text yields a `w:del`; the storage shows it struck through and
   its length is unchanged.
7. **⌘Z as one step.** After typing a word, after a paste, and after a tracked deletion, one ⌘Z restores the previous
   model and storage.
8. **IME and dictation.** Marked text set programmatically through `NSTextInputClient` commits as one core insert,
   and nothing is modelled before the commit. Live with the owner: Japanese input, the accent popup, dictation,
   autocorrect and smart quotes.
9. **Latency on 200 pages.** A generated 200-page document (about 100,000 words, numbered, with 500 revisions and 100
   comments): open and first projection under 2 s; a keystroke, from the delegate call to the updated storage, under
   16 ms; scrolling from end to end without a stall. The numbers are recorded.
10. **Release on close.** A subclass that counts `-dealloc` sees every view freed over 20 open-and-close cycles, and
    neither RSS nor the Racket heap trends upward.

### 7.2 `rd-spike-core`: the core on real files

The old spike `docx-core.rkt`, which takes a corpus folder as an argument:

1. **Round trip of a corpus.** Two corpora. A public one is committed with the tests: documents made by Word, Word
   for the web, Pages, LibreOffice, Google Docs and pandoc, plus public court and agency filings. The owner's own
   documents are read from a local folder and are never committed or uploaded, since they are client-confidential.
   Open, then save without edits: `document.xml` is canonically equal (§2.3), every other part is byte-identical, and
   the part list, order and content types are unchanged. The check runs through the shared lens-law test helper
   (§2.3).
2. **The `xml` reader on a 10 MB `document.xml`.** Time and peak memory for `read-xml` and for writing back, recorded
   against a target of under 1 s each. Whitespace in `w:t` and under `xml:space="preserve"` survives; prefixes
   (`w:`, `w14:`, `w15:`, `mc:`) and `mc:AlternateContent` survive; character references and non-ASCII text survive;
   the written file reads back equal.
3. **Numbering against an oracle.** Test documents covering a legal outline with `isLgl` and `decimalZero`, restarts
   after a heading, `startOverride`, two `w:num` on one abstract definition, style-linked numbering, numbering inside
   tables and tracked deletions of numbered paragraphs, each exported to PDF by Word. The labels extracted from the
   PDF (PDFKit's text through `ffi/unsafe/objc`, no new dependency) equal the engine's labels for every paragraph.
4. **Word opens our files without a repair prompt.** Two sets of files: every corpus file saved unedited, and files
   with each operation of §3.3 applied (tracked insertion, deletion, nested deletion, paragraph-mark revisions, format
   change, comment, reply, resolve). They open in Word with no "unreadable content" prompt, and the revisions and
   comments appear as authored.

**Precondition:** Word is not installed on the development Mac (checked 2026-10-17). Checks 3 and 4 therefore run on
the owner's machine with desktop Word, or through Word for the web, by hand, with the results recorded in the
spike's write-up.

## 8. Phases, issues and size

Epic **E23 Rich documents** (the number is free; the release slot is decision 8). Sizes as in the old re-plan: `S` under half a
day, `M` one to two days, `L` three to five.

**This is larger than the Markdown library.** MARKDOWN-DESIGN §6.3 put that library at about three weeks. The rows
below add up to roughly **10 to 17 weeks** for one maintainer, and several `L` rows sit at the top of `L` and would be
split when filed. Gate A alone (phases 0 to 2) is about 6 to 10 weeks. The phases are ordered so that each one ends in
something a lawyer can use, and so that the work can stop cheaply at any gate.

**Order** (the foundations' own): the `rackmac-docx/` core goes ahead in parallel and touches no app file until
`rd-surface`. Track 0's codec (built by Track 2's session) comes before `rd-open` and `rd-save`; Track 3's panel API
comes before `rd-surface` and `rd-comments-pane`; the `.docx` editing view comes last, on `document<%>` and the shared
panel. At `rd-surface` Track 1 owns `commands.rkt`, `frame.rkt` and `current-document` in `editor.rkt`; it never edits
`buffer.rkt`, `mode.rkt`, `fileio.rkt`, `recovery.rkt` or `doc-text.rkt` (Track 0), `command.rkt`, `settings.rkt`,
`store.rkt`, `ui/settings-dialog.rkt` or Activity (Track 3), or `DESIGN.md` (the owner).

**As built** (2026-10-17, branch `claude/lucid-torvalds-848f21`, 61 tests in `raco test rackmac-docx`):
`rd-pkg`, `rd-read` and `rd-write` in `00f52a9` (the round trip on a public corpus generated by pandoc and macOS
`textutil`, with pandoc as an independent reader; `RACKMAC_DOCX_CORPUS` runs it on a local folder); `rd-revisions` in
`550f774`; `rd-diff` and `rd-compare` in `adbc37c`, with a command line (`racket rackmac-docx/compare.rkt original
revised redline`); `rd-numbering` and `rd-comments` (reading) in `4fc9304`. Compare decides paragraph marks per view:
a mark survives Accept All when its paragraph is kept or inserted and Reject All when kept or deleted, the last
survival of each view's segment moves onto the segment's last paragraph, and a mark surviving neither view is a join;
500 random document pairs check that Accept All gives the revised document and Reject All the original. Not yet
checked: Word opening our files and the numbering oracle (§7.2, checks 3 and 4), since Word is not installed on the
development Mac. `rd-spike-view` is done: GO with conditions (§4.2, the old spike `docx-view.md`). Effective
formatting for the read view (`styles.rkt`: defaults, paragraph and character style chains, numbering indents and
direct formatting, with the toggle rule of ECMA-376 §17.7.3) is built, and §7.2's check 2 is measured
(`rackmac-docx/tests/bench.rkt`). For a generated 10 MB `document.xml` of 17,000 paragraphs with revisions:
- opening the model takes about 1.5 s, about half of it the `xml` reader;
- writing it back takes 0.66 s, and the round trip stays exact;
- Accept All takes 14 ms, numbering 85 ms, and resolving every run's formatting 59 ms.

The model now also keeps paragraph IDs unique when a file repeats a `w14:paraId`.

The read view's projection is built too (`projection.rkt`). It is plain data the Cocoa view and the panel provider
only translate:
- each paragraph's text as All Markup shows it, with every non-text run item one character and field codes hidden;
- spans of resolved formatting and revision status, and the numbering label, which is drawn rather than stored as
  text;
- comment anchors as `(block-id . offset)` pairs;
- tracked changes grouped into the shared panel's suggestions, each with what it reads as once accepted.

Dropping the deleted spans of any corpus paragraph gives exactly the model's accepted text. Track 0's bytes codec (`900c303`, on top of `684262e`) is on main since `28d2e4b`, with Track 3's panel API and
Comments panel since `de558ad`; this branch merged main at `09e798a`:
- `define-mode #:codec (codec load save)`, where the load half takes the file's bytes and the save half returns them;
- `#:sniff` on the first 4,096 bytes, before decoding, so a claimed zip is never locked as binary;
- recovery that stores the save half's bytes and restores through the load half.

One ordering rule comes with it: a `#lang` first line still beats a Language that claims the file by `#:files`.
`rd-open` and `rd-save` build on it. `rd-view-read` can start now. The .docx annotation provider waits for Track 3's
`de853d1` (dates that may be missing, reply IDs, `#:ids-at-selection`, `detail` and `outcome`) to reach main.

**Phase 0, spikes, before any gate** (about 1.5 to 2 weeks):

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `rd-spike-view` | §7.1 | L | the 10 checks PASS, or NO-GO with reasons; write-up in the old spikes folder with a verdict | — |
| `rd-spike-core` | §7.2 | L | the 4 checks PASS on the public corpus and on the owner's local corpus; numbers recorded | — |

**Phase 1, read view (gate A):** redline and comments visible (about 3.5 to 6 weeks).

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `rd-pkg` | `rackmac-docx/` sibling package: `info.rkt` (`deps '("base")`), `main.rkt` with contracts, model structs, corpus layout; the app depends on it | S | installs without `gui-lib`; `raco test rackmac-docx` runs; CI installs it | `rd-spike-core` |
| `rd-read` | OOXML reader: package, relationships, content types, `document.xml`, `styles.xml`, `settings.xml`, footnotes; islands for the rest; stable paragraph IDs | L | every corpus file loads without an exception; unknown elements become islands; IDs survive random edits | `rd-pkg` |
| `rd-write` | Writer and the round-trip test of §2.3 | M | canonical equality on the corpus; untouched parts byte-identical; Word check §7.2.4 recorded | `rd-read` |
| `rd-numbering` | Numbering engine (§3.2), with the "?" label for anything unmodelled | L | labels equal Word's PDF on the oracle set and on the corpus | `rd-read` |
| `rd-revisions` | Revisions model: every revision kind read; accept and reject (one, all, by author) as pure functions | M | accept-all and reject-all equal Word's own accepted and rejected copies of corpus files | `rd-read` |
| `rd-comments` | Comments: `comments.xml` and `commentsExtended.xml` (the newer parts kept consistent): threads, replies, resolved | M | threads and resolved state equal what Word shows on corpus files | `rd-read` |
| `rd-surface` | `document<%>` (§4.2, cost 1; foundations item 3), the interface behind the old re-plan §6's `current-document` (the old re-plan, line 223); `buffer%` implements it; File commands, find, copy, select all, word count, print and close ported; commands that need a `text%` say so with `#:when`. Selection, copy, find and insert do not assume offset ranges: Track 4's tables are a second implementer that is not a `text%`, with cell-range selections, and `frame.rkt` must show a view that is not an `editor-canvas%` | L | every existing test passes; for a document that is not a `text%` the palette lists only commands that apply; tests through a stub document | Track 3's panel API, Track 0's codec |
| `rd-view-read` | Read-only `.docx` pane: `NSTextView` hosting from the spike, projection of the subset, numbering labels, islands, revisions colored by author, markup choices | L | goldens of a sample document at 1× and 2×; release on close tested; the 200-page fixture opens under 2 s | `rd-spike-view`, `rd-numbering`, `rd-revisions`, `rd-surface` |
| `rd-comments-pane` | The document's comments in the shared annotation panel (Track 3, foundations item 6), read-only: threads, state, selection in sync | M | selecting a thread selects its range, and the reverse; tests through the panel | `rd-view-read`, `rd-comments`, Track 3's panel |
| `rd-open` | Open `.docx` in a tab (File > Open, Finder, Library) through the Track 0 codec (foundations item 2): `#:sniff` on the file's first 4 KB of bytes, the load half from bytes to the core model; its text in Library search (`DESIGN.md:589`). Since Track 0 (merged into this branch at `09e798a`) `load-path!` hands the first bytes to `#:sniff` before decoding and a Language with a codec gets the bytes themselves, so a zip is no longer locked as binary (`rackmac/buffer.rkt:234-240`; `define-mode #:sniff #:codec`, `rackmac/mode.rkt:41-42`) | M | a `.docx` opens read-only; search finds its words and skips deleted text; Import Word Document… unchanged | `rd-view-read`, Track 0's codec |

**Phase 2, compare (gate A):** a redline `.docx` or PDF (about 1 to 1.5 weeks). It can run before Phase 1's view
rows: only `rd-compare-ui` needs the view.

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `rd-diff` | Paragraph alignment and word diff (§1), sharing the LCS with `compare-view`'s module | L | on corpus pairs, applying the diff to A gives B; formatting-only changes found; property test on random edits | `rd-read` |
| `rd-compare` | Redline writer: `w:ins`, `w:del`, `w:rPrChange`, the shared `author-name` and the time, always a new file | M | our accept-all gives B and reject-all gives A; Word shows the same redline, and its accept-all and reject-all agree | `rd-diff`, `rd-write`, `rd-revisions` |
| `rd-compare-ui` | File > Compare Documents…: pick two files, write the redline, open it in the read view (or reveal it, before Phase 1), Export PDF from the view | S | works on the corpus pairs; the PDF shows the colors | `rd-compare` (`rd-view-read` for opening and PDF) |

**Phase 3, editing the subset (gate B)** (about 2.5 to 4 weeks):

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `rd-ops` | The core operations of §2.1, with the undo log. Waits on foundations item 8 (`PRODUCT.md:83`): its operations include adding comments and accepting or rejecting revisions | L | property test: random operations, then save and reload, equal the model; undoing each gives the previous model; untouched parts still round-trip | `rd-write` |
| `rd-view-edit` | Interception, re-projection, marked text and core undo (§4.2, costs 2 and 3) | L | spike checks 6 to 8 as tests; IME live check with the owner | `rd-ops`, `rd-view-read` |
| `rd-surface-edit` | Editing commands on the `.docx` document: ⌘B, ⌘I, ⌘U, alignment, indents, spacing, lists and levels, the Styles popup, links; a `.docx` Format toolbar group | L | each command writes the right property; shortcuts pass `shortcuts-test`; menus show only what applies | `rd-view-edit`, `rd-surface` |
| `rd-footnotes` | Footnote insertion and editing in a pane below the document | M | Word shows the footnotes; note numbers follow | `rd-view-edit` |
| `rd-tables` | Simple table editing: cell text, adding and deleting rows and columns | M | Word opens the result; tables with merged cells keep their structure | `rd-view-edit` |
| `rd-save` | The save rules of §0 through the Track 0 codec's save half (model to bytes): explicit Save only; refusal with Save a Copy when the file changed on disk; read-only, with the reason, when Word's owner file exists (foundations item 7); recovery through the codec, a snapshot holding the bytes the save half makes and restored through the load half, never the document's own folder | M | a test for each refusal; a crash loses at most the last autosave interval; autosave never writes the original | `rd-ops`, Track 0's codec |

**Phase 4, tracked changes and comments (gate C)** (about 1 to 2 weeks). Waits on foundations item 8, like `rd-ops`.

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `rd-track` | Track mode and the rules of §3.3 | L | a test per rule; Word shows each as authored; accepting and rejecting in Word give the same text as ours | `rd-view-edit`, `rd-revisions` |
| `rd-review-ui` | Track Changes toolbar group and menu items (§4.4): next and previous, accept and reject, markup choice | M | every command works from the menu, the toolbar and the palette; tests through the commands | `rd-track` |
| `rd-comments-edit` | Add, reply to, resolve, reopen and delete comments from the shared panel, written to `comments.xml` and `commentsExtended.xml` | M | Word shows the threads and resolved state as written | `rd-comments-pane`, `rd-ops` |
| `rd-assistant` | The projection with stable IDs (§6.2); `propose_edit` and `add_comment` on a `.docx` become tracked changes and comments authored "Assistant", always tracked | M | a scripted assistant session's edits appear in Word as Assistant's revisions; stale proposals refused; no projection ever shows a pending change as accepted | `rd-track`, `rd-comments-edit`, `as-tools-edit` |

**Phase 5, ODT and Pages import** (about 1 week):

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `rd-odt` | ODF reader and writer into the same model: out-of-line changes mapped (§5.2), `mimetype` first and stored | L | round trip on an ODT corpus (canonical `content.xml`); LibreOffice opens our files with revisions and comments as written | `rd-write`, `rd-revisions`, `rd-comments` |
| `rd-pages-import` | Import a `.pages` through Pages' export to Word (§5.3) | S | with Pages installed, a `.pages` arrives as a `.docx` copy and opens; without Pages the message explains what to do; the Automation prompt is handled | `rd-open` |

**Added 2026-10-17 after reviewing the subset against how lawyers work.** The core of each row below is built
(`d57ca98`, `639f133`, `41a02a2`); what remains is the view and its commands, after `rd-view-read`:

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `rd-banner` | The content report as the view's banner, with Show Details (each item and where it is) and Open in Word; placeholders drawn with their labels | M | a document with each kind of unsupported content opens with the banner listing it; clicking an item selects its place | `rd-view-read` |
| `rd-protection-ui` | Restrictions honoured (read-only with the reason; track mode forced for "tracked changes only"); Edit Anyway for the session; Remove Protection… with the override warning, an Activity log entry and a lasting banner; Word's track-changes setting opens in track mode | M | each restriction kind behaves as §0 says; the warning is shown before tracked-changes protection is removed; signed documents refuse | `rd-view-read`, `rd-surface` |
| `rd-fields-ui` | Stale and broken cross-references in the banner; Update Cross-References (tracked in track mode); page fields and TOCs labelled as Word's | S | the corpus and test documents update as `fields-test` expects, through the command | `rd-banner` |
| `rd-scrub-ui` | File > Prepare to Send… (built, §3.5): a choice of what the copy has, the copy opened, and a message with what went and what is still in it | S | the original is never changed | `rd-open` |
| `rd-stories-view` | Headers and footers in a pane per section, notes in a pane below, read-only; then their text editable | M | the stories project as `projection-test` expects; editing a header saves into its own part | `rd-view-read`, `rd-ops` for editing |
| `rd-tabs-view` | Tab stops with leaders, borders and shading, merged cells drawn (NSTextTab, NSTextTableBlock spans) | M | goldens of a signature block, a pleading caption and a schedule with merged cells | `rd-view-read` |
| `rd-page-estimate` | Page breaks drawn and an approximate page count; page-exact output through Word or its PDF | S | the estimate is labelled approximate; nothing claims Word's pagination | `rd-view-read` |
| `rd-protection-password` | Verify a restriction's password (the hash Word stores, SHA-512 with salt and spin count) | S | Word-made test files verify; a wrong password is refused | — |

## 9. Risks

1. **Input methods** (§4.2, cost 3). If marked text cannot be kept out of the model cleanly, the view spike is a
   NO-GO, and the fallback (§4.3) costs a dependency and native feel.
2. **Numbering fidelity** (§3.2). A wrong section number in a contract is worse than none. Mitigation: the oracle
   test, and the "?" label instead of a guess.
3. **The `document<%>` refactor collides with notes work.** `rd-surface` touches the command and frame modules every notes
   issue touches. Mitigation: no slot before the notes releases settle (decision 8), and one issue per area.
4. **Confidential corpus.** The best test documents are client documents. They stay in a local folder passed as an
   argument, never in the repository, a log, an issue or a request.
5. **Word keeps moving.** Newer comment parts and differences between Word for the web and desktop Word. Mitigation:
   run §7.2's check 4 in both when possible, and keep unknown parts as untouched bytes.
6. **Scope creep.** Every lawyer has one more feature: cross-reference editing, updating the table of contents,
   headers. Islands make "not yet" safe, and the table in §3.1 is the contract.

## 10. Decisions for the owner

Since this table was written: the owner's direction of 2026-10-17 to build the `.docx` editor as Track 1 settles
decisions 2 and 3 in substance (recording them in PRODUCT.md and DESIGN.md is the owner's). The Shared foundations
settle 8 (their order), 9 (the read-only-with-a-reason state) and 10 (the one `author-name` setting). Decision 4 is
foundations item 8, still open.

| # | Decision | Options | Recommendation |
|---|---|---|---|
| 1 | Run the two spikes (§7) | yes / no | Yes: about two weeks, and every later decision is better with their results |
| 2 | Gate A: read view and compare (#225 out of the icebox) | take / leave in the icebox | Take, after the spikes. It reverses no principle, and compare is the redline lawyers ask for most |
| 3 | Gate B: edit the subset in place | take / Word stays the editor | Decide with the read view in hand |
| 4 | Gate C: tracked changes and comments in the file, the Assistant's included | take / keep comments in the panel only (ASSISTANT-DESIGN §1.3) | Take if gate B is taken: lawyers do not edit a contract without track changes |
| 5 | What round trip means for `.docx` | §2.3's definition / byte for byte | §2.3: byte for byte is impossible for a rewritten zip, and the definition is testable |
| 6 | The view | `NSTextView` (no new dependency) / `WKWebView` with ProseMirror (vendored JavaScript, `DEVELOPMENT.md:41`) | `NSTextView`; the fallback only on a spike FAIL |
| 7 | The assistant's projection | Markdown with IDs / Docling-shaped JSON / DocLang | Markdown with IDs first |
| 8 | Release slot for E23 | after v0.5 / after v0.6 Assistant / later | Spikes any time. Gate A no earlier than after v0.5, so the notes releases are not delayed and the `document<%>` refactor lands after the notes work settles |
| 9 | Co-authoring rule (§0) | refuse and offer Save a Copy / last writer wins | Refuse and offer Save a Copy |
| 10 | Author of compare revisions | the person's name / "Compare" | The person's name: the shared `author-name` setting (foundations item 6) |
