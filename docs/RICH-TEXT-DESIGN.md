# Rich text in Rackmac, on Rally's text

_Design review of 2026-12-23, on paper: nothing here is built, run or measured. Written after Rally 0.9, against Rally's plans for 0.10
and 0.11 (rally #363 with its "Room for pages", #405, #105, #406, #407). **Everything here is a proposal** except what is marked
"Marc" and recorded in [DECISIONS.md](DECISIONS.md), entries 19 and 20. Statements about code were read on rackmac `02e09c8` and rally
`2fe7d4b`. The rest of the review is [RALLY-REVIEW.md](RALLY-REVIEW.md)._

## 1. The three questions Rally asked

| Question | Answer | Who decides |
|---|---|---|
| a) While a .docx file is open, is the text the document, or a view of the file's model? | **The text is the document.** The file's package is kept beside it, and Save makes the file from both | **Decided by Marc, 2026-12-23**: yes (entry 20). It replaces a rule approved on 2026-10-17 |
| b) Can undo record formatting? | **The kernel can. The shell passes on only the characters.** That is a gap to close and no design question | Nobody has to |
| c) Does Track Changes turn a deletion into a mark? | **Yes, Rackmac does it, in the kernel**, for every edit whoever makes it | Nobody has to: it follows Word's rules in RICH-DOCUMENTS-DESIGN.md §3.3 |

### a) The text is the document

**What it replaces.** Item 1 of the Shared foundations (Marc, 2026-10-17) says that for a `.docx` the core model in `rackmac-docx` owns the
document and its undo, and the view's text is derived from it. TEXT-ENGINE-DESIGN.md §4.5 (git history) said the same of every format whose truth is not
text. Both were written when a text could hold only characters, and the Word view was a native Mac control.

**Why change it.**

- *One of everything.* Typing, selection, Find, undo, input methods, spelling marks and derived data already work on a text with
  properties. With a second model behind it, every edit is translated there, applied, and projected back.
- *Rally's tables only work this way.* In 0.11 a table is lines of the one text, whose breaks say what they end. A tree of blocks as the
  owner would have to be kept equal to that at every key.
- *Speed.* The old way took about 10 ms a key at 4,000 paragraphs for the projection alone (RICH-DOCUMENTS-DESIGN.md, #448).
- *Extensions.* An extension that works on text works in a .docx document, with the same commands and changes.

**What the text holds.**

| In the file | In the text |
|---|---|
| Paragraph (`w:pPr`) | A line. Its style, alignment, indents, spacing, numbering and source id are properties of the break that ends it |
| Words' formatting (`w:rPr`) | Properties of the characters: Rally's names (`bold`, `italic`, `link` ...) where one fits, Rackmac's own for font, size, colour and style |
| Table | Rally's cell, row and table breaks. Widths, spans and fill on them; the unknown rest of `w:tblPr`, `w:trPr` and `w:tcPr` as data beside them |
| Inserted, deleted | Two properties with different keys, `inserted` and `deleted`, each an author and a time |
| Former formatting (`w:rPrChange`, `w:pPrChange`) | A property holding the old properties, on the characters or the break |
| Comment range, bookmark, content control | A property whose key names the one it is, such as `(comment . "3")`, so several can overlap |
| A picture, a footnote's reference, anything not understood | One object character with a property that holds what was read, unchanged |
| Number of a clause or list | Not in the text: computed, and shown as the line's prefix |
| Styles, numbering definitions, comments' text, headers, every other part | The package, a value beside the text in the same document |

Checked against the three cases most likely to break it:

1. *A deletion inside another author's insertion* (§3.3, rule 4) is both properties on the same characters. Word has no insertion inside
   another, so one value for each key is enough.
2. *What Rackmac does not understand* stays in its place as an object character, and is deleted whole or kept whole.
3. *Headers, footers and notes* are texts of their own. See section 3.

**Saving.** Each paragraph's break names the paragraph in the file it came from. Save projects that original again and compares: where text and
properties are the same, the original XML is written back; else a new paragraph is written from the original's properties and what changed.
No "edited" flag has to be kept, and undoing an edit gives the original bytes of that paragraph again. The round-trip requirement
(RICH-DOCUMENTS-DESIGN.md §2.3) stands.

**What it costs.** In `rackmac-docx`, the reader, writer, styles, numbering, fields, comments, comparing, protection, the scrub and the reports stay. `ops.rkt`,
`track.rkt`, `track-format.rkt` and most of `format.rkt` (about 1,800 of 5,700 lines) edit the old model. Their rules and tests carry over
and their code does not. New are the two translations: package to text, and text to package.

**What becomes of `rackmac-flow`** (#730 to #733). As the shared model of an *open* flowing document it goes: that is the text with
properties. Its lens interface and its use in slides, whose frames are small, may stay. The one-editor-per-model plan stands, with the
text as the flowing model. #731, #732 and #733 need rewriting.

**Not known.** Empty bookmarks have no characters to carry a property. Kept on their paragraph's break is the first idea. A spike settles it:
read the corpus into text and write it back, without a window, before anything else of Word is built.

**The other way**, the file's model as the document, keeps the tested editing code and Word's exact structure at hand. It needs its own undo
or a translation of every change, and gives up Rally's tables or doubles them. Not chosen.

### b) Undo and formatting

Rally's report is right about the pane and not about the kernel.

- `rackmac-kernel/private/text-kind.rkt`: a `text-change` has edits and effects. Setting and removing a property are effects, and the inverse of
  a change puts properties back, those on deleted text too. History works on changes, so formatting is undone as typing is.
- `rackmac-shell/text-pane.rkt` sends `edit-text` only `changes-replacements`, and that command has no argument for effects. Here
  formatting made or pasted in the view is lost. It has not mattered, because no kind of document uses properties yet.

**To do, once 0.10 is out:**

1. `edit-text` takes the edits and the property settings together, as one change, and the pane passes both. The pane also gives the view the
   change it made (`#:change`, rally #391, in the version Rackmac has pinned).
2. **The inverse must cost what the edit touched, not the document.** `inverse-of` lists every property of the document on each edit, and where a
   deletion took some it looks each up in the other list. A .docx document has properties on every paragraph, and 200 pages have
   thousands. It is #933 for properties. Rally's text change (`rally-text/document-changes.rkt`) looks only around the edit.
3. Take that by letting the kernel's text change *hold* a Rally document change, which knows characters, properties, inverse, rebase and
   composing. The kernel keeps its own history, transactions and `gen:change`, so entry 17 is not touched.

Rebasing also gets better: today a rebased property setting ignores a later one on the same words, and Rally's does not.

### c) Track Changes

Word keeps deleted text, struck through, until someone accepts the deletion. So with Track Changes on, a deletion becomes the property
`deleted`, and text put in gets `inserted`. Deleting one's own insertion removes it.

**Where.** One pure function in `rackmac-docx`: a document, a change, an author and a time give the tracked change. It runs as a
**filter of the kernel's commits** (`commit-filter`, scoped to the .docx kind), so that typing, Replace All, a paste and an extension's edit are
all tracked. Rally offers a filter for its view, but that would see only what is typed there, and Rackmac's pane gives the view no
extensions.

Read in `store.rkt`, and what follows from it:

- Filters see Undo and Redo too. Those are changes of another type (`history-step-change`), and the filter must leave them alone, or taking back typed
  text would mark it as deleted. The rule belongs in the kernel: a filter may refuse an undo, never rewrite it.
- Accept and Reject really remove text. The filter lets their commands through by name (`origin-command`).
- The function gives a tracked change back unchanged, so running it twice does no harm.
- Only trusted code may rewrite in a filter (TRUST.md). The .docx kind ships with Rackmac, so it is.
- **The caret needs care.** A deletion that became a mark moves nothing, so Backspace would stay where it is. The .docx kind therefore has its own
  `edit-text`, as Markdown has for Enter, which also puts the caret on the far side of what was struck. The filter is what makes it safe
  for everyone else.
- Track first, then keep tables whole: with Track Changes on, a deleted row is marked and no break goes.

## 2. Formatting typed text inherits

Rally's view gives typed text only the styles in its own list (`in-style` asks `styled-text-property?`). Font, size and colour would be lost
at each key, and `inserted` or `(comment . "3")` should be decided by Rackmac. Until Rally lets a program say which of its keys go on, the
.docx kind's `edit-text` adds them. Rally should know (section 6).

## 3. A document of several texts

Headers, footers, footnotes and long comments are texts of their own. Rally leaves undo across them and the body to the program. In
Rackmac that comes almost for free: history belongs to the *document*, not to a text.

- The .docx kind's value has a body and named **parts**, each a text value, and the package.
- A change of a part wraps a text change with the part's name. It is one transaction on one document, so Undo goes through body and header
  in the order things were done.
- A view names the part it shows, as `address` already names a place inside a value by a path.
- **Footnotes: texts of their own**, with an object character in the body where the number stands. In the body's text, a selection from one
  paragraph to the next would take the notes with it. This is Rackmac's preference for a choice that Rally has left open.

The first word processor has only a body. The kind is made with room for parts, so they need no change of the file or of undo later.

**A .docx document is a kind of its own** beside notes, with the same view, edits and commands where they mean the same. Rally recommends it too.
Bold in a note types `**`; Bold in a .docx document sets a property. They share a name, a key and a menu place, in two scopes.

**The kernel must let a kind say how it is written.** `document-encode` is a method of the value, and for every text it gives the characters.
A .docx document and a note with real tables are texts whose file is something else. `make-document-kind` needs `#:encode` beside
`#:decode`; without it, today's method stands.

## 4. Tables in a Markdown note

**Marc (2026-12-23, in the Rally project):** a table in a note is shown as a real table and edited in place.

PRODUCT.md says "rendering is styles over the same characters, and a test proves the file round-trips byte for byte". A real table is not
its characters. **Proposed: one exception, and it is only the grid.**

| | |
|---|---|
| What becomes structure | A table's bars, padding and the line of dashes. Inside a cell the characters stay as typed, so `**bold**` there is styled as everywhere |
| Which tables | Those at the top level of a note. One inside a quotation or a list item stays characters |
| Byte for byte | Each row's break keeps the row's line as it was typed. At Save, a row whose cells still say what that line says is written as that line. Only an edited row is written new, without padding the others. The first law holds: open and save without an edit gives the same bytes |
| Undo | A row edited and undone compares equal again, so its old line is written. There is no flag that could be wrong |
| Typing a table | It is characters until the line of dashes is done and Enter is pressed. Then it becomes a table, as a step of its own, so Undo gives the characters back |
| Line break in a cell | Shown as a line, written `<br>` |
| Merged cells | Markdown has none. The command is dimmed in notes with that reason; a pasted merged cell is split, its text in the first |

Keeping the line by row is a refinement of Rally's suggestion, which kept a table's characters whole: changing one cell then changes one line of
the file, which matters to people who compare or sync notes.

**What follows, and is the real work:**

- *The parser and the Markdown commands count places in the file.* They get the note's source from one function, with a map between places in
  the source and in the text. Outside tables that is a shift; in a cell it goes into the cell. Without a table in the note nothing
  is computed.
- *Source view shows the source.* The view holds the source text and sends each edit through the same map. An edit in a table's source
  reads that table again. If it is no table for a moment, it is characters. Each view may be in either look, as today.
- *Library search, comparing and Copy as Markdown* read the file's form, never the table's lines.

**Proposed wording for PRODUCT.md:** "The file is the truth. Rendering is styles over the same characters, except that a table is shown and
edited as a table. A file saved without an edit is the same byte for byte, and an edited table changes only the rows that were edited."

If the map turns out slow or fragile in the spike, the fallback is that Source view turns the tables of that note into characters for as long as it
is on, for all its views.

## 5. Word tables

**Marc (2026-12-23, in the Rally project):** cells can be merged and split in 0.11, merging keeps the text of all cells, and a row or column put in
through a merged cell widens it.

The report was right: RICH-DOCUMENTS-DESIGN.md §3.1 lets a person edit the text of a table with merged cells and keeps its structure
fixed, and `rd-tables` asks only that such tables "keep their structure". **That row changes** to editable. A table inside a cell stays an
object that is shown and kept, because Rally's tables do not nest. With Track Changes on, merging and splitting are refused with a
sentence at first: Word's record of them (`w:cellMerge`) is one that `revisions.rkt` skips today.

## 6. For the Rally project

Reported to the coordinator, not filed.

1. **Keeping a table whole must be a function a program can call**: a text, its properties and a change give the change allowed. As an
   `editor-state` filter alone it does not reach Rackmac, whose commands and extensions change the document without a view. The same goes for
   the table commands.
2. **A program should say which of its own properties typed text goes on with** (section 2).
3. **Setting a property next to an equal one rebuilds the whole set.** `property-set-put` joins touching ranges by `property-set-remove`, which lists
   every range. Track Changes and bold typing do that at each key. Read, not measured; it belongs in #406's scenario.
4. **A note's table breaks need a place for the program's own data by row**, not only on the table's last break (section 4).
5. **Commands may be off with a reason**: merging, in a note.
6. Footnotes as texts of their own is what Rackmac would prefer.

## 7. Order, once 0.10 is out

Each step ends in something that can be judged.

1. **Pass formatting through the pane, and the cheaper inverse** (section 1b). Needs only what Rally has now.
2. **`#:encode` on document kinds.**
3. **Two spikes without a window:** the Word corpus to text and back, and the Markdown source map. They may start before 0.11, and the
   table parts wait for its model.
4. **The .docx kind for reading and light editing without tables:** styles, headings, lists, clause numbers, alignment (rally #405), pictures shown,
   links, find and replace, Save.
5. **Tables**, in .docx documents and notes, when 0.11 has them.
6. **Tracked changes and comments.**
7. **For contracts and policies:** cross-references that update, defined terms, comparing versions, footnotes, table of contents.
8. **Pages**, if and when Rally has them.

The length to measure is Marc's: up to 200 pages (about 100,000 words) with tables of up to 500 rows, compared with the results before (REDESIGN.md §3.6). Nothing with tables has been measured.
