# The simple word processor: how it is built, and in which steps

_Written by Claude on 2026-12-24, on Rally 0.11 (rackmac `eeaba22`). What is decided is in [DECISIONS.md](DECISIONS.md), entries 19, 20 and 25, and in
[FORMATS.md](FORMATS.md). The choices below are Claude's, made while reading the code; Marc can overrule any of them. **Nothing here is tested or measured yet** (section 6).
Where this differs from [RICH-TEXT-DESIGN.md](RICH-TEXT-DESIGN.md), which was written before documents and undo left the core, this document holds._

What of this is Rally's and what is Rackmac's, and what each costs: [WORD-PROCESSING-IN-RALLY.md](WORD-PROCESSING-IN-RALLY.md).

## 1. What it is

A `.docx` opens as a formatted text and is edited as one. Reading well comes first, then the ordinary editing. It is shown on its pages,
with their paper, margins, headers and footers, or as one long page (section 7). What cannot be shown stays in the file, and a mark stands in its place.

## 2. The choices

**1. The value is an ordinary rich text, and the file it came from is kept beside it.** The pane, Find, the status line, the session and undo all ask for a
rich text (`document?`), so a .docx document is one. The bytes of the package cannot be in it: a change gives a plain rich text again and would drop them. So
the record of an open document gets one more field, `origin`: what decoding gave besides the value. No change touches it. `write-record!` in
`rackmac-shell/files.rkt` has the whole record, so saving, the copies of unsaved work and recovery can all hand it to `encode`.

- *Rejected:* a value that wraps text and package, with a change that wraps a text's change. Every place that asks for a rich text would have to learn it.
- *Rejected:* the package as a property of the text. Select All and Delete would take the package with it.
- Headers and notes that are edited are texts of their own. What was typed in them is a property of the document's text until it is saved (section 7), so no wrapped change was needed.

**2. `rackmac-docx` stays a library of its own.** Its new module `text.rkt` takes an opened file to a string and a list of `(from to key value)`, and
requires nothing of Rally. Every value is plain data, which `rackmac/text` demands: no XML structs in properties, only strings, numbers, symbols and lists.

**3. The kind comes from a part, `rackmac-parts/wordprocessor`.** Two doors are missing today:

- `make-text-kind` takes `#:decode` and `#:encode` for kinds whose value is a rich text and whose file is something else.
  They run as the part, with the ten seconds and the 256 MiB that loading has. Whether that is enough for a long contract is to be measured.
- A part cannot require `rackmac-docx`. It is offered as `rackmac/docx`, with only two functions, which take and give bytes and plain data (`rackmac-shell/docx.rkt`).

**4. An unedited file is written back byte for byte.** The zip would be written anew otherwise (#798). The origin is the bytes as read and the value they gave, and the kernel
compares: when text and properties are still equal to that, the bytes are the answer, and the part is not asked (`rackmac-kernel/private/document-files.rkt`). So `encode` only ever gets a document that differs, with the bytes of its file.

**5. What cannot be saved cannot be typed.** A `change-filter` in the kind's scope (`rackmac-parts/wordprocessor/typing.rkt`) sees every change before it is made. It gives new text the look of the
text round it, and leaves as they are: the breaks of tables, which only the Table menu changes, content controls, tables in cells, parts of fields, and all of a document that is signed.

**5a. A save changes the file's own paragraphs** (`rackmac-docx/write.rkt`). The text is compared with what the file gives when it is read, and only the difference is done, to the XML that is there. So
pictures, notes, bookmarks and unknown elements stay in a paragraph that was typed in. The result is read again, and unless its words are exactly those on the screen nothing is written and the person is told.

**6. Limits come before the reader** (#861): number of parts, size of one and of all when inflated, number and depth of elements; two parts of one name and a DOCTYPE are
refused. The message is a plain sentence.

## 3. What the text holds

Rally 0.11 draws the first group without help: its text view reads them from the text's properties. The others need a look from the part.

| In the file | Property | Where |
|---|---|---|
| Bold, italic, underline, strike, link, heading 1 to 6 | Rally's `bold` `italic` `underline` `strike` `link` `heading` | characters |
| Alignment, indents, space before and after | Rally's `align` `indent-start` `indent-end` `indent-first` `space-before` `space-after`; 20 twips are a point, 72 points are 96 pixels | the paragraph's break |
| A line break inside a paragraph | a "\n" too, with `word-break` `line`; the paragraph ends at the next one without it | the break |
| Tables | Rally's `ends` `column-span` `row-span` `fill` `column-widths`. A merged cell's covered cells are there and empty, as Rally wants | breaks |
| A place in a row without a cell, or one that a merged cell covers and that has words in the file | `word-no-cell`: `none` or `words` | the cell's break |
| A cell of a column that is inserted or deleted as a tracked change | `cell-inserted` `cell-deleted`: who and when | the cell's break |
| Which table, row and columns of the file it is | `word-table` `word-row` `word-columns`; a new row or column names the one it is like, and a new cell's paragraph has a name of its own, `cell-1` and on | the breaks of rows and the table |
| Font, size, colour, highlight, shading, capitals, super- and subscript, hidden | `word-font` `word-size` ... | characters |
| Style, and which paragraph of the file it is | `word-style` `word-paragraph` | the break |
| Number of a clause or item | `word-number`: list, level and the label as read. The look shows the label as the line's prefix. The writer ignores the label | the break |
| Inserted, deleted | `inserted` `deleted`, each an author and a time | characters, or the break |
| Formatting that was changed | `word-was`, `word-paragraph-was`: author, time, and what was there before | characters; the break |
| The end of a section | `word-section`: how the next one begins, such as `next-page`. Its paper, margins, headers and footers stay in the file | the break |
| Comment | `(comment . "3")` with author, time, words, the id of the comment it answers and whether it is resolved; one made here is `"new-1"` until it is in the file | characters |
| Picture, chart, note, equation | one character U+FFFC with `word-object` | characters |

- **Content controls** (`w:sdt`) are gone into, both blocks and inline, since tables of contents and cover pages are in them. The library's older projection shows them as flat text.
- **A table inside a cell** is shown as lines, and kept. Rally's tables do not nest.
- **The last paragraph gets a break too**, or its alignment would have no place. An empty line follows it, as after a table.

**Numbering clauses.** Rally's own numbered lists come later, so Rackmac counts. `numbering.rkt` already does it as Word does, over the old model's paragraphs. Its
counter is taken out as a function from a list of (list, level) to labels. The reader uses it on opening; from step 4 on the same function runs over the breaks after an edit.

**The look** is a decoration set that is computed in the background, as Markdown's is.

## 4. The steps

Each is merged by itself. The app stays usable after each.

| | Step | What Marc sees |
|---|---|---|
| 1 | Limits for hostile files, and `rackmac-docx/text.rkt` | Nothing yet. Timings on a made-up 200-page file |
| 2 | `origin`, the two doors, and the part with its look | **Opens a memo or contract and reads it formatted**: styles, fonts, lists, clause numbers, alignment, links, tables, tracked changes in colour. Find and the outline work. It cannot be edited, and says so |
| 3 | Pictures, comments beside the text, notes' words, shading and borders where Rally can draw them | The same files look close to Word |
| 4 | Typing and Save: a changed paragraph is written new, every other as it was; bold, italic, underline, styles, headings, alignment, lists; numbers follow | **Writes and saves a memo** |
| 5 | Links, find and replace across formatting, spacing, a new .docx document | |
| 6 | Tables edited (#451), then comments answered (#499), then tracked changes made and answered (#497) | |

## 5. How a paragraph is drawn (2026-12-25, on Rally 0.25)

`look.rkt` of the part gives each paragraph its own line spacing, its stops for tabs with their dots or lines, the lines round it and the colour behind it, and its number or bullet the font, size and colour of its break.

- A line round a paragraph is a plain one, in the width and colour that the file says. Double, dotted and shadowed ones look the same, and the line that Word puts between two paragraphs in one box is not drawn.
- Lines that the file has closer than their letters are high are as close as the letters allow.
- Where one paragraph of a document says how far apart its lines are, the setting Line spacing has no say in that document.
- Of a number's own look, which a list can have in the file, nothing shows: it looks as its paragraph's break does.
- The places of tabs, as indents, do not grow with larger text on pages.

## 6. Where the work stands

**Steps 1 to 5 are in `develop` and tested** (2026-12-24): the tests of `rackmac-docx`, and `rackmac-shell/tests/wordprocessor-test.rkt`, which opens, edits and saves made-up files in
the app without a window and compares each saved file with the screen. Nobody has looked at one in the window or opened a saved one in Word yet.

- Step 1: `rackmac-docx/text.rkt`, the limits in `package.rkt` and `xml.rkt`, `plain.rkt`; tests in `tests/text-test.rkt` and `tests/hostile-test.rkt`, timing in `tests/bench.rkt`.
- Step 2: `origin` in the kernel's records, `make-text-kind`'s two doors, `rackmac/docx`, the read-only pane, and `rackmac-parts/wordprocessor`.
- Step 3: pictures (PNG, JPEG, GIF and BMP; others are named), shaded paragraphs, and the panel Comments (`rackmac-shell/comments.rkt`) with comments and footnotes. A part gives them as
  `text-notes`, for any kind of document. One document's pictures are kept to 48 MiB: past it they are coarser, then only named.
  Charts are drawn as pictures too, and stay as they are in the file ([CHARTS.md](CHARTS.md)).
- **A screen reader** hears of the paragraph that the caret comes to what it is besides its words: a heading and its level, its number or bullet, and how many comments, tracked changes and notes it has. In one of those it hears that one
  (`rackmac-parts/wordprocessor/heard.rkt`, the registry kind `heard-at-caret`). That it is a heading, and its number or bullet, Rally says.
- To be measured: the time and the memory of a long file, against the ten seconds and 256 MiB of a part.
- Step 4, first half: typing, Save, bold, italic, underline, strikethrough and alignment (`typing.rkt`, `format.rkt` in the part). A save reads the file again two to four times, on
  the thread that writes the copies of unsaved work too. For a long file that is to be measured.
- Step 4, second half: Normal Text, Title and six levels of headings, bulleted and numbered lists with their levels, and numbers counted anew after each change
  (`rackmac-docx/looks.rkt`, `paragraphs.rkt` in the part). A style or list that the file lacks is put in it at the save. Enter after a heading gives the style that the heading asks for next.
- What a .docx was before Rackmac first wrote it is kept for good among its earlier versions (`keep-original!` in `rackmac-shell/versions.rkt`; PRODUCT.md, "earlier versions"), unless its versions are off. After the tests of Save
  it can become a version like the others; pictures keep it (PICTURES.md). Nothing is saved when it cannot be kept.
- Lists are typed as in Word (`list-typing.rkt` in the part): Tab at the start of an item, or over several, moves them a level in and Shift+Tab a level out. Enter in an empty item moves it a
  level out, and at the first level ends the list. Elsewhere Tab types a tab, and in a table it goes to the next cell.
- Everyday formatting (`everyday-commands.rkt` in the part): font, text size, text color, highlighting and line spacing, on the selected words or paragraphs. Written to .docx, .odt and .rtf
  files, and tracked in .docx files.
- What a format has no place for, and what cannot be tracked, is said in `limits.rkt` of the part, one line for a command: it is grey there, with the reason.
- What office work seldom needs is in no menu, only in Find a Command (`#:menu #f`; PRODUCT.md, "what gets a place"): Language, the section breaks, Logo Width and Description, Start Page
  Numbers At, the header and footer of even pages, Separate Header and Footer from Here and Remove Table of Contents.
- Not there yet: with nothing selected outside a word Bold does nothing.
- Step 5: links are put on, changed and taken off (`link-commands.rkt` in the part); space before and after a paragraph, a line's worth or none; words that take the place of others,
  by typing or by Replace, look like the first of them. New .docx Document in the File menu (`kind-words` in the part's `main.rkt`) makes one with
  Word's usual look (`rackmac-docx/plain.rkt`); its first save writes it from there.
- Step 6, tables (#451): the Table menu puts in a table, and puts in and takes away rows and columns (`table-commands.rkt` and `table-changes.rkt` in the part, `rackmac-docx/tables.rkt`
  for the file). Tab in the last cell makes a row. A new row or column is an empty copy of the one beside it. A merged cell that a new
  one goes through gets larger, and one that loses a row or column gets smaller and keeps its words (#993). Merge Cells makes one cell of the selected ones with the words of all, and Split
  Merged Cell makes it several again with the words in the first. While changes are tracked, a row can go in or out where no merged cell begins in it and goes on below; Rackmac does
  not record the rest as a change (the format has `w:cellMerge` for some of it), so the command says so and does nothing. The same where a merged cell covers words in the file that no program shows. How cells lie in a file's rows is read in
  `rackmac-docx/grid.rkt`, and how a table looks in `rackmac-docx/table-looks.rkt` (section 7). Not there: changing borders, and column widths by hand. A table with a content control round its rows or cells keeps its rows and columns.
- Step 6, comments (#499): the Review menu puts a comment on words, answers it, changes it, resolves and deletes it, and a right click on one in the panel Comments does the same
  (`comment-commands.rkt` in the part, `rackmac-docx/comment-changes.rkt` for the file). The name at them is the setting `author.name`, "Your name" in Settings: until it is
  given, the name the person logs in with. A comment whose words are all deleted goes with them, as in Word.
- Step 6, tracked changes (#497): Track Changes in the Review menu (Mod+Shift+E) is the file's own setting, and the status line says when it is on. What is typed is then
  shown as inserted and what is deleted is struck through, with the name and the time (`tracked.rkt` in the part); what one put in oneself goes when it is deleted. Accept and
  Reject work on the change at the caret, on the selection, on a change in the panel Comments, which lists them, and on all (`change-commands.rkt`). Changes that others made in a
  file are answered the same way, rows of tables and moved words among them. A document that asks for tracking opens with it on and can be edited; so can one that is restricted to
  that.
  `rackmac-docx/revision-changes.rkt` writes them.
- Tracked formatting (#993): letters say in `word-was`, and a paragraph's break in `word-paragraph-was`, who changed their look, when, and what each changed property was before. The
  first state of one person's changes is kept, and what is put back by hand is no change. In the file that is `w:rPrChange` and `w:pPrChange`. A rejected one says `word-restored` or
  `word-paragraph-restored`, so that the file gets back its own old properties, also those that the text does not show. A row put in or deleted while tracking is marked as a whole. Word's
  file has no change of a link, so the old words are deleted and stand once more with the link. Of a column each cell
  says so (`cell-inserted`, `cell-deleted`; `w:cellIns` and `w:cellDel` in the file), and it is answered as one. Cells that are so without the rest of their column, or in one that a merged cell goes through, are only kept.
- Compare with Earlier Version (#444) in the Review menu asks for the other file and shows in a new document what was changed since, as tracked changes (`compare-commands.rkt` in the
  part, `rackmac-docx/compare.rkt`). What is compared is the document on the screen, saved or not. Neither of the two is changed, and changes tracked in either count as accepted.
- Prepare to Send (#440) in the File menu asks what the copy has and opens a .docx copy without what only concerns the writers (`prepare-to-send!` in `file.rkt` of the part,
  `rackmac-docx/scrub.rkt`). A message, which the Activity Log keeps, says what went and what is still in it. The copy is saved like any new document.
- Restrictions (#438; owner, 2026-12-29: never followed unless the person wants it): a document that its author restricted to reading, to comments, to forms or to tracked changes, marked as final or
  recommended to be read opens ready to edit. A bar above it says in a line what is restricted, until it is closed, and a password of the restriction is not asked for. A save keeps the restriction in the
  file. Where every change is to be tracked, tracking starts on and can be turned off, and changes can be accepted and rejected. Remove Restriction in the Review menu opens a copy without it, after its
  password if it has one (`rackmac-docx/password.rkt`), and says what that can mean where every change was to be tracked.
  The setting Follow the author's restrictions (`documents.follow-restrictions`, off; `rackmac-shell/restrictions.rkt`) is for every format. With it on, such a document opens to be read until Edit
  Anyway, in the bar and in the Edit menu, and one that is to be tracked cannot stop that, nor accept or reject.
- What opens to be read whatever that setting is: a document that is signed, which has no Edit Anyway here, and any file that opens as text, a note too, and that Word or LibreOffice has open, by the file
  that they keep beside it (`rackmac-shell/held.rkt`). Edit Anyway is for as long as the document is open and writes nothing.
  What is in the file the reader says on all of the text, in `only-to-read` and `author-restriction`, as any kind of text may.
- **What the text cannot say by itself**, such as a field or a footnote, is done to the file: the document as it stands is made into a .docx, the library changes that, and the text is read
  from it anew (`remake!` in `file.rkt` of the part). It is one step of undo, which brings the old file back too, since the text says which file it is from. So `write.rkt` needs to know
  nothing of it.
- Cross-references (#439): the References menu puts in the number of a numbered paragraph, with those of the levels above it (`REF … \w \h`), or a heading's words, and brings all of them up
  to date, as tracked changes while tracking is on (`reference-commands.rkt` in the part, `rackmac-docx/references.rkt` and `fields.rkt`). A reference whose paragraph is deleted is never
  taken for one to the paragraph after it. They are updated by the command alone. One that is out of
  date, or whose paragraph is gone, is red with a wavy line under it, and the panel Comments says what it would say now. That is found in the background in the document as it would be saved
  (`old-references-in` in `rackmac-shell/docx.rkt`), so the mark and the command never differ; for 390,000 characters it takes 0.2 s in the cloud container (2026-12-28). One that is itself a tracked insertion
  is looked at once it is accepted. A bookmark of Word's round a heading stays round that one paragraph when a new one is made after or before it. A tracked change inside a field can be accepted and rejected.
- The language of text (#1014): Language, in Find a Command, says which one the selected words are in, or the whole document when nothing is selected, and None leaves them out of the
  spelling check (`language-commands.rkt` in the part, `rackmac-docx/languages.rkt` for the names and numbers). The ones that the document has come first in the list. It is never a tracked
  change, and rejecting a change of formatting does not take a chosen language back. It is written to .docx, .odt and .rtf files.
- Pictures (#997): Insert Picture in the Layout menu puts one from a file at the caret, in a .docx or an .odt document (`rackmac-docx/pictures.rkt`): PNG, JPEG, GIF or BMP, in the line as a letter is.
  One that is larger than the page has room for is made smaller.
  Picture Width makes the one that is selected or beside the caret larger or smaller, and it keeps its shape. Picture Description gives it words for people who do not see it. Neither can be
  tracked. Logo Width and Logo Description do the same for the picture in the first line of the header.
- Footnotes (#450): put in at the caret, and changed, also those that a file came with and endnotes, whose formatting stays (`rackmac-docx/footnotes.rkt`). Deleting the mark deletes one. Their
  words are in the panel Comments, and a footnote stands at the foot of the page that has its mark, also in .odt and .rtf files. A click on a footnote edits it there (section 7), also one of several paragraphs, which Edit Footnote cannot.
- Table of contents (#956): headings with their numbers, down to the level that is chosen, usually the third, each a link to its heading (`rackmac-docx/contents.rkt`). Update References brings it up to date, and it can be
  taken out. It has no page numbers, as nothing here knows the pages: the field is marked so that Word fills them in when it opens the file, and a number that Word wrote for a heading is
  kept. One that Word made from its gallery is in a content control and is only shown. While tracking is on it cannot be put in or taken out, and updating it is no tracked change.
- Defined terms (#956): found from the words alone each time they are asked for, in English: what stands in quotation marks and is said to mean something, or is named in brackets
  (`rackmac-docx/terms.rkt`). Defined Terms lists them with how often each is used, those not used and those defined twice too, and goes to the definition; Go to Definition does so from a
  use. Nothing is marked in the text, and a word with a capital that is defined nowhere is not told.
- A saved file has to be read by others, and this library's reader is not strict. So `package-xdoc` gives every part with Office's usual prefixes, `xdoc->bytes` declares each that is used,
  and the tests read each file that they save with a reader of their own that refuses what others refuse (`file-faults` in `rackmac-docx/tests/build.rkt`).
- What was deleted is not left in the file, where anybody who unpacks it could read it (`rackmac-docx/leftovers.rkt`): notes without a mark, relationships that nothing names, such as the
  address of a link, and parts that nothing leads to, such as a picture. With any change the picture of the first page and the list of headings that Word keeps among the properties go
  too, as they show the document as it was. A tracked deletion keeps its words until it is accepted. Titles and other properties, and the names of bookmarks, are left.
- **Marks without width come in pairs** (`w:bookmarkStart` and `End`, permissions, a comment's range), and the two can stand in different paragraphs, or between two. Deleting text never takes one
  of them: the marks of every paragraph that goes are put in the one that stays (`without` in `write.rkt`).
  When cells go or are merged, a bookmark and an editable range cover what they did, as far as it is still there (`ranges.rkt`).
- **Letters that run from the right have properties of their own** for bold, italic, size and font (`w:bCs`, `w:iCs`, `w:szCs`, `w:cs`). Those count where a run has `w:rtl` or `w:cs`. Bold and italic are written
  both ways, as Word does.
- **What is typed beside the mark of a note** looks like the words there, and not raised and small like the mark (`typing.rkt`, and `deep-last-run` in `ops.rkt`).
- **Accept All and Reject All are done to the file** and not to the text (`with-all-answered` in `scrub.rkt`, which Prepare to Send uses too): changes also stand in headers, footers, notes, text boxes and content
  controls, and round things that show no words, such as a page break. After it nothing tracked is left in any part, or the person is told: single cells of a table stay as they are. A link, a comment and a field
  whose words go take their address or words along, and the halves of bookmarks stay.
  A long document takes a second or two, so the work is on a thread with a processor of its own (`elsewhere.rkt`). The command waits for it: Stop ends it, the window goes on, and it is one step to undo (#1013).
- Ten documents that Word saved (Apache POI's test files) were each changed in some 150 ways, one at a time, through the commands without a window, and every saved file compared with its original by a program that shares
  nothing with this library (2026-12-25).
- The menu Layout: page breaks, section breaks, paper, margins, upright or on its side, headers and footers, page numbers in the footer, another first page, and a
  signature block (`rackmac-docx/sections.rkt`, `headers.rkt`, `signatures.rkt`; `rackmac-parts/wordprocessor/layout-commands.rkt`). All of it is done to the file, as with footnotes.
  - A section's pages are said in the last paragraph of it, and the text shows a mark there (`word-section`). Typing and deleting never take that paragraph's break away, as the paper
    and the headers of the section would go with it: Remove Section Break does. Then the section before the break keeps its pages, where Word keeps those of the one behind it.
  - A header or footer is asked for as one line: `{line}` between two paragraphs, `{cell}` where a cell of a table ends, `{tab}`, and `{page}` and `{pages}` for the numbers. What else is in
    it has a name too, such as `{picture}`, and can be kept or taken out. `{bold}` and `{plain}` stand round what is bold. Logo in Header puts a picture before the words. Only the letters that differ are written. One that several sections share is changed for all of them, until
    Separate Header and Footer from Here. The panel Comments lists them.
  - `{tab}` goes to the middle and then to the right of the page. A line that gets its first tab gets its own places from the width between the margins, and they move with paper,
    margins and orientation. A line without a middle, `{tab}{tab}`, is one tab in the file with a place at the right alone; otherwise a wide logo at the left would push the right part
    off the page. With a middle, its place moves between the two others when the left part goes over it. How wide letters are is a guess, on the large side. Places that somebody chose otherwise stay. A header that several sections share fits the first of them. Word's alignment tabs (`w:ptab`) would follow
    by themselves, but not every program knows them.
  - How many pages there are is stored as the best number known (Word's own, or the breaks in the text), until a program counts them. LibreOffice does not count those of a section.
  - Start Page Numbers At gives the first page of a section a number (`w:pgNumType`).
  - Of these only page breaks and signature blocks are tracked changes.
- LibreOffice 24.2 showed samples of all this as expected, a wide logo in the header among them. Nothing was opened in Word yet (#506), and nothing was looked at in a window.
- Next: the timing of a long file, for opening and saving, against the numbers of before (each part of the file is walked more often since). Pages are in section 7.
  The small gaps are on #993.

## 7. Pages (2026-12-25, on Rally 0.21)

A `.docx` or `.odt` is shown on pages. Show as One Long Page and Show Pages, in the menu View, change that, and the setting Show pages keeps it. The status line says "Page 3 of 12".

- **Any kind of text can have pages.** A part registers a `text-pages` entry, a procedure that gives a `paper-look`: plain data, with the paper, the margins and what stands in them. `rackmac-shell/paper.rkt` makes
  Rally's `page-setup` of it. For .docx documents `rackmac-shell/word-pages.rkt` works it out when the file is read, once, so that a key does not wait for it.
- **Where a page starts is worked out, and never written.** The file says it in three ways: a page break in the text, a paragraph that asks for it, and a section that starts on a new page. `page-breaks.rkt` of the part makes
  Rally's `page-break-before` of them, or its `page-break` where the break is in the middle of a line, when a file is read and after every change, for the lines round the change alone. Undo brings back what was there.
  A table starts a page with its first row.
- **Breaks are words only where nothing else shows them.** On one long page a page break is "— page break —" and the end of a section says how the next one begins. On pages a page starts there, and the words are left out; the break is still a step for the caret,
  and Backspace and Delete take it out. A break that starts no page, such as one in a table's cell, keeps its words. `break-marks` in `look.rkt` makes both, and a `page-decorations` entry
  is told which of the two the view needs.
- **Each section is on its own paper**, with its headers, footers and page numbers, so an annex can lie on its side in the middle of a letter. `page-breaks.rkt` puts the section's number on its first paragraph, as Rally's
  attribute `section`, and the `paper-look` has the pages of each. One that goes on on the same page is part of the one before it, and one on other paper starts a page, whatever the file says. In the window a section that is to
  start on an odd or an even page starts on the next one; on paper an empty page comes before it where one is needed.
- **A header is a small document of its own**, read as the text is (`rackmac-docx/story-text.rkt`): fonts, colours, tables, pictures and tabs as the file has them, with the numbers of the page. It stands as far from the edge of the paper as the
  file says. A picture that floats stands beside the words or in a line of its own, and one that is higher than a third of the page is left out, as one behind the whole page is. The words of a text box, as Word's own page numbers often are,
  stand below the rest, and what a frame puts at the right is at the right. Shapes and lines are not drawn. One that is higher than its margin, such as a letterhead, moves the text of its own page down. The file keeps what does not show.
- **Headers, footers and footnotes are edited where they stand** (rally #622, #1025): a double click on a header, a click on a note, Escape to go back. Rally has the text view; which text it is and what typing in it
  changes is ours (`rackmac-shell/margins.rkt`, `rackmac-parts/wordprocessor/margins.rkt`, the registry kind `margin-typing`).
  - What was typed is a change of the document: `'word-note` on the mark of a footnote, and `'word-edges` on the last break, which is always there, for headers and footers, by the name of their part. So Undo, recovery copies, paper and PDF have it, and Save writes it into
    that part (`with-story-text` in `headers.rkt`, `with-footnote-texts` in `footnotes.rkt`). Sections that go on with a header of the one before have the same part, so it changes for all of them, until Separate Header and Footer from Here.
  - Typing goes by the same rules as in the text (`typing.rkt`), with Track Changes too. The number of a note cannot be deleted, and the numbers of pages only show in the place of their fields.
  - Commands for letters, alignment, styles, lists and the space round paragraphs act there. All others say that they are for the text. Paste puts in words alone.
  - A picture that floats, a text box and what a frame holds show but are not typed in. A section without a header gets its first with Header… in the menu Layout. Endnotes are changed with Edit Footnote.
- **Shapes, text boxes, groups and word art are pictures in the text**, each where it is anchored. `rackmac-docx/drawings.rkt` reads them, DrawingML and VML, as plain data, which the text's `word-object` has; `rackmac-shell/word-drawing.rkt` makes a slide
  of one and paints it with `slide-paint.rkt`. Rally shows things only in a line and not at a place on the page (rally #537), so one that floats takes room in the text. A floating one that is nothing but text boxes is only as high as its words. Nobody can type in
  them, and the file keeps them as they are. An embedded object shows its picture where that is in a format that Rackmac reads, and else its name.
- **Larger text makes the pages larger** with all that is on them, by Rally's `#:zoom`, so every line and page ends where it did.
- **Between two paragraphs is the larger of their two spaces**, as in Word, on pages and on one long page. A file can ask for both (`w:doNotUseHTMLParagraphAutoSpacing`): `docx-adds-spaces?` says so, and `paragraph-space` of the
  `paper-look` has it. An .odt file has both unless its settings say otherwise (`AddParaTableSpacing`), and an .rtf file unless it has `\htmautsp`.
- **The letters go by the paper.** A document's sizes are for a window whose ordinary letters are 13 pixels. The theme has others, 14 on a Mac, so `paper-text-size` in `paper.rkt` sets that right; without it all is a little too large and the pages are too many.
- **Pages end elsewhere than in Word.** The fonts, the space between lines and the height of table rows are not quite Word's.
- **Footnotes are at the foot of the page that has their mark** (rally #520), with their own fonts, under a short line, and on paper and in a PDF too. `docx-footnotes` reads their texts,
  `'word-note` on the mark keeps them, and the word processor numbers them (`feet` in `look.rkt`, the registry kind `page-feet`). Each counts anew when one before it comes or goes.
  Numbers are 1, 2, 3 throughout: other kinds of number and a new start on each page or section are not followed. Without pages in the view they are in the panel Comments only.
- **Tables have the file's lines, margins and fills**, by what the cell, the row, the table and its style say, with the parts that a style tells apart, such as the first row and the bands (`rackmac-docx/table-looks.rkt`,
  #1025). Rows that the file marks as a heading stand on every page that the table goes on to. A line that is automatic or nearly black is as dark as the text. A person who edits sees faintly where the cells are of a table without lines.
  Rows are as high as the file says, words stand at the top, in the middle or at the bottom of a cell, a cell can have margins of its own, and a table is indented, in the middle or at the end as in the file. Before Word 2013 a table's words
  are in line with those around it, so its edge is further out (`tables-out-by-margin?`). Lines are whole, double, dashed or dotted, and Word's rarer kinds are the nearest of these. So it is for RTF and OpenDocument files.
  Read only: saving leaves what the file says.
- **Print and Export as PDF** (`rackmac-shell/printing.rkt`) lay the text out in the same pixels and draw it at the paper's true size, in the light look, whether the window shows pages or not. Marks for
  whoever writes, under misspelled words, comments and references that are out of date, are not on paper: they are `selection-decorations`. Tracked changes are, as in Word. The pages are made a piece at a time, so the window goes on and Stop is reached (#1061).
- **On paper too each section has its own paper, headers and footers.** Each is laid out as a text by itself (`paper-sections-in` in `word-pages.rkt`), and one that goes on on the same page is part of
  the one before it. The numbers of the pages go on, and an odd or even page is left empty where the file asks for one. **Endnotes are after the text**, and a
  message says so. With 14 files of other programs (2026-12-28), the paper is as large as in LibreOffice's PDF in all, and the pages are as many in ten.
- Speed: `studies/redesign/results/word-pages-2026-12-25.txt`, and with footnotes and typing in a header `page-feet-2026-12-29.txt`. Small gaps are on #1025.
