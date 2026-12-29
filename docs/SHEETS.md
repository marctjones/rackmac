# CSV and .xlsx files: how they are shown and changed, and in which steps

_Written by Claude on 2026-12-24, on Rally 0.11 (rackmac `ff3bd3f`). What is decided is in [FORMATS.md](FORMATS.md) and [DECISIONS.md](DECISIONS.md): readers first, good
and not perfect, only what offices use, in Racket, without another program. The choices below are Claude's; Marc can overrule any of them. Section 7 says what is done and what nobody has tried._

## 1. What it is

A `.csv`, `.tsv` or `.xlsx` opens as a table: letters across the top, numbers down the side, a line above it with the whole content of the chosen cell. A .xlsx file has its sheets
as tabs below. The person can select, copy and find, type in cells, add, delete and move rows and columns, sort, filter, fill, paste and replace. Every action is one step of Undo. A file that was not
changed is never rewritten, and in one that was, what was not touched stays as it is written.

## 2. The choices

**1. A CSV file is a text, and the table is a view of it.** The document's value is the file's text, as decided before (D5b). So undo, saving and the check for changes by other
programs are those of every text, and **Show as Text** gives the ordinary editor, where the file can be edited today. The table is computed from the text in the background.
A file in UTF-8 with a byte order mark, UTF-16 or the old Windows encoding opens too, and is saved in the encoding it had.

**2. A .xlsx file is a kind of document of its own.** Its value is the file as read: the bytes and the names of the sheets. Opening checks only that much, since it happens on the
window's thread. The sheets are read in the background on another processor, and the table appears when they are there.

- *Rejected:* a text with tabs between the cells, as a .docx document is a rich text. Everything that works on texts would then offer to edit it.

**3. One table for both.** `rackmac-sheets`, a library without Rally, makes the same `sheet` of a CSV text and of a sheet of Excel's: rows that have something in them, each with its cells.
Empty rows cost nothing, so a cell in the last corner of a sheet does no harm. The number format of a cell is applied when the cell is drawn.

**4. A part may show a kind of document in its own way.** The registry has a new kind of entry, `document-view`, for a kind of document: a procedure that is given a `document-pane`, which has the
document's value and what was computed from it, and takes what the person did, and gives a view. The window asks for one before it takes the text editor. The view says where the person is (`keep-place!`), so that a file
opens at the same sheet and cell the next time, and a presentation at its slide.

**5. Copy and Find are the window's own commands.** While the table has the focus, Copy takes the selected cells, with tabs and line breaks between them, as Excel and Numbers paste them. Find opens a bar over the
table and goes from cell to cell through what is *shown*: "1,200.00" is found by "1,200". It searches in small steps, so a long sheet does not hold the window.

**6. The numbers in a CSV file are shown as they are written.** Nothing is turned into a date or loses its zeros. What looks like a number stands to the right.

**7. A cell has the font that the file names**, or the one that stands in for it (`rackmac-elements/office-fonts.rkt`), as large as in Excel. Where neither is there, it has Rackmac's own, a little smaller. That one is wider, so widths and heights are
about an eighth and a fifth larger than in Excel: a number that does not fit would be cut. A CSV file has Rackmac's own font.

## 3. What of a .xlsx file is shown

| Shown | Not shown, and said above the table when a sheet has it |
|---|---|
| Every visible sheet, in the file's order; its charts and pictures beside the table, each under the cell that it begins in | Shapes and text boxes; .tiff pictures, which are named with the reason; charts other than bars, columns, lines, pies and scattered points ([CHARTS.md](CHARTS.md)) |
| Text, numbers, yes and no, errors; dates in both of Excel's calendars | Conditional formatting |
| The number formats of offices: thousands, decimals, percent, money, dates, times, fractions, `[Red]`, sections for negative, zero and text | |
| A formula's result as it was saved, worked out again when a cell that it uses changes. Those that ask for the day or the time, TODAY and NOW, and what hangs on them, are worked out as the file opens, in .xls and .ods files too. The formula itself is in the line above the table | |
| Bold, italic, underline, strike, size, colour, fill, alignment, wrapped text | |
| Column widths, row heights, merged cells, frozen rows and columns (the columns as long as they are no wider than 600 pixels together); hidden rows and columns stay hidden | |

When a sheet is changed, all of these stay in the file, shown or not.

Left out in silence, since they change no value: print settings, macros (which are never run). What waits for Rally is in section 6.

## 4. How a file is changed

**1. A change is plain data** (`rackmac-sheets/changes.rkt`), the same for both kinds of file: these cells with these texts, these rows gone, this order of rows. `actions.rkt` makes them of what is selected, and knows nothing of files.

**2. In a CSV file it becomes the smallest edits of the text** (`csv-edit.rkt`), so the quotes, separators and line ends of all else stay, and Undo is that of every text.

**3. A .xlsx document is the bytes of its file and its changes since.** Each change is written into the XML of the rows it is about and into what else names cells: formulas on every sheet, names, merged cells, tables, conditions, lists,
comments, links, drawings, the ranges of charts, and the rules of other sheets (`workbook.rkt`, `sheet-xml.rkt`, `moved-parts.rkt`). Saving puts those parts in place of the old ones and leaves every other part byte for byte. Undo is the document of before.

- *Rejected:* writing a new workbook from what Rackmac understands. It would lose what Rackmac does not know.

**4. Formulas are worked out again for the cells that hang on a change** (`calculate.rkt`, about 150 functions, and array formulas with one result; one that fills several cells is left to Excel). One that cannot be shows **?**, never its old value, and is saved without a value. The file asks Excel to work everything out when it opens it.

**5. What Rackmac cannot do rightly it refuses, in a sentence:** a part of an array formula, sorting over merged cells or so that a formula would lose the cells it uses, another heading for a table's column that formulas or names use, adding or deleting columns of an Excel table or its headings, rows and columns of a sheet with a pivot table, and a file too large to be read whole.

**6. What is typed is what Excel would make of it:** a number, a percent, money, a date, a time, yes or no, a formula after `=`, and a text after `'`. Zeros at the front and long numbers stay texts. In a CSV file what is typed is what is written. In a .xlsx file a column gets wider for a date or a number that does not fit, unless its width was set in the file.

**7. A cell opens for typing with what it holds**, not with what it shows: its formula, 3.14159 where 3.14 shows, 12.5% where 13% does. A date opens as it shows, or as 2026-03-04 where its format leaves the day or the
time out (`text-to-edit`, with Rally 0.12's `#:cell-edit-text`).

**8. A look is a new style in the file's list**, like the cell's old one but for its bold, fill or number format, since other cells may have the old one. Rackmac offers bold, three fills, five number formats and three alignments; not every choice that Excel has.

**9. A sheet's name stands in many parts, and with a sheet others go.** So a new name and Delete Sheet change the bytes of the parts, and the file is read again. The formulas, names, charts, links and tables that use a sheet follow its new name.
A sheet that others use in formulas, names or charts is not deleted; Rackmac says so. The parts that only a deleted sheet or chart had, such as its comments, leave the file.

**What a person deletes is not sent along** (`leftovers.rkt`). When a changed file is saved, these copies of its cells go or are brought up to date: the list of texts, the numbers and words kept in charts, the values of another workbook once
no formula uses it, the order of calculation, the small preview picture, the log of changes of a shared workbook, and the old names of sheets in the file's description of itself.

These stay, on purpose:

- **Pivot tables and data models** keep a copy of their rows until they are refreshed in Excel. The sheet says so after the first change.
- A comment stays when its cell is only emptied, as in Excel, and goes with its row, column or sheet. The line above the table shows it, and Delete Comment takes it away.
- The values of another workbook stay, all of them, as long as one formula uses it, and its path stays in any case.
- The names of the people who wrote comments, and the author in the file's properties.
- What a chart keeps of cells that it names in a way Rackmac does not read, such as by a defined name.
- A name with a text or a number of its own, and what an Excel add-in or a macro has put in a part of its own.

**10. Several selected cells show their sum, average and count** in the line above the table, in the number format of the first. Insert Sum adds up the numbers above the chosen empty cell, or left of it, or the selected ones.
A column whose edge is dragged keeps its width in a .xlsx file, as one step of Undo; a CSV file has no place for it.

**11. The comments of a .xlsx sheet show above the table** when their cell is chosen (`comments.rkt`), and a button says how many cells have some and goes to the next. Excel 365's threads are read too; the notes that stand in for them in older
programs are not shown. The cells themselves have no mark yet, as Rally's table has no place for one. Those of `.ods` and `.xls` files are not read.
New Comment or Answer (`new-comment.rkt`) writes a note, which every version of Excel shows. An answer to a note is written below it in the same note, and an answer in a thread becomes one of the thread, and stands in its note for older programs.

**12. Wrapped text makes its row as high as it needs**, unless a person has set the height in Excel: the height that a program worked out is left out of the file, and each works out its own. More and Fewer Decimals change the number format of each
selected cell, so money stays money. Freeze Headings keeps the rows down to the table's headings, in the file too.

**13. Merging cells loses nothing:** when one of them besides the first has something in it, Rackmac refuses and says what to do, where Excel throws the others away. Cells of an Excel table are not merged.

**14. Hidden rows and columns** are left out of the table as before, and can now be hidden, and shown again all at once. Rows that a filter leaves out are shown again only by Clear Filter.
SUBTOTAL and AGGREGATE on the same sheet follow.

**15. The Sheet menu** has what is about a whole sheet: a new one, its name, its place among the others, deleting it, what is hidden and what stays in view, and its comments. A sheet moves past the next one that shows. Its place counts for names that are
one sheet's alone and for the sheet that shows first, so those are counted again (`sheet-moved`).

**16. Copy Sheet** (`copied-sheet.rkt`) gives the copy charts, comments and Excel tables of its own, and what its formulas say of the sheet is then about the copy. Pictures are shared. A pivot table's cells are copied as values, and a sheet with
buttons is refused.

**17. Filter by Values** (`file-filter.rkt`) is the filter that the file keeps, for the sheet or for the Excel table at the chosen cell, so Excel shows the same rows and has its arrows. Several columns can have one. It is one step of
Undo. The other filter, by conditions, is only of the view and changes no file. A filter of Excel's by a condition, a colour or the ten largest is kept, and can be cleared but not changed. SUBTOTAL leaves out the rows that a filter hides. A
filter is not applied again by itself when cells change, as in Excel.

**17a. A sheet or a list of sheets that its author protected** is changed like any other (owner, 2026-12-29). The protection stays in the file, no password is asked for, and a line above the table, or the bar above the document, says it. For a person who turned on Follow the author's restrictions, a protected sheet takes typing in the cells that it leaves open and nothing else.

**18. Find with All sheets** goes on in the next sheet at the end of one. Replace All in all sheets is one change (`on` in `changes.rkt`), so one Undo takes it back, and it is refused as a whole when one of the sheets that it would change cannot be
changed.

**19. What a file allows in a cell** (data validation; `allowed.rkt`): the file's own words show above the table, Choose from List (Alt+Down, as in Excel) puts a value of the list in the cell, and what is typed, pasted or replaced there and not allowed is refused with the
file's answer. Where the file only warns, the value stays and the answer shows. As in Excel, emptying a cell and filling cells from others are always allowed, and a value that was there before is left alone. What a rule's formula comes to and
Rackmac cannot work out is allowed. Rules cannot be made or changed here, and are kept.

**20. Tables go in and out of .xlsx files** (`new-workbook.rkt` writes one from sheets of any reader; `typed-columns.rkt`). New .xlsx File is in the File menu. **Make a .xlsx File**, in the Table menu of a CSV file, opens a new one beside it. Each
column is one kind as a whole, the one that a person gave it or what its cells are: one 007 keeps the column as text, dates are dates in the order that they are written in, and a number keeps its decimals and its currency. Dates that could have the
day or the month first are read with the month first, and a message says so. **Save Sheet as CSV** writes the values as they are shown, and says what such a file does not have. **Edit a Copy**, for `.xls`, `.ods` and `.numbers`, opens a .xlsx file
with the cells, formulas, looks, widths, merged, hidden and frozen parts. The message says what is not in it: charts, hidden sheets, and formulas with names or with something else that cannot be taken along, which are there as their values.

**21. Pictures lie beside the table, as charts do** (`pictures.rkt`, `sheet-picture` in `rackmac-parts/sheets/drawings.rkt`): Rally's grid can carry nothing over its cells. They take a quarter of the room, or share the charts' part, and Hide Pictures gives it back. A
picture that is only linked to is not fetched. The files are kept with the workbook's bytes, since the sheets are made again after every change, and decoded once they show. Of a picture that is cropped only what is left shows, from `.xlsx`, `.xls` and `.ods` files.

**22. What a sort leaves in its place** (`rows-to-order` in `actions.rkt`, `check-headings-stay` in `workbook.rkt`). With one cell chosen, the rows are those of the Excel table that it is in, or those below the headings of the file's filter; otherwise the
filled cells around it. Headings stay, and so does the total row of an Excel table, or a last row whose formula adds up the ones above it. Rows that a person selects are sorted as they are, but a sort that would move the headings of an Excel table or a
filter, or a table's totals, or that mixes a table's rows with others, is refused with a sentence. Subtotals between the rows are sorted along, as in Excel, and then add up other rows.

## 5. Limits for hostile files (#861)

Only the parts that are needed are unpacked, each up to a limit, whatever the file says of its size. There are limits on sheets, cells, characters, styles and merged ranges; a sheet past them is shown as far as it goes and
says so. What a file says of its own dimensions is not believed. Nothing outside the file is opened: links to other workbooks are left alone. An encrypted file is refused with a sentence. An old `.xls` is read by `rackmac-old-office` ([OLD-OFFICE.md](OLD-OFFICE.md)).

## 6. What is not drawn yet

Seen on 2026-12-25, when ten workbooks that Excel saved were drawn off screen and laid beside LibreOffice's pages: **the indent of a text** in its cell (rally #515), and a mark on a cell that has a comment (rally #500).

Since 2026-12-28 **words that are longer than their column go on over the empty cells beside them** and **cells have their borders** (rally #484, #485; `style-of` in `rackmac-parts/sheets/grid.rkt`). Numbers do not go on. A border keeps the kind that Excel's files name
(`border` in `sheet.rkt`), also from `.xls` and `.ods` files and into a new workbook. Rally draws three widths, and lines that are whole, double, dashed or dotted; dashes with dots are dashes. A black border is in the window's ink,
so that it shows in a dark window, unless its cell has a fill. Merged cells have the lines that the file keeps with the outer ones of them (`borders-at`). Lines from corner to corner are not read. A sheet whose file hides the grid lines has none here either (`sheet-grid-lines?`, from `.xlsx`, `.xls` and `.ods` files, and into a new workbook).

A width in characters is 8 pixels for each and 8 for the cell's margins (`width->pixels` in `sheet.rkt`), so that a number that Excel shows whole is whole here too. Columns under one character shrink to 4 pixels.

## 7. The steps, and where the work stands

| | Step | What Marc sees | |
|---|---|---|---|
| 1 | The library's table and CSV reader, the door `document-view`, the part with its table | **Opens a CSV file as a table**; selects, copies, finds; Show as Text | In `develop`, not tried |
| 2 | The Excel reader and its tabs | **Opens a budget or a price list** with its sheets, formats, colours and results | In `develop`, not tried |
| 3 | Borders and running text, when Rally has them | The same files look close to Excel | |
| 4 | Changing a CSV file in its table (#960) | **Corrects a colleague's list**: types, sorts, filters, fills, pastes, saves | In `develop`, tests pass, not tried |
| 5 | The same in a .xlsx file, with formulas worked out again (#735) and charts that follow | **Corrects a budget and sends it back** | In `develop`, tests pass, not tried |

On 2026-12-24 steps 1 and 2 were written. They compile, and the part loads with its two kinds of document. The reader's tests, in `rackmac-sheets/tests/`, pass since the same day, on
files made up for them and none from Excel. **Nobody has opened a file in the window**, and no time or memory was measured, so how a large
file behaves is not known. `rackmac-shell/tests/shown-files-test.rkt` opens a CSV file and
a .xlsx file through the app, without a window on the screen, and tries the table, the tabs, Find and Show as Text.

Where it is: `rackmac-sheets/` reads and has no window; `rackmac-shell/sheets.rkt` is the library `rackmac/sheets`, which has no window either; `rackmac-shell/document-pane.rkt` is the door; `rackmac-parts/sheets/` is the part, with the kinds of document, the grid, what is chosen in it (`chosen.rkt`) and the commands. A copy of the part carries all of that. Charts and pictures are drawn with `rackmac/drawings`.

**11. A person can say what a column of a CSV file has** (Table menu, Kind of Column): text, numbers, or dates in one of three orders. Sorting and the filter go by it, and text stands at the left. Otherwise it is worked
out from the cells, where 3/4/2026 is a day in March. The choice belongs to the open table, by the column's heading: the file does not change, and closing it forgets the choice, as does another heading. Excel's cells say
themselves what they are.

Time, first measured on 2026-12-24 on Marc's Mac while other work ran, without a window: in a made-up sheet of 50,000 rows with a formula in each, reading takes 0.6 to 1.1 seconds, the first change 0.7 to 1.1, each one after
it 0.1 to 0.3, a row put in at the top 3 to 7, and writing the file 0.6 to 1.2.

On 2026-12-25 ten workbooks that Excel had saved, from Apache POI's test files, were changed here in about 1,300 ways, one at a time: cells, sorting, rows, columns, looks, comments, filters, charts and sheets. A program that knows nothing of Rackmac's reader
compared each saved file with its original, part by part and cell by cell. What it found is mended: columns and merged cells written with an end tag of their own damaged the file, lists on other sheets did not follow moved rows, and comments and links stayed
behind when their cells were sorted. A link inside the file (`location`) does not follow moved rows, as in Excel.

On the same day 68 workbooks, most of them from the same test files, were drawn here and laid beside LibreOffice 24.2's pictures of the same sheets, and looked at. Mended were shaded theme colours, which had come out grey, the marks of
lines in charts, the ends of a chart's axis, and numbers that a format's only condition leaves out. What tells the two apart at the first look is Rally's: numbers too long for their
cell. A number that has no room is never cut, as what is left would read as another one: with the format General it loses decimals, and with any other it is ####, which a double click on the edge of the column's name makes room for (`cell-fitted`, `rackmac-parts/sheets/grid.rkt`). A screen reader hears the #### too. Letters of several looks in one cell have that of the cell.

**No file that was saved here has been opened in Excel.**
