# CSV and Excel files: how they are shown, and in which steps

_Written by Claude on 2026-12-24, on Rally 0.11 (rackmac `ff3bd3f`). What is decided is in [FORMATS.md](FORMATS.md) and [DECISIONS.md](DECISIONS.md): readers first, good
and not perfect, only what offices use, in Racket, without another program. The choices below are Claude's; Marc can overrule any of them. Section 6 says what is done and what nobody has tried._

## 1. What it is

A `.csv`, `.tsv` or `.xlsx` opens as a table: letters across the top, numbers down the side, a line above it with the whole content of the chosen cell. An Excel file has its sheets
as tabs below. The person can select, copy and find. Nothing in the table can be changed yet, and a file that was not changed is never rewritten.

## 2. The choices

**1. A CSV file is a text, and the table is a view of it.** The document's value is the file's text, as decided before (D5b). So undo, saving and the check for changes by other
programs are those of every text, and **Show as Text** gives the ordinary editor, where the file can be edited today. The table is computed from the text in the background.
A file in UTF-8 with a byte order mark, UTF-16 or the old Windows encoding opens too, and is saved in the encoding it had.

**2. An Excel file is a kind of document of its own.** Its value is the file as read: the bytes and the names of the sheets. Opening checks only that much, since it happens on the
window's thread. The sheets are read in the background on another processor, and the table appears when they are there.

- *Rejected:* a text with tabs between the cells, as a Word document is a rich text. Everything that works on texts would then offer to edit it.

**3. One table for both.** `rackmac-sheets`, a library without Rally, makes the same `sheet` of a CSV text and of a sheet of Excel's: rows that have something in them, each with its cells.
Empty rows cost nothing, so a cell in the last corner of a sheet does no harm. The number format of a cell is applied when the cell is drawn.

**4. A part may show a kind of document in its own way.** The registry has a new kind of entry, `document-view`, for a kind of document: a procedure that is given a `document-pane`, which has the
document's value and what was computed from it, and takes what the person did, and gives a view. The window asks for one before it takes the text editor. Pictures and PowerPoint can use it later.

**5. Copy and Find are the window's own commands.** While the table has the focus, Copy takes the selected cells, with tabs and line breaks between them, as Excel and Numbers paste them. Find opens a bar over the
table and goes from cell to cell through what is *shown*: "1,200.00" is found by "1,200". It searches in small steps, so a long sheet does not hold the window.

**6. The numbers in a CSV file are shown as they are written.** Nothing is turned into a date or loses its zeros. What looks like a number stands to the right.

**7. Widths are a little larger than in Excel**, since Rackmac's font is wider than Calibri and a number that does not fit would be cut.

## 3. What of an Excel file is shown

| Shown | Not shown, and said above the table when a sheet has it |
|---|---|
| Every visible sheet, in the file's order | Pictures and drawings; charts other than bars, columns, lines, pies and scattered points ([CHARTS.md](CHARTS.md)) |
| Text, numbers, yes and no, errors; dates in both of Excel's calendars | Conditional formatting |
| The number formats of offices: thousands, decimals, percent, money, dates, times, fractions, `[Red]`, sections for negative, zero and text | |
| A formula's result as it was saved. The formula itself is in the line above the table | |
| Bold, italic, underline, strike, size, colour, fill, alignment, wrapped text | |
| Column widths, row heights, merged cells, frozen rows; hidden rows and columns stay hidden | |

Left out in silence, since they change no value: comments, data validation, print settings, macros (which are never run), filters' arrows. What waits for Rally is in section 5.

## 4. Limits for hostile files (#861)

Only the parts that are needed are unpacked, each up to a limit, whatever the file says of its size. There are limits on sheets, cells, characters, styles and merged ranges; a sheet past them is shown as far as it goes and
says so. What a file says of its own dimensions is not believed. Nothing outside the file is opened: links to other workbooks are left alone. An encrypted file and an old `.xls` are refused with a sentence.

## 5. What Rally 0.11 does not draw

Read in `grid-source.rkt` and `grid-view.rkt`, not tried: **borders of cells**, **a long text running on over the empty cells beside it**, and frozen columns (rally #478). The first two matter for how close a
sheet looks to Excel, and are reported to Rally's project. The reader has the borders already.

## 6. The steps, and where the work stands

| | Step | What Marc sees | |
|---|---|---|---|
| 1 | The library's table and CSV reader, the door `document-view`, the part with its table | **Opens a CSV file as a table**; selects, copies, finds; Show as Text | In `develop`, not tried |
| 2 | The Excel reader and its tabs | **Opens a budget or a price list** with its sheets, formats, colours and results | In `develop`, not tried |
| 3 | Borders, running text and frozen columns, when Rally has them | The same files look close to Excel | |
| 4 | Typing in a CSV cell, which edits the text | | |
| 5 | Typing in an Excel cell and saving, with every untouched part of the file as it was; then formulas (#735) | | |

On 2026-12-24 steps 1 and 2 were written. They compile, and the part loads with its two kinds of document. The reader's tests, in `rackmac-sheets/tests/`, pass since the same day, on
files made up for them and none from Excel. **Nobody has opened a file in the window**, and no time or memory was measured, so how a large
file behaves is not known. `rackmac-shell/tests/shown-files-test.rkt` opens a CSV file and
an Excel file through the app, without a window on the screen, and tries the table, the tabs, Find and Show as Text.

Where it is: `rackmac-sheets/` reads and has no window; `rackmac-shell/sheets.rkt` is the library `rackmac/sheets`, with the grid; `rackmac-shell/document-pane.rkt` is the door; `rackmac-parts/sheets/` is the part.
