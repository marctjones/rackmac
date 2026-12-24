# OpenDocument files: how they are shown

_Written by Claude on 2026-12-24 (#501, #695, #696). What is decided is in [FORMATS.md](FORMATS.md): to read only. The choices below are Claude's; Marc can overrule any of them._

## 1. What it is

The files of LibreOffice and OpenOffice open in the views that Word, Excel and PowerPoint files have, and cannot be changed. Saving one, or saving it under another name, writes the bytes that were read.

- **Text documents** (`.odt`, `.ott`): styles, lists with their numbers and bullets, tables, pictures, links, footnotes, comments and tracked changes, as in a Word document, with the outline and the notes beside the text. What is in a text box stands after the paragraph that the box is in. Headers, footers and line spacing do not show, and a formula or another program's object is only named.
- **Spreadsheets** (`.ods`, `.ots`): the sheets as tables, with number formats, bold, colours, borders, merged and hidden cells, the rows that stay in view, and charts. Find, Copy, Filter and Save Shown Rows As work; what would change a cell is not in the menus. Formulas show what LibreOffice had for them, since Rackmac works nothing out here, and the cell's formula reads as Excel writes it. Conditional formatting, comments on cells, and pictures on a sheet are named above the table as not shown.

## 2. What a file cannot do

| | |
|---|---|
| Run something, or load something from the internet | Nothing here can. Macros and links to other files are not read |
| Take all the time or memory | A file says how often a row or a cell is there, up to the last one of a sheet. What is empty is counted and never written out, and all sheets together have at most 2,000,000 cells. A text has at most 20,000,000 characters. The parts of a file are read up to a size, and its trees up to a depth |
| Open though it has a password | It is refused, and the person is told why |

## 3. How it is made

`rackmac-odf/` reads the files and needs no part of the editor. `package.rkt` opens one, `styles.rkt` works out styles with those that they come from, `data-style.rkt` makes Excel's format codes of number formats, `chart.rkt` reads charts, `sheets.rkt` makes the same sheets as `rackmac-sheets` does of an Excel file, and `text.rkt` the same text with properties as `rackmac-docx` does of a Word document, without what is there for writing one.

`rackmac-shell/to-read.rkt`, the library `rackmac/to-read`, is **the way in for every format that is read into something the app can show already**. A format is one `format-to-read` in a list there: its name, its files, a quick check that gives a sentence for a file that cannot be opened, and the slow reading, which runs on another processor. The part makes a kind of document of each: for `sheets-to-read`, `rackmac-parts/sheets/to-read.rkt`, for `slides-to-read`, whose readers give a `slides-view` of `rackmac-slides`, `rackmac-parts/slides/to-read.rkt`, and for `texts-to-read`, `rackmac-parts/word/to-read.rkt`, where the reading is done as the file opens. What such a document holds is its file's bytes, and nothing else is ever written.

## 4. Left for later

Writing these files, and keeping what they have when they are changed (#501).
