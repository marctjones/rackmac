# Office files from before 2007

Rackmac opens the files of Word (`.doc`, #608), Excel (`.xls`, `.xlt`, #609) and PowerPoint (`.ppt`, `.pps`, #610) from 97 to 2003 to read.
Templates of Word and PowerPoint (`.dot`, `.pot`) are left out: files with these endings are mostly text, of Graphviz and of translators.

## Word: what a person sees

A .doc file looks as a new one does: headings, letters, lists with their numbers, tables, links, notes, comments and tracked changes, in the same
view, with the same outline. It cannot be changed, and Rackmac never writes to it. **Edit a Copy**, in the Edit menu and the context menu, opens a copy in
today's format, `.docx`, which can be changed and is saved where the person says.

A file that cannot be read says why: it needs a password, it is from before Word 97, it is an RTF file or a web page with the ending of a .doc file, or it is
damaged. A `.docx` that somebody named `.doc` opens.

Each section keeps its own paper, margins, columns, headers and footers, and pictures, text boxes, check boxes and tab stops come over too. The view draws them as far as it does
those of a new file: all pages have the paper and headers of the first section, and a text box is named in its place.

What is not carried over, neither to the view nor to the copy: other drawings and pictures in Windows' or the Mac's own formats (`[Drawing]` and `[Picture]` stand in their place),
the lines and colours of paragraphs and table cells, frames, tables inside a cell (their words are there), and macros.

## Excel: what a person sees

A .xls file shows as tables, as a new one does: its sheets as tabs, number formats, fonts, fills, borders, merged cells, hidden and frozen rows and columns, and
the formula of a cell in the line above the table. It cannot be changed, and Rackmac never writes to it. **Edit a Copy** opens one as a new .xlsx file ([SHEETS.md](SHEETS.md), point 20). A formula shows
the value that the program that wrote the file had for it, but for TODAY and NOW and what hangs on them; one that cannot be put in words shows only its value, and the sheet says so.

A file with a password, from before Excel 97, or that is really a web page says so. A `.xlsx` that somebody named `.xls` opens. Its pictures
lie beside the table, as those of a .xlsx file do. Charts, conditional formatting, shapes, comments and links of an old file are not shown; the sheet says so of the first three.

## PowerPoint: what a person sees

A .ppt file shows as slides, as a new one does ([SLIDES.md](SLIDES.md)): the small slides, the large one, the notes, Find, Copy and the slide show. Text has its fonts, sizes, colours, levels,
bullets, numbers and web links; pictures, shapes, groups, backgrounds and what the master has on every slide are there, and hidden slides are left out of a show. Nothing can be changed, and Rackmac never writes to the file. **There is no editable copy yet.**

A line above the slide says what is missing: pictures in the Mac's old format (PICT), a date that PowerPoint fills in as it opens the file, a picture that fills a shape and cannot be shown, and shapes shown
as plain boxes. WordArt is shown as plain words in its colour. Freehand drawings, turned and mirrored shapes and groups, turned text, and gradients with any number of colours are drawn. **Not shown and not said:** animations, sound, film, comments, shadows, and tab stops. An embedded object, such as a chart, is the picture that the file has of it. A table is cells beside each other, as the file keeps it.

A file with a password, from before PowerPoint 97, or that is damaged says so. A `.pptx` that somebody named `.ppt` opens.

## How it works

`rackmac-old-office/` reads the file and makes a `.docx` of it in memory, with no other program. So Word's view, comments, notes and saving serve both.

| File | What it does |
|---|---|
| `doc.rkt` | `doc->docx`: which file it is, then its text by the table of pieces, cut into paragraphs |
| `doc-parts.rkt` | Where the text lies, what letters and paragraphs look like, styles, lists, fonts, comments |
| `doc-drawings.rkt` | The pictures and boxes of a .doc file, in a line and beside the text |
| `settings.rkt` | The single settings of letters, paragraphs, table rows and sections, by their numbers in [MS-DOC] |
| `write-docx.rkt` | The parts of the `.docx` |
| `xls.rkt` | The records of a .xls file, straight into the sheets of `rackmac-sheets` |
| `ppt.rkt` | The records of a .ppt file, straight into a deck of `rackmac-slides`: where each part is after the last save, masters, shapes, pictures, notes |
| `ppt-text.rkt` | The words of a slide with their looks: the master's five levels, the shape's ruler, and what the text says itself |
| `drawing-records.rkt` | The records of drawings and the store of pictures, for .doc, .ppt and .xls files alike |
| `drawn-outline.rkt` | The outline of a freehand drawing from its points and steps, and the formulas in it |
| `xls-formula.rkt` | A formula's steps as text, with the table of functions |

`rackmac-shell/old-office.rkt` offers it to parts as `rackmac/old-office`, and `rackmac-parts/wordprocessor/old-word.rkt` has its kind, `doc`, a child of
`docx`, so what is registered for .docx documents is there for it. The document keeps the bytes of the old file, and those are what saving would write.

.xls and .ppt files come in through `rackmac/to-read` ([OPEN-DOCUMENT.md](OPEN-DOCUMENT.md), section 3), as `.ods` does.

The file lies in a compound file, which `rackmac-compound/` reads (#604).

## What was checked

**PowerPoint:** `rackmac-old-office/tests/ppt-test.rkt`, and one case in `rackmac-shell/tests/to-read-test.rkt`. Two files that LibreOffice 24.2 made of `.pptx` files were compared with these, shape by shape: places, fills, lines, text and
its looks, pictures, a group, a link, a numbered list, a hidden slide and the master's logo are the same, but for the colour of the link, which the old file's own scheme gives, and the table. Made by hand, from Microsoft's description of the format, as LibreOffice does not write them: text
that stands in the outline, a file saved twice, footers and slide numbers, a turned shape, gradients, a freehand drawing, a mirrored group, a drawing that is not shown, and **a file with a password**. Files damaged on purpose, and small ones that ask for endless work, end soon with slides or a sentence. On 25 December 2026, 75 real files from the test
files of Apache POI, 238 slides, were drawn and compared by eye with LibreOffice's pictures of them, not with PowerPoint's. What differs: Windows and Mac drawings, tab stops, and the gradients of a few shapes that are turned by 270 degrees.

**Excel:** `rackmac-old-office/tests/xls-test.rkt`, and one case in `rackmac-shell/tests/to-read-test.rkt`. A file that LibreOffice 24.2 made of a `.xlsx` was compared with it cell by cell:
over 300 formulas, with about 230 functions, and the looks are the same, but for what LibreOffice itself changed. Frozen rows, shared formulas, whole rows and names of add-ins were made by hand,
as LibreOffice did not write them. On 25 December 2026, 79 real files from the test files of Apache POI were read
and their sheets compared by eye with LibreOffice's pictures of them, not with Excel's: rows are now as high as the file says, and pictures show.

**Word:**

`rackmac-old-office/tests/doc-test.rkt`, and one case in `rackmac-shell/tests/shown-files-test.rkt`. The samples are made up: one by macOS's textutil, the others
by LibreOffice 24.2 from `.docx` files, with which they were compared: text and formatting are the same but for how a page break is said.
On 25 December 2026 all 159 .doc files among the test files of Apache POI, many of them written by Word, were turned into .docx: each gave a document or a sentence that says why not.
The first pages of 23 were compared by eye with LibreOffice's pictures of them, not with Word's.
