# Office files from before 2007

Rackmac opens Word files of Word 97 to 2003 (`.doc`, `.dot`) to read (#608). Excel's `.xls` (#609) and PowerPoint's `.ppt` (#610) are next.

## What a person sees

An old Word file looks as a new one does: headings, letters, lists with their numbers, tables, links, notes, comments and tracked changes, in the same
view, with the same outline. It cannot be changed, and Rackmac never writes to it. **Edit a Copy**, in the Edit menu and the context menu, opens a copy in
today's format, `.docx`, which can be changed and is saved where the person says.

A file that cannot be read says why: it needs a password, it is from before Word 97, it is an RTF file or a web page with the ending of a Word file, or it is
damaged. A `.docx` that somebody named `.doc` opens.

What is not carried over, neither to the view nor to the copy: pictures and drawings (`[Picture]` and `[Drawing]` stand in their place), the size and margins
of the page, columns, tab stops, colours and lines of table cells, text boxes, tables inside a cell (their words are there), macros, and headers and
footers other than the ordinary ones of the first section.

## How it works

`rackmac-old-office/` reads the file and makes a `.docx` of it in memory, with no other program. So Word's view, comments, notes and saving serve both.

| File | What it does |
|---|---|
| `doc.rkt` | `doc->docx`: which file it is, then its text by the table of pieces, cut into paragraphs |
| `doc-parts.rkt` | Where the text lies, what letters and paragraphs look like, styles, lists, fonts, comments |
| `settings.rkt` | The single settings of letters, paragraphs and table rows, by their numbers in [MS-DOC] |
| `write-docx.rkt` | The parts of the `.docx` |

`rackmac-shell/old-office.rkt` offers it to parts as `rackmac/old-office`, and `rackmac-parts/old-office/` is the part. Its kind, `old-word`, is a child of
`word`, so what is registered for Word documents is there for it. The document keeps the bytes of the old file, and those are what saving would write.

The file lies in a compound file, which `rackmac-compound/` reads (#604).

## What was checked

`rackmac-old-office/tests/doc-test.rkt`, and one case in `rackmac-shell/tests/shown-files-test.rkt`. The samples are made up: one by macOS's textutil, the others
by LibreOffice 24.2 from `.docx` files, with which they were compared: text and formatting are the same but for the picture and how a page break is said. **No
file written by Word itself was tried**, none from Word 97 to 2003, and none with a nested table, a drawing, or text in a code page other than Western.
