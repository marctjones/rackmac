# OpenDocument files: how they are shown, changed and saved

_Written by Claude on 2026-12-24 (#501, #695, #696). What is decided is in [FORMATS.md](FORMATS.md): to read only at first, with the editing of texts next (#501). The choices below are Claude's; Marc can overrule any of them._

## 1. What it is

The files of LibreOffice and OpenOffice open in the views that .docx, .xlsx and .pptx files have. **Text documents and presentations can be changed and saved** (sections 5 and 6). Spreadsheets cannot: saving one, or saving it under another name, writes the bytes that were read.

- **Text documents** (`.odt`, `.ott`): styles, lists with their numbers and bullets, tables, pictures, links, footnotes, comments and tracked changes, as in a .docx document, in the word processor itself, with the outline and the notes beside the text. **Open a Copy as .docx** in the File menu makes a `.docx` of one; a shape or a chart that .docx files say in another way is not in the copy. What is in a text box stands after the paragraph that the box is in. Headers, footers and the page's size are shown and changed with the commands for pages, as in a .docx document. Line spacing does not show, and a formula or another program's object is only named.
- **Spreadsheets** (`.ods`, `.ots`): the sheets as tables, with number formats, bold, colours, borders, merged and hidden cells, the rows that stay in view, charts and pictures. Find, Copy, Filter and Save Shown Rows As work; what would change a cell is not in the menus. Formulas show what LibreOffice had for them, but for TODAY and NOW and what hangs on them, which are worked out as the file opens, and the cell's formula reads as Excel writes it. Conditional formatting, comments on cells, and shapes on a sheet are named above the table as not shown.
- **Presentations** (`.odp`, `.otp`): slides as those of a .pptx file, with their list, notes and the slide show: the master page's background and shapes, footers and slide numbers where a slide asks for them, text with the levels of its outline, every shape that LibreOffice has, lines and connectors, gradients, pictures with what is cut off them, tables with their designs, and charts. Words and pictures are turned as their shapes are. Shadows, hatching, a picture behind a chart, three-dimensional drawings, films, the day's date and movements between slides do not show; of all but the shadows and the movements the person is told on the slide.

## 2. What a file cannot do

| | |
|---|---|
| Run something, or load something from the internet | Nothing here can. Macros and links to other files are not read |
| Take all the time or memory | A file says how often a row or a cell is there, up to the last one of a sheet. What is empty is counted and never written out, and all sheets together have at most 2,000,000 cells. A text has at most 20,000,000 characters, and so has a presentation, which has at most 100,000 shapes and 200,000 cells of tables too. Of a slide that would have more, what there is room for shows, and the person is told. The parts of a file are read up to a size, and its trees up to a depth |
| Open though it has a password | It is refused, and the person is told why |

## 3. How it is made

`rackmac-odf/` reads the files, writes texts and presentations, and needs no part of the editor. `package.rkt` opens one, `styles.rkt` works out styles with those that they come from, `data-style.rkt` makes Excel's format codes of number formats, `chart.rkt` reads charts, `sheets.rkt` makes the same sheets as `rackmac-sheets` does of a .xlsx file, and `as-word.rkt` a whole .docx document of a text (section 5). `slides.rkt` makes the same deck as `rackmac-pptx` does of a .pptx file, with `shapes.rkt` for outlines: a shape of LibreOffice's says in formulas how it is drawn, so no shape has to be known by its name. `lists.rkt` has the numbers and bullets of texts and slides.

`rackmac-shell/to-read.rkt`, the library `rackmac/to-read`, is **the way in for every format that is read into something the app can show already**. A format is one `format-to-read` in a list there: its name, its files, a quick check that gives a sentence for a file that cannot be opened, and the slow reading, which runs on another processor. The part makes a kind of document of each: for `sheets-to-read`, `rackmac-parts/sheets/to-read.rkt`, for `slides-to-read`, whose readers give a `slides-view` of `rackmac-slides`, `rackmac-parts/slides/to-read.rkt`, and for `texts-to-read`, such as Pages documents, `rackmac-parts/wordprocessor/to-read.rkt`, where the reading is done as the file opens. What such a document holds is its file's bytes, and nothing else is ever written. OpenDocument texts and presentations are not in that list, since they are edited.

## 4. Left for later

Writing spreadsheets (#695). For texts: the list at the end of section 5, and for presentations that of section 6 (#997).

## 5. How a text is changed and saved

There is one word processor, and it edits both formats, and RTF files in the same way ([RTF.md](RTF.md)). `as-word.rkt` makes a .docx document in memory of an OpenDocument text. That document also carries the file it was made of, and each paragraph, table, cell, list item, picture and mark in it says which element of the file it is. The editor changes this .docx document with the code that changes every other one, and that code keeps what it does not know, so these numbers stay where they belong. `from-word.rkt` makes the file again when it is saved.

- **What was not changed is written as it was.** The .docx document is compared with the one that the file gives when it is read anew. Without a difference the file keeps its very bytes. Otherwise an element whose part did not change is put back as it was read, with all that Rackmac does not know in it, and only the others are written anew, from what the file said of them and what is different now. New looks become automatic styles, as LibreOffice makes them. All other parts of the package stay, but for the small picture of the first page, which would be of the old text.
- **What cannot be saved is refused at once, in a sentence.** Commands that work on the file, such as those for footnotes and tables, try the way back before they show anything, and the rest is refused when the file is saved.
- **Pages are in another part of the file**, `styles.xml`. A master page there has the headers and footers and names the page's size and margins. `masters-of` in as-word.rkt finds the one that the text begins with, and the one after it where the first page is of a kind of its own, as in a letter: the two show as one section with another first page. Each header and footer is read and written by the code for the text, as a small text of its own whose styles are in `styles.xml` (`story-root`, `with-story`). In LibreOffice the header stands between the margin and the text and has a height; in a .docx document the margin goes to the text. So a new header takes half of the margin, and the text stays where it was (`with-layout`).
- **A new picture** is a part of its own in `Pictures/`, named after its bytes, so that the same one is there once, and stands in its line as a letter does (`new-picture`).
- **Nothing wrong reaches the file.** Each file that is written is read again, and its words, paragraphs, lists with their numbers, cells, looks, comments, notes, tracked changes, pictures, pages, headers and footers are compared with those in the window. When they are not the same, the file is not saved and the person is told.

| | |
|---|---|
| Can be changed | Words, spaces and tabs; styles, headings; bold, sizes, fonts, colours, languages and the other looks of letters; alignment, space and indents; lists and their levels; links; tables, their rows and columns, joined cells; comments with answers; footnotes and endnotes; page breaks before a paragraph; headers and footers with page numbers and tabs, also those of the first page; the page's size, direction and margins; new pictures in the text and in headers, and the size and the description of those in the text; tracked insertions and deletions, to make, accept and reject |
| Stays as it is, and can be taken away with its paragraph | Pictures, shapes, formulas, charts, text boxes, fields such as a date, bookmarks, sections, contents tables, tracked changes of formatting, macros, page styles, settings |
| Is refused, the commands grey from the start where one makes it | New cross-references and contents tables, columns and sections with pages of their own, a header or footer with a list or a note in it, the page's size in a file with several kinds of pages, comparing into the same file (it gives a .docx document); tracking of formatting and of rows and columns, for which the format has no record; deleting with tracking across a table's edge or a page break; bold or another look on a part of a field; an item put into a numbered list that stands elsewhere, where the numbers would come out otherwise |
| Is not changed at all | A text with a digital signature, as with .docx documents. A copy of it as a .docx document can be |
| Is taken out of a changed file | The small picture of its first page |

Opening a document of 96,000 characters and 400 paragraphs takes 0.045 s, where the reader that could not write took 0.027 s, and writing and checking it after a change 0.2 s, on Marc's Mac (2026-12-25). Writing happens at each pause in typing, for the copy that a crash leaves, so what the original gives is kept between two of them (`package-of` in from-word.rkt): one of 370,000 characters takes 1 s, where it took 3 s. When a change cannot be saved, a message above the document says so some seconds after it was made, with why and an Undo button (`refused-bar` in rackmac-shell/recovery.rkt).

Headers, footers, page numbers, margins and another first page were changed in 131 files of others (2026-12-25): all were saved, but for lines with a text box in them, which cannot be changed.

Tried on 75 of the 79 text templates and examples that come with LibreOffice: a letter typed in up to 20 places of each was saved. The other four hold styles and no text, and do not open.

## 6. How a presentation is changed and saved

The slides part has the same pane and the same commands as for a .pptx file ([SLIDES.md](SLIDES.md)), and `rackmac-shell/slide-files.rkt` goes to the code for the file at hand. `rackmac-odf/slides-edit.rkt` has the file as a value: the tree that was read, the tree as it is now, and the pictures that were put in. A change gives another value, and Undo goes back to the one before. The elements that a change does not touch stay the very ones that were read, and a file in which nothing changed keeps its bytes.

| | |
|---|---|
| Can be changed | Words on a slide, in tables and in the notes; bold, italic, underline, size and color of letters; alignment; where things are, their size and their order; new text boxes and pictures; copying and deleting them; new, copied, moved and deleted slides |
| Is not offered | Lists and their levels, links, colors of shapes and lines, new shapes and tables, rows and columns, another picture in the place of one, a choice of layouts. A new slide is made like one that there is |
| Is taken out of a changed file | The small picture of the first page, a signature, and pictures that nothing shows any more |

A box does not grow with its words in Rackmac: LibreOffice does that when it opens the file. What was copied from a .pptx file cannot be pasted here as it is, only its words or its picture.

`rackmac-odf/tests/slides-edit-test.rkt` changes a file through the library, and `rackmac-shell/tests/open-slides-test.rkt` in a window that is not on the screen. LibreOffice opened a changed file and showed every change (2026-12-29).
