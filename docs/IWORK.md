# Files of Numbers, Pages and Keynote

Rackmac opens files of Apple's Numbers (`.numbers`, #607), Pages (`.pages`, #605) and Keynote (`.key`, #606) to read.
Apple publishes no description of these files. What is here was found out from the files and from the programs themselves, and a new version of them may change it.

A file with a password, from iWork '09 or before, of another of the three programs, or that is damaged says so. A file that is a folder, as the programs can also save it, is not
opened: saving it as a single file is a choice in their File menu.

## Numbers: what a person sees

Each table is a tab, as a sheet of Excel is. Numbers puts several tables on one sheet; then a tab has the names of both, "Budget – Costs". Values show as Numbers
shows them: numbers, money, percentages, fractions, dates, durations, check boxes (TRUE and FALSE) and the person's own formats. Fonts, fills, alignment, merged cells, widths, heights, hidden rows and columns
and frozen headers are there. Nothing can be changed, and Rackmac never writes to the file. **Edit a Copy** opens one as a .xlsx file, with the values of the formulas ([SHEETS.md](SHEETS.md), point 20).

The table's notes say what is not shown: the formulas themselves (their cells show the values that Numbers had), charts, pictures and drawings beside the table, colours that depend on values, comments, and
sheets without a table. The words of text boxes beside a table are among the notes. **Not shown and not said:** the lines of cells, the colours of alternating rows, categories, stars and sliders
(their numbers are there), and the conditions of a person's own format.

## Pages: what a person sees

A Pages document looks as a .docx document does here: fonts, sizes, colours, headings with their outline, lists with their numbers and bullets, links, line and page breaks, tables, pictures, footnotes, comments with
their answers, tracked changes and a table of contents. It cannot be changed, and Rackmac never writes to it. **There is no editable copy yet.**

Rackmac shows no pages. What stands at a place of its own on a page, such as a text box, a picture or a table, comes **after the text**, page by page and from the top to the bottom; a page layout, which has no text that runs
through it, is only that. Charts, films and equations show as `[Chart]`, `[Embedded object]` and the like. **Not shown and not said:** headers and footers, what a section has on every page, lines and shapes without words that stand on a page,
columns, tab stops, the cropping of pictures, and looks inside a cell of a table.

## Keynote: what a person sees

A Keynote presentation looks as a .pptx file does here ([SLIDES.md](SLIDES.md)): the slides in order, with their backgrounds, text, lists, shapes, lines, pictures, groups and tables, what the layout puts under them, the presenter notes,
and the slide show. Slides that are skipped say that they are hidden, and have no number. Nothing can be changed, and Rackmac never writes to the file. **There is no editable copy yet.**

Beside each slide stands what it does not show: charts, animations, films (a still picture stands for them), comments, pictures between words, columns, frames and lines that look drawn by hand, and the form that a picture is cut to. Backgrounds of Keynote's own themes are often **not in the file**, only in the program: then their colour is shown, and said. A table has thin grey lines in place of its own.
**Not shown and not said:** shadows, reflections, letters filled with a gradient (they have one colour), the space between letters, bullets that are pictures (a dot stands for them), and transitions.

`.key` is also the ending of private keys. One that is text opens as text, as before (`text-instead` in `rackmac-shell/files.rkt`).

## How it works

`rackmac-iwork/` reads the file with no other program.

| File | What it does |
|---|---|
| `message.rkt` | Messages in the wire format of Protocol Buffers, without their definitions: a field is asked for by its number |
| `main.rkt` | The package, its packed parts, and the objects in them by their numbers; what cannot be opened, in words |
| `looks.rkt` | Styles that take after others, colours, and number formats as Excel's codes |
| `words.rkt` | The words of a text without their looks |
| `storage.rkt` | A text as paragraphs, and these as pieces of one look, with links, changes, comments and what is attached; the labels of lists |
| `drawn.rkt` | Where pictures, shapes and the like stand, and the bytes of pictures |
| `tables.rkt` | A table of any of the three programs as a sheet of `rackmac-sheets` |
| `numbers.rkt` | The tables of a Numbers file |
| `pages.rkt` | A Pages document as a text with the settings of a .docx document (`rackmac-docx/text.rkt`), written with `rackmac-docx/text-builder.rkt`, as `rackmac-odf` does |
| `keynote.rkt` | The slides of a Keynote file as a deck of `rackmac-slides`, with the looks that `rackmac-pptx/main.rkt` describes |
| `shapes.rkt` | A shape's outline, fill, line and room for text |
| `dump.rkt` | For programmers: `racket rackmac-iwork/dump.rkt FILE [OBJECT]` prints what is in a file |

A file is a zip package. Its parts `Index/*.iwa` are packed with Snappy, in pieces, without the checksums that Snappy's own files have. Unpacked, each is a row of objects: a number, a
type and a message, which names other objects by their numbers. Object 1 is the document. Its type is 10000 in Pages and 1 in the two others, where Keynote's always has field 2. Types and fields that
nobody asks for are left alone, so a file of a newer program is read as far as it is the same.

A table (type 6001) keeps its cells in tiles of 256 rows. A row is a run of bytes and the place in it of each column's cell. A cell is twelve bytes and what follows them: the second byte is the
kind, bits 8 to 11 say what follows, in the order of the bits: a number in sixteen bytes (a decimal of IEEE 754), one in eight, seconds since 2001, then numbers of four bytes for the entries of the table's lists: text, rich text,
styles, the formula, formats, a comment.

A text (type 2001) has its letters in one row, counted as in UTF-16, and lists that say from which letter on a paragraph's style, a list's style, a level, letters' style, a link, a change or a comment holds.
In the lists for paragraphs, an entry without an object goes on as the one before. A paragraph ends with a line feed, a page with U+0005, a section with U+0004. How far a list's text is from its label is said in the size of its letters.

A slide (type 5) names what is drawn on it, the lowest first, in field 42; a place for a title or text (type 7) that is not there is switched off. Its layout is a slide too, whose places are only hints. Place and size are in points, and stand in
the innermost of the messages that a thing is made of: a place for text is a shape with text, that is a shape, and that is something drawn. Angles go against the clock.

It comes in through `rackmac/to-read` ([OPEN-DOCUMENT.md](OPEN-DOCUMENT.md), section 3), as `.ods` does.

## What was checked

`rackmac-iwork/tests/`, and a case for each program in `rackmac-shell/tests/to-read-test.rkt`. The files of the tests are made there, by hand: nothing of Apple's is in the repository. Beside
that, the templates that come with version 14.4 were read once, where they are installed, without opening the programs. None was refused. **Numbers:** 40 files with 162 tables, with their values, formats and merged cells, the slowest in 40 ms.
**Pages:** 294 files, the slowest in 30 ms; a few were looked through, words and settings. None of them has a footnote, a comment, a tracked change or a link: these are only in the files made by hand, from the definitions in the program.
**Keynote:** 122 themes, each with one slide that is empty, and their 1,890 layouts, read as if they were slides; the slowest took 33 ms. For five themes the first eight to twelve layouts were drawn in memory and compared by eye with the
small pictures of them that Keynote keeps in the same files: places, sizes, colours, gradients, bullets and the parts of pictures agree. No theme has notes, a table, a chart, an animation, or a second slide, so these are only in the files made by hand.
What is turned or mirrored, in a group too, and where a turned picture stands that is cut, is only in the files made by hand as well. At which end of a line its arrow stands is a guess, and the slide says so.
How Keynote writes a link to the next, the last or a certain slide was not seen in a file either: `keynote.rkt` takes the form of Keynote '09, `?slide=next`, and a link in a form that it does not know leads nowhere.
**No file that a person made was tried**, nor one of another version.
