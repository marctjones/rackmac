# Files of Numbers, Pages and Keynote

Rackmac opens files of Apple's Numbers (`.numbers`, #607) to read. Pages (#605) and Keynote (#606) are to come.
Apple publishes no description of these files. What is here was found out from the files and from the programs themselves, and a new version of them may change it.

A file with a password, from iWork '09 or before, of another of the three programs, or that is damaged says so. A file that is a folder, as the programs can also save it, is not
opened: saving it as a single file is a choice in their File menu.

## Numbers: what a person sees

Each table is a tab, as a sheet of Excel is. Numbers puts several tables on one sheet; then a tab has the names of both, "Budget – Costs". Values show as Numbers
shows them: numbers, money, percentages, fractions, dates, durations, check boxes (TRUE and FALSE) and the person's own formats. Fonts, fills, alignment, merged cells, widths, heights, hidden rows and columns
and frozen headers are there. Nothing can be changed, and Rackmac never writes to the file. **There is no editable copy yet.**

The table's notes say what is not shown: the formulas themselves (their cells show the values that Numbers had), charts, pictures and drawings beside the table, colours that depend on values, comments, and
sheets without a table. The words of text boxes beside a table are among the notes. **Not shown and not said:** the lines of cells, the colours of alternating rows, categories, stars and sliders
(their numbers are there), and the conditions of a person's own format.

## How it works

`rackmac-iwork/` reads the file with no other program.

| File | What it does |
|---|---|
| `message.rkt` | Messages in the wire format of Protocol Buffers, without their definitions: a field is asked for by its number |
| `main.rkt` | The package, its packed parts, and the objects in them by their numbers; what cannot be opened, in words |
| `looks.rkt` | Styles that take after others, colours, and number formats as Excel's codes |
| `words.rkt` | The words of a text without their looks |
| `numbers.rkt` | Tables, straight into the sheets of `rackmac-sheets` |
| `dump.rkt` | For programmers: `racket rackmac-iwork/dump.rkt FILE [OBJECT]` prints what is in a file |

A file is a zip package. Its parts `Index/*.iwa` are packed with Snappy, in pieces, without the checksums that Snappy's own files have. Unpacked, each is a row of objects: a number, a
type and a message, which names other objects by their numbers. Object 1 is the document. Its type is 10000 in Pages and 1 in the two others, where Keynote's always has field 2. Types and fields that
nobody asks for are left alone, so a file of a newer program is read as far as it is the same.

A table (type 6001) keeps its cells in tiles of 256 rows. A row is a run of bytes and the place in it of each column's cell. A cell is twelve bytes and what follows them: the second byte is the
kind, bits 8 to 11 say what follows, in the order of the bits: a number in sixteen bytes (a decimal of IEEE 754), one in eight, seconds since 2001, then numbers of four bytes for the entries of the table's lists: text, rich text,
styles, the formula, formats, a comment.

It comes in through `rackmac/to-read` ([OPEN-DOCUMENT.md](OPEN-DOCUMENT.md), section 3), as `.ods` does.

## What was checked

`rackmac-iwork/tests/`, and one case in `rackmac-shell/tests/to-read-test.rkt`. The files of the tests are made there, by hand: nothing of Apple's is in the repository. Beside
that, all 40 templates that come with Numbers 14.4 were read once, where they are installed, without opening the program: 162 tables, with their values, formats and merged cells, none refused, the slowest in 40 ms. **No file that
a person made in Numbers was tried**, nor one of another version.
