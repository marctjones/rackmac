# What of word processing belongs in Rally

_2026-12-30, a study on Marc's question whether "a full word processing editor is too much for rally", and whether that slows long Word files down. Measured on Rally 0.72 (`4de529f5`) and
Rackmac `70e826da`, in one Linux cloud container, without a screen. Nothing was changed in either repository. The recommendation is Claude's; Marc decides._

## 1. In short

- **The freeze has nothing to do with it.** Racket's full memory collection takes 241 ms with the long Word file on one long page and 248 ms with it on pages. With an empty window it already takes 239 ms.
  It goes by all that Rackmac, Rally and Racket hold, 248 MB. The Word file adds about 41 MB, and showing it on pages less than 1 MB.
- **An ordinary letter does cost more** on pages and in tables: about 10 ms in place of 7 in a document with everything, and 6 ms of the 10 would still be there without either. That is what the work costs, and
  the same code in Rackmac would do the same work.
- **Recommendation: move nothing into Rackmac.** Make the work cheaper where it is (rally #735), and keep what a word processor means by it out of Rally, as it is now.
- **If a smaller Rally is wanted for its own sake**, pages with their headers, footers and notes are the one piece to make a separate package. It would make nothing faster.

## 2. What is where

Rally knows no Word: no `.docx`, no tracked changes, comments, fields, footnote numbers, styles or numbering of headings. Those are in `rackmac-docx/` and `rackmac-parts/wordprocessor/`. What it has:

| Piece | Where in Rally | Who uses it |
|---|---|---|
| Paragraphs, lists | `rally-text/` | notes, web pages, mail, Word files, Rally's own demos |
| Tables in a text | `rally-text/table*.rkt`, `text-flow/tables.rkt`, `cells.rkt` | the table editor of notes, web pages, mail, paste, Word files |
| RTF and HTML | `rally-text/rtf/`, `rally-text/html/` | copy and paste of any styled text; HTML also for web pages and mail. RTF files are `rackmac-rtf/`, Rackmac's own |
| Where pages end | `mechanisms/page-layout.rkt` | the word processor, and **printing and PDF of every text**, notes and code too |
| Pages on the screen | `elements/text/sheets.rkt` | the word processor; Rally's notepad demo and gallery |
| Headers, footers, the foot of a page, sections, editing them in place | `page-foot.rkt`, `edges.rkt`, `edge-lines.rkt`, `margin.rkt`, and in `page-layout.rkt` | the word processor. Printing uses footers for page numbers |

The page modules are about 1,550 lines.

## 3. What each costs

### The collection of all memory, which is the freeze

The document has 403,000 characters, 20 tables, numbered items, a header, a footer and 156 footnotes. Median of five.

| | Held after a collection | The collection takes |
|---|---|---|
| Empty window | 247.7 MB | 239 ms |
| The Word file as one long page | 288.8 MB | 241 ms |
| The Word file on pages | 289.4 MB | 248 ms |
| Its words as plain text | 249.6 MB | 224 ms |

The spread between runs is some 30 ms, more than these differences. What shortens such a collection is a smaller program ([OPTIMIZATION.md](OPTIMIZATION.md)); what hides it is when it runs, as Rally 0.72 changed.
How much garbage a letter makes decides how often one comes, and there pages and tables do count: 7.9 MB a letter on pages, 4.1 without.

### A letter

Each file has the same 1,400 paragraphs (about 390,000 characters) and one thing more. The time is from the key to the end of the frame, without collections and without a screen, for 100 letters in the middle; the lower of two medians, in ms.
Two programs ran at once, and single runs were up to half as much again, so differences under 1 ms mean little.

| The file has | Rackmac, on pages | Rackmac, one long page | Rally alone, on pages | Rally alone, one long page | Rally alone, only its words |
|---|---|---|---|---|---|
| paragraphs | 7.0 | 5.9 | 4.4 | 3.4 | 2.3 |
| a header and a footer | 7.1 | 5.7 | 4.4 | 3.3 | 2.4 |
| numbered items | 7.7 | 5.8 | 4.2 | 3.4 | 2.3 |
| 156 footnotes | 10.0 | 6.7 | 6.1 | 3.8 | 2.4 |
| 20 tables | 10.7 | 6.7 | 7.1 | 5.3 | 2.3 |
| all of these | 10.3 | 6.6 | 7.8 | 5.7 | 2.8 |

"Rally alone" is the same document with the same look in a window that has only Rally's text view. So:

- **Pages** cost 1 to 2 ms by themselves and 3 to 4 with footnotes or tables. **A header and a footer** cost nothing that can be seen.
- **Tables** cost about 2 ms in Rally alone also without pages.
- On a real screen the wait for the window system comes on top. There another long Word file took about 22 ms and the same length of plain text 14 (`studies/redesign/results/cloud-typing-freezes-2026-12-30.txt`).

### Where a letter's time goes

A profile of 900 letters in the document with everything, on pages: 30% of it goes to finding out which table a line is in, if any. For lines of ordinary text the answer "no" isn't remembered, so it is worked out again some 90 to 130 times a letter.
Rally found the same by itself (#735). Trials in a copy that was thrown away: with that answer kept, a letter took about 1 ms less, 10%, with and without pages. #735 names larger savings: keeping the lines that an edit left alone.

### A program that doesn't use them

- **Pages:** loading them takes 2.4 MB and about 10 ms, in every program with a text view. For a letter they cost a look at one property.
- **Tables:** a styled text without any table asks the question above too (read in the code, not counted). Plain text asks nothing.
- **RTF and HTML:** loaded when first used.

## 4. Could each move, and what would it take

**Tables: stay.** A table's row is one of the rows that Rally's text layout is made of, which is why the caret, the selection, undo, Find and a screen reader work in a cell as anywhere else. Outside Rally there would have to be a second
text view, or a way for a program to add kinds of rows to the layout. Notes, web pages and mail need them as much as Word files.

**RTF and HTML: stay.** They are what copy and paste of styled text is between programs. A program that copies bold words needs them.

**Where pages end: stays.** Every text that is printed goes through it.

**Pages on the screen, headers, footers, the foot and sections: could be a package**, and only together, since where a page ends depends on the height of its header and its notes. Rally's text view asks "is this on pages?" in 41 places in 10 modules that aren't about pages themselves,
and these call 31 procedures of the page modules. The page modules in turn use 77 names of the text layout, none of them public. So the interface would be:

- an "arrangement" that a text view is given: which rows are in view and where, how high all is, scrolling to a place and back, bringing the caret into sight, the nearest place to a point, what is painted beneath, children such as an open header, and what a screen reader is told;
- the rows and heights of the text layout as public names, which would then be hard to change, just while #735 needs to change them.

| | As a package of Rally's | In Rackmac |
|---|---|---|
| Typing | the same | the same at best. Slower if the interface hands over whole lists of rows where the view now asks for one |
| Undo, selection | the same, if the document stays Rally's | the same |
| Screen readers | the arrangement has to say pages and headers itself | the same, and Rackmac has to follow each change of Rally's bridges |
| Rackmac's parts and extensions | the same names by way of `rackmac/editor` | the same names, a new library behind them |
| Printing in other programs | needs the package for more than plain pages | page numbers and headers would be lost to them |
| Gain | 2.4 MB and 10 ms for programs without pages; a clearer line | about 1,500 lines less in Rally, and as many more in Rackmac |
| Cost | the interface above, and 12 test files to divide | the same, two repositories to change for each fault, and Rally's notepad without pages |

Other toolkits draw the line in the same place or further out. Qt's `QTextDocument`, part of Qt itself, has tables and pages and [reads and writes HTML and Markdown](https://doc.qt.io/qt-6.5/qtextdocument.html).
Headers edited in place and room for footnotes go further than that.

## 5. Recommendation

| Piece | |
|---|---|
| Paragraphs, lists, tables | Stay |
| RTF, HTML | Stay |
| Where pages end, printing | Stay |
| Pages on the screen, headers, footers, foot, sections | Stay for now. The only candidate for an optional package, and not before #735 is done |

And a rule for what comes next: Rally gets the place on the page, and Rackmac the meaning. Room at a page's foot is Rally's; what a footnote is, its number and its order are not. Columns of text, line numbers or
tracked changes for Word files go by the same question: would a program that only prints a letter want it?

For the Rally project: #735, with the figures above.

## 6. What was not checked

A Mac, Windows, a real screen, a file of somebody's own, and whether a package would work as described: section 4 is from reading the code. The scripts and all output are in the project's files, `word-in-rally/`.
