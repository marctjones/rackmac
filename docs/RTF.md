# RTF files: how they are changed and saved

_Written by Claude on 2026-12-25 (#611). Marc asked for it that day: "Add rtf editing". The choices below are Claude's; Marc can overrule any of them._

## 1. What it is

An `.rtf` file opens in the word processor, as a `.docx` document does, and is saved as `.rtf`: what WordPad, TextEdit, Word and LibreOffice write. **File > Open a Copy as .docx** gives a Word document of it. Until 2026-12-25 such a file could only be read.

## 2. What a file cannot do

| | |
|---|---|
| Run something, or load something from the internet | Nothing here can. Embedded objects are kept as they are and never started, and pictures and fields that name another file are not followed |
| Take all the time or memory | Files of up to 256 MB and 20 million letters. How deep groups may stand in each other, how many cells a row may have and how often a row's words may be repeated have limits (`rackmac-rtf/lex.rkt` and `read.rkt`) |
| Harm by being damaged | A damaged file shows what can be read of it, or is refused in a sentence |

## 3. How it is made

There is one word processor, and `rackmac-rtf/` stands beside it as `rackmac-odf/` does ([OPEN-DOCUMENT.md](OPEN-DOCUMENT.md), section 5). It needs no part of the editor. The file becomes a `.docx` document in memory that carries the file along, and that is made into the file again when it is saved.

| | |
|---|---|
| `lex.rkt`, `words.rkt` | The file as control words, groups and letters; what is known of each word |
| `read.rkt`, `blocks.rkt`, `looks.rkt` | What it says: its texts, each cut into **units**, one for each paragraph, cell and row, and each unit a stretch of the file's own bytes; tables; fonts, colors, styles and lists |
| `as-word.rkt` | The `.docx` document, in which each paragraph and table says which unit it is |
| `wanted.rkt`, `raw.rkt`, `tables.rkt` | What a changed paragraph is to have; bytes of the file; rows |
| `from-word.rkt` | The file again |

- **What was not changed is written as it was.** Without a difference the file keeps its very bytes. Otherwise each unit that did not change stays byte for byte, with all that Rackmac does not know in it. A changed one is written anew with its own words, but for those whose value is another now.
- **Nothing wrong reaches the file.** Each file that is written is read again, and its words, looks, lists, cells, notes, comments, tracked changes, pictures, pages, headers and footers are compared with those in the window. When they are not the same, the file is not saved and the person is told.
- **What cannot be saved is refused in a sentence**, at once where a command can know it, or else when the file is saved or copied against a crash, with an Undo button.

| | |
|---|---|
| Can be changed | Words, spaces and tabs; styles and headings, by using them; bold, sizes, fonts, colors, languages and the other looks of letters; alignment, space, indents, tab stops, borders and shading of paragraphs; lists and their levels; links; tables, their rows and columns; comments; footnotes and endnotes; page and section breaks; headers and footers; the page's size, direction and margins; new pictures (PNG, JPEG) and the size of those there are; tracked insertions and deletions |
| Stays as it is, and can be taken away with its paragraph | Shapes, text boxes, embedded objects, formulas, form fields, bookmarks, tables of contents, and every word that Rackmac does not know |
| Is refused, the commands grey from the start where one makes it | Changing what a style is; two tables without a line between them; answers to comments and marking them as dealt with; GIF and SVG pictures; tracking of formatting and of rows and columns; changes inside a table of contents; new tables of contents |

## 4. Where the work stands

Done on 2026-12-25. Tested without a window on the screen: `rackmac-rtf/tests/` and `rackmac-shell/tests/rtf-files-test.rkt`.

Tried on 608 files from the tests of LibreOffice and Apache Tika, which are not in this repository. Among them are files that Word, WordPad, TextEdit and LibreOffice wrote. All open, and all are written as they were when nothing is changed. A letter typed in was saved in 408 of the 415 that have words; the other 7 have their words in parts that are only shown. About twenty other kinds of change were tried on each file. Of 16 files, 143 changed copies were opened in LibreOffice and their words and number of pages compared with the original's: only the change was new. Their look was not compared. A footnote in a paragraph that stands in a frame does not show there, which is LibreOffice's limit.

On Marc's Mac a file of 100 KB and 1,000 paragraphs opens in 0.2 s, where the reader that could not write took 0.01 s, and a change to it is written and checked in 0.3 s. One of 300 KB opens in 0.5 s.

Not tested: opening a saved file in Word or WordPad; an `.rtf` file that came with a saved message; how a file looks to a person in the window; Windows and Linux.

What is left is in #995.
