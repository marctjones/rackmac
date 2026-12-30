# What was learned by watching Emacs

This extension was written from Org's public [syntax description](https://orgmode.org/worg/org-syntax.html) and [manual](https://orgmode.org/manual/). Where they leave something open, Emacs was asked. This is the record of that, so that anybody can judge how it was done.

**How.** We wrote small texts of our own (`extensions/tests/org/files/`), gave them to Emacs 31.1 with Org 9.8.7 (`emacs -Q --batch`), and looked at the tree that its documented function `org-element-parse-buffer` gives, or at the text
after a documented command ran on it. `extensions/tests/org/dump.el` and `commands.el` do that, and `trees/` has the answers. Random texts, made by `random-files.py`, were compared in the same way.

**What was not done.** Nobody opened the source of Org or of its tests, and nothing was copied from them or from the examples in its documents.

**How much it was.** Written from the description alone, the parser agreed with Emacs on 43 of our 61 files. The other 18 needed the rules below. Now it agrees on 60; the last, `entities`, agrees when it is told which names Org knows for characters (`\alpha` and so on). The extension does not have that list: it goes by the names of the HTML standard, so a name that only one of the two has reads differently. With Org's list it also agrees on 14 real files and on 9,977 of 10,000 random and damaged ones.

| What Emacs does that the description does not say, or says otherwise | Seen in (`files/`) |
|---|---|
| Letters are no bullets unless a setting says so | `letters-as-items` |
| `[x]` counts as a box, but has no value | `lists-parts` |
| Text on the line of a bullet or a footnote is always a paragraph; an empty item counts its own line as blank | `lists-parts`, `footnotes` |
| Where a list ends, blocks and drawers are skipped and LaTeX environments are not; `:end:` opens nothing there | `lists-with-blocks`, `lists-ends` |
| A priority may be in small letters and in the middle of a title; what stands before it is not in the title | `heading-parts` |
| Blank lines may stand between the planning line and the property drawer, and planning words are read in any case | `planning`, random files |
| `+--+`, a lone `*` and `#+begin: x` end a paragraph; a keyword with brackets in its name does not | `paragraphs-and-others`, random files |
| A table drawn with `+--+` needs a closing rule | `tables-grid` |
| Cells, titles and tags hold no line breaks | `line-breaks` |
| Sub- and superscripts take brackets up to three deep | `scripts`, random files |
| `'`, `$` and `%` count as letters of a word; between Chinese or Japanese and Latin letters is the edge of one; white space without width counts as white space | `markup-unicode`, random files |
| No plain or angle link inside the words of a link; a plain link takes balanced brackets two deep and ends in a letter, `-` or `/`; types are read in any case | `links`, `links-plain` |
| A range of dates may mix `<…>` and `[…]` | `timestamps` |
| `src_…` and `call_…` may go over several lines | `babel-inline`, random files |
| Of several sequences of states, a task without one starts with that of `#+TYP_TODO`, then of `#+TODO`, then of `#+SEQ_TODO`, wherever they stand | `own-states-two-lines` |
| A radio target counts only where it is read as one | `radio` |

**What commands do** (`org-toggle-checkbox`, `org-move-subtree-down` and the others in `commands.el`) was compared in the same way. What Emacs does, and ours too:

- A task that repeats goes back to the first state of its sequence when it is done. `+1w` moves its date by one week, `++1w` to the first such day still to come, `.+1w` to a week from today. A day that a month does not have runs over into the next: a month after January 31 is March 3.
- Only dates in `<…>` that are the heading's own move, not those of headings under it. The time it was done goes into the property `LAST_REPEAT` and a line under the task.
- Planning a day for a task that was closed takes its `CLOSED` away.
- A new time goes first in the drawer `LOGBOOK`, after the days and the properties; a drawer that is empty after `org-clock-cancel` goes too. A task that is done is not timed any more.
- Tables of time (`org-clock-report`, `org-update-dblock`) were compared for each scope and block that ours knows, with the caption, the columns and `1d 3:35` for more than a day. What a `CLOCK:` line says after `=>` counts only when it has no times.

Where ours differ on purpose:

- Emacs drops the time of day when a scheduled day is changed; ours keeps it. Ours also changes a date where it stands, and Emacs puts it first on the line.
- Emacs gives a whole list one kind of bullet and one indentation when an item moves in or out; ours changes the lines that move, and the numbers after them.
- Emacs goes from a state of `#+TYP_TODO` to the done one at once; ours goes to the next.
- Tags stay lined up at the right where they were.
- Emacs gives every row of a table the indentation of the first; ours leaves each row where it begins.
- Ours refuses to take away the only column of a table, and a row or a column that a formula needs, where Emacs writes `INVALID` into the formula. A range gets shorter when a row at its end goes. When a row or a column moves, a range stays on the places it named.
- Emacs moves a whole list out when its first item is; ours only moves an item out from under another one.
- An archive begins with a title and the file's own states, not with a line for Emacs. `ARCHIVE_FILE` has the file's name without its folder, and in an archive of the same file the tags of the headings above are only in `ARCHIVE_ITAGS`.
- Of finished headings Emacs asks one after another among those directly under the caret's; ours takes all of the file, but no step of a task that is still open.
- Time is counted by the clock on the wall, also over a night in which the clocks are changed. When a heading has `CLOCK:` lines and no drawer for them, Emacs moves them into the new one; ours leaves them below it.
- In a table of time, a bar in a title is written `\vert{}`, where Emacs lets it make a new cell, and of a title with a link or marks nothing is changed. A table with formulas, or with a parameter that ours does not know, is left as it is.
- What a state asks to have noted, as in `WAIT(w@)`, is not noted.

**Table formulas** were compared with Emacs 29.3 and Org 9.6.15 (`org-table-recalculate`, by `formulas.el`): some 300 formulas in one table, 343 tables with several formulas, and about 1,200 insertions, moves and removals of rows and columns in tables with formulas. What Emacs does, and ours too:

- Numbers have 12 digits and show 8. Whole numbers stay exact, and one that only came out whole ends in a dot: `2.`.
- `*` binds tighter than `/`, so `$1/$2*$3` divides by the product. `10%` is a tenth, but `10%+3` is a remainder.
- An empty cell in a range is left out, and counts as 0 alone. A formula for a cell wins over one for its column, and column formulas leave the rows above the first line alone.

Where ours differ on purpose:

- What cannot be worked out, such as `1/0` or a sum with words in it, is `#ERROR` with the reason told, where Emacs leaves algebra such as `1/0` or `x + 2` in the cell. Ours has no algebra.
- A formula in Emacs Lisp, or with a function that ours does not know, changes nothing in its cells.
- Formulas that need each other are worked out up to ten times and then stop.

**The agenda and searches** were compared with the same Emacs (`org-agenda-list`, `org-todo-list` and `org-map-entries`, by `agenda.el`) on 320 random files and about 3,700 searches. Emacs was asked with its cache (`org-element-use-cache`) and without, since each way leaves out
some lines that the other has: with it now and then all of today's deadlines of a file, and without it some headings under one that is commented out show. What Emacs does, and ours too:

- Something overdue, or due soon, shows today only. What is done shows on its own day, and does not come again when it repeats. A repeat before today is not shown.
- `SCHEDULED: <2027-01-08 Fri -2d>` shows two days later, `DEADLINE: <2027-01-08 Fri -2d>` from two days before.
- A time in the title counts when the date has none.

Where ours differ on purpose:

- With `<>` and a day, as in `DEADLINE<>"<today>"`, Emacs finds nothing; ours finds what has another day.
- When the title has a date with a time, Emacs gives that time to the heading's other dates as well; ours does not.
- The agenda begins today and not on Monday, and has only days on which there is something. Its lines are in ours' own order: by time, then what is overdue or due, planned, only happens, and is due later.

**Export** was compared with the same Emacs (`org-export-as` to HTML, with nothing run) on the files here, some 600 random ones and one file under 24 lines of `#+OPTIONS:`: which headings, blocks, words and marks come out, not how the HTML is written. What Emacs does, and ours too:

- When a heading has the tag `export`, only such ones go along with all under them, and the headings above them with their own text. The heading "Footnotes" stays out with all in it.
- The highest heading that goes along is of the first level. A task that is archived shows as its heading alone.
- A result stands in the export only when `:exports` is `both` or `results`. A property `header-args` takes the place of the one above it, and `header-args+` adds to it.
- A row of a table that begins with `/`, a first column of nothing but `#`, `!`, `$`, `*`, `_`, `^` and `/`, and a row of widths such as `<r10>` are not in it. Numbers in half the cells or more put a column to the right.
- `--` and `---` are dashes only with something after them.

Where ours differ on purpose:

- A link that leads nowhere, a macro that nobody knows and a footnote without a text stop the export of Emacs; ours writes their words.
- The words before `::` are kept also in a list whose first item has none, where Emacs leaves them out.
- A list that goes on at another number does so in every format. The heads of a table that has several rows of them are one row, since Markdown has only one.
- Tags show as `:a:b:`.

**LaTeX** was compared with the same Emacs (`org-export-as` to `latex`) on the files here and random ones, and what came out was run through `pdflatex`. Where ours differ on purpose:

- A sign that `pdflatex` has in its usual type stands as itself, such as `é` or `§`, and not as a command.
- Without `#+AUTHOR:` there is none. Emacs writes your name on the computer. Nothing says when or with what the file was made.
- Rows of a table that hold only a rule make no table. In Emacs they make one without columns, at which LaTeX stops.
- A box in a numbered list is the mark of its item, `\item[{$\square$}]`. Emacs leaves the brackets out there.
- A picture within a line stays in the line. A footnote in words that are underlined or struck out stands behind them, since LaTeX stops at one inside.
- Labels are `sec:1`, `tab:name` and `fig:name`, the same at each export. The words that `<<<name>>>` made a link stay words.
- `-n` and `+n` write no numbers, and code has no colors.

**Citations** were compared with the same Emacs and its processors `basic`, `natbib`, `biblatex` and `bibtex`: each style and variant after `cite/`, and words before and after. What ours writes was run through those three. Where ours differ on purpose:

- `basic` of Emacs writes names and titles as they stand in the file, with "Smith, Ann and Jones, Bob" in the text and braces and commands of LaTeX left in. Ours has "Smith and Jones 2020", and "2020a" and "2020b" where it takes that to tell two apart.
- With several sources in one citation, `natbib` and `bibtex` of Emacs leave out the words around each of them, and with one source all three leave out the words that are for the whole. Ours keeps them all.
- `natbib` gets the style `plainnat` when none is named, since LaTeX makes no list without one. Files keep the names that they have in the Org file; Emacs writes whole paths.

**Included files** were compared with the same Emacs (`org-export-expand-include-keyword`) on 25 files: whole files, headings and names after `::`, `:lines`, `:minlevel`, `:only-contents` and blocks. What Emacs does, and ours too: the highest heading of the file goes one level below the one that
the line is under; of `:lines "5-10"` line 10 is not in it; the footnotes of each file are its own, and those that a part of a file names go to the end. Where ours differ on purpose:

- A file that is not there, or that includes itself, stops the export of Emacs. Ours goes on without it and says so.
- A file that an included file names goes to the level of the place it is in, and its links start from its own folder, also two files deep.
- A block in a list is as far in as its line, so that it stays in the list. The switches of an example, such as `-n`, stay.
- A file is only read in the folder of the Org file or in a folder of notes, and not when it is hidden. Nothing is fetched from the web.

**Results of code** were compared with the same Emacs (`org-babel-execute-src-block`) on 70 Python blocks, each without a result, in a list, with an old result and with one elsewhere by name. What Emacs does, and ours too: a list is a table, with a line for `None` between rows; ten
lines or more are an example block and fewer have `: ` before them; a table for `:var` comes without the rows above its first line. Where ours differ on purpose:

- Empty lines at the end of what is printed are left out, and a dictionary stays as Python writes it, where Emacs makes a table of its pieces.
- `:results output list` makes a list. What comes from the header and is not known stops the block instead of being passed over.

**Other languages** were compared with the same Emacs on some 230 blocks: shells, JavaScript, Ruby, Perl and R, with a value, with output, with `:var`, and 130 texts that a shell printed. What Emacs does, and ours too: what a shell or R prints is cut into a table, at tabs when every line has one,
otherwise at commas when every line after the first one without a tab has one, otherwise at white space. So one line of words stays a line, and `a b` above `c,d` is cut at the comma. Numbers lose what they do not need: `007` is `7` and `1.50` is `1.5`. `:results output` keeps everything as printed. A flat list from Perl is a column.
Where ours differ on purpose:

- A text that JavaScript returns stays whole, where Emacs gives its first word. A hash of Ruby stays as Ruby writes it. `|` in what is printed stays in its cell.
- Empty lines at the end are left out. What a shell prints as errors is told and not put into the file.
- `sh` gets a table as lines with tabs, also in a file that is written; only `bash` gets an array.

**Code to files** was compared with the same Emacs (`org-babel-tangle`) on four files with 50 blocks. What Emacs does, and ours too: an empty line stands between the blocks of one file, and empty lines round a block are left out; what stands before `<<name>>` stands before each line of its code;
a block that is named counts before those with `:noweb-ref`; blocks under a heading that is commented out are not written. Where ours differ on purpose:

- The line of `:shebang` is the first of the file, also when a later block has it.
- `:tangle yes` gives `.py` and `.rkt`; Emacs does so once those languages are loaded, and writes `.python` until then.
- A block that is indented keeps its tabs, which Emacs turns into spaces there; a Makefile needs them.
- A name that no block has is said. Folders are made without `:mkdirp`. Comments of `:comments` are not written.

**Line ends.** Emacs turns the line ends of Windows into its own as it opens a file, so it could not be asked about them. Here they stay as they are in the file, and `line-ends-test.rkt` checks that every command does the same with both.
