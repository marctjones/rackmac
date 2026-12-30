# Org files in Rackmac

An extension that opens and edits `.org` files. It is a part from outside: it uses only what any part can use, and Rackmac does not load it by itself. The design is in [docs/ORG-EXTENSION-DESIGN.md](../../docs/ORG-EXTENSION-DESIGN.md), what is
done and what is left in [issue 1023](https://github.com/marctjones/rackmac/issues/1023). It is under the MIT licence, as Rackmac is.

**To use it**, copy this folder into your folder of own parts and turn it on in the Parts window. On a Mac that folder is `~/Library/Application Support/Rackmac/parts`.

**What it does now:** headings, lists, tables, blocks and marks show as in a note; the outline; links to the web, to files and to places in the file. The marks of a word or a link show while the caret is at it. A character written by name, such as `\alpha`, shows as itself, by the names of the HTML standard; names that only Org has, such as `\to`, show as they are written, and so do all names in a table. Opening a file, clicking in it and editing it run and fetch nothing.

**Editing**, in the menus Format and Table: marks, headings and their levels, states, priorities, tags, scheduled days and deadlines, dates, lists, boxes (a click ticks one), and tables. A task that repeats goes to its next date when it is done. Each command is one step of Undo, and changes only the lines it is about.

**Tables work out their formulas**, those under the table after `#+TBLFM:`. Column Formula and Cell Formula, in the menu Table, write one, and Calculate Table and Calculate All Tables work them out again. That happens only when you ask, as in Emacs. Known are cells
(`$2`, `@3$2`, `@>`, `@-1`), ranges (`@2$1..@4$3`, `@I..@II`), names (`$total`, `#+CONSTANTS:`, the properties of the heading), other tables (`remote(NAME, …)`), days and durations (`;T`), ways to write a number (`;%.2f`), and some fifty functions such as `vsum`, `vmean` and `if`.
A formula in Emacs Lisp, or with something else that is not known, leaves its cells as they are, and you are told which one and why. Rows and columns can be added, moved and taken away in a table with formulas, and the formulas go along.

**Collapsing** a section to its heading is Rackmac's own, in the menu View and by the triangle beside the heading, and works from the outline that this gives. A heading that is moved while it is collapsed opens.

**Tasks in Today:** the `.org` files in your folders of notes are listed there, and the panel Today has their open tasks among those of your notes. There a task can be done, started, cancelled or given another day. A deadline is the day
that it is due, or else the scheduled day. Under one that says `COMMENT`, or has the tag `ARCHIVE`, nothing is a task.

**The agenda** is the panel Org Agenda, over all `.org` files in your folders of notes. In the menu View, Org Agenda shows what the next seven days have, and Org Agenda from a Day those from another day on. A day has deadlines, scheduled days and other dates in `<>`, with their
repeats and ranges; today also has what is overdue and what is due soon, within 14 days or as the deadline says (`-3d`). Open Org Tasks lists every heading that is not done, and Search Org Headings finds headings as Org's own searches do: `+work-later`, `boss|urgent`,
`PRIORITY="A"`, `EFFORT>2`, `DEADLINE<="<+1w>"`, `Owner={^J}`, `+work/WAIT|NEXT`, `/!`. A click goes to the heading. The menu of a row gives it its next state, a scheduled day or a deadline, in a file that is open or not.

**Moving a heading:** Move Heading To, in the menu Edit, moves the heading at the caret with all under it to the end of another heading, in this file or in another `.org` file in your folders of notes, or to the end of a file. Its levels
change with it. A state that the other file does not know is said, and then nothing moves. Links to the heading are not changed. In Emacs this is `org-refile`.

**The archive:** Archive Heading and Archive All Finished, in the menu Edit, move a heading, or all that are done, out of the file into its archive. That is `work.org_archive` beside `work.org`, which must be in a folder of notes, or what `#+ARCHIVE:` or the
property `ARCHIVE` says: another name that begins with the file's own or ends in `.org` or `.org_archive`, in the same folder, or a heading, as in `::* Old things`. Where it was and when it went is written in properties, as Org does. A finished step of a task that
is still open stays with it. An archive opens as an Org file does, but it is not listed, and nothing in it is a task or a reminder.

**Reminders:** Rackmac reminds you of what has a time in these files as it does for your notes, while it runs: deadlines, scheduled days and other dates in `<>`, such as `<2027-01-08 Fri 14:00>`, but not of what is done. How long before is the setting
"Remind me", unless the heading has the property `APPT_WARNTIME`, in minutes, or the date says it in hours, such as `-2h`. Export Dates to a Calendar File has these dates too.

**Time spent**, in the menu Format: Start Timing notes in the file when you began to work on the heading at the caret, and Stop Timing when you stopped and how long it took, as a `CLOCK:` line in the drawer `LOGBOOK`, which is what `org-clock-in` and
`org-clock-out` write. The status line says what is timed in the file that you see. Only one thing is timed at once: starting another ends it, also in another file that is open, and so does the state that says it is done. What is timed is in the file, so it goes
on when Rackmac is closed. When the other file was closed meanwhile, or Rackmac was, its time goes on, and Stop Timing in that file ends it. Table of Time puts a table at the caret that says how long each heading of the file took, ever or in a day, week, month or year,
and Update Tables of Time counts again. In a table from Emacs it knows `:scope file` and `subtree`, `:maxlevel` and `:block`; one that asks for more stays as it is, and you are told why.

**Capture** adds to `Inbox.org` in your first folder of notes, when you choose that in Settings.

**Export**, in the menu File, makes a Word file, a web page, a Markdown file or a document for LaTeX; the Org file stays as it is. Export as PDF and Print are Rackmac's own and print the text as it shows. What goes along is as in Emacs: nothing under `:noexport:` or `COMMENT`, only
what has the tag `export` if anything has, no properties, planned days or `LOGBOOK`, and of a block of code what `:exports` says. Of `#+OPTIONS:` it follows `title`, `author`, `date`, `email`, `todo`, `tags`, `pri`, `tasks`, `stat`, `arch`, `d`, `p`, `c`, `prop`, `^`, `-`,
`*`, `<`, `f`, `|`, `:`, `e` and `\n`. Macros of the file are filled in. No code is run, so a result that is not in the file yet is missing, and you are told. Otherwise than in Emacs the first three have no table of contents and no numbers at headings, and a formula of LaTeX is only its text there.
What is written for HTML alone goes only into the Markdown file. `\to` and other names that only Org has are not filled in.
Files that `#+INCLUDE:` names go along, whole, as a block, or the part after `::` or of `:lines`, when they are in the folder of the Org file or in one of your folders of notes. One that cannot be read is said when the export is done.

For LaTeX the file is what Emacs writes, nearly word for word: contents and numbers, references to headings, tables and pictures by their names, footnotes, and what `#+LATEX_CLASS:`, `_CLASS_OPTIONS`, `_HEADER`, `_COMPILER`, `#+ATTR_LATEX:`, `#+LATEX:` and `@@latex:…@@` say. Of `#+OPTIONS:` it follows `toc`, `num`, `H` and `tex` too.
Rackmac does not make the PDF file of it: run `pdflatex` or another program for LaTeX on it. Code stands in `verbatim`, without colors, and lines have no numbers (`-n`).

**Sources:** `[cite:@key]` and its forms, and `#+PRINT_BIBLIOGRAPHY:`, are filled in from the files that `#+BIBLIOGRAPHY:` names: `.bib` files of BibTeX and BibLaTeX, or `.json` files of CSL, as Zotero writes them, in the folder of the Org file or in one of your folders of notes.
Without more, a citation is written as "(see Knuth 1984, p. 5)" and the list by name, after the Chicago Manual. `#+CITE_EXPORT: basic numeric` numbers the sources and `basic author-year note` puts citations into footnotes. The words between, such as "and", are English. A key that is in no file is told.
For LaTeX, `#+CITE_EXPORT:` with `natbib`, `biblatex` or `bibtex`, and a style after it, writes the commands of that package instead. Styles in CSL files (`csl`) are not read: you get authors and years, and are told. Rackmac does not complete keys while you type, and a click on a citation leads nowhere.

**Code:** Run Code Block, in the menu Format, runs the block at the caret and puts its result below it under `#+RESULTS:`, as Emacs writes it. Rackmac shows the code and asks before it runs it for the first time, and again when a character of it changed.

- **Python, JavaScript, Ruby, Perl, R and Racket** run apart from Rackmac: the code cannot reach your files, the network or other programs, and ends after a minute. So R cannot draw into a file, and packages in your home folder are not found. On Windows, JavaScript that starts a program waits until the minute is over, instead of failing at once; Ruby does not run there, since it does not start in the sandbox; and the Perl that comes with Git is passed over for Strawberry Perl.
- **Shells** (`sh`, `bash`, `zsh`, and `shell` for your own) run with all your rights in the folder of the Org file, since a shell is there to work on files and start programs. The question says so, and a yes is for that text in that folder only; when Settings say to ask each time for other programs, it is asked at each run. Stop Code, in the same menu, ends it and all that it started; there is no limit of time.
  Also followed are `:dir`, `:mkdirp`, `:cmdline`, `:stdin`, `:prologue`, `:epilogue` and `:results file` with `:file`. What they ask for is in the text that you are shown.

Each language has to be on your computer; Racket comes with Rackmac. Followed are `:results` (`value`, `output`, `raw`, `drawer`, `code`, `org`, `html`, `list`, `table`, `verbatim`, `silent`, `append`, `prepend`), `:wrap`, `:eval no`, `:colnames yes` for R, and `:var` with a number, a text in quotes, or the name of
a table, a list or a result in the file. As in Org, a block gives the value of its code (what it returns in Python and JavaScript), and with `:results output` what it prints. A Racket block always gives what it prints. A block whose header asks for something else that would change what runs, such as `:session` or
a cell of a table, is not run, and you are told why. With `:noweb`, `<<name>>` stands for the code of the block with that name, or of all with `:noweb-ref name`, where it is run, written to a file or exported.

**Code to files** (tangling): Write Code to Files, in the menu Format, writes each block to the file that `:tangle` in its header names, as `org-babel-tangle` does. You choose the folder, and nothing is written outside it. A name that starts with `~/` works when that folder has it in it.
Rackmac asks before it replaces a file that it did not write itself or that was changed since, and before it makes a hidden file or a program. Folders that are not there are made. Followed are `:shebang`, `:padline`, `:prologue`, `:epilogue`, `:var` for the languages above, and `:noweb`.
Nothing is run. Comments that lead back to the Org file (`:comments`) are not written, and changes in the files are not brought back.

**What it does not do:** algebra in a table's formulas; agenda views that are written in Emacs Lisp, habits, and a search for several views at once; sessions, code in other languages, code within a line and `#+CALL:`; export to OpenDocument or slides; in time spent, put right a time that ran on while you were away: change its `CLOCK:` line.

| File | What it is |
|---|---|
| `parser.rkt` | Reads Org text, and after an edit only what the edit touched. Knows nothing of Rackmac |
| `edits.rkt`, `lists.rkt`, `tables.rkt`, `dates.rkt` | What each command changes, as a list of replacements. They know nothing of Rackmac |
| `formulas.rkt`, `calculate.rkt`, `numbers.rkt` | What the formulas of a table come to: which cells they are about, what an expression is worth, and how a number is written |
| `looks.rkt`, `links.rkt` | How a file shows, and where a link leads |
| `tasks.rkt` | Which tasks a file has for Today, what becomes of one there, and which dates it has |
| `agenda.rkt`, `match.rkt` | What each day has, and what a search finds |
| `agenda-panel.rkt` | The panel Org Agenda and its commands |
| `export-parts.rkt`, `export.rkt` | What goes along in every export, and an Org file as Markdown, from which Word files and web pages are made |
| `latex.rkt`, `latex-words.rkt` | An Org file as a document for LaTeX, and how characters, names and addresses stand in it |
| `citations.rkt`, `bibliography.rkt` | What citations and the list of sources say, and the files that the sources are in |
| `exports.rkt` | The commands that export |
| `code.rkt` | What is in a block of code, what its header says, and where its result stands |
| `languages.rkt`, `printed-tables.rkt` | What each language needs around a block and for its values, and the table that what is printed makes |
| `running.rkt`, `code-commands.rkt` | Which code a block runs and how its result stands in the file, and the command that has Rackmac run it |
| `sections.rkt` | What a heading has under it, how it reads under another one, and what an archive has |
| `clocks.rkt` | What is being timed, how long headings took, and tables of that |
| `main.rkt` | Registers all of it |
| `EMACS.md` | What was learned by watching Emacs, and how |

**Tests** are in `extensions/tests/org/`, for `raco test`. They open no window and need no Emacs: what Emacs answered is kept in `trees/`, for formulas in `formulas.rktd` and for the agenda in `agenda.rktd`. `run.sh trees` asks an installed Emacs again.
