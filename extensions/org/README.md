# Org files in Rackmac

An extension that opens and edits `.org` files. It is a part from outside: it uses only what any part can use, and Rackmac does not load it by itself. The design is in [docs/ORG-EXTENSION-DESIGN.md](../../docs/ORG-EXTENSION-DESIGN.md), what is
done and what is left in [issue 1023](https://github.com/marctjones/rackmac/issues/1023). It is under the MIT licence, as Rackmac is.

**To use it**, copy this folder into your folder of own parts and turn it on in the Parts window. On a Mac that folder is `~/Library/Application Support/Rackmac/parts`.

**What it does now:** headings, lists, tables, blocks and marks show as in a note; the outline; links to the web, to files and to places in the file. The marks of a word or a link show while the caret is at it. A character written by name, such as `\alpha`, shows as itself, by the names of the HTML standard; names that only Org has, such as `\to`, show as they are written, and so do all names in a table. Opening a file, clicking in it and editing it run and fetch nothing.

**Editing**, in the menus Format and Table: marks, headings and their levels, states, priorities, tags, scheduled days and deadlines, dates, lists, boxes (a click ticks one), and tables. A task that repeats goes to its next date when it is done. Each command is one step of Undo, and changes only the lines it is about.

**Collapsing** a section to its heading is Rackmac's own, in the menu View and by the triangle beside the heading, and works from the outline that this gives. A heading that is moved while it is collapsed opens.

**Tasks in Today:** the `.org` files in your folders of notes are listed there, and the panel Today has their open tasks among those of your notes. There a task can be done, started, cancelled or given another day. A deadline is the day
that it is due, or else the scheduled day. Under one that says `COMMENT`, or has the tag `ARCHIVE`, nothing is a task.

**Capture** adds to `Inbox.org` in your first folder of notes, when you choose that in Settings.

**What it does not do:** work out a table's formulas, so it adds and removes no rows or columns in a table that has them; move a column; show an agenda of its own; run code; export.

| File | What it is |
|---|---|
| `parser.rkt` | Reads Org text, and after an edit only what the edit touched. Knows nothing of Rackmac |
| `edits.rkt`, `lists.rkt`, `tables.rkt`, `dates.rkt` | What each command changes, as a list of replacements. They know nothing of Rackmac |
| `looks.rkt`, `links.rkt` | How a file shows, and where a link leads |
| `tasks.rkt` | Which tasks a file has for Today, and what becomes of one there |
| `main.rkt` | Registers all of it |
| `EMACS.md` | What was learned by watching Emacs, and how |

**Tests** are in `extensions/tests/org/`, for `raco test`. They open no window and need no Emacs: what Emacs answered is kept in `trees/`. `run.sh trees` asks an installed Emacs again.
