# What Emacs has built in, and what Rackmac should have of it

_Proposal, 2026-12-25, written by Claude for Marc. **Nothing here is built or decided.** Marc asked for a review of the features in a stock Emacs on a Mac, and a plan to have
comparable ones in Rackmac that feel like Rackmac and not like a port of Emacs._

_How it was made: Emacs from its manual and its NEWS file for 31.1, Rackmac from its code and documents on `develop` (1564a10). Emacs was not installed on this Mac and nothing was run in
either program. Where this page says that Rackmac lacks something, the code was searched for it._

## In short

- **Rackmac already covers much of what an office worker would use Emacs for,** and goes past it in Word, Excel, PowerPoint, spelling and version history.
- **The largest gaps are plain ones:** no Go to Line, no word count, no patterns in Find, no printing, no way for a note to leave as PDF or Word, no colours or line numbers for code, no comparing of two texts, no panel that shows all the files of a folder.
- **Recommended: twelve pieces.** Six had an issue already, five have a new one, and the one for Git waits for Marc's answer. The first three are finishing Find and the small text commands, renaming many files at once, and code that reads well.
- **Left out on purpose:** mail and news, chat, a web browser, a terminal, games, and everything that exists because Emacs began on a text terminal.
- **Four choices are Marc's:** Git, a terminal, files on other computers, and patterns in Find. They are at the end.

## What "stock Emacs on a Mac" is

GNU Emacs 31.1, the current release, as Homebrew or the usual app download installs it, with no added packages. Three things about it matter here:

- **Some features need programs that a Mac does not have.** Spelling needs Hunspell, Aspell or another checker. Showing a PDF needs Ghostscript or MuPDF. Help from a language server needs that server. So a new Emacs on a Mac checks no spelling and shows no PDF.
- **Magit is not part of it.** The built-in version control is an older, plainer one. Magit and most of what people praise are packages.
- **It is a large collection.** Beside the main manual, about fifty others come with it. This page goes by what a person does, and not by package.

## How to read the groups

Each group says what Emacs offers, what Rackmac has, whether an office professional who also writes extensions would want the rest, and what it would look like. Then:

- **Where it goes.** *Kernel*: nothing on this page belongs there, except new doors for parts. *Shell*: the program with the window. *Built-in part*: comes with Rackmac and can be replaced. *Developer Tools*: comes with Rackmac and is off until turned on.
  *Extension*: separate.
- **Size.** S is under half a day, M one or two days, L three to five, as the labels on the issues have it. XL is several L. They are estimates.

Every piece has to work on macOS, Windows and Linux. The Mac is only where Emacs was looked at.

## The review

### 1. Editing text

**Emacs:** moving and deleting by word, sentence and paragraph, a history of what was cut, changing case, sorting and joining lines, filling paragraphs, rectangles of text, highlighting words, counting words, going to a line, keeping or dropping the lines that match, and numbering lines.

**Rackmac today:** the usual keys, several carets, Paste from Earlier, Change Case, Sort Lines, Break Lines at a Width, Remove Spaces at Line Ends, Swap Words, Swap Lines, and an Undo that works the same in every document.

**Wanted:** yes, the small rest.

- **Word Count…** in Tools, for the document or what is selected: words, characters, paragraphs and, for a note, the time to read it. The status line shows the words once something is selected.
- **Go to Line…** in Edit, which a click on the caret's place in the status line opens too. No shortcut at first, since ⌘G is Find Next.
- **Remove Duplicate Lines, Keep Only Lines With…, Remove Lines With…, Number Lines…** beside Sort Lines, on what is selected.

*Built-in parts (`text-tools`, and the status line). Nothing needed from Rally. S to M. Issue #897, "the old Base commands".*

**Left out:** rectangles of text. Several carets and real tables do that work. Moving by sentence can wait until somebody asks.

### 2. Finding and replacing

**Emacs:** searching as you type, by words, symbols or patterns (regular expressions), replacing with a question at each place, a list of all matching lines, and searching the files of a folder.

**Rackmac today:** Find as you type with Match case and a count, Replace and Replace All, Search All Notes, Replace in All Notes with a question at each place, Search Open Tabs, Search a Folder.

**Wanted:** yes. **Whole words** is a second checkbox beside Match case. **Pattern** is a third, off until turned on in the bar's menu or in Settings, with an example and a plain message when a pattern is wrong. **List All** shows every match of this document in the panel that searches use already.

*Built-in part (`editor`). Rally's text search can do whole words and patterns already, and the bar does not offer them. S, and M with List All. Issue #897.*

### 3. Marking a place and coming back

**Emacs:** bookmarks that last, registers that hold a place, a text or a window layout, and going back to where you were.

**Rackmac today:** links to notes and headings, Reopen Closed Tab, and tabs that come back at the next start with their caret.

**Wanted:** one part of it. **Go Back** and **Go Forward** in View, as in a browser, after a link, a search result or a jump in the outline. **Remember This Place…** and a panel **Places** come later, if links to headings turn out not to be enough. No registers.

*Shell, since it knows the views. Nothing needed from Rally. M. #1019.*

### 4. Windows, tabs and layout

**Emacs:** split views, tabs, more than one window, saved layouts, two views of one text that scroll together, and showing only a part of a text.

**Rackmac today:** tabs, splits by dragging a tab, side panels, and all of it restored at the start.

**Wanted:** **Collapse Section**, which is planned (#963), and then **Focus on Section** from [PROFESSIONAL-TOOLS-DESIGN.md](PROFESSIONAL-TOOLS-DESIGN.md), which shows one section and hides the rest. A second window for a second screen is wanted by office workers too, but Rackmac is built round one window, so it is a large change.

*Folding is in #963. Focus on Section is a view command on top of it, S. A second window is L to XL, and has no place in this plan yet: a line on #964.*

### 5. Files and folders

**Emacs:** Dired, a list of a folder in which files are marked, copied, moved, renamed, deleted and compared, and in which the names themselves can be edited like text. It also looks inside archives and shows thumbnails of pictures.

**Rackmac today:** the Notes panel shows folders with their notes only, and renames, moves and deletes them with their links kept right. Everything else is left to the Finder or File Explorer.

**Wanted:** yes. PRODUCT.md's own example of what people automate is a script that renames exhibits. Nobody should need a script for that.

- **Show All Files** in the menu of a folder in the Notes panel. A click opens a file. The menu of a right click has Rename, Move, Delete (to the Trash), Show in Finder or the file manager's own name, and Copy Path.
- **Rename Several Files…** on files chosen there: a table with the old name and the new one beside it. The new names can be typed, or made for all at once with Replace Words, Add Before or After, Number Them and Put the Date First. Two files with one name are marked, and nothing happens until Rename is pressed. Undo Rename takes the whole of it back. Links in notes are kept right, as with one note.

*Shell and the built-in part `folders`. The access to folders and the undo of renames are there. The panel is M and Rename Several Files is M. #1017; the Library (#898) uses the same panel.*

**Left out:** a file manager in general: permissions, owners, marking with letters, running a command on files. Looking inside a .zip can wait: every system opens one with a double-click.

### 6. Files on other computers

**Emacs:** opens files over SSH and other ways as if they were here, and as an administrator.

**Rackmac today:** any folder that the system shows, which includes OneDrive, SharePoint and mounted network drives. It says which files are only in the cloud.

**Wanted:** by the developer in the audience, now and then. An office worker's remote files come through a synced folder. Opening files over SSH means passwords, keys, slow and broken connections, and saving safely at a distance.

*Recommended: not now. If Marc wants it, an extension that opens and saves single files with the system's own `sftp`, L, after parts can keep a program running (see "What parts cannot do yet"). Never editing as an administrator.*

### 7. Versions and version control

**Emacs:** one set of commands for Git and other systems: what changed, commit, history, who wrote a line, branches, and merging conflicts. It also keeps a backup of a file's last state, and compares two files or three.

**Rackmac today:** Version History for every document without anybody doing anything, with Compare with Now, Restore and names for versions. For the office worker this is better than Emacs. Word documents can be compared with an earlier file.

**Wanted:** two different things.

- **Compare Two Documents…** for everyone: two texts side by side that scroll together, with what differs marked by sign and colour, and Next Difference. Notes can already be compared as tracked changes.
- **A panel "Changes" for Git**, for whoever writes extensions: the files that changed, a click shows the difference, checkboxes choose what goes in, a field for the words, and Commit. History of a file. Get and Send for pull and push. Office words where they are clear, and Git's own where a developer would look for them.

*Compare: built-in part, M, in #904. Whether two texts can scroll together, with gaps where one has more lines, is to be checked against Rally. Git: Developer Tools or an extension, L. It can be built on what parts can do now, since each Git command runs and ends. **One danger to design for:** a folder's own Git settings can name programs that Git then runs, even to show what changed. So it asks before the first use of a folder, and switches those off.*

**Left out:** branches as a graph, rebasing, other version control systems, and change log files.

### 8. Programming

**Emacs:** colours and indentation for dozens of languages, folding, jumping to definitions, completion, help from language servers, errors marked while typing, building with a list of errors to click, debuggers, and projects.

**Rackmac today:** a code file opens as plain text without colours or line numbers. Parts are made with New Command, Customize a Copy, Load This Part and What Does This Do?.

**Wanted:** in two layers, as PRODUCT.md has it.

- **Reading code, for everyone:** colours, line numbers, a fixed-width font, matching brackets, **Review (Read-Only)**, **Add Note About This Line**, and what PRODUCT.md gives everyone for running: **Run** for a Racket script, and **Run in Terminal** for a Python one. Racket, Python, JSON, YAML, shell, SQL, HTML and CSS are enough at first. The same colours serve blocks of code in notes (#963).
- **Developer Tools, off by default:** completion (#681), documentation and definitions (#683), a console and errors that lead to the line (#684), tests (#685), tracing (#686). All of it is for Racket and for parts first.

*Reading: a built-in part, L, in #904. Rally has the line numbers, and `rackmac/editor` passes them on. The colours are a part's `text-decorations`; what splits each language into words has to come with the part or be opened to parts, which is the larger half of the work. Run can begin with `program-run`, which shows the output when the script has ended; where Racket is on each computer is to be settled first. Developer Tools: the issues above. Language servers come after them, if at all, as an extension, XL, and need programs that keep running.*

**Left out:** debuggers for C and other languages, projects as a thing to set up, and editing helps for languages nobody in the audience writes.

### 9. Shell and terminal

**Emacs:** running one command, a shell in a window, a shell of its own written in Lisp, and a full terminal.

**Rackmac today:** nothing for the person. A part can run one named program that ends.

**Wanted:** running a script and seeing what it says, yes. A terminal, no: macOS, Windows and Linux each have a good one, and a second one is a large thing to keep right.

- **Run** for a Racket script is for everyone (group 8). Developer Tools adds what it prints in a panel at the bottom as it comes, Stop, and errors that lead to the line. A Python script runs in the system's terminal, as PRODUCT.md has it.
- **Send Text Through a Program…** for what is selected, with the result shown before it replaces anything.
- **Open in Terminal** for a folder.

*Developer Tools. M once a part can keep a program running and read from it. Rally can start such a program already, so the work is in the kernel's doors. Part of #684.*

### 10. Mail, news and chat

**Emacs:** two mail programs, a reader for news groups and feeds, and two chat programs.

**Rackmac today:** opens saved mail (.eml and .msg) with its attachments. PRODUCT.md rules out a mailbox.

**Wanted:** no more than handing over. Office mail is Outlook, with sign-in and rules that an organization sets. **Save as a Note** for a saved message is planned (#962), and so is copying formatted text into a message (#963).

*Leave out mail, news groups, feeds and chat.*

### 11. Calendar, diary and appointments

**Emacs:** a calendar of three months, a diary file with dates and repeats, reminders of appointments, holidays, counting days, sunrise and the moon, a dozen other calendars, and reading and writing calendar files.

**Rackmac today:** Today with overdue tasks and the next days, dates typed in words, a calendar to pick a day, repeating tasks. Reminders and calendar files are being built now in "Finish planned notes and tasks" (#771).

**Wanted:** yes, after that work is done.

- **A panel "Calendar":** one month, a dot on days with something due. A click shows that day in Today.
- **Today's Note** in File: opens the note of the day, and makes it the first time, from a template if there is one. That is the diary, as an ordinary note.
- **Count Days…**: between two days, or a day so many days or working days from another. It says how it counted.

*Built-in parts. The calendar that picks a day is there. The panel M, the other two S each. #1020, after #771. Holidays come from a calendar file that the person adds.*

**Left out:** sunrise, moon phases, other calendars and a diary file.

### 12. Notes, outlines, tasks and Org

**Emacs:** outlines that fold, and Org: notes, tasks, an agenda, tables with formulas, capture, code blocks, and export.

**Rackmac today:** most of the ideas, in Markdown: outline, tasks, Today, Capture, links both ways, tables with formulas, charts and diagrams.

**Wanted:** the rest is planned or under way, and this plan adds nothing. Saved views, reminders, calendar files and code blocks are in "Finish planned notes and tasks". Org's own files come as a separate extension ([ORG-EXTENSION-DESIGN.md](ORG-EXTENSION-DESIGN.md), #1016). Tags, Recent and Quick Open are in #898, archiving in #691, and types of notes in #692, which also stands in for Emacs's forms.

### 13. Text that is used again

**Emacs:** abbreviations that expand as they are typed, templates with fields, a text put into new files by itself, and completing a word from words nearby.

**Rackmac today:** nothing on `develop`. The old core had templates (#902). Names of notes are offered after `[[`.

**Wanted:** very much. It is the feature of this list that saves an office worker the most typing, and Emacs does it in a way that few find.
The Clause Library of [PROFESSIONAL-TOOLS-DESIGN.md](PROFESSIONAL-TOOLS-DESIGN.md), section 2, is the same idea, and this takes it up again with a short name and Save as Passage added.

- **A folder of passages,** each a small note: a clause, a signature, a reply. A team can share the folder through OneDrive.
- **Insert Passage…** shows them with a preview. Blanks such as `{{client}}` are asked for in one small form, and `{{date}}` fills itself.
- **A short name** such as `;sig` offers the passage while it is typed, and Return takes it. Nothing expands without being accepted.
- **Save as Passage…** on what is selected.

*Built-in part. A part can already offer completions, and a command can ask for several things. In notes, plain text and .docx documents. M to L. #1018; New from Template (#902) should use the same blanks.*

### 14. Calculating

**Emacs:** a pocket calculator, and Calc, a very large one with algebra, units and matrices. Also a small spreadsheet.

**Rackmac today:** real spreadsheets, and formulas under a note's tables.

**Wanted:** the small end. **Work Out** on `1250 * 1.08` in a text puts ` = 1350` after it, or takes its place. With the numbers of several lines selected, the status line shows their sum, count and average, as Excel does.

*Built-in part, on the engine of the workbooks, which parts cannot load yet. S to M. A line on #1007.*

**Left out:** algebra, reverse Polish notation, and converting units until somebody asks.

### 15. Web pages, PDF, pictures and other documents

**Emacs:** a text web browser, PDF and Office files shown as pictures of their pages through other programs, a picture viewer, and modes for HTML and TeX.

**Rackmac today:** ahead. Word, Excel, PowerPoint, OpenDocument, Apple's formats, pictures, drawings and saved web pages open without other programs. PDF is being built now (#224).

**Wanted:** no browser. A link opens in the person's own.

**Left out:** a web browser, TeX, and formats for printing manuals.

### 16. Printing and handing over

**Emacs:** prints text as PostScript, plainly, and Org exports to HTML, PDF through LaTeX, and more.

**Rackmac today:** the new shell does not print, and a note cannot leave as Word or PDF. Between file formats there are copies: an OpenDocument text or an old .doc opens as a .docx copy, and a table as an .xlsx one.

**Wanted:** more than anything else on this page by an office worker. It is planned: Print (#777), and export of a note to Word and PDF (#902, #613).

*Shell and built-in parts, L together. Rally can lay out pages, print them and write a PDF. This plan only asks that it stays early in its step.*

### 17. Spelling and languages

**Emacs:** checks spelling through another program, looks words up in a dictionary on a server, and has its own ways to type other scripts.

**Rackmac today:** ahead on a Mac: marks while typing, corrections, Learn and Ignore, F7, and each word of a .docx in its own language.

**Wanted:** a note's language as a setting of that note, S, a line on #1007. Typing other scripts and emoji belongs to the system, and #967 checks that it works.

**Left out:** dictionaries on servers, and translation.

### 18. Repeating what was done

**Emacs:** keyboard macros with counters, that can be edited, named and run on each line.

**Rackmac today:** Record Actions, Play Recording, Play Several Times, and Save Recording as a Command, which opens as readable code.

**Wanted:** **Play on Each Selected Line**, S. Number Lines (group 1) takes the place of the counter.

*Shell, where recording is. A line on #1007.*

### 19. Help

**Emacs:** its best side. Every key, command and setting explains itself, and the whole manual can be read inside.

**Rackmac today:** What Does This Do? says what a command, key, setting or part is, who made it and who changed it. Find a Command lists all with their keys.

**Wanted:** guides that open inside Rackmac as notes, and a practice note. Planned in #968, with nothing to add.

### 20. Making it one's own

**Emacs:** a settings screen of thousands, themes, any key, a file of Lisp that runs at the start, and packages from the internet.

**Rackmac today:** Settings, own shortcuts and toolbar, New Command, Customize a Copy, parts that can take the place of Rackmac's own, and approvals of what each may do.

**Wanted:** search in Settings and values for one kind of document (#965), and installing a part from a file (#687), which waits for the process compartment (#911). A shop for parts is not planned here.

**Left out:** a file of code that runs at the start, since a part does that and can be turned off, and themes made of single colours: the look is the system's (DECISIONS.md, entry 27).

### 21. Accessibility

**Emacs:** text size, themes with strong contrast, and since 31.1 the Mac's screen zoom follows the caret. Its manual says nothing of VoiceOver.

**Rackmac today:** commands by keyboard, text size, light and dark, contrast in Rally's colours. Screen readers, input methods and the system's text size are still to be checked and done (#967).

**Wanted:** yes, and it comes before the pieces that only add comfort. #967 has the list, with "Before a public release".

### 22. Secrets, system tools and games

**Emacs:** encrypted files and a store of passwords, a list of running processes, editing bytes, a music player, a server that other programs send files to, and games.

**Wanted:** little. Opening a file from the Finder or a script, and driving Rackmac from Claude Code, are the Assistant's third step (#969). Passwords belong in the system's key store.

**Left out:** the rest. A small game would make a nice example for people who learn to write parts, and nothing more.

## What to leave out, and why

| Left out | Why |
|---|---|
| Mail, news groups, feeds, chat | Outlook and Teams are where that work is, and PRODUCT.md rules out a mailbox |
| A web browser | The person has a better one |
| A terminal | Each system has one. Seeing what a script says is the part that is needed |
| Debuggers for other languages | The audience reads scripts and writes parts |
| Rectangles, registers, ways to type accents | Several carets, tables, passages and the system do this better |
| A calculator with algebra, the moon, old calendars | Hardly anyone uses them, and each is one more thing to find in a list |
| Emacs's names, key sequences and Lisp start file | Decided: nothing named after Emacs, no preset with its keys |

## The twelve pieces

| | Piece | What people get | Where | Size | Issue |
|---|---|---|---|---|---|
| 1 | **Finish Find and the small text commands** | Whole words, patterns, List All, Go to Line, Word Count, five commands for lines | Built-in parts | M | #897 |
| 2 | **All files in the panel, and Rename Several Files** | A folder's files at hand; fifty exhibits renamed in a minute | Shell, `folders` | L | #1017 |
| 3 | **Code that reads well** | Colours, line numbers, Review, Compare Two Documents, Run for Racket | Built-in part | L | #904 |
| 4 | **Print and export** | A note leaves as paper, PDF or Word | Shell, parts | L | #777, #902, #613 |
| 5 | **Passages** | Text used again, with blanks to fill in | Built-in part | M to L | #1018 |
| 6 | **Go Back and Go Forward** | Nobody gets lost after a link | Shell | M | #1019 |
| 7 | **Fold and focus** | One section at a time | Shell | M | #963 |
| 8 | **Calendar, Today's Note, Count Days** | Days at a glance, a diary of ordinary notes | Built-in parts | M | #1020 |
| 9 | **Work Out, and sums in the status line** | Small sums without a spreadsheet | Built-in part | S to M | #1007 |
| 10 | **Programs that keep running, for parts** | What 11 needs, and consoles and language servers later | Kernel's doors | M | #1021 |
| 11 | **See what a script says while it runs** | Live output, Stop, errors that lead to the line | Developer Tools | M | #684 |
| 12 | **Changes, for Git** | Commit a part without leaving Rackmac | Developer Tools | L | none until Marc says yes |

## What parts cannot do yet

The Org design found most of these too, and has the longer list ("Can an outside extension do it"). For this plan:

- **Keep a program running and read from it.** `program-run` runs once, gives everything at the end, and stops after a minute unless told otherwise. This one gap holds up scripts with live output, a console, and language servers. Rally's worker processes have the streams already.
- **Find a program.** The manifest names a fixed path, and Git and Python are elsewhere on each computer. The person should be able to point to one, and that is what is allowed.
- **Remember a folder that the person picked** (#908).
- **Learn that a file changed, and open a file at a place.**
- **Load the workbooks' engine** for small sums, and the notes' own modules.

From Rally, no piece was found to need anything new. That comes from reading its manual and code. Two things were not looked into: scrolling two texts together (piece 3), and a second window.

## Order of work

It fits [REDESIGN.md](REDESIGN.md), section 11, and moves none of its steps.

1. **First, as now:** what the MVP still has open (#941, #942, #946), and the work in other threads: PDF, .rtf files, notes and tasks, tests in real windows. The Org spike (#1016, DECISIONS.md, entry 32) stands beside this plan.
2. **With step 8, the Library and the other ports:** pieces 1 to 7. Most of them are ports from the old core or finish one.
3. **After reminders and calendar files (#771):** piece 8. Piece 9 fits anywhere.
4. **With Developer Tools:** pieces 10 to 12, in that order.
5. **Before a public release:** accessibility (#967) and help (#968), which this plan does not replace.

**The first three, and why these:**

1. **Finish Find and the small text commands.** The smallest piece, used every day, and Rally can do the hard part already.
2. **All files in the panel, and Rename Several Files.** PRODUCT.md's own example of a chore, and it needs no script.
3. **Code that reads well.** The fifth job in PRODUCT.md ("Read and review code safely"), and the one that has nothing on `develop` yet. Marc needs it for writing parts.

Each serves a job in PRODUCT.md, needs nothing new from Rally as far as was read, and stays out of the files that other threads work on now. Colours for code blocks in notes come after "Finish planned notes and tasks" is done with them.
Print and export would come first by value. It is larger and touches how every document is laid out, so it is fourth.

## What Marc decides

| | Question | Recommended |
|---|---|---|
| 1 | **Git:** does Rackmac get a panel for it? | Yes, in Developer Tools, off by default, as the last of the twelve. Office workers have Version History and never see it |
| 2 | **A terminal inside Rackmac?** | No. Run for Racket scripts, and the system's own terminal for the rest |
| 3 | **Files on other computers over SSH?** | Not now. Synced folders and network drives cover the office. An extension later, if you miss it |
| 4 | **Patterns (regular expressions) in Find:** for everyone, or only when turned on? | Only when turned on, so that Find stays simple |

Without an answer, work can start on the first three pieces with the recommendations as they are.

## Sources

- The [GNU Emacs manual](https://www.gnu.org/software/emacs/manual/html_node/emacs/index.html) and the [other manuals that come with it](https://www.gnu.org/software/emacs/manual/). The site did not answer on the day, so their source texts were read in the
  [mirror of Emacs's repository](https://github.com/emacs-mirror/emacs/tree/emacs-31/doc), branch `emacs-31`, with [NEWS](https://github.com/emacs-mirror/emacs/blob/emacs-31/etc/NEWS). Of the main manual the chapters on files, spelling, programs, the Mac and miscellany were read in part, and of the others only which ones there are.
- The current version: [Homebrew's formula](https://formulae.brew.sh/formula/emacs) and [its app build](https://formulae.brew.sh/cask/emacs-app), both at 31.1.
- No code of Emacs was read, and no text of its manuals is copied here. They are under the GNU Free Documentation License, and Rackmac is MIT.
- Rackmac: [PRODUCT.md](PRODUCT.md), [REDESIGN.md](REDESIGN.md), [FORMATS.md](FORMATS.md), [DECISIONS.md](DECISIONS.md), the reference for parts, and the code.
