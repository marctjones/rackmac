# Rackmac: what it is and who it is for

_Owner's direction of 2026-09-25, with the audience widened on 2026-12-20 and architecture made the first priority
([DECISIONS.md](DECISIONS.md), "Carried over"). The design is
[REDESIGN.md](REDESIGN.md); the plan is the GitHub milestones; the rules for what a person sees and presses are "The interface" below._

## Who it is for

Professional office workers: people who write for a living but are not programmers (consultants, analysts, managers,
researchers, lawyers, policy and operations staff), and anyone with the same shape of work. No one profession comes
first (owner, 2026-12-20; this replaces "lawyers first"). Examples below that mention exhibits or a firm are
examples, not a target. They take notes all day (calls, meetings, research, decisions), turn some of those notes into
documents that leave the building as PDF, Word or Markdown, keep a lot of files in folders they did not choose
(OneDrive, SharePoint libraries, an organization's document system), and do a little automation on the side: a Python
script that renames exhibits, a Racket script that fills a template. They also review scripts and small programs
written by others and need to read them comfortably without being able to break them.

Their daily tools are Outlook, Chrome, SharePoint, Word for the web, and on a Mac Pages and Keynote. Most of them, and most organizations, are on Windows. Their colleagues use
Word and PowerPoint and nothing else. Rackmac is the place they stay in as much as possible, and it has to make
the handoff to those colleagues painless in both directions.

## Jobs to be done

1. **Capture a note in seconds** and find it again in seconds, weeks later, by folder, title, tag, date or a word
   inside it.
2. **Write a document that reads like a document** while it is being written: headings, emphasis, lists, checkboxes,
   links, without seeing a wall of symbols, and without the file becoming anything other than plain text.
3. **Keep notes connected:** a call note links to the matter note, the matter note lists what links to it, a
   task in one note shows up in one place with every other open task.
4. **Move work to and from Word people:** paste from Word and keep the structure, import a `.docx` a colleague sent,
   export a note as `.docx` or PDF that looks right, copy a passage as rich text into an Outlook message.
5. **Read and review code safely:** open a Python or Racket script with coloring and line numbers, mark it
   read-only while reviewing, jot a note that points at line 42, and run only what was meant to run.
6. **Trust the tool:** nothing is lost on a crash, files changed elsewhere are noticed, everything is plain files
   that sync, back up and open anywhere.

## The architecture finish line

Architecture comes first ([DECISIONS.md](DECISIONS.md), entry 37). The finish line is an editor that is better than Emacs for design and for writing a part, with the only compromises those that Racket itself requires, and with the safety the design already asks for: a small kernel, and parts that stay replaceable.

A compromise is one of three kinds, and the pages that judge the goal name which:

- **Racket.** Immutable values, a module language, contracts, and a closed kernel that is changed by building Rackmac again. These follow from writing the editor in Racket rather than in a Lisp that redefines itself.
- **Safety.** A grant for each power, a compartment, and asking before a new part runs. Emacs asks for none of these. They are kept because the design protects a person from a mistaken part, and later from code they do not vouch for.
- **Unfinished.** A shipped feature whose body is still shell code, a door that runs a part's work as the kernel, and Save that is not yet a command. These are not required by Racket. They are work still to do.

"Rackmac is an improved Emacs used as a platform" below names the product. It does not say the finish line is reached.

## What comes first

The owner's order of 2026-12-24 ([DECISIONS.md](DECISIONS.md), entry 25; the steps are in [REDESIGN.md](REDESIGN.md) §11):

1. **The MVP: a notes editor that can be changed while it runs.** Markdown notes in tabs with a folder panel, Find, undo, saving and recovery, a picker for every command, one's own commands, and
   built-in parts that can be replaced. No .docx files, tables or Library yet.
2. **A simple word processor**, early after it.
3. **The other file formats, the most common first:** Excel, pictures and PowerPoint, and PDF. PDF, which waited for Rally's sandbox (entry 26), opens since 2026-12-29.
4. **The fuller word processor**, with pages.

The rest of this page describes the whole product, not the MVP.

## The default experience

Shortcuts below are written with the Mac's keys: ⌘ is Ctrl and ⌥ is Alt on Windows and Linux (`Mod` in the code).
"Reveals" means the system's file manager: Finder, File Explorer, or the Linux desktop's.

**First launch.** A window that looks like a small office app: a toolbar of familiar buttons (New, Open, Save,
Undo, Cut, Copy, Paste, Find, and, for notes, Bold, Italic, Link, Heading, lists, checklist, Export), a
Library sidebar on the left, a start screen in the middle with three buttons (New Note, Add Folder…, Open…) and
a Recent list. Adding a folder is the only setup: the dialog suggests Documents, the OneDrive and SharePoint
folders the sync client already keeps on this computer, and iCloud Drive where it is present. A "Getting started" note is one click away and
is itself a note with checkboxes to tick. Nothing asks about keyboard styles, languages or configuration files.

**A day of notes.** ⌘N makes a note in the selected folder. Typing `# Call with J. Roe` shows a heading, sized and
bold, with the `#` small and grey; ⌘B bolds a phrase; a line starting `- [ ]` becomes a checkbox that can be
clicked; `due 2026-09-30` on that line turns the date into something the Today view will list; `[[Roe v. Doe]]`
offers the matching note as you type and becomes a link you ⌘-click. The document is centered at a page width in a
proportional font. If you want to see or fix the raw Markdown, one button (or ⌥⌘U, Chrome's View Source key)
switches this document to plain source and back, and it remembers which you prefer. The sidebar shows Recent,
Folders, Tags, the note's Outline and what links here. ⇧⌘F searches every note in the Library. The file on disk is
ordinary Markdown the whole time; Word, Obsidian, GitHub or a text editor would show the same words.

**Sharing with a Word user.** File > Export as Word… writes a `.docx` (with the organization's template if one is chosen in Settings, under Notes: its styles, page, headers and footers); File > Export as PDF… writes a PDF directly from the formatted view (no extra software); ⌘P prints, and the
system's print dialog can save a PDF too. A `.docx` that comes back opens as a .docx document, is corrected in place and is
saved as Word (from the simple word processor on); File > Import Word Document as a Note… makes a Markdown note of it, with its pictures in a folder beside the note, and says what is not in there, such as comments. Paste with Formatting keeps the bold and the bullets of a few paragraphs from Word; Copy puts formatted
text into an Outlook reply. Rackmac reads and writes these formats itself (owner, 2026-12-20).

**Reviewing a script.** Opening `rename_exhibits.py` switches the document area to monospace with line numbers and
coloring; the Format group gives way to Run (Racket) and Run in Terminal (Racket and Python); "Review (read-only)" locks the
text, and "Add Note About This Line" starts a note that links back to the line.

## Principles

- **The file is the truth.** Every document is a plain file a colleague can open elsewhere; rendering is styles
  over the same characters.
- **An office app, not an editor for programmers.** Proportional text, page width, Office shortcuts
  (⌘B, ⌘I, ⌘K, ⌥⌘1–3, ⇧⌘L, ⌘,), menus called File, Edit, Format, View. Code looks like code only when the
  document is code.
- **Nothing named after Emacs.** The flexibility stays underneath. One setting is the exception: Emacs's shortcuts can be chosen, and are off until somebody does (owner, 2026-12-30, in place of "no preset with Emacs's keys ships", 2026-10-10).
- **Markdown with Org's good ideas.** Notes are `.md` files; outline, folding, checkboxes and states, tags, dates
  and links are layered on syntax other tools also understand. Rackmac's own notes
  are never `.org` files; a separate extension may open those ([DECISIONS.md](DECISIONS.md), entry 32).
- **Modern layout and color, drawn by Rally**, light and dark, with no `racket/gui` (owner, 2026-12-13 and 2026-12-21).
- **Calm and safe.** Unsaved work is kept and offered back, a file that changed on disk is noticed, and messages do not get in the way of writing ("The interface" has the rules).
- **Formats are Rackmac's own work.** Every file format is read and written in Racket, and other programs are references for tests only
  (owner, 2026-12-20). PDF is read by a program made from Excise, run in the sandbox ([DECISIONS.md](DECISIONS.md), entry 34).
- **Read well first, then edit what office work needs** (owner, 2026-12-24, [DECISIONS.md](DECISIONS.md), entry 25). For Word, Excel, PDF and PowerPoint, a file first opens and
  looks very good, though not perfect. Then come the edits that ordinary office professionals make. Matching the other program is not a goal.
  Advanced editing is left out on purpose, because it makes the program harder to use. What Rackmac cannot show or edit stays in the file, and it says so.
- **Fully cross-platform.** Rackmac is an improved Emacs used as a platform for building office-worker apps, and it
  runs on macOS, Windows and Linux as equal targets (owner, 2026-12-19). A feature is done when it works on all three.
  A system service (spelling, the clipboard's rich types, key storage, the Trash, a native view) sits behind one
  interface with an implementation, or a working fallback, on each system. Because most of the audience works on
  Windows, a feature that works only on the Mac does not meet this audience's needs ([DECISIONS.md](DECISIONS.md), "Carried over").
- **Pre-release.** Releases are `v0.x`, until Marc says otherwise.

## What it is not

- **Not a replacement for all of Word, Excel, PowerPoint or Acrobat.** A simple word processor comes early, and a fuller one with pages, headers and footers
  after the other common formats (DECISIONS.md, entries 19 and 25). Never: mail merge, macros, text boxes, WordArt, complex columns. What the other
  formats get and leave out is proposed in [FORMATS.md](FORMATS.md).
- **Comments and tracked changes stay in their own formats** (decided 2026-10-18). Rackmac
  never writes a comment or tracked change into a Markdown note. In formats that carry them natively (.docx,
  Docling) it shows them faithfully and, where editing is enabled, writes them only as that format's own
  attributed revisions and comments.
- **Not an IDE by default; the IDE is an extension** (owner, 2026-12-20). The default product has coloring, a gutter,
  read-only review, compare and a Run for Racket scripts, and nothing more for programmers. A block of Racket or Python in a
  note runs too, by a command, after asking once for that exact text, and without reach to files or the network. A formula under a table, and a view's question, run no code from the note. Run has the same
  walls, and shows what the script prints while it runs; a program that needs files or the network runs in the system's terminal, after a question of its own. Developer Tools is an
  extension, off by default, that makes Rackmac the IDE for writing Rackmac extensions and Racket scripts (Racket-aware
  editing, Explain for everything, a console, reload, tests, tracing). An office worker working with Markdown and Word
  documents never loads it or sees it, and it costs no start-up time when off. The schedule places that extension with the architecture work (#1051). Plan:
  [Rackmac plan: a home for extension developers](https://claude.ai/artifact/GJ4i2SBNDCK9AXTo2HtmyL).
- **Not integrated with Outlook, SharePoint or Microsoft 365 through APIs.** Synced folders, the clipboard,
  and opening, importing and exporting files are the whole integration. No Graph, no sign-in, no mail filing. (PDF files open to be read, and for highlights and notes: PDF.md.)
- **Not a cloud service.** No account, no telemetry, no server. Files live where the person put them.
- **Not an Emacs.** Not in names or habits, and not in keys unless the person chooses them in Settings.

## How the programming power stays available without being in the way

Rackmac's own features are made of what anyone can add: commands, keys, settings, kinds of document, and services that can be replaced.

For the person who wants more, the path is graded. **Settings…** (⌘,) has every setting, finds one by its name or by what it does, and takes one back to its usual value. Notes, .docx documents and code can have values of their own, such as a larger text, and so can a folder, for what is in it and in the folders in it. Bigger Text then changes the nearest one. Where a kind and a folder both have a value, the kind's holds. **Tools > New Command…** writes a small program that works at once
and opens it in a tab; **Load This Part** puts a change in place while Rackmac runs, and **Check This Part** also runs
the checks that the part has in its program and lists in a panel what is wrong. **Racket Console…** tries out Racket, the language of parts, or something inside one of the person's own parts, and shows at once what it gives; Stop (⌘.) ends what runs there.
Where something in a part's program, or in a script that Run ran, went wrong, **Go to Line** leads there: from the output, the question before a part is turned on, the Parts window and the Activity Log. **Tools > Customize a Copy…** copies one of the parts that Rackmac itself is made of, to be changed; the copy is used in place of Rackmac's own once it is loaded, and turning it off has Rackmac's own back. **Tools > Change This Definition** does it for the one definition at the caret, so that all else of the part stays Rackmac's own and is updated with it. **Tools > What Does This Do?** finds any command, key, setting or part and shows which part made it, which others change it, and where that is written. The **Parts** window turns a part off, says what went wrong with it, and puts another one in the
place of one of Rackmac's own. A part says what it needs, such as a file or the clipboard, and the person is asked before it runs. When a part keeps Rackmac from starting, it starts in safe mode.
How to make one is in the guide, `docs/guide/parts.scrbl`. **Find a Command** (⇧⌘P) lists every command by its plain name, so power is one search away and never in the way of writing a note. When a command asks more than one thing, **Back** asks the question before again.

**Tools > Record Actions** records what a person types and does, until **Stop Recording**; the status line says "Recording" and stops it with a click.
**Play Recording** does it again where the caret is, and **Play Recording Several Times…** as often as asked, in one step of Undo. Typing, the keys that move
the caret or delete, and commands are recorded; the mouse and Undo are not, Cut is recorded as deleting and Paste as the text that was pasted, and a message says what else is left out.
**Save Recording as a Command…** makes a command of it, which opens as a part like one from New Command. ⌥⌘R shows the five of them, each with a letter.

**A group of commands by letter.** One key can show a group of commands that belong together, in the place where Find a Command stands: a letter runs one, and
a digit goes to the next value of a choice that they share. A command that does not apply is there and cannot be chosen, so its letter stays the same. The choices made last come back for the same document
and for others in its folder. Recording is the only group that Rackmac has itself; **Commands by Letter…** in Find a Command lists all, with those of a person's parts.

## The interface

These are the rules for what a person sees and presses, and the only place that has them. They were gone through on 2026-12-24 against the code of the new app, by reading; nothing was looked at on a screen.
They have three parts: what holds now, what is planned and not in the app, and eight places where an older rule and the app differ and the app stays as it is.
A date with "owner" marks a decision of Marc's. Shortcuts use the Mac's keys: ⌘ is Ctrl and ⌥ is Alt on Windows and Linux.

### In force: look

- **The look is Rally's own** since Rally 0.55 (2026-12-29; before that it was the system's, [DECISIONS.md](DECISIONS.md), entry 27), with Rally's accent and not the one chosen in the system.
- **Colours have names and no values.** Rally's theme has the colours, in light, dark and high contrast, as the system is.
  Code writes a name (`'accent`, `'dim`, `'window`) or a style (`'strong`, `'link`). A picture made in code has no theme, so its grey has to be seen on light and dark.
- **Light and dark for the whole app** (owner, 2026-10-20): Settings > Appearance, as the system or one of the two.
- **A theme can be chosen** (2026-12-29, after the owner asked for it): Settings > Theme, one of those that come with Rally, each for light and dark. All open windows change at once. Printed pages do not follow it.
- **Text has a contrast of at least 4.5:1** in both. The colours are Rally's, and so is the test of it. Nothing is told by colour alone: a task is a box with a mark in it.
- **Type.** Menus, buttons and text are in the system's font. Fixed width is for code, and for whoever turns it on in Settings. Headings in a note are bold and 1.6, 1.4, 1.2 and 1.1 times the text.
  Text size and line spacing are the person's.
- **Spacing in windows and dialogs:** 20 round the edge, 24 between groups, 16 or 12 between rows, 8 between a control and what belongs to it, 6 or 2 between a line and its explanation.
  Rally's controls have their own sizes. Do not set them.
- **Icons are Rally's, by name** (`document-add`, `arrow-undo`, `text-bold`). Draw none of your own. Each has its command's title for whoever cannot see it.
- **Controls are Rally's**, the same on all three systems (owner, 2026-12-13 and 2026-12-21). A control that is missing is made in Rally.

### In force: the window

- From the top: the menu bar, the toolbar, then the side panels beside the tabs with the documents, a panel along the bottom, and the status line.
- **The tabs are one flat strip**, the same on every system (owner, 2026-09-25).
- **The start screen**, when nothing is open: New Markdown Note, Open…, Get Started, Add Folder… and the last files. No setup and no questions.
- **Help** opens two notes that come with Rackmac, as copies: **Get Started**, to practise in, and **Rackmac Guide**, short answers by task, which can only be read. Their keys are written as this system has them.
- **A file dropped on the window** opens. A note that it is dropped into takes it as a link or a picture.
- **F6** goes to the next document or panel that shows, and ⇧F6 back.
- **Side panels** hold what goes with the document or leads to one: Notes, Outline, Today. The bottom has the Activity Log. Each is shown and hidden in the View menu. An empty panel says that it is empty (the table at the end, 7).
- **The outline** shows the headings, set in by their level. In a note a heading in a quote or a list is not one of them. It follows the caret, and a click goes to the heading.
- **The Notes panel** shows the folders a person added, with the notes in them. Taking a folder off the list leaves the folder as it is. A right click makes a note there, and renames or deletes one: a deleted note goes to the Trash, and Rackmac asks first. The new name is typed in the note's row, which F2 does too, and Escape leaves the old one.
- **Show All Files**, in the menu of an added folder, lists every file in it but the hidden ones, and Show Only Notes goes back. A click opens a file in Rackmac when it can show it, and otherwise in the program that it is for; a file that could be a program is only shown in its folder. Files are renamed, moved and deleted as notes are, and keep their ending. Show in Finder (or the system's own name for it) and Copy Path are there for notes too. The search and the links go on looking at notes only. A folder lists 5,000 files at most, and says so when it has more.
- **Rename Several Files…**, in the menu when several files are chosen, shows each old name with the new one beside it. A name is typed, or made for all: Replace words, Add before, Add after, Number them, Put the date first (the one in the name, or else the day the file was last changed). A name that cannot be used says why, and nothing happens before Rename. Links in notes are asked about once, and Undo Rename takes all of it back.

### In force: what gets a place

An editor has what people really use, not all that Office has (owner, 2026-12-29).

1. **Show and keep a feature before offering to edit it.** What a file has shows, and is there after a save, also where Rackmac cannot change it.
2. **The toolbar has what most office workers use daily, and the menus what they use monthly.**
3. **Everything rarer is in Find a Command alone**, or is an extension that is off by default.
4. **A new command needs a real document or task behind it.**

Styles are for people who publish books and newsletters, so there is no picker, editor or list of them, and what people read never says the word. A file's own styles show and are kept.
Normal Text, Title and Heading 1 to 6 are plain choices, and other formatting goes on the selected words or paragraphs, never on the file's style.

What a document's author restricted is said in a line and not followed, unless a setting is on (owner, 2026-12-29; [WORD-PROCESSOR.md](WORD-PROCESSOR.md), Restrictions).
What a file's format cannot store is grey from the start, and says why (`make-command-limit`, [KERNEL.md](KERNEL.md) §7.5); nobody first learns it from saving.

### In force: commands, menus, toolbar

- **Everything a person can do is a command**, and Find a Command (⇧⌘P) finds it by its title.
- **A title** is in Title Case and says what happens ("Add Notes Folder…"). It ends in "…" when something is asked before anything happens, and only then. **The help** is one plain sentence with a period.
- **Dim what does not apply; hide only what belongs to another kind of document.** The Format menu is there for notes alone. The same condition holds for the menu, the button, the key and the picker.
- **Menus:** File, Edit, Format, View, Tools, Window, Help, in this order, with the usual names for what is in them. **Window** has a line for each open document, the one in front checked, and Next Tab and Previous Tab (⌃Tab and ⌃⇧Tab).
- **The toolbar follows the tab** (owner, 2026-10-20). One row, at most three groups (owner, 2026-09-25): file, edit, and the document's own. Now that is New, Open, Save; Undo, Redo; in a note Bold, Italic, Bulleted List; and in a word processor's document Font, Text Size, Bold, Italic, Text Color, Highlight, Bulleted List, Numbered List, Line Spacing.
- **A person can have it otherwise.** A right click on a button moves it left or right or takes it off, and brings the usual buttons back; so does Settings. Any command gets a button with **Add to Toolbar…**, which is also in the menu of its row in Find a Command. A command without a picture shows its title.
- **Shortcuts are those of Office, Pages, Notes and Chrome.** Each has ⌘ in it. None is a sequence (Emacs's are, where they are chosen), none is ⌥ with a letter alone, and none is one that a system keeps for itself.
- **A person can have other shortcuts.** The panel **Keyboard Shortcuts** (View menu, and a button in Settings) lists every command with its keys and where it can be used. A double-click on one, or **Change Shortcut…** in Find a Command, waits for the new keys to be pressed. It says which command has them now, and that one goes without. Keys that type or move the caret are refused, and so are those of Save, Copy, Settings and the like. Keys that the system usually has for itself can be given, and the window says whose they are. Usual Keys takes one change back, and Usual Keyboard Shortcuts all of them.
- **Emacs's shortcuts can be chosen** (owner, 2026-12-30): Settings > Shortcuts, off by default. They apply at once, in texts, menus and lists. The usual ones stay beside them, but for those whose keys
  Emacs has another use for, which on Windows and Linux are many, such as Ctrl+C and Ctrl+K. What the person gave a command goes before both. Stop keeps its keys, and Ctrl+G does what Escape does.
- **Shortcuts are learned by the way.** After a command was run from Find a Command or the toolbar, the status line says its shortcut, once for each command until Rackmac starts again, and never in place of what the command itself says. The menus show the keys already. A setting turns it off.

| Command | Key | | Command | Key |
|---|---|---|---|---|
| Undo / Redo | ⌘Z / ⇧⌘Z | | Heading 1 / 2 / 3 (to 6 in the word processor) | ⌥⌘1 / 2 / 3 (to 6) |
| Find / next / previous | ⌘F / ⌘G / ⇧⌘G | | Body Text | ⌥⌘0 |
| Search All Notes / Quick Open | ⇧⌘F / ⇧⌘O | | Find a Command | ⇧⌘P |
| Show Library | ⌥⌘S | | | |
| Capture | ⇧⌘I | | Bulleted / Numbered List | ⇧⌘8 / ⇧⌘7 |
| Settings | ⌘, | | Checklist / Mark Done | ⇧⌘L / ⇧⌘U |
| Bigger / Smaller / Usual Text Size | ⌘+ / ⌘- / ⌘0 | | Quote | ⇧⌘9 |
| Show Markdown Source | ⌥⌘U | | Increase / Decrease List Level | ⌘] / ⌘[ |
| Commands for a Recording, by letter | ⌥⌘R | | | |
| Bold / Italic / Inline Code | ⌘B / ⌘I / ⇧⌘C | | Load This Part | ⇧⌘R |
| New Markdown Note | ⇧⌘N | | Stop the Running Command | ⌘. |
| Start Slide Show / from This Slide | ⇧⌘Return / ⌘Return | | New Slide / Duplicate Slide | ⌥⌘N / ⇧⌘D |
| Underline (Word, slides) | ⌘U | | Larger / Smaller Text (slides) | ⇧⌘. / ⇧⌘, |
| Bring to Front / Send to Back (slides) | ⇧⌘] / ⇧⌘[ | | Bring Forward / Send Backward (slides) | ⌥⇧⌘] / ⌥⇧⌘[ |

### In force: a note

- A Markdown note has two views of the same text: **Formatted**, with headings sized and the marks hidden, and **Markdown Source**, with every character there. ⌥⌘U changes between them. The file is the same in both.
- The caret does not stop inside marks that are hidden. Enter goes on with a list. The formatting commands are the same in both views.
- **A link opens with ⌘-click**, or with Open Link in the menu of a right click and in Find a Command. Resting on it says where it goes, and Rackmac asks first when its words are another address. A note opens in a tab, at its heading; one that is not there can be made.
- **Search All Notes (⇧⌘F, everywhere)** looks for words in every note of the folders in the Notes panel, also in what is typed and not saved. A panel lists the notes that have all the words, first those whose name has one, with the lines below each; a click on a line opens the note there. Words "in quotes" stay together. A note over 2 MB, or one that is only in the cloud, is not looked at, and the panel says how many those are. `tag:billing` or `#billing` keeps notes with that tag, `folder:Old` those whose path has that, and `due:week` those with an open task due then.
- **Links to This Note** is a panel with the other notes that link to the one in front, and the lines that do.
- **The Library** is the Notes panel (View > Show Library, ⌥⌘S). It shows Recent notes that were opened, the folders, and Tags: each tag once, with the notes that carry it. A tag in a code span or a code block is not one of them.
- **Renaming a note** in the Notes panel asks whether to change the links to it, when there are any. The note keeps its old name in its front matter, under `aliases`, and a link by an old name opens it, in Rackmac.
- **`[[Name]]` finds a note by its name**: the one in the same folder, or else in any folder of the Notes panel, the one with the shortest path first. After `[[` all of them are offered.
- **Move Note** in the Notes panel puts a note in another folder of notes. The links in it, also to pictures and other files, are kept right, and it asks about those to it. A link that finds the note anyway is left as it is.
- **Find Links That Lead Nowhere (Edit)** lists the links in all notes to notes, headings, pictures and other files that are not there. Web addresses are not looked at.
- **Rename Heading (Format)** gives the heading that the caret is under other words, and changes the links to it: in this note at once, in others after asking.
- **Spelling:** a wavy line, in the colour of the text, under each word that the system's dictionary does not have, in notes, plain text, .docx, .odt and .rtf documents, and never in code, links, tags or the file of a program. In a .docx, .odt or .rtf document each word is looked up in the language that the document says it is in, which Language… in the menu Format changes for the selection or the whole document, and has no mark when the system has no dictionary for it; deleted text that is tracked, the results of fields and addresses have none. A correction there keeps the word's look, link and comment. The word at whose end the caret is has none yet. A right click on such a word offers others in its place, and Learn Spelling, which adds it to the system's dictionary, and Ignore Spelling, until Rackmac is closed; it does so with checking off too. In the menu Edit, Next Misspelled Word (F7) selects the next one, and Correct Spelling… offers others for the one at the caret, or takes what is typed. Check spelling, in Settings under Text, turns the marks off.
- **Paste from Earlier… (Edit, ⇧⌘V)** lists the last thirty texts that were copied or cut in Rackmac, the newest first, and pastes the one that is chosen in a text or a table. They are forgotten when Rackmac ends, and Forget What Was Copied empties the list. What other programs copy is never in it, so a password from a password manager is not.
- **Change Case… and Sort Lines… (Edit)** work on what is selected in a note or a plain text: capitals, small letters, Title Case or Sentence case for its words, or for the word at the caret, and A to Z or Z to A for its lines. Break Lines at a Width…, Remove Spaces at Line Ends, Swap Words and Swap Lines are in Find a Command only. In a note, headings, lists, tables and code are not broken, and the two spaces that make a line break stay.
- **Remove Duplicate Lines, Keep Only Lines With…, Remove Lines With… and Number Lines…** are in Find a Command too. The first three work on the selected lines, or on all when nothing is selected; numbers go only to lines that are selected.
- **Change Case… in a .docx, .odt or Docling document** leaves each letter its look, links and comments. The commands for lines are not offered there.
- **Find (⌘F)** has boxes for Match case and Whole words, and one for a Pattern (a regular expression) once Patterns in Find is on in Settings. A pattern is looked for while you go on typing: Stop, another search or closing Find ends it, and so do ten seconds. List All shows every line that has a match in the panel of the searches, and a click goes there.
- **Go to Line… (Edit)** takes the number of a line, and so does a click on the caret's place in the status line. Past the last line it goes to the last.
- **Word Count… (Tools)** counts words, characters and paragraphs of what is selected, or of the whole document, and says how long it takes to read. While something is selected the status line has its words, and a click on them counts the rest.
- **Replace in All Notes (Edit)** asks for the words and the new ones, and lists every place first, with the same capitals. The row above them replaces all, or asks at each place, with its line: Replace, Skip or Stop. Nothing is written before the last answer, and a note changes in one step of Undo. After Stop, what is left is listed again.
- **Search Open Tabs and Search a Folder (Edit)** look for words in the files that are open, which can be notes, documents, tables and slides, or in every text of a folder that is picked for that one search, and show them in the same panel. Hidden files and folders such as `.git` are left out, and so are `compiled`,
  `node_modules` and files over 2 MB. They only look: words are replaced in notes.
- **Undo Rename, Move or Replace (File)** takes the last rename, move or replace back, with all links it changed, also after Rackmac was closed. The words that it changed in each note are kept until the next such change, in a file of Rackmac's own, and no whole note. A note that something else changed meanwhile is never written over: it is left as it is, and named. A note that was open with nothing unsaved is saved with its changed links, and in one with unsaved changes they are a step of Undo.
- **A link never starts a program** (#862). An address goes to the browser or the mail program, and a file that can only be a document opens. Any other file is shown in its folder. What is on the network or on another disk is refused.
- **Insert Link (⌘K)** makes the chosen words, or the word the caret is in, a link to what is typed: a web or email address, a note beside this one, a heading of this note or a file in its folder. On a link it changes where that goes, and
  Remove Link leaves its words. After `[[` and a letter the notes beside this one are offered, and after `#` the headings of the note that is named, or of this one.
- **A click on the box of a task ticks it** or clears it, as Mark Done (⇧⌘U) does for the task at the caret, a box or a heading with a word such as TODO. What was in progress is done next. The line gets the day, `done 2027-01-08`, and one with
  `every week` stays open and moves on to its next day instead. The Format menu also has Start Task, Cancel Task, Due Date… and Priority… (highest to lowest). In Source the box is three characters like others.
- **A day is typed in words**, in Due Date…, in Capture and at the end of a task: `due friday`, `due in 2 weeks`, `due dec 21`. When Return ends the line, it becomes the date in the file. 12/11 is not taken, since it is another day in another country.
- **Due Date… shows a calendar** under the field for words, and says which day the words mean while they are typed. A click on a day, Today or No Date answers too.
- **Fix Task Line (Format)** puts right what does not count in the task at the caret: a day or a priority among its words goes to the end, a day in words becomes a date, `every 1 week` becomes `every week`, and a task that was ticked in another program gets its day, or its next one when it repeats. It says so
  when there is nothing to fix.
- **Today** is a panel with the open tasks of all notes in the Notes panel: overdue, today, the next 7 days, later and without a day, and in each day what matters most first. A click goes to the task in its note, and one on its box, or Space, marks it done. The menu of a right click starts or
  cancels it, or gives it another day; the note changes, open or not. A task with `start` and a day is not there before it.
  A part can bring the tasks of another kind of file, such as an Org file, and then such files in the folders are listed and have their tasks there too, and the person is reminded of the times in them as of those in notes.
- **Calendar (View)** is a panel with one month and a dot on each day on which an open task is due, or that has an appointment in a calendar file which shows in Today. A click on a day puts it before everything else in Today, with its tasks and appointments, and another click takes it out again. The arrows go by day and week, Page Up
  and Page Down by month. A task that repeats is there on its next day only, and an event that a note has is not there.
- **Today’s Note (File)** opens `Daily Notes/2027-01-08.md` in the first folder of notes. It is made the first time, as a heading with the day, or from the note `Template` in that folder, which Template for Today’s Note makes and opens. In it `{{date}}` stands for the day in words and `{{day}}` for `2027-01-08`. The tasks and
  days of any note with `template: true` in its properties are not in Today, in reminders or in an exported calendar file.
- **Passages (Edit)** are texts that are used again: a clause, a signature, a reply. Each is a small note in the folder `Passages` in the first folder of notes, or in the folder that Passages Folder… (File) chose, which a team can share. **Insert Passage…** finds one by its name and shows how it begins.
  Blanks such as `{{client}}` are asked for in one form, which shows the text as it is filled; one that is left empty stays. `{{date}}` and `{{day}}` fill themselves. Blocks of code keep their braces. In a note and a plain text a passage goes in as it is written, and in a Word document with its formatting, as one step of Undo.
  **Save as Passage…** keeps what is selected, from a Word document too. With `short: ;sig` among its properties a passage is offered in notes and plain texts when `;sig` is typed, and goes in only when it is taken; its blanks stay then. **Fill In Blanks…** asks for those of the whole document, or of what is selected, also in a Word document. Nothing in a passage is run.
- **New from Template… (File)** lists the types of note: Meeting, Project and Matter, which come with Rackmac, and the notes in the folder `Templates` of each folder of notes. One of the person's own goes before one of Rackmac's with its name. A form asks for the title, the fields of the type and any other blank. A day is
  typed in words and the form says which one it is. What is wrong is said in the form, and nothing that was typed is lost. The note goes where the type says, and one that is there is never written over.
- **New Type of Note… (File)** is a form too: a name, a folder, the fields with what answers each, and headings. It makes a template, an ordinary note ([OUTLINE-FORMAT.md](OUTLINE-FORMAT.md), 16), and opens it. Change Type of Note… shows the same form for one that is there, and keeps all else that the template has. Notes that were
  made before stay as they are. Nothing that a template says is run.
- **Note Fields… (Format)** shows what stands at the start of the note in a form, with the choices that the note's type has, and the fields of the type that the note lacks. It names what it does not understand, and leaves that as it is written. A change is one step of Undo.
- **List Notes of a Type… (File)** opens a note with a view of all notes of the type and their fields, and makes it the first time.
- **Count Days… (Tools)** answers while it is typed: the days and working days between two days, or the day that is so many days, working days, weeks, months or years from another. It says how it counted. The day that is counted from is not itself counted, and the last one is. Working days are Monday to Friday, without what lasts whole days in the
  calendar file that the person chose for holidays; those that were left out are named, and so are the years for which the file has none. A month from January 31 is the last day of February. It knows no rules of courts or contracts.
- **Start Timing (Tools)** notes when the person began to work on the task at the caret, or on the heading or the note that it is in. Stop Timing notes the end. The times are lines in the note Time Log in the first folder of notes ([OUTLINE-FORMAT.md](OUTLINE-FORMAT.md), 8), where they can be put right by hand; the notes
  themselves are not changed. One thing is timed at once: starting another ends it, and so does marking the task done or cancelled, also in Today. The status line says what is timed, and a click goes there. Forget This Time takes it away. It goes on when Rackmac is closed. An Org file keeps its times in itself, apart from these.
- **Table of Time… (Format)** puts a table in the note of how long each thing in it took, for a week, a month or ever, which stays up to date. Insert View has Time Spent for all notes, with a sum for each group.
- **Move Heading To… (Edit)** shows in notes, and in a file whose part knows how, such as an Org file. It moves the heading at the caret, with all under it, under another heading of the file or of another such file in the folders, which need not be open. The picker
  has each heading with those above it, and with its file when that is another one. In one file it is a step of Undo; Undo Rename, Move or Replace takes a move between two files back.
  Between two notes the links in all notes go on leading to it, and those in it to where they did. Footnotes go along, and stay too when the rest of the note needs them. When a link could then lead to another heading of the same name, nothing is moved and the person is told.
- **Archive Heading and Archive All Finished (Edit)** show in such a file too, when its part has an archive. They move a heading, or all that are done, into the archive that the file has: a file beside it, which is made, or a heading in it. They are taken back as a move is.
- **Capture (⇧⌘I, everywhere)** asks for a line and adds it as a task to the note Inbox in the first folder of notes, without leaving what is open. When a part can add to files of its own kind, Settings has a choice of the Inbox.
- **The log of tasks:** what was done, started or cancelled, and when, is a line each in the note Activity in the first folder of notes. Settings turns it off. A task in a note that is in no folder of notes is not in it.
- **A picture shows in the note** in the place of its words, no wider than the text and no higher than 640. A click puts the caret after it, and two open it in a tab. One that is not there says so in its place. One that another program changed shows anew when the person comes back to the window.
  A picture on the web or on another computer is not fetched; its words show.
- **What is pasted or dropped into a note:** a picture is kept beside it, in the folder `<note's name> assets`, and shows. One that is in the note's folder already stays where it is. Another file becomes a link, and a note in the same folder
  `[[its name]]`. A web address pasted over chosen words makes them a link. Each is one step of Undo, which leaves the picture's file. A note without a name asks to be saved first. Insert Pictures or Files does it without dragging. While something is dragged, a line in the text
  shows where it will go. An attachment out of Mail or a picture out of Photos is kept in the note's folder of pictures, and one dropped elsewhere in the window goes to Downloads and opens.
- **Paste with Formatting (Edit)** puts what another program copied into a note as Markdown: headings, lists, tables, links, code, bold and italic. Its pictures are left out, and nothing is fetched. Paste puts its words alone.
  In a Word document it does the same, with the document's own styles and lists. What was copied in Rackmac itself, in a document or in a note, comes into a Word document with its
  formatting by Paste too: bold, colours, links and the like stay, whole paragraphs keep their style, list and alignment, and font and size are those of the place. The cells of a table
  come in with tabs between them, and pictures are left out.
- **Copy and Cut in a note** give other programs its headings, lists, tables, links, bold and italic, so that they look right in an Outlook message or a Word document. A program that takes only text, and Rackmac itself, gets the Markdown. A link to another
  note is its words there, and a picture what it is called. Where the note shows its marks, in Source, the text is all that is copied.
- **What stands at the start of a note between two lines of `---`**, its title, tags and other properties, shows as one line with the title and the tags. It opens while the caret is in
  it: with a click, with View > Note Properties, or when Find goes there. A note opens with the caret below it. Markdown Source always shows all of it.
- **A block of code** whose first line names a language, such as ```` ```python ````, has the colours that a file in that language has. Without a name, or with one Rackmac does not know,
  it has none.
- **A footnote** is written `[^1]` in the text and `[^1]: Its words` on a line of its own, as in other Markdown programs. Both show as a raised number, counted in the order of the text. Insert Footnote (Format) puts in the next one and goes to the end of the
  note for its words. Resting on a number says them, and a click with Command or Ctrl goes there and back. In a Word document that a note is exported to they are Word's own footnotes. A mark without words shows as typed. A footnote is one paragraph.
- **A table shows as a table and is edited in place.** Tab goes to the next cell and from the last one into a new row; Return goes to the cell below, Shift-Return breaks the line in the cell (written `<br>`, shown as a sign), and Escape or an arrow at the edge leaves the table. Only the characters
  of a cell that was changed change in the file. A new column, or one taken away, writes the table's lines anew. The Table menu puts in a table, rows and columns, takes them away and aligns a column, in Source too. A table in a list or a
  quote is one like any other, and what Find finds or the spelling marks is marked in the cells. One of more than 1,200 cells shows as it was typed.
- **A chart in a note is drawn from the table above it** and changes as the table does. Chart… in the Table menu puts one below the table, or makes the one at the caret another kind: columns, bars, lines, a pie or scattered points. In
  the file it is a block of code named `chart` with lines such as `kind: column` and `title: Sales`; `stacked: yes` and `columns: Month, North` can be typed in Source. One that cannot be drawn says why in its place.
- **A diagram in a note is a small Mermaid flowchart**: a block of code named `mermaid`, which other programs draw too. Diagram in the Table menu puts one in; its words and links are changed in Source. One with anything that Rackmac does not
  read (sequence diagrams, subgraphs, styles) stays the code it is, so nobody takes half a diagram for all of it. Charts and diagrams show in lists and quotes too.
- A note opens Formatted. Bold and the other commands act on what is selected, or on the word at the caret.

### In force: earlier versions

- **Save keeps what the document was** ([#847](https://github.com/marctjones/rackmac/issues/847)), of every kind of file that Rackmac writes, without anybody doing anything. When another program changed the file since, what that wrote is kept too. Unsaved work is no version.
- **The panel Version History (View)** lists them with their times, the newest first. A click opens one in a tab to read and to copy from; nothing can change it there. The menu of a right click also has **Compare with Now**, which shows in a new
  document what was changed since as tracked changes (notes, .docx and .odt); **Restore Version**, one step of Undo and not saved by itself; and **Name Version**, such as "Sent to the client".
- **The older, the fewer:** all of the last hour, one for each hour of a day, for each day of 30 days and for each week of a year. All together take no more than 500 MB, and the oldest go first. Settings changes both. The newest of each document,
  those with a name and what a picture, a .docx or another such file was before Rackmac first wrote it stay, also beyond that. A file larger than a tenth of the room has no versions.
- **They stay on this computer**, in the folder `versions` of Rackmac's own data, which only the person can read. Settings says where that is. Nothing is written beside the document or into it. A note that is renamed or moved in Rackmac keeps its versions; one
  that is moved in another program begins anew, and Clear in Settings deletes what it had.
- **For confidential work** the File menu has Clear Version History, for the document or for a folder with all in it, and Stop Keeping Versions. Clearing can turn them off in the same step, or else the next Save begins anew. It deletes the files with
  the old text, and what Undo Rename would need of it, and also the copies that Rackmac before December 2026 made of files with that name, in any folder. It does not reach the document's own Undo while it is open, copies of unsaved work (Settings > Files), or backups that something else made of Rackmac's folder.

### In force: words and behaviour

- **Office words.** Document, tab, note, folder, cut, paste. Nothing named after Emacs, and no "buffer", "mode", "kill" or "yank" in a title, help or message. What a person adds is a *part*.
- **Say what happened and what to do**, in a sentence, with the name of the file. No codes, no blame, no exclamation marks.
- **Messages** go to the status line and stay in the Activity Log until Rackmac ends, newest first, each with its part, kind and time. A part that Rackmac stopped because it kept failing, or one that did not start, needs an answer: a row under the toolbar says so in a sentence, with a button that turns the part on again or shows the parts, one that shows the Activity Log, and one that puts the row aside. News never uses it. A question that has to be answered before going on is a dialog. Its buttons say what they do ("Delete", "Cancel"), and what loses something is never the one that Return presses.
- **Nothing is lost quietly.** Unsaved work is kept as it is typed and offered back after a crash. A file that changed on disk is asked about. When the part that writes a kind of file is off, a bar says that what is open and unsaved of that kind cannot be saved, and has a button that turns the part on again, and one that saves the words alone as plain text. Every command is one step of Undo. One that fails or is stopped leaves the text, what is selected and what can be undone or redone as they were.
- **Reopen Closed Tab (File, ⇧⌘T)** opens the file whose tab was closed last, where the tab was, with the caret and the scroll it had, and then the one before it. It is the file as it is now: what was not saved, and what Undo knew, is gone. It goes back as far as this start of Rackmac.
- **Go Back and Go Forward (View, ⌥⌘← and ⌥⌘→)** go to where one was before a link, a heading, a line, a footnote, a comment, a task or a result of a search, as in a browser, also into a file whose tab was closed since. A caret that is moved, a tab that is chosen and Find make no such place. A place moves with the text round it. They go back as far as this start of Rackmac.
- **Typing never waits.** What takes long is done beside it, and Stop ends it.
- **Everything works from the keyboard**, with the focus seen by its shape and not only its colour.
- **What Rackmac cannot show or edit in a file stays in it, and it says so** (owner, 2026-12-24).
- **Comments and tracked changes stay in their own formats** (decided 2026-10-18): never in a Markdown note.

### Planned, and not in the app

Decided or designed for the whole product. They hold when the thing is built, and its issue says when that is.

- **Links between notes:** names offered while `[[` is typed, and a list of what links here. Links are inserted with ⌘K.
- **The Skeptical Engineering theme**, as an option for later (owner, 2026-12-24): warm paper, one moss accent, IBM Plex, notes in a serif font (#330).
- **Print and Export as PDF**: notes, texts, programs and .docx, .odt and .rtf documents have both, always in the light look; the last on their own paper, with their headers and footers, their footnotes at the foot of the page and their endnotes after the text. PDF files print, all pages or some, as pictures. Notes have Export as Word and Export as Web Page: one .html file with its pictures, charts and diagrams in it, light or dark as the reader's system is, which runs nothing and asks nothing of the network.
- **A page for reading and writing:** the text in the middle, about as wide as a page.
- **The "+" at the end of the tabs** (owner, 2026-09-25).
- **Pasting:** text from another program appears exactly as it was, with what Markdown would take for a mark escaped; only what was copied in Rackmac keeps its formatting (owner, 2026-12-18).
  Paste as Plain Text is ⇧⌥⌘V.
- **The view of a note** is remembered for each document, and a setting says which one a note opens in. A very large note opens in Source, with a message.
- **Each system's manners:** the order of a dialog's buttons, Ctrl+Y for Redo and F3 for Find Next on Windows, Settings and About in the Mac's own menu, a Window menu (#964).
- **Discoverable three ways:** a command shows its menu, its button and its key wherever it is found.
- **More of the usual menus:** Word Count, About.
- **Code documents:** fixed width, line numbers, colours, no wrapping, the current line marked; a way to read without changing; Run (⌘↩) only in code that Rackmac runs. In a Racket file, a part too, the names that fit are offered from the second letter of one: those of the file, of what it requires and of the forms round the caret. A word that is a whole name offers nothing, so that Return begins a line.
  Show Documentation (F1) says how the name at the caret is used and what it does, and Show Definition (F12) goes to where it is defined; the source of a library opens to be read only. Nothing of the file is run for this. The kind left the shell on 2026-12-26 (#1056): it is the part `code`, which a person can copy.
- **Headers, footers and footnotes** of .docx, .odt and .rtf documents are edited where they stand on the page: a double click on a header or footer, a click on a footnote, and Escape goes back to the text.
- **.docx documents:** a white page with black text in both looks (owner, 2026-10-20), unless a setting that is off by default darkens it; and a toolbar with what a .docx document needs ([WORD-PROCESSOR.md](WORD-PROCESSOR.md)). In a tab that cannot be edited, the buttons that change something are not there.
- **A panel for properties**, such as a style or a table: only for several related properties of what is selected, seen in the document while it is open. One choice is a menu item or a button.
  Each change is made at once, is one step of Undo, and can also be made with a command.
- **Folding:** the triangle beside a heading shows when the pointer is there, and a folded part keeps a "…" (owner, 2026-12-16).

### Where the app stays as it is

An older rule said one thing and the app does another. None of these older rules is in [DECISIONS.md](DECISIONS.md) as a decision of Marc's. On 2026-12-24 Claude chose to keep the app as it is.
**This is not a decision of Marc's, and he can change each one.**

| | The older rule | The app, which holds |
|---|---|---|
| 1 | No dialog for an error: a line in the window instead | Some errors are a dialog: a part that cannot be turned on, recovery copies that cannot be deleted, safe mode |
| 2 | ⌘N makes a new note | ⌘N makes a plain text document, ⇧⌘N a Markdown note |
| 3 | ⌘[ and ⌘] move a heading a level up or down | They move an item of a list; a heading has no such command |
| 4 | The toolbar also has Cut, Copy, Paste, Find, Link, Heading, more lists, Export, the two views and the palette | Eight buttons, listed above |
| 5 | "Command Palette…" | "Find a Command…" |
| 6 | Light and dark are chosen in the View menu | In Settings |
| 7 | An empty panel says what to do next: "No headings yet. Start a line with # to make one.", "Nothing yet. Errors and messages appear here." | "No headings", "Nothing to report". Only the Notes panel says what to do |
| 8 | An error with something to do is a bar with one sentence, Details and one action | Messages have no Details and no action. There is a bar for unsaved work of which no copy can be made |

Dropped without a question, because they belong to the old core: the colour tokens and measures of `rackmac/ui`, its own icon set, the side bar's dark bench, Scratch Pad, Templates and the Extensions menu.
