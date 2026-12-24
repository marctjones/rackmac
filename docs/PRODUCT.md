# Rackmac: what it is and who it is for

_Owner's direction of 2026-09-25, with the audience widened on 2026-12-20 and architecture made the first priority
([DECISIONS.md](DECISIONS.md), "Carried over"). This supersedes earlier product framing in `DESIGN.md` §1 and §10 where they
differ. The architecture is [ARCHITECTURE.md](ARCHITECTURE.md); the plan is the GitHub milestones; the interface's product decisions are "The interface" below, and the parts that
draw it are the services of [SERVICES.md](SERVICES.md)._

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

## What comes first

The owner's order of 2026-12-24 ([DECISIONS.md](DECISIONS.md), entry 25; the steps are in [REDESIGN.md](REDESIGN.md) §11):

1. **The MVP: a notes editor that can be changed while it runs.** Markdown notes in tabs with a folder panel, Find, undo, saving and recovery, a picker for every command, one's own commands, and
   built-in parts that can be replaced. No Word files, tables or Library yet.
2. **A simple Word editor**, early after it.
3. **The other file formats, the most common first:** Excel, pictures and PowerPoint, and PDF once Rally has its sandbox (entry 26).
4. **The fuller Word editor**, with pages.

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

**Sharing with a Word user.** File > Export > Word… writes a `.docx` (with the organization's template if one is set) and
reveals it; Export > PDF… writes a PDF directly from the formatted view (no extra software); ⌘P prints, and the
system's print dialog can save a PDF too. A `.docx` that comes back opens as a Word document, is corrected in place and is
saved as Word (from the simple Word editor on); it can also be imported as a Markdown note. Pasting a few paragraphs from Word keeps their bold and bullets; Copy as Rich Text puts formatted
text into an Outlook reply. Rackmac reads and writes these formats itself (owner, 2026-12-20). The old core still uses pandoc
for some of it, until #613.

**Reviewing a script.** Opening `rename_exhibits.py` switches the document area to monospace with line numbers and
coloring; the Format group gives way to Run (Racket) or Run in Terminal (Python); "Review (read-only)" locks the
text, and "Add Note About This Line" starts a note that links back to the line.

## Principles

- **The file is the truth.** Every document is a plain file a colleague can open elsewhere; rendering is styles
  over the same characters, and a test proves the file round-trips byte for byte.
- **An office app, not an editor for programmers.** Proportional text, page width, Office shortcuts
  (⌘B, ⌘I, ⌘K, ⌥⌘1–3, ⇧⌘L, ⌘,), menus called File, Edit, Format, View. Code looks like code only when the
  document is code.
- **Nothing named after Emacs** in the default product; the flexibility stays underneath and returns as an
  opt-in preset later.
- **Markdown with Org's good ideas.** Notes are `.md` files; outline, folding, checkboxes and states, tags, dates
  and links are layered on syntax other tools also understand. No `.org` files.
- **Modern layout and color, drawn by Rackmac.** Controls are drawn with `racket/draw` through Rally (owner,
  2026-12-13), from one token module, light and dark; no `racket/gui` (owner, 2026-12-21).
- **Calm and safe.** Status messages and an information bar instead of modal errors; autosave and recovery; a
  banner when a file changes on disk.
- **Formats are Rackmac's own work.** Every file format is read and written in Racket, and other programs are references for tests only
  (owner, 2026-12-20). PDF is the exception: PDFium draws it.
- **Read well first, then edit what office work needs** (owner, 2026-12-24, [DECISIONS.md](DECISIONS.md), entry 25). For Word, Excel, PDF and PowerPoint, a file first opens and
  looks very good, though not perfect. Then come the edits that ordinary office professionals make. Matching the other program is not a goal.
  Advanced editing is left out on purpose, because it makes the program harder to use. What Rackmac cannot show or edit stays in the file, and it says so.
- **Fully cross-platform.** Rackmac is an improved Emacs used as a platform for building office-worker apps, and it
  runs on macOS, Windows and Linux as equal targets (owner, 2026-12-19). A feature is done when it works on all three.
  A system service (spelling, the clipboard's rich types, key storage, the Trash, a native view) sits behind one
  interface with an implementation, or a working fallback, on each system. Because most of the audience works on
  Windows, a feature that works only on the Mac does not meet this audience's needs ([DECISIONS.md](DECISIONS.md), "Carried over").
- **Pre-release forever.** Releases are `v0.x`; each phase ends in a tag with a one-line meaning.

## What it is not

- **Not a replacement for all of Word, Excel, PowerPoint or Acrobat.** A simple Word editor comes early, and a fuller one with pages, headers and footers
  after the other common formats (DECISIONS.md, entries 19 and 25). Never: mail merge, macros, text boxes, WordArt, complex columns. What the other
  formats get and leave out is proposed in [FORMATS.md](FORMATS.md).
- **Comments and tracked changes stay in their own formats** (decided 2026-10-18, DESIGN.md §1 item 8). Rackmac
  never writes a comment or tracked change into a Markdown note. In formats that carry them natively (.docx,
  Docling) it shows them faithfully and, where editing is enabled, writes them only as that format's own
  attributed revisions and comments.
- **Not an IDE by default; the IDE is an extension** (owner, 2026-12-20). The default product has coloring, a gutter,
  read-only review, compare and a Run for Racket scripts, and nothing more for programmers. Developer Tools is an
  extension, off by default, that makes Rackmac the IDE for writing Rackmac extensions and Racket scripts (Racket-aware
  editing, Explain for everything, a console, reload, tests, tracing). An office worker working with Markdown and Word
  documents never loads it or sees it, and it costs no start-up time when off. Plan:
  [Rackmac plan: a home for extension developers](https://claude.ai/artifact/GJ4i2SBNDCK9AXTo2HtmyL).
- **Not integrated with Outlook, SharePoint or Microsoft 365 through APIs.** Synced folders, the clipboard,
  and opening, importing and exporting files are the whole integration. No Graph, no sign-in, no mail filing. (A PDF viewer is planned: FORMATS.md.)
  Those ideas stay recorded in `DESIGN.md` §10 and in the icebox.
- **Not a cloud service.** No account, no telemetry, no server. Files live where the person put them.
- **Not an Emacs.** Not in names, keys or habits, until someone turns the preset on.

## How the programming power stays available without being in the way

Everything visible is built on the same registries an extension uses: commands with titles, help, icons,
shortcuts and applicability rules; toolbar, context-menu and status-bar items; Languages with their own keys and
settings; hooks; settings with contracts. The Format group, the Library sidebar and the Export items are ordinary
registrations, which is how they appear for notes and disappear for code.

For the person who wants more, the path is graded. **Settings…** (⌘,) is a generated dialog of every setting; its
"Edit as code" button opens `init.rkt`, a Racket file in the `rackmac` module language with a commented template.
A command defined there appears in the palette and can take a shortcut; a hook can run a script after every save.
Extensions are files in an `ext/` folder, each unloadable and reloadable without duplicates, each failing on its own
and reporting in plain language with a Details button. Racket scripts run with ⌘↩ in code documents and only there;
the Scratch Pad lives under Tools, not on the start screen. The command palette (⇧⌘P) lists every command by its
plain name, so power is one search away and never in the way of writing a note.

## The interface

_Moved here from `UI-DESIGN.md` on 2026-12-21, when [SERVICES.md](SERVICES.md) replaced its shell parts (#875).
These are the product decisions about what a person sees and presses. How they are drawn (Rally, the services) and
what was built on `racket/gui` before are not repeated; git history keeps `UI-DESIGN.md`. Shortcuts use the Mac's
keys: ⌘ is Ctrl and ⌥ is Alt on Windows and Linux._

### Look

- **The Skeptical Engineering theme.** Documents sit on `paper` (warm off-white); the Library sidebar is the
  `bench`, a step below the paper in Light and the dark bench in Dark. One accent, always `moss`; `ochre` marks
  caution (find matches, warnings), `rust` errors. Structure comes from 1 px rules and type, not from glass,
  shadows or layering. Modern macOS and Windows 11 by layout, not by effects.
- **Type.** IBM Plex Serif for notes, IBM Plex Mono for code, paths and the Markdown source view, IBM Plex Sans for
  chrome text; installed faces as the fallback. Whether to bundle the Plex fonts is open (#330).
- **Where brand and audience pull apart, the audience wins**: prose is serif at a readable size, labels are plain
  nouns, and mono appears only where it carries information (code, paths, dates, shortcuts).
- **Light and dark for the whole app.** View ▸ Editor Theme (System, Light, Dark) sets every surface (owner,
  2026-10-20). A `.docx` page stays white with black text in every appearance unless the setting "Dark Word pages in
  Dark Mode" is on; printing and Export as PDF always use the light palette. Text contrast is at least 4.5:1, by test,
  in both appearances.

### The window

Top to bottom: the title bar, the menu bar, one toolbar row, then the Library sidebar beside the document tabs, an
information bar only when a message is pending, the find row only while finding, the document area, and the status
bar (the message on the left, clickable segments on the right). The tab strip is the same flat strip with a "+" on
every system (decided 2026-09-25).

### Two views of a Markdown document

Every Markdown document has a **Formatted** view (a word-processor page: proportional font, centred measure, sized
headings, markup hidden, always) and a **Markdown Source** view (plain, every character visible, mono). Both edit the
same file, which never changes shape.

- Formatted is the default for `.md`; the setting `markdown-default-view` changes it. A document above the large-file
  threshold opens in Source, with a message.
- One command toggles them, reached from View ▸ Show Markdown Source, the Format group's last button, a status
  segment beside the Language, and ⌥⌘U (Chrome's and Safari's View Source key).
- The choice is remembered per document across sessions.
- In Formatted, editing follows a word processor: the caret never stops inside hidden markup, Backspace never
  deletes half a delimiter, Enter continues lists and quotes. The formatting commands are the same in both views.
- Copy in Formatted puts the words on the clipboard, not the markup; pasting back into a note while the clipboard
  still holds Rackmac's own copy brings the formatting along. Text pasted from another app appears exactly as pasted
  (owner, 2026-12-18).

### The toolbar

- One row of icon buttons, at most three groups: file, edit, and the document's own (Format for notes, Run for
  Racket), with buttons that do not fit folded into More (decided 2026-09-25; HIG "aim for a maximum of three").
- **The toolbar follows the tab** (owner, 2026-10-20), by the same rule as the menus: a group that belongs to another
  kind of document is absent; a read-only tab drops the buttons that change the document (Undo, Redo, Cut, Paste,
  formatting, Accept, Reject); what could apply but does not right now is dimmed.

| Tab | Buttons |
|---|---|
| Start screen | New Note, Open (the owner's rule; the palette is still ⇧⌘P) |
| Markdown note | file, edit; Bold … Checklist, Export, Formatted/Source; palette |
| Plain text | file, edit; palette |
| Code | file, edit; Run (Racket); palette |
| Settings, shortcuts and toolbar files | file, edit; no Run; palette |
| Docling page | file, edit; Bold, Italic, Underline, Link, Paragraph Type, lists, Reading/Structure, Page/JSON; palette |
| `.docx` | file, edit; Previous, Next, Accept, Reject, Markup, Show Comments; palette |
| Any read-only tab | no Undo, Redo, Cut, Paste or formatting buttons |

The note's Format group is `New Open Save | Undo Redo Cut Copy Paste Find | B I Link H▾ • 1. ☑ Export▾
Source/Formatted | palette`. Whether to drop Cut, Copy and Paste (as Pages and Notes do), Save (under autosave) or the
Source toggle is the owner's call and still open.

### Shortcuts

Every binding is a ⌘ combination with a letter, digit or symbol; no Option+letter and no key the OS reserves
(`tests/shortcuts-test.rkt`). Office, Pages, Notes and Chrome conventions only; nothing named after Emacs.

| Command | macOS | Precedent |
|---|---|---|
| Bold / Italic | ⌘B / ⌘I | Word, Pages, Outlook, Google Docs |
| Inline Code | ⇧⌘C | Slack, Teams |
| Insert Link… | ⌘K | Word, Outlook, Pages, Google Docs |
| Heading 1 / 2 / 3 | ⌥⌘1 / 2 / 3 | Word for Mac |
| Body Text | ⌥⌘0 | completes the Word pattern |
| Bulleted List / Numbered List | ⇧⌘8 / ⇧⌘7 | Google Docs |
| Checklist | ⇧⌘L | Apple Notes |
| Mark Done (toggle a checkbox; cycle a heading's state) | ⇧⌘U | Apple Notes |
| Quote | ⇧⌘9 | next to the list keys |
| Show Markdown Source / Show Formatted | ⌥⌘U | Chrome and Safari View Source |
| Follow link | ⌘-click | Word, Outlook |
| Show Library | ⌥⌘S | Apple Notes (Show Folders) |
| New Note | ⌘N | Notes, Word, Pages |
| Quick Open | ⇧⌘O | |
| Search Library | ⇧⌘F | Xcode, VS Code |
| Today | ⌃⌘T | ⇧⌘T is Reopen Closed Tab |
| Collapse / Expand Section | ⌥⌘[ / ⌥⌘] | ⌥⌘− / ⌥⌘= are reserved by macOS Accessibility Zoom |
| Promote / Demote heading | ⌘[ / ⌘] | Outdent / Indent Lines |
| Move Section Up / Down (caret on a heading) | ⌥↑ / ⌥↓ | Move Line |
| Paste as Plain Text | ⇧⌥⌘V | Chrome, Word for Mac, Pages |
| Settings… | ⌘, | every macOS app |
| Print… | ⌘P | |
| Command Palette | ⇧⌘P | |
| Run Selection / Run Document | ⌘↩ / ⇧⌘↩, in code documents only | |

Export and Import have no keys; they are under File ▸ Export and File ▸ Import….

### Menus

Three rules, from Apple's menu-bar guidance:

1. **Disable, do not hide; hide only what belongs to another kind of document.** File, Edit, View, Tools and Help
   are on the bar for every tab, the start screen included; an item that does not apply is dimmed. A menu or a group
   of a menu that belongs to one kind of document (Format for notes and Docling pages, Paragraph for Docling pages, a
   `.docx`'s Track Changes) is hidden in every other kind. The same condition dims the toolbar button and the
   context-menu item, ranks the command lower in the palette, and makes its key do nothing (no stray character is
   typed).
2. **Standard order, standard names.** File: New…, Open…, Open Recent, Import; Close Tab, Reopen Closed Tab, Save,
   Save As…, Save All, Export…, Reload from Disk, Print…; tabs; Settings…; Quit. Edit: Undo, Redo; clipboard and
   Select; Find; Spelling; Insert Date; Sort, Wrap, Trim, Swap, Change Case; the code editor's line commands last,
   dimmed in notes. View: Zoom; Show Toolbar, Show Library, Show Markdown Source, Word Wrap (checked items, not
   "Toggle"); Editor Theme, Full Screen; Activity Log; Command Palette…, Set Language…. Tools (between View and Help):
   Run, Scratch Pad, Templates, New Code File…, Extensions ▸, Recording, Word Count. Help: What Does This Key Do?,
   Keyboard Shortcuts, Explain a Command…, About Rackmac, Start Screen.
3. **An ellipsis means a dialog follows**, and only then.

`tests/menu-kinds-test.rkt` holds which items are lit in each kind of tab. Still to do: a Window menu (#67), and
Settings… and About in the macOS App menu.

### The start screen

When nothing is open: the title, one line ("Notes in plain Markdown files, in folders you choose."), three actions
(New Note, Add Folder…, Open…), Recent (only while the Library sidebar is hidden, so the list never shows twice) and a
Get Started link to a real note with checkboxes. On the paper, like a document; fully keyboard-reachable with a
visible focus that changes shape, not only colour. No Scratch Pad on it; a setting opens the last note instead.

### Code documents

Mono, no wrap, no centring, the current line highlighted, syntax colouring, a line-number gutter. Run and ⌘↩ appear
only in code that runs in the app; Python gets Run in Terminal, never an embedded terminal. Review (read-only) locks
the text and shows a badge; Add Note About This Line starts a note linking back to the line. The line tools (Toggle
Comment, Duplicate Line, Delete Line and the rest) are lit in code and dimmed in notes; Move Line, Sort Lines and
Change Case stay available in notes.

### Feedback and the rest of the UX

- **Non-modal.** A status message for information, the information bar for warnings and errors that need an action
  (one sentence, Details, one action, dismiss); no modal error dialogs and no floating toasts. The only modal dialogs
  are Save, Open and confirmations, which name the file and offer Cancel.
- **Discoverable three ways.** Every command shows its menu path, its button or palette entry, and its shortcut.
- **Designed empty states**, each with a next step: "Nothing yet. Errors and messages appear here." (Activity),
  "Files you open appear here." (Recent), "No headings yet. Start a line with # to make one." (Outline), "Nothing
  links here yet. Type [[ in another note to link to this one." (Backlinks).
- **Select, then act.** Bold and Italic act on the selection or the word at the caret; Cut and Copy are dimmed with
  no selection.
- **Platform manners.** Dialog button order, modifier glyphs, context-menu gestures, undo and find-next keys and
  zoom gestures follow each system (Windows: Ctrl+Y redo, F3 find next, the default button first; macOS: ⇧⌘Z, ⌘G,
  Cancel before Save; GNOME as macOS for button order).
- **Code is shown as code only when the document is code**; the gutter is for code documents only (decided
  2026-09-25).
