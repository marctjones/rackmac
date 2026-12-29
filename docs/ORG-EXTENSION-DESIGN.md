# An extension for Org files: design and spike

Status: the spike was done on 2026-12-25 ([DECISIONS.md](DECISIONS.md), entry 32; [#1016](https://github.com/marctjones/rackmac/issues/1016)). All five questions were answered yes, with the limits under "What the spike found". Since then the extension was built out: what it does now is in [its README](../extensions/org/README.md).

## In short

- **Recommendation:** write Org support in Racket, as a separate extension, from Org's published syntax and manual. Use Emacs only as a reference in tests.
- **"Full" has one real limit.** Org is partly a file format and partly Emacs Lisp. Every file can be opened, shown and kept exactly, and every
  feature that does not need Emacs Lisp can be built. Lisp inside a file is shown and kept, and does not run.
- **The spike answers five questions,** the riskiest first: does our reading of a file agree with Emacs, is it fast enough, do edits touch only what they
  should, can an outside extension do it, and can a code block run safely.
- **The parser looks feasible.** The larger risks are the number of features and what an extension cannot yet do in Rackmac.
- **Five choices are Marc's.** They are at the end.

## What it stands beside

Rackmac's own notes and tasks stay Markdown ([OUTLINE-FORMAT.md](OUTLINE-FORMAT.md)). Without the extension, Rackmac behaves as it does today.

Two rules in [PRODUCT.md](PRODUCT.md) bear on this:

- It said "No `.org` files" until 2026-12-25. It now says that Rackmac's own notes are never `.org` files, and that a separate extension may open those.
- "Every file format is read and written in Racket, and other programs are references for tests only." This settles the question of Emacs as the engine.

The features that were cut from the Markdown notes (tangling, code sessions, encrypted sections, macros) are in scope here.

## What "full" means

Sizes are relative: S is a small change, M a feature, L a project of its own, XL several. They are estimates, not measurements.

### Reading and writing the text

- **Reading the whole syntax** (L, high risk). Headings, lists, tables, blocks, drawers, links, timestamps, footnotes, citations, LaTeX fragments.
- **Showing and folding it** (M, medium risk). Looks, folds, hidden link targets, indentation.
- **Editing structure** (M, medium risk). Move, promote and demote headings; lists; checkboxes; table editing and realigning.
- **Links** (M, medium risk). To files, headings, ids and web pages; abbreviations; search inside the target.
- **LaTeX preview and images** (M, medium risk). LaTeX is a separate program.

### Tasks and time

- **States, priorities, tags, properties** (M, low risk). Includes inheritance and logging of changes.
- **Dates and repeats** (M, medium risk). Scheduled, deadline, the three repeat styles, habits.
- **Clocking and clock tables** (M, medium risk).
- **Agenda** (XL, high risk). Many files, search language, custom views, bulk edits. It needs an index and most of the missing extension abilities.
- **Capture, refile, archive, attachments** (L, medium risk). These change files that may not be open.
- **Column view** (M, medium risk).

### Calculating, running and publishing

- **Table formulas** (L, high risk). Org's usual formula language is Emacs Calc, a whole algebra system. A useful part of it is realistic, all of it is not.
- **Code blocks** (XL, high risk). Running, results, sessions, variables, noweb references, tangling and detangling, dozens of languages.
- **Export** (XL, medium risk). HTML, LaTeX and PDF, Beamer, Word (through Rackmac's own writer), ODT, Markdown, plain text, iCalendar, Texinfo.
- **Publishing a site** (M, low risk after export).
- **Citations** (L, medium risk). Reading them is S; formatting them needs CSL styles.
- **Encrypted sections** (M, high risk). Through the `gpg` program.

As a measure of the whole: nvim-orgmode, which covers part of this list, has about 740 KB of Lua. Rackmac's Markdown library is about 7,600 lines of Racket.

### What depends on Emacs Lisp itself

- Table formulas written as Lisp, and Calc functions beyond the part we build.
- Timestamps and agenda lines that are Lisp expressions (`<%%(…)>`).
- Agenda skip functions and custom agenda commands that call Lisp.
- Lisp code blocks, and header arguments whose values are Lisp.
- Capture templates with `%(…)`, link abbreviations with `%(…)`, and `(eval …)` macros.
- Export filters and hooks, and publishing projects defined in Lisp.
- Everything in a person's `init.el`, and every third-party package (org-roam and the like).

The extension shows these, keeps every byte, and says plainly that it did not run them. Common uses get a named substitute, such as a setting for an agenda
view. A Lisp interpreter of our own is not proposed: these pieces call Emacs's own functions, so an interpreter would need much of Emacs behind it.

**Settings outside the file.** What a file means can depend on the reader's Emacs: task words, link types and inline tasks can be set there. The extension uses
Org's defaults and what the file itself says (`#+TODO`, `#+LINK`), plus settings of its own that match a person's Emacs setup. That last part departs from
the Markdown rule that no setting changes what a file means. Org leaves no other way.

## Three ways to do it

**1. Native Racket (recommended).** Works on every computer, needs no Emacs, fits the rule on formats and can stay MIT. It costs the most work.

**2. Drive an installed Emacs in the background.** Closest to complete, Lisp included. But each person needs Emacs, the text would live in two programs at
once, opening a file would involve a program that can run code, and it breaks the rule on formats. An extension's programs also run once and end, so a
lasting conversation with Emacs is not possible today.

**3. A mix.** Native for everything, with "Run this in my Emacs" as an optional command for Lisp blocks. It can be added later, off by default, and is never
needed to read or save.

Start with 1 and leave room for 3.

**Existing parsers** are references for ideas. None can serve as the base:

- laundry is in Racket and MIT, last changed in 2022. Its README names gaps and speed trouble, and it needs a parser generator that an extension cannot load.
- orgize (Rust, MIT) and pullorg (Rust, Apache-2.0) are the closest designs. pullorg compares itself with trees made by Emacs, as proposed here.
- uniorg (TypeScript) is GPL-3.0 and says it draws heavily on Org's own parser.

## Keeping the file exactly

**The text is the document.** Rackmac's text kind holds the file's own characters. The extension works out the structure as ranges over that text and never
writes the structure back. A part of the file nobody edited cannot change, because nothing rewrites it.

A trial agrees: text with Windows line ends, mixed line ends, no final newline, a byte order mark and control characters came back the same. That was the
text store alone. Saving a real `.org` file through the app was not tried. A file that is not valid UTF-8 takes the shell's existing path: it is converted
and written back in its own encoding, or refused.

So the risk is in **commands**. Emacs realigns tables and tags as a side effect. Our rule: a command changes the lines it is about and nothing else, and
realigning is limited to the table being edited.

**What to test against:**

- **Our own example files,** written for the purpose, with Emacs's parse of each stored beside it. The tests then run without Emacs.
- **Large real files,** such as Org's manual, kept outside the repository and compared with Emacs on one computer.
- **Positions, not rewritten text.** Emacs's parser gives where each piece starts and ends. Those numbers are what we compare.
- **One stated version.** Each stored parse records the versions of Org and Emacs that made it. The spike aims at Org 9.8, whichever version Emacs brings.
- **Org's own test files:** not in the repository, as proposed. They come under the GPL's terms as far as they are protected. The repository already holds
  the CommonMark examples as test data under their own licence, so holding Org's the same way is possible, and is part of choice 2 below. The `.org` test
  files of laundry are MIT and could serve, once it is checked where they came from.
- **pandoc** as a second opinion. It normalises and gives no such positions, so it cannot replace Emacs.

## Opening a file runs nothing

Org has had security holes here. In CVE-2024-39331 a link abbreviation in a file could run a shell command. The rule is therefore wider than code blocks.

**Opening, folding, searching, indexing, showing the agenda and exporting never run anything and never fetch anything.** That covers:

- code blocks and inline code, also during export, where Org itself may run them
- table formulas in Lisp, Lisp timestamps, `(eval …)` macros and `%(…)`
- `shell:` and `elisp:` links, which are never followed
- file-local variables, including `eval`
- `#+INCLUDE` and `#+SETUPFILE`: a file only from a folder that was granted, a web address never
- LaTeX previews at startup

**Running is a separate act.** The person presses Run on a block. The first run asks. The answer is tied to the block's exact content and kept outside the
file, so a changed block asks again. This is the rule of [#770](https://github.com/marctjones/rackmac/issues/770), and both kinds of notes should share it.

This protects against a file. It does not make an approved program harmless: a block that Marc runs can do whatever Marc can.

## Can an outside extension do it

Partly. A trial extension that used only the public API could register its own reading of a file, looks with a fold, and regions. Registering is all it
showed: nothing was seen in a window. Looks and folds need the access `(view elements)`. Until Rackmac can hold a view to its own place in the window ([#940](https://github.com/marctjones/rackmac/issues/940)), [ELEMENTS.md](ELEMENTS.md)
keeps that access for Rackmac's own parts and Marc's code. So this works for an extension of Marc's now, and not yet for one from someone else.
Making a mode, an argument type and a new kind of extension point was refused.

**What is missing, by what it blocks:**

For opening and editing:

- An extension from someone else may not have looks and folds before #940 is done.
- An extension cannot add a mode or its own argument types.
- Folding has no command, no state for each view, and Find does not open a fold ([#963](https://github.com/marctjones/rackmac/issues/963)).
- Code inside a block has no colours by language (#963).
- I found no way to ask which folder a document is in. Includes, attachments, archives and tangling need it.

For links, capture and the agenda:

*Built since (2026-12-28), for every extension, as `text-tasks` ([ELEMENTS.md](ELEMENTS.md), "Tasks"): Rackmac reads and writes the files in the person's folders of notes, with what is open and not saved, looks again when one
changes, and shows the tasks in Today. So an agenda needs no grant for a folder, no index and no notice of changes. Links to files of an extension's kind open in Rackmac, and `rackmac/days` has the local date and time. Capture
adds to such a file when it is chosen in Settings. Move Heading To moves a heading between such files (`text-sections`), and Rackmac's reminders tell of what has a time in one, so an extension needs no timer and no notification.
The list as it was:*

- Nothing opens a file at a place. A link to a `.org` file is shown in Finder.
- An extension cannot see which files are open, so it could change a file on disk that has unsaved edits in a tab.
- A folder the person picks is not remembered, and an extension has no data folder for an index ([#908](https://github.com/marctjones/rackmac/issues/908)).
- Nothing tells an extension that a file changed.
- Today takes tasks only from Markdown notes.
- There is no local date or time zone, no timer and no notification.

For code blocks:

- Each program is a fixed path in the extension's manifest, so it cannot follow where Python is on each computer.
- A program runs once and ends. Sessions need one that stays.

For structure:

- An extension cannot bring a Racket library, and its files sit in one folder. Rackmac's own formats are a library with a thin part on top.
- Others cannot extend the extension with a language, an exporter or a link type.
- There is no test helper for extensions ([#685](https://github.com/marctjones/rackmac/issues/685)).

**What the Markdown side could share:** repeats and task states, words for dates and the date picker, the code-block permission, table formulas (the
engine, since Org's formula syntax differs), reminders, calendar files and the views in Today. None of the notes' own modules is on the list of
libraries that an extension can load. The spike copies nothing and changes none of those files. It notes what it would have used.

## Licences

This section reports what the notices say and what others have concluded. The judgement is Marc's.

**What each thing is under:**

- **Org's code:** GPL, version 3 or later.
- **Org's tests:** `test-org-element.el` is GPL version 3 or later, copyright Nicolas Goaziou. The example files beside the tests carry no notice of their own.
- **The manual:** GNU Free Documentation License 1.3 or later, copyright Free Software Foundation, no invariant sections, with front-cover and back-cover texts.
- **The syntax description on Worg:** GFDL 1.3 or later for the text. **Its code examples are GPL version 3 or later.**
- **Rackmac:** MIT.

**What bears on it:**

- The FSF's view is that translating a program into another language makes a modified version, under the original's licence.
- The FSF's view is that a program's output is generally not covered by the program's licence. Emacs's parse of a file we wrote would then be ours to keep.
- In *SAS Institute v World Programming* (C-406/10, paragraphs 39, 45 and 46) the EU's Court of Justice held that a program's functionality, its programming
  language and its data file formats are not a form of expression of that program under Directive 91/250. It left open that a language or a format may be
  protected as a work in its own right.
- In the United States, 17 U.S.C. § 102(b) excludes ideas, procedures, systems and methods of operation. I did not research cases.

**How to stay clear:**

- Work from the syntax description, the manual and what Emacs does with our own files.
- Nobody who builds this, Claude included, opens Org's `.el` files or their tests. For this study only their licence headers and line counts were read.
- Copy no text or examples from the manual or Worg into the repository. Write our own examples.
- Check where another parser's code came from before using any of it. An MIT label does not settle that.
- The list of about 400 named characters (`\alpha` and so on) needs a ruling. The names and characters are facts, but the selection is Org's.

This is a working rule and not a strict clean room: a language model may have seen Org's source in training. Marc should weigh that too.

**The alternative** is a separate extension under the GPL, which could port Org's code and use its tests. It would save work on the parser, though little on the
interface. The FSF believes that a program and a plug-in form one combined program when they are linked dynamically, call each other and share data, which is how
extensions work here. MIT is compatible with the GPL, so this is possible. On that view Rackmac's own files would stay MIT, and the two shipped together would be under GPL terms.

## What the spike found

The code is on the branch [`claude/project-thread-znn4uh`](https://github.com/marctjones/rackmac/tree/claude/project-thread-znn4uh/org-spike), in `org-spike/`, and is not in `develop`.
It is about 1,360 lines: 969 for the parser, 165 for the four commands and 224 for the extension. Everything ran without a window on the screen, on one Mac.

| Question | Answer |
|---|---|
| 1. Does our reading agree with Emacs? | Yes, but the syntax description alone was not enough |
| 2. Is it fast enough while typing? | Yes in files with headings. Without headings a key costs more in a larger file, though still less than in Markdown |
| 3. Do edits touch only what they should? | Yes |
| 4. Can an outside extension do it? | Yes, with the additions listed below |
| 5. Can a code block run safely? | Yes, for blocks of `sh` |

**1. Agreement.** The reference was Emacs 31.1 with Org 9.8.7. All 61 of our files agree on every heading, element and object, and so do 14 real ones, Org's manual among them.
Of 10,000 fresh random and damaged files, 9,977 agree.

- **The first version, written from the description alone, agreed on 43 of the 61.** The other 18 needed asking Emacs what it makes of small texts of our own. No code of Org's was read. The rules we learned that way are in the branch's `org-spike/README.md`.
- The plan said that differences which the public documents do not explain would reopen the choice of licence. I read this as not reopening it: every one could be settled by watching Emacs, which the licence rules below allow. Marc has the last word.
- What still differs was seen only in the random and damaged files. Most often it is a `#+call:` line whose brackets close on the next line, a malformed date, a table's `#+TBLFM` line outside its list item, or a text of nothing but spaces.
- The list of named characters (`\alpha` and the like) is not in the repository. The full comparison used a list that Emacs wrote on this Mac. The extension goes by the names of the HTML standard instead; the few that only Org has show as they are typed.

**2. Speed.** Milliseconds, on a Mac that was also doing other work. The Markdown column is `rackmac-markdown/tests/bench.rkt`, run right after.

| | Org, with headings | Org, no headings | Markdown |
|---|---|---|---|
| Read 150 KB | 12 | 14 | 9 |
| Read 300 KB | 25 | 26 | 21 |
| A key at 150 KB, middle of 200 | 0.02 | 0.15 | not measured |
| A key at 300 KB, middle of 200 | 0.02 | 0.26 | 0.5 (mean) |

- An edit in the first lines under a heading reads that heading's own text again. In a file without headings that is the whole file. The slowest of the 200 keys, 34 ms at 300 KB, is probably this.
- After random edits, one after another, in 5,061 files, what was re-read was always the same as a full reading.
- In the extension, the looks and the outline are made anew after each pause in typing: about 7 to 17 ms at 300 KB in the background, and it grows with the file. A real one should renew only the headings that changed.

**3. Edits.** The four commands were tried in 5,061 files, at up to 60 headings and 40 cells of each and at every checkbox. For states, headings and cells, nothing outside the intended lines changed, and reversing any change gave the
file back. In Rackmac itself, on our 61 files, one Undo and a save gave back the same bytes. Windows line ends stayed as they were.

Compared with Emacs on up to 800 random and damaged files:

- *Moving a heading:* 848 of 873 the same. In the other 25 Emacs only adds a line end at the end of the file.
- *Ticking a box:* in all 1,043 cases that could be compared line by line, every line we changed is one that Emacs changed too. The whole text was the same in 690 of 1,053. In 336 only counts differ, mostly because
  Emacs also updates counts in the text around the list. In 17 it also indents the list anew, which we do not want. In 10, only one of the two acts.

**4. As an extension.** It loads as any outside part does and uses nothing of the kernel's. It opens `.org` files, and has the four commands, an outline, links, folding, and a panel with the open tasks of one folder.
In Rackmac's window without a screen, a fold hid exactly the lines under its heading, moved with it, and was not written to the file.

What was missing, besides the list under "Can an outside extension do it":

- **A place to keep folds.** The trial keeps them as properties of the text. So two views of a file fold together, and after a fold, typing and Undo the file says it is unsaved until it is saved ([#963](https://github.com/marctjones/rackmac/issues/963)).
- **Putting the caret somewhere** can be done, which I first missed: a part with the grant `(call (command select-range))` runs that command. So the caret follows a heading that is moved.
- **A question that Rackmac itself asks.** The answer before a block runs is an argument of a command, asked with a fixed sentence. It cannot show the code, and each extension has to get the asking right by itself.
- **Telling the person why nothing happened** can be done too: a command that ends with `error` shows its words.
- **Commands that are not for the person.** Work that ends in the background comes back through a command, and I found no way to keep that one out of the list of commands.
- **Names that clash.** `require` has no `prefix-in` or `only-in`, so a module that defines a name of `rackmac/text` has to rename it.

**5. Running.** Run asks first, runs the code, and writes the result under the block, in Emacs's form for short results. A changed block asks again, also when a recording is played on it. The answer is kept in memory, so it asks again after a restart.
Three hostile files, with code in blocks, links, macros, dates, formulas, includes and local variables, were opened, searched with Search Open Tabs, listed, folded and saved, and each of their links was looked up. No program ran, nothing
connected to the address they name, and nothing was handed to the system. A block whose own line has settings that change what runs (`:var`, `:dir`, `:noweb`, `:eval`) is refused. Such settings elsewhere
in the file are ignored, so a real version has to read them too.

**Sizes, corrected.** Only what the spike touched; the others stand as estimated.

- *Reading the whole syntax:* from L with high risk to S with low risk. What is left is the named characters, inline tasks and the differences above.
- *Editing structure:* still M, now low risk. Promoting, demoting, lists and table rows remain.
- *Showing and folding:* still M. The risk is in the missing abilities, not in Org.
- *Code blocks:* still XL. One language without variables or sessions is S. Finding each language's program and showing the code in the question need additions first.

**Extension or library?** Recommended: a pure extension. Nothing needed the kernel's internals, and the parser is one file that knows nothing of Rackmac, so it can become a library later without being rewritten.

**On this Mac:** Homebrew installed Emacs 31.1 without a window system, and upgraded ca-certificates, libunistring, p11-kit, gnutls and tree-sitter with it. Marc's "yes" to the question about the licence was read as yes to MIT.

**Not tested:** anything in a real window, Windows and Linux, and files from a person's own Org folder.

## The spike

It builds one small extension that opens real `.org` files, on its own branch. It is thrown away or rebuilt afterwards, and does not go into `develop`.

### 1. Does our reading agree with Emacs?

- **Build:** the parser for the whole syntax description, with positions, and about 60 example files of our own with Emacs's parse stored.
- **Succeeds if** all our files agree on every heading, element and object, and each difference on the large real files is explained and fixable.
- **Fails if** differences keep coming that the public documents do not explain. Then native support would rest on guesswork, and the choice of licence reopens.

### 2. Is it fast enough while typing?

- **Build:** re-reading only what an edit touched.
- **Compare with** Rackmac's Markdown parser on files of the same size. It measured about 20 ms for 150 KB and 46 ms for 300 KB, and about 10 ms for a
  keystroke in the larger one.
- **Succeeds if** a keystroke costs about the same as in a Markdown note. **Fails if** it grows with the size of the file.
- A rough scan of lines, far less than a parser, took about 69 ms for 1,000 KB in the extension language on a busy computer. Take that as a lower bound.

### 3. Do edits touch only what they should?

- **Build:** four commands: change a task's state, move a heading with its contents, tick a checkbox with its count, edit a table cell.
- **Succeeds if** every byte outside the intended lines is the same, on all files, and one Undo restores the file exactly.

### 4. Can an outside extension do it?

- **Build:** all of the above with the public API only, plus folding and a list of tasks from one folder.
- **Succeeds if** what is missing is a list of additions to the API, each useful to other extensions too.
- **Fails if** it needs the kernel's internals. Then Org becomes a library with a thin part, as Rackmac's other formats are.
- The parser is kept free of anything from Rackmac, so it can move into a library without being rewritten.

### 5. Can a code block run safely?

- **Build:** Run for one language, with the question before the first run and the result written under the block.
- **Succeeds if** a set of hostile files runs and fetches nothing when opened, searched, listed or folded, and a changed block asks again.

### Left out

The full agenda, clocking, capture, every exporter, sessions, tangling, citations, LaTeX, column view, formulas and encryption. They are large but follow from
the five answers.

### Order and stopping

Question 1 comes first, and the spike stops there if it fails. Questions 2 and 3 need the parser. Questions 4 and 5 can follow in either order. It ends with a
short report: the five answers, the list of API additions, and a corrected size for each feature group.

## If it succeeds

1. **Read and edit:** the full syntax, folding, structure, links, tables, tasks and dates.
2. **The API additions** that the agenda needs, made in Rackmac for all extensions.
3. **Agenda, capture, refile, archive and clocking.**
4. **Export:** HTML and Word first, then LaTeX and PDF, then the rest.
5. **Code blocks:** more languages, tangling, noweb, then sessions.
6. **The long tail:** formulas, citations, column view, publishing, encryption, and "Run this in my Emacs".

Each stage is useful by itself.

## Choices that are Marc's

Marc said yes to 1, 2 and 3 on 2026-12-25. 4 went with 3. For 5 the spike recommends a pure extension. Still open: the ruling on the list of named characters, in 2, and whether to build the first stage.

1. **Does Rackmac get `.org` support at all?** Recommended: yes, as an extension, with PRODUCT.md changed to say that Rackmac's own notes are never `.org` files.
2. **MIT from the public documents, or a separate GPL extension?** Recommended: MIT, with the rules above, a ruling on the list of named characters,
   and Org's own test files left out of the repository.
3. **May Emacs be installed on the Mac as the test reference?** It was not there when this was written. Recommended: yes. Without it, question 1 has no sound answer.
4. **May the spike run its tests?** `CLAUDE.md` allows tests only on Marc's word, and the spike is mostly tests. Recommended: yes, for the spike, without a window.
5. **If the pure extension falls short, a library with a thin part, or a wider API?** Recommended: decide after question 4, with its list in hand.

## Sources

Read on 2026-12-25.

- Org: [syntax description](https://orgmode.org/worg/org-syntax.html), [manual](https://orgmode.org/manual/),
  [announcement of 9.8](https://lists.gnu.org/archive/html/emacs-orgmode/2026-02/msg00262.html). The manual was read in its source form, by outline and in the parts used here.
- Security: [CVE-2024-39331](https://security-tracker.debian.org/tracker/CVE-2024-39331), fixed in Emacs 29.4 and Org 9.7.5.
- Licences: the notices in Org's repository, in the manual's section "Copying" and at the foot of the Worg page.
- [GPL FAQ](https://www.gnu.org/licenses/gpl-faq.html), entries TranslateCode, GPLOutput, GPLPlugins and MereAggregation. gnu.org did not answer, so it was read on
  [a university's mirror](https://www.southampton.ac.uk/~qs2g22/mirror/www.gnu.org/licenses/gpl-faq.html), which may be older.
- [C-406/10](https://eur-lex.europa.eu/legal-content/EN/TXT/HTML/?uri=CELEX:62010CJ0406), on EUR-Lex; only the paragraphs named were read.
  [17 U.S.C. § 102](https://www.law.cornell.edu/uscode/text/17/102).
- Parsers: [laundry](https://github.com/tgbugs/laundry), [orgize](https://github.com/PoiScript/orgize), [pullorg](https://github.com/svaiter/pullorg),
  [uniorg](https://github.com/rasendubi/uniorg), [nvim-orgmode](https://github.com/nvim-orgmode/orgmode). Descriptions and READMEs were read, not run.
- Markdown timings: the notes in `rackmac-markdown/tests/bench.rkt`.
