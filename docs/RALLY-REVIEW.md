# Rackmac's design, reviewed against Rally

_Design review of 2026-12-23, on paper: nothing here is built, run or measured. **Everything here is a proposal** except what is
marked "Marc" or names an entry of [DECISIONS.md](DECISIONS.md). Read: rackmac `332d6f6`, and Rally 0.9, its 0.10 (merged into its `develop` at
`8c543ea`, not yet released) and its plans for 0.11. Rackmac still has Rally pinned at `bfe2f96`, before 0.9. Rich text, Word and tables in notes
are in [RICH-TEXT-DESIGN.md](RICH-TEXT-DESIGN.md); this page is the rest._

## 1. In short

- **The seven concepts stand.** None goes and none is added. Two change in substance: Presentation gets smaller, because Rally now does much of
  it, and Time gets a rule for when the window may stop waiting.
- **Rackmac should not become a UI framework.** Rally draws; Rackmac says what there is. What Rackmac owns is documents, commands, the registry, undo,
  trust, and the file formats.
- **Two parts of the specifications are better dropped than built**: a drawing interface for things inside text, and saving as a replaceable service. _(FREEDOM-AND-TEXT.md (git history) §5.2 now proposes otherwise.)_
  The grid view of TABULAR-MODE-DESIGN.md, a native Mac control, gives way to Rally's grid.
- **One danger found on the way:** unloading an extension while its background work runs may freeze Rackmac (#935).
- **First after 0.10:** the typing path, then the picker, then Tables, then the light word processor. Marc chose to put Word ahead of the Library (entry 20).

## 2. Extensible like Emacs, without a heavy framework

Emacs can be changed everywhere because everything is a command or a value that can be looked up by name, not because of its widgets. So:

1. **An extension adds entries, not screens.** Commands, keys, menu items, status segments, panels, settings, looks of a text, kinds of document. Each is a
   value in the registry with a scope, and each goes when its extension does. The new shell already works this way.
2. **A screen is a function of the workspace.** Trusted code that needs more returns a Rally element from a function. There is no Rackmac
   base class, component type, lifecycle or styling layer, and none is to be added.
3. **A replaceable service has to earn it.** A slot costs a contract, versions, state that survives a swap, and tests (SERVICES.md §9).
   Rule proposed: write each part as one plain function of its entries first, and make it a service when a second provider is really
   wanted. The picker, keys and asker clearly qualify, as Emacs shows. Menus, toolbar, status and panels are services already and stay.
   Settings pages, Explain and recording start as functions. FREEDOM-AND-TEXT.md (git history) §5.2 proposes that such functions have a name in the
   registry, so that a person's own code can replace or wrap them from the first day.
4. **What is missing in Rally is asked of Rally**, and not built beside it here.

## 3. What to take from Rally

"Now" is in 0.9 or 0.10.

| Rackmac needs | Take from Rally | When | What Rackmac still does |
|---|---|---|---|
| Grid for Tables (#895, #735) | `grid-view` with `grid-source`: moving columns, heading menus and a line for a new row | Now | The cells' values, formulas, reading and writing files |
| Merged cells, cell styles, tall rows | rally #105 | 0.11 | What they mean in a workbook |
| Tables in text | rally #363 | 0.11 | Word and Markdown forms |
| Long lists and trees (Library, #898) | `list-view`, `tree-view` with sources | Now | The index and what a row means |
| Save, unsaved work, recovery, questions about files | `document-set`; `#:on-saved` in 0.10 | Now, in use | Which kind a file is, its bytes, how long copies stay |
| Settings pages (#893) | `record-form`, `property-list`, `shortcut-recorder` | Now | Scope, search, the settings file |
| Messages | `info-bar`, `notice-area` | Now, partly in use | What is worth saying, and the Activity list |
| Console, running code (#684) | rally-kit's `console` | Now | What runs, as whom, with which limits |
| Peek at a row | `quick-peek`, which gets the value a row presents | Now | A view for each type of value |
| Checkbox, chip or picture inside text | `replace-range`, `virtual-text` with `inline-view` or `inline-image` | Now | Which words mean what |
| Spelling (#788), library search (#707), watching folders and trash (#800), paths (#811), limits for a worker | `rally/platform` | Now | The dictionary of a document, the Library's rules |
| Printing notes, simple PDF (#777) | `paginate` and Rally's print dialog | Now | What is printed |
| Real pages: headers, footers, footnotes | Rally's paged view | No release yet | Sections, fields, numbering |
| Copy with formatting (#776) | The html and rtf forms of the clipboard | Now | Word's and Markdown's own forms |
| Panels of confined extensions (#911) | `place-view`, `description-view`; `editor/data` and `grid/data` (rally #407) | Now; 0.11 | Who may show one, and what the events may do |
| Reload an extension while working on it | `rally-reload!`, made for a program that offers this itself | Now, not tried here | Unloading its entries. The two have to be fitted together: Rally redefines a module in place, and the kernel unloads an owner and loads it again |
| Tests of windows (#930) | `rally/test` | Now | |

**Where Rally's part does not fit whole:**

- **The palette.** rally-kit's `command-palette` lists actions: a title, an icon and a key. That is right for commands. It has no second column of
  notes, no rows that arrive while a source is read, no steps from one question to the next, and no commands on the row that is
  highlighted. Rackmac's picker (#841) needs those, so it is Rackmac's own, made of Rally's `popup`, `text-field` with `#:suggestions` and `list-view`,
  as the kit's is. It is about as much code as the kit's, and no new kind of control.
- **The history list and slider** read Rally's own history, which the kernel does not use. See section 4, Transaction.
- **Scripts from outside** (rally's `door`). It does what a person could do in a window, so a program that comes through it acts as the
  person. That is more than any confined extension has. If Rackmac opens one, it is off until the person turns it on, no extension can turn
  it on (as in #849), and it starts as read-only. The file with its key belongs to the private data of TRUST.md.

## 4. The seven concepts

### Value: two additions

- A kind of document says how it is **written** (`#:encode`) as well as read. What a document holds and what its file holds are no longer the same thing.
- A document may have **parts**: a .docx document's body, headers and notes. One value, one history.

A **CSV file** needs a word too. Marc decided that a CSV grid is a view over the tab's text (2026-12-13), and #895 says that the table is a value kind.
These can both hold in one way: the text is the document, the grid shows it, and an edit in a cell is an edit of the text. It is the same answer as for
Word, and keeps the file's own quoting and line ends. A **workbook** (`.xlsx`, `.ods`) is a kind of its own, because its file is no text. #895 should be read
so.

### Transaction: sound, with three repairs

- A text change *holds* a Rally document change, so formatting, inverse and rebase are written once (RICH-TEXT-DESIGN.md §1b; repairs #933).
- A filter may refuse an Undo or a Redo and never rewrite one.
- **Undo (entry 17, Marc).** It says to choose what Rackmac takes from Rally's undo once Rally has a stable release. Rally now has no such release
  planned, so as written the choice never comes. Proposed: the condition becomes "when Rackmac wants a list of past changes to pick from".
  Until then the kernel's own history, 108 lines, does what is needed. When it comes, taking Rally's history is the likely answer: it knows nothing
  about what a change is, and the history list and slider come with it. #928 and #929 stay parked.

### Presentation: smaller

Rally's `semantics` carry the value a thing presents, and lists, grids and Quick Peek hand it on. So PRESENTATIONS.md keeps what is
Rackmac's own: `gen:presentable`, presentation types, addresses, and commands on what is on screen. Two parts change:

- **Drop `define-inline-presentation` with its `#:size` and `#:draw`** (§9.2). An entry says which range presents which value and what stands there: words,
  a picture, or a Rally element. Rally lays it out, draws it and tells the screen reader. What a click does stays as specified. Only trusted code
  may give an element. A confined extension gives words or a picture, or a description, which Rackmac makes into an element with `description-view`.
- **An extension that is not trusted describes its panel as data**, as decided. The list of what it can describe is Rally's and grows there: an editor and a
  grid in 0.11. Rackmac adds no kinds of its own.

An editor in such a panel raises three questions that Rally leaves to Rackmac, and that are Marc's to settle. Proposed: any extension may show one, since it holds only what
the extension put there and what is typed into it. It is not a document: no file, no recovery copy, and its Undo is the panel's. Rackmac keeps
Stop, the palette, and moving between panes; every other key goes to the panel.

### Command: unchanged

One rule, which the shell already follows: Rally's `action` is what a command looks like on screen, made from the command and the context, and never
declared by an extension. 0.10 can copy an action with a part changed, which the toolbar can use.

### Registry and scope: unchanged

It is what makes Rackmac extensible and Rally has nothing like it. The person has the last word on every slot of a service, through a setting, as specified.

### Layers of trust: unchanged in kind

_(Step 2 is a process of its own since DECISIONS.md, entry 21, so what `place-view` takes from a place has to come from a process.)_
`place-view` gives step 2 (#911) its drawing, so its risk is now in what messages may do and no longer in how to show them. The two known
gaps, #918 and #919, matter more than new parts. The rule about the door above is the one addition.

**Unloading may freeze the editor (#935).** Rally found that Racket 9.3 can stop for good when the custodian of a parallel thread is shut down while
the thread runs (rally #396), and changed how it ends such work. The kernel still does it: tasks and derived values run on parallel threads under
their owner's custodian, and unloading the owner shuts that down. Read in the code, not reproduced. It comes before any port.

### Time: when the window may stop waiting

**Built on 2026-12-25** as proposed below, with a wait of one frame (`rackmac-shell/typing.rkt`, `waiting.rkt`; `studies/redesign/results/typing-2026-12-25.txt`).

Before that the window waited for the kernel at each key (#932). That keeps one copy of the text, and is exact, but a slow command holds the window still, and Stop
with it. Showing each key at once and correcting later has its own cost: with Track Changes on, a deleted word would vanish and come back
struck through.

Proposed: **wait, but not for long.** The window waits for the kernel's answer up to a few milliseconds, which is nearly always enough, and shows what
the kernel says. Past that it shows the edit as typed, goes on, and carries the edits not yet answered over whatever the kernel commits meanwhile.
Ordinary typing stays exact, and Stop can always be reached. Rally's `#:change` (rally #391) was the missing part and is in the pinned version.

The kernel's typing gate is for a note of 100 KB. Marc's length, 200 pages, is about six times that, with formatting. So the gate needs a second case: a
document of that size with properties on every paragraph. Whatever goes through the whole text at each key has to go; #933 is the one known
to be there.

## 5. What to change in the specifications

To be done with the work they belong to, not before it is agreed.

| Where | What it says | Proposed |
|---|---|---|
| ARCHITECTURE §2.1 | .docx documents and tables are kinds of their own | They still are. The value of the .docx kind is a text with properties, its parts and its package; a CSV's is its text |
| ARCHITECTURE §2.6 | Settings pages, recovery, Explain and recording are among the replaceable services | Recovery is not one. The others become services when a second provider is wanted |
| ARCHITECTURE §5 | What Rally "supplies", as wishes | It has all of them. Say what is used, and point to Rally's manual |
| PRESENTATIONS §9.2 | Drawing inside text | As in section 4 |
| SERVICES §7.8, 7.10, 7.11 | Settings pages, Explain and recording are services | Functions first |
| SERVICES §7.9 | Save and recovery are a replaceable service | Not a service. Rally's `document-set` does it, and losing work is no place for a swap. `restorer` entries stay. _(FREEDOM-AND-TEXT.md (git history) §5.2 now proposes otherwise.)_ |
| KERNEL §3.3, 3.7, 4.1, 4.6, 10.1, 10.2 | Kinds, text change, filters, the loop, the gate | As in section 4 |
| PRODUCT, "The interface" | Controls are drawn with `racket/draw` | Rally draws them, with Skia |
| PRODUCT, "Not a Word replacement" | No page layout | Until the fuller editor (entry 19) |
| PRODUCT, export | Conversion uses pandoc when installed | Every format in Racket (Marc, 2026-12-20) |
| #731, #732, #733 | One flowing-text model owns every open document | Rewritten, now that the text is the document (entry 20) |

## 6. Order of work, once 0.10 is released

_The order after the core is now REDESIGN.md §11 (DECISIONS.md, entry 25)._

The milestones stay as they are (entry 7). What changes is the order inside Core 2 and 3. Each step can be used and judged. Tests run only when Marc
asks for them.

| | Step | Milestone |
|---|---|---|
| 1 | **Move the pin to 0.10**, and use what is new: saying a file was saved, unsaved marks on tabs, copied actions. Repair unloading (#935) | Core 2 |
| 2 | **The typing path:** formatting through the pane, an inverse that costs what the edit touched (#933), waiting with a limit (#932). Then `#:encode` for kinds of document | Core 2 |
| 3 | **The picker, with the asker on it** (#841), then Find in documents and panels. The picker was to be the first service (entry 1), and the new shell has none yet | Core 2 |
| 4 | **Two studies without a window:** .docx files to text and back, and the map between a note's source and its text. They show whether the plan for rich text holds while it is cheap to change | Before #900 |
| 5 | **Tables** (#895): CSV on Rally's grid, then the review of the interface for extensions (#896) | Core 3 |
| 6 | **The light word processor, without tables** (#900) | Core 3 |
| 7 | **The Library** (#898) and what is left of Base (#897). With Tables and Find done, the old core can then be deleted (#907) | Core 3 |
| 8 | **When 0.11 is out:** tables in .docx documents and notes, then tracked changes and comments | After #900 |
| 9 | **The other ports** (#899, #901 to #905), several at a time | Core 3 |
| 10 | **For contracts and policies**, as in RICH-TEXT-DESIGN.md §7 | After step 8 |
| 11 | **Trust**, with #918 and #919 first. Rackmac takes no extensions from strangers before it | Core 4 |

**What this reorders (Marc, 2026-12-23, entry 20).** The cut waits for Base, Find, the Library and Tables (DEVELOPMENT.md), and Word is one port among several. Here
the light word processor comes before the Library, because memos are what office workers write, so the cut comes later by as long as that takes.
Changing places of steps 6 and 7 would have cleared out the old core sooner and shown Word later.

Steps 1 to 3 cannot be put off: every port would be built on them twice.

## 7. What Marc decides

Questions 1 and 2 are decided (entry 20). For the others, the answer proposed is what the work goes by until Marc says otherwise.

| | Question | Proposed | When it is needed |
|---|---|---|---|
| 1 | Is the text the real document while a .docx file is open? | **Decided: yes** | Done |
| 2 | Does the light word processor come before the Library, and so before the old core is deleted? | **Decided: yes** | Done |
| 3 | PRODUCT.md's new words for tables in notes (RICH-TEXT-DESIGN.md §4) | As written there | Before step 8 |
| 4 | Is saving and recovery a replaceable service, as ARCHITECTURE.md says? | Was no. After Marc's principle of 2026-12-23: when and where to save, yes, with the shipped recovery copies beside it (FREEDOM-AND-TEXT.md §5.2) | Before the pages are changed |
| 5 | Do settings pages, Explain and recording wait to be services until a second provider is wanted? | Yes | Before they are built |
| 6 | An editor in the panel of a confined extension: who may show one, is it a document, which keys does Rackmac keep? | Anyone; no; Stop, the palette and moving between panes | Before Core 4 |
| 7 | May scripts from outside reach Rackmac through Rally's door? | Only once the person turns it on, and read-only at first | Before it is offered |
| 8 | What does entry 17 (undo) wait for, now that Rally plans no stable release? | Until a list of past changes is wanted | Not urgent |

The rest is how to build what is already decided. It is proposed too, and Marc can overrule any of it.

## 8. For the Rally project

Besides the six points in RICH-TEXT-DESIGN.md §6. Reported to the coordinator, not filed.

1. Rackmac makes its own picker (section 3). If other programs want notes beside a row, rows that arrive late or actions on the highlighted
   row, `command-palette` is where they would look for them.
2. For `editor/data` (rally #407): the program needs to keep some keys for itself before the editor in a panel sees them.
3. Rackmac would open the door read-only at first, and wants a person to see that it is open. `#:act? #f` covers the first.
