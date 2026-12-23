# Freedom to modify, and text everywhere

_Design of 2026-12-23, on paper: nothing here is built or measured. Marc asked for more freedom to modify Rackmac without weakening its security, and
whether all text can still be reached as text. **Everything here is a proposal** unless it names an entry of [DECISIONS.md](DECISIONS.md). "Today" means
what the specifications say on `3bb2fea`; where the code was read, it says so. It adds to [TRUST.md](TRUST.md), [KERNEL.md](KERNEL.md) and
[PRESENTATIONS.md](PRESENTATIONS.md), which stand until this is agreed._

## 1. Is the difference from Emacs design or implementation?

**Mostly design.** Both let you look anything up by name, change it while it runs and ask what it does. They differ in what they are made of:

| | Emacs | Rackmac | Kind of difference |
|---|---|---|---|
| What a thing on screen is | Characters, with properties a package may add | A value with a type, which can always be shown as text | Design |
| How things change | Any code changes any state | One recorded step, a transaction, which can be undone and seen | Design |
| What can be redefined | Every Lisp function and variable, with one global name | What has a name in the registry; code inside a module cannot | Design. Section 3 opens it |
| What code may do | Everything, whoever wrote it | Everything for code you approved, little for code you downloaded | Design |
| Slow work | Mostly blocks typing | Apart from typing | Both: it is designed in, and Racket's threads make it possible |
| Drawing, Word files, tables | Text display with images | Rally | Implementation |

Emacs could get a better drawing layer without ceasing to be Emacs. It could hardly get the design rows, because its packages rely on the old ones.

## 2. What an Emacs user can change, and what Rackmac allows

"Your code" is a file you approved, or code you select and run (TRUST.md §6, §8). It has full power, as in Emacs.

| In Emacs | In Rackmac today | Gap? |
|---|---|---|
| Write a command, bind a key, change a menu | Yes, any code | |
| Redefine a command | Yes: yours wins over the built-in one | |
| Advise a function (`advice-add`) | A wrap, on anything registered. In the code only commands apply their wraps | **Gap A** |
| Redefine any function inside a package, live | No. A function inside a module is fixed when it is compiled | **Gap B** |
| Set any variable of a package | Only what is a setting | **Gap B** |
| Evaluate code in the running editor and keep playing | Yes, Run Selection and a console, with full access. What was made so has no home and no list | **Gap C** |
| Look inside a running package | Explain says what is registered, and not what is inside a module | **Gap B** |
| Replace a part, such as completion | Yes for services. RALLY-REVIEW.md proposed that some parts start as plain functions, which cannot be replaced | **Gap A** |
| Change the window itself | Panels, tabs, bars. Not the arrangement around them | **Gap D** |
| Build a package on another package | No: an extension never requires another (KERNEL.md §12.4) | **Gap E** |
| Watch or change every edit | Yes: filters and listeners on every transaction | |
| Do all that with a downloaded package, unasked | No, on purpose | Not opened. Section 4 |

## 3. Opening it: four ways to change a thing, from safe to deep

| | Way | What it is for | Survives an update? |
|---|---|---|---|
| 1 | **Add** an entry: a command, a key, a panel, a look | Most changes | Yes, stable interface |
| 2 | **Replace or wrap a named function** (A) | A joint that a feature offers | Yes, it has a contract |
| 3 | **Patch a definition inside a module** (B) | A helper that does the wrong thing and offers no joint | Perhaps not. It is checked, and you are told |
| 4 | **Customize a Copy** (#840) | Changing a feature a lot | Your copy stays; you are told that the original moved on |

**A. Named functions.** A registry kind `function`: a name, a contract, a procedure. It is looked up when it is called, so your own definition wins, and a
wrap goes round it, as for commands. It has no versions, no state to hand over and no slot: much less than a service.

```racket
(define-open-function (note-file-name [title string?]) string?
  #:doc "The file name a new note gets."
  ...)
```

- Built-in features use it at their joints: how a name is made, how rows are sorted, what a page of settings holds, how Explain writes its page. #842's count
  shows which joints extensions need first.
- It is what the parts of RALLY-REVIEW.md §2 become that are not services yet: settings pages, Explain, recording, and *when* to save. So
  they can be replaced from the first day. The write itself stays with the kernel.
- Wraps have to work on every entry that holds a procedure, as KERNEL.md §6.5 says. In the code only `private/command.rkt` applies them.
- Not on the path of a key press unless measured there.

**B. Patches.** "Change This Definition…", offered beside Show Definition on Rackmac's own source, puts the definition in a file of yours:

```racket
#lang rackmac/patch
(patch rackmac/ext/tables/csv
  (define (quote-cell s) ...))     ; stands in for the definition of that name
```

- It is your code: approved by content hash, listed, shown in Explain ("changed by your patch, tables-fix.rkt line 3"), and gone when you turn it off.
- A patch records the hash of the definition it replaces. After an update that changed it, the patch is not applied, and you are shown both.
- How: the module is compiled from its source with your definition in place, and it and what requires it are loaded again. Rally does this for a
  program being written (its `private/live-loader.rkt`). **To be tried first:** whether that works for a feature with open documents, and how long
  it takes. If not live, it applies when the feature is loaded again, or at the next start.
- The console can enter a module in the same way, to read its variables and call its functions.
- It covers built-in features, the services' defaults and the shell. It does not cover the kernel (section 4).

**C. Live changes have a home.** What Run Selection registers belongs to an owner "Changes made live". A list shows them, with **Keep** (puts the code in a file
of yours) and **Undo All**. In Emacs such changes work until the restart and nobody can say what they were.

**D. The window.** What stands round the documents becomes entries too: `window-part`, with a place (above, below, left, right) and a view. Tabs, bars
and status are the built-in ones. So your code can take one away, move it or add one.

**E. Building on others.** A manifest may name another extension's **interface**: its registry kinds and named functions, by its identity and a version. Calls
go through the registry, so each side runs as itself with its own limits, and nothing is lent. Code that only computes can be a **library
unit** in the restricted language: it holds no capability, and its hash is part of the hash of whoever uses it.

## 4. What stays closed, and why

| Closed | To whom | Why |
|---|---|---|
| Replacing, wrapping or shadowing what others registered; patches | Downloaded code that you have not trusted | A wrap on Save or on a key sees and decides what you do. That is the reason of entry 9 for services, and it holds for commands. Adding stays free. You can trust the extension, and then it may |
| Approving code | All code | An approval that code can give protects nobody. No entry, wrap or patch reaches the prompt or the trust store |
| Stop, safe mode, the shipped Explain, the safe write of a file | Entries, services, patches | They are how you get back from a mistake in your own code |
| The kernel's own modules | Patches | It holds the live state, and the approval check itself. You may read it, and build your own Rackmac from the source |
| The folders never granted (TRUST.md §9.5) | Downloaded code that you have not trusted | As decided |

**What this does not promise.** Code you approved can do whatever you can, so it could get round these by force, for example through a
foreign call. TRUST.md says so already. The list above says what Rackmac offers no way to do, so that it cannot happen by accident or unseen.

**What in security gets stricter.** By the code, a confined extension is refused only a service and a service's slot. It may register a wrap on any
command, or a command of the same name with a narrower scope, which then wins over the built-in one. The first row above closes that (#936). It should be
closed before `function` entries exist, since they would open more to it.

**What in security stays the same.** Patches add no new power: your approved code can already do anything. They add a proper way, which is listed and
can be undone.

## 5. Is everything still text?

**Yes by rule:** every value must be able to show itself as text (`present-text`), and Copy and Find work on that. Four of the
answers below are not good enough yet.

| Surface | Shown as text | Edited as text | The object at the same place |
|---|---|---|---|
| Plain text, code | It is text | Directly | The document, a range; links and the like where a kind marks them |
| Markdown note | Its source | Directly. Tables in the grid, or as source in Source view | Tasks, links, headings |
| Word document | Yes, but what the text says about tables, pictures and deletions is **not specified** (gap 1) | The words directly, since the text is the document (entry 20). The formatting: no | **Not specified** (gap 2) |
| Table in a note or Word file | As above | In the cells | Cell, row, table: **not specified** (gap 2) |
| CSV | It is text | Directly, or in the grid | Cell, row |
| Workbook | A sheet as lines with tabs | **No reader planned** (gap 4) | Cell, row |
| Panels, lists, the picker | One line for each row | **Only if the value has a home, and by the rules a panel's has none** (gap 3) | The row's value |
| Settings, shortcuts | Yes | Yes | The setting |
| Explain, Activity, results of a command | Yes | No: nothing owns them. Open as Document gives a copy | The values in them |
| Menus, bars, dialogs | The words, for a screen reader; not as one text (gap 5) | No | The command |
| Pictures, PDF | A description; a PDF's own text | No | The picture, the page |
| Passwords, the approval prompt | Never a password. The prompt can be read, and only you can answer it | No | None |

In the new shell, panels have Copy, Select All and Find. Open as Document, Edit as Text and View as Text are specified and not built (#894), and the test
that holds every surface to the rule is not written (#844).

## 6. Closing the gaps

**1. What the text of a Word document says.** Commands work on the document's characters, which include breaks of cells and a stand-in for a picture. What you
copy, find or open as text is made from them:

- a paragraph is a line; a row is a line with tabs between its cells; the number of a clause stands before it, as it does on screen;
- a picture or an object is its description in brackets; a footnote's text stands at the end;
- words that Track Changes marked as deleted are left out, and inserted ones are in: the text as it would be if accepted. Find looks there too, and
  has a choice to include deleted words;
- each piece knows the place it came from, so a hit in Find or a click in the text leads back.

A Markdown note's text is its source, also when a table in it is shown as a grid. In code today `present-text` of a text gives its characters, so both kinds
need their own.

A read-only view that also shows formatting, comments and marks as codes in the text, as WordPerfect's Reveal Codes did, can be added with no change to
this. For contracts it would be worth having.

**2. The text and the object at one place.** Two additions to the subject that a command gets:

- A kind of document answers **what is at this place**: a list from the inside out, such as link, cell, row, table, section, document. An extension can add
  to it for any kind, by an entry.
- `subject` keeps `focus`, the innermost, and gets `around`, the others. An argument taken from the subject looks outwards until a type fits. So with the caret on a
  link in a cell, Open Link gets the link and Sort Table gets the table, and both can ask for the characters selected.

A command of a downloaded extension gets only the arguments it declared, never `around` as a whole, or it would be handed the document each time. The same holds
for the workspace in its context, which is #919.

**3. One text view for everything, alive.** Today View as Text and Open as Document give a plain copy: the rows' values are lost. Proposed: `present-spans`
beside `present-text`, which gives the text with the range of each part. The kernel makes it for every value with parts, so nobody has to write it.
With it:

- **View as Text** turns a panel, a table or a result into a text view where you move, search and select as in any text, which follows the original, and
  where the line at the caret *is* the row: its menu, its commands and Return work. This is what makes an Emacs buffer good, and it keeps the object.
- **Edit as Text** (applied when you say so, as decided) works where a value has a **home**. A panel's value has no home by PRESENTATIONS.md §5.2, though
  §7.5 promises renaming files by editing their list. So a panel's entry may name one: a function from the old and the new value to
  transactions, or to a command to run, such as Rename. A change on disk is shown before it is done, because undoing it is another rename.
- A home is code of the panel's owner, with its owner's capabilities: a downloaded extension's home can rename only where it was given the folder.

**4. A workbook sheet** gets a reader for its text with tabs, with formulas as typed. Formats, widths and merged cells are kept by place, and a text whose
rows no longer match says so and changes nothing.

**5. The whole window as text.** "Show Window as Text" gives all that is on screen, in order, with menus and bars, from what Rally tells a screen reader.
It is read-only, leaves out passwords and the approval prompt, and is for the person and for trusted code. To a downloaded extension it would be reading
everything.

## 7. What this costs, and the order

Nothing starts before Rally 0.10 is out (entry 19). The steps are those of RALLY-REVIEW.md §6.

| | With step | |
|---|---|---|
| Refuse wraps and shadowing by confined code (#936) | 1 | Small, in `register!` |
| Wraps on every entry; the `function` kind | 2 | Small. Built-ins use it as they are ported |
| `around`, `present-spans`, View as Text on panels | 3 | With the picker and Find, which read the same things |
| Trial: patching a running feature | 4 | A study. It decides between live and at the next load |
| `window-part`, homes for panels, Edit as Text | 5 | With Tables |
| The text of a Word document, and what is at a place in it | 6 | Part of the Word kind |
| Customize a Copy, patches, the list of live changes | After the API review (#896) | They need the loader for your own code |
| Extensions that build on others, library units | 11 | With Trust |

## 8. What Marc decides

| | Question | Proposed |
|---|---|---|
| 1 | May your own approved code change definitions inside Rackmac's features, knowing that an update can break it? | Yes, all but the kernel |
| 2 | Must a downloaded extension be trusted before it may change or wrap a command that it did not make? | Yes. Without it, it can only add |

The rest follows from these or is how to build it. Marc can overrule any of it.
