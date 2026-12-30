# Rackmac from scratch: parts, grants, compartments and one text

_**Adopted by Marc on 2026-12-24** ([DECISIONS.md](DECISIONS.md), entry 22), as written on 2026-12-23 and revised on 2026-12-24. It was asked for as a rethink "from scratch", with no backward compatibility and no part of the current design protected. Section 11 says what of this has since been built. The other documents are brought into line as each step is built; until then, where they differ from this page, this page holds._

_Revised on 2026-12-24 on Marc's word: **documents and undo are parts, outside the core** (section 3.12), and **what goes into the core for speed is
decided by measuring while building** (section 3.6). The first version kept both in the kernel and rejected the other way; section 3.12 says what answers
that objection, and what exactly still cannot leave._

_Written again on 2026-12-26. The design is: the kernel holds documents, names, and Stop. A part’s code runs as that part, with the grants it was given. A part reads a document and draws its look through those grants. The shell is the window. A feature’s kind, look, and commands live in the part that owns them. A copy of the part carries that code. Where a later paragraph on this page still says the kernel knows nothing of a document, that paragraph is the older design and no longer holds. Whether an edited span applies when it is left is still open._

_Checked on 2026-12-23 against Rally's code, by reading: the release 0.9, 0.10 as merged into its `develop`, and the branch that has begun 0.11. Section 14
has what was found. It corrected this page where a paragraph is marked "(corrected, section 14)". Section 15 lists the parts of Rally that Rackmac should not use, and the
issues filed in Rally for what would change that (rally #411 to #417)._

_Checked again on 2026-12-29, by reading, against Rally 0.40. Views under an owner (rally #411), ending a view's own code (rally #412) and the sandbox (rally #414) are
released. Sections 3.5, 3.9, 10, 11, 12, 14 and 15 say so now, and section 10 says which work is Rally's and which is Rackmac's._

_How it was made, said plainly. The design was to be worked out from the goals before the current documents were read. It was sketched that way, but
nothing was written down before they were read, so that order cannot be shown. Each choice in section 3 is therefore argued from a goal, with what was
rejected, and section 6 says where it lands on today's design and why. Read for it: Rally's `docs/DESIGN.md` on its `develop`, rally #363, #406 and #407,
Rally's manual page on processes and the Racket 9.3 reference installed on this Mac. Of Rackmac's documents, read whole: ARCHITECTURE, DECISIONS,
FREEDOM-AND-TEXT, RICH-TEXT-DESIGN and RALLY-REVIEW. Read in part: TRUST (§2, §3, §9 to §13), KERNEL (§9, §10), PRESENTATIONS (§3, §5, §7, §8.1) and PRODUCT
(up to "The interface"). By their headings only: SERVICES and DATA-IDIOMS. Of the code, only the list and size of the files._

## 1. In short

- **The idea stays.** Everything is an immutable value that can be shown as text, and changes only through one recorded step. A design from the goals
  arrives there again (section 6).
- **The layers of trust go.** In their place are three things: a **part** (a piece of code with a list of what it may do), a **grant** (one item of that list,
  as a value), and a **compartment** (what the part runs in, which keeps it to its list). **A compartment, in plain words:** each part runs in its own, and from inside it
  the part reaches only what it was given and can break nothing outside. An operating system does it by giving each program its own memory. Rackmac has
  three kinds, from light to strong: inside Racket, where a part is written in a restricted language that can name only the modules and values it was
  handed, and has its own memory limit and a deadline on every call; a Racket place, which has its own memory; and a separate sandboxed process (3.5).
  The word was "wall" until 2026-12-24 (DECISIONS.md, entry 23). "Sandbox" would promise more than the kind inside Racket can keep. There is one kind of part. The picker we ship, a file of Marc's and a stranger's
  extension come in by the same loader.
- **The kernel holds documents, names, and Stop.** It also holds grants, parts, the loop, safe mode, and its own file. The shell is the window.
- **A part’s code runs as that part**, with the grants it was given. The kernel does not run a part’s procedure. A part reads a document and draws its look through those grants.
- **A feature’s kind, look, and commands live in the part that owns them.** A copy of the part carries that code.
- **Parts meet through names and plain values.** That is what lets a part be replaced, loaded again while it runs, or moved into a stronger compartment
  without changing its code. A feature’s own code stays in the part that owns it.
- **One text, with the objects in it.** Every surface gives its text with the range of each object, so text is always there and the object is always behind it.
- **It is honest about two openings in the compartment inside Racket:** ordinary Racket code with foreign calls, and code that runs on the window's thread. Each is
  a named grant with a plain sentence in the prompt, not a layer. The second is wider than first written: in Rally any element can reach the whole
  window (section 14).
- **Rally 0.11 is enough for most of the plan.** Later it needs three things: a way to end a view that is stuck, the sandbox for a child process, and pages
  for the second part of the fuller word processor. Section 11 says when to take which release.

## 2. What the goals force

| Goal (Marc's words, shortened) | What follows |
|---|---|
| A modern Emacs, in Racket, for office workers | Everything a person does is a named command; anything can be looked up, explained and changed while it runs; none of that shows until asked for |
| Safe without giving up power, as in the Hurd: everything outside the core can be replaced | The kernel holds documents, names, and Stop. A feature’s kind, look, and commands live in the part that owns them, the shipped ones too. A part's power is what it was given, not who wrote it |
| As much freedom to modify as the safety allows | The limit on a part is its list, and the person can make the list as long as they like. Only what the person recovers with is closed |
| Text of everything, as simply as in Emacs, and the objects too | One contract for every surface: its text, and the object at each place in it |
| A light word processor first and a fuller one with pages later, real tables in notes, quick typing at 200 pages with tables of 500 rows | One text model with properties and tables (Rally's), and no code of a part between a key and the screen that is not needed there |
| No heavy framework; formats in Racket; no racket/gui | Rally draws. Rackmac holds documents, names, changes, parts and formats |

The finish line ([DECISIONS.md](DECISIONS.md), entry 37) is a better Emacs for design and for writing a part. What follows from writing this in Racket is a compromise of Racket: immutable values, a module language, contracts, and a kernel that is read and changed by building Rackmac again. What follows from safety is a compromise of safety: a grant, a compartment, and one question before a new part runs. A shipped feature whose kind, look, or commands still live outside the part that owns them is unfinished work. It is not a compromise Racket requires.

## 3. The design

### 3.1 Eight concepts

| | Concept | What it is | In Racket |
|---|---|---|---|
| 1 | **Value** | What Rackmac holds or shows: a note, a table, a setting, the window's layout. Immutable | Structs with contracts, persistent collections, Rally's rope |
| 2 | **Change** | The only way a value becomes another: a described step, applied by a pure function. The kernel holds the documents. Undo is kept for the person | `gen:change` and the history of `rally-text`, which need no window |
| 3 | **Name** | Everything that can be replaced has a name, looked up when it is used, with a scope and the part that gave it | One immutable hash in one box |
| 4 | **Part** | A unit of code: a manifest, modules, and a life the kernel can end | A module registry, a custodian and a namespace of its own |
| 5 | **Grant** | One thing a part may do, as a value it is handed. No value, no access | An opaque `#:authentic` struct only the kernel makes |
| 6 | **Presentation** | A value shown somewhere, with its text and the way back to the value | `gen:presentable`; spans |
| 7 | **Command** | A named function with typed arguments. Anything on screen of the right type is an argument | A contracted procedure that returns changes |
| 8 | **Time** | Typing never waits, and Stop always works | Threads, parallel threads, places, `sync` |

Against today's seven: "layers of trust" becomes Part and Grant, and Registry and scope is called Name. The rest are the same concepts.

### 3.2 The kernel

A thing is in the kernel only if a part that replaced it could give itself anything, or if the person needs it to get back from a mistake.

| In the kernel | Why it cannot be a part |
|---|---|
| **Documents** | A document has to stay when the part that shows it is ended or replaced. The kernel holds the documents, and reads them |
| **Kept cells:** for each service, one slot holding one immutable value, with an atomic swap, the value from before a replacement, and the calls made since (3.12) | Something has to hold a service's value while the part that provides it is ended or replaced |
| Its own small file: the approvals, and which part provides each service | It is read before any part is loaded, so it cannot be a document that a part holds |
| Names: the table, and the rule for which entry wins | A part that chose the winner would always choose itself |
| Parts: the loader, the compartments, ending a part | It is what keeps them apart |
| Grants: making them, the store of approvals, the prompt, and telling the part that is called who calls it | Code that approves itself has every grant, and a part that could say who it is could say it is anyone |
| The loop, the deadlines, Stop | The way back from a part that hangs |
| Safe mode, and the shipped Explain | The way back from a part that breaks the start |
| The safe write of a file, and the rule that the shipped recovery copies are always written and that the one from before a replacement is kept (3.12) | Losing work is the one mistake nothing gets a person back from. This keeps the owner's decision of 2026-12-19 that crash recovery is core, as a rule the kernel holds and a shipped part carries out |

The kernel holds the documents. Everything else that a person may want otherwise is a part: undo, the text kind of document, settings, keys, menus, the picker, panels, the editor pane, opening and saving, when and where recovery copies are kept, recording, every format. A part
that replaces saving decides when to save and what else to keep; the shipped recovery copies go on being written beside it, and only the person can turn
them off.

**Who writes the recovery copies (corrected, section 14).** Not the kernel's own code. Rally keeps recovery copies in a private module that is reached only
through its documents module, which needs a window, and the kernel loads nothing with a window. So they are written by one shipped part, the shell's
files part, on Rally's documents as today. The kernel's part of it is the rule: that part is always loaded, in safe mode too, and no grant replaces its writing of recovery copies. When and where the
person's own files are saved is the half that another part may take over. The kernel holds the documents. A text is `rally-text`'s document, a rope with its properties, which from 0.11 is
also a rich text with tables. The kernel never holds Rally's editor state, which carries procedures; the pane makes one round the document for the view. Neither the kernel nor a part that holds a document loads a window.

**As built (2026-12-24, compiled and timed, not tested).** Opening and saving are the service `files`, and which tabs come back is the service `session`. Each has a shipped part, and both parts are small. What differs from the text above, or is new:

- **Rally's document set needs a window.** `rackmac-shell/files.rkt` and `recovery.rkt` hold that document set, and the recovery copies are written there. That is a limit of Rally's document set in the code as it is. It is not a rule that the shell owns opening, saving, or any other feature, and it is not a rule that a part cannot read a document. How long an old copy stays is still a setting.
- **A provider of `files` is handed a grant for the one file and the bytes.** The grant ends with the call. After a save the program reads the file back, and only when it has exactly those bytes does the recovery copy go.
  Otherwise, and when the provider fails, the program writes the file itself and says so. So a provider that wants other bytes in the file, such as encrypted ones, has to be a kind of document.
- **A provider does not decide when to save.** Save is a command (#1049), so a part can wrap it. The copies of unsaved work are still written beside Rally's document set in the window, because that document set needs a window. That is the same Rally limit. It does not give the shell a feature's kind, look, or commands.
- **What no part may be given is read and written by the program itself**, such as the parts that the person writes.
- **A text in Windows-1252, or in UTF-16 with its mark, is read and is saved in the same encoding** (#434). With a character that Windows-1252 does not have it is saved as UTF-8 with a mark, and the
  person is told. The kinds and their parts see UTF-8 only. What is no text in any of them is not opened: it used to open with the unreadable bytes replaced, and saving destroyed them.
- **A provider of `session` sees places** (a file, the selection, the scroll) and gives back those that stay. It can add no file. The program keeps the layout and writes the session.
- **The copy from before a replacement** (3.12) is a hidden document of Rally's for each document with unsaved work, so its copy has a folder of its own. The Parts window makes them before it appoints a provider that is on trial and drops them when no trial is left.

**Which entry wins** stays as entry 13 has it: the narrower scope first. At the same scope the order was by layer, and there are none now. It becomes
an order by where a part came from, which is no measure of its power: the person's own parts, then parts the person installed, then shipped parts, then
the newest. The person's setting for a service's slot still has the last word.

**Rejected:** a kernel that also holds settings and key names as policy a person may want otherwise. **Held:** the kernel holds the documents. A document has to stay when a part is ended. Settings and keys remain parts, because what a setting means and which key runs a command are things a person may change.

### 3.3 A part

A part is a folder: a manifest, which is data, and modules.

```racket
;; part.rktd: plain, versioned data, read and never evaluated (DECISIONS.md, entry 10)
(part 1
  (id notes-picker)
  (provides (service picker))
  (needs (documents titles) (call (command open-document)) (view data))
  (compartment language))
```

```racket
#lang rackmac/part
(provide start)

;; start : (-> (hash/c symbol? grant?) void?)
;; The grants the person approved arrive as values. A part reads a document through those grants.
(define (start granted)
  (provide-service! 'picker
    #:search (lambda (query candidates) (rank query candidates))))
```

- **One loader.** It reads the manifest, shows what is asked, makes the part's custodian and namespace, loads the modules and calls `start` with the
  grants. Shipped parts go through it too, with approvals that ship with Rackmac and show in the same list.
- **A part keeps nothing that matters in its own memory.** The kernel holds the documents. A service's value that has to outlive its part stays in the kernel. Settings and layout are documents. What a part holds in its own memory is lost when it is
  replaced, by design, and is at most which rows were open.
- **A feature’s kind, look, and commands live in the part that owns them.** A copy of that part carries them. Parts meet through names: a command, a service, a named function. A library may parse bytes. A library does not keep a feature’s kind, look, or commands, and it does not run that work as the kernel. Rally and `rally-text` are attached to each part's module registry and never loaded a second time:
  Rally's values are recognised only by the one copy of its structs.
- **Replacing** a part is: load the new one, move the names in one update of the table, end the old one. The same steps load a changed part again.
- **A failed part** is ended, reported by name, and the shipped one takes its names back. After three failures it stays off until turned on.

**The manifest can be worked out.** A Racket module's requires are known before it runs. For a file without a manifest, the loader reads what it
requires and proposes the shortest list that fits. A person who writes a ten-line command never writes a manifest.

### 3.4 Grants

A grant is a value. A door that reaches something takes the grant as its first argument, as [TRUST.md](TRUST.md) §9 already has it for confined code.
Here it holds for every part.

| Grant | Lets a part | The prompt says |
|---|---|---|
| `file`, `folder`, `network`, `program`, `environment`, `clipboard-read`, `open-with-system` | As in TRUST.md §9.3 | As there |
| `documents` (`titles`, `read`, `change`) | See or change open documents beyond those a command was handed. The kernel holds the documents and checks the grant | "Read every open document and your settings, and change how documents look and what keys type in them" |
| `notes tasks` | Say which tasks are in the files of its own kinds in the person's folders of notes, how one is changed, what has a time, and how a heading is moved. The window reads and writes them | "Read the files of its own kinds in your folders of notes, and change them when you change a task in Today, capture one, or move or archive a heading. See the tasks, headings and properties in all your notes, and tick tasks off" |
| `notes names` | Know the names of the notes that a link in an open document can lead to, the headings in them, and whether a file of a name is beside the document. It gets no path and no text | "See the names of your notes and of the headings in them, and whether a file is beside an open document" |
| `provide` `history` | Hold all undo | "Keep undo. The copy from before stays until you accept it" |
| `provide` a service, `wrap` or replace a name | Stand in for, or go round, a named thing | "Replace the picker. It sees all you search for" |
| `call` a name | Have another part's command or function run | "Run Export to PDF" |
| `view data` | Show a view it describes as data, in its own region | Nothing: every part has it |
| `view elements` | Build Rally elements, whose code runs on the window's thread | "Draw its own controls. They can cover the rest of the window, take over the keyboard, get what you paste, and replace what you copied. They can also make the window hang, and Stop cannot end that" |
| `observe-input` | See keys outside its own views | "See everything you type" |
| `full` | Ordinary Racket: any module, foreign calls, `eval` | "Full access. It can do all that you can on this computer, also read, delete and send your files. Rackmac cannot hold this part to its list" |

Three rules close the holes found in the current code (#918, #919, #936, #937):

1. **Naming a thing is not access to it.** A command that writes a file takes a `file` grant as its argument, never a path. When the person picks a file
   in a dialog, the dialog hands the part a grant for that file alone. So a part with little cannot borrow the power of a part with much by calling it.
2. **A caller passes only what it holds.** When a part runs a command, the context is made from that part's own grants and arguments. Only an invocation
   by the person, through a key or a menu, gets the person's context.
3. **A kind of document defined by a part runs as that part.** Its pure functions are called as it, under a deadline. Since applying a change is pure, ending
   one half-way changes nothing.

**Never granted, to anyone:** the store of approvals, the kernel's modules, the folder where parts are installed, another part's own data, another service's kept cell, and Rackmac's
installation. A part with `full` can reach them by force; the design gives no way to do it by accident or unseen.

**As built (2026-12-24, [KERNEL.md](KERNEL.md) §9.1 and §9.2).** The layers are gone from `rackmac-kernel`; an owner is the kernel, the person or a part. The
three rules are kept at the one place where a part is entered, and #918, #919, #936 and #937 are closed by them. Different from the text above, or new:

- `start` is given a hash from the whole request, such as `(documents read)`, to its grant: one part may have several of one kind, so a symbol did not do as the key.
- **The doors for files, folders, the network, programs, the environment, the clipboard and other programs take the grant as their first argument**, and ask nothing about who calls: whoever has the value
  may use it ([KERNEL.md](KERNEL.md) §9.5). For what is inside Rackmac, such as calling a command, the kernel asks whether the running part holds the grant.
- A grant can be narrowed: from a folder to one file or folder in it, for a command that takes no more than that. The narrower one ends with the wider one.
- One grant of a loaded part can be taken back. What was opened with it is closed. What the part registered with it before stays until the part ends.
- What is never given is asked at each use of a door and not when a folder is approved. So a part may be given a whole home folder and still not reach the approvals in it.
- What may take long (the network, a program, the clipboard) a part may do only on a thread of its own, so that no key waits for it.
- A shipped part's approval is its manifest: it is in a folder that no part can write, and only what is in that folder counts as shipped.
- The callee is told who called by the kernel (`current-caller`, `caller-holds?`), on the thread of the call only.
- A handle for one document is passed as the first argument, and having it is the access. It names the operations it is good for.
- Whoever has a name first has it. In another scope, too, it takes the grant to replace it.
- While one part waits for another, its own clock rests.
- A box or a hash that can still change may not cross.
- A service declares, for each operation, what calling it takes and whether the call is kept in a trial.

**Built since (2026-12-24, compiled and not tested):** `view elements`, `view data`, `observe-input` and `full`
([ELEMENTS.md](ELEMENTS.md)); nothing in the shell uses them yet. **Not built:** the prompt, though the kernel has what it asks and takes the answer (KERNEL.md §9.6); asking when a part first needs something, in place of before it is
loaded; a folder of a part's own for its data; services that a part declares; a part's own commits, which come
with the documents the kernel holds. The shell is the window. A feature’s kind, look, and commands live in the part that owns them.
None of this has been tested.

### 3.5 Compartments

A compartment is what a part runs in, and how its list is enforced. A part's manifest asks for a kind, and the person can set a stronger one. Stronger, from here on, means a place and then a process.

**How the kind inside Racket keeps a part apart**, which is the kind most parts get:

1. **A restricted language.** A part is written in `#lang rackmac/part`, which can name only approved modules. The language has no raw file open and no native call. A part reads a file or a document through the grant it was given. This does most of the work.
2. **Access is handed over as values** (3.4). A command that writes a file is given that one file, not a path. Parts meet through named commands and services. A feature’s kind, look, and commands live in the part that owns them.
3. **Racket's own guards, as a second net.** They refuse files, the network, programs and native calls if something gets past the language. In the
   studies they held with the restricted language taken away (section 16).
4. **Limits.** A memory limit for the part and a deadline on every call. The kernel can end the part and free what it held. Threads are given out by the
   kernel, counted (section 16).
5. **Only immutable data crosses.** Nothing is copied, so a crossing costs 0.002 to 0.005 ms (section 16), and the receiver cannot alter the sender's value.

| Compartment | Made of | Holds | Does not hold | Cost |
|---|---|---|---|---|
| **`language`**: inside Racket | The part language and its allow-list of modules; a namespace and module registry of its own; a custodian with a memory limit; a deadline on each call; a security guard and a weaker code inspector as second nets | Mistakes, endless loops, runaway memory, reaching what was not given | A hole in Racket or a library; a crash or hang in native code; a part with the `full` grant | Low: section 16 |
| **`place`** | The same, in a Racket place: its own heap and collector | Also: no shared objects, and its collections do not pause typing | The same. It is the same process | Messages are copied. No elements |
| **`process`** | A child process in the system's sandbox, speaking the same messages | Also crashes, and code that attacks | Misuse of what it was given | Start time, copying, a sandbox on three systems |

**One set of messages.** What crosses into or out of any compartment is a plain immutable value or a grant's handle, and a view is a description. Inside Racket the value is
handed over as it is, which costs nothing because it cannot be changed. Across a place or a process the same value is written out. This is the property the Hurd pays for with a message at
every call, and that Racket's immutable data gives for nothing inside one process.

**How far "the same code in any kind of compartment" goes.** It holds for a part whose entries are data, whose views are descriptions and whose functions take and
give plain values: the kernel then stands a proxy in for each function. It needs a written form for each kind of value that crosses, the rope included,
which today has none. It does not hold for a part with `view elements`, and a part on the typing path would be too slow in a stronger compartment. So the kind of compartment
is a setting for most parts and not for all.

| Part | Compartment |
|---|---|
| Keys, picker, menus, panels, the editor pane, kinds of document, a person's own code | `language` |
| Search over a library, spelling, reading a large file | `place`. A parallel thread of a part in a `language` compartment would share the document without a copy, but on Racket 9.3 ending one can stop the whole program (rally #396), so until that is fixed lighter work runs on ordinary threads, as Rally's own does |
| Native readers of files from strangers (PDF, pictures), and any part the person will not vouch for | `process` |

**What the compartment inside Racket rests on**, as checked in the Racket 9.3 reference (section 13 has the list):

- **The allow-list is the compartment's boundary.** A part in `#lang rackmac/part` can name only modules on the list its grants allow. Everything else is a second net.
- A security guard is asked when a file or connection is opened, not afterwards, and covers files, the network and links only.
- A memory limit is checked after a collection, and memory two parts both reach is charged to one of them. It is a backstop against a runaway, not an account.
- Under a weaker code inspector, compiled files loaded in the usual way cannot run. Racket's own sandbox gets round that with a load handler for
  libraries it was told to allow; a part's own code needs the same care (study 2).
- Racket's own manual says of its sandbox that a flaw in Racket or an installed library may let code out. So this compartment is described as protection against
  mistakes and ordinary bad behaviour, never as a sandbox.

**Until the `process` compartment is built, no compartment stops an attacker**, and Rackmac does not offer to run code the person will not vouch for. Rally's sandbox, on
which it stands, is there since Rally 0.19 (rally #414, #980). What is missing is Rackmac's work (#911).

**As built (2026-12-24, [KERNEL.md](KERNEL.md) §9.4).** The `language` compartment and the loader are in `rackmac-kernel`. Different from the text above, or new:

- Reading and compiling a part have its deadline and memory limit as well: a macro can expand for ever, which the studies did not try.
- `racket/set` and `racket/match` reach a part without the exports that would bring its code along in a value or need phase-1 code. `rally-text` is not on the list
  yet; it is added with the documents part, once it has been read for the same thing.
- A part's threads are at most four, in one thread group for all parts, each held to a quarter of the processor. 17 that never rest slow a call to 0.08 ms; in the study nine did to 0.65 ms.
- **Loading thirty parts takes 65 ms in a new process, against the 50 allowed.** Half of it is a collection of memory owed from loading the kernel; the study's 34 ms was
  measured in a process that had loaded them before. With a minor collection first it is 33 to 35.
- A part's modules are files in its folder itself, not in folders below it.
- `place` and `process` in a manifest are read, and refused when the part is loaded.
- A manifest is not proposed yet from what a module requires: a module without one asks for nothing.

The attacks of section 16 have not been run against this code, only against the study's.

### 3.6 The time a key takes

On the way from a key to the screen: the keys part finds the command, the document's kind makes the change, the kernel holds the new document, a filter such as Track Changes may rewrite it, undo records it, and the
pane shows it. The part that owns the kind runs as that part. The recording for undo can wait until after the key is shown. Three rules keep that short:

- **What can be data is data.** A key binding, a menu item and a status segment are entries the kernel reads. No part's code runs to find them.
- **What can wait, waits.** Colouring, structure, spelling and counts are computed from a snapshot off the path, and committed if the document has not
  moved on, as today.
- **The window waits for the kernel, but not for long** ([RALLY-REVIEW.md](RALLY-REVIEW.md) §4): a few milliseconds, then it shows the key as typed and
  carries it over what the kernel commits.

**Entering a part.** A call into a part runs in a nested thread under the part's custodian (`call-in-nested-thread`), so that what it allocates is charged to the part and it can be ended
cleanly; the reference shows this use, and the study confirms it. That is a thread made and switched to at each call. **Its cost is not known.** It is the first study.

**The rule for speed (Marc, 2026-12-24).** Everything starts outside the kernel. Nothing goes in because it is expected to be slow. **There is no limit
that a number has to stay under.** Each measurement is compared with the earlier results on the same input and machine: inside the core against outside
it, and now against before. The report says what got slower or faster and by how much. A piece moves into the core when the comparison shows a cost that
is worth it, and that is decided with the numbers in view ([DECISIONS.md](DECISIONS.md), entry 24). The deadline and the memory limit of a part are
something else: they hold a part in its compartment, and stay.

| Measured | What it tells |
|---|---|
| Key to screen, whole | What the person feels |
| One crossing between parts (entering a part and coming back) | What each part on the path costs, apart from its own work |
| Applying a change, and the commit round it | The documents part's own cost |
| Recording a step, undo and redo | The history part's own cost |
| Swapping a kept cell | The kernel's own cost at each commit |
| Taking over the cells when a part is replaced, and keeping the calls during a trial | What replaceability costs |

**The baseline (2026-12-24, the real parts, `rackmac-parts/bench/key.rkt`).** This Mac, Racket 9.3, Rally bfe2f96, no window, layout or drawing. A text of 601,000
characters (200 pages), once plain and once with 2,000 ranges of bold and links. The core and the parts each run a command through the loop. "Rally" is the
same change applied and recorded by calling Rally's text library directly. Milliseconds, medians of 3,000 keys, 200 undos and 20 pastes, rounds 2 and 3 of three.
The whole output is in `studies/redesign/results/key-2026-12-24.txt`.

| | Plain: Rally | Plain: core | Plain: parts | With ranges: Rally | With ranges: core | With ranges: parts |
|---|---|---|---|---|---|---|
| A key, typing on | 0.043 | 0.034 | 0.157 | 0.05 | 0.43 | 0.17 |
| A key at a random place | 0.006 | 0.030 | 0.094 | 0.009 | 0.43 | 0.10 |
| One change, without a command | 0.006 | 0.020 | 0.038 | 0.009 | 0.41 | 0.04 |
| Undo of one step | 0.009 | 0.026 | 0.10 | 0.014 | 0.41 | 0.11 |
| Pasting ten pages | 0.18 | 0.15 | 0.25 | 0.19 | 0.55 to 0.61 | 0.28 |
| Undo of such a paste | 0.20 | 0.03 | 0.44 | 0.21 | 0.41 | 0.46 |
| A call into a part that does nothing | | | 0.007 | | | 0.007 |

- **Outside costs about 0.12 ms a key on plain text**, and typing in a text with many ranges is faster outside: the core's own text kind compares every range of
  the text at each change, and Rally's document looks only near the change.
- **Whose the time is.** Of a key's 0.16 ms in a long run of typing about 0.05 is Rally's, and that grows with the run: `history-record` composes the whole undo group again at
  each step (0.02 ms in the first thousand steps, 0.10 after five thousand). It was reported to Rally. The rest is Rackmac's: the command, and the calls between the parts.
- **Rare slow operations.** All three ways together had 365 that took more than 0.5 ms and three times the median, and 356 of those had a collection of memory in them.
  The slowest took 5.6 ms as parts, 42 in the core and 0.9 in Rally alone. So collections are the main cause, inside as outside.
- **Nothing is in the core for speed so far.** Not measured yet: drawing, tables, Windows and Linux.
- **What replaceability costs** (`rackmac-parts/bench/replace.rkt`, `replace-2026-12-24.txt`): keeping the calls of a trial does not show in the time of a key (0.127 to 0.131 s for 1,000
  keys with or without). When the documents part is gone, the next call waits 33 to 34 ms while the shipped one is loaded from source and given the value; after a trial of 1,000 keys 84 to 87 ms, or 53 ms when the shipped part is still loaded,
  with every call played again and heard by the history.
- **Settings** (`rackmac-parts/bench/settings.rkt`, thirty set, Rally 0.10): reading one takes 0.001 ms inside and outside, since the kernel keeps the lines in force either way. Changing one takes 0.04 ms inside and
  0.9 ms as a part, which reads the text again. That happens once for each thing a person sets.
- **On Rally 0.10 (98e5b31)** all three ways took about 5% longer than on bfe2f96, Rally alone and the core among them (a key as parts: 0.168 to 0.175 ms), so the parts did not get slower against the
  others. Whether it is the new Rally or the state of the machine is not known. One collection of 37 ms fell into a key.
- **The whole app, before and after the switch** (`rackmac-shell/bench/key.rkt`: from the text view's command to the workspace's signal, no layout or drawing; `app-key-2026-12-24.txt`).
  The same program on both versions, minutes apart, on a Mac busy with other work:

  | Milliseconds, medians of six rounds | Plain, 200 pages: core | parts | Markdown, 100 KB: core | parts |
  |---|---|---|---|---|
  | A key, typing on | 0.08 to 0.10 | 0.17 to 0.21 | 0.76 to 0.97 | 0.18 to 0.22 |
  | A key at a random place | 0.08 to 0.11 | 0.13 to 0.18 | 1.02 to 1.24 | 0.15 to 0.17 |
  | Undo of one step | 0.07 to 0.10 | 0.18 to 0.23 | 2.2 to 2.6 | 0.20 to 0.23 |
  | 99% of the keys, typing on, under | 0.29 to 0.39 | 0.56 to 0.64 | 1.8 to 2.9 | 0.55 to 1.7 |

  In a quieter hour the core took 0.06 in plain text and the parts 0.21 to 0.25. So a key in plain text got 0.1 to 0.15 ms slower, and one in a note about 0.75 ms faster, probably because the note's look is no longer a part of the document that each change has to carry; that was not traced. Rally is the same
  in both, so the difference is Rackmac's. The slowest key of all, 110 to 134 ms, is the note's, before as after, and is one large collection of memory: 118 of 119 ms before, 132 of 134 after.
- **The parts after the switch** (`key-after-2026-12-24.txt`, `replace-settings-after-2026-12-24.txt`) take what they took: a key 0.17 to 0.18 ms, settings 0.9 ms to change one. Going back after a trial of 1,000 keys takes 54 ms (57 to 59 just before the switch).
- **Later the same day**, with the kept calls saying where they came from and the fence for Stop, the times of a key had not changed (0.157 to 0.171 ms).

The study before the parts were written (`m-key.rkt`, plain calls and nested threads in place of a kernel and parts, with ranges) had 0.045 inside and 0.066 to 0.075
outside for a key, and 0.002 to 0.003 for a crossing. It had no loop, command, grants or part language, so the two do not compare line by line.

When a cost is worth removing, the remedies are tried in this order, and each is taken only on a measurement that is written down with it:

1. **A cheaper crossing** for the few calls on the typing path: they run on the kernel's loop thread under a deadline alone, and the loop thread is
   replaced when one is ended. Today's kernel does that for trusted code, and it is safe for the same reason: the loop holds nothing a new loop needs.
2. **Fewer crossings:** two parts become one part, such as documents with the text kind, or documents with history. Each stays replaceable, only together.
3. **Into the kernel**, last, and only the piece that the measurement names. It is recorded in DECISIONS.md with the number.

### 3.7 Stop, ending a part, safe mode

- **Stop** is seen before any part's code and ends the running command and what it started. That much is the kernel's and always holds. The kernel holds the documents, so it takes back what the stopped command committed.
  **One exception (corrected, section 14):** code of a part with `view elements` that hangs while the window is laid out or painted. Stop is a key, and keys come
  through the window's thread. The kernel ends such a call by itself after 2 seconds, and the third within a minute turns the part off (#940). A call into native code
  that does not return cannot be ended: the way back is then to quit, and the recovery copies hold the work.
- **Ending a part** kills its threads first and shuts its custodian down after. On Racket 9.3 shutting a custodian down under a running parallel thread can
  stop the whole program for good (rally #396, rackmac #935). Rally's answer was to take most of its slow work off parallel threads, and for the rest to kill
  the threads first, under a custodian that is not below the caller's. A memory limit shuts a custodian down by itself and would skip that order. So a part
  gets ordinary threads and places, and no parallel threads, until Racket is fixed.
- **Safe mode** loads the kernel and the shipped parts with their shipped approvals, and nothing else. It applies no patch (3.10).
  **As built (2026-12-24):** it is entered with `--safe`, with Help > Restart in Safe Mode, in a menu that no part arranges, or by itself after a start that did not finish: a file is there while
  a start goes on, and a start that finds it knows. The Parts window (`rackmac-shell/parts-window.rkt`) then still lists the person's parts, to turn off or change.
- **A crash of the whole program**, which native code can still cause, loses at most what was typed since the last recovery copy. Rally's document set needs a window, so those copies are written beside that document set (3.2). That is the Rally limit, and not a rule that the shell owns the feature.

**As built (2026-12-24, [KERNEL.md](KERNEL.md) §9.3 and §10.3).** Stop ends a part's code at once and does not wait for it to answer a break; it also ends the
threads the part started in that run. After the loop's thread was killed, nothing it had called can still commit. No parallel thread is under an owner's
custodian, so ending a part, and its memory limit, cannot meet rally #396. The design is that the kernel holds the documents and takes back what a stopped command committed (3.7, 3.12). The built tree still asks the documents part; that is unfinished. **Safe mode** is built in the kernel (KERNEL.md §9.6): it is said before any part is loaded,
and then the loader refuses all but the shipped parts, whoever asks. The app has no way to start in it yet, since nothing of the shell is a part. **Not built:** turning off at the next start the
part that hung the window. None of this has been tested.

### 3.8 One text, with the objects in it

**Documents.** The text is the document, for a note and for a .docx file (entry 20), with tables as part of the one text (rally #363). The .docx file's package
is a value beside it. This is as [RICH-TEXT-DESIGN.md](RICH-TEXT-DESIGN.md) has it, and a design from the goals does not find better: one position
for every place, so typing, Find, undo, input methods and a person's own code work in a cell as anywhere.

**Every surface.** Text everywhere is a condition of the microkernel. One contract, which every kind of value and every panel meets, and which the picker, Settings and the Parts window meet too:

```racket
(provide
 (contract-out
  [present-spans (-> presentable? spans?)]              ; its text, and the range of each object in it
  [spans-text    (-> spans? string?)]
  [objects-at    (-> spans? exact-nonnegative-integer? (listof address?))]   ; innermost first
  [span-edit     (-> spans? address? string? (or/c (listof change?) refusal?))]))
```

These sit on what [PRESENTATIONS.md](PRESENTATIONS.md) has. `present-spans` is made by the kernel from `present-text` and `present-parts`, so a kind writes
nothing new. `objects-at` gives the `address` values of §5.2 there. `span-edit` calls the part's `text->value` and hands the result to the value's home (§7.5).
What is new is that the ranges are kept, and that one span can be applied by itself.

- **Text is always there.** Find, Copy and Select All read `spans-text` on any surface, including the picker, Settings, the Parts window, and several chosen rows. View as Text shows it as a text where the line at the caret is the row.
- **The object is always behind it.** `objects-at` gives the link, the cell, the row and the table at one place. A command takes the one it was declared for.
- **Editing the text edits the object.** Whether an edited span applies when the person leaves it, or only on Apply, is still open. An edit across many spans, such as Replace All over a list of files, is shown first and applied together. This departs from
  entry 12, where every edit waits for Apply.
- **The whole window** as text comes from what Rally tells a screen reader, without passwords, behind a grant of its own.

**The system itself is text too.** Every name has a text form: a command with its keys, its part and its source; a part with its grants; a grant with what
used it last. Explain is a view over the table of names, so it cannot fall behind what is loaded.

### 3.9 Views

- **Data first.** A part describes its view as data and Rally draws it. This works in every kind of compartment, and nothing of the part runs on the window's thread.
  Rally has rows, columns, text, buttons, fields, lists, tables and forms, and adds an editor and a grid in 0.11 (rally #407).
- **Elements by grant.** A replaced editor pane, a picker with its own drawing or a dock cannot be said in that vocabulary. A part with `view elements` builds
  Rally elements. It must be in a `language` compartment, and its code can hold the window still. The grant says so. **What it gets (corrected, section 14).** Not Rally's own public modules. In Rally every element can walk up to the window's root, and from there read all
  that is shown, see every key, send keys and run actions as if the person had, and change another part's elements. So a part gets `rackmac/elements`, a
  module of Rackmac's that passes on what makes and draws elements and leaves out what walks the tree, the root, the invoker and the theme's setters. The
  shell puts each part's view in a container that clips it, and shows the approval prompt in a window of its own. This closes the reach by leaving names
  out, which stops mistakes and no more. **As built ([ELEMENTS.md](ELEMENTS.md)):** each name that is passed on is written out, so one that Rally adds is left out until somebody has looked at it. The editor's names
  are a library of their own, `rackmac/editor`. A popup, and taking the focus, reach past the container and could not be left out.
  **Under Rally's owners (as built on Rally 0.40, #1063).** Each part has an owner in Rally, which says whose code makes an element. Rally then keeps that code within its own view, calls nothing of a part that has
  ended, and tells the program whose element is about to take a paste (rally #411, #412, #634). Like the list of names, this stops mistakes and not an attacker, and an owner carries no
  grants. So the names left out and the handing over of procedures stay Rackmac's. A paste that a part sets off itself is
  refused without `clipboard-read`; the person's own goes where the person types. ELEMENTS.md, section 5, has the details.
- **Rejected: data only.** It would make the editor and the picker impossible to replace, which is the freedom Marc asked for. **Rejected: elements for
  every part.** Then no part could go into a stronger compartment, and any part could freeze the window.

### 3.10 Changing it while it runs

| | How |
|---|---|
| **Redefine a command or a named function** | Register it again. The name is looked up at each call, so the next call gets the new one |
| **Go round one** | A wrap is an entry with its own name and part, shown in Explain, removed with its part. It needs `wrap`. A command can be gone round, and so can each function at the top of a part's module |
| **Replace a whole part** | Give another part its names. The person chooses, and the shipped one stays as the fallback |
| **Change one definition inside a part** | A patch: one definition, in a file of the person's. The loader makes a patched copy of the part, which takes its place. It keeps the hash of what it replaced, so an update that changed that shows both. |
| **Load a changed part again** | The steps of replacing. The kernel holds the documents, so ending the part that shows them loses nothing |
| **Run Selection** | Runs in the person's own live part, with that part's grants. Selecting and running stays the approval (entry 11); what changes is that it gets the live part's list, and `full` only if the person gave that part `full`. A list shows what it changed, with Keep and Undo All |

A part that the person is working on is compiled so that its definitions can be given new values (Rally does this for a program being written; its loader is
private, and the technique is copied). Shipped parts are compiled closed, for speed, until the person opens one.

**As built (#1060).** Tools > Change This Definition, with the caret in a program of Rackmac's own, makes the patch. A folder in the person's parts has all patches of one part, each in a file of its
own ([KERNEL.md](KERNEL.md) 9.6). The Parts window lists them, compares each with Rackmac's own, and takes it back. When an update changed a patched definition, no patch of that part is used until
the person keeps theirs or takes it back. A definition is one at the start of a module's forms; one inside another is changed with that.

**In a part that goes on.** Each function at the top of a module of a person's part stands behind a procedure that looks up the present one at each call (`rackmac-kernel/private/live.rkt`), and the module is compiled so that
its names can be given new values. Tools > Run This Definition, with the caret in it, runs the definition inside the part, and all that was given the function before uses the new one: a command, a key, an open panel.
Only the person can choose it. The Parts window lists what was changed so, compares it with what the part had when it was loaded, and takes it back. It ends when the part is loaded again. It is not Keep: that is saving the
file and Load This Part.

The same procedures are where another part's wrap of a function goes. Rackmac's own parts are compiled closed and share the program's namespace, for speed and memory. When a part that the person allowed goes round a function
of one, that one part is loaded in the changeable form, at the start or when the person's part is turned on. Each of the package's own parts is kept
compiled in both forms, so that this does not wait for a compiler; from a checkout the first time takes some seconds. A wrap runs as its own part, beside the thread that called. On the window's thread, where elements
and signals have to be used, it runs in place as every callback of a part does, with a callback's limits, and so does the function that it goes round, as its own part. What the two give each other runs as the part whose
it is. The part that goes round has to have `(view elements)` for that.

**Fewer words.** `define-command` makes a command at the top of a module, with its help and its key, and `start` can be left out. `selected-text`, `replace-selection!` and the like work on the document that the command was handed,
so they reach no more than the longer forms (`rackmac-kernel/part/short.rkt`). `before-saving!` changes a text that is about to be saved, and `mark-pattern!` shows what a pattern finds in another look
(`rackmac-shell/small-forms.rkt`). Load This Part adds to the manifest what the program plainly needs (`private/unasked.rkt`). The person is asked about that as about all of it.

**What is not built.** Features whose code is still in the shell and not in a part cannot be changed so ([#1045](https://github.com/marctjones/rackmac/issues/1045)), and neither can the kernel.

### 3.11 What Racket gives that Emacs Lisp cannot

- **Immutable data**: a snapshot is free, a background reader needs no lock, and a value can cross between compartments without a copy.
- **Custodians**: everything a part started ends with it.
- **Module languages**: `#lang rackmac/part` is the boundary of the compartment, checked when the code is read, before any of it runs.
- **Static requires**: what a file reaches for is known before it runs, so the manifest can be proposed.
- **Contracts**: a failure at a boundary names the part at fault.
- **Syntax objects**: every definition knows its file and line, so Show Definition and patches need no index.
- **Parallel threads and places**: work beside typing, with or without a shared heap.

### 3.12 Documents and undo

The kernel holds the documents. A part’s memory dies with it, so a document cannot live only in the part that shows it. On 2026-12-24 the documents were put in a kept cell that a documents part wrote. The design now is that the kernel holds the documents and reads them. Undo stays a command a part can offer.

A part's memory dies with it, and an old part may be hung or faulty when it is replaced, so it cannot be asked to
hand anything over. So the kernel keeps, for each service, one **kept cell**:

```racket
;; In the kernel. The kernel holds the documents, and reads them.
(provide
 (contract-out
  [cell-ref   (-> cell-grant? any/c)]                       ; the service's value, as last swapped in
  [cell-swap! (-> cell-grant? any/c any/c boolean?)]))      ; old value, new value; #f if another swap came first
```

The kernel holds the documents and reads them. A service's cell is held for the part that provides that service. Because a document is immutable, keeping it costs nothing, and a change either happened whole or did not happen. One care,
found in the first study: Racket's `box-cas!` can fail on this Mac with nothing changed, so the swap tries again while the cell still holds the old value.

| | Held by | What is held |
|---|---|---|
| **Documents** | The kernel | The open values, the commit (apply a change, run the filters, tell the listeners), the order of commits, taking a stopped command's commits back. A table from each document's name to its value and its run of commits |
| **History** | Undo, which a part may offer | The undo history of each document. Undo is a command that commits the inverse |

**This is why the kernel holds the documents.** Memory that outlives a part has to be held by something that is not a part. Besides the documents stay names, parts, grants, the loop and Stop, safe mode, and the kernel's own
file (3.2).

**One recorded step.** Every change to a document goes through its commit. The kernel holds the document.

**Access.** A part cannot make or forge a grant. A part reads a document and changes it through the grants it was given. The kernel checks the caller's grant first and knows who calls and with which
documents.

**A grant for one document.** Rule 1 of 3.4 hands a command that document and not its name, and only the kernel makes grants. The kernel makes the handle, good for that document, and the kernel reads which document it stands for.

**Order.** Commits are one at a time. A second writer that started from an older
value is refused, so two commits cannot be woven together unseen.

**Stop** (3.7). The kernel ends the code. The kernel holds the documents, so it takes back the stopped command's commits.

**What can pass from an old part to a new one.** A new part recognises plain data and the types of libraries that are attached once for all parts, such
as `rally-text`. It does not recognise a struct that the old part defined, and a procedure made by the old part goes on running the old part's code.
So a service's declaration gives the form of its cell in those terms, and the kernel checks the outer shape at a swap.

- **Documents** pass whole. A text is `rally-text`'s document, which is data. A kind of document that a part defines has changes of that part's types; they pass too, and go on needing that part, as they did before.
- **Undo history** passes when the new history part reads the shipped form. One care: a `rally-text` history carries its queues, and a queue holds a
  procedure that says which sources it wants. The shipped part therefore makes its queues with a small library on the allow-list that is no part, from a part's
  name, so that no history holds a closure of a part. A history part that does not read the shipped form starts with an empty history, and the person is
  told before the replacement that undo of earlier steps will be lost. Study (d) checks both.

**Before any part.** The approvals and the choice of provider for each service are in the kernel's own file of plain data, read at the start. They are
not documents, so they have no undo; the prompt and the list of parts are how they change. At the start the kernel reads that file, then loads the
then the parts. Settings are a document, as before.

**A replacement that is faulty.** A new provider of documents or of undo is **on trial** until the person accepts it:

| Kept during the trial | By | Costs |
|---|---|---|
| The cell's value from before the replacement | The kernel: one more reference to an immutable value | Nothing |
| The calls made to the service since, as the plain values they were | The kernel: a list | An append at each call. Measured (3.6) |
| The recovery copy on disk from before the replacement, not written over | The shell's files part, by the kernel's rule | Disk |

If the new part fails, is ended three times, or the person says so, the shipped part takes the cell back: it starts from the value from before and plays
the kept calls again, which it can because changes are data and applying one is pure. The person sees what was played again. What that cannot mend is a
change that only the faulty part could have made sense of. Later changes were made against the faulty part's values, so a change that no longer fits
is refused when played again, and the person is shown which. **A trial ends** when the person accepts, at the latest when Rackmac is quit, where the
person is asked; the kept calls are dropped then. While it runs, the list is bounded by a count, and at the bound the person is asked to accept or go back. Safe mode always starts with the shipped documents and history parts. A changed part of the
person's own that is loaded again (3.10) is on trial the same way.

**As built (2026-12-24, `rackmac-kernel/private/cell.rkt` and `kernel-file.rkt`).** Compiled and timed, not tested. Where building
it settled something this section left open:

- **A grant for a cell ends when the next provider is appointed.** After that, reading or swapping with it is refused. A swap gives `#f` only when another
  swap came first. The value, the grant and the trial are one immutable value in one box, so none of these steps can be half done.
- **The trial goes on while the calls are played again**, until the person has seen the result and accepts. If the shipped part itself fails while they
  are played, going back can be done again. Calls the person makes meanwhile are kept too.
- **A second replacement during a trial joins it.** The value from before stays the one the person last accepted, never one that a part on trial made.
- **At the bound (100,000 calls) no call is dropped.** Each is still kept, and the kernel is told to ask. One left out would make the later ones not fit. So
  the list is bounded by the asking, not by a cut.
- **A provider on trial must not be written in the kernel's file before it is accepted.** Then a start after a crash has the provider from before. The
  loader has to keep to this; the file cannot tell.
- **The kernel's file** approves by the hash of a part's content. One that is damaged, or from a newer Rackmac, approves nothing and chooses the shipped
  parts, with a message, and is moved aside at the next write and not written over.
- **Going back with documents takes the history back too (#938).** `history` is declared as a service that follows `documents`. When documents goes on
  trial, the history's cell keeps its value from before as well; when documents goes back, so does the history, first, and it then hears the calls as they are played again.
  While documents is on trial, nobody else can be appointed to history.

**The parts as built (2026-12-24, `rackmac-parts/`).** Documents, history, text and settings run as parts, and the app uses them. The kernel's own store, transactions, undo, text kind and settings
document are gone. Compiled and timed; neither tested nor tried with a window.

- **What a history records depends on the documents' commits alone.** An undo is a commit that says so, and the history does not trust it: it works the undo out again and compares. If they are the same, it goes back a
  step, and if not it records an ordinary change. So playing the documents' commits again also gives the undos, and no call to `history` is kept.
- **A history knows the version it has recorded up to.** A commit it has already is passed over. When there is a gap it asks documents for the ones between, from the log, which keeps at least the newest 10,000.
- **What both sides must recognise is in libraries of the kernel's package that belong to no part**, attached once: `rackmac/documents` (records, commits), `rackmac/undo` and
  `rackmac/text`. Rally's text library is behind the last two, without `gen:change`, without the queues, and with only plain data as a property's value.
- **Undo's queue is Rally's own**, for the source `person`. So question 4 of section 12 is answered with Rally's undo: the coordinating Claude's choice on 2026-12-24, on the recommendation of the Claude that built it, and not Marc's decision. It can be changed later, since the part can be replaced.
- **A provider with a cell that is late is reported and stays.** It used to be set aside after three late answers in a minute. With no default behind it, a few memory pauses would have left the person without documents.
- **When nobody provides documents, the shipped part is brought (3.7).** The kernel ends a part at its third missed deadline or at its memory limit, and has the shipped one loaded at once by a
  thread of the kernel's. It does not wait for the next call, since the only commands that call `history` are the history part's own. When the part went another way, the next call has it loaded, once, however many wait for it: after a trial from the value of before with the calls played again, and otherwise with the value that is there, which was swapped in
  whole. The same way loads it the first time. A follower such as history that ends while documents is on trial joins that trial.
- **A call is kept with who asked, in which run and when**, and says the same when it is played again. So typing falls into the same steps of undo, and what Stop took back is taken back again.
- **What a listener or filter commits in answer to a change was kept too.** While calls are played again the kernel refuses such a commit, since it comes in its own turn.
- **Stop.** After the loop's thread is killed, each cell gets a fence: a swap begun before it is refused or loses. Then documents is asked to take back what the run changed. If it
  fails at that, it is ended, and the shipped one takes over and is asked again. Asking twice changes nothing the second time. A step that Stop took back has nothing left to undo, so Undo passes over
  it; but what could be redone before the stopped command no longer can.
- **Settings are a text document of the settings part.** So they are edited, searched and undone as text, and changing one touches its line only and leaves comments alone. After each change the part tells the
  kernel the lines, and the kernel keeps them as entries of the person's, which are resolved like all others. Only the appointed provider can tell them. Each value has to satisfy its setting's contract, and
  the kernel's own settings now have a range, so no provider can lift a limit. A text that cannot be read changes nothing.
- **A part that may change documents cannot change through the text what only the person may set** (`kernel.` and `services.`): a filter of the settings part refuses it.
- **A filter or listener can be for one document or one kind**, so the settings part is not called at each key in a note.
- **A provider is told when it is given the cell** or the value in it was put back (`resume`), if it has that operation. A provider that was replaced and is still loaded is not told of changes.
- **What the window knows is the window's.** Tabs, carets, layout, messages, a document's file and what was computed from it are in `rackmac-shell/workspace.rkt`, which follows the documents' commits.
  The kernel asks it for the workspace when a command is run. So Stop takes back what a command did to documents, and leaves the carets and messages.
- **What is computed from a document is computed by the part that owns the feature**, and the result is kept beside the document. A note's look used to be written into the note by a transaction of its own after each pause.
- **Not done yet:** the app has not been started on these parts. A documents part that really hangs has not been tried.

Measured (`rackmac-kernel/bench/cell.rkt`, this Mac, medians of two runs): reading and swapping takes 0.00002 to 0.00004 ms, with the call kept 0.00004 to
0.00005 ms. Going back with 100,000 kept calls takes 0.13 ms before any is played. Reading the kernel's file with thirty approvals takes 0.6 to 1.0 ms, once at the start;
writing it about 1 ms.

**Rejected: the shipped part running beside every replacement, checking it at each key.** It doubles the work on the typing path for something the kept
calls give when it is needed. **Rejected: recovery copies written by the kernel.** It would need the kernel to know what a document is.

## 4. Marc's questions of 20:43

- **With each part in a compartment of its own, do we need "untrusted extensions"?** No. There is one kind of part. What the person chooses at approval is the list and the kind of compartment. (Marc's question said "sandbox"; the first version of this page said "wall".)
- **Is my own code treated differently?** Not by the kernel. Only by what the approval offers first (section 12, question 2).
- **Is it back to "in the core, or in its own process"?** No. Outside the kernel does not mean a process. Nearly every part is in a compartment inside Racket.
- **Are they real system processes, or something lighter?** Lighter, for nearly all: a namespace, a custodian and a restricted language, in the same
  process. It is less secure than a process and much cheaper, and section 3.5 says exactly what it holds. A place is in between. A real process is kept for
  native readers and for code nobody vouches for.

## 5. Against the recommendation Marc approved

It is that recommendation, made exact. These points go beyond it or differ:

1. **"The first wall for nearly everything, including your code" needs a rider** (the recommendation's word for the compartment inside Racket). It holds only code in the part language. A file of ordinary
   Racket with foreign calls cannot be held to a list inside the process by anything. So "no labels" is true, but a part with the `full` grant has a compartment
   with the door open, and the prompt has to say that.
2. **A second opening the recommendation did not name:** code on the window's thread (`view elements`).
3. **Heavy work goes to a place**, as recommended. Lighter work beside typing runs on ordinary threads for now (3.5).
4. **Calls on the typing path may have to run on the kernel's thread** (3.6), which is a weaker compartment for those few calls. Only if the study says so.
5. **Your own code does not get everything by default.** The recommendation said "you can give it everything with one approval". Section 12, question 2,
   proposes that a file of yours starts with every grant but `full`. This is the one point where the proposal goes against what was approved, and it is
   yours to refuse.
6. **A place is not a compartment of its own kind.** It adds a separate heap to the compartment inside Racket. It is listed as a kind because the part's code sees the
   same difference: only written values cross.
7. **The kernel holds the documents**, as written again on 2026-12-26 (3.12). Undo stays a command a part can offer.

## 6. Against the current design

**The same, and why.**

| Kept | Why a design from the goals arrives there |
|---|---|
| Immutable values and one recorded change | It is the only way that killing a part, undo everywhere and background work are all safe at once. A value that cannot be changed can be held by the kernel and read by a part |
| Names looked up at each use, with scope | It is what makes Emacs changeable, and the scope rule is how a mode beats a global key without code |
| Text of every value, and commands on what is on screen | Marc's goal, word for word |
| Commands ask before they run; the loop never waits | Stop needs a free loop |
| The text is the document; tables are part of it | One position for every place (3.8) |
| Grants as values; data on disk never evaluated | No access without the value; opening a file runs nothing |
| Most parts in one process | The cost of a process at each key, against what an office worker gains from it |

**Different.**

| Today | Proposed | Gain |
|---|---|---|
| Four layers; power by whose code it is | One kind of part; power by its list | Trying another picker no longer means trusting it with every file |
| Shipped parts are the kernel's own code | Shipped parts are loaded like any other | Every one can be turned off, replaced or patched |
| Trusted code is not confined at all | Every part is in the part language unless it asks for `full` | A mistake in a built-in, or in Marc's own file, reaches only its list |
| The kernel has the store, undo, the text kind, settings, key names | The kernel holds the documents, names, and Stop. Settings, keys, and a feature’s kind stay parts | A document stays when a part is ended. A feature can still be replaced |
| A confined part can wrap, call and read too much (#936, #937, #919, #918) | Closed by three rules (3.4), not by four repairs | They cannot come back one at a time |
| Edit as Text applies only on Apply | Open: whether a span applies when it is left | A list is edited as a cell is |
| The kernel's own undo; Rally's left open (entry 17) | A history part, which as shipped uses Rally's history with one queue for each part | Undo can be replaced; the Undo key takes back the person's steps and not a part's |
| Hostile code "in a process, later" | The same, as one of three settings of one thing | No second design for strangers' code |

## 7. Against Emacs

| | Emacs | This design |
|---|---|---|
| A thing on screen | Characters with properties | A value, its text, and the way between them |
| A change | Any code changes anything | One recorded step: undo, history and Stop work everywhere |
| A package | Has all the power of the person | Has its list, shown and revocable |
| A package that hangs or fails | Hangs Emacs; may leave state broken | Is ended; the shipped part takes over; documents are untouched |
| Replace a built-in | Redefine its functions | Give its names to another part |
| Slow work | Blocks, mostly | Never on the typing path |
| .docx files, real tables | No | Yes |

**Where Emacs still wins.**

- **Decades of packages.** Nothing here answers that.
- **Any function can be redefined in place**, inside any package, at once. Here a name can, and the inside of a part takes a patch, which is a copy of the part.
- **Its own core can be changed while it runs**, in Lisp. This kernel is closed: it can be read, and changed by building Rackmac again. It is smaller
  than it was, though: how a document is committed and how undo works are now parts.
- **Advice needs no permission.** Here going round another part's command needs the `wrap` grant. For the person's own code that is one approval.
- **Nothing ever asks.** Here a new part shows its list once.

**Which of these are compromises, and which are unfinished.** A closed kernel, immutable values, and a module language are Racket. A grant, a compartment, and asking once are safety. Redefining any function in place, and a shipped feature a person can copy as the part's own code, are the design in §3.3 and §3.10. Where the tree still loads a part that only calls shell code, that is unfinished, and §7 does not count it as a compromise Racket requires. A person's own code starts without full. Whether an edited span applies when it is left is still open.

## 8. Where this design is weak

1. **The compartment inside Racket is unproven.** It rests on a restricted language that has to be right, in a runtime that was not built as a security boundary.
   The old core failed at exactly this. On 2026-12-26 the loader attack tests passed (82) and the documents and undo replacement tests passed (8, and two properties) (#1052). The process compartment is still refused at load.
2. **Three costs were unmeasured** and now have first numbers (section 16): entering a part at each key is cheap; loading thirty shipped parts took 34 ms
   in the study, from kept compiled forms only (56 to 58 ms in a new process with the real loader, KERNEL.md §9.4); and compiled parts cannot be declared under a weaker inspector, so the kept forms
   must lie where no part can write. **A part's own thread that never rests** is under no deadline and slows every call (section 16).
3. **Two grants make the compartment mostly a name:** `full` and `view elements`. If most useful parts need one of them, the design has gained order and
   replaceability but little safety. The editor pane and the picker will need `view elements` from the first day.
   Rally's owners keep apart whose view is whose, and hold no one to a grant (section 14). So for these parts the compartment is the list of names Rackmac passes on, and has to be kept right by hand.
4. **Writing a part costs more than writing Emacs Lisp:** a restricted language, values instead of globals, changes instead of assignment. Working out
   the manifest and a good template are what keep that small.
5. **A closed kernel can be wrong.** What it gets wrong, nobody can fix from outside.
6. **It is a second start within a week.** The kernel was specified on 2026-12-21. This keeps most of it, but the loader, the owner and the registering
   code change, and the shell is loaded differently.
7. **"One recorded step" is now a promise of a part.** The kernel can see that there is one provider of documents, chosen by the person, and that no
   other part writes its cell. It cannot see that the provider records every step honestly. A faulty replacement can damage documents, which no part
   could before. The copy from before and the kept calls (3.12) bound the loss; they do not prevent it.
8. **Stop takes back less by itself**, and a key crosses more parts (3.6). Both are costs of moving documents and undo out, and the second is unmeasured.
9. **Undo history may not survive a replaced history part** that does not read the shipped form. The documents always do.

## 9. What survives, and what goes

From the documents and the list of files. The code was not read line by line.

| | Lines | What becomes of it |
|---|---|---|
| `rackmac-kernel` | about 4,100 without tests | **Stays in the kernel**: documents, registry, resolver, commands, loop, tasks, Stop. **Reworked**: `invoker.rkt`, `loader.rkt`, `register.rkt` and the owner, from layers to parts and grants. Settings, keys, and a feature’s kind stay parts. The kernel’s own file stays. `trusted-only` goes |
| `rackmac-shell` | about 2,200 | Expected to stay, with each module a part with a manifest, loaded by the loader and not required. Not read, so how much each has to change is not known |
| `rackmac-docx` and `rackmac-markdown` (the flow, lens and slides packages were not counted) | about 19,000 | Stay as libraries with no part of the editor in them. The 1,800 lines of `rackmac-docx` that edit the old model are rewritten, as already decided (entry 20) |
| The old core, `rackmac/` | about 48,500 | Goes at the cut, as decided. Its features come back as parts |

| Document | |
|---|---|
| PRODUCT, DATA-IDIOMS, RICH-TEXT-DESIGN | Stay |
| ARCHITECTURE | Rewritten round the eight concepts |
| KERNEL | §9 (owners) is rewritten; §3.6 and §3.7 move out, and so does what it says of the store, transactions and history, which become the documents and history parts; the rest stays |
| TRUST | The layers go (§3, §4, §6, §7). The manifest, the broker, the paths and the part language stay, and now hold for every part |
| SERVICES | A service stays a contract, a name and a default. §5, who may provide one, becomes "a part with that grant" |
| PRESENTATIONS | Stays, with spans as the contract and §7.5 changed |
| RALLY-REVIEW | Stays, but for its paragraph on trust |
| FREEDOM-AND-TEXT | Taken up into this page |
| DECISIONS | New entries would replace 1 (the layers) and 5 (own code), amend 11 (Run Selection), 12 (Apply) and 13 (who wins), and settle 17 (undo). 19, 20 and 21 stand. The carried-over decision of 2026-12-19 that crash recovery is core is amended: the rule is the kernel's, the writing is a shipped part's. Entry 22 records the adoption |

## 10. What it needs from Rally

**Checked on 2026-12-29 against Rally 0.41.1: all that this section asked for is there, but for footnotes (row 5).** Section 11 says which release has what.

| | What | Why | When |
|---|---|---|---|
| 1 | **The sandbox for a child process** (rally #414), on macOS, Windows and Linux, beside `launch-worker` | Without it the `process` compartment holds a crash and not an attacker, so Rackmac cannot offer parts nobody vouches for, nor a safe reader of strangers' PDFs. With a security review | **Here** since 0.19. The `process` compartment is Rackmac's to build (#911) |
| 2 | **Tables, grids and paragraphs**: tables in the text (#363) with the table rules as plain functions, an editor and a grid in views as data (#407), paragraphs (#405), typing measured on Windows and Linux (#406) | Word, tables in notes, and panels in a compartment | **Here**, in 0.11, which Rackmac runs on |
| 3 | **More kinds of view as data**, over time: a tree, tabs, a split, a picture, and a list whose rows arrive late with a second column | Each kind lets more parts do without `view elements`, and so go into any kind of compartment. With the last, the picker could be data | In part **here** (rally #434, #416). A tree, tabs and a split are not asked for: no part waits for them |
| 4 | **Views under an owner** (rally #411), so that an element cannot reach the whole window (section 14) | A part that draws its own controls is held to its own view by Rally too, and not only by the list of names Rackmac keeps. It guards against mistakes and not against an attacker, and gives no grants: those stay Rackmac's | **Here** since 0.16, and not used yet (#1063) |
| 5 | **Pages**: the paged view of the same text, with headers, footers, footnotes and printing (rally #436) | The fuller word processor Marc asked for. Printing and writing PDF with headers, footers and page numbers are in 0.11 already | **Here** since 0.21, with sections since 0.41 (rally #621), but for room at a page's foot (rally #520) |
| 6 | **An element type's own code under the invoker, and a way to end it** (rally #412) | A part that draws its own controls and hangs can be ended | **Here** since 0.16. Rackmac keeps its own way (#940), which counts only the part's own time and also covers what a part computes and presents |
| 7 | **`rally-text` as something a program may require by itself** (rally #413). Rally's table of public names calls it internal, reached through `rally/editor`, which loads the text view | The documents and history parts need changes, history and rich text with no window (the kernel itself no longer needs any of it). It works today by path, because Rally is a folder inside Rackmac | **Here**, in 0.11, as `rally/text`. Decorations and plain edits since 0.12 (rally #475) |
| 8 | **Recovery copies without a window**, in `rally/platform` (rally #415) | Then recovery copies could be written with no window loaded (3.2), and the workaround of #943 goes | **Here** since 0.12, and the workaround went |
| 9 | **Details of Word and Excel**: line spacing of one paragraph, tab stops with leaders, paragraph borders, and indents that follow the zoom (rally #477); frozen columns, and a cell whose edited text differs from the shown one (rally #481) | Memos and workbooks that look as in Office, and formulas edited in their cell | **Here** since 0.12 and 0.25 |

### Whose work it is

_Worked out on 2026-12-29 with the Rally project. Rally is a toolkit: it knows nothing of Rackmac, of file formats, of grants or of Word's rules._

**The rule.** Rally does what any program with text, tables or views would need, and what only it can know, such as how high a text is. Rackmac does what a file says and means,
who may do what, and what a person is asked. A request to Rally names the general half only.

| | Rally | Rackmac |
|---|---|---|
| Tables (rally #628) | Row heights, where words stand in a cell, an indent, kinds of line, the margins of one cell, the colour of the guide | Reading them from the file, units, and which style wins |
| High headers (rally #629) | Measures the header and moves the text of that page | Which header a page has |
| Sections (rally #621) | Parts of a text with paper, margins, header, footer and page numbers of their own | Word's kinds of section, "same as previous", how a page's number looks |
| Headers edited in place (rally #622) | A text in the margin with a caret, which reports its changes | Which sections share it, and what an edit does to the others |
| Footnotes (rally #520) | Room at a page's foot that is tied to a line | The note, its number, mark and separator, endnotes, Word's rules |
| Shapes beside or over a text (rally #537) | A picture at a distance from a line or the page's corner, and rows that leave room for it | What a file's anchors mean |
| Cells of a sheet (rally #623, #639) | Kinds of line, an indent, a drawing by the program | Excel's rarer lines, and which cells have a comment. Rackmac draws ### for a number without room, and the mark of a comment, itself; Rally has both since 0.41 (rally #515, #500), and they can be taken up |
| The clipboard (rally #517, #634) | Asks the program before an element takes a paste, and lets a program hear what is copied | Who may read it, what the person is asked, and keeping the direct calls from parts |
| Views from a part (rally #411, #412) | Whose element it is, and how far it reaches in the window | Grants, deadlines, reports, and turning a part off |

**Rackmac's alone, and never asked of Rally:** numbers of clauses, cross-references, citations, tables of contents, tracked changes as Word knows them; file formats; formulas and how numbers are shown;
grants and the questions they put; signing; keys pressed in a row (`rackmac-shell/keys.rkt`); the look of each level of heading (`rackmac-parts/markdown/look.rkt`); loading a part again (3.10).

Asked before and now answered by the code: a text view does not say which value a plain range presents, and need not. The document is Rackmac's, so its kind
answers `objects-at` from the text's properties.

Not needed: the live loader, which stays private and is copied by the kernel. For a part with elements the shell can call `rally-reload!`, which is public
and keeps what the person typed and scrolled. A way to show a view from another process: `description-view` takes a signal, which Rackmac
can feed from a pipe itself.

## 11. Order of building

Each step ends in something that can be judged, and each is measured as it is built (3.6). The studies are small programs with no window. If one shows that a compartment does not hold the work stops there and it is reported before anything is built on it. The time a key takes is compared with the results before, and a cost worth removing is reported in the same way. PDF waits for Rally's sandbox, and the second part of the fuller word processor for its pages; everything else can be built on Rally 0.11. _Order changed on 2026-12-24 (DECISIONS.md, entry 25)._

| | Step | Ends in |
|---|---|---|
| 1 | **Five studies, without a window. Done on 2026-12-24; section 16 has what was found, and [ELEMENTS.md](ELEMENTS.md) has (e).** (a) What entering a part costs at a key. (b) Loading thirty parts, and compiled parts under a weaker inspector. (c) Attacks on the part language, starting from #851 to #856, and whether the weaker inspector stops the unsafe operations. (d) Replacing the documents part and the history part with documents open: the cells taken over, the history's queues, a replacement that fails, and going back to the copy from before with the kept calls played again. (e) The names `rackmac/elements` passes on, checked one by one against Rally's table of public names, those that take a file's path among them (`read-picture`, `register-font-file!`, `write-pdf`, printing), which need a `file` grant | Numbers, and the compartment as it will really be. Any of them can change section 3.5 or 3.6 |
| 2 | **Built on 2026-12-24, not tested. The kernel, reshaped:** parts and grants in place of layers, one loader, the three rules of 3.4, ending a part without #935, the kept cells and the kernel's own file; then documents, history, the text kind and settings as shipped parts | A kernel in which nothing is trusted by name and that holds no document |
| 3 | **The MVP: a notes editor that can be changed while it runs** ([DECISIONS.md](DECISIONS.md), entry 25). The shell as parts, each with a manifest: editor, menus, picker, panels, saving, the approval window. With them, what the MVP needs of steps 5 and 6: Find and commands in notes and the picker, and loading one's own command again. Not in it: .docx files, tables, the Library, strangers' extensions. **Begun on 2026-12-24, not tested:** the picker is a part (`rackmac-parts/picker`) and another can take its place (`studies/redesign/plain-picker`); the approval window and `--safe` are there; the Parts window lists the parts, turns them off, chooses who provides a service and withdraws approvals; and a command of one's own is made, loaded and loaded again from the Tools menu (`rackmac-shell/bench/own-command.rkt` goes through it without a window); the side panels, the outline and a panel of the person's folders of notes are parts (SERVICES.md §7.7); and the editor is one, with Find in it (`rackmac-parts/editor`, ELEMENTS.md, "The editor"). The rest is still the shell's own: the window, the approval window and Markdown with its look | Someone writes notes in it all day, replaces the picker and gets the old one back. **The tests run once, when it is assembled** |
| 4 | **The simple word processor**, after the study of the corpus: reading and drawing first, then the light editing of entry 19, with tables | Memos |
| 5 | **Text everywhere**, the rest: spans, `objects-at`, View as Text, editing a span | Find and commands on every surface |
| 6 | **Changing it live**, the rest: patches, the list of live changes. The schedule names this before extension development is called better than Emacs (#1050) | The freedom Emacs has, for the person's own code |
| 7 | **The common formats, to read:** CSV and Excel, pictures, PowerPoint (entry 26, [FORMATS.md](FORMATS.md)). PDF stands beside the steps, below | A colleague's file opens and looks right |
| 8 | **The cut** (DECISIONS.md, entry 36): the old core is deleted now, before the Library. The Library and the other ports follow | One core |
| 9 | **The common formats, to edit**, only what ordinary office work needs (FORMATS.md) | A colleague's file can be corrected and sent back |
| 10 | **The fuller word processor**, in two parts. First entry 19's group for contracts and policies, which needs no pages: cross-references, comparing, restrictions, Prepare to Send. Then pages, with Rally's (rally #436): margins, headers, footers, page numbers, breaks, footnotes | Contracts and policies as they will print |
| 11 | **The rarer formats, to read:** saved mail, RTF and HTML files, OpenDocument, old Office files, Apple's (FORMATS.md) | Few files are refused |

**Beside these: the process compartment** (#911), on Rally's sandbox (rally #414), which is there. Parts from people whom nobody vouches for wait for it, and no step does.
PDF did not wait: it is read by a program of its own (entry 34).

**Versions of a document** (#847) are built now, beside the steps, for notes, `.docx` and `.odt`. **The Assistant** (#969) comes after step 10 and PDF, with questions about the open
document first ([DECISIONS.md](DECISIONS.md), entry 29).

### Which Rally each step needs

_Worked out on 2026-12-24 by reading Rally 0.11's code and manual, its `ROADMAP.md` and its issues; nothing was tried. Rackmac has been on 0.17 since that night, which the column does not count. The numbers of the steps are those above;
the milestones on GitHub count from the MVP, so step 3 is milestone 1._

| Step | On Rally 0.11 | What waits |
|---|---|---|
| 3 MVP | All of it | Nothing |
| 4 Simple word processor | All of it, tables too. Clause and list numbers are counted by Rackmac | Nothing |
| 5 Text everywhere | All of it, with row text of our own | Nothing. Rally plans parts that would make it simpler (rally #409, #416, #446) |
| 6 Changing it live | All of it. The kernel has its own loader | Nothing |
| 7 Formats, to read | CSV, Excel, pictures, PowerPoint, with full screen | Nothing |
| 8 Library and ports | All of it, printing too | Nothing of Rally's. Previews that run a document are not in the plan, and need the process compartment (#911) |
| 9 Formats, to edit | Excel, pictures, PowerPoint | Nothing. A formula is edited in its cell since Rally 0.12 (rally #481) |
| 10 Fuller word processor | First part, and pages on the screen (2026-12-25) | Printing and PDF are there (2026-12-28), and footnotes at the foot of the page (2026-12-29) |
| 11 Rarer formats | All of it | Nothing |
| PDF | Reading, finding, copying and printing (2026-12-29, [PDF.md](PDF.md)) | Marking up and filling in (#961) |
| Other people's parts | Asking at first use, a record of where a part came from | Nothing of Rally's: owners (rally #411, #412) and the sandbox (rally #414) are there. The work is #1063 and #911 |
| A public release | Most of it | Accessibility (rally #399, #437) |

### When to take a new Rally

A release that is left out still costs: its changes come with the next one that is taken.

_This table is the only place in Rackmac's documents, milestones and issues that says which release of Rally holds what. Everything else names Rally's issue. When Rally's
order changes, change this table. The order is Marc's of 2026-12-25, as Rally's ROADMAP.md at 0.21 has it; it has no dates._

| Rally | Take it | For | What it costs here |
|---|---|---|---|
| 0.12 | Taken on 2026-12-24 (#978) | A formula edited in its cell (rally #481), decorations and plain edits in `rally/text` (rally #475), recovery copies without a window (rally #415), saves that survive a power cut (rally #442) | Little: five paths into `rally-text` went, and the workaround of #943 |
| 0.13 | Taken on 2026-12-24 (#984) | Speed and memory (rally #431, #447, #448, #450) | Nothing known |
| 0.14 | Taken on 2026-12-24 (#984) | Module paths that stay from then on (rally #455) | The one time they break: about 120 lines in 66 files. Mechanical |
| 0.15 | Taken on 2026-12-24 (#984) | Nothing by itself: code moves inside Rally | Nothing known |
| 0.16 | Taken on 2026-12-24 (#979) | Ending a stuck view, a view that belongs to its part (rally #411, #412), for #940 | Nothing changed here. The work is #940 |
| 0.17 | Taken on 2026-12-24 (#979) | Nothing the steps wait for. The tree for screen readers (rally #399), for #967 | Whether a sheet can be changed, and a picture's file name, are now told to that tree when they change |
| 0.18 | Taken on 2026-12-25 (#1000, #1004) | A very long line in a field, a label or a cell no longer ends the program (rally #504), the wheel over a table in a note (rally #505) | Little: cutting long texts where they are drawn went, and so did our own check of what a part gives a property |
| 0.19 | Taken on 2026-12-25 (#980) | The sandbox (rally #414): PDF, other people's parts. What another thread tells the window is no longer lost on a Mac (rally #511) | Little: the package takes the sandbox's program along on Linux and Windows. The work is the process compartment (#911) |
| 0.21 | Taken on 2026-12-25 | Pages in a text view, with headers and footers (rally #436), for pages in the word processor (#981); a scroll bar that goes by how high a text is (rally #467), which was to be 0.20: there is no such version. Footnotes are not in it (rally #520) | .docx and .odt documents are shown in pages since 2026-12-25 (WORD-PROCESSOR.md, section 7). Printing them waits for rally #524 |
| 0.25 | Taken on 2026-12-25 (#985) | Frozen columns (rally #478). Line spacing, tab stops, borders and backgrounds of a paragraph (rally #477), lists that count (rally #435), a general picker (rally #416), a window as one text (rally #446), pictures decoded in a process of their own (rally #445), tools for Claude Code (rally #441), for the Assistant (#969), and one editing core (rally #469, #470). There are no versions 0.22 to 0.24 | Little: a list and a grid copy by themselves now, which the panels, the slides and the sheets leave to Rackmac |
| 0.28 | Taken on 2026-12-28 with 0.31 (#982). There are no versions 0.26 and 0.27 | Look and accessibility on each system (rally #437, #438), borders of cells and long texts over empty cells (rally #484, #485), for sheets | Little: check boxes are wider and a Mac's controls 28 high, so the window's smallest height is 340 and no longer 260 |
| 0.29 | Taken on 2026-12-28 with 0.31 | Corrections to 0.28, fonts from a file by a public name (rally #522), turned words and clipped pictures (rally #491), `page-setup-dialog` (rally #561). A new set of native libraries | Little: our fonts use the public names now. Slides and charts turn words and pictures with it since the same day; SVG drawings do since 2026-12-30 |
| 0.30 | Taken on 2026-12-28 with 0.31 | Speed and memory (rally #490, #529, #530, #612) | Nothing |
| 0.31 | Taken on 2026-12-28 | Nothing by itself: code moves inside Rally | Nothing |
| 0.32 | Taken on 2026-12-28 | A key after words are struck with changes tracked no longer fails (rally #616). Page breaks inside a paragraph, headers with three parts, larger pages, printing at the paper's true size, lines of tables, the larger of two spaces between paragraphs (rally #611, #521, #524, #532, #531). A new set of native libraries | Nothing to move. The ways round what it corrected went (#981) |
| 0.33 | Taken on 2026-12-28 | What takes the place of a selection stays selected (rally #516), no scroll bar on printed pages (rally #610), Alt with an arrow key in a grid is the program's (rally #502), a settings file that cannot be read is kept (rally #489) | Little: our own ways of doing the first two went (#1011, #1058), and Alt+Down opens a cell's list (#960) |
| 0.34 | Taken on 2026-12-29 with 0.39. There is no version 0.35 | The licence texts in a package's `licenses` folder. A packaged program that has a door says so in its description (rally #527) | Nothing: Rackmac has no door yet (#969) |
| 0.36 | Taken on 2026-12-29 with 0.39 | Also the notices that Racket's own licence files leave out (rally #508). Turned pictures are cut at the turned box (rally #624), and a sign that has an emoji can be asked for as text (rally #534) | Little: our copies of those texts went from `tools/package/licenses`, and so did our own ways round the other two (#1059). A name typed without an ending gets one (rally #620), so a new plain text could not be saved as `Makefile` until 0.42 (#1066). The texts of Rackmac, its fonts and its packages are still put in by `tools/package/main.rkt` |
| 0.38 | Taken on 2026-12-29 with 0.39, which corrects it on Windows (rally #633) | A long text is made into pages while the window goes on (rally #630). On Windows the programs that a worker started end with it (rally #626) | Printing uses the first (#1061), and our own way of doing the second went. Tables (rally #628), high headers (rally #629), sections in the window (rally #621) and headers edited in place (rally #622) still wait (#1025) |
| 0.40 | Taken on 2026-12-29, with #1063 | The program is asked before an element takes a paste (rally #634) | Parts' views go under Rally's owners. It is not in Rackmac 0.8.0 |
| 0.41 | Taken as 0.41.1 on 2026-12-29 | Tables, high headers, sections and double lines (rally #628, #629, #621, #623); the look `error` is a red wave and leaves the letters their colour (rally #519) | Word's, RTF's and OpenDocument's tables show what they say of rows, cells and lines, and each section of a Word document is on its own paper. Our guess at the height of a header (`edge-height.rkt`) went. It is not in Rackmac 0.8.0. |
| 0.41.2 | Taken on 2026-12-29 | On macOS, checking spelling, reading the locale or moving a file to the trash could end the program (rally #664). 0.42 and 0.43 have that fault too | Nothing |
| 0.42 | Taken on 2026-12-29 with 0.47 | 330 names left `rally` for modules of their own (rally #472). A window in use takes less memory (rally #651). A file's name may go without an ending (rally #646) | The requires of about 100 modules, which Rally's tool changed. A plain text can be saved as `Makefile` or `LICENSE` again (#1066). What is made of a part's inputs is the part's by Rally itself (rally #645), so our own record of who made them went |
| 0.43 | Taken on 2026-12-29 with 0.47 | Names that stay linked to their things, and commands declared once (rally #647, #653) | Nothing. Not used yet |
| 0.44 | Taken on 2026-12-29 with 0.47 | Texts at the foot of the page (rally #520), and headers and footers edited in place (rally #622). A clipboard of our own (rally #517), a document that follows its file (rally #482), spelling without suggestions (rally #518) | Footnotes at the foot of the page, and headers, footers and footnotes edited there (#1025). Ours for the clipboard and for a renamed file went, the latter with its seconds without a recovery copy (#983). Spelling asks for suggestions only for the word that somebody asks about |
| 0.47 | Taken on 2026-12-29. 0.45 and 0.46 were not released | Pictures beside text (rally #537), drawings in cells (rally #639), diagrams (rally #642), and requests of a program's own at its door (rally #649) | The connection for Claude Code is on Rally's public modules (#1067), and a question about an offer goes away with the program that made it. The rest is not used yet |
| 0.48 | Taken on 2026-12-29 with 0.54. A new set of native libraries | Pages are drawn one at a time for the printer (rally #661). A worker's memory limit on Linux counts the memory in use (rally #660). A table may start before the text (rally #663) | The limit of about 47 pages when a PDF file is printed went (#1022), and so did the two settings that kept its program within the old limit (#1070). Tables of Word files from before 2013 stand where Word has them (#1071) |
| 0.49 | Taken on 2026-12-29 with 0.54 | An error says which line made the element, and whose code was at fault (rally #667) | Nothing |
| 0.50 | Taken on 2026-12-29 with 0.54 | Extensions that nobody vouches for, each in a sandboxed program of its own (rally #503) | Nothing. It is a possible ground for the process compartment (#911), and not looked at for that yet |
| 0.51 | Taken on 2026-12-29 with 0.54 | Nothing: a better manual (rally #674) | Nothing |
| 0.52 | Taken on 2026-12-29 with 0.54. A new set of native libraries | What screen readers say (rally #13). A question that goes when its reason does (rally #669), and requests that only read and are not for every reader (rally #670), for Claude Code | The question about a program goes when the program does, and reading the code of parts is no longer said to ask something |
| 0.53 | Taken on 2026-12-29 with 0.54 | Nothing: the Rally language (rally #597) | Nothing |
| 0.54 | Taken on 2026-12-29 | A sooner start (rally #681), pictures for font, size, color, highlighting, numbered lists and line spacing | `rally/startup` runs before the rest is read (#1079). The word processor's toolbar has pictures only, and Line Spacing too |
| 0.55 | Taken on 2026-12-29 | A new look, in the families of themes that Rally has; the accent is Rally's own unless a program asks for the person's. A packaged program no longer looks for Rally's libraries where it was built (rally's notes for 0.55) | Rackmac has the new look as it is. Nothing had to change |
| 0.56 | Taken on 2026-12-29 with 0.57. A new set of native libraries | Web pages in a window of their own (rally #673), more fills and masks (rally #658), pages side by side (rally #521) | SVG drawings have their masks and gradients from it since 2026-12-30 (#1003) |
| 0.57 | Taken on 2026-12-29 | The system's libraries are no longer looked for in the folder that a program was started in. A packaged program has its modules as files (rally #652). A table of records that sorts and is edited (rally #678). The scroll thumbs of a sheet can be seen | The TLS library, which Racket loads for Rackmac, is not looked for there either (`late.rkt`, and the kernel's door to the network). No part is given anything of the installed application, whatever was approved |
| 0.58 | Taken on 2026-12-30 with 0.60 | One change in a long list lays out and paints that row alone (rally #686) | Nothing |
| 0.59 | Taken on 2026-12-30 with 0.60 | Keys pressed one after the other, wherever Rally takes keys, and one switch for the shortcuts of a program (rally #691) | Nothing yet. Rackmac hears rows of keys itself (`rackmac-shell/keys.rkt`) |
| 0.60 | Taken on 2026-12-30 | A key in a long table no longer reads all of it (rally #694), and many cells that change at once are drawn fast again (rally #704). On macOS no library is taken from the folder that a program was started in | The packaged start no longer changes the process's folder itself, as Rally's does. It still loads Racket's module for Objective-C early, for files run with `--racket` |
| 0.62 | Taken on 2026-12-30 with 0.66 | 130 names are stable. `choice` and `radio-group` work with values and not positions (rally #699), and a command that is off can say why (rally #697) | Rackmac's choosers give values. The menus and the toolbar say why a command is off, by its `command-limit`, since 2026-12-30 |
| 0.63 | Taken on 2026-12-30 with 0.66 | Names in a text become the things they stand for (rally #698) | Nothing |
| 0.64 | Taken on 2026-12-30 with 0.66 | One declaration of a command for menus, things, scripts and assistants (rally #706) | Nothing. Rackmac's commands are the kernel's |
| 0.65 | Taken on 2026-12-30 with 0.66 | No full collection in the middle of a word, and on Linux only what changed is drawn again (rally #712, #709) | Nothing |
| 0.66 | Taken on 2026-12-30 | A screen reader hears that a line is a heading, VoiceOver reads the line before an announcement, and on macOS the keyboard goes on when a window closes (rally #717, #716, #723) | Rackmac no longer says headings, waits for VoiceOver (#1082) or brings the main window to the front after a question (#1083). The numbers of a Word file's paragraphs went with 0.67 |
| 0.67 | Taken on 2026-12-30 | A screen reader hears the number or bullet that is shown before an item, also a program's own (rally #727) | A Word file's numbers and bullets are no longer said by Rackmac |
| 0.68 | Taken on 2026-12-30 | The first letter after a file is opened waits less often for a full collection, and a letter in a text with many list items no longer goes over all of them (rally #702, #710) | Nothing |
| 0.69 | Taken on 2026-12-30 with 0.70 | Undo for a program's own data, and earlier copies of a file that saves itself (rally #730) | Nothing. Rackmac's undo and versions are its own |
| 0.70 | Taken on 2026-12-30 | A full collection is put off from the first input on, waits for a pause of up to 30 s, and memory held no longer grows while somebody types (rally #733) | Nothing |
| 0.71 | Taken on 2026-12-30 | A whole application from its parts, and a menu bar of its own for a window (rally #734) | Nothing. Rackmac's windows, files and menus are its own. What else could be taken from Rally, and what stays, is in [RALLY-USE.md](RALLY-USE.md) |
| 0.72 | Taken on 2026-12-30 | A letter typed soon after something large was opened no longer waits for a collection of memory (rally #745) | Nothing |
| 0.73 | Taken on 2026-12-30 with 0.74 | A step of resizing a large window takes about a third of the time, and tables, texts and lists scroll faster (rally #746, #747) | Nothing |
| 0.74 | Taken on 2026-12-30 | A letter in a long formatted text shows sooner (rally #735). A door gives other programs its windows only when the program says so (rally #736). Full-text search and web page windows are packages of their own (rally #737) | The Claude Code connection says that its clients may read the window and not use it, as before. Rackmac uses neither of the two packages |

Marc decided steps 3, 4, 7 to 11 and their order ([DECISIONS.md](DECISIONS.md), entries 25, 26 and 33), with PDF waiting for the sandbox. The places of 5 and 6, the split of step 10 and when to take which Rally are Claude's choice.

## 12. What Marc decides

| | Question | Recommended |
|---|---|---|
| 1 | **Adopt this as the design**, in place of the layers of trust: one kind of part, grants, three kinds of compartment, shipped parts loaded like any other? | Yes. It is what you approved at 20:43, made exact |
| 2 | _Decided on 2026-12-29, otherwise than recommended: [DECISIONS.md](DECISIONS.md), entry 46._ **Your own code:** does a file of yours start in the part language with every grant but `full`, and get `full` only when you say so for that file? Today it gets everything after one approval (entry 5) | Yes. You lose nothing you ask for, and a mistake in a small command reaches less. "Full access" stays one click |
| 3 | **May a part build Rally elements**, with a grant that says it can hang the window? The other way is views as data only, and then the editor and the picker cannot be replaced | Yes |
| 4 | **Does the shipped history part use Rally's undo**, with a queue for each part? Entry 17 left this open. It matters less now, since another history part can be put in its place | Yes. One undo to maintain, and Undo then takes back your steps and not a part's |
| 5 | **Does an edited span apply when you leave it**, as a spreadsheet cell does, with Apply only for many at once? Entry 12 says always Apply | Open. Marc said his earlier answer was a guess, because the question was not explained |
| 6 | **Does Rally's sandbox get a release?** Rally decides its own plan, and you decide Rally's | **Answered by Marc in Rally's plan, 2026-12-24:** yes, one of its own, with a security review. Until then Rackmac takes no parts from strangers and reads no PDF ([FORMATS.md](FORMATS.md)) |

**Answered on 2026-12-24.** Question 1 was answered then with documents and undo outside the core. On 2026-12-26 the design was written again: the kernel holds the documents. Question 3: yes, and until Rally has #411 and #412 only shipped
parts and Marc's own code draw their own controls. Rally has both since 0.16, so that condition is met. They hold back mistakes and not an attacker, so for a part that nobody
vouches for the answer stays a view as data, in a process of its own (#911). Question 4: Rally's undo is the shipped one, chosen by Claude and not decided by Marc (3.12). Questions 2 and 5 wait for their step, and question 6 is answered in Rally's plan.

**Earlier questions still open, and the answer this page assumes.** None of them is decided by it.

| From | Question | Assumed |
|---|---|---|
| FREEDOM-AND-TEXT §11, 3 | May your code patch a definition inside a part? | Yes (3.10) |
| 4 | Can saving be replaced, with the shipped recovery copies beside it? | Yes (3.2) |
| 5 | Can the window's arrangement be replaced? | Yes, by a part with `view elements` |
| 6 | May parts build on each other through names? | Yes, and only that way (3.3) |
| 7 | Does copied text leave out words marked as deleted? | Yes, unchanged |
| This page, 3.12 | Is a replacement for undo on trial, with the copy from before kept, until you accept it? | Yes |
| RALLY-REVIEW §7, 3 | PRODUCT.md's words for tables in notes | As written there |
| 5 | Do settings pages, Explain and recording wait to be services? | Each is a part from the start, since a part costs only a manifest. A service's contract still waits for a second provider |
| 6 | An editor in a part's panel: who, is it a document, which keys | As proposed there |
| 7 | May scripts reach Rackmac through Rally's door? | Off until the person turns it on, read-only first, and a grant of its own. Built for Claude Code without any request that acts: [CLAUDE-CODE.md](CLAUDE-CODE.md) |

## 13. What was checked in the Racket 9.3 reference

| Claim | Found |
|---|---|
| A security guard covers files, the network and links, and is asked when access begins; a port already open stays open | Yes (§14.6) |
| A thread cannot widen its own guard: a parent's checks always run | Yes (§14.6) |
| A custodian's memory limit is checked after a collection; memory is charged to the thread's custodian; accounting is available outside CGC | Yes (§14.7) |
| Under a changed code inspector, compiled code loaded by the default handler is not runnable | Yes (§14.10) |
| A module cannot require a module declared under a weaker code inspector | Yes (§14.10, since 8.1.0.8) |
| Protected exports need a controlling inspector | Yes (§14.10) |
| **The unsafe operations are all protected exports** | **Confirmed by a run on 2026-12-24 (section 16):** code under a weaker inspector that names `unsafe-car` or `unsafe-vector-ref` is refused with "access disallowed by code inspector to protected variable", and foreign calls, programs, the network and places are refused too. Before that: not confirmed. `ffi/unsafe` protects some of its exports by `protect-out`; `racket/unsafe/ops` re-exports a primitive module, and the reference does not say on that page whether it is protected. TRUST.md §11 assumes it. The allow-list must carry the weight until study (c) settles it |
| Racket's sandbox may be escaped through a flaw in Racket or an installed library, and the manual advises system-level protection as well | Yes (§14.12.1) |
| Places are separate instances of Racket in one system process, with separate collection; messages are copied, except a few shared kinds | Yes (§11.5) |
| Parallel threads exist (`thread #:pool`), share memory, and belong to a custodian | Yes (§11.1) |
| Shutting down a custodian under a running parallel thread can stop Racket 9.3 for good | From Rally (rally #396), not from the reference |

## 14. Checked against Rally's code

_Written before documents and undo left the kernel. Where a row below says the kernel or the store holds the history, the filters or the grouping of keys,
read the documents part and the history part (3.12). What was found in Rally is unchanged._

Read on 2026-12-23, nothing run. **Released:** 0.9 (tag `v0.9`, `ad00336`). **In development:** 0.10, whose code is merged into `develop` (`8c543ea`) with no tag
yet and its seven issues still open. **0.11:** only the rich-text model is written, on the branch `claude/project-thread-vcscsi`, six commits past `develop`,
with no view; #105, #405, #406 and #407 are not begun. **Planned with no release:** pages, which are a section of #363, and the sandbox for a child process,
for which Rally's tracker has no issue at all.

### What fits as designed

| The design relies on | In | Found |
|---|---|---|
| Changes and one history for any value, with a queue for each source | 0.9 | `rally-text/history.rkt` and `change.rkt` need only `racket/base`. A history is an immutable value, so it sits in the store like any other. A source is any value, so a part's name serves. `data-changes.rkt` has changes for lists, tables by key and several parts side by side, which a .docx document with headers needs |
| A text with properties as one value | 0.9 | `document`, a rope and a property set, with its change. The text view takes it and reports each edit as a transaction; `#:change` takes the program's edits |
| Tables as part of the one text, as plain functions | 0.11, on its branch | `rich-text.rkt`: a rich text is that same document; `keep-tables-whole` and the table commands take a document and give a change, with no editor state and no window. It is what Rackmac asked for |
| Views as data, from another place | 0.9 | Eight kinds. `render-view` takes a description or a signal of them, so Rackmac can feed one from a process itself |
| A callback runs as the part that gave it | 0.9, in part | A queued thunk and a timer run in the settings of the code that gave them. A window's callbacks run in the settings of whoever opened the window, which is the shell. So `rackmac/elements` wraps each callback a part gives. Not as the kernel's owned procedures are, which run on a thread of their own: these stay on the window's thread, so a late one is only reported, and the third in a minute turns the part off (KERNEL.md §9.7) |
| A worker process with a memory limit | 0.9 | `launch-worker` in `rally/platform/processes`. It holds a crash, not an attacker |
| The window's arrangement as a value | 0.9, more in 0.10 | The dock takes a layout and reports edits |
| Reloading with what was typed kept | 0.9 | `rally-reload!`, public and marked as able to change |

### Where Rally works against the design

| | Found | What has to change, and where |
|---|---|---|
| 1 | **No compartments inside a window.** `rally/element` gives any element its parent and root, the accessibility tree of the whole window, a hook on every key, and the functions that send keys and run actions. Styles and the theme's source are set for all | **Rackmac:** `rackmac/elements` instead of Rally's modules, a clipping container, the prompt in its own window (3.9). **Rally:** views under an owner (rally #411), released in 0.16. Rackmac uses it since #1063 |
| 2 | **A part's drawing code cannot be ended.** A type's layout, paint and event code is not called through the invoker, and the watchdog only writes a report. Since Rally 0.16 both are otherwise (rally #412) | **Done on 2026-12-24** (#940): the kernel breaks the part's own code off after 2 seconds. Stop has an exception (3.7) |
| 3 | **An editor state is a second extension system.** It has its own fields, filters, listeners and undo, as procedures inside the value | **Rackmac:** the store holds the document, never the editor state; parts get the kernel's filters and not Rally's; the pane sends Undo to the kernel. No change in Rally |
| 4 | **Typing shows in the view before the kernel has seen it.** The view applies a key itself and then reports it | **Rackmac:** as [RALLY-REVIEW.md](RALLY-REVIEW.md) §4 has it: the pane waits a few milliseconds for the kernel inside the same turn, so a filter such as Track Changes shows no flicker. That wait is code of a part holding the window's thread, within its deadline. The pane can do it in a transaction filter of its editor state, which Rally runs before the view applies the key |
| 5 | **An editor in a view described as data will not be a document** (#407, not begun): plain text and style names, edits as replacements, undo of its own | **Accepted.** One text for everything holds for documents. The panel of a part in a place or a process has a text box, as RALLY-REVIEW.md proposed |
| 6 | **Recovery copies need a window**, through Rally's documents module | **This page:** 3.2 corrected |
| 7 | **`rally-text` is internal by Rally's own table** | **Rally:** rally #413 |
| 8 | **Grouping of typed keys into one undo step** is in the editor state's undo, not in the history | **Rackmac:** the kernel keeps its own grouping. Small |
| 9 | **The time a key takes is measured on the Mac only**, and the Windows host's issue (#54) is open. Most of the people Rackmac is for use Windows | Nothing in the design. It is the largest risk outside it, and #406 is in 0.11 |

### What it does to the design

The shape stands: parts, grants, compartments, a kernel of mechanism, one text. Rally fits the kernel better than expected, since changes, history and rich text
are plain values with no window. It fits worst where a part draws its own controls. There Rally gave no compartment at all when this was written, and the compartment is what Rackmac leaves
out. Its owners, since 0.16, are a second net against mistakes. The editor pane, the picker and the dock are such parts, so for them "replaceable" holds and "held to its list" holds only against mistakes.

## 15. What of Rally Rackmac should not use, and what would change that

_Rows 1 to 4, 6 and 8 are answered: Rally has released what they asked for, by 0.25. Row 9 is not planned there and not needed here, since the kernel has its own loader. In row 1 Rackmac still passes on names
one by one, since an owner carries no grants._

The most important first. "Filed" is the issue in Rally's repository, of 2026-12-23, with no release set. In rows 4, 6 and 9, "the kernel has no
window" now reads "the documents and history parts load no window": the kernel itself no longer requires Rally at all.

| | Part of Rally | Why not | What Rally could do | Better for other programs? | Worth asking | Filed |
|---|---|---|---|---|---|---|
| 1 | **Rally's own modules for elements, handed to a part** | Any element reaches the whole window: reads it, sees keys, sends input, changes others' elements | A view under an owner, whose elements cannot reach past it and whose callbacks are told apart | Yes: any program with plug-ins | Yes. It is the largest gap | #411 |
| 2 | **An element type's own layout and paint as a safe place for a part's code** | Called directly, and nothing can end it; Stop is not seen | Those hooks through the invoker; a watchdog that calls the program | Yes: also a developer whose paint loops | Yes | #412 |
| 3 | **The child process as a compartment against attackers** | `launch-worker` limits memory only | A sandboxed worker on the three systems | Yes: previews of files, plug-ins | Yes, before other people's parts | #414 |
| 4 | **`rally-text` through `rally/editor`** | It loads the text view; the kernel has no window. By path it works, unpromised | A facade or package with no window | Yes: servers, tools, tests | Yes, cheap | #413 |
| 5 | **The editor state's own fields, filters, listeners and undo, for parts** | A second extension system beside the kernel's, as procedures inside the value | Nothing. It is right for a program with no kernel of its own | No | No. Rackmac uses the document and the plain functions | |
| 6 | **Rally's documents and document set, as the kernel's saving** | They need a window. Fine in the shell, where they are used today | Recovery slots in `rally/platform` | A little | Small | #415 |
| 7 | **Rally's settings file as Rackmac's settings** | One table by key for the whole program, with no scope and no undo. Rackmac's settings are a document | Nothing | No | No. The shell may still keep its file there | |
| 8 | **The kit's command palette** (set aside before) | Actions only: no second column, no late rows, no steps, no commands on a row | A picker, of which the palette is one use | Yes: quick-open, search lists | Yes, not urgent. Until then Rackmac builds its own from Rally's parts | #416 |
| 9 | **The live loader** (set aside before) | Private, and its public entry loads elements; the kernel has no window | The loader as a library about modules, with Rally's rules on top | Yes, beyond Rally | Yes, low. Until then the technique is copied; `rally-reload!` serves parts with elements | #417 |
| 10 | **The editor in a view described as data, for a document** (#407, not begun) | Plain text, replacements, its own undo | Edits with properties; undo left to the author | Some | As a comment, not for 0.11 | Comment on #407 |
| 11 | **A place as the compartment for code nobody vouches for** (`place-view`) | A place is the same process | Nothing: `render-view` takes a signal, which Rackmac feeds from a process | | No | |
| 12 | **Parallel threads for a part's work** | Ending one can stop Racket 9.3 for good | Nothing: it is Racket's fault, and Rally's #396 has it | | No | |
| 13 | **Names that take a file's path** (`read-picture`, `register-font-file!`, `write-pdf`, printing) | They would go round a part's `file` grant | Nothing: `read-picture` takes bytes and ports too | | No. In `rackmac/elements` `read-picture` takes bytes only, `write-pdf` and `write-picture` give bytes, and `print-pages!` is left out. `register-font-file!` is not public | |
| 14 | **The door for scripts, open by default** | What comes through it acts as the person | Nothing: it is off unless the program opens it | | No. Off until the person turns it on | |

Everything else Rackmac should use as it is: the text view, the history, rich text, lists, trees and grids with their sources, the dock, views as data, the
forms and the rest of the kit, the platform services, printing and the clipboard's forms.

## 16. What the studies found

Run on 2026-12-24 on this Mac, Racket 9.3, with no window. The programs are in `studies/redesign/`. They use a stand-in for the part language with about
250 names and five libraries, and the pinned Rally's text library. **None of it is proof.** The attacks are the author's own, the stand-in is smaller than
the real language will be, and nothing ran on Windows or Linux, drew anything, or had tables.

**Speed** (section 3.6 has the table). A crossing costs 0.002 to 0.003 ms, and 0.005 ms with the deadline's watcher. Documents and undo outside the kernel
cost 0.01 to 0.03 ms a key. That is a floor: the measure had no watcher for the deadline and the parts were not in the part language. The rare long keys, up to
126 ms a few times in ten thousand, came either way. They are probably pauses of the garbage collector: in a later run that recorded it, the one key over
0.4 ms had a collection in it. That is one key, so it is not settled.

**Does the compartment hold?** 43 attacks on the language, and 12 on the second nets by each of two paths; all held, one of them late.

| Tried | Result |
|---|---|
| Reader code, `#lang` and compiled code in the source (#851) | Refused when read |
| Requiring `ffi/unsafe`, `racket/base`, `racket/system`, a file, `for-syntax`, `only-in`; `#%require` directly and from a macro; submodules (#854) | Refused when compiled |
| `eval`, `dynamic-require`, the namespace, the custodian, the guard, the inspector, files, the environment, `exit`, phase-1 code (#856) | Unbound: the name cannot be written |
| Structs whose printing, equality or waiting runs their code in the caller | Refused: the language has no struct properties |
| Endless loops, also ones that catch everything; recursion without end; waiting for ever; a clean-up that never ends | Ended at the deadline or the memory limit; the caller went on |
| Threads without end, each one busy | Ended, but **late: at 212 ms for a deadline of 100 ms.** The busy threads took time from the watcher itself (point 4) |
| One long primitive: a huge power, a regexp that backtracks | Ended at the deadline, on time |
| One allocation of 1.6 GB; a number of a hundred million digits | Refused by the memory limit before it was made |
| **With all of Racket as the language**, as if the allow-list had a hole: files, programs, the network, foreign calls, unsafe operations, a place, `exit`, a guard of its own | Each stopped by the guard or the weaker inspector by itself, from source and from a kept compiled form alike. Files, programs and the network by the guard; foreign calls, unsafe operations and places by the inspector, when the part is compiled. Not tried: a foreign library that is already loaded and is found by name while running; there the guard was what stopped it |

**What it showed about building the compartment.**

1. **A part is compiled outside its guard and run inside it.** The expander reads compiled libraries while it works, and the guard refuses that. It is
   safe because a part has no phase-1 code: only its language's macros run then. Libraries are loaded under the loader's own inspector, as `racket/sandbox` does.
2. **A kept compiled part must be declared under the loader's own inspector.** Under a weaker one Racket refuses it, because ordinary macros (`for`,
   `match`) expand to unsafe operations and to names their library does not export. So the weaker inspector checks a part's source when it is compiled,
   and after that the kept form is trusted. It has to be kept where no part can write, under the hash of its source.
3. **Compiling at the start is far too slow:** 68 ms for a part of 200 lines, 2 seconds for thirty. From kept forms it is 1.1 ms a part, **34 ms for
   thirty**, before any file is read or hash checked. Parts can be loaded when first used, if that turns out to be worth it.
4. **A part's own thread that never rests is under no deadline.** A call into another part went from 0.005 ms to 0.08 ms with one such thread and to
   0.65 ms with nine, and busy threads made a deadline fire late. The same would delay the loop that sees Stop. So a part does not make threads by
   itself: the kernel gives them out, counted and with a budget.
5. **What crosses must be inert.** The language gives no struct property, and that is what keeps a returned value from running code in the caller. A
   library on the list that brings a generic interface (`racket/set` does) brings such a property back, so each library is read for that before it is listed.
6. **The part's standard input and `exit` have to be closed** by the loader. Both were open at first.
7. **The cell's swap must try again:** `box-cas!` failed on this Mac with nothing changed.

**Replacing documents and undo with documents open.**

- Both parts were ended without being asked for anything. New instances took the cells over in 10 ms, loaded from source, and undid all 510 steps, 500 of
  them made by the parts that were gone.
- A part with a copy of the text library of its own does not recognise the history. The library has to be attached once for all parts.
- A history whose queue was a part's closure went on recording and undoing after that part was ended. The queue has to come from a library that is no part (3.12).
- A faulty documents part on trial, 1,000 keys, then going back in 7 ms. When it wrote wrong characters, playing the kept calls again gave exactly the
  honest document. When it lost every third change, later keys had been made against a damaged text: 667 were recovered and 333 were refused and shown.
  That is the limit section 3.12 names.

**What it changes.** The shape holds. Points 2, 3 and 4 are new work for the kernel, and point 3 is the one number that is close to its allowance.

