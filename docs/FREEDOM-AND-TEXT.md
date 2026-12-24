# Freedom to modify, and text everywhere

_Design of 2026-12-23, on paper: nothing here is built or measured. **Marc decided questions 1 and 2 of section 11 on 2026-12-23** ([DECISIONS.md](DECISIONS.md),
entry 21). The rest is a proposal, and decided entries stay in force until Marc changes them. "Today" means the specifications and code on `3bb2fea`, read and not run._

**Marc's principle (2026-12-23):** the limits are "not about trusting other people it is about implementing a safe" architecture without giving up power, "like how HURD or
other microkenels Operating systems work where everyything runs in a user process which makes everything replaceable".

**Where this page departs from it:** it makes everything outside a small kernel replaceable, but does *not* put each part in a process of its own. Section 6 says why. Marc agreed
(question 2).

## 1. In short

- **The design goes half way.** It has a small kernel, services with a contract, and access handed over as values. But it gives access by *whose code
  it is*: trusted code gets everything, downloaded code little. A microkernel gives each part what *that part* needs.
- **The code does not go that far yet.** Every built-in part of the new shell runs as the kernel (section 3).
- **Proposed:** one way in for every part, shipped or not. It says what it provides and what it needs, gets that and no more, and can be replaced.
- **Inside one process this protects against mistakes, not against an attacker.** A real boundary is worth its cost in a few places (section 6).
- **Text:** every value can be shown as text by rule. Five gaps are listed, with a way to close each (sections 8 and 9).

## 2. Design or implementation?

The difference from Emacs is **mostly design**:

| | Emacs | Rackmac | Kind |
|---|---|---|---|
| A thing on screen | Characters, with properties a package may add | A value with a type, which can always be shown as text | Design |
| A change | Any code changes any state | One recorded step, which can be seen and undone | Design |
| Redefining | Every Lisp function, by its global name | What has a name in the registry. Section 5 opens the rest | Design |
| What code may do | Everything | What it was given | Design, half done |
| A part that fails | Can leave shared state broken | Falls back to the shipped part. Documents are in the kernel's value, not in the part | Design |
| Drawing, Word files, tables | Text display with images | Rally | Implementation |

## 3. The design against the principle

| A microkernel | Rackmac's design | The code today |
|---|---|---|
| The kernel is small, and holds mechanism and not policy | About 4,000 lines, with some policy in it (section 4) | The same |
| Every other part is outside it | Services and extensions are | **No.** The shell's modules are required directly and nobody sets an owner, so what they register belongs to the kernel |
| Shipped parts use the same way in as yours | Partly: built-ins are trusted, and may use internals | **No**, for the same reason. None can be turned off or replaced alone |
| A part holds only the access it was given | Only confined code | Confined code can also wrap a command (#936), run anyone's command (#937) and read all open documents (#919) |
| Every part can be replaced | Those in the catalogue of SERVICES.md | Keys, menus, toolbar, status, panels, and the kernel's asker, reporter and clock |
| A failed part is restarted | Three strikes, then the shipped default | The code is there. Unloading may freeze (#935) |

**Not replaceable today:** the editor's text pane, the window's arrangement, opening and saving, recovery, the session and the settings window. Not
yet built, and planned as services: the picker, Explain, recording.

## 4. What could leave the kernel

Judged by what each does. How far each move pays is to be seen when it is made.

| In the kernel now | Proposed |
|---|---|
| Store and commits; the registry and the rule for who wins; owners and the one invoker; handing out access and approval; the safe write of a file; the loop and Stop; the loader | **Stays.** Each is what the other parts are kept apart by. If a part could replace one, it could give itself anything |
| The text kind of document | Out, as a kind like any other. The kernel asks a kind how a position moves through a change |
| The settings kind and its reader | The kind goes out. Looking up a setting stays, since the choice of a provider is one |
| Grouping of undo steps | The rule goes out; the history stays |
| Recording and playing back steps | Out, to the recording service. That a run can be written as data stays |
| Names of keys; the richer looks of values | Out, to the keys service and the shell |

What stays closed can be read, and changed by building your own Rackmac. As with a kernel, that takes a restart.

## 5. The proposal

### 5.1 One way in, and access by name

Each part has a manifest: what it **provides**, what it **needs**. Shipped parts have one too, approved with Rackmac. TRUST.md §9.3 gets these kinds of access, beside
folders and the network:

| Access | Lets a part | Shown as |
|---|---|---|
| `provide` a service | Stand in for that one | "Replace the picker. It sees all you search for" |
| `wrap` or replace a named entry | Go round it, or take its place | "Change what Save does" |
| `call` another part's command or function | Have it run | "Run Export to PDF" |
| `window` | Put a part in the window's arrangement, or move one | "Change the window's layout" |
| `everything` | All you can do yourself, the inside of other parts too (5.3). This is today's trusted layer | "Full access" |

The first four mean something only for code in the restricted language, where they are enforced. Ordinary Racket code can reach everything whatever its manifest says, so its prompt
says "Full access". None of them reaches what TRUST.md §9.5 never grants: your own code's folder, the extensions' folder, other parts' data, the approvals, settings,
recovery copies, the session and Rackmac's installation.

- **Decided (entry 21):** a service may be provided by "code that was given that access", and no longer only by trusted code (entry 9). It
  also changes entry 1's four layers: the layer of a part becomes a name for how much it was given. Today, to try another picker you have to trust it
  with your files and the network as well. Giving it the picker alone is less power, not more. The reason of entry 9 stays true and has to be said in the
  prompt: a provider of keys or saving sees everything that passes through, and inside one process its limits stop mistakes and not an attacker.
- **Calling is an access too**, or a part with little power borrows that of a part with much. A command that touches nothing but its
  arguments can be open to all. The rest need `call`.
- **Your own code keeps full power** after one approval (entry 5). A file of yours may ask for less, and then a mistake in it reaches less.
- **Shipped parts are loaded as parts**, each with its own owner, from the moment they are ported. Those that need little are written in
  the restricted language. The decision of 2026-12-21 that built-ins keep the internal modules would then hold only for those with full access.
- **It costs time at launch.** An extension loaded by itself takes 5 to 6 ms (KERNEL.md §12.4), and today's loader compiles from source. Built-ins were to
  share one namespace, to stay under 50 ms. Shipped parts can have their own owner and manifest and still share a namespace, compiled beforehand. The study in step 4 looks at it.

### 5.2 Everything has a place where it can be replaced

- **Named functions.** A registry kind `function`: a name, a contract, a procedure, looked up when it is called. It has no state and no slot, so it is
  far less than a service. Features use it at their joints: how a new note is named, how rows are sorted, what Explain writes. Wraps go round it. In the code
  only commands apply their wraps; every entry with a procedure should, as KERNEL.md §6.5 says.
- **The window.** What stands round the documents becomes entries: tabs, bars, status, panels, the area of documents. SERVICES.md §11 left the
  window out, so this changes it. The approval prompt is not one of them.
- **The editor's text pane** becomes the view that a kind of document names, so a kind or your code can name another.
- **Saving.** RALLY-REVIEW.md proposed that it cannot be replaced. By Marc's principle that turns round: *when* to save, *where* copies go and *how long* they
  stay can be replaced. The shipped recovery copies go on beside it until you turn them off yourself, so a bad replacement loses no work.
- **Parts building on parts.** A manifest may name another part's commands and functions, and needs `call` for them. Each side runs as itself. The documents disagree
  today: KERNEL.md §12.4 says one extension never requires another, and a decision of 2026-12-21 lets it require the other's `api.rkt`. This would replace both.

### 5.3 Changing the inside of a part

In Emacs you can redefine any function while it runs. Here a function inside a module is fixed when it is compiled. Two ways open that:

- **A patch.** "Change This Definition…", beside Show Definition, puts one definition in a file of yours. Explain shows it, and turning it off undoes it. It keeps the hash of what
  it replaces: after an update that changed that, it is not applied, and you see both.
- **Customize a Copy** (#840), for changing a part a lot.

A patch makes a *patched copy* of the part, which takes its place; the shipped one stays as the fallback. So a patch reaches no kernel module, trust store, approval
prompt or shipped Explain, and safe mode applies none.

**To be tried first:** whether a part with open documents can be loaded again in place. Rally does it for a program being written, with a loader that is
private to Rally, and the kernel may not require Rally. Rally keeps it private, so Rackmac's own loader copies the technique:
compile with `compile-enforce-module-constants` off, declare again in the same namespace, load again what requires it, keep struct types that did not change. A reload that fails
can leave some modules new and others old, so the shipped part has to be ready to take over. The trial also measures that against the 50 ms
for loading the built-ins. If it fails, a patch applies at the next start.

**Changes made live** by Run Selection belong to an owner of that name: a list shows them, with Keep and Undo All.

### 5.4 What nothing can replace

| | Why |
|---|---|
| Giving access: the prompt and the store of approvals | Code that can approve itself has every access |
| Stop, safe mode, the shipped Explain | They are how you get back from a mistake in your own code |
| The rest of what stays in the kernel (section 4) | It is what keeps the parts apart |

You can still add your own Explain beside the shipped one. Code with full access could get round all this by force, for example through a foreign call. The design offers no
way to do it, so that it does not happen by accident or unseen.

## 6. Where a real boundary is worth it

| Separation | Holds against | Not against | Cost |
|---|---|---|---|
| **In one process**, by owner and restricted language | A part's errors, endless loops, too much memory, access by accident | An attacker who finds a hole in the language or in Racket; a crash in native code; a freeze of Racket itself | Little. Calls into confined code change thread |
| **A Racket place** | Also shared data and most freezes of its code | A crash in native code, and an attacker as above: it is the same process | Everything is copied. No drawing from there |
| **A process of its own**, with the system's sandbox | Also crashes and attackers | What it was given access to | The most: copying, starting it, and a sandbox for each system |

| Part | Proposed |
|---|---|
| Keys, picker, menus, panels, editor, kinds of document | **In the process.** They run at each key or draw, and share values that would have to be copied |
| Heavy work: search, spelling, word counts, reading a large file | **A place**, as specified. For speed, not for safety |
| Extensions you do not trust at all | **A process**, in place of the separate place of TRUST.md §12 and #911. That answers #913. The messages are the same as for a place as planned there |
| Native code that reads files from strangers, such as PDF and pictures | **A process**, once Rackmac opens many of them. This is where a crash or an attack is most likely. Pictures are Rally's to move, later. Rally only writes PDFs, so a PDF reader is Rackmac's |
| Programs, such as language servers | A process already |

**What Rally has for this** (its project's answer, 2026-12-23; none of it is in 0.11, and "later" had no release; since 2026-12-24 the sandbox has one of its own, after 0.12). `launch-worker` starts a process with a memory limit today: that
contains a crash, not an attacker. The sandbox for a child process comes later, beside it in `rally/platform`, and refuses to start rather than run unprotected. Until then
code you do not trust cannot be run safely, and Rackmac does not offer to.

Here Rackmac differs from the Hurd, on purpose. There each part is a process, and the messages between them cost time. Rackmac keeps the shape, contracts and access, and puts
a process of its own only where it earns its cost. Since parts talk through contracts and immutable values, one can move into a process later.

**A restart keeps your work**, because documents, undo and settings are in the kernel's value. A part loses only what it kept to itself, such as which rows were open.

## 7. What this does to downloaded code

It can be given more, and by default it has less. Four holes in the code have to close first: #936 (wrapping and shadowing), #937 (running anyone's command),
#919 (reading every document) and #918 (its own kinds and changes run as the kernel). A narrower scope wins before who registered (entry 13), so a downloaded command limited to notes would beat the built-in one there; with
the access `wrap` that is refused unless you gave it. The order itself stays.

## 8. Is everything still text?

**Yes by rule:** every value must be able to show itself as text (`present-text`), and Copy and Find work on that. These are the answers for each surface:

| Surface | As text | Edited as text | The object at the same place |
|---|---|---|---|
| Plain text, code | It is text | Directly | The document, a range |
| Markdown note | Its source | Directly; a table in the grid, or in Source view | Planned: tasks, links, headings |
| Word document | The text is the document (entry 20). What a copy says about tables, pictures and deletions is **not specified** (gap 1) | The words, directly. Formatting: no | **Not specified** (gap 2) |
| Table in a note or Word file | As above. Needs Rally 0.11 | In the cells | **Not specified** (gap 2) |
| CSV | It is text | Directly, or in the grid | Cell, row |
| Workbook | A sheet as lines with tabs | **No reader planned** (gap 4) | Cell, row |
| Panels, lists, the picker | A line for each row | **No**: a panel's value has no home (gap 3) | The row's value |
| Settings, shortcuts | Yes | Yes | The setting |
| Explain, results of a command | Yes | No. Open as Document gives a copy | The values in them |
| Menus, bars, dialogs | The words, for a screen reader; not as one text (gap 5) | No | The command |
| Pictures, PDF | A description; a PDF's own text | No | The picture, the page |

Built in the new shell: Copy, Select All and Find on panels. Specified and not built: Open as Document, Edit as Text, View as Text (#894), and the test that holds every
surface to the rule (#844).

## 9. Closing the gaps

1. **What a Word document's text says.** Commands and Find work on the document's own characters. What you *copy or open as text* is made from them: a paragraph is a line, a row a
   line with tabs, a clause has its number, a picture its description, footnotes stand at the end, and words marked as deleted are left out. Find skips deleted
   words unless asked. This needs the kernel to ask the *kind* of document for its text; now every text document answers with its bare characters. It goes
   with `#:encode` in RALLY-REVIEW.md, which does the same for the bytes of a file. A view that shows formatting as codes, like WordPerfect's Reveal Codes, can come later.
2. **The text and the object at one place.** A kind of document answers what is at a position, from the inside out: link, cell, row, table, section. A command's subject keeps `focus`, the
   innermost, and gets `around`, the others. So with the caret on a link in a cell, Open Link gets the link and Sort Table the table, and both can ask for the
   selected characters. A downloaded command gets only the arguments it declared.
3. **A text view that is alive.** `present-spans` gives a value's text with the range of each part; the kernel makes it for every value with parts. Then View as Text turns
   a panel or a result into text where you move and search as in any text, and the line at the caret *is* the row, with its menu and commands. For Edit as Text a panel names a home: a
   function from the old and new value to changes or commands. So editing a list of files renames them, shown first, and applied when you say so (entry 12).
4. **A workbook's sheet** gets a reader for its text, with formulas as typed. If the rows no longer match, it says so and changes nothing.
5. **The window as text.** "Show Window as Text" gives what is on screen in order, from what Rally tells a screen reader. It can be made now
   with `accessibility-nodes` (`rally/element`) on `root-element` and `root-overlays`, leaving out nodes marked `'protected`; Rally may add it later. A list gives only the rows in view, so
   the whole list comes from its own View as Text. Without passwords, read-only, and an access of
   its own for a part, since it reads everything.

So it would be as simple as in Emacs to get at the text of anything, and the object stays behind it. For lists it is one command more, View as Text.

## 10. Order

Nothing starts before Rally 0.10 is out. The steps are those of RALLY-REVIEW.md §6.

| Step | What |
|---|---|
| 1 | Close #918, #919, #936 and #937; repair unloading (#935). Load the shell's parts as parts, each with its owner: cheapest now, while there are few |
| 2, 3 | Named functions; wraps on every entry. The picker is the first part with a manifest and only the access it names. `around`, `present-spans`, View as Text |
| 4 | Studies: loading a part again in place; what calls into confined code cost; what shipped parts with their own owner add to the launch; positions between a Word document and its text |
| 5 | The window's parts; homes for panels and Edit as Text |
| 6 | The text of a Word document |
| After #896 | Patches, Customize a Copy, the list of live changes |
| 11 | Access by name for downloaded parts; the separate process |

## 11. What Marc decides

| | Question | Proposed |
|---|---|---|
| 1 | Does access go by what each part was given, for shipped parts too, in place of entry 9's "only trusted code"? It is the choice that entry 9 rejected | **Decided: yes** (entry 21) |
| 2 | Does a process of its own go only to code you do not trust and native readers of strangers' files, with the rest in one process? A true microkernel would give one to every part | **Decided: yes** (entry 21) |
| 3 | May your own code patch definitions inside a part, knowing that an update can stop the patch? | Yes |
| 4 | Can saving be replaced, with the shipped recovery copies going on beside it? | Yes. This turns round RALLY-REVIEW.md, question 4 |
| 5 | Can the window's arrangement be replaced? | Yes |
| 6 | May extensions build on each other, through commands and functions they name? | Yes |
| 7 | Does copied text leave out words that Track Changes marks as deleted? | Yes |

1 and 2 shape the rest. The others can wait for their step.
