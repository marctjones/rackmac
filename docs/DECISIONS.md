# Decisions

The owner's decisions about Rackmac's architecture and plan, newest last. Append only: a decision that changes an
earlier one gets a new entry that names it. Each entry has the date (UTC), the decision, the reason and where it
was made.

Decisions made before this log began are under "Carried over" at the end, from the documents deleted on 2026-12-21
and 2026-12-22.

## 1. Adopt the seven-concept architecture (2026-12-21)

**Decision.** Rackmac's core is rebuilt on seven concepts (value, transaction, presentation, command, registry and
scope, layers of trust, time) as a kernel with no GUI, replaceable services, and a shell that is a view of the
workspace value. No backwards compatibility with the current core or extension API. See
[ARCHITECTURE.md](ARCHITECTURE.md).

**Reason.** It keeps what makes Emacs loved (one uniform model, late binding, self-description) and removes the
weaknesses the research named (structure re-parsed from text, global mutable state, a blocking interface, packages
with full authority). "Everything is a buffer" becomes "everything is a typed immutable value that can always be
presented as text".

**Also settled by it.** From the evaluation of 2026-12-21 (#871): adopt the four layers; adopt the service model
(a contract, a slot and a default), with the picker first.

**Where.** Decision card in the project thread "Redesign Rackmac's core architecture from scratch", answered
"Adopt as proposed", 15:13 UTC. Proposal: <https://claude.ai/artifact/3nTkq9suX7Hnw4jRWzKwJ1>.

## 2. Freeze the old core now and build the new one beside it (2026-12-21)

**Decision.** From now, no new feature and no further port lands on the old core or its extension API; only fixes
that unblock the tests on `develop`. The new kernel and shell are built as new packages and a second entry point on
`develop`, next to the old core, with no adapter between the two. The old core is deleted in one commit ("the cut")
once Base, Find, the Library and Tables run on the new API. The rule is stated in
[DEVELOPMENT.md](DEVELOPMENT.md).

**Reason.** Work on the old API is thrown away at the cut. Building on `develop` keeps the merge and laptop-test
threads working and avoids a long-lived branch. The format libraries, `rackmac-text`, the tools and the `rally`
repository are not frozen.

**Rejected.** Building beside without a freeze (every feature written twice); a separate long-lived branch (drifts,
and the laptop tests would not see the new core until it merged).

**Where.** Decision card in the same thread, answered "Freeze now, build beside", 15:14 UTC.

## 3. At the cut, extensions that are not ported are deleted (2026-12-21)

**Decision.** When the old core is deleted, every extension not yet running on the new API is deleted with it. Each
gets an issue, stays in git history, and returns when it is ported. The cut does not wait for them.

**Reason.** The shortest period with two cores in the repository. Ports continue after the cut, in parallel, on one
core. The cost is accepted: features such as Word and export are missing from the app until each is ported.

**Rejected.** Holding the cut until everything is ported; holding it for a named few.

**Where.** Decision card in the same thread, answered "Delete and file issues", 15:17 UTC.

## 4. The multi-line text view and the text library move into Rally's repository (2026-12-21)

**Decision.** The text library (the rope and edit model, then `rackmac-text`, `rally-text` since rally #122) becomes a neutrally named package in
the `rally` repository, and the general part of the multi-line editor view (layout, caret, selection, drawing,
input; today under `rackmac/text-engine/`) becomes a Rally element. Rackmac keeps grammar, structure, Markdown
styling and link opening. The moved code keeps `contract-out`, its Scribble documentation and its rackunit tests.

**Reason.** A toolkit needs a multi-line editor, and it must not depend on a package of the application built on
it. The move removes the glue module (`rally-host.rkt`).

**Rejected.** Moving the library only; leaving both in Rackmac.

**Where.** Decision card in the same thread, answered "Move both to Rally", 15:18 UTC. The package name is open.

## 5. The person's own code is trusted after one approval, pinned to its content (2026-12-21)

**Decision.** `init.rkt` and the files in the person's extensions folder join the trusted layer (full power,
internals included) after the person approves each file once. Rackmac remembers the file's content hash; a file that
changes asks again. This replaces the setting `own-extensions-use-internals` decided earlier the same day (#843),
and closes its two holes: "own" judged by folder alone (#848), and a setting that extension code can switch on
(#849).

**Reason.** The person's code gets Emacs-level power, while a file placed in the folder by something else gains
nothing.

**Rejected.** Keeping the setting; trusting everything in the config folder with no prompt.

**To specify in `TRUST.md`.** Run Selection has no file to pin. The working reading, not yet confirmed by the owner:
selecting code and running it is itself the person's approval, so it runs trusted.

**Where.** Decision card in the same thread, answered "Approve once, by content", 15:20 UTC.

## 6. Delete the finished plans, hand-offs, snapshots and work orders (2026-12-21)

**Decision.** Deleted: the five `HANDOFF-*` notes; the plans of 2026-12-13, 2026-12-18 and 2026-12-19 (fast path and
hard parts); `REPLAN.md`; `TRACKS.md`; `ROADMAP.md` with `docs/roadmap.rktd`, `tools/roadmap.rkt`,
`tools/github-sync.rkt` and `tests/roadmap-test.rkt`; `FEATURE-INVENTORY-2026-12-19.md`;
`EXTENSION-API-BACKLOG.md`; `BUNDLE-BUILD-NOTE.md`; `docs/pieces/`; `docs/spikes/`. Git history keeps all of them.

**Reason.** New sessions read them as current instructions. The only plan in the repository is the current one.

**Not deleted yet.** Thirteen documents that are replaced by a specification still to be written (`DESIGN.md`,
`PLATFORM-DESIGN.md`, the plan and fast-path documents (deleted 2026-12-22), the loader, command,
region, text API, view API, text-first surfaces, Markdown API and UI design notes) go when their replacement lands.
Source comments and those documents still cite the deleted files by name; the citations are history.

**Done on 2026-12-24**, after Marc's "remove old design rules" (the project chat, 17:19 UTC). The last of the thirteen are deleted: `DESIGN.md`, `PLATFORM-DESIGN.md` and `MARKDOWN-API-DESIGN.md`. With them went,
chosen by Claude, `TEXT-ENGINE-DESIGN.md` (the text engine is Rally's), `SIDEBAR-PANELS-DESIGN.md` (its rule for a panel is in PRODUCT.md), `OLD-CORE-EXTENSIONS.md` and `docs/examples/`
(the old core's extension API), and `FREEDOM-AND-TEXT.md` (taken up into REDESIGN.md). Marc's decisions that only they had are in the table at the end.

**Where.** Decision card in the same thread, answered "Delete all of them", 15:24 UTC.

## 7. The plan lives in nine GitHub milestones; the A2 to A7 milestones are closed (2026-12-21)

**Decision.** The stages of the route are milestones, and the milestones are the plan. No plan file is committed.

| Stage | Milestone | Repository |
|---|---|---|
| 0 | Core 0: Specs and freeze (#116) | rackmac |
| 1 | Core 1: Kernel (#117) | rackmac |
| 2 | Core 2: Walking skeleton (#118) | rackmac |
| 3 | Core 3: Ports and the cut (#119) | rackmac |
| 4 | Core 4: Trust (#120) | rackmac |
| 5 | Core 5: Release gates (#121) | rackmac |
| 1R | Rally C1: Semantics, actions, one invoker (#17) | rally |
| 1R | Rally C2: Text view, text library, dock (#18) | rally |
| 1R | Rally C3: Views as data (#19) | rally |

**What was done.** 50 issues filed (rackmac #872 to #912, rally #121 to #129), labelled `core-redesign`. 70 existing
issues moved into the new milestones. The six older architecture milestones (A2 to A7) are closed: of their 43 open
issues, 32 moved into a Core milestone and 11 were closed as not planned with the label `superseded-by-redesign`
(#570, #592, #620 to #624, #643, #653, #723, #780), because each describes work on internals the cut deletes.

**Known limit.** Issues for stages 3 to 5 are thin until the stage 0 specifications exist, and get rewritten then.

**Where.** Decision card in the same thread, answered "Create everything now", 15:26 UTC.

**Changed on 2026-12-24.** The milestones in this repository follow the steps of [REDESIGN.md](REDESIGN.md) §11 and are named for them, "1. MVP" to "9. Rarer formats, to read", with
two beside them (parts from other people, and before a public release) and a few that begin with "Later". Marc asked for all issues to be brought up to date with the design: those about the old core
were closed, and what was still wanted in them was carried to the issue named in each closing comment.

**Changed on 2026-12-25.** The open milestones were rewritten to the work `develop` has not finished, because several of the steps named on 2026-12-24 were already built. The table above is the decision of 2026-12-21. The rewrite is not a decision of Marc's. The milestones that are open are the plan.

## 8. Three corrections to the Rally changes (2026-12-21)

**Decision.** The Rally redesign review corrected three points, and the owner approved them:

1. The dock is apart from kernel transactions. It takes a layout value, reports each change as a `dock-edit`, and
   `dock-apply` is a pure function. Rally stores no layout; Rackmac wraps each edit in a transaction.
2. Semantics is a per-element hook (`#:semantics`, returning an immutable `semantics` struct), not per-type data in
   the descriptor. The presented value is opaque to Rally, which never requires the kernel's `gen:presentable`.
3. The text view is rebuilt in Rally, not moved. This amends entry 4: the view's core
   (`rackmac/text-engine/view-core.rkt`) is a `racket/class` mixin, which may not live outside `host/`. Only the
   pure layout module moves as it is. The text library still moves, and entry 4's destination stands.

Also: an action is callable as a procedure, and views as data cover a closed vocabulary.

**Where.** The "Amendment approved" sections on rally #120, #121, #123, #124, #126 and #127, which govern the
detail. Recorded here from those issues and the coordinator's relay of 15:38 UTC, not from a card in this thread.

## 9. Only trusted code may replace a service (2026-12-21)

**Decision.** A provider for a replaceable service (picker, keys, menus, panels, save and recovery, Explain and the
rest of [SERVICES.md](SERVICES.md)) may be registered only by layer 1 (the shipped defaults) and layer 2 (built-ins,
the person's own code, extensions approved by name and content hash). A confined extension contributes entries that
services read (a matcher, a panel's view description, a status segment, menu items for its own commands); to replace
a whole service it must first be trusted.

**Reason.** A provider sees everything its service sees: every key typed, every candidate offered, every unsaved
document. In-process confinement is accident protection, not a boundary, so a capability grant to replace a service
would protect little. The trust step says that honestly.

**Rejected.** Letting a confined extension replace a service when the person grants a capability for it.

**Where.** Decision card in the project thread "Write the replaceable services specification", answered "Trusted
code only", 15:43 UTC.

## 10. Plain data on disk, prefab structs only between places (2026-12-21)

**Decision.** Files Rackmac writes and reads (settings, manifests, recovery snapshots, a value kind's saved form) are
plain, versioned S-expressions: lists, symbols, strings, numbers, booleans and keywords, starting with their kind and
a version. One kernel reader refuses everything else, and each persisted kind decodes into its structs through a
contract. `#:prefab` structs are used only for messages between places. This amends the data-structures table of
[ARCHITECTURE.md](ARCHITECTURE.md) §3, which allowed prefab on disk. Detail: [DATA-IDIOMS.md](DATA-IDIOMS.md) §10.

**Reason.** On Racket 9.3 plain `read` builds a prefab struct from `#s(...)`, and no reader parameter turns that
off, so a file written by someone else (a confined extension's manifest, a shared note) could build kernel structs
without a check. Prefab also ties the file format to field order. The cost is a small encode and decode pair per
persisted kind.

**Rejected.** Prefab for both disk and places, as first adopted.

**Where.** Decision card in the thread "Write the data idioms specification", answered "Plain data on disk, prefab
for places", 15:44 UTC.

## 11. Running a selection is the approval to run it (2026-12-21)

**Decision.** Run Selection runs the selected code in the trusted layer, with full power and no prompt: selecting
code and choosing Run is the approval. Run Document is approved like a file of the person's own code, pinned to the
document's content hash. This settles the point entry 5 left to `TRUST.md`.

**Reason.** Selecting and running code is as deliberate as typing it, as with `eval-region` in Emacs, and the
operating systems' download tags are too unreliable to decide trust by.

**Rejected.** Trust following the document the selection came from; asking every time.

**Where.** Decision card in the thread "Write the trust and security specification", answered "Running it is the
approval", 15:46 UTC. Specified in [TRUST.md](TRUST.md) §8.

## 12. Edit as Text applies explicitly (2026-12-21)

**Decision.** When a value is edited through its text presentation (Edit as Text: a file list, the settings, a task
list), nothing changes until the person runs Apply or Save in that tab. The edit then becomes one undoable
transaction. See [PRESENTATIONS.md](PRESENTATIONS.md) §7.5.

**Reason.** Applying can rename files and rewrite settings; doing it on a pause in typing would act on half-finished
text and fill the undo history with partial steps.

**Rejected.** Applying after each pause in typing when the text reads cleanly. It may return later per kind, as a
new decision.

**Where.** Decision card in the project thread "Write the presentations specification", answered "Apply
explicitly", 15:49 UTC.

## 13. A narrower scope wins before the person's rank (2026-12-21)

**Decision.** When entries compete (key bindings, settings, region behaviour, services), the kernel's one resolver
takes the entry whose scope is narrowest in the context's chain (region, document, mode, kind, folder, everywhere).
Only at the same scope does who registered it decide: the person, then trusted code, then services, then built-ins;
then the newest. See [KERNEL.md](KERNEL.md) §8.4.

**Reason.** It is today's region and mode lookup, so nothing a person sees changes, and modes and regions keep
working (Tab still indents list items when the person binds Tab everywhere). A person overrides by giving their own
entry the narrower scope; Explain shows what was shadowed.

**Rejected.** The person's entries first at any scope.

**Where.** Decision card in the thread "Write the kernel specification", answered "Narrower scope first", 15:44 UTC.

## 14. Commands ask only before they run (2026-12-21)

**Decision.** All of a command's questions to the person are asked before its body starts, while the kernel's loop
goes on running other work. A body never stops to ask. A command that needs a later answer (Quit asking about each
unsaved document) returns a follow-up command that asks it. See [KERNEL.md](KERNEL.md) §7.3.

**Reason.** The loop never waits on a person, so typing never waits on a dialog and Stop always has a free loop. It
removes the class of bugs the old core's command-context design had to patch (a command waiting on a dialog while
focus moves).

**Rejected.** Letting a body suspend to ask while the loop waits.

**Where.** Decision card in the thread "Write the kernel specification", answered "Ask only before running",
15:50 UTC.

## 15. The kernel package is named `rackmac-kernel` (2026-12-21)

**Decision.** The kernel's package keeps its working name, `rackmac-kernel`. See [KERNEL.md](KERNEL.md) §1.

**Reason.** It follows the existing `rackmac-*` package names, and the kernel serves Rackmac alone.

**Where.** Decision card in the thread "Write the kernel specification", answered "Keep rackmac-kernel", 16:32 UTC.

## 16. The kernel uses Rally's undo, with a queue per source (2026-12-22)

_Changed by entry 17: for Rackmac the choice is open until Rally is stable._

**Decision.** Undo is part of Rally, not a package of its own, and Rackmac's kernel uses it in place of its own
history. [KERNEL.md](KERNEL.md) §4.1 and §4.7 are amended. Three points come with it:

- Any number of undo queues, each a filter on who made a change. The Undo key takes back the person's own changes and
  leaves an extension's automatic edits, which are undone from a history list.
- Undoing an older step from a history list shows the steps that build on it, then undoes them together.
- Sources and queues ship in Rally's first stable release (rally #203). The rest follows it (rally #204 to #206).

**Reason.** One undo system to test and fix, and every kind of document gets queues and dependencies. The kernel still
loads no window code: the undo is in the text package, which §1 already allows.

**Where.** Three decision cards in the project thread "Design undo queues for Rally", 01:34 to 01:35 UTC. Design:
<https://claude.ai/artifact/LFAMn97AMQoFRNRjSsm2ZU>. The kernel's code moves with #928.

## 17. Rackmac's undo stays its own; what it takes from Rally is open (2026-12-22)

**Decision.** Entry 16 no longer holds for Rackmac. The kernel may keep its own undo, and Rackmac decides later which
parts of Rally's it uses. That choice waits until Rally has a stable release, and so does work on it. KERNEL.md §4.1 and
§4.7 say again what they said before entry 16. Rally's side of entry 16 stands (rally #203 to #206).

**Reason.** Rally comes first. How its changes affect Rackmac is not a concern until it is stable.

**Also parked.** The owner asked that an extension be able to replace undo later. A draft of that, as a service, is
in commit 6602515 and #929; the kernel's use of Rally's undo is #928.

**Where.** The owner's message in the project chat, 01:47 UTC.

## 18. Rackmac goes on, to try Rally in a real program (2026-12-22)

**Decision.** Rackmac is no longer parked. Its new shell is built on Rally now, before Rally's stable release, "to see if rally is
actually working well". This changes the order entry 17 gave ("Rally comes first"); that the kernel keeps its own undo stands.

**Where.** The owner's message in the project chat, 13:04 UTC.

**Chosen while building it, not by the owner.** The Rally pin moved to Rally's `develop` (0.6). The old core does not compile there
and stays in the tree, unported, until the cut; the tag `old-core` is the last commit it runs on. The other ways were a second,
older copy of Rally for the old core alone, or porting it, which entry 2 rules out. The new shell is a package of its own,
`rackmac-shell`, because the name `rackmac` is the old core's until the cut.

## 19. The Word editor's scope, real tables in notes, and the length to hold (2026-12-23)

**Decision.** Rackmac gets a light Word editor first and a fuller one with page layout later. Matching all of Word is not wanted.

- **Light:** styles, headings, lists, alignment, spacing, tables, pictures, links, find and replace, comments, clause numbering, tracked
  changes. What it cannot show stays in the file.
- **For contracts and policies:** cross-references that update, defined terms, comparing versions, footnotes, table of contents.
- **Fuller layout:** pages, margins, headers, footers, page numbers, page and section breaks, signature blocks, PDF export.
- **Left out:** mail merge, macros, text boxes, WordArt, complex columns.

From the Rally project, on the same day: a table in a Markdown note is shown as a real table and edited in place; table cells can be
merged and split, merging keeps every cell's text, and a row or column added through a merged cell widens it; typing stays at about 16 ms a key
up to 200 pages (about 100,000 words) with tables of up to 500 rows, and longer documents open but may lag.

**Order.** Rackmac's design is reviewed on paper after Rally 0.9. No Rackmac code is written until Rally 0.10 is out.

**What it changes.** PRODUCT.md's "No page layout" under "Not a Word replacement" holds only until the fuller editor. How real tables fit "rendering is
styles over the same characters" is a proposal in [RICH-TEXT-DESIGN.md](RICH-TEXT-DESIGN.md) §4.

**Where.** The scope: the owner's messages in the project chat, 18:11 to 18:16 UTC. The rest: the owner's answers in the Rally project (rally
#363), recorded here from that issue and the coordinator's relay, not from a card in this thread.

## 20. In a Word document the text is the document, and the light Word editor comes before the Library (2026-12-23)

**Decision.**

- While a Word file is open, the text on screen, with its properties, is the real document. The file's package is kept beside it, and Save
  makes the file from both. This replaces item 1 of the Shared foundations (2026-10-17), by which the model in `rackmac-docx` owned the
  document and its undo.
- The light Word editor is built before the Library is ported. The old core therefore stays in the tree longer, since the cut waits for the Library.

**Reason.** Undo, Find, extensions and Rally's tables then work in a Word document as they do in a note. Memos are what office workers write.

**What it changes.** About 1,800 lines of `rackmac-docx` that edit the old model are rewritten; the reader, the writer and the rest stay.
`rackmac-flow` is no longer the model of an open document (#731 to #733). See [RICH-TEXT-DESIGN.md](RICH-TEXT-DESIGN.md) §1a and
[RALLY-REVIEW.md](RALLY-REVIEW.md) §6. Nothing has been built or measured: the study of the Word files in RALLY-REVIEW.md, step 4, comes first,
and no code is written until Rally 0.10 is out (entry 19).

**Where.** The owner's answer "yes and yes" to the two questions in the project thread on the redesign, 19:36 UTC.

## 21. A part may replace another when it was given that access, and most parts share one process (2026-12-23)

**Decision.**

1. **Any part may replace a built-in one if the person gives it that access.** This replaces entry 9, by which only trusted code could provide a
   service; it takes up the choice that entry 9 rejected. The person gives the access by name, such as the picker, and the prompt says what the part will see.
2. **Most parts share one process.** A process of its own, in the system's sandbox, goes to code the person does not trust and to native readers of files
   from strangers, such as PDFs. For such code this replaces "a separate place", step 2 of the threat model of 2026-12-21, and it answers #913.

**Reason.** The owner's principle: a safe architecture that gives up no power, as in microkernel systems, where everything outside the kernel can be
replaced. To try another picker, a person had to trust it with their files and the network as well; the access to the picker alone is less. Sharing a process keeps
typing and drawing fast, and contains mistakes.

**What is accepted.** Inside one process the limits stop mistakes, not an attacker and not a crash in native code. A process for every part would be nearer
to the Hurd, and slower; by how much was not measured.

**What stays.** Approving access, Stop and safe mode cannot be replaced. What TRUST.md §9.5 never grants is still never granted. The person's own
code has full power after one approval (entry 5).

**What follows, as design and not as part of the two answers.** Shipped parts come in the same way, each with its own owner, as the question described;
how, and the names of the accesses, was in FREEDOM-AND-TEXT.md §5.1 (git history); as built it is in [KERNEL.md](KERNEL.md) §9. Questions 3 to 7 of its §11 are open. The kernel's code
follows this since 2026-12-24: `trusted-only` is gone, with the holes of #936 and #937 (KERNEL.md §9).

**Where.** The owner's answer "Yes and Yes" to the two questions in the project chat, 20:22 UTC.

## 22. Adopt the design of REDESIGN.md: parts, grants and walls, with documents and undo outside the core (2026-12-24)

**Decision.**

1. **[REDESIGN.md](REDESIGN.md) is Rackmac's design.** One kind of part, each with a list of grants and a wall round it; shipped parts are loaded like any
   other; the kernel holds only what keeps the parts apart and what the person recovers with.
2. **Documents and undo are parts, outside the core**, shipped and replaceable like the rest. The kernel keeps a cell for each service that it cannot read
   (REDESIGN.md §3.12).
3. **What goes into the core for speed is decided by measuring while building.** Everything starts outside. A piece moves in only when a measurement shows
   a cost that is worth it, and the entry that moves it gives the number (REDESIGN.md §3.6; amended by entry 24).
4. **Building starts now**, with the studies of REDESIGN.md §11 first: small programs with no window, and their timings.
5. **Until Rally has rally #411 and #412, only shipped parts and the owner's own code draw their own controls.** Other parts describe their views as data.

**Replaces or amends.** Entry 1 and entry 5 (the layers of trust, and the owner's own code: how much it gets by default is still question 2 of REDESIGN.md
§12, open). Entry 9, further than entry 21 did. Entry 19, where it held the work until Rally 0.10 is released: 0.10 is merged in Rally and not yet
tagged. The carried-over decision of 2026-12-19 that crash recovery is core: the rule stays the kernel's, and a shipped part writes the copies. Entries 11,
12, 13 and 17 are touched by questions of REDESIGN.md §12 that are still open, and stand until those are answered. Entries 20 and 21 stand.

**Reason.** The owner's principle of entry 21, taken the whole way: everything outside the kernel can be replaced, and a part's power is its list and not
who wrote it. With immutable values the kernel can keep a document without understanding it, so the store need not be in the kernel.

**What is accepted.** The wall inside Racket is unproven and stops mistakes, not an attacker. A faulty replacement for documents can damage them; the copy
from before, the kept calls and the recovery copy bound the loss. Stop cannot end a part that draws its own controls. A key crosses more parts than
before, and that cost is not measured yet. If a study shows that a wall does not hold, the work stops and it is
reported before anything is built on it.

**Where.** The project chat, 2026-12-24: the owner's "Can you put documents and undo outside of core. You should during implementation look at the speed
of key components and check if we need things to be in core for performance" (12:47 UTC), and "Yes" (12:51 UTC) to "may I adopt the design and start
building? That includes the small trial programs and timings, and only built-in parts and your own code drawing custom controls for now."

## 23. What a part runs in is called a compartment (2026-12-24)

**Decision.** The thing that keeps a part to what it was given is called a **compartment**, in the documents, in the code and in a part's manifest,
`(compartment language)`. It replaces "wall", which entry 22 and the first versions of [REDESIGN.md](REDESIGN.md) used. There are three kinds: inside
Racket, a place, and a sandboxed process.

**Reason.** The owner asked for a better name than "wall". Each part runs in its own compartment and reaches only what it was given; Hardened JavaScript
uses the word for much the same thing. "Sandbox" would promise more than the kind inside Racket can keep, so it is kept for the system's own sandbox round
a process.

**Where.** The project chat, 2026-12-24: the owner's "Is there a better name then wall?" (13:16 UTC), and "Update design" (13:23 UTC) to the answer that
proposed "compartment".

## 24. No speed limits: a measurement is compared with the results before (2026-12-24)

**Decision.** There is no number that a keystroke or the start has to stay under. Each measurement is compared with earlier recorded results on the same input
and machine: inside the core against outside it, and now against before. The report says what got slower or faster and by how much. A piece moves
into the core when the comparison shows a cost that is worth it. The first results are in [REDESIGN.md](REDESIGN.md) §3.6 and [KERNEL.md](KERNEL.md) §9.4.

**What stays.** The deadline and the memory limit that hold a part in its compartment, and the reports about a slow part. They are not goals for speed.

**Replaces or amends.** The 16 ms of entry 22, point 3 and its last paragraph, and of entry 19; and the carried-over 50 ms for loading the built-in extensions (2026-12-19)
and 16 ms a key (2026-12-21). `bench.rkt --gate`, `keystroke.rkt --gate` and `tools/bench-budgets.rktd` are gone. The older designs of single
features (TEXT-ENGINE, MARKDOWN, TABULAR) still tell of the limits they were measured against.

**Where.** The project chat, 2026-12-24: the owner's "Remove "limits" just compare against past results going forward" (14:07 UTC).

## 25. The order after the core: a notes editor, a simple Word editor, the common formats, then the fuller Word editor (2026-12-24)

**Decision.**

1. **The MVP is a notes editor that can be changed while it runs**, without Word files. In it: Markdown notes, formatted or as source, in tabs with a
   folder panel; Find, undo, saving and crash recovery; a picker for every command, which can also show what a command does; writing one's own command,
   approving it and loading it again without a restart; replacing a built-in part, such as the picker, with Stop and safe mode as the way back.
2. **The tests may run once, when the MVP is assembled.**
3. **The order after it:** the simple Word editor early, then the other file formats, the most common first, then the fuller Word editor.
4. **For every heavier format, reading comes first and editing after.** What is drawn should be very good and need not be perfect. Editing is what ordinary
   office professionals use. Matching other programs is not a goal, and advanced editing is left out on purpose.

**Reason.** Advanced editing features make a program more complicated and harder to use. The work should not get stuck on perfecting the heavier editors.

**Replaces or amends.** The order of REDESIGN.md §11 as entry 22 adopted it, and of RALLY-REVIEW.md §6. The scope in entry 19 and "Word before the Library" in entry 20
stand. The deferral of PowerPoint, Keynote and ODP (2026-12-21, recorded in #726) is not mentioned in the message; [FORMATS.md](FORMATS.md) proposes to end it for PowerPoint.

**Chosen by Claude, not by the owner.** The order of the formats among themselves, and what each one gets (FORMATS.md). Where the rest of the plan goes: text everywhere and
changing it live after the simple Word editor, the Library after the common formats are readable. That entry 19's group "for contracts and policies" belongs to the fuller Word editor.

**Where.** The project chat, 2026-12-24: the owner's "Yes and Yes" (15:25 UTC) to "is a notes editor you can change while it runs the right MVP" and "may I run the
tests once when the MVP is assembled", and the rest of the same message.

## 26. Excel, pictures and PowerPoint before PDF, which waits for Rally's sandbox (2026-12-24)

**Decision.** Of the common formats of entry 25, Excel, pictures and PowerPoint go ahead. PDF waits until Rally has its sandboxed process (rally #414), which keeps the place it has in Rally's
plan: a release of its own, with a security review, after 0.12.

**Reason.** PDF is read by native code, and files from strangers go to such code only in the system's sandbox (entry 21). The other three need no sandbox to start.

**Replaces or amends.** The deferral of PowerPoint of 2026-12-21 (#726) ends. Keynote and ODP stay late.

**Not decided by it.** That the rarer formats come after the fuller Word editor is the plan, described on the card and not asked. What each format gets
([FORMATS.md](FORMATS.md)) is proposed.

**Where.** A decision card in the project chat, 2026-12-24, 15:45 UTC: the owner chose "PDF waits for the sandbox". Recorded here from the coordinator's report, not from a card in this thread.

## 27. The system's look by default, and the theme later (2026-12-24)

**Decision.** Rackmac has the system's look by default. The Skeptical Engineering theme may come later.

**Reason.** None was given.

**Replaces or amends.** The older design rule that made the theme (warm paper, one moss accent, IBM Plex, notes in a serif font) Rackmac's own look.

**Not decided by it.** When the theme comes, and whether its fonts ship with the app (#330).

**Where.** A decision card in the project chat, 2026-12-24, 20:25 UTC: the owner chose "System look, theme later". Recorded here from the coordinator's report, not from a card in this thread.

## 28. Rackmac is under the MIT licence (2026-12-25)

**Decision.** The app is published under the MIT licence, as Rally and the packages in this repository are already. The others offered were Apache-2.0 or MIT, and GPL-3.0.

**Reason.** None was given.

**Where.** A decision card in the project chat, 2026-12-25, 05:38 UTC: the owner chose "MIT". What comes from others is in [THIRD-PARTY-NOTICES.md](../THIRD-PARTY-NOTICES.md) (#863).

## 29. Versions of a document now, the Assistant after pages and PDF (2026-12-25)

**Decision.** Rackmac keeps earlier versions of notes, `.docx` and `.odt` files, so that a person can see what changed and bring it back; this is built next (#847). The Assistant (#969) comes after
pages and PDF, and its first step answers questions about the open document. Edits that the person approves come second.

**Reason.** None was given. The cards said that versions need nothing from Rally, while pages and PDF wait for it, and that reading and writing documents well matters more to office workers than an assistant.

**Not decided by it.** How long versions are kept and how a person deletes them.

**Where.** Two decision cards in the project chat, 2026-12-25, 05:38 and 05:39 UTC: the owner chose "Yes, build it next" and "After pages and PDF".

## 30. The word processor is called that, and files are named after their format (2026-12-25)

**Decision.** The part that edits `.docx`, `.doc` and `.odt` files is `wordprocessor`: its folder, its commands and what else it registers. Where people
read it, it is "Word Processor". A file goes by its format: "New .docx Document", "Open a Copy as .docx", and `docx` and `doc` as the kinds of document. "Word" stays
only where Microsoft's program is meant, as in "can only be changed in Word". Entries before this one say "Word editor" and "Word document" for the same things.

**Reason.** Marc: a file "is either a docx or a doc file", and the part is not Word.

**Not decided by it.** That files of Excel and PowerPoint go by `.xlsx`, `.xls`, `.pptx` and `.ppt` is read from the same rule. The properties of a text in
`rackmac-docx/text.rkt`, such as `word-style`, keep their names, which nobody but a programmer sees.

**Where.** Marc's messages in the project chat, 2026-12-25, 05:27 and 05:28 UTC, recorded here from the coordinator's report.

## 31. Docling documents are opened, edited and saved (2026-12-25)

**Decision.** Rackmac opens, shows, edits and saves Docling documents.

**Reason.** None was given. It is the JSON that Docling saves; that Docling's other formats (YAML, DocTags, DocLang) are left out for now, and that Rackmac does not run Docling, is how the request was read here ([DOCLING.md](DOCLING.md)).

**Replaces or amends.** The answer minutes before to drop the old app's view of them.

**Where.** The owner's message in the project, 2026-12-25, 05:39 UTC: "We want rackman to support ppening and viewing and editing docling files".

## 32. Org files come through a separate extension (2026-12-25)

**Decision.** A separate extension may open, edit and save `.org` files, with the full support that [ORG-EXTENSION-DESIGN.md](ORG-EXTENSION-DESIGN.md) describes. It is under the MIT licence
and written only from Org's public documents and from what Emacs does with our own files, never from Org's code. Emacs is installed on the owner's Mac as a reference for tests,
and the spike (#1016) runs its tests.

**Reason.** None was given.

**Replaces or amends.** "No `.org` files" in PRODUCT.md. Rackmac's own notes and tasks stay Markdown.

**Not decided by it.** The question on the licence offered MIT, which was recommended, or a separate GPL extension, and the answer was "Yes"; it is read as yes to the recommendation. Two choices
were not put to the owner and follow the design's recommendations: whether it stays a pure extension or becomes a library with a thin part is settled after the spike, and Org's own test files
stay out of the repository. The list of Org's named characters still waits for the owner's word; the spike does without it.

**Where.** The owner's message in the project chat, 2026-12-25, 14:14 UTC: "1. Yes, 2. Yes, 3. Yes".

## 33. The order of the formats is confirmed, and that PDF waited for the sandbox (2026-12-25)

**Decision.** The order asked about stands: Excel, PDF, pictures and PowerPoint after the simple word processor, all of them readable before any gets more editing, the Library once they can be read, and
the rarer files (saved mail, RTF, HTML, OpenDocument, old Office, Apple's) after the fuller word processor. PDF waits for Rally's sandbox, and pictures and PowerPoint go ahead of it.

**Reason.** None was given.

**Replaces or amends.** "Not decided by it" in entry 26, for the rarer formats. When the answer came, most of this was already built, and the rarer formats sooner than the order asks. Nothing is undone for that.
Rally's sandbox is out since 0.19 (rally #414), so PDF no longer waits.

**Not decided by it.** What each format gets ([FORMATS.md](FORMATS.md)), which the question linked and did not ask.

**Where.** The owner's "1. yes, 2. yes" in the project thread on this plan, 2026-12-25, 14:34 UTC, to the two questions of 2026-12-24 there. The second asked whether it is fine that PDF waits or whether the
sandbox should come earlier; the yes is read as fine.

## 34. Excise reads PDF files, not PDFium (2026-12-25)

**Decision.** Rackmac's PDF reader is a program made from Excise, the owner's own PDF project. It has no window, runs in the sandbox and answers over its pipes. PDFium is out. This replaces "the PDF engine is PDFium"
and the approval of PDFium for drawing, both in the table below. The rule that Rackmac does not use Excise no longer holds for this.

**What it means.** The Excise project builds its side, and Rackmac changes nothing there. The messages between the two are in [PDF.md](PDF.md). No ready-made build of PDFium is downloaded.

**Where.** The project chat, 2026-12-25: asked at 14:13 UTC about downloading PDFium, the owner answered "Why not use excise", and at 14:36 "5., yes" to Excise for PDF. Recorded here from the owner's words as the
coordinator passed them on.

## 35. Git gets a panel; a terminal and files over SSH stay out; patterns in Find are turned on by who wants them (2026-12-25)

**Decision.** Of what Emacs has built in ([EVERYDAY-TOOLS-PLAN.md](EVERYDAY-TOOLS-PLAN.md)): a panel for Git comes, in Developer Tools, off by default and built last. There is no terminal inside Rackmac
and no opening of files over SSH, not as extensions of ours either. Run, a panel with what a script says, and Open in Terminal stay in the plan. Find offers regular expressions only to who turns them on in Settings.

**Reason.** The owner gave none. What was put to them: each system has a good terminal, and what is typed in one runs with the person's full rights, outside the walls round parts; office files come through synced
folders and network drives, and saving over a connection that breaks can damage a file.

**Replaces or amends.** Nothing. The plan's twelve pieces are being built from the first on.

**Where.** The owner's messages in the project chat, 2026-12-25: "1. yes, 2. yes, 3. yes, 4. yes, 5., yes" at 14:36 UTC, and "leave both out" at 14:37 on the terminal and SSH, which the first answer had left unclear.

## 36. The cut happens now, before the Library (2026-12-26)

**Decision.** The old core is deleted now. The cut does not wait for the Library. Entry 2 and entry 20 said it waited. An extension that is not on the new shell is deleted with the old core and keeps its issue (entry 3).

**Reason.** The owner asked to get rid of the frozen editor now.

**Replaces or amends.** The wait in entry 2, and the sentence in entry 20 that the old core stays until the Library.

**Where.** The owner, 2026-12-26: "prioritize getting rid of the frozen editor now."

## 37. The architecture finish line (2026-12-26)

**Decision.** The finish line of the architecture is an editor that is better than Emacs for design and for writing a part. The only compromises are those that idiomatic Racket requires, together with the safety the design already asks for: grants, a compartment, and a kernel that holds what a replaced part must not lose. A compromise that is neither Racket nor that safety is unfinished work, and the documents say so. This does not answer whether the kernel may read the documents cell (issue 1048) or the open grant questions (issue 1053). Those wait on Marc.

**Reason.** The carried-over priority of 2026-12-20 is an architecture that is a better, more modern Emacs, leaning into Racket. Without a finish line, a grant, a closed kernel, and a shell library that runs as the kernel can all be called a compromise, and the goal cannot be judged.

**Replaces or amends.** Nothing. It names the finish line of the priority carried over from 2026-12-20.

**Where.** The owner's request of 2026-12-26 that the 13 changes toward that goal be done first.

## 38. The design is written again: the kernel holds documents, and a part runs as itself (2026-12-26)

**Decision.** The kernel holds documents, names, and Stop. A part’s code runs as that part, with the grants it was given. A part reads a document and draws its look through those grants. The shell is the window. A feature’s kind, look, and commands live in the part that owns them. A copy of the part carries that code. A procedure that runs as the kernel, and a door that asks for no grant, are not the design. Whether an edited span applies when it is left stays open.

**Reason.** The earlier rule that a part may not read a document or set the window, so the shell runs the part’s procedures, left a feature’s code in the shell and had that code run as the kernel. That is not the architecture.

**Replaces or amends.** Entry 22, where it said documents are parts and the kernel cannot read them. Entry 37, where it said whether the kernel may read the documents cell waits on Marc: the kernel holds the documents and reads them. The span question in REDESIGN.md §12 stays open. Own code starting without full stands.

**Where.** Marc, 2026-12-26, as passed on: remove those rules and write the design again, in the sentences above. Do not treat a span answer as settled.

## 39. The assistant is built into Rackmac, and begins with content alone (2026-12-26)

**Decision.** Rackmac has AI sessions of its own. One begins limited to the documents that the person gives it. The person can begin one that may also change Rackmac's programming. It belongs to Rackmac, not to Rally.

**Reason.** The owner asked for integration that can reach the whole programmable system, with permissions that decide whether a session is limited to content.

**Replaces or amends.** The place of the assistant in the order of work, where it came later. What is built is in [ASSISTANT.md](ASSISTANT.md). The rest there is the builder's choice, not the owner's word: three levels, a new conversation
for another level, and approval of every version of code. The owner was asked on 2026-12-26 whether one approval should do for a whole conversation, and has not answered. The stricter rule is in place until then, since it can be
loosened later.

**Where.** Marc, 2026-12-25: "Can you build in deeply integrated llm integration that can have access to the entire dynamic and program able system with permissions controls to determine if an ai session is limited by default to content or if it has access to adjust programming".

## 40. Claude Code connects to Rackmac from outside, and can only read and offer (2026-12-29)

**Decision.** Claude Code can connect to Rackmac. It is off by default and reads only at first. It can offer extensions, which the person approves in Rackmac before they run. There is no tool that runs any code.

**Reason.** A tool that runs any code would go round the permissions.

**Replaces or amends.** REDESIGN.md §12, question 7. How it is built is in [CLAUDE-CODE.md](CLAUDE-CODE.md); the rest there is the builder's choice: it reads all that is open, it is off again at each start, and it offers no changes to documents.

**Where.** Marc, 2026-12-29: "Yes", to this as it was recommended.

## 41. The assistant changes the open document at once, with marks and one step back (2026-12-29)

**Decision.** The assistant's changes go straight into the open document as the model writes them. They are marked in the text, and can be undone at once.

**Reason.** The owner wants to talk with the assistant beside a document and see it change.

**Replaces or amends.** Entry 39, where each change was shown before it was made. That is a setting now. The rest is the builder's choice: Undo Changes takes out all that was not kept and leaves what the person typed; Undo takes back
a request as one step; the files of the person's own parts are still shown first. How it works is in [ASSISTANT.md](ASSISTANT.md).

**Where.** Marc, 2026-12-29: "I love the idea of having a chat window next to a text document and telling it to make changes and having the AI make changes live to the text document instantly with some visual indication of the changes and a ln ability to undo the changes promptly".

## 42. The assistant reaches Claude with an API key, or through a Claude Code that is signed in (2026-12-29)

**Decision.** Settings offers both. Claude Code is used only when the person chose it, and only as they installed it and signed in to it.

**Reason.** The builder had recommended the key alone, because Anthropic's terms for Claude Code in other products can be read in two ways. The owner chose both.

**Replaces or amends.** The table of models in [ASSISTANT.md](ASSISTANT.md). A model at an address stays as it is. The rest is the builder's choice: Rackmac never sees the sign-in, and Claude Code gets no tools, files or settings of the person's.

**Where.** Marc, 2026-12-29: "Add Claude Code too", on a decision card, and: "For rack.sv use of Claude code we only want it to have the option to configure it to use alu keys or option on Ally use an already logged in Claude code instance", typed on a phone and read as: API keys, or optionally an already logged in Claude Code. And: "Rackmac should once configured to use Claude code automatically use the Claude connection as it was configured".

## 43. Each conversation with the assistant has an undo queue of its own, and the documents are edited directly (2026-12-29)

**Decision.** The assistant edits the text of open documents and does not only suggest. What it changed can be rolled back request by request, for the conversation one is in.

**Reason.** The owner wants to get back quickly from what a model did, and no corrected versions in the chat.

**Replaces or amends.** Entry 41, where only the last request could be taken back. The rest is the builder's choice: requests go back in order, the newest first; what the person typed stays; the queue is a second queue of Rally's over the
same record as the Undo key, which has a request as one step. How it works is in [ASSISTANT.md](ASSISTANT.md).

**Where.** Marc, 2026-12-29: "Unlike word or other ai exurirs, rackmac shoulder be directly exiting the text of open documents not merely offering suggestions or showing the corrected version in the chat conversations." And: "Have there be an undo queue that makes it easy to roll back rackmac ai model changes for the atmi chat sessions you are in", typed on a phone and read as: for the chat session one is in.

## 44. The assistant edits Word documents and spreadsheets themselves (2026-12-29)

**Decision.** In an open Word document and in a `.xlsx` file, too, the assistant changes the document itself. It does not offer suggestions or a corrected version in the conversation.

**Reason.** The owner wants this to be what sets Rackmac apart from Word and other editors with AI.

**Replaces or amends.** Issue #500 and [RICH-DOCUMENTS-DESIGN.md](RICH-DOCUMENTS-DESIGN.md), where the assistant's edits in a `.docx` were always tracked changes. The rest is the builder's choice: its changes are tracked, by the author "Assistant", only while
the person has Track Changes on. What it can and cannot change is in [ASSISTANT.md](ASSISTANT.md).

**Where.** Marc, 2026-12-29: "Unlike word or other ai exurirs, rackmac shoulder be directly exiting the text of open documents not merely offering suggestions or  showing the corrected version in the chat conversations.", typed on a phone and read as: other AI editors; should be directly editing.

## 45. Excise changes PDF files too (2026-12-29)

**Decision.** The program made from Excise that reads PDF files (entry 34) also makes the changes: highlights, notes, filling in forms, and taking out, turning and joining pages (#961). Rackmac has no PDF writer of its own for this, so
the rule that formats are native in Racket does not hold here.

**What it means.** A stranger's file is parsed only in the sandbox, also when it is changed. The messages for it are agreed with the Excise project in [PDF.md](PDF.md), section 2.8: Rackmac keeps the file as it was and a list of changes, and the program
shows and saves the file with them. That design is Claude's and not the owner's.

**Where.** A decision card in the thread "Open PDF files in Rackmac", answered 2026-12-29 at 13:06 UTC: "Yes, Excise edits too", against writing it in Racket and against no editing for now.

## 46. Parts ask when they use what is restricted, at a level the person sets (2026-12-29)

**Decision.** What the person writes in Rackmac is loaded, changed and kept without an approval. What reaches outside Rackmac is asked about when a part first uses it: files outside the open documents and the
notes folders, the network, other programs, what may be secret, and full access. How often is a setting, for all and for each of these: each time, once for each part, only tell me, never. The default is once.
For what is not the person's own the stricter of two levels holds, and that one starts as each time.

**Reason.** The owner's words: "I want to add more security over what emacs does without getting in the way do having a permission set where if you try to use certain restricted permissions it forces you to approve
or requires appprival or configurable level of approval would make sense. Security and safety go together but this y about controlling the user, it is helping them by making sure they know about potential unsafe
or security risks". The third sentence was read as "this isn't about controlling the user", which the owner was told.

**What it means.** Which permissions are restricted, the levels, the defaults, and that a part's file which another program has changed counts as somebody else's until the person says it is theirs, are Claude's proposal. The owner answered
"Sounds reasonable" to the description of the design. How it works, and what it does not protect against, is in [TRUST.md](TRUST.md), section 17.

**Replaces or amends.** Entry 5: the person's own code is no longer approved by its content. Entry 38: "own code starting without full stands" still holds, and what it starts with is now everything that is not
restricted, with a question for the rest. REDESIGN.md §12, question 2. Entry 40 stands: Claude Code reads and offers, and what it or the assistant wrote is somebody else's code here.

**Where.** The thread "Make Rackmac changeable live, with less ceremony", 2026-12-29, 23:52 and 23:55 UTC.

## 47. Emacs's shortcuts can be chosen, and are off until then (2026-12-30)

**Decision.** Settings > Shortcuts has the system's usual shortcuts, which stay the default, and those of Emacs.

**What it means.** Rally's key profile for Emacs says what the keys do in texts, fields and menus, and Rackmac's set of keys named `emacs` (`rackmac-shell/key-presets.rkt`) adds its commands. Which commands have which keys is Claude's choice.

**Replaces or amends.** The owner's rule of 2026-10-10, that no preset with Emacs's keys ships. Names, titles and help stay free of Emacs's words, but for the name of the setting's choice.

**Where.** A decision card in the thread that moves Rackmac to new versions of Rally, answered 2026-12-30 at 09:22 UTC: "Offer it, off by default".

## 48. Pictures, and extensions by strangers, run in sandboxed programs (2026-12-31)

**Decision.** Pictures are decoded in a program of their own, in the system's sandbox. After that, extensions by people the person does not know run in one too, each in its own.

**What it means.** The person's own extensions and those that ship with Rackmac stay inside it and can still change anything live. A stranger's extension cannot draw freely or replace Rackmac's functions, and takes about 130 MB and up to a second
to start. The first picture shows about a third of a second later. A system without a sandbox decodes pictures in Rackmac as before, and says so.

**Replaces or amends.** Entry 46 for extensions by strangers, whose compartment inside Rackmac stopped mistakes and not somebody who means harm.

**Where.** A decision card in the thread "Use more of Rally in Rackmac", answered 2026-12-31 at 02:55 UTC: "Both, pictures first".

## 49. Rackmac adopts Rally's commands, work and kinds, and keeps its own protection against runaway parts (2026-12-31)

**Decision.** Rackmac adopts Rally's commands, work (undo) and kinds once Rally's redesign has finished them (D17 there). It keeps its own compartments, strikes and invoker.

**What it means.** What Rackmac needs and Rally's lack goes to Rally as requirements ([RALLY-REDESIGN.md](RALLY-REDESIGN.md)). An endless loop in one of the person's own parts, or in one that ships with Rackmac, is still ended, and Stop still
works. Rackmac maintains that code itself. Rally #872, which would delete it, is not followed there.

**Replaces or amends.** The first part replaces entry 17 and section 4 of RALLY-USE.md for commands and undo.

**Where.** The first part was decided in the Rally project (its DESIGN.md, D17). The second: the project chat, 2026-12-31 at 15:14 UTC, "yes keep it", to "Should Rackmac keep its own protection against runaway extensions when it adopts Rally's framework?"

## Carried over from the deleted documents

Owner decisions that the deleted files recorded and that outlive them. Found by searching those files for decisions
attributed to the owner, not by reading every line; the behaviour of each is also held by the code and its tests.

| Date | Decision | Was in |
|------|----------|--------|
| 2026-10-10 | No Emacs compatibility preset ships | REPLAN §8 (also a product rule in DEVELOPMENT.md) |
| 2026-10-17 | Settings are a text-first file, `settings.rkt` in `#lang rackmac/settings`, parsed and never evaluated | REPLAN §6 |
| 2026-12-13 | Rackmac draws its own controls with `racket/draw`, not native controls; Skia stays possible later behind the drawing layer | HANDOFF 12-12 |
| before 2026-12 | For email, Outlook is the target and Apple Mail is not. Storage is SharePoint, OneDrive and plain folders. The PDF engine is PDFium, on every system (replaced by entry 34). ("Word editing happens in Word for the web" was replaced on 2026-10-18 and by entry 19) | DESIGN.md §10 |
| 2026-12-12 | The first extension to be built was Matters | PLATFORM-DESIGN §7 |
| 2026-12-13 | An extension describes a panel and does not draw its own view, for now (replaced by entry 22: a part may, with the grant) | PLATFORM-DESIGN §10.5 |
| 2026-10-17 | One owner for each open document: its undo is there, and everything else that shows it is worked out from it. Files are loaded and saved as bytes, by the kind of document | DESIGN.md §1 (now REDESIGN.md §3.12) |
| 2026-10-18 | "Rackmac never writes a comment or tracked change into a Markdown note. In formats that carry them natively (.docx, Docling) it shows them faithfully and, where editing is enabled, writes them only as that format's own attributed revisions and comments." | DESIGN.md §1 (also in PRODUCT.md) |
| 2026-10-19 | Notes, Docling pages and unstyled text in Word documents share one set of faces, sizes and spacing. Notes and Docling pages go dark in Dark Mode; a `.docx` page stays white; a setting makes every page light | DESIGN.md §1 |
| 2026-10-20 | A second setting, off by default, darkens the `.docx` page too | DESIGN.md §1 |
| 2026-10-21 | A table of a note that is edited in a grid is written back to the note as one change | DESIGN.md §1 |
| 2026-12-13 | Markdown Source or Formatted is chosen for each pane, not for the document | TEXT-ENGINE-DESIGN §4 |
| 2026-12-13 | A text with no structure of its own has paragraphs | TEXT-ENGINE-DESIGN §4 |
| 2026-12-13 | No rename of API names: "no Emacs names" covers only names and labels a person sees | PLAN 12-13 |
| 2026-12-13 | A CSV or TSV grid is a view over the tab's text | PLAN 12-13 |
| 2026-12-13 | Undo works across both panes of a split | PLAN 12-13 |
| 2026-12-16 | Fold triangles beside headings show on hover only; a folded section keeps its "…" chip | TRACKS |
| 2026-12-17 | A binary file opens no tab; a message says Rackmac can't open it | PLAN 12-13 |
| 2026-12-18 | Text pasted from another app appears exactly as pasted: Markdown-active characters are escaped; only Rackmac's own copy keeps its Markdown | PLAN 12-13 |
| 2026-12-18 | Enter and Tab repeat as in Word | PLAN 12-18 |
| 2026-12-19 | macOS, Windows and Linux are equal targets | TRACKS (also a product rule in DEVELOPMENT.md) |
| 2026-12-19 | Loading the built-in extensions may take up to 50 ms (replaced by entry 24) | PLAN 12-18 |
| 2026-12-19 | Crash recovery (`recovery.rkt`: writing, keeping and offering backups) is core; a file format, and anything a person could switch off and still have an editor, is an extension | FAST-PATH §10 |
| 2026-12-20 | The priority is an architecture that is a better, more modern Emacs, leaning into Racket rather than copying Emacs. The audience is professional office workers, and usability for them is one of the architecture's requirements | PLAN §1, FAST-PATH §13 |
| 2026-12-20 | macOS, Windows and Linux are equal targets in the plan too: no new native view (new UI is drawn with `racket/draw`), and a system service goes behind one interface with a path for each system | FAST-PATH §12 |
| 2026-12-20 | The developer IDE is an opt-in extension that an office worker never loads | FAST-PATH §13 |
| 2026-12-20 | Third-party extensions declare the files, network and programs they use and are held to it, with a grant in Settings; built-ins stay trusted | PLAN §8, FAST-PATH §13 |
| 2026-12-20 | A slow extension is offered for turning off, and a person's own one is turned off automatically after it has held typing up three times; one shared worker place, measured before adding more | PLAN §8 |
| 2026-12-20 | No limit on the core's size: what is checked is architecture, not size | FAST-PATH §14 |
| 2026-12-20 | Every file format is implemented natively in Racket; other programs are test references only. In-process FFI is decided case by case, and is approved for PDF rendering (replaced by entry 34) | FAST-PATH §15 |
| 2026-12-20 | Rally is its own repository, included in Rackmac as the submodule `rally/` | FAST-PATH §15 |
| 2026-12-21 | Third-party extensions require only the stable doors (`rackmac/api`, `rackmac/text-api`, `rackmac/services-api`, `#lang rackmac`, each extension's `api.rkt`); built-ins keep the internal modules; the private modules are refused to all | FAST-PATH §15 |
| 2026-12-21 | The setting `own-extensions-use-internals`, off by default, gives the person's own code the internal tier, labelled "may break on update" (#843) | FAST-PATH §15 |
| 2026-12-21 | Loading on first use (#618) comes after A7 | FAST-PATH §15 |
| 2026-12-21 | The extension API's release gates: a Scribble reference for the stable doors (#699), rackcheck as a test-only dependency (#700), and tabs through plain functions over a contracted tab value (#701) | FAST-PATH §15 |
| 2026-12-21 | Typing in a normal note (up to 512 KB) stays within 16 ms a key; huge notes are best effort (replaced by entry 24) | FAST-PATH §16 |
| 2026-12-29 | What a document's author restricts is said and not followed, in every format, unless the person turns on the setting for it. The file keeps the restriction. Files that need a password to open, and signed ones, are no matter of this | WORD-PROCESSOR.md, Restrictions |
