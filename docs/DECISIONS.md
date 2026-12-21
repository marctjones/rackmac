# Decisions

The owner's decisions about Rackmac's architecture and plan, newest last. Append only: a decision that changes an
earlier one gets a new entry that names it. Each entry has the date (UTC), the decision, the reason and where it
was made.

Decisions made before this log began are in `FAST-PATH-DECISIONS-2026-12-19.md` and the dated plans; they move here
when those files are retired.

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

**Still open from the same proposal.** Which design documents to delete; the new milestones and issues.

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

**Decision.** The text library (the rope and edit model, today `rackmac-text`) becomes a neutrally named package in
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
