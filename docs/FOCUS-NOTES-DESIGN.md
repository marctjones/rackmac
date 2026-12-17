# Focus: notes and tasks for starting work and coming back to it

_Status: design proposal (2026-12-16), from a conversation with the owner, checked against the research in
[research/FOCUS-EVIDENCE.md](research/FOCUS-EVIDENCE.md) (§10). Nothing here is built or filed. It
follows [PRODUCT.md](PRODUCT.md) (lawyers writing confidential notes; an office app) and builds on pieces already
designed elsewhere: Today (#297) and Meeting Notes in [PROFESSIONAL-TOOLS-DESIGN.md](PROFESSIONAL-TOOLS-DESIGN.md),
Matters (`ext/matters.rkt`), Tags (`ext/tags.rkt`), the Library index, and the Assistant's local Ollama provider
([ASSISTANT-DESIGN.md](ASSISTANT-DESIGN.md) §11). "Focus" is a working name; the owner picks the real one._

_Priority: under the owner's priority path of 2026-12-16 (text engine first, TRACKS.md "Start here"), this waits.
Pieces that are pure logic (the parked store, the capture parser) can be written as a built-in extension, like
`ext/matters.rkt`, when the owner says to start._

## 0. The short version

- **The problem it solves:** work that never gets started, and work that gets interrupted and never resumed.
  It does not try to organize everything.
- **Nothing pushes.** No notifications, no badges, no sounds. The app remembers for the person and shows what it
  remembers in places they already look.
- **Nothing accuses.** No red, no "overdue", no counts of what is left, no streaks. Old items go quiet instead
  of piling up.
- **Park and resume** is the center: one keystroke (or none) saves where you were and what you meant to do next;
  coming back opens the exact spot with that line beside it.
- **One next step, not a list.** The mode opens on a single next step; lists are one action away. Capture
  everything, show one thing.
- **Start small:** every task can carry a tiny first step, and starting a task opens the work itself. A task being
  avoided can be marked **Dreaded**: only its first step shows, with an optional ten-minute limit.
- **Later:** one key jots a stray thought or worry without leaving the task.
- **A daily card the tool assembles** stands in for the daily review that ADHD therapy teaches; skipping it costs
  nothing.
- **Four kinds, sorted by what brings each back** (§5.1): Do, Waiting (a check-back point), When (an event, not
  a date, where possible) and Agenda (opening that person's 1:1 note). Admin, Dreaded and hard deadline are marks
  any of them can carry. None is asked for at capture.
- **Capture by pasting:** a Webex message, an email or a meeting-note line becomes a task with its source text
  kept, without any integration.
- **Work only.** No personal or health data, ever; no mood or energy tracking in this version.
- **A local model helps later, optionally** (§7): it drafts the "next I was going to" line, pulls action items
  out of meeting notes, and suggests first steps. Everything works without it.

## 1. Who and what for

The owner is a director-level lawyer managing a small team at a large company. Work arrives through **Webex**,
**email** and **meetings** (meeting notes). The needs, in the owner's words where possible:

1. **Starting tasks** is where things break down most.
2. **Getting interrupted** mid-task "and not remembering to go back and finish it."
3. **Notifications** "often just stress me out because now it is one more thing to track."
4. **Low-capacity days** happen: little gets done at the computer beyond checking Webex for anything urgent and
   attending scheduled meetings. The design must not punish those days and should make the next day cheaper.
5. **No calendar, email or Webex access for now**; integrations come later.
6. **Work only.**

Most task apps make point 4 worse: a growing, red, counted backlog reads as a verdict and makes the next day harder
to start. The rules in §2 exist to break that loop.

## 2. Design rules

These are rules, not preferences: a later change that breaks one needs the owner's word.

| # | Rule | Why |
|---|---|---|
| R1 | No notifications, pop-ups, badges, sounds or bouncing Dock icon from this mode. | Each one is "one more thing to track". |
| R2 | No red, no "overdue", no count of open items anywhere in this mode. A past date reads "still open". | A counted backlog makes starting harder. |
| R3 | At most three parked items shown; the rest fold under "+N more", the one count this mode shows. | Out of sight is forgotten; a full wall is avoided. |
| R4 | Nothing is required at capture: no project, tag, date or priority. | Deciding at capture time is where systems stop being used. |
| R5 | Items untouched for 21 days (a setting) move to **Set down**: searchable, restorable with one click, never shown as a list unless opened. A task with a real deadline (`due` date) never sets itself down. | Old items go quiet instead of piling up; legal deadlines must not vanish. |
| R6 | The app's own words are plain and neutral: no praise, no scolding, no exclamation marks, and no "be kind to yourself" copy either. | Shame drives withdrawal; many people also distrust self-compassion messages (§10). |
| R7 | Everything lives in plain Markdown files in the Library. | Starting over or switching tools never loses history. |
| R8 | Work data only. No mood, energy or health fields. | Work files on a work machine are company records. |
| R9 | Every model feature is a suggestion the person accepts; the mode works fully with no model. | §7. |
| R10 | Anything the app brings back (a parked item, a set-down item, an old task) comes with one small next step, never alone. | Shame leads to withdrawal when a failure looks beyond repair, and to repair when it looks fixable (§10). |
| R11 | No streaks, in any form, ever. | Pointing out a broken streak reduced persistence (§10). |
| R12 | The mode's home is one next step. Lists (inbox, Parked, I owe, Waiting on) are one deliberate action away, never the default. | Capture everything (ADHD practice) but do not make anxious or depressed users face an unbounded list ([profile analysis](research/FOCUS-PROFILE-ANALYSIS.md) §3). |
| R13 | No manufactured urgency, no "hardest first" default, no timer cycles. | Urgency aggravates anxiety; graded starts are the depression and anxiety practice; Pomodoro evidence is mixed (profile analysis §4). |

**Conflict to settle:** PROFESSIONAL-TOOLS-DESIGN plans the Today view (#297) with an "overdue" section. Under R2
either Today's heading becomes "Still open" for everyone, or Focus has its own view and Today stays as designed.
Recommended: change Today, since the softer wording costs nothing for other people.

## 3. Park and resume

### 3.1 Parking on purpose

**Park** (a command with a shortcut, proposed ⌥⌘P; not yet checked against the keymap or `shortcuts-test`) does three things:

1. Saves the document and records a **breadcrumb**: file, cursor position, scroll position, time.
2. Shows a one-line field under the document: _Next I was going to…_ Type a few words and press Return, or press
   Return or Escape to skip. The field never blocks; clicking elsewhere keeps an empty breadcrumb.
3. Puts the item at the top of the **Parked** shelf.

### 3.2 Parking automatically

The person who most needs parking is the one who forgets to park, and the research on resuming work found
automatic "what I was doing" cues worked better than notes alone (§10). So Rackmac records a breadcrumb with no line
when a document **edited in the last few minutes** is left without being closed, in any of three ways:

- switching to another tab or document in Rackmac;
- Rackmac losing focus to another app;
- **no keystroke or click in Rackmac for a few minutes** (a setting, default 3) after editing. This one matters
  most: Webex runs only on the owner's Windows machine, so when it interrupts work done on the Mac, Rackmac never
  loses focus and the first two triggers never fire.

The breadcrumb records what the person was looking at (file, position, the paragraph's opening words, the last
few edits), since concrete, chronological cues of recent activity were the ones that helped. The shelf shows it in a quieter style ("Parked
automatically"). Saving, closing or ticking the task clears it. Nothing is shown at the moment of leaving.

### 3.3 The Parked shelf

A sidebar section (the section host of PLATFORM-DESIGN §10), above the Outline:

```
Parked
  Vendor indemnity memo — "check the cap in §7.2"      2 h
  Priya 1:1 agenda — (parked automatically)            yesterday
  DPA redline — "reply to Sam's comment on 4.1"        Mon
  +4 more
```

- Clicking a row reopens the document at the breadcrumb, with the _next_ line shown in a quiet bar above the text
  until the first keystroke.
- When the window comes forward after more than an hour away, the most recent parked item appears as one quiet line
  at the top of the window ("Parked: Vendor indemnity memo, check the cap in §7.2"). It is not a notification: it
  is drawn in the window, makes no sound, and goes away on its own when the person starts typing anywhere.
- A row's menu: **Resume**, **Unpark** (done with it), **Set down**.

### 3.4 Storage

Breadcrumbs live in one Markdown file in the Library, `Focus/parked.md`, one list item per breadcrumb, with the
position kept as a link fragment, so the file stays readable and editable by hand:

```markdown
- [Vendor indemnity memo](../Matters/Acme/indemnity.md#L212) — check the cap in §7.2 <!-- parked 2026-12-16T10:42 -->
```

(**verify** the fragment form against the Library's link resolver; the timestamp may move to front matter per item
if the Markdown engine prefers.) A line number goes stale as soon as text is added above it, so the breadcrumb
also keeps a short quote of the text at the cursor; resume finds that text first (or a text-engine anchor, once the
engine offers one) and falls back to the line number.

## 4. Starting

- **First step.** A task line may carry a first step after `→`:
  `- [ ] Respond to DPA redline → open Sam's email and read only his first comment`.
  Today and the shelf show the first step, not the whole task.
- **Starting means opening.** A task that links to a document (`[[DPA redline]]` or a path) opens it with **Start**;
  a task with no link opens the note it lives in, at the task line.
- **Just one** (a command and a view): one task and its first step, full width, nothing else. **Another** shows a
  different one; **Start** opens it; Escape returns. The choice is simple and visible: the most recently parked
  item first, then the most recently captured, never "most important". The app does not rank the person's work.
- **Done log.** Ticking a box, unparking, or the command **Log Done…** (a free line, for unplanned work: "talked
  Priya through the escalation") appends to `Focus/done/2026-12-16.md`. The log is never compared with anything.
  It exists so that "attended 4 meetings, cleared 2 urgent Webex threads" is on record for the person, on any day.
  It is shown during the workday and at its end, never pushed in the evening: a small study found that writing a
  list of completed tasks at bedtime slowed falling asleep compared with writing a to-do list (§10).
- **Clean slate, offered only after a bad stretch.** When the person comes back after several days with no
  activity in Rackmac, or on a Monday or the first of a month, one quiet line offers **Start Clean**: every open
  item moves to Set down (deadlines excepted, R5), one click restores it all. It is never offered to someone in
  the middle of a productive run, and never announced ahead ("a fresh start is coming Monday"), since resets
  demotivated people who were doing well and an upcoming fresh start invited slacking now (§10).

### 4.1 Later: a jot for stray thoughts and worries

While working, a thought arrives: "did Sam ever reply about the audit clause?" Acting on it is a self-interruption,
and self-interruptions slowed the main task more than outside interruptions in one study. **Later** (one shortcut)
opens a one-line field at the bottom of the window; Return files the line in `Focus/later.md` and puts the person
back exactly where they were. It is the ADHD therapies' "distractibility delay" and anxiety therapy's "worry
postponement" in one gesture. Later items appear on the daily card (§4.3) and in the inbox; nothing else asks about
them.

### 4.2 Dreaded

A task the person is avoiding can be marked **Dreaded** (a menu item; stored as a `#dreaded` tag so it is plain
text). A dreaded task:

- shows only its first step, never the whole task, and asks for one if it has none (M4 can draft three);
- offers **Ten minutes**: a quiet elapsed bar under the document, no sound; at ten minutes it says "You can stop
  here" once and stays out of the way if the person keeps going;
- when the first step is done, offers the next small step rather than the whole remainder.

This is behavioural activation's graded task and anxiety therapy's stepwise approach. It is never "do the hardest
thing first", and the app never marks anything dreaded on its own.

### 4.3 The daily card

The first time the window comes forward each day, the top of the window shows one card, assembled by the tool from
what already exists, no input asked:

```
  Parked:   Vendor indemnity memo — check the cap in §7.2
  Later:    2 jots from yesterday
  Next:     DPA redline → open Sam's email and read his first comment
```

There is no greeting. Any keystroke or click elsewhere dismisses it; it does not come back that day; missing it entirely costs nothing.
It stands in for the daily planner review that adult ADHD therapy treats as core, without being a ritual to keep.
No counts beyond the Later number, which links to the jots.

## 5. Capture without integrations

- **Paste as Task** (shortcut to choose; not ⌥⌘V, which sits beside Paste as Plain Text ⇧⌥⌘V and is Move in Finder): the clipboard becomes a task in `Focus/inbox.md`. The first line (trimmed to
  ~80 characters) becomes the title; the whole text is kept below it as a quote, with a `source:` of `webex`,
  `email` or `paste` (chosen from a small menu that remembers the last choice). Later integrations write the same
  shape, so nothing about the inbox changes when they arrive.
- **Attach a next step later, lightly.** Capture asks for nothing, but the relief from a nagging unfinished task
  came from making a specific plan, not from writing the task down (§10). So the inbox offers, when the person
  opens it (never as a prompt), a one-line "first step?" field beside each item without one; M4 can draft it.
- **Quick Capture** (a global shortcut when Rackmac is running; **verify** that `racket/gui` can register one without a new dependency, else a Dock-menu item and an in-app shortcut): one line, Return, gone. Goes to the inbox.
- **Meeting notes.** The Meeting Notes template already planned (PROFESSIONAL-TOOLS-DESIGN, `meeting-notes`) is
  the place notes are taken. Any `- [ ]` line in a meeting note is a task where it stands; nothing is copied. A line
  `- [ ] @Sam send revised DPA` is something owed to the person and goes to **Waiting on** rather than their own list.
- **I owe / Waiting on.** Two filtered views over all open boxes: without an `@name` (I owe) and with one (Waiting
  on). Each 1:1 note can show "Waiting on Sam" for the report it belongs to. Both are opened on request only and
  never appear on the home view or the daily card, so they cannot become something to check over and over (R12).
  Check-back points for Waiting items are in §5.1.

### 5.1 Kinds of item: sorted by what brings each one back

Ordinary task apps sort items by **type** (task, project, someday). This mode sorts them by **what will bring
each one back** to the person. The reason is the strongest finding in the prospective memory research for adult
ADHD: remembering to act **when a time comes** is reliably impaired, while remembering to act **when something
happens** ("when I open Lee's 1:1 note") is much less so (§10). So every kind below except Do is defined by a
trigger, and an event is preferred to a date wherever one exists. No study has tested task categories directly;
the kinds are an inference from that research, and "waiting for" and "someday" lists come from the Getting Things
Done tradition, which has no trials.

| Kind | Example | What brings it back | Where it shows |
|---|---|---|---|
| **Do** (the default) | Reply to Sam on the audit clause | Being the next step | The home view (R12), Just one, the inbox |
| **Waiting** | Sam to send the revised DPA | A check-back point: an event where possible (Sam's reply pasted in closes it, M11), a date otherwise | Nowhere until its check-back comes; then once, quietly, on the daily card with a ready next step ("Ask Sam where the DPA is", M19 can draft it) |
| **When** (can't be done yet) | Once the Q2 budget is approved, start the vendor RFP | An event first: a document arriving, a matter opened, a name or phrase appearing in a paste. A date only as a fallback | Out of sight until its trigger; then on the daily card, with its first step |
| **Agenda** | Raise the hiring plan with Lee | Opening that person's 1:1 or meeting note | At the top of that note, as unticked boxes; ticked there, done |

**Stored as plain text**, so the kinds are readable and editable by hand (**verify** the exact markers against the
Markdown engine and `ext/tags.rkt`):

```markdown
- [ ] Reply to Sam on the audit clause
- [ ] @Sam send revised DPA · back Fri
- [ ] start vendor RFP · when "Q2 budget approved"
- [ ] for @Lee: raise the hiring plan
```

`@Sam` already means "Sam owes this" (§5); `back` is the check-back point; `when` holds the trigger phrase;
`for @Lee` files the line to Lee's next 1:1 note.

**Rules for kinds:**

- **Never asked for at capture** (R4). Everything captured is Do until the person or the model says otherwise. The
  model (M20) suggests a kind from the wording ("waiting on Sam", "once X is approved", "raise with Lee"); the
  person accepts with one key or ignores it, and the item stays Do.
- **A Waiting or When item with no trigger gets a default check-back** of one week (a setting), so nothing can
  disappear for good. A check-back that passes reads "still open", never "overdue" (R2).
- **Kinds are not lists to review.** Waiting and When have filtered views for when the person asks, but neither
  appears on the home view, and the Waiting view is never offered as something to check (R12; checking for replies
  is the anxious loop this design avoids).
- **"Someday" is not a kind.** It is what Set down (R5) already does. Thoughts with no action stay in Later (§4.1)
  and are sorted there (M15).

**Three attributes, which any kind can carry, also suggested and never required:**

| Attribute | Stored as | What it changes |
|---|---|---|
| **Admin** (versus substantive) | `#admin` | Scheduling, forms, filing and approvals. On a low-capacity day Just one may offer "three admin items, about ten minutes each" (§6). On an ordinary day the home view prefers substantive work, so admin does not crowd it out. Admin items are kept apart on purpose: they are the work people do instead of the dreaded work, and batching them is common practice, but neither point has trial evidence. |
| **Dreaded** | `#dreaded` | §4.2: only the first step shows, with an optional ten minutes. |
| **Hard deadline** | `due 2027-01-15` | A real date, usually a legal one. It never sets itself down (R5), stays visible on the daily card from a week before (a setting), and is the only thing in this mode shown with a date. Still no red and no "overdue" (R2). |

**Waiting on the team versus outside parties.** The person manages a team, and the two follow-ups work differently:
a report's item comes back in that report's 1:1 note (Agenda's trigger), while an outside counterparty's needs a
check-back date. The tool tells them apart from a list of team names (`Focus/team.md`, one name per line, written
once) and never asks at capture. This split is the design's own inference, not research.

## 6. Low-capacity days

On those days the person still checks Webex for anything urgent and goes to meetings. The mode meets them there:

- Opening the meeting note before a meeting is one click from the Library or the switcher. Boxes written there are
  real work and land in the done log when ticked.
- **Just one** offers the smallest parked item. Ignoring it is fine and leaves no trace. If there is no parked
  item, it may offer a short run of admin items instead (§5.1), since those need the least starting.
- Nothing accumulates against the person: R2 and R5 mean the next morning looks the same as it would have.
- The app cannot do more than that, and should not try: no prompts asking why, no check-ins.

## 7. A local open-weight model

### 7.1 What it is for, and what it is not

A model helps exactly where the person has to **write a small thing at the worst moment**: the _next_ line when
interrupted, a first step when stuck, a title for a pasted message, the action items at the end of a meeting. It
drafts; the person accepts with Return or ignores it.

It is **not** for: a chat window to manage (one more thing to track), ranking or prioritizing the person's work,
reading mood or "detecting" a bad day from writing (R8; surveillance of the user by their own tool), summarizing
the legal substance of a matter as if it were authoritative, or acting on anything without a keypress.

### 7.2 Features, in order of value

| # | Feature | Model input → output | When it runs | Without a model |
|---|---|---|---|---|
| M1 | **Draft the _next_ line** when parking | the last ~2,000 characters edited and the cursor's paragraph → one line under 15 words | in the background while the person types, every few minutes of editing, so it is ready the instant Park is pressed; a stale draft is dropped | the field is empty |
| M2 | **Pasted message → task** | the pasted text → title, who asked, the ask in one line, any date mentioned (as written, never inferred) | on paste, ~1–2 s; the task is created at once with the plain title and the fields fill in when ready | first line as title |
| M3 | **Action items from a meeting note** | the note → candidate lines such as "I'll send…" or "Sam to check…" not yet written as boxes | on command **Find Action Items**, or when the note is closed | nothing |
| M4 | **Suggest a first step, then the next one** | the task and its linked document's title and first paragraph → three tiny physical steps; when one is done, what the person just wrote → the next step only | on command, from the task's menu or Just one; the next step when a step is ticked | the person writes it |
| M5 | **Where was I?** | a parked document's recent edits and its _next_ line → three lines | when resuming something parked more than a day ago | the _next_ line alone |
| M6 | **Find by meaning** | embeddings of Library paragraphs → "the thing about the data transfer clause" finds it | index built in the background on idle; search on demand | the Library's word search |
| M7 | **Done log in words** | the day's ticked boxes, parks and edits → three or four plain lines | on command only | the raw list |
| M8 | **Reconcile duplicates** (§7.2.1) | open tasks → embeddings propose look-alike pairs; the model judges each pair against a strict sameness rule | in the background after capture; shown only when the inbox is opened | duplicates stay; nothing is lost |
| M9 | **Prepare the workspace** (§7.2.2) | the task, its source quote and matter → a named note in the matter folder with the source quoted and a heading skeleton | when Start is pressed, and in the background for the most likely next task | Start opens an empty note named after the task |

M1, M2 and M3 address the two named problems directly; build them first. Each suggestion shows in a quiet style,
and accepting it is one keypress. Wording rule R6 applies to the model's output: the prompt forbids praise, urgency
and judgment, and a tiny post-filter drops lines containing words such as "overdue", "urgent", "should have" from the model's
own framing (M1, M4, M5, M7) only. Text taken from the source in M2 and M3 is never filtered: a Webex message that
says "urgent" keeps the word, because spotting urgent messages is exactly what the person relies on.

**Latency budget.** If a suggestion is not ready when the person needs it, they do not wait for it: no spinner
blocks anything. M1 and M9 are precomputed for this reason.

#### 7.2.1 Duplicates: capture freely, reconcile later

Writing a task down again instead of checking whether it is already there is the **right behaviour** to support.
Checking costs time at the worst moment, and checking is the habit anxiety treatment tries to reduce. So Focus never
asks "is this already on your list?" at capture. It makes duplicates harmless instead:

- **Capture is unchanged:** type, Return, saved.
- **Optional quiet hint while typing:** if an open task is a close match, one dim line under the field says
  "already captured: Reply to Sam re Northwind audit". Return still captures; the hint is never a question. The
  tool did the checking, so the person did not have to.
- **Background reconciliation:** an embedding model (M6's) proposes look-alike pairs among open tasks; the language
  model judges each pair against a strict rule: **same action, same matter, same person or counterparty**. Similar
  wording is not enough ("review Acme NDA" and "review Globex NDA" are different tasks). Pairs the model judges the
  same become suggestions.
- **Suggestions appear only when the inbox is opened:** "These look like the same thing", with **Merge** and **Keep
  both**. Nothing merges itself. Keep both is remembered, so the pair is not suggested again.
- **A merge loses nothing:** the kept task gathers every wording and capture date as a quoted list beneath it, and
  the merge is one undo step and can be split again from the task's menu.
- **Repeated capture is a signal, not a score:** when the same task has been captured three or more times, the inbox
  offers, once, "This keeps coming up. Want a first step?", leading to Dreaded's flow (§4.2). No count is shown.
- **Model size:** the 2026-12-16 check (§7.5) found the 4 B model not good enough for this judgment; M8 uses the
  on-demand model (Qwen3.5-9B or gpt-oss-20b), and ships only after the evaluation set reaches the bar in §7.5.

#### 7.2.2 Preparing the workspace

Breaking a task into a list of steps is itself a task, and a full breakdown becomes one more list. What lowers the
cost of starting most is having the place to work already set up. So **Start** (§4) on a task does the setup:

- creates a note named after the task in its matter folder (`ext/matters.rkt`'s current matter, else the inbox's
  folder), or opens the linked document if there is one;
- quotes the source (the pasted Webex message or email, M2) at the top, with who asked and when;
- adds a **skeleton of headings** drafted from the source text only (for a reply: "Their change", "Our position",
  "Proposed language"); never legal substance, which is where small models invent;
- puts the cursor on the first blank line, with the first step shown in the quiet bar above.

M9 runs in the background for the task most likely to be started next (the top of Just one), so Start is instant.
The prepared note is not written to disk until Start is pressed, so unused preparations leave nothing behind.
Steps after the first come one at a time (M4), from what the person just wrote; the whole breakdown is never shown.

### 7.3 Hardware and models

Two machines (checked 2026-12-16):

- **The Mac: Apple M5, 24 GB** of unified memory. It does **not** run Webex. Ollama 0.40.22 is installed
  (Homebrew cask `ollama-app`) and `qwen3.5:4b` is pulled.
- **A ThinkPad, 32 GB RAM, Windows 11, no discrete GPU** (processor to confirm). It runs Webex. Windows follows
  macOS here as everywhere (Windows work is labelled `platform:windows` and deferred), but nothing in this design is
  Mac-only.

The tasks are **short extraction and rewriting jobs** over text the person supplies. Small models suit them, with
one firm limit: small models invent facts when asked to recall knowledge (an independent benchmark put 4–9 B models
around 80% on knowledge-recall hallucination). So every prompt **extracts from or restates the given text only**,
and every suggestion is shown beside its source.

| Role | Model (Dec 2026) | Memory at 4-bit | Mac M5 24 GB | ThinkPad 32 GB |
|---|---|---|---|---|
| M1, M2, M4, M7 (default, kept loaded) | **Qwen3.5-4B** or **Gemma 4 E4B**, both Apache 2.0, thinking turned off | ~3–4 GB (Ollama's `qwen3.5:4b` is 4.0 GB on disk) | fast; always resident | background jobs only; measure once on the machine |
| M3, M5 (on demand) | Qwen3.5-9B (~6 GB), gpt-oss-20b (12.1 GB measured by Apple on an M5 24 GB), Gemma 4 26B MoE (~4 B active) | 6–16 GB | fits, loaded on demand and unloaded after; with no Webex on the Mac there is room | MoE models are the better fit on CPU; no credible measured speeds found, so treat as background |
| M6 embeddings | **Qwen3-Embedding-0.6B** (Apache 2.0); EmbeddingGemma 308 M as a lighter option | <1 GB | trivial | trivial; build while idle and plugged in |
| watch, not ship | Qwen4-35B-A3B (released 2026-12-03; ~57 B stored parameters) | too large for 24 GB | no | no |

M6 combines embeddings with SQLite-style full-text search: names, matter numbers and dates are found better by
words than by meaning. Windows NPUs (Foundry Local / Windows ML) are a possible later path with a short curated model
list; not the main path.

**Runtime:** Ollama, which ASSISTANT-DESIGN §11 already chose as the local provider, runs on both macOS and
Windows and serves an HTTP API; it accepts a JSON schema in its `format` field, which M2 and M3 use (the output is
still validated). Rackmac talks to it with the standard library (`net/http-client`, `json`) and never installs,
starts or updates it, or downloads a model (§11.2's rule). Because llama.cpp's `llama-server` and LM Studio offer
the same OpenAI-compatible shape, the endpoint stays swappable. Focus adds no second model path: it is one more
client of the Assistant's provider layer, with its own small prompts.

**Runtime safety rules** (from 2026's Ollama advisories, CVE-2026-7482 and CVE-2026-5757, and scans finding many
Ollama servers open to the internet): connect only to `127.0.0.1`; read `/api/version` and decline to run on a
version older than the last security fix; use only pinned local model tags so text can never go to a cloud-hosted
model; never call model-creation or download endpoints. Other programs on the same machine can reach a local HTTP
server, so an embedded runtime is a possible later hardening step.

**Batteries and heat.** Background work (M1 drafts, M6 indexing) pauses on battery below a set level; otherwise it
runs only after a few seconds of idle.

### 7.4 Confidentiality and policy

- **Nothing leaves the machine** when the provider is Ollama on `localhost`; this is the main reason to use a local
  model for work notes at all. Focus refuses to run M1–M7 against a remote provider unless the person turns that on
  per folder through the Assistant's privacy gate (ASSISTANT-DESIGN §4.1).
- **Company policy still applies.** Large employers often restrict AI tools, local ones included, and the notes are
  confidential and may be privileged. The owner should confirm with their security and legal teams before using M1–M7
  on work data; the mode ships with the model features off.
- **No logs of prompts or outputs** are kept; accepted suggestions are ordinary text in ordinary files, and nothing
  marks them as machine-written beyond the person's own choice to keep them.
- **Licences:** use Apache 2.0 or MIT models only (Qwen3.5, Gemma 4, gpt-oss as of Dec 2026). The Llama licence's
  700-million-monthly-user clause and use policy make it a poor fit for a very large employer. Some employers also
  restrict models by country of origin whatever the licence; Gemma 4 and gpt-oss are U.S.-origin alternatives to
  Qwen.

### 7.5 Testing

Model features are tested against a fake Ollama server with recorded responses (ASSISTANT-DESIGN's
`tests/assistant/fake-ollama.rkt`), so CI never needs a model. Prompt quality is checked by a small evaluation set
of **invented** Webex messages, emails and meeting notes in `tests/focus/eval/`, never real work content, run by
hand against the installed model and scored on simple checks: title under 80 characters, no invented dates, no
banned words, action items found.

**Duplicates (M8)** have their own set, `tests/focus/eval/duplicates.rktd`: invented task lists with the correct
groups, including traps (same wording, different counterparty). `racket tools/focus-eval.rkt [MODEL]` sends each list
to the local Ollama and reports, over all pairs, **false merges** (pairs the model joined that are different tasks)
and **missed duplicates**. A false merge is the costly error, since it can hide a task; the bar for shipping M8 is
**no false merges** across the set and most duplicates found. The tool is never run in CI.

Baseline, 2026-12-16, `qwen3.5:4b` with thinking off and temperature 0, two runs (identical): **found 18 of 28
duplicate pairs (64%), with one false group per run**. It joined four Contoso items that are three different tasks
(a renewal date, a signature status, and telling the manager), which counts as five false pairs a run. It kept every
different-counterparty trap apart (Acme/Globex, Fabrikam/Tailspin) but missed abbreviations such as "COI" for
insurance certificate and "LoL" for limitation of liability. Conclusion: the 4 B model may drive the capture-time
hint (a wrong hint costs nothing); merge suggestions wait for the on-demand model to pass the bar.

`qwen3.5:9b` (7.6 GB in Ollama), same settings, two runs: **no false merges, but only 9 of 28 pairs found (32%)**.
It is safe and timid: it missed every abbreviation ("LoL", "COI"), "Omars review" without the apostrophe, and the two
1:1 agenda lines. Its two runs differed in one case despite temperature 0, so results need several runs. Next
experiment, before trying a larger model: ask about **one candidate pair at a time** (as M8 does in the design, with
embeddings proposing pairs) instead of grouping a whole list, and give the model the matter and people names; both
should raise recall without loosening the sameness rule.

### 7.6 More model features, by tier

**What a small model can be trusted with:** work whose answer is already in the text the person gave it, where a
wrong answer is visible and cheap to ignore. **What needs a larger model or a person in the loop:** anything that
needs knowledge, judgment across many documents, or substance, and any action whose mistake would hide something
(a merge, an automatic close). Each feature below gets its own invented evaluation set, like
`duplicates.rktd`, before it ships (§7.5), so "is the small model good enough?" is measured, not assumed.

Three tiers:

- **Tier 1, local, always on:** the small resident model (§7.3), running in the background. Nothing leaves the
  machine.
- **Tier 2, local, on request:** the on-demand model (Qwen3.5-9B, gpt-oss-20b), loaded when a command needs it.
- **Tier 3, a large hosted model (Sonnet or Opus), on request, only for folders the person has cleared** through
  the Assistant's privacy gate (ASSISTANT-DESIGN §4.1), with the indicator showing. It is off until the person
  confirms that their employer allows it for this material, including privileged material (§7.4).

#### Tier 1: bookkeeping and small helps

| # | Feature | What it does | Why (practice it follows) |
|---|---|---|---|
| M10 | **Close loops** | A pasted message ("Thanks, signed") or a line the person writes ("sent to Sam") → suggests ticking the matching open task, with both texts shown. Never ticks on its own. | Open loops cost attention (ADHD); closing them is bookkeeping nobody does |
| M11 | **Waiting-on capture** | "Sam will send the revised draft Monday" in a paste or meeting note → a Waiting on entry with its source; a later message from Sam → suggests closing it. | Removes anxious "did they reply?" checking |
| M12 | **Promises in the person's own writing** | While drafting, "I'll send you the redline tomorrow" → one dim offer to file it under I owe. | Commitments made in passing get lost (ADHD) |
| M13 | **Which matter?** | Suggests a capture's matter from the existing matter names (`ext/matters.rkt`); choosing from a fixed list. | "One place" without filing effort |
| M14 | **Neutral, verb-first titles** | "STILL haven't done the Acme thing ugh" → "Acme: reply on renewal terms"; "DPA" → "Reply to Sam on the Northwind DPA audit clause". The original wording is always kept beneath. | CBT for all three conditions targets self-criticism; tasks should start with a physical verb (ADHD practice) |
| M15 | **Sort Later jots** | Suggests, per jot: a task, a question for someone, or a thought with no action. The person decides; the label is never shown as a judgment. | Anxiety therapy separates worries one can act on from those one cannot |
| M16 | **1:1 agendas** | Finds mentions of a team member across notes, untagged ones included, and offers them for the next 1:1 note. | Managers lose "I meant to raise that" |
| M17 | **Dates as written** | "Before Thursday" → a suggested calendar date counted from the capture date; ambiguous phrases are flagged, never guessed; the words are kept. | Time blindness, without invented dates |
| M18 | **The first sentence** | In a prepared workspace (M9), one opening sentence from the headings and the quoted source, for the person to rewrite. Editing costs less than starting. | Behavioural activation's smaller first step, applied to the blank page |
| M19 | **Holding reply** | One keypress drafts "Got it, I'll come back to you by Friday" in the person's register; the date becomes an I owe item. | Turns an open worry into a dated commitment; closes the loop for the other person |
| M20 | **Suggest a kind** | From the wording, suggests Waiting ("Sam will send…"), When ("once the budget is approved…"), Agenda ("raise with Lee") or the admin mark ("schedule", "submit the form"), with the trigger filled in. One key accepts; ignoring it leaves a Do item. | Sorting by trigger without a decision at capture (R4, §5.1) |

**Left out on purpose: tone checks** ("does this sound curt?"). Re-checking messages is a form of reassurance-seeking,
which anxiety treatment tries to reduce. If the owner wants one later, it runs once per draft, never on repeat.

#### Tier 2: local, on request

- **M8's merge judgments** (§7.2.1) once the model passes the bar.
- **Summaries of a pasted thread,** with the source one click away; accuracy falls with length, so long threads go
  to Tier 3 if cleared.
- **Where was I?** (M5) for long documents.

#### Tier 3: a large hosted model, cleared folders only

| # | Feature | What it does |
|---|---|---|
| L1 | **What is blocking this?** | Reads a matter folder and answers who is waiting on whom and what blocks progress, citing the notes it used. |
| L2 | **Legal drafting** | First drafts of a memo or a response to counsel, comparisons of clause versions, issue-spotting in a redline. Always a draft for the lawyer's review, with its sources cited; never presented as authority. |
| L3 | **Plan a project** | Turns "prepare the Q2 privacy program update" into steps, dependencies and owners. Focus still shows only the first step (R12); the plan is a note the person can open. |
| L4 | **Briefings** | Before a meeting, one page from every prior note on that matter; for a matter dormant for months, "where this stands". |
| L5 | **The week for the role** | Drafts the team status update from the week's notes, and drafts delegation messages for items the person chooses to hand off. The model never chooses whom to delegate to. |
| L6 | **Think it through** | When stuck ("I don't know where to start"), asks a few good questions instead of producing a list, then offers a first step. |

#### Boundaries for every tier

- Suggestions only; nothing is sent, merged, ticked or filed without a keypress.
- Work from the text given, show the source beside the result, never invent dates, names or facts.
- **No therapy and no mood reading.** No model in Focus comments on how the person seems, offers emotional
  support, or infers a state from their writing. Clinical care stays with clinicians; Focus stays a work tool.
- No prompts or outputs are logged; accepted text is ordinary text in ordinary files.

## 8. Phases

| Phase | What | Needs |
|---|---|---|
| F-0 | Rules R1–R9 written into the Today design; Today's "overdue" decision (§2) | owner |
| F-1 | Park (manual and automatic), Parked shelf, resume at breadcrumb, `Focus/parked.md` | sidebar section host; the text engine for cursor and scroll positions |
| F-2 | Paste as Task, Quick Capture, inbox, first step `→`, Start | Library index (G3) |
| F-3 | One-next-step home (R12), Just one, Later, Dreaded, daily card, done log, Set down (R5), I owe / Waiting on, the four kinds with their triggers and the admin and deadline marks (§5.1) | Today (#297), Meeting Notes |
| F-4 | M1 and M2 over the Assistant's Ollama provider | ASSISTANT-DESIGN §11.2 built |
| F-5 | M3, M4, M5 | F-4 |
| F-6 | M6 find by meaning; M7 | F-4; an embedding store beside the Library index |
| F-7 | Tier 1 helps M10–M20, each after its evaluation set passes | F-4 |
| F-8 | Tier 3 features L1–L6 | ASSISTANT-DESIGN's hosted provider and privacy gate built; the owner's confirmation of employer policy |
| later | Webex, email and calendar as capture sources writing the same task shape | owner's word |

## 9. Questions for the owner

1. **Is Rackmac open all day,** visible or one click away? The shelf and the "Parked:" line work only where the
   person looks.
2. **Where are meeting notes taken today** (Word, OneNote, paper)? Would they be taken in Rackmac?
3. **What usually interrupts:** a Webex ping, a person, or a meeting starting? Webex lives on the Windows machine,
   so §3.2 adds an idle trigger; is three minutes without a keystroke a good default?
4. **Today's wording** (§2): change "overdue" to "still open" for everyone?
5. **The name** of the mode: "Focus" is a working name.
6. **Model features at work:** is a local model allowed on the work machine under company policy (§7.4), and are
   Chinese-origin models (Qwen) acceptable, or should the default be Gemma 4? Which ThinkPad processor (Intel, AMD,
   or Snapdragon)?
7. **Which machine runs Rackmac at work,** the Mac, the ThinkPad, or both? If both, parked items and the inbox
   need to be in a folder both can see (the Library already lives in plain files).

## 10. What the research says

How this design differs from ordinary task apps, from designs for ADHD, depression or anxiety alone, and from
popular advice, with what has clinical consensus: [research/FOCUS-PROFILE-ANALYSIS.md](research/FOCUS-PROFILE-ANALYSIS.md).

The research behind this section is in
[research/FOCUS-EVIDENCE.md](research/FOCUS-EVIDENCE.md), with notes in
`docs/research/focus-notes/`. Two limits apply to every line: **no study tested these tool
features directly**, and most samples were students, volunteers or office workers, not people diagnosed with ADHD,
depression or anxiety. A verdict means "consistent with what is known", not "proven for this person".

| Idea | Verdict | Main sources | What changed in this design |
|---|---|---|---|
| Park and resume (§3) | Supported | Altmann & Trafton 2002; Trafton et al. 2003; Altmann, Trafton & Hambrick 2014; a 2021 meta-analysis of 33 experiments (*Applied Ergonomics*); DeLine & Parnin 2010; the Ovsiankina effect confirmed by Ghibellini & Meier 2025 | automatic cues of recent activity, and an idle trigger (§3.2) |
| Showing parked items where the person looks, not as alerts | Supported in principle; no direct comparison with pop-ups | Gilbert 2015, 2022; prospective-memory studies in adult ADHD (event cues much less impaired than time-based ones) | none |
| No notifications (R1) | Supported for the tool's own alerts | Stothart et al. 2015; Kushlev, Proulx & Dunn 2016; Mark, Gudith & Klocke 2008; Fitz et al. 2019 | if Rackmac ever advises on other apps, checking about three times a day beat both hourly batching and none (Fitz 2019) |
| Reminders kept where work happens | Supported as a principle | Gilbert et al. 2022; Hamatani et al. 2024 (organisational strategies among the most active parts of adult ADHD therapy); Safren et al. 2010; Solanto et al. 2010; Cochrane (Lopez et al. 2018: modest, short-term) | none |
| No shame cues (R2, R11) | Supported, indirectly | Kim et al. 2011; Leach & Cidam 2015; Silverman & Barasch 2023 on broken streaks | R10, R11 |
| Neutral tone (R6) | Supported, modestly | Sirois 2014; Wohl, Pychyl & Bennett 2010; Breines & Chen 2012; Chwyl et al. 2021 | R6 forbids "be kind to yourself" copy too |
| Small steps on low-capacity days (§6) | Supported for therapist-guided behavioural activation, not apps | Richards et al. 2016 (COBRA, *Lancet*); Ekers et al. 2014 | none |
| Tiny first step (§4) | Mixed | Bandura & Schunk 1981; Netzer Turgeman & Pollak 2023 | none |
| If-then plans | Mixed: supported generally and in children with ADHD; untested alone in adults with ADHD | Gollwitzer & Sheeran 2006; Gawrilow; Fuermaier et al. 2013 (adults with ADHD weakest at forming plans) | M4 drafts the plan for the person to accept |
| Done log (§4) | Mixed | Amabile & Kramer 2011; Mongrain & Anselmo-Matthews 2012; Scullin et al. 2018 | shown in the workday, not at bedtime |
| Clean slate | Mixed | Dai, Milkman & Riis 2014; Beshears et al. 2021 | offered only after a bad stretch, never announced, reversible (§4) |
| Capture relieves worry (§5) | Mixed | Masicampo & Baumeister 2011 (no replication found); the Zeigarnik effect failed in Ghibellini & Meier 2025 | a light "first step?" later (§5) |
| One low-friction inbox | No direct evidence | — | none; plausible from the above |
| Old items set themselves down (R5) | No direct evidence | — | deadlines exempt (R5) |
| Kinds sorted by trigger, events preferred to dates (§5.1) | Supported in principle; no study of task categories | Adult ADHD prospective memory: time-based impaired in every study, event-based much less (the 2014 adult study as cited in a 2018 *ADHD Attention Deficit and Hyperactivity Disorders* article); Gilbert 2022 on offloading intentions; Dodhia & Dismukes 2009 | Waiting, When and Agenda defined by their triggers |
| Separate "waiting for" and "someday" lists | No evidence either way (Getting Things Done tradition, no trials) | — | Waiting kept, with a check-back; someday folded into Set down |
| Admin kept apart from substantive work, and batched | No direct evidence | — | a mark, not a kind; used on low-capacity days |
| Waiting on the team versus outside parties | The design's own inference | — | team items return in the 1:1 note |
| Digital tools for adult ADHD | Low-quality evidence; no trial of a task app found | Schofield et al. 2026 scoping review | none |

The popular claim that refocusing after an interruption takes 23 minutes misreads Gloria Mark's work: it was the
average time before people *returned* to an interrupted task, usually after doing others in between.
