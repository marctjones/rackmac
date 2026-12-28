# The outline format: tasks, fields and workflows in Markdown

Version 1, approved by the owner on 2026-12-21 as written (rackmac #755, #759), including two
calls this spec made: an estimate's day is 8 hours and its week 5 days, and ordinal weekdays in repeats
(`every 2nd tuesday`) wait for version 2 (#815). Amended the same day by the owner: a priority is written in
words, `!highest` to `!lowest`, and not in digits (#915). Status: written 2026-12-21 from the
[design](https://claude.ai/artifact/UQm59xVD1kzREDjcbyfarv) and the owner's 18 decisions on the
[review](https://claude.ai/artifact/E8bpfRt9rmbDKJUz8hmtKP). The grammar is one Racket module,
`rackmac-markdown/outline.rkt`; `rackmac-markdown/tests/outline-test.rkt` runs every numbered example
below against it, so the examples are the conformance suite.

## 1. Principles

1. **The file is the truth.** A note is CommonMark 0.31 with the GFM extensions. This format adds four
   things in fixed places: front matter, a task-line grammar, heading fields in braces, and fenced
   blocks. Nothing else in a note means anything to Rackmac beyond ordinary Markdown.
2. **No setting and no extension changes what a file means.** The parser reads no setting, no
   parameter and no registry. Two people with different settings, or one person on a phone, read a
   file the same way. Extensions add fields only in braces (section 6), and the braces parse the same
   with or without them.
3. **Words, not symbols.** Fields are English words an office worker would type (`due`, `every`,
   `@Jane`), English only, in the file and when typing (decision 17).
4. **Nothing hidden.** Everything Rackmac reads is visible text. Every other tool shows it as a sensible
   line.
5. **Byte for byte.** Reading a file and writing it back changes no byte Rackmac did not mean to change.
   An action (ticking a task, advancing a repeat) changes one line.

## 2. Front matter

A note may start with a `---` line, then YAML lines, then a `---` or `...` line (decision 18).

- Rackmac reads the top-level keys it understands: a single value (`type: Matter`, quoted or not), a
  one-line list (`tags: [client, draft]`) or a list of `- item` lines under a key. Values are text;
  the date keys (`created`, `due`) hold `YYYY-MM-DD`.
- Any other entry (a nested map, a multi-line or block value, a flow map, an anchor) is **skipped**:
  kept byte for byte, listed in the Note Fields panel as "kept as written", and it costs the note none
  of its other fields.
- When Rackmac writes a key it rewrites that key's lines only. A value that YAML would read as another
  type (`true`, `no`, `null`, `42`, `1e3`) is written in double quotes so it reads back as the same
  text.
- Export options are flat keys: `export.toc: true`, `export.paper: a4`.

Keys with a meaning to Rackmac:

| Key | Meaning |
| --- | --- |
| `title` | the note's title (else its first heading, else its file name) |
| `type` | its note type (Matter, Meeting, Project) |
| `tags` | tags; inherited by every task in the note |
| `aliases` | former titles; links to them still resolve (decision 5) |
| `workflow` | the note's workflow (section 4) |
| `created` | the day the note was made |
| `template` | `true` marks the note as a template: its tasks and days do not count, and no view lists it |
| `template.*`, `field.*` | in a template: where its notes go, and what is asked for each (section 16) |
| `short` | In a passage, a text that is used again: what is typed to have it offered, such as `;sig` |
| `export.*` | export options |

## 3. Items: headings and list items

The grammar reads the **one line that starts** each heading and each list item, as Markdown finds them
(so nothing inside a code block or an HTML block counts). Continuation lines of a list item are prose.
A setext heading (underlined with `===`) has no keyword and no fields.

A line has these parts, in order; together they are the whole line, byte for byte:

    prefix   keyword   title   fields   braces   trailing

- **prefix**: block quote markers, the indent and the list marker (`-`, `*`, `+`, `1.`, `1)`), the
  checkbox `[ ]`, or a heading's `#`s, with the space after.
- **keyword**: a workflow keyword (section 4) right after the prefix of a checkbox or a heading.
- **title**: the words that are not fields. At least one word stays title.
- **fields**: the trailing run of field words (section 5).
- **braces**: `{key=value ...}` at the very end (section 6).
- **trailing**: a heading's closing `#`s and spaces at the end.

### Task states

A task is a checkbox item or a heading with a keyword. Its state is one of four fixed kinds:

| Box | Kind | GFM readers show |
| --- | --- | --- |
| `[ ]` | open | an empty checkbox |
| `[/]` | in progress | the text `[/]` |
| `[x]` or `[X]` | done | a ticked checkbox |
| `[-]` | cancelled | the text `[-]` |

A checkbox may carry a keyword after the box (decision 2): the box gives the kind, the keyword the exact
state. A keyword of another kind than the box (`- [x] WAITING`) is flagged, never silently fixed. A
heading task (`## TODO Draft`) gets its kind from its keyword. Both forms take the same fields
(owner, 2026-12-21).

```example 1
- [ ] Call Bob
=>
(checkbox open #f "Call Bob")
```

```example 2
- [/] Draft the lease
=>
(checkbox in-progress #f "Draft the lease")
```

```example 3
- [X] Send the invoice
=>
(checkbox done #f "Send the invoice")
```

```example 4
- [-] Book the room
=>
(checkbox cancelled #f "Book the room")
```

```example 5
## TODO Draft the letter
=>
(heading open "TODO" "Draft the letter")
```

```example 6
## Draft the letter
=>
(heading #f #f "Draft the letter")
```

A keyword must be in the workflow that applies; another word is title.

```example 7
## WAITING Reply from the landlord
=>
(heading #f #f "WAITING Reply from the landlord")
```

```example 8
1. [ ] DOING Check the figures
=>
(checkbox open "DOING" "Check the figures" mismatch)
```

Accepted list markers are Markdown's: `-`, `*`, `+`, `1.` and `1)`. A task inside a block quote is a
task.

```example 9
> * [ ] Quoted task due 2027-01-08
=>
(checkbox open #f "Quoted task" "due 2027-01-08")
```

A plain list item is not a task, but takes fields (`on` and `at` are for it):

```example 10
- Board meeting on 2027-01-08 at 14:00-15:30
=>
(bullet #f #f "Board meeting" "on 2027-01-08" "at 14:00-15:30")
```

A line that is not a heading or a list item has no parts but its title:

```example 11
Pay the deposit due 2027-01-08
=>
(#f #f #f "Pay the deposit due 2027-01-08")
```

## 4. Workflows

A workflow is the list of keywords a task can be in, in four groups in fixed order, separated by `|`:
open, in progress, done, cancelled (decision 3). Open and done hold one keyword at least; keywords are
upper-case words (`A-Z`, digits, `_`, `-`), each once.

    workflow: TODO WAITING | DOING REVIEW | DONE FILED | CANCELLED

The workflow that applies to a task is read from the file only, nearest first:

1. `{workflow="..."}` on the heading the task sits under (a section field; a heading's section ends at
   the next heading of the same or a higher level);
2. `workflow:` in the note's front matter;
3. the built-in workflow, `TODO | DOING | DONE | CANCELLED`, part of this grammar, not a setting.

A `workflow:` that does not read (three groups, a lower-case word) is ignored and flagged; the built-in
workflow applies. A state change writes the **first** keyword of the new kind (Mark Done on
`## WAITING x` with the workflow above writes `## DONE x`).

Defaults (a Library setting, a `Folder Defaults.md` note, a note type, a template) act only when a note
is created, by writing `workflow:` into it. Apply Workflow to Notes rewrites the line in chosen notes and
shows each changed note first (decision 13, #762).

```note-example 12
---
workflow: TODO WAITING | DOING | DONE | CANCELLED
---
## WAITING Reply from the landlord
- [ ] WAITING Call Bob
=>
(4 "WAITING" "Reply from the landlord" open)
(5 "WAITING" "Call Bob" open)
```

```note-example 13
# Filing {workflow="DRAFT | REVIEW | FILED | WITHDRAWN"}
## REVIEW Motion to dismiss
# Other
## REVIEW Not a keyword here
=>
(1 #f "Filing" #f)
(2 "REVIEW" "Motion to dismiss" in-progress)
(3 #f "Other" #f)
(4 #f "REVIEW Not a keyword here" #f)
```

## 5. Field words

Field words count **only as a trailing run at the end of the line** (decision 6). A field counts only
when its value parses; otherwise it is prose, and so is everything before it. A field word in
mid-line stays prose; Rackmac shows a hint offering to move it to the end (#772).

The run is the longest run of fields that ends the line and leaves the title one word at least.

| Field | Value | Meaning |
| --- | --- | --- |
| `due 2027-01-08` | a date | the deadline; only `due` can be overdue |
| `start 2027-01-04` | a date | hidden from Today until that day (Org's SCHEDULED) |
| `on 2027-01-08` | a date | the day something happens; also on items that are not tasks (decision 7) |
| `at 14:00` or `at 14:00-15:30` | a time or a span, 24-hour | the time of day, local to the reader (floating) |
| `warn 3d`, `warn 1w` | days or weeks | shown in Today that long before `due` |
| `warn 15m`, `warn 1h30m` | hours and minutes | reminded that long before `at` |
| `every ...` | a repeat (below) | the task comes back |
| `done 2027-01-08` | a date | the day it was closed (done or cancelled) |
| `created 2027-01-02` | a date | the day it was written |
| `estimate 1h30m` | minutes `m`, hours `h`, days `d`, weeks `w` | expected effort |
| `after ^draft` or `after [[Lease#Budget]]` | a task id or a link | blocked until that is done |
| `@Jane`, `@[[Jane Smith]]` | a person | someone the task involves |
| `#client`, `#client/acme` | a tag | nested with `/` |
| `!highest`, `!high`, `!medium`, `!low`, `!lowest` | a priority | in words, not digits (owner, 2026-12-21, #915); no priority sorts after `!lowest` |
| `^draft-1` | an id | the task's identity (section 7) |

Dates are `YYYY-MM-DD` naming a real day. People type words (`due friday`, `every other week`);
Rackmac writes the canonical form when the line is finished and shows it as chips. Only the canonical
form is read from the file, so another tool's `due tomorrow` stays prose until Fix Task Line offers the
canonical form; nothing is rewritten silently.

```example 14
- [ ] Call Bob due 2027-01-08 @Jane #client !high
=>
(checkbox open #f "Call Bob" "due 2027-01-08" "@Jane" "#client" "!high")
```

```example 15
- [ ] Send draft due 2027-01-08 to landlord
=>
(checkbox open #f "Send draft due 2027-01-08 to landlord")
```

```example 16
- [ ] Postponed due to the weather
=>
(checkbox open #f "Postponed due to the weather")
```

```example 17
## TODO File the motion due 2027-02-01 warn 5d #court ##
=>
(heading open "TODO" "File the motion" "due 2027-02-01" "warn 5d" "#court")
```

```example 18
- [ ] Review the budget after [[Lease#Budget]] estimate 1h30m start 2027-01-04
=>
(checkbox open #f "Review the budget" "after [[Lease#Budget]]" "estimate 1h30m" "start 2027-01-04")
```

```example 19
- [ ] Ask @[[Jane Smith]] about the lease ^lease-ask
=>
(checkbox open #f "Ask @[[Jane Smith]] about the lease" "^lease-ask")
```

A date that is not a real day is not a date:

```example 20
- [ ] Pay rent due 2027-02-30
=>
(checkbox open #f "Pay rent due 2027-02-30")
```

**Single fields.** `due`, `start`, `on`, `at`, `done`, `created`, `warn`, `every`, `estimate`, `!`
and `^` appear once in a run. A second one ends the run there, so the first stays prose:

```example 21
- [ ] Move the meeting due 2027-01-08 due 2027-01-15
=>
(checkbox open #f "Move the meeting due 2027-01-08" "due 2027-01-15")
```

Tags, people and `after` may repeat.

**Escapes.** To end a line with a field word as prose, end it with punctuation or put it in backticks:

```example 22
- [ ] Pay the invoice due 2027-01-08.
=>
(checkbox open #f "Pay the invoice due 2027-01-08.")
```

**Tags.** A tag is `#`, a letter, then letters, digits, `_`, `-` and `/`. `#fff` is a tag; write a
colour in backticks. A tag at the start of a line's text is title (the run leaves one word), and a
`#` heading marker needs a space after it, so `#tag` alone on a line is a paragraph with a tag.

```example 23
- [ ] Pick the paint #fff
=>
(checkbox open #f "Pick the paint" "#fff")
```

**People.** `@` then a letter, then letters, digits, `_`, `'` and `-`, with single `.`s inside
(`@J.Roe`); a name with a space is a link, `@[[Jane Smith]]`, to that person's note when there is
one. `@` must start a word, so an email address is never a person:

```example 24
- [ ] Write to jane@example.com @Jane
=>
(checkbox open #f "Write to jane@example.com" "@Jane")
```

### Repeats

    every day | every weekday | every monday ... every sunday
    every week | every month | every quarter | every year
    every N days | weeks | months | quarters | years      (N from 2)
    ... from done
    ... until 2027-12-31

When a repeating task is completed (decision 4) its dates advance **on the same line**, it stays open,
and one line is appended to the activity log (section 8). Which dates move: `due`, `start` and `on`
all move by the same step, so the gaps between them stay. The step is taken from `due`, else `on`,
else `start`; a repeating task with none of them gets `due` set to the next date after today.

- By default the next date is the **first date on the cadence after today**: a weekly task three weeks
  late comes back once, next week, not three times.
- `from done` counts from the day it was completed: `every 2 weeks from done` completed on 01-10 is
  next due 01-24.
- A month step keeps the day, and the last day of a month stays the last day (01-31, 02-28, 03-31);
  a day past the new month's end becomes its last day.
- `every weekday` moves to the next Monday to Friday; `every monday` to the next Monday.
- `until` ends the repeat: when the next date would pass it, the task is completed for good.
- Ordinal weekdays (`every 2nd tuesday`) are not in version 1; they wait for version 2 (#815).

```example 25
- [ ] Water the plants every 2 weeks from done until 2027-12-31
=>
(checkbox open #f "Water the plants" "every 2 weeks from done until 2027-12-31")
```

```example 26
- [ ] Payroll every month due 2027-01-31
=>
(checkbox open #f "Payroll" "every month" "due 2027-01-31")
```

```example 27
- [ ] Stand-up every weekday at 09:30
=>
(checkbox open #f "Stand-up" "every weekday" "at 09:30")
```

`every 1 week` is not canonical (`every week` is), so it is prose:

```example 28
- [ ] Review every 1 week
=>
(checkbox open #f "Review every 1 week")
```

### Estimates and warnings

An estimate counts working time: `d` is 8 hours and `w` is 5 days. A warning counts calendar days:
`warn 1w` is 7 days. Each unit appears once, largest first by convention (`1d4h`).

What has an `at` and a day, `on` or else `due`, is reminded of before its time. How long before is a setting of the
program, unless the line says it: `warn` with hours and minutes, such as `warn 15m`. One `warn` has days and weeks or hours
and minutes, not both. (Hours and minutes were added on 2026-12-25 and wait for Marc's word; a program that does not know them
reads the words as part of the title.) An event that repeats and is not a task comes back by itself,
without a change to its line.

## 6. Braces: section fields and extension fields

Any heading or task line may end in braces in pandoc's attribute form: `{key=value key2="two words"}`
(decision 1). Keys start with a letter and hold letters, digits, `_`, `.` and `-`; a value with a space,
a quote, `=`, `{` or `}` is quoted, with `\"` and `\\` inside. A key appears once. Braces that do not
read are prose.

- On a heading the pairs are **section fields**: `## Budget {owner=@Jane status=Waiting}`.
- On a task they are **extension fields**: `- [ ] Call Bob due 2027-01-08 {billable=2h}`. An
  extension supplies the value's type (date, time, duration, number, person, choice, text) for display
  and checking only, after parsing. The set of bare field words is closed; every later field uses
  braces.

```example 29
- [ ] Call Bob due 2027-01-08 {billable=2h}
=>
(checkbox open #f "Call Bob" "due 2027-01-08" (braces ("billable" . "2h")))
```

```example 30
## Budget {owner=@Jane status="On hold" due=2027-02-01}
=>
(heading #f #f "Budget" (braces ("owner" . "@Jane") ("status" . "On hold") ("due" . "2027-02-01")))
```

```example 31
- [ ] Use {braces} in prose
=>
(checkbox open #f "Use {braces} in prose")
```

### Inheritance

Tasks inherit a fixed list from the headings above them and the note (decision 12): **tags** (front
matter `tags:` and `#tags` in heading runs), **people** (`@people` in heading runs) and **workflow**
(`{workflow=...}`). Dates, repeat, estimate, priority and ids are not inherited. Inherited tags are
shown dimmed on the task; they are not written into it.

```note-example 32
---
tags: [home]
---
# Renovation #house @Ann
- [ ] Pick the paint #colour
## Kitchen
- [ ] Measure the walls
# Garden
- [ ] Cut the hedge
=>
(4 #f "Renovation" #f ("home") ())
(5 #f "Pick the paint" open ("home" "house") ("Ann"))
(6 #f "Kitchen" #f ("home" "house") ("Ann"))
(7 #f "Measure the walls" open ("home" "house") ("Ann"))
(8 #f "Garden" #f ("home") ())
(9 #f "Cut the hedge" open ("home") ())
```

## 7. Identity and links

- A note is identified by its path. A rename made in Rackmac rewrites every link to it and keeps the
  former title in `aliases:` (decision 5). No id is added to a note automatically.
- `[[Title]]` means the note whose title or alias is Title. When two notes share it, the one in the
  same folder wins, then the shortest path, then the first by path; Rackmac shows the others in the
  link's chip.
- `[[Note#Heading]]` links a heading by its text, without its keyword, fields or braces.
- A task is identified by its `^id` when it has one; without one, by its note and its text. Rackmac
  writes an id only when something must point at the task (a copied link to it, an `after` that
  names it), as lower-case words joined by `-`, unique within the note. `[[Note#^id]]` links it from
  another note.
- Copying a line that has an id: the copy keeps it in the clipboard, and pasting it into a note that
  already has that id drops the id from the pasted line.
- `[@key]` is reserved for citations (decision 15).

## 8. Logs

Logs are notes of their own, append-only, one line per entry, so two devices merge them by keeping
every line (decision 11).

- **Activity log** (`Activity.md` in the first folder of the Notes panel; a setting turns it off): one line per state change Rackmac
  makes:

      - 2027-01-08 14:03 DONE [[Lease]] Call Bob ^lease-call

  date, local time, the new keyword (or `DONE`, `DOING`, `CANCELLED`, `OPEN` for a checkbox without
  one), a link to the note, the task's title and its id when it has one. A completed repeat logs
  `DONE` and the line keeps its open state with its dates advanced.
- **Time log** (`Time Log.md` in the same folder): one line per stretch of work, with a link to the note and what it was for, a task with its
  id, a heading, or nothing for the note itself:

      - 2027-01-08 09:15-10:00 (0:45) [[Lease]] Read the draft ^read
      - 2027-01-08 23:30-2027-01-09 00:15 (0:45) [[Lease]] Call Bob
      - 2027-01-09 10:05-running [[Lease]] Budget

  The end has its day when that is another one. `running` stands in the place of the end while the work goes on, so the log alone says what is
  timed now, and one thing is timed at a time. The link and the words may be missing in a line that a person writes, and so may the
  length, which is only there to be read: the times count. The lines are built and wait for Marc's word.

When a sync program leaves a conflict copy of a log, Rackmac makes one of the two by itself, with each line of both, by their
time. Of any other note the person chooses what stays where the two differ.

A task ticked in another tool shows up as a changed box with no `done` date and no log line. Rackmac
leaves it so: it does not add a `done` date or advance a repeat it did not see completed; Fix Task Line
offers both.

## 9. Fenced blocks

- ```` ```view ```` holds a view: a question about the tasks, notes or sections of all notes (section 14).
- ```` ```formula ```` right under a table holds its formulas (section 13).
- ```` ```racket ````, ```` ```python ```` are code blocks that run only when the person says so and has
  allowed this exact text on this computer; a changed block asks again (decision 9 and #770).
- ```` ```result ```` right under one holds what it printed (section 15).

## 10. Not in version 1

Named cuts from Org (decision 15): tangle, code-block sessions, encrypted sections and macros. Also not
yet: ordinal weekdays in repeats, export rendering of tasks in Word and PDF (#759).

## 11. Stability

The bare field words (`due start on at warn every done created estimate after`), the sigils (`@ # ! ^`),
the four box states and the brace form are closed at version 1. A later version may add a field only
in braces, or a word that cannot change how an existing version 1 file reads. A file never declares a
version; a change that would read an existing file differently needs a new major version and a
visible migration command, as decision 13's.

## 12. How each construct looks elsewhere

| Construct | GitHub, Obsidian, pandoc |
| --- | --- |
| `[ ]`, `[x]` | checkboxes |
| `[/]`, `[-]` | the text `[/]`, `[-]` before the item |
| field words | plain words at the end of the line |
| `{key=value}` on a heading | pandoc reads attributes; others show the text |
| `{key=value}` on a task | the text |
| front matter | a metadata block (Obsidian, pandoc), a table (GitHub) |

## 13. Formulas under a table

Not part of the approved version 1: these rules are built and wait for Marc's word. They change how no
existing file reads, since a `formula` block was only a block of code before.

A fenced block that is called `formula`, right under a table, says what cells of that table come to. The
table keeps the values as ordinary words, so every other program shows them.

````formula-example 33
| Work | Hours | Rate | Amount |
| --- | --- | --- | --- |
| June | 10 | 100 | |
| July | 2.5 | 80 | |
| Total | | | |

```formula
Amount = Hours * Rate
Total row = sum of Hours, Amount
```
=>
| Work | Hours | Rate | Amount |
| --- | --- | --- | --- |
| June | 10 | 100 | 1000 |
| July | 2.5 | 80 | 200 |
| Total | 12.5 | | 1200 |
````

Each line is one of these:

| Line | Fills |
| --- | --- |
| `Column = expression` | that column, in each row that has no formula of its own |
| `Label row = expression` | the row whose first cell says Label: each column but the first that has a number, or a formula, in another row |
| `Label row = sum of A, B` | that row, in these columns only |
| `Column[Label] = expression` | one cell |
| `table: Name` | nothing: it names the table for the formulas of others in the note |

- The rule for a cell goes before the one for its row, and that before the one for its column. Of two
  alike the first counts.
- `as` at the end says how numbers are written: `whole`, `money`, `percent`, `date`, or a number format as in
  a workbook, such as `0.000`. Without it a number is written plainly, and one that is there already stays as typed.
- `sum`, `average`, `count`, `min`, `max` and the like, alone in a row's formula, are of the cells above it.
- A column's name means its cell in the same row. Inside a function that takes many values, such as `sum`, it means the
  whole column without the rows that have formulas of their own. `Column[Label]` is one cell, `Column[A:B]` the
  cells from A to B, and `Name.Column` a column of the table that is called Name.
- In a row's formula, the label of another row means that row's cell in the same column.
- Column names and labels are taken without marks such as bold, and small letters and capitals are the same.

````formula-example 34
| Item | May | June |
| --- | --- | --- |
| Income | 900 | 1000 |
| Costs | 400 | 650 |
| **Left** | | |

```formula
Left row = Income - Costs as money
```
=>
| Item | May | June |
| --- | --- | --- |
| Income | 900 | 1000 |
| Costs | 400 | 650 |
| **Left** | 500.00 | 350.00 |
````

### Expressions

- Numbers with a point, `50%`, `"text"`, days as `2027-02-01`, `today`, `tomorrow`, `yesterday`, `next Friday`,
  `next week`, `3 days`, `2 weeks`.
- `+ - * / ^`, `&` to join texts, `=`, `<>`, `<`, `<=`, `>`, `>=`, and in words `is`, `is not`, `before`, `after`,
  `on or before`, `on or after`, `contains`, `and`, `or`, `not`.
- The functions of a workbook, such as `if`, `round`, `sum`, `average` and `sumif`, with commas between what they are given,
  and those that an extension registered by name. There is no other way to run anything from a formula.

````formula-example 35
| Step | Start | Days | End | Late |
| --- | --- | --- | --- | --- |
| Draft | 2027-01-30 | 3 | | |

```formula
End = Start + Days
Late = if(End after 2027-02-01, "late", "")
```
=>
| Step | Start | Days | End | Late |
| --- | --- | --- | --- | --- |
| Draft | 2027-01-30 | 3 | 2027-02-02 | late |
````

A formula that cannot be read, or that needs its own result, changes no cell, and the program says why. A
result that is an error, as `1 / 0`, is written as a workbook writes it: `#DIV/0!`.

### When they are worked out

Opening a note changes nothing in it. The cells are worked out again when somebody has changed the note, or asks for
it. That is no step of Undo: the cells follow what they come from. A value that is typed over a cell with a formula
is replaced the next time.

## 14. Views

Not part of the approved version 1: these rules are built and wait for Marc's word. They change how no
existing file reads, since a `view` block was only a block of code before.

A fenced block that is called `view` holds a question about the person's notes, in English words. The program
shows the answer there, and it follows the notes. The note keeps the question alone, so that nothing in the
file grows old, and nothing is written into a note because somebody looked at it.

````view-example 36
# Lease
- [ ] Call Bob due 2027-01-08 !high
- [ ] Sign due 2027-03-01
- [x] Read it done 2026-12-20

```view
tasks where due before 2027-02-01 and not done
show as table with title, due, priority
```
=>
| Title | Due | Priority |
| --- | --- | --- |
| Call Bob | 2027-01-08 | high |
````

A view starts with `tasks`, `notes`, `sections` or `time`. Any of these may follow, each once and in any order, on
lines of their own or on one line:

| Words | What they do |
| --- | --- |
| `where condition` | only those for which this is so |
| `group by field` | under a heading for each value; one with several tags is under each |
| `sort by field, field descending` | in this order; what has no value comes last |
| `limit 20` | no more than so many, and how many more there are is said |
| `show as list`, `table` or `board`, `with field, field` | the layout and its columns; a board has a column for each group |
| `show as calendar`, `show as calendar by start` | a month with each on its day: `on` or else `due`, a note's `date` or else `modified`, or the field after `by` |
| `show as timeline` | a bar for each from `start` to `due`, or a day where there is one of the two; `group by` puts headings between |
| `show as habits` | tasks that repeat, with the days of the last four weeks that they were done and how many times in a row, from the activity log |
| `total field, field` | the sum of a column under a table, of all that were found, also those past the limit; with `group by`, each group has its own beside its name |
| `order: ^one ^two` | the tasks with these names first, in this order, before `sort by` |

Without them, tasks are a list with title, due and note, sorted by due and then priority; notes are a list with title,
folder and modified, sorted by title; sections are a list with title and note, sorted by note; time is a list with title, note, day and hours,
sorted by day.

### Conditions

Conditions are written as the expressions of section 13, with the same words for days. Also:

- A field alone asks whether there is one: `due`, `not due`. The states and what follows from them stand alone too: `open`,
  `in progress`, `done`, `cancelled`, `overdue`, `blocked` (it waits for something that is not done), `ready` (left to
  do, not blocked, and its start has come).
- `#home` and `@Jane` ask for a tag and a person; `me` is the name that the person gave in Settings, and `this` the
  title of the note that the view is in.
- After `is`, `is not` and `contains`, a single word needs no quotes: `note is Lease`. More words do: `note is "New House"`. Such a word is never
  a field, whatever fields other notes have. After `=` it is, when there is one: `due = start`.
- Priorities go by what they mean: `priority >= high` is high and highest.
- What has no due date is neither before nor after a day.
- A function that an extension registered by name can be called. Nothing else can be run from a view.

````view-example 37
# Kitchen #house
- [ ] Paint estimate 3h @Ann
- [/] Tiles estimate 1h30m
- [ ] Lamp after [[^tiles]]
- [ ] Order tiles ^tiles
# Garden
- [ ] Hedge estimate 2h

```view
tasks where #house and not blocked
sort by title
show as table with title, estimate, state
total estimate
```
=>
| Title | Estimate | State |
| --- | --- | --- |
| Order tiles | | open |
| Paint | 3 | open |
| Tiles | 1.5 | in progress |
| Total | 4.5 | |
````

### Fields

| Of | Fields |
| --- | --- |
| tasks | `title`, `note`, `folder`, `heading`, `state`, `keyword`, `due`, `start`, `on`, `at`, `closed`, `created`, `every`, `estimate` (in hours), `priority`, `tag`, `person`, `id`, `waits for`, `done days` (of one that repeats, from the activity log), and what stands in the task's braces |
| notes | `title`, `folder`, `modified`, `tag`, and what stands in the front matter |
| sections | `title`, `note`, `folder`, `level`, `tag`, `person`, and what stands in the heading's braces |
| time | of the time log (section 8), one for all that was spent on the same thing on one day: `title`, `note`, `folder`, `day`, `hours`, `times`, `month` (such as `2027-01`), and `this week`, `last week`, `this month` and `last month`, which stand alone. Weeks begin on Monday. What is still running does not count |
| notes and sections | of the tasks in them: `open tasks`, `done tasks`, `overdue tasks`, and `estimate`, the hours that are left |

`note.` before a name is that field of the note that a task or a section is in: `tasks where note.type is Project`.
A name that no note has is an error, so that a slip does not look like an empty answer.

````view-example 38
# Kitchen {budget=900}
- [ ] Paint estimate 3h
- [x] Plan
# Garden {budget=200}
- [ ] Hedge estimate 2h

```view
sections where budget > 500
show as table with title, open tasks, done tasks, estimate
```
=>
| Title | Open tasks | Done tasks | Estimate |
| --- | --- | --- | --- |
| Kitchen | 1 | 1 | 3 |
````

Freeze Results puts the answer into the note in the view's place, as a plain table with days written as dates.
From then on it is the note's own text and follows nothing.

Nobody has to know these words. Insert View and Change View show a form: what to show, which, a tag, a person, a note, how to group,
sort and show it, with the words that the choices make and what they find now. A question that says more than the form can is
changed in its words there.

Save a Copy with Results writes the whole note that way into another file, for somebody who does not have the notes, and leaves
the note as it is. Whatever writes a note in another format shows the results too, not the question.

## 15. Results of code

Not part of the approved version 1: this rule is built and waits for Marc's word. It changes how no
existing file reads, since a `result` block was only a block of code before.

What a code block prints is written right under it, in a fenced block that is called `result`, in the place of
the one from the last time. Its fence is longer than any row of backticks in it, so whatever was printed is only
text: no task, no heading, no view and no formula. Nothing in the file says that a block may run, or did. That is
kept on the computer, as a hash of the language and the text.

````markdown
```python
print(6 * 7)
```

```result
42
```
````

## 16. Templates and types of note

Not part of the approved version 1: these rules are built and wait for Marc's word. They change how no existing file reads.

A note in the folder `Templates` of a folder of notes is a template. New from Template makes a note that begins as it does. With `type`
in its front matter it makes a type of note, such as Project. It is data: nothing in a template is ever run.

```markdown
---
template: true
type: Project
template.folder: Projects
template.name: "{{day}} {{title}}"
field.status: [planned, active, on hold, done]
field.owner: text
field.due: day
---
# {{title}}

## Goal
```

| Key | Meaning |
| --- | --- |
| `template.folder` | the folder for its notes, inside the folder of notes, such as `Matters/{{title}}`; without it, the folder of notes itself |
| `template.name` | the name of each file, without `.md`; without it, the title |
| `field.NAME` | asks for NAME, and says what answers it |

What answers a field is `text`, `day`, `today` (a day, which is today until it is changed), `number`, `yes or no`, or a list of choices, of which
the first is chosen until another is. Any other word is read as `text`. `title`, `type`, `template`, `aliases`, `workflow`, `folder`, `modified` and `tag` cannot be fields.

- `{{NAME}}` is a blank, and is filled in wherever it stands but in a block of code. `{{title}}` is the title, `{{date}}` today in words and
  `{{day}}` today as `2027-01-08`, unless a field has that name. A blank that is no field is asked for as text. One that is left empty stays.
- The new note has `NAME: answer` where the template has `field.NAME`, or `NAME:` without an answer, and none of the lines `template` and `template.*`. All else is copied as it is written.
- An answer is put in so that it reads back as the same words, in quotes where YAML would read something else.
- In the name of a file or a folder, characters that a system does not allow become `-`, and today is `2027-01-08`. A template whose folder leads out of the folder of notes makes nothing.
- A note does not follow its template: a type that is changed changes no note that is there. Note Fields shows the fields of a note, by the template whose `type` is the note's.
