# Professional tools: everyday writing aids and practice tools

_Proposal for the owner, 2026-10-21, written by the lead session. Nothing here is approved, built or filed. The
issues in §4 are drafts: the lead files them only after the owner approves them, row by row or all at once._

## 1. Why, and what decides it

Rackmac's people take notes all day and send documents to Word users (docs/PRODUCT.md, "Who it is for"). The
foundations they need are now in place: notes in a Library, `.docx` and Docling documents with comments and tracked
changes, the panel API (`define-panel`, list, table, tree and form views), small languages for files people edit
(`#lang rackmac/keymap`, the settings language), the text that every document gives to Find and Copy
(`text-projection<%>`), and, soon, the table model and grid (Track 4). This note proposes the tools that sit on
those pieces, in two groups:

- **Everyday writing aids** (§2): for every note, any profession. Several are already on the roadmap; this note says
  how each should look, and files only the missing ones.
- **Practice tools** (§3): for lawyers first. Most come from DESIGN.md §10.0, which is in the icebox (epic E12) and
  outside PRODUCT.md's scope today. They need the owner's word to come out of it.

**Rules every item follows** (from PRODUCT.md and DESIGN.md §1): files stay plain and readable elsewhere; no account,
server or cloud call; office vocabulary in menus, nothing from programmer editors; built on the same registries an
extension uses (commands, panels, settings, Languages), so each is an ordinary registration that can be turned off;
nothing claims to be legal authority, and a computed result always shows how it was computed.

**Owner decisions** (§5 repeats them as questions):
1. Bring the practice tools (§3) out of the icebox into a new epic, **E24 Practice tools**, and amend PRODUCT.md's
   scope to match (PRODUCT.md is the owner's).
2. Which release E24 belongs to.
3. Approve, change or drop each draft issue in §4.

## 2. Everyday writing aids

| Aid | What a person sees | Status |
|---|---|---|
| **Quick Note** | A shortcut that works from any app (and a menu-bar item) opens a small window: type, press Return, and the note lands in the chosen folder through a template. macOS Services adds "New Rackmac Note with Selection" to Outlook, Chrome and Pages, keeping the source link. | new: `quick-note`, `services-note` |
| **Today** | One sidebar entry lists overdue, today, this week and open checkboxes across the Library. | filed: #297 |
| **Linked notes** | `[[` offers matching notes as you type; a Linked From list under the Outline. | filed: #304, #305 (epic E16) |
| **Focus on Section** | View ▸ Focus on Section shows only the section at the caret; the rest of the note is hidden until Show All. Find, word count and Select All stay inside it. | new: `focus-section` |
| **Collapse and reorder sections** | Arrows beside headings collapse a section; dragging a heading in the Outline moves the whole section with its subheadings (one undo step). | collapse filed: #300; new: `outline-move` |
| **Clipboard History** | ⇧⌘V lists recent copies; pin the ones you reuse. | filed: E7.M1 (RM-119, RM-120) |
| **Record Actions** | Record, Stop, Play; save a recording as a named command with a shortcut. | filed: E7.M2 (RM-121 to RM-124) |
| **Clause Library** | A sidebar panel of reusable passages (plain Markdown files in a folder the person picks, so a team can share one through OneDrive). Inserting one asks for its fields (`{{client}}`, `{{date}}`) in a small form. | new: `clause-library` |
| **Replace in Library** | Find All across the Library lists every match with a checkbox and a preview of the change; Replace changes the ticked ones, one undo per file, and reports what changed. | new: `library-replace` (extends E6.M2) |
| **Compare** | Two notes side by side with changes marked; two Word files produce a third with tracked changes. | filed: #314, #444 |
| **Browse Versions** | File ▸ Browse Versions… shows a timeline of saved versions of this file; open one read-only, copy from it, or restore it. Snapshots kept by Rackmac, no version-control vocabulary. | new: `browse-versions` |
| **Table formulas** | In the table grid, a footer row with Sum, Count, Average and Days Between for a column. No formula language. | new: `tab-footer`, after `tab-grid` (#474) |

## 3. Practice tools

| Tool | What a person sees | Built on |
|---|---|---|
| **Matters** | A matter is a folder plus a matter note whose front matter holds client, number, court, status. New Matter… creates the folder from a template; a switcher (⇧⌘M) and the status bar show the current matter; Today and search can be limited to it. | folders, front matter (#408), the picker; supersedes #223's icebox scope |
| **Deadline Calculator** | Tools ▸ Calculate Deadline…: pick a trigger date and a rule; the result lists each step (calendar or court days, holidays skipped, weekend moved, days added for the method of service) and can be inserted as a dated checkbox. Rules are a file the person or firm writes in a small language, checked as it is saved. Rackmac ships examples, never a jurisdiction's rules. | a small language (like `rackmac/keymap`); Today |
| **Defined Terms** | A panel for the open note, `.docx` or Docling page: terms defined ("the "Agreement" means…") and how often each is used; warnings for terms used but never defined, defined but never used, or capitalised inconsistently. Clicking a row selects the use. | `text-projection<%>`; the panel API |
| **Citations** | Case and statute citations are recognised in notes and documents; a Table of Authorities can be copied or inserted; a citation opens the source if the person has it in the Library. | `text-projection<%>`; the panel API |
| **Copy with Pin Cite** | In a Docling page, Copy with Citation copies the passage plus its page ("…", Smith Dep. 42:7). | Docling's page provenance (Track 2) |
| **Prepare to Send** | Strip comments, tracked changes, hidden text and author metadata from a `.docx`, with a report. | filed: #440 |
| **Stale cross-references** | "Section 4.2" pointing at a renumbered or deleted section, in the `.docx` banner. | filed: #439 |
| **Privilege Marking** | A per-matter or per-note setting adds a banner in the window and a header or footer to every export and print ("Privileged & Confidential"). | export and print paths; settings |
| **Chronology** | A table document with Date, Event, Source and Who columns, sorted and filtered in the grid; Add to Chronology from a selected passage fills Source with a link back to the note or Docling page. | Track 4's model and grid |
| **Meeting Notes** | New Meeting Note from a template (attendees, decisions, action items); action items carry an owner and due date and appear in Today. | templates (#353), Today (#297) |
| **Time Entries** | Start and stop a timer on the current matter or note; entries in 0.1-hour steps with a narrative, kept as a CSV per matter, exported as CSV or LEDES. | table model; matters |

## 4. Draft issues (not filed)

Labels follow the existing ones. "Release" is a suggestion. Rows marked † depend on decision 1.

| Key | Title | Size | Epic | Release | Model | Depends on |
|---|---|---|---|---|---|---|
| `quick-note` | Quick Note: a small window from a shortcut that works in any app, filed through a template | M | E15 | v0.4 | opus-5.5 | — |
| `services-note` | macOS Services: New Rackmac Note with Selection | S | E18 | v0.4 | opus-5.5 | `quick-note` |
| `focus-section` | View ▸ Focus on Section and Show All | M | E17 | v0.4 | sonnet-5 | #300 |
| `outline-move` | Drag a heading in the Outline to move its section | M | E17 | v0.4 | sonnet-5 | — |
| `browse-versions` | File ▸ Browse Versions…: saved versions of a file, open read-only or restore | M | E3 | v0.4 | opus-5.5 | — |
| `library-replace` | Replace in Library with a preview and a checkbox per match | M | E6 | v0.5 | sonnet-5 | E6.M2 |
| `clause-library` | Clause Library panel: shared passages with fields to fill | M | E14 | v0.6 | sonnet-5 | the panel API |
| `tab-footer` | Table footer row: Sum, Count, Average, Days Between | S | Track 4 | — | sonnet-5 | #474 |
| `matters` † | Matters: matter note, New Matter…, switcher, current matter in the status bar | L | E24 | — | opus-5.5 | #408 |
| `deadline-rules` † | Deadline rules as a small language, with examples and no built-in jurisdiction | M | E24 | — | opus-5.5 | — |
| `deadline-calc` † | Tools ▸ Calculate Deadline… with the computation shown; insert as a dated checkbox | M | E24 | — | sonnet-5 | `deadline-rules`, #297 |
| `defined-terms` † | Defined Terms panel for notes, `.docx` and Docling | M | E24 | — | sonnet-5 | — |
| `citations` † | Recognise citations; Table of Authorities | L | E24 | — | opus-5.5 | — |
| `pin-cite` † | Docling: Copy with Citation (passage plus page) | S | E24 | — | sonnet-5 | — |
| `privilege-mark` † | Privilege Marking: banner, and header or footer on export and print | S | E24 | — | sonnet-5 | `matters` |
| `chronology` † | Chronology table document and Add to Chronology | M | E24 | — | sonnet-5 | #474 |
| `meeting-notes` † | Meeting note template; action items with owner and due date in Today | S | E24 | — | sonnet-5 | #297 |
| `time-entries` † | Time entries per matter: timer, 0.1-hour steps, CSV and LEDES export | M | E24 | — | sonnet-5 | `matters`, #468 |

Already filed, no new issue: #297, #300, #304, #305, #314, #439, #440, #444, E7.M1, E7.M2.

## 5. Questions for the owner

1. Approve the eight everyday aids above the † rows as drafted (or name the ones to drop)?
2. Create epic E24 Practice tools from the † rows, and amend PRODUCT.md to bring them in scope?
3. Which release should E24 aim at (after v0.6 Workspace, or after v0.7 Open)?
4. Should `matters` supersede #223 (icebox), which then closes as replaced?
