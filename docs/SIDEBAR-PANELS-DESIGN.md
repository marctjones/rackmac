# Side panels for advanced editing: which options earn one

_2026-10-20. A review, not a build. The owner asked: "Review all of the extensions and options and decide when we
should have additional side bar panels to do advanced editing for different options, properties, or style
settings." This page decides, option by option, between a side panel, the menu bar, the toolbar, a dialog, the
Settings dialog and the palette; says what each panel holds and where it sits; and lists the follow-up issues
(§7). Nothing here is built. The audience is lawyers and other professionals writing notes and documents, so the
bar for a panel is Word's and Pages': a panel that stays open beside the page while you work, not a settings
form._

## 1. What exists

| Place | What it is today | Built from |
|---|---|---|
| **Library sidebar** (left, 240 px, the dark bench) | navigation: Recent, Folders, Outline; Tags and Backlinks planned (docs/PRODUCT.md, "The window") | `library/sidebar.rkt`, `ui/bench-table.rkt`; panel descriptions with `#:place 'sidebar` register but the host that draws them is still to land (the old text-first surfaces design §13.3 (git history)) |
| **Right slot** (right of the page) | the Comments panel (View ▸ Show Comments); the Assistant panel is planned at 320 px | `panels.rkt`, `ui/panel-view.rkt`; a panel is *data*: a title, a place and a view (list, table, tree, **form** of check/choice/text/number fields, or a document view) with actions on the selected row |
| **Below the page** | the find row, the InfoBar, the `.docx` banner, the Docling source-page strip | per surface |
| **Status bar** | Language, read-only reason, zoom, counts | `ui/status-bar.rkt` |
| **Toolbar** | the Format group for notes (Bold, Italic, Link, Heading, lists, Export), mode-scoped | `md-toolbar.rkt`, `toolbar.rkt` |
| **Settings dialog** | about a dozen categories of global settings (`define-setting`: Appearance, Editing, Library, Notes, Docling, Publishing, Word and PDF, Tools, Extensions, ...) | `ui/settings-dialog.rkt` |
| **Menus and palette** | every command, one registry | `command.rkt` |

The right slot's panel API is the thing to build on: it already draws forms natively, follows the OS appearance
for its controls, and every panel unloads with the extension that registered it. What it lacks is listed in §5.

## 2. When a side panel earns its place

A panel is right when **all** of these hold, and a lighter surface is right otherwise:

1. **You look at the page while you use it.** The result of each change is visible in the document at once
   (Word's Styles pane, Pages' Format sidebar). If the change is made once and left, it is a dialog or a setting.
2. **It is a set of related properties of the selection or of the document, not one decision.** One decision is a
   toolbar button or a menu item; five to fifteen interrelated fields do not fit a menu.
3. **It is per document or per selection.** Per-user preferences belong in Settings, and they are not panels.
4. **It follows the caret.** A panel whose contents change with what is selected (a paragraph, a table, a
   Docling item) is an *inspector*; one that lists things to walk through (comments, changes, checks) is a *list
   panel*. Both fit the right slot.
5. **It may stay open.** Work that needs a modal answer before going on (Prepare to Send, Compare) is a dialog.

Other rules the decisions below follow:

- **Never the only way.** Every panel field also exists as a command (palette, menu, shortcut), so keyboard users
  and the assistant reach it (docs/PRODUCT.md; the modern-shortcuts rule). A panel adds a place to *see and tune*
  properties, never the only place to set them.
- **Live, undoable, no OK button.** A change applies as you make it and is one step in the document's own undo
  (`.docx` ops, Docling patches, Markdown text edits), exactly as the matching menu command would be.
- **Native and themed.** Controls are native (follow the OS in light and dark, docs/PRODUCT.md, "Look"); anything painted
  uses tokens. The left bench stays navigation only: no property editing on the dark sidebar.

## 3. One inspector, not many panels

Recommendation: **a single "Inspector" in the right slot** whose sections follow the current document kind and the
selection, rather than a new panel per option. It is Pages' Format sidebar and Word's Styles and Format panes
folded into one place, which a lawyer already knows how to use, and it spends one slot, one shortcut and one
View-menu item.

```
┌ page ────────────────────────┐┌ Inspector ───────────────┐
│                              ││ [ Format | Review | Info ]│   a segmented control (native)
│   (the document)             ││ ▾ Style                  │   sections open and close (disclosure
│                              ││   Paragraph  Heading 2 ▾ │   triangles); open state remembered
│                              ││   Character  (none)    ▾ │   per document kind
│                              ││ ▾ Font                   │
│                              ││   Aptos ▾  11 ▴▾  B I U  │
│                              ││ ▸ Spacing and indents    │
│                              ││ ▸ Lists                  │
└──────────────────────────────┘└──────────────────────────┘
```

- **Tabs in the slot, by job:** *Format* (the selection's style and properties), *Review* (comments, changes,
  checks: things to walk through), *Info* (the document's own properties). A kind shows only the tabs it has: a
  note has Format (small), Info; a `.docx` has all three; Docling has Review (Checks, Comments) and Item.
- **Width and place:** 280 px, resizable, 240 px minimum; right of the page, so the Library on the left stays
  navigation (Pages and Word both put properties on the right). Hidden until asked (View ▸ Show Inspector; a
  Pages-style shortcut is to be checked against `shortcuts-test`), and it remembers shown/hidden and the open
  sections per kind (a global setting like `library-collapsed-sections`).
- **Stays out of the way:** with the Library, the page and the Inspector open, the page keeps at least 480 px; if
  the window is narrower, the Inspector overlays nothing and simply refuses to open with a note in the status bar.
- **The Assistant panel** (ASSISTANT-DESIGN §1.1) takes the same slot as a fourth tab, so a window never carries
  two right-hand columns.
- **Office look:** section titles in the control font; fields in two columns, label left; no
  borders but the section rules (`stroke`); no color but the accent on the focused field. No icons that do not also
  have a word.

## 4. Decisions

Legend: **Panel** = a section or tab of the Inspector (or a list panel in the slot); **Menu/Toolbar**;
**Dialog**; **Settings**; **Palette** (command only); **Banner** (the in-document bar).

### 4.1 `.docx` (Track 1; the largest opportunity)

| Option or property | Decision | Why | What the panel holds |
|---|---|---|---|
| **Paragraph and character style, direct formatting** (font, size, color, alignment, indents, spacing, line height, list level, tabs) | **Panel: Format tab.** Phase 1 read-only ("Style at Caret"), Phase 2 editing. The Styles popup, ⌘B/⌘I/⌘U and alignment stay on the toolbar and keys | the textbook inspector case (§2): many related properties, live feedback, follows the caret. Lawyers check *why* a paragraph looks as it does (a style or a stray override) before they change it, and the effective-formatting resolver (`rackmac-docx/styles.rkt`) already answers that, so Phase 1 needs no editing core | *Style:* paragraph style and character style (popups), with "Based on" and a one-line difference note ("Heading 2, plus bold and 14 pt direct"). *Font:* family, size, bold/italic/underline/strike, color. *Spacing and indents:* before/after, line height (multiple, exact, at least), left/right/first-line or hanging. *Lists:* level, restart. *Tabs:* the stops with leaders. A **Clear Direct Formatting** button |
| **Edit a style's definition** ("Modify Style…") | **Dialog launched from the panel** (Phase 3) | modifying a style changes every paragraph that uses it; that is a deliberate act with an Apply choice (this document / the template), which a live panel makes too easy to do by accident | fonts, paragraph settings and "Based on / Next style", as Word's Modify Style |
| **Comments and tracked changes** | **Panel: Review tab**, replacing today's Comments-only panel for `.docx`; the panel stays one shared panel for every format that has comments | a *list to walk through*: author, date, kind, text, and Accept/Reject/Reply on each. Reviewing a redline is the core lawyer task, and the existing Comments panel is the right shape | rows for comments (threaded) and changes (insert, delete, move, format), a filter by author, kind and date, Accept/Reject (and All shown), and the **Markup choice** (All Markup is the only one built; Simple and No Markup join it) as a segmented control at the top, not buried in a menu |
| **Table properties** (borders, shading, widths, header row, cell alignment, merge) | **Panel: a Table section of the Format tab, shown only while the caret is in a table** (after `rd-tables`) | needs the same caret-following inspector; a floating table dialog loses the page. Merge, split and insert row/column also stay as menu items and a context menu | table: style, header row, banded rows, alignment, width. cell: shading (palette from `docx-theme.rkt` `table-palette`), borders, vertical alignment, margins |
| **Document properties** (title, author, dates, word count, protection, tracked-change count, whether hidden metadata is present) | **Panel: Info tab, read-only at first**; **Prepare to Send…** stays a **dialog** (`rd-scrub-ui`) | to *see* these is useful and cheap, to *change* them is rare. Scrubbing is a one-off with a report: modal | read-only fields; a "Prepare to Send…" button that opens the dialog |
| **Page setup** (size, margins, orientation, columns) | **Dialog** (File ▸ Page Setup…) | set once per document, and printing needs the dialog anyway | n/a |
| **Headers, footers, footnotes** | **A pane below the page** (`rd-stories-view`, `rd-footnotes`), not a panel | they are *text you edit in place*, where the page is | n/a |
| **Compare Documents** | **Dialog** (`rd-compare-ui`) | pick two files, write the result, open it | n/a |
| **Stale cross-references, fields** (`rd-fields-ui`) | **Banner** + command | one decision ("Update"); a list is not worth a panel | n/a |
| **Protection** (`rd-protection-ui`) | **Banner** | state plus one action | n/a |

### 4.2 Markdown notes

| Option or property | Decision | Why | What it holds |
|---|---|---|---|
| **Document properties** (front matter: title, tags, aliases, dates, status; later per-matter fields) | **Panel: Info tab** (a form), after the tag index lands | a note's properties are what the Library searches and sorts by. Hand-editing YAML is exactly the IDE-ness the office look avoids, and the form-view already supports text, choice and check fields. Edits write front matter through a text patch (undoable; the source stays plain Markdown) | title, tags (with completion from the Library), date, status choice; a read-only counts and links summary |
| **Format** (headings, lists, emphasis, links) | **Toolbar and Format menu stay**; no Format tab for notes at first | a note has few formatting choices (Heading 1-3, bold, italic, lists), each a single decision. A tab with five buttons duplicates the toolbar | n/a |
| **Document styles** (heading sizes, code size, named styles in `doc-style.rkt`) | **Settings** (Appearance ▸ Document Styles, with a live sample), not a panel | per-user and global, not per-document. A Styles *panel* arrives with Publishing (PUBLISHING-DESIGN: "Styles panel and style-sheet model"), when styles become per-document and exported | n/a now |
| **Tasks, tags, dates, backlinks** | **Library sidebar sections** (Tags and Backlinks planned; a Tasks list, `E17`) | navigation across notes, not editing one; it belongs on the bench with the Outline | rows; Tasks has Today/Overdue groups |
| **Publish options** (`publish-*`) | **Settings ▸ Publishing** plus the **File ▸ Publish…** dialog | set once, used rarely | n/a |
| **Export options** (`word-template`, `pdf-paper-size`) | **Settings ▸ Word and PDF**; page setup in the export dialog | same | n/a |
| **Spelling, wrap width, default view** | **Settings** (and the status bar for the view toggle) | global preferences | n/a |

### 4.3 Docling Reading view (Track 2)

| Option or property | Decision | Why | What it holds |
|---|---|---|---|
| **Conversion checks** (Check Conversion marks and their fixes) | **Panel: Review tab, list**: "Checks" | a *list to walk through*: today the marks are inline with Next/Previous Mark commands. A list shows how many there are, groups them by kind, and puts the fix next to each; the data already exists (`docling/check.rkt`) | rows: page, kind, text; actions: Go To, Apply Fix, Dismiss; filter by kind |
| **The selected item's properties** (label, heading level, caption link, list level, formula/code language) | **Panel: Format tab, "Item"** | a Docling item is the nearest thing to a paragraph style; a small form of choices is easier and safer than raw labels in a gutter, and the *Structure* commands already exist to back it | label (office names: Heading 2, Caption...), level, "Caption of" link, language |
| **Show Labels, Show Furniture, Show Structure, Check Conversion** | **View menu** (toggles), as built | one decision each, global per view | n/a |
| **The source page** | **Pane below the page** (as built) | it is a *picture to compare*, not properties | n/a |
| **Docling Checks setting** (`docling-checks`: which checks run) | **Settings ▸ Docling**, as built | a preference | n/a |

### 4.4 Code and review modes (Python, Racket, Scribble, Pollen, the small Languages)

| Option or property | Decision | Why |
|---|---|---|
| Language, read-only, zoom | **Status bar** segments (as built) | one decision, always visible |
| Review notes and comments | **The shared Comments panel** (Review tab) | same model as `.docx` and notes (annotations.rkt), "Save Review as Note" included |
| Compare | **Split pane** (E9) | a second document, not properties |
| Symbols and outline | **Library sidebar Outline section** for code Languages (a Language capability, TEXT-FIRST §8) | navigation |
| Find results | **Library sidebar panel** (`side-results`, E9) | a list to walk through that outlives the find row. Needs the sidebar host |
| Per-Language options (wrap width, comment prefix, tab width) | **Settings** per Language (TEXT-FIRST §13.3), no panel | few, global, set once |

No code-review option needs an inspector: a script has no properties the reader edits. Resisting one keeps the
review modes light.

### 4.5 Tabular (CSV, TSV), once approved

**Panel: Format tab, "Column"** (type, number format, width, sort, filter, header row) and **Info** (encoding,
delimiter, rows and columns). The grid is a table of many properties per column, and the page is the data, so this
is an inspector case (§2). It waits on `tab-model` (TABULAR-MODE-DESIGN) and on its approval.

### 4.6 Library and note metadata

| Option or property | Decision | Why |
|---|---|---|
| A note's tags, dates, links | **Info tab** (§4.2) for editing; **sidebar** (Tags, Backlinks) for browsing | editing is per document, browsing is across them |
| A file's path, size, modified date | **Info tab**, read-only; Reveal in Finder stays in the context menu | |
| A folder's options (Assistant allow-list, publish folder, show all files) | **Context menu + a small dialog** (and Settings ▸ Library for the global defaults) | per folder, set once; the sidebar is navigation |
| Library search and saved searches | **The sidebar's filter row and palette** | |

### 4.7 Extensions and the Assistant

- **Extension settings** keep to Settings ▸ Extensions (and `#lang rackmac/settings`).
- **An extension can register its own panel** today (`define-panel`, place `'right`); those join the Inspector as
  tabs by name, so an extension's panel does not need its own column (§3).
- **The Assistant panel** (E21) keeps its design and takes a tab in the same slot.

## 5. What the panel API needs first

Built: panel registry, the right slot, the Comments panel, native list/table/tree/form views, `'sidebar` places
(host pending). Missing, in the order the decisions need them:

1. **More than one panel in the slot, with a header that switches** (a segmented control), plus View ▸ Show
   Inspector and the remembered state. (`panels.rkt` shows the slot while at least one panel is shown; it does not
   yet arrange several.)
2. **Richer form fields.** `panel-field` has `check`, `choice`, `text` and `number`. A Format tab also needs a
   **color** field (a swatch opening the OS color panel, plus the token palette), a **stepper** beside a number
   (font size), a **segmented** field (alignment, B/I/U), and **section headers with disclosure**. Each gets a
   headless pure description and a light and dark test in the style of `tests/surface-themes-test.rkt`.
3. **A selection-driven refresh.** `view-refresh-on` exists; a panel needs the *selection moved* and *formatting
   changed* hooks as triggers, without redrawing on every keystroke.
4. **Edits through the document's undo.** A panel field's `set!` must call the same operation as the menu command
   (`.docx` `set-run-property`, `apply-style`; Docling patches; text patches for front matter), so there is one
   undo step per change and nothing a panel does is unreachable by keyboard.
5. **Accessibility.** Every field labelled for VoiceOver, tab order in reading order, no mouse-only controls
   (E10).

## 6. Order of work

1. The slot (§5.1) and the form fields (§5.2): shared, small, unblock everything. Track 3 owns the panel API.
2. **`.docx` Review tab** (revisions next to comments): the first lawyer-visible gain; the model exists.
3. **`.docx` Format tab, read-only** ("Style at Caret"): needs only `rd-view-read`.
4. **Docling Checks list** and **Markdown Info (front matter)**: small, independent.
5. **`.docx` Format tab, editing,** after `rd-view-edit` (#448) and `rd-surface-edit`; then **Table** after `rd-tables`.
6. **Tabular Column** after `tab-model`.

## 7. Proposed follow-up issues (append only)

Issue numbers are GitHub's; the old roadmap data file keeps issues filed after #329 on GitHub only (its header says adding
them there would renumber RM-N), so these are proposals for the lead to file, epic E9 unless noted. The
`sp-` prefix is this page's.

| Key | Title | Size | Depends on | Owner |
|---|---|---|---|---|
| `sp-slot` | Right slot holds several panels: segmented header, View ▸ Show Inspector, remembered state | M | the panel API | Track 3 |
| `sp-form-fields` | Form fields for an inspector: color, stepper, segmented, disclosure sections; light and dark tests | M | `sp-slot` | Track 3 |
| `sp-docx-review` | `.docx` Review tab: tracked changes beside comments; Accept/Reject; author and kind filters; Markup choice | M | `sp-slot`, `rd-revisions`, `rd-comments-pane` | Track 1 |
| `sp-docx-style-read` | `.docx` Format tab, read-only: style and direct formatting at the caret | M | `sp-form-fields`, `rd-view-read` | Track 1 |
| `sp-docx-format` | `.docx` Format tab, editing: style, font, spacing, indents, lists, tabs, Clear Direct Formatting | L | `sp-docx-style-read`, `rd-view-edit` (#448), `rd-surface-edit` | Track 1 |
| `sp-docx-table` | `.docx` Table section of the Format tab | M | `sp-docx-format`, `rd-tables` | Track 1 |
| `sp-docx-info` | `.docx` Info tab: read-only document properties; Prepare to Send button | S | `sp-slot`, `rd-scrub-ui` | Track 1 |
| `sp-md-properties` | Notes Info tab: front-matter form (title, tags with completion, date, status) written as an undoable patch | M | `sp-form-fields`, the tag index | Track 3 / Markdown |
| `sp-docling-checks` | Docling Checks list panel: marks by kind with Go To, Apply Fix, Dismiss | S | `sp-slot` | Track 2 |
| `sp-docling-item` | Docling Item section: label, level, caption link, language | M | `sp-form-fields`, `dl-structure` | Track 2 |
| `sp-tab-column` | CSV/TSV Column section of the Format tab | M | `tab-model` | Track 4 |
| `sp-modify-style` | Modify Style… dialog from the `.docx` Format tab | M | `sp-docx-format` | Track 1 |

Existing issues this reuses: `side-results` (Find Results, sidebar), `rd-protection-ui`/`rd-fields-ui`/`rd-scrub-ui`
(stay banners and dialogs), `rd-stories-view` and `rd-footnotes` (stay panes).

## 8. What this page does not decide

- The Inspector's shortcut (to be chosen against `shortcuts-test` and the modern-shortcuts rule).
- How the slot looks on Windows and Linux (all three are equal targets: Rackmac is fully cross-platform, owner
  2026-12-19).
- Whether a document-style Styles panel for notes arrives with Publishing or earlier: it waits on that design.
- The Markdown Info tab's per-matter fields (a lawyers' vocabulary the owner has not given): front matter keys
  stay free-form until then.
