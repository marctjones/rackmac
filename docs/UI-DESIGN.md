# Rackmac UI design: an office-style notes and documents app on native controls

_Status: two layers. The **v0.2.0 layer** (proposed and built 2026-09-25, tagged as a checkpoint) gave Rackmac
its modern chrome on native `racket/gui` controls: tokens, layout grid, toolbar, tabs, status bar, find row,
palette, context menus. The **notes layer** (this revision, 2026-09-25, for the re-plan in
[REPLAN.md](REPLAN.md) and the product in [PRODUCT.md](PRODUCT.md)) turns the window into a document-first
notes app for people who live in Word, Pages and Outlook: a Library sidebar, Markdown that renders while you
edit, a formatting toolbar, outline and backlinks, and code documents that look like code only when a document
is code. Each section below is marked **_Unchanged_** (still applies as built or planned) or
**_Changed 2026-09-25_** (new or revised for the notes product). Scope rules are the owner's and unchanged: existing
`racket/gui` controls only; modern layout and color; no custom widget toolkit, no Skia, no custom title bar, no
restyled buttons. Custom painting stays limited to surfaces that are ours anyway (editor, gutter, status bar) and to
`snip%` objects inside the editor. Fully cross-platform: every surface works on macOS, Windows and Linux (owner,
2026-12-19; this replaces "macOS first"). Nothing here
changes the core: command registry, keymaps, Languages, hooks, documents on `text%`, `#lang rackmac` with
ownership and unload. Every surface reads command metadata (`#:title #:help #:icon #:when #:aliases`, mode
`#:label`)._

## 0. The short version

_Changed 2026-09-25._

- **Layout:** title bar (native) → menu bar (native) → one-row toolbar of native icon buttons, with a
  **Format group that appears for notes** → **Library sidebar** (folders including OneDrive/SharePoint-synced
  folders, Recent, Tags, Outline, Backlinks; `⌥⌘S`) beside document tabs → optional InfoBar row → optional find row →
  **document area** → status bar. 4 px grid, real margins.
- **Two looks, one editor.** A Markdown note renders like a word-processor page: proportional font, centered
  6.5 in measure, headings sized and bold, lists indented, links clickable, checkboxes real, markup hidden
  (in the engine since 2026-12-18; Markdown Source shows it). A `.py` or `.rkt` file looks like code: monospace, unwrapped, gutter, Run. Both are the
  same `text%` with different styles, paragraph margins and snips (§5.3 says exactly what `text%` can and cannot do).
- **Formatted or Source, per document.** Any Markdown document switches between the formatted view and plain
  Markdown source (View menu, a Format-group button, a status segment, ⌥⌘U as in Chrome's View Source); the choice
  is remembered per document; the same formatting keys edit the same characters in both (§2.2.1).
- **Theme: Skeptical Engineering** (§1.0). Paper for documents, the bench for the Library, moss as the one
  accent, IBM Plex (Serif for notes, Mono for code, Sans for painted chrome text), Workbench drafting icons. Native
  controls stay native; the theme lives on the surfaces we paint.
- **Color:** the one token module for what we paint, light ("Paper") and dark ("Bench"). No new roles were needed
  for notes: headings use `heading`, markup `text-2`, links `accent`, overdue `error`.
- **UX:** discover by menu, toolbar, palette and shortcut hints; Office/Pages/Notes/Chrome shortcuts only; non-modal
  feedback; designed empty states (start screen, empty Library, no backlinks yet); keyboard everything.
- **Not in the default:** anything named after Emacs, Run for prose, a Racket scratch pad at startup. Those return
  only with the v0.8 preset or under Tools.
- **racket-skia:** out of scope (§5.1). _2026-12-13: native controls give way to custom controls drawn with `racket/draw`; Skia only later, if needed (§5.1)._

## 1. Visual language

### 1.0 The Skeptical Engineering theme

_Changed 2026-09-25 (new)._ Rackmac takes its look from the Skeptical Engineering design system
(`skepticalengineering-design`: `docs/brand-book.md`, `tokens/tokens.json`, the Workbench icon set), the system the
workshop's other desktop apps build against. Mockup: macOS Paper and Bench, Windows 11 Paper (the owner's design
canvas, "Rackmac UI — Skeptical Engineering"). What that means inside our scope rules:

- **Paper and bench.** Documents sit on `paper` (warm off-white, not white). The Library sidebar (§2.1) is the
  `bench`. _Changed 2026-10-20 (the owner: "the whole app is either dark or light theme based on the automatic
  setting or the manual setting"):_ the bench follows the appearance like everything else, a step below the paper in
  Light (`paper-sunk`) and the dark bench in Dark; it was dark in both. View ▸ Editor Theme (System, Light, Dark)
  sets the whole app: what we paint from the tokens, and the native controls and menus, through NSApplication's
  appearance (`rackmac/appearance.rkt`; System leaves it to macOS). The brand's bench-colored *title bar* is not
  possible: the title bar and menu bar are native, and stay so.
- **Modern macOS and Windows 11, by layout and not by effects.** From the platforms we take what the brand allows:
  a sidebar-plus-content window, a single toolbar row of native buttons, the platform's own title bar, menus and
  control font, 4 px spacing, generous document margins, keyboard access everywhere. We do not imitate Mica,
  acrylic, vibrancy, pill buttons or shadows; the brand forbids glass and layering, and `racket/gui` cannot restyle
  native controls anyway. Structure comes from 1 px `stroke` rules and type.
- **One accent.** `accent` is always `moss`. Earlier builds borrowed the OS highlight color; that is dropped, since the
  system allows one accent. `ochre` marks caution (find matches, warnings), `rust` errors. Code coloring necessarily
  uses more than one hue; it stays in those families (§1.2) at readable contrast.
- **Type.** IBM Plex Serif for notes (the person's voice), IBM Plex Mono for code, paths and headings in the
  Markdown source view, IBM Plex Sans for text we paint in the chrome. Plex is used when installed and falls back to
  installed faces (§1.3). **Open question for the owner (#330):** bundle the Plex TTFs (OFL 1.1) inside the app. `racket/draw`
  cannot load a font file, so that needs a CoreText registration call through the FFI, a new kind of code in the
  core. Until it is decided, installing Plex (for example `brew install --cask font-ibm-plex-serif
  font-ibm-plex-mono font-ibm-plex-sans`) switches Rackmac to it with no other change.
- **A note on audience.** The brand is "half workshop, half terminal"; the product is for lawyers who live in Word
  (PRODUCT.md). Where the two pull apart the product wins: prose is serif at a readable size, labels are plain nouns
  in Plex Sans rather than uppercase mono, and mono appears only where it carries information (code, paths, dates,
  shortcuts).

### 1.1 What is native and what we paint

_Changed 2026-09-25: two additions in the right column (sidebar tree, editor snips)._

| Native `racket/gui` (OS look, OS accessibility) | Painted by Rackmac (`racket/draw`) |
|---|---|
| title bar, menu bar, `button%` (toolbar, dialogs), `text-field%`, `check-box%`, `choice%`, `list-box%` (Recent, Tags, Outline, Backlinks, results), `tab-panel%`, `message%`, `dialog%`, `popup-menu%` (Heading▾, Export▾, context menus), file and message dialogs | editor surface (`editor-canvas%` on `text%`): background, text, selection, caret, current line, find matches, prose and syntax styles; **editor snips** (checkbox, fold, image preview); gutter; status bar (`canvas%`); toolbar icons (vectors rendered to `bitmap%` labels); the Library sidebar's lists (Recent, Folders: a painted `canvas%`, §2.1); pane splitters (E9) |

### 1.2 Color tokens (`rackmac/ui/tokens.rkt`)

_Changed 2026-09-25: values are now the Skeptical Engineering tokens (§1.0); the roles are unchanged, plus four
`bench-*` roles for the Library sidebar. Notes reuse existing roles: `heading` for heading text, `text-2` for markup
characters, quotes and done tasks, `accent` for link text and today's date, `error` for overdue, `match` for find,
`line-highlight` off for prose. High-contrast columns remain RM-145._

Roles, not colors: code asks for `(token 'name)`, never a hex value. Each role names the design-system token it
takes (the light value is the token's light value, the dark value its dark value). Two source tokens that fail
4.5:1 for small text, `ink-label` and `bench-quiet`, are deliberately not mapped to any text role.

| Role | Light | Dark | Source token | Used for |
|---|---|---|---|---|
| `surface` | #F8F8F6 | #1C1C1C | `paper` | editor background (`canvas-background`) |
| `text` | #2A2A28 | #C8C8C0 | `ink-body` | editor text (`fg`) |
| `text-2` | #686860 | #909088 | `ink-quiet` | gutter numbers, status segments, placeholders, **Markdown markup, quotes, done tasks** |
| `text-disabled` | #888880 | #808078 | `ink-label` | dimmed segments (not required to pass 4.5:1) |
| `stroke` | #DCDCD4 | #3A3A36 | `rule` | 1 px line above the status bar, gutter edge, **sidebar edge** |
| `line-highlight` | #EFEFE9 | #242422 | `paper-sunk` | current line (prose Languages off, code on), code spans |
| `selection` | #D5E3D3 | #2F4430 | moss over paper | text selection where we paint it; `text%` draws the OS color itself |
| `accent` | #4A7C4A | #80A080 | `moss` | status-bar hover underline, gutter marker for the current line, find count when matches exist, **link text, due today** |
| `match` / `match-current` | #EDE3B8 / #D9C77E | #4A4424 / #5A4E20 | `ochre` family | Find All highlights (RM-109) |
| `info` / `success` / `warning` / `error` | #505048 / #3A5C3A / #6A6030 / #7A3526 | #A0A090 / #A0C0A0 / #D8C890 / #E0A090 | `ink-muted` / `moss-ink` / `ochre-ink` / `rust-ink` | status-bar icons, find "No matches", InfoBar text, **overdue tasks (`error`)**; the system has no blue, so `info` is plain ink |
| `status-bg` | #EFEFE9 | #242422 | `paper-sunk` | status bar: one step off the page, ruled above |
| `comment` / `string` / `constant` / `keyword` | #686860 / #6A6030 / #505048 / #3A5C3A | #909088 / #D8C890 / #A0A090 / #A0C0A0 | `ink-quiet` (italic) / `ochre-ink` / `ink-muted` / `moss-ink` | syntax coloring in code Languages |
| `heading` / `face-error` | #1C1C1C / #7A3526 | #E0E0D8 / #E0A090 | `ink` (bold) / `rust-ink` | note headings; lexer errors |
| `bench` / `bench-heading` / `bench-text` / `bench-rule` | #EFEFE9 / #2A2A28 / #505048 / #DCDCD4 | #141413 / #E0E0D8 / #A0A090 / #505048 | light: `paper-sunk`, `ink-body`, `ink-muted`, `rule`; dark: `bench-*` | the Library sidebar (§2.1); light with the app since 2026-10-20 |
| `bench-hover` | #E2E2DA | #242422 | ours | the fill of the selected sidebar row, a step below the bench |

As built (`rackmac/ui/tokens.rkt`): the match colors are ours (the system's `ochre-tint` is too faint to find text
by), picked so that `text` on them stays above 4.5:1; dark `match-current` was darkened from the first choice when
the contrast test flagged it.

Rules: `text` and `text-2` on `surface`, and every status token on `status-bg`, meet 4.5:1 (a test computes
it); `stroke` and `accent` on their surfaces meet 3:1; nothing is conveyed by color alone (the current find match
also gets a thicker outline, the modified tab also has "•" and the window title, a done task is also checked and
a folded section also shows "…"). High-contrast variants (RM-145) are two more columns of this table.

### 1.3 Typography

_Changed 2026-09-25: the Skeptical Engineering faces (§1.0). `prose` is IBM Plex Serif, `mono` IBM Plex Mono,
painted `ui` text IBM Plex Sans; each falls back to the first installed face in its list (`resolve-face` over
`get-face-list`, `rackmac/theme.rkt`)._

Native controls use the OS control font automatically (`normal-control-font` is `.AppleSystemUIFont` 13 on
macOS and Segoe UI on Windows; nothing to do). We choose fonts only for what we paint and for the start screen.

| Slot | macOS | Windows | Where |
|---|---|---|---|
| `prose` | IBM Plex Serif → Charter → Georgia, `mono` size + 1 (15), line spacing 4 | IBM Plex Serif → Cambria → Georgia | Markdown and Plain Text body: the "Prose" named style, derived from "Standard" (so zoom scales it), chosen by the Language's `document-style` local through `buffer%`'s `default-style-name`. Headings 1.6× / 1.35× / 1.15× bold (H4–H6 1.0× bold) arrive with `md-render`. |
| `mono` | IBM Plex Mono → Menlo, 14 | IBM Plex Mono → Cascadia Mono → Consolas, 12 | code Languages ("Standard"), gutter, fenced code and inline code in notes (inline code one point smaller than the prose around it) |
| `ui` | IBM Plex Sans at `normal-control-font`'s size, else the control font (13) | same (Segoe UI 9 pt) | status bar, InfoBar text, sidebar tree |
| `ui-small` | `small-control-font` (11) | `small-control-font` | status segments when the window is narrow |
| `title` | `ui` face at 22 bold | `ui` face at 20 bold | start screen heading (`message%` with `font`) |
| `subtitle` | `ui` face at 15 | `ui` face at 14 | start screen card titles |

Zoom (`font-size`, existing) scales the "Standard" style, and every note style is derived from it in the shared
`style-list%` (`find-or-create-style base delta`), so headings and code spans scale with it; a `ui-scale` setting
(RM-146) scales gutter and status bar fonts and metrics in the same step.

### 1.4 Spacing, metrics, motion

_Changed 2026-09-25: the prose measure is a page, not 80 columns; sidebar width added._

- **4 px grid** through `panel%` `border`, `spacing`, `horiz-margin`, `vert-margin`: window rows `border 0`,
  toolbar buttons 30 × 28 pt, 2 pt apart within a group and 14 pt between groups, flexible space around the
  document's own group (§2.3.1), InfoBar and find row `border 8 spacing 8`,
  dialogs `border 16 spacing 12`, sidebar `border 0`, sidebar section headers 8 px above.
- **Editor margins:** `horizontal-inset` 16, `vertical-inset` 12 for code. **Prose measure:** `prose-measure`
  (80) characters of the prose face, about 6.5 in at the default zoom; the text is **centered** by widening the
  canvas's own horizontal inset to `(view-width − measure) / 2` (`centered-inset` in `layout.rkt`, applied by the
  editor canvas on resize, on switching documents or Language, and on zoom), never below 16, with 48 px above the
  first line (`prose-inset-y`). _Changed 2026-09-25:_ this replaces the earlier plan of per-paragraph margins, which
  would have to be recomputed for every paragraph on each resize; `buffer.rkt`'s `set-max-width` clamp stays as the
  fallback. Code Languages: unwrapped, no centering.
- **Sidebar:** fixed 240 px (`min-width 240`, `stretchable-width #f`), a setting from 200 to 360; drag-resize arrives
  with the E9 splitter (v0.6).
- **Row heights** follow the controls: toolbar = button height + 8; tab strip as `tab-panel%` draws it; status
  bar 24 (macOS 22); InfoBar one line of `ui` + 16.
- **Motion:** none required. State changes are instant; caret blink is the editor's own. A reduced-motion
  setting exists from day one so anything added later (a status message fade) has an off switch.
- **Painted lists, shape and focus** _(added 2026-10-10, platform alignment)_: `layout.rkt` holds one set of
  metrics for every painted list (the Library's Recent and Folders, the Outline, the start screen's Recent):
  a row is its text plus `list-row-pad` above and below (4 on macOS, about 24 px rows; 6 on Windows, whose
  lists and navigation panes sit taller), the chevron gutter 8, a tree level 16, flat text and section labels
  at 12 (the brand's `space-3`), all on the 4 px grid. The brand's shapes: `radius-sm` (3) on inputs (the
  filter row), `radius-md` (4) on buttons (the start screen's action boxes, the letter tile), rules and rows
  square; nothing pill-shaped. Keyboard focus is one `focus-width` (2 px, the brand's `stroke-focus`) accent
  ring on every painted surface (list rows, status segments, start-screen boxes), drawn inside the item. These
  are where the HIG, Fluent and the brand agree: Windows 11 rounds in-page controls at 4 px and its focus
  visual's primary border is 2 px; the HIG shows focus by a ring on fields and a highlight on lists, and sets the
  macOS hit target at 28×28 pt default, 20×20 minimum (the rows and segments clear 20); macOS fields are rounded
  by convention (observed, not a stated HIG rule).

### 1.5 Icons

_Changed 2026-09-25: the Skeptical Engineering Workbench set replaces the Fluent-style drawings; names added for
notes._

The Workbench set: drafting-style line icons on a 24-unit grid, a 1.5-unit stroke (1 px at 16 px) with square caps
and miter joins. Rackmac does not draw them itself: `tools/workbench-icons.rkt` copies the icons it uses from the
design repository into `rackmac/ui/workbench-icons.rktd`, taking each icon's **outlined** form (the stroke already
expanded to shapes), and `rackmac/ui/icons.rkt` interprets those paths (absolute `M L Q C A Z`; quadratics and arcs
become cubics) into a `dc-path%` that it fills. So the icons match the design system exactly, and no SVG stroker is
needed. The tool holds the mapping from Rackmac names to Workbench names (`run` → `play`, `activity` →
`logbook-moth`, `palette` → `terminal`, `zoom-reset` → `ruler`, …); `icon-source` reports it. Icons are rendered on
demand into a `bitmap%` at the display's backing scale (`make-bitmap #:backing-scale`) and handed to `button%` as
a bitmap label, so `#:icon` drives native buttons directly. **Gap (#332):** Workbench has no text-formatting icons (bold,
italic, heading, lists, quote). The Format group uses letter labels for Bold and Italic, as Pages does, and the
rest need drawing to `docs/iconography.md`'s rules in the design repository first, then vendoring. Toolbar icons take their color from the native chrome
(`get-label-foreground-color`), not from the editor tokens, so they stay visible when the editor is dark and
the Win32 chrome is light; only status-bar and gutter icons use `text`. Commands without `#:icon` get a
letter tile (their initial in a nearly square tile, `radius-sm`), which RM-052 "Add to Toolbar" needs. Set as built (49):
`new open save save-as close undo redo cut copy paste select-all find replace goto comment duplicate delete-line
arrow-up arrow-down indent outdent zoom-in zoom-out zoom-reset wrap theme activity palette language run run-all
keyboard help book info settings extensions history search chevron-down chevron-right chevron-left more x check
warning error maximize print`. **Added for notes:** `bold italic code-inline link
heading list-bullet list-number checklist quote export import word pdf note folder folder-cloud tag calendar outline
backlink today lock`.

### 1.6 Light and dark for every surface (2026-10-20)

Every surface Rackmac paints takes its colors from `ui/tokens.rkt` by role, and follows the Editor Theme setting
(System / Light / Dark; View ▸ Editor Theme). Native controls (Settings, menus, the Open dialog, buttons) follow the
OS. `tests/surface-themes-test.rkt` lists each surface's token pairs and checks their contrast in both appearances;
`tests/docx-theme-test.rkt` does the same for the `.docx` page.

| Surface | Colors from | Switches live by |
|---|---|---|
| Editor, code and prose Languages, code-review syntax | `surface`, `text`, face roles (`theme.rkt`, `highlight.rkt`) | `refresh-appearance!` restyles every buffer |
| Notes (Markdown) | named styles from `md-style.rkt`, cached per theme | same |
| Docling Reading view | `doc-style.rkt` roles; labels, table rules, picture frames, key/value rows painted from tokens at paint time | `'theme-changed` repaint |
| Docling source-page strip | the page picture keeps its own pixels on a white sheet (it is a scan); frame and boxes use `stroke`, `accent` | n/a |
| **`.docx` page** | white page and black text in every appearance by default (rule C). With **Settings ▸ Appearance ▸ Dark Word pages in Dark Mode** (`docx-page-follows-theme`, off by default) `docx-theme.rkt` applies in Dark Mode: `surface`/`text`. The file's own colors are kept when readable (4.5:1) and lightened toward white just enough when not; text on a highlight or shading is judged against it. Selection `selection`, caret `text`, commented text `match`, table rules `stroke`, shading `line-highlight` | `docx-view%` `retheme!` on `'theme-changed`; printing and Export as PDF always use the light palette |
| Status bar, gutter, find bar, panels' rules | `status-bg`, `text`, `stroke`, severity roles | `'theme-changed` repaint |
| Library sidebar and start screen | `bench*` roles, the same in both appearances by intent | n/a |
| Toolbar and menu icons | the OS label color (`get-label-foreground-color`) | the OS |

Always Use a Light Page (View ▸ Editor Theme ▸ Light) keeps every page light, whatever the Word-page setting says.

## 2. Window layout

_Changed 2026-09-25: the sidebar and the two document looks are new; tabs, InfoBar, find row, status bar,
palette, dialogs, context menus and notifications are as built or as planned before._

```
frame% (native title: "• Weekly notes.md — Rackmac")
├─ menu-bar%                           native, generated from #:menu: File Edit Format View Tools Help
└─ vertical-panel% border 0 spacing 0
   ├─ toolbar   horizontal-panel%      button% per toolbar item; Format group only for prose Languages; start screen: New Note, Open, palette only
   ├─ horizontal-panel% border 0 spacing 0
   │  ├─ sidebar  vertical-panel% 240  Library: filter, Recent, Folders (hierarchical-list%), Tags, Outline, Backlinks
   │  └─ tabs     tab-panel%           '(no-border flat-portable can-reorder can-close new-button)
   │     └─ vertical-panel% border 0
   │        ├─ infobar  horizontal-panel% hidden unless a message is pending
   │        ├─ find     vertical-panel%   hidden; one or two rows
   │        └─ horizontal-pane%
   │           ├─ gutter  canvas%         code Languages only
   │           └─ editor  editor-canvas%  or the start view when nothing is open
   └─ status   canvas%                 message segment left, clickable segments right
```

### 2.1 Library sidebar

_Changed 2026-09-25 (new)._

- **What it is.** The Library is an ordered list of folders the person chose (`library-folders` setting). A folder is
  a folder: `~/Documents/Notes`, a OneDrive folder, a SharePoint document library synced by the OneDrive client.
  On macOS those live under `~/Library/CloudStorage/OneDrive-<Org>/` and
  `~/Library/CloudStorage/OneDrive-SharedLibraries-<Org>/`; iCloud Drive under
  `~/Library/Mobile Documents/com~apple~CloudDocs/`. **Add Folder…** (`get-directory`) lists those candidates
  above the dialog button when they exist, with a cloud icon. That is the entire OneDrive/SharePoint integration:
  the sync client does the syncing, Rackmac reads and writes files. No Graph API, no sign-in.
- **Look (Skeptical Engineering, §1.0).** The sidebar is the `bench`: `bench-text` rows in `ui`, the selected row
  `bench-heading` with a 2 px `accent` marker on its left edge, `bench-rule` between sections and on the edge
  next to the tabs, sections labelled in `ui-small` (not uppercase mono: `bench-quiet` fails contrast). A bench is
  only possible on surfaces we paint: a native `list-box%` draws the OS's light table and a native `text-field%` a
  white box. **Decision for the owner (open, #331):** (a) every sidebar list editor-based (`hierarchical-list%` takes our
  background and styles) and the filter a painted row "Find a note ⇧⌘O" that opens Quick Open over the Library, as
  the mockup shows; or (b) a `paper-sunk` sidebar that keeps native `list-box%`es and a native filter field, which
  keeps the OS's VoiceOver support for Recent, Tags, Outline and Backlinks (§2.5) but gives up the bench.
  Recommended: (a), because the Folders tree is already editor-based in either plan, so the E10 accessibility work
  (v0.7) is needed for the sidebar regardless; (a) adds three more lists to that work.
- **Sections, top to bottom** (each a header in `ui-small`, `bench-text`):
  1. `text-field%` **Filter** (matches titles and paths; Enter opens the first hit; ⇧⌘O Quick Open is the same
     search as a picker).
  2. **Recent** (`list-box%`, last 10, from `recents.rktd`).
  3. **Folders** (a painted tree: one root per Library folder, subfolders collapsible,
     files `.md .markdown .txt .rkt .py .json .yaml .csv`; other files hidden by default, a setting shows all;
     modified open documents get the "•" prefix as tabs do).
  4. **Tags** (v0.4; `list-box%` of `#tags` and front-matter tags with counts; selecting filters Recent and Folders).
  5. **Outline** (v0.4; `list-box%` of the current document's headings, indented by level; follows the caret;
     click jumps).
  6. **Backlinks** (v0.4; `list-box%` of notes linking here, one row per linking line; click opens at that line;
     "Unlinked mentions" below).
  Sections collapse by clicking their header; the state persists. Outline and Backlinks share the lower half.
- **Actions.** Click opens (single tab per file, as today). Right-click (`popup-menu%` from the context registry,
  group `library`): New Note Here, New Folder, Rename, Reveal in Finder, Copy Path, Move to Trash (uses the Finder
  Trash through `/usr/bin/osascript`, **verify**; otherwise a confirm-then-delete with the file name). Drag a file
  into the editor to insert a link to it (`on-drop-file` exists on the frame; per-widget drop **verify**).
- **Toggle:** **View > Show Library** `⌥⌘S` (Apple Notes: Show Folders). `⌘B` cannot be the sidebar key any
  more; it is Bold. Save All loses `⌥⌘S` and keeps its menu item.
- **Refresh:** `filesystem-change-evt` per Library folder (v0.4) plus a rescan on `on-activate`; v0.3 rescans on
  activate and after our own saves.
- **Empty state:** "No folders yet. Add the folder where you keep your notes (OneDrive and SharePoint folders
  work)." with an **Add Folder…** button.
- **Keyboard:** Tab into the filter, Tab again to the tree; arrows move, Right/Left expand/collapse, Enter opens,
  Space previews nothing (no preview pane in this iteration).

_As built (#273, 2026-09-26, working assumption #331 (a); lists repainted 2026-09-27):_
`rackmac/library/sidebar.rkt` (data, commands, refresh) and `rackmac/ui/sidebar.rkt` (painted widgets). Recent
and Folders are each one `canvas%` (`bench-list%`) that paints its rows from a pure layout function
(`layout-bench-rows`, `draw-bench-list`), the start screen's pattern (§2.8); Folders is filled lazily as folders
open. The first build used `mrlib/hierlist` and was replaced because none of this was reachable through its API:
its selected-row fill was the OS highlight and its outline and disclosure arrows were blue, and its reported
height disagreed with its layout, so Recent cut its last row in half. Now: the selected row is `bench-heading`
text on a `bench-hover` fill with a 2 px `accent` marker at the sidebar's left edge; while the list has the
keyboard, the 2 px `accent` focus ring as well (focus is a change of shape; 1 px before 2026-10-10).
_Platform alignment (2026-10-10):_ the filter row is a rounded (`radius-sm`) field with the Workbench
`search` glyph before "Find a note", as a search field reads on both platforms; section labels are the small
UI font at a **medium** weight (macOS sidebars show group headers heavier than rows by convention, Fluent names
Body Strong for section headers, the brand says weight 500 and never 700); row metrics are `layout.rkt`'s (§1.4). Not done, for the owner:
the brand's "hover darkens text" on rows, since macOS sidebars do not react to pointer hover and macOS is the
release target (a `windows?`-gated hover fill is the Fluent-side option). Disclosure chevrons are the Workbench
`chevron-right` / `chevron-down` drawn as vectors in `bench-text`, `accent` while the pointer is on the row (the
design system's rest color for nav chevrons is `bench-rule`; `bench-text` was chosen here for contrast). Long
names end in "…". Recent is exactly as tall as its rows (up to 10), from the same layout that paints them, and
never scrolls; Folders scrolls with the wheel, keeps the selection in view and shows a thin `bench-rule` thumb
only while it overflows. There is no native scrollbar or canvas border (the first live look showed a light gutter
and a box around each list), so the sidebar reads as one bench divided by `bench-rule` lines. The filter row,
section headers and the right-edge rule are small `canvas%`es, since panels cannot be colored. The empty state's
**Add Folder…** is a row, not a native button (a button would sit on an OS-colored strip). Keyboard: showing the
Library (⌥⌘S) puts focus on the filter row; Tab: filter → Recent → Folders → document; Escape returns to the
document; Up/Down move without opening; Right opens a folder and goes into it; Left closes an open folder or goes
to the enclosing one; Return opens (a folder opens or closes); ⌘ shortcuts work from inside it. A click opens a
file, a double-click opens or closes a folder, a click on a chevron opens or closes without selecting, and a
right-click selects the row and shows the `library` menu. The selection follows the current document. The width is
a setting (`library-width`), not yet draggable (pane splitters are E9). Windows has no Show Library shortcut yet.
**Accessibility (#399):** not verified with VoiceOver. As far as racket/gui's Cocoa backend goes, neither a
`canvas%` nor hierlist's `editor-canvas%` publishes an accessibility tree, so the rows were not exposed before
either; keyboard access is unchanged and tested. The layout function already yields each row's label, kind
(folder, open or closed), depth and rectangle, which is what an NSAccessibility bridge needs.

### 2.2 The document area for notes (Markdown, WYSIWYM)

_Changed 2026-09-25 (new)._

The file on disk is plain Markdown, so a colleague opening it in another app sees ordinary Markdown. _Changed
2026-12-18:_ in the engine's Formatted view every markup character is hidden (zero width) and the caret never
stops inside it; the full rules are §5.3, "Hidden markup in Formatted". The table below is the `text%` design of
2026-09; where a row says a marker is drawn in "Markup" or `text-2` (`#`, `-`, `>`, `(url)`, `[ ]`), Formatted now
hides it, drawing bullets and numbers in the margin, a quote's rule, a code box and a rule line instead:

| Markdown | Rendering in the editor | Mechanism |
|---|---|---|
| `# Heading` … `###### ` | heading text in `heading` color, bold, 1.6× / 1.35× / 1.15× / 1.0×; the `#` marks in `text-2` at 0.8× | `change-style` with named styles "Heading 1..6", "Markup" |
| paragraph | `prose` font, `text`, centered measure, line spacing 4 | Standard style + paragraph margins |
| `**bold**` `*italic*` `` `code` `` | bold / italic / `mono` on `line-highlight` background; markers in "Markup" | style runs |
| `- item`, `1. item` | hanging indent (first line −16 px, body +24 px per level); the bullet character stays (`-`, drawn in `text-2`); numbers stay | `set-paragraph-margins` |
| `- [ ] task`, `- [x] task`, `- [-] task` | v0.3: `[ ]`/`[x]` in "Markup"; v0.4: a checkbox `snip%` drawn as a 14 px box with the OS accent check, clickable; done text in `text-2`, cancelled drawn with a line through it by the snip's paragraph decorator (`style-delta%` has no strikethrough) | snip whose `get-text` is `[ ]`, `[x]`, `[-]` |
| `> quote` | left margin +24, `text-2`, the `>` in "Markup" | paragraph margins + style |
| ```` ```lang ```` fenced code | `mono`, `line-highlight` background across the block, Racket/Python coloring inside (v0.5) | style runs; the block is a paragraph range |
| `[text](url)`, `<https://…>`, `[[Note]]` | text in `accent`, underlined; `(url)` in "Markup"; hover shows the target in the status message; **⌘-click follows** (Word's convention); plain click places the caret | `set-clickback` on the span; modifier check in `buffer%` `on-event` |
| `![alt](image.png)` | v0.5: the source line stays; an `image-snip%` preview (scaled to the measure) sits on its own line below, excluded from the file by `document-text` | image snip with `get-text` "" |
| `\| a \| b \|` tables | `mono` block at the code size, every character (pipes and delimiter row too) one size, so the columns Tab aligns line up (built 2026-12-16, `md-style.rkt` `with-table-roles`); no table layout in `text%`: drawing a grid waits for the engine's `replace` decorations (Wave F) | style runs + reformat command |
| `---` | a thin `stroke` line drawn by a rule snip | snip with `get-text` `---` |
| `#tag`, `2026-09-30`, `due 2026-09-30`, `TODO`/`WAITING`/`DONE` in a heading | v0.4: tag in `accent` tinted background; today's date `accent`, overdue `error`, done `success`; keyword bold in the state's color | style runs |
| YAML front matter | collapsed to one dim line "title · tags" with a disclosure; open shows the block in `mono` | v0.4 fold snip |
| markup hidden | _Changed 2026-12-18:_ in the engine, Formatted hides **all** markup, always: the text shows as in a word processor, bullets and numbers drawn in the margin, quotes as a left rule, code blocks as a box, rules as a line. Editing rules in §5.3, "Hidden markup in Formatted" | engine `hidden-style` text style (zero width) |

_As built (#300, #408, 2026-12-10):_ `rackmac/md-fold.rkt` (Collapse/Expand Section ⌥⌘[ / ⌥⌘]) and `rackmac/md-front-matter.rkt`. A fold is one `source-snip<%>` whose `get-text` is the hidden source and whose count is its length, so positions stay source offsets; the find bar runs the `'reveal-range` hook before it selects a match, which expands a fold the match is in. Front matter opens closed ("▸ title · tags"); open, only its first `---` is a snip ("▾ ---") and a click closes and re-summarizes it. Folds are not saved, are expanded in the Source view, and a block being typed under the caret stays open.

_As built (#266, #268, 2026-09-26):_ `rackmac/md-style.rkt`. Each run's role stack from `style-runs` folds into
one delta style derived from the document's base style ("Prose"); the single-role ones are named ("Heading 1".."6",
"Markup", "Strong", "Emphasis", "Code", "Code Block", "Link", "Quote"). Join styles are not used: snip-lib's join
update stores the transparent-text flag on the shift style, so joined styles painted a white text background.
Indents: 24 px per quote or list level, an item's first line hanging 16 px. Code backgrounds cover the characters
only (`text%` has no full-width paragraph fill). On a 282 KB, 5,000-line note: 5-6 ms CPU per keystroke (one
paragraph restyled), about 0.65 s for the first render.

_As built (#338, 2026-09-26):_ links are not clickbacks (text%'s fire on a plain click). `buffer%` asks the
Language's `link-at` local (Markdown: `rackmac/md-links.rkt`, from the parser's document; in the Source view from the
line under the pointer) and, on ⌘-click (Ctrl+click on Windows), runs the `follow-link` hook
(`rackmac/md-links-open.rkt`): http(s)/mailto to the browser or mail app, `.md` in Rackmac, other files and folders
with the default app (`open-externally`, a parameter), relative paths against the note's folder, `[[Name]]` as
`Name.md` beside the note until the Library index resolves titles. Hover puts the target in the status message; ⌘
shows the hand cursor over a link.

Behavior: Enter continues lists and checklists; Enter on an empty item ends the list; Tab/Shift+Tab indent and
outdent an item; typing `[[` opens the note picker (v0.4); a smart-typing setting is **off** (lawyers paste
citations with straight quotes; the file is Markdown, not typography). The find row, selection, undo, zoom and
word count work as today because nothing but styles changed.

#### 2.2.1 Two views of one document: Formatted and Markdown Source

_Changed 2026-09-25 (owner requirement)._ Every Markdown document has two views, switched per document at any time.
Both edit the same `text%`; the file never changes shape.

| | **Formatted** (default for notes) | **Markdown Source** |
|---|---|---|
| Looks like | a word-processor page: the table above (prose font, centered measure, sized headings, rendered bold/italic, lists and checkboxes, links as link text with the URL de-emphasized) | exactly today's Markdown mode: `mono`, unwrapped-at-window (80-column wrap), headings and inline code colored, every character the same size, no snips, no clickbacks, no centering |
| Markup | hidden, always (engine, 2026-12-18; §5.3 "Hidden markup in Formatted") | always visible, plain |
| Who wants it | writing and reading notes | fixing a table, pasting a big block of raw Markdown, checking what a colleague will see in another tool, or when something renders unexpectedly |

- **Default.** Formatted for `.md`/`.markdown`; a setting `markdown-default-view` (Formatted / Source). Documents
  above the large-file threshold (500k characters, existing guard) open in Source with a status message, because
  styling them is slow; the toggle still works on request.
- **How to reach the toggle** (all run the one command `toggle-markdown-view`, so they never disagree):
  1. **View > Show Markdown Source** as a `checkable-menu-item%` (checked when in Source; `#:when` Markdown).
  2. The **Format group's last button**, whose icon and title swap between "Show Markdown Source" and "Show
     Formatted" (`button%` has no pressed state; a swapped label is the native way to show a toggle).
  3. A **status-bar segment** "Formatted" / "Markdown" next to the Language segment, clickable like the Language
     segment (hint: "Click to switch between the formatted view and Markdown source").
  4. Shortcut **⌥⌘U**: Chrome's and Safari's View Source key, which the owner's audience already knows; it is free in
     the defaults, is a ⌘ combination with a letter (allowed by `shortcuts-test`), and does not touch ⌘/ (Toggle
     Comment). Typora's ⌘/ and Obsidian's ⌘E were considered and rejected: ⌘/ is taken and ⌘E is Word's "center".
- **Remembered per document.** The choice is stored with the document's recents entry (`recents.rktd`: path, last
  view, cursor), so a note you keep in Source stays in Source across sessions; new documents follow the setting;
  untitled documents follow the setting until first saved.
- **Editing in Formatted view.** _Changed 2026-12-18:_ the markup is hidden, and editing follows a word
  processor's rules: the caret never stops inside hidden markup, Backspace never deletes half a delimiter, Enter
  continues lists and quotes. Text pasted from another app appears exactly as pasted (its Markdown characters are
  escaped); only Rackmac's own copy brings its formatting. The full rule set is §5.3, "Hidden markup in Formatted".
  - **Bold, Italic, Link, Headings, lists** are the same commands in both views (§2.4): they edit the source
    (`**` around the selection or the word at the caret; a `## ` prefix on the line; `- [ ] ` on the line) and the
    region restyle renders the result at once. Toggling again removes the markup. In Source view the same keys
    insert the same characters; they simply stay plain.
  - **Checkboxes** in Formatted view are snips: click toggles, ⇧⌘U toggles at the caret; in Source view they are
    the characters `[ ]` / `[x]` and ⇧⌘U still edits them.
  - **Links**: Formatted shows only the text, in `accent`, underlined; ⌘-click follows in both views. ⌘K in
    Formatted asks for the address (as Word does); in Source it wraps the selection with the caret in the URL. Pasting a URL onto a selection wraps it as a link (both views).
- **Copy and paste.** _Changed 2026-12-18:_ in Formatted, Copy puts what shows on the system clipboard (a mail or
  Word document receives the words, not `**`), and Rackmac keeps the Markdown of the copy: pasting into a note
  while the clipboard still holds that text pastes the Markdown, so the formatting comes along (spans cut by the
  selection are closed again; a selection of several lines takes its first line's `- ` or `> `). In Source, Copy
  yields the source. Copy as Rich Text (v0.4) is the explicit way to hand Word formatted text.
- **Switching** is a full restyle of the document (clear to Standard, then either render or the source coloring),
  inside one edit sequence so it paints once; cursor and scroll position are kept; nothing enters undo. A 5,000-line
  note switches in well under a second (acceptance in `md-view-toggle`).

_As built (#269, 2026-09-26):_ `rackmac/md-view.rkt` (the views; markdown-mode's highlighter, `#:on-enable` and
`#:on-disable`) and `rackmac/md-view-commands.rkt` (`toggle-markdown-view`). The view is the document local
`markdown-view`; Source shadows `document-style` ("Standard"), `restyle-edit`/`restyle-flush` (#f: whole-document
recoloring shortly after typing stops, as before #266) and `center-measure` (#f: the canvas keeps the code insets; the
80-column wrap stays). Formatted removes the shadows. The status segment sits right after the Language. Windows has no
shortcut yet (Ctrl+Alt+letter is AltGr; Ctrl+U is Underline). The per-document memory is on only in the app
(`enable-markdown-view-memory!`, like recents tracking). A 227 KB, 5,000-line note switches in about 0.5 s each way.
Copy (#334) is `buffer%`'s `copy` override (text%'s `cut` calls it): plain text only, never text%'s styled snips, so
nothing of either view's rendering reaches the clipboard.

### 2.3 Format group and Format menu

_Changed 2026-09-25 (new)._

The toolbar is one row (as built). For prose Languages the registry adds a **Format** group via
`add-toolbar-item! #:mode 'markdown-mode` (the same `#:mode` scoping that already shows Run only for Racket):

`New Open Save | Undo Redo Cut Copy Paste Find ⟨flexible⟩ B I 🔗 H▾ • 1. ☑ Export▾ Source/Formatted ⟨flexible⟩ ⌘palette` (since 2026-10-20, §2.3.1)

_Changed 2026-10-11 (toolbar-menus audit):_ three groups at most -- file, edit, and the Language's own (Format for
notes, Run for Racket) -- following the HIG's toolbar guidance ("aim for a maximum of three", grouped "by function and
frequency of use"); Undo/Redo, the clipboard and Find were three groups before. The button set is the one
[PRODUCT.md](PRODUCT.md) names and is unchanged; removals (Cut/Copy/Paste as in Pages and Notes, Save under
autosave, the Source toggle) are the owner's call and are listed in the audit, and user customization is E2.M2.

`H▾` opens a `popup-menu%` (Heading 1, 2, 3, Body Text); `Export▾` opens PDF…, Word…, Markdown (copy); the last
button toggles Formatted / Markdown Source (§2.2.1) and swaps its icon and title to name the other view. The menu
bar gains **Format** between Edit and View, generated from `#:menu "Format"`, shown only when the current document
is prose (`#:when`). Buttons dim from `#:when`; hover shows title and shortcut in the status message (as built).

#### 2.3.1 The toolbar follows the document

_New 2026-10-20 (the owner: "make the spacing of the tool bar look like a normal tool bar and make the tool bar items
change dynamically based on the type of file/buffer that has focus")._

**The look** (`ui/toolbar-panel.rkt`), checked against Pages, TextEdit and Word for Mac in offscreen renders: every
button the same size (30 × 28 pt, the icon 16 pt), drawn with AppKit's toolbar bezel, which shows only under the
pointer; a tooltip with the name and shortcut and an accessibility label with the name (VoiceOver); buttons of a group
2 pt apart (AppKit's own layout margins add about 10), groups 14 pt apart, no separators (macOS toolbars dropped
them); the document's own group between two flexible spaces, as Pages centres its Insert group; the Command Palette
an icon at the right end, in proportion with the rest (its title is the tooltip). racket/gui sizes a bitmap button
from its own padding and fixes that as the minimum, so each button is resized natively and the minimum lowered to
match, through racket/gui's private `mred->wx` (the one way to lower a control's fixed minimum). That can break on a
Racket upgrade: the symptom is buttons back at 48 pt apart, or an error loading `ui/toolbar-panel.rkt`. Buttons that
do not fit fold into More (…) (§3).

**The items follow the tab, by the menus' rule** (§2.10.1, the same kinds from `rackmac/document-kind.rkt`, and the
same moments: a tab switch, a view toggle or any command, a tab turning read-only, the start screen, the window coming
back; Copy, Find and Save are re-asked when the keyboard moves between the document and a list). A group that
belongs to another kind is absent (an item's `#:mode`, or `register-toolbar-group-scope!`); a read-only tab drops the
buttons that change the document (`#:edits?`: Undo, Redo, Cut, Paste, the formatting buttons, Accept and Reject);
what could apply but does not right now is dimmed by its command's `#:when`. A person's own buttons (<config>/toolbar.rkt,
Add to Toolbar) follow the same rules: never on the start screen, only in their Language, and off a read-only tab
when the command is an editing button.

| Tab | Buttons |
|---|---|
| Start screen | New Note, Open (the owner's rule; the palette is still ⇧⌘P) |
| Markdown note | file, edit; Bold … Checklist, Export, Formatted/Source; palette |
| Plain text | file, edit; palette |
| Code | file, edit; Run (Racket; not Scribble, which builds through Preview); palette |
| Settings, shortcuts, toolbar files | file, edit; no Run; palette |
| Docling page | file, edit; Bold, Italic, Underline, Link, Paragraph Type, lists, Reading/Structure, Page/JSON; palette |
| Docling JSON (read-only) | New, Open, Save, Copy, Find; Reading/Structure (dimmed), Page/JSON; palette |
| `.docx` | file, edit (typing waits for #448, so Cut and Paste are dimmed); Previous, Next, Accept, Reject, Markup, Show Comments; palette |
| `.docx` that Word has open (read-only) | New, Open, Save, Copy, Find; Previous, Next, Markup, Show Comments; palette |
| Any read-only tab | no Undo, Redo, Cut, Paste or formatting buttons |

`tests/toolbar-kinds-test.rkt` pins each row (items, order, which are lit), as `tests/menu-kinds-test.rkt` does the
menus.

### 2.4 Shortcuts for notes

_Changed 2026-09-25 (new). Every binding must pass `tests/shortcuts-test.rkt` (no Option+letter, no OS-reserved
keys); all are ⌘ combinations with letters, digits or symbols._

| Command | macOS | Precedent |
|---|---|---|
| Bold / Italic | ⌘B / ⌘I | Word, Pages, Outlook, Google Docs |
| Inline Code | ⇧⌘C | Slack, Teams ("code" formatting) |
| Insert Link… | ⌘K | Word, Outlook, Pages, Google Docs |
| Heading 1 / 2 / 3 | ⌥⌘1 / 2 / 3 | Word for Mac (Apply Heading 1–3) |
| Body Text | ⌥⌘0 | completes the Word pattern (Word's own ⇧⌘N is a browser New Window key elsewhere) |
| Bulleted List / Numbered List | ⇧⌘8 / ⇧⌘7 | Google Docs |
| Checklist | ⇧⌘L | Apple Notes |
| Mark Done (toggle checkbox; cycle heading state) | ⇧⌘U | Apple Notes (Mark as Checked) |
| Quote | ⇧⌘9 | next to the list keys; no strong precedent |
| Show Markdown Source / Show Formatted (toggle) | ⌥⌘U | Chrome and Safari View Source; ⌘/ (Typora) is Toggle Comment here, ⌘E (Obsidian) is Word's Center |
| Follow link | ⌘-click | Word (⌘-click to follow), Outlook |
| Show Library | ⌥⌘S | Apple Notes (Show Folders) |
| New Note | ⌘N | Notes, Word, Pages |
| Quick Open (Library) | ⇧⌘O | as built |
| Search Library | ⇧⌘F | Xcode, VS Code (find in project) |
| Today | ⌃⌘T | free; ⇧⌘T is Reopen Closed Tab |
| Collapse / Expand Section (v0.4) | ⌥⌘[ / ⌥⌘] | free in the defaults; ⌥⌘− / ⌥⌘= were rejected because macOS Accessibility Zoom reserves them (with ⌥⌘8) when enabled; Word uses Alt+Shift+−/+ |
| Promote / Demote heading (on a heading line) | ⌘[ / ⌘] | reuse of Outdent/Indent Lines; Word outline uses Shift+Tab/Tab |
| Move Section Up / Down (caret on a heading) | ⌥↑ / ⌥↓ | reuse of Move Line; Word outline Alt+Shift+↑/↓ |
| Paste as Plain Text (v0.4) | ⇧⌥⌘V | Chrome, Word for Mac, Pages |
| Settings… | ⌘, | every macOS app (Customize with Code moves to Tools > Extensions, unbound) |
| Print… (Save as PDF in the dialog) | ⌘P | as built |
| Export as PDF… / Export to Word… / Import Word Document… | menu (File > Export ▸, File > Import…) | Pages: File > Export To |
| Run Selection / Run Document | ⌘↩ / ⇧⌘↩ **in code Languages only** | as built, rescoped |

### 2.5 Outline and Backlinks

_Changed 2026-09-25 (new)._ Both are `list-box%`es in the sidebar's lower half (§2.1), so they are native and
keyboard-reachable. The Outline is rebuilt from the parser's heading spans when a restyle touches a heading, and
its selection follows the caret's section. Backlinks come from the Library index (v0.4): each row is
"Note title — the linking line", double-click opens the note at that line. Empty states: "No headings yet. Start a line
with # to make one." and "Nothing links here yet. Type [[ in another note to link to this one." A **Today** entry at
the top of the sidebar opens the generated Today document (REPLAN `today-view`).

### 2.5.1 Spell check

_Changed 2026-09-26 (new, #351)._ Notes are checked as you type with macOS's own spell checker (`NSSpellChecker`
through `ffi/unsafe/objc`, standard distribution), so the language, learned words and dictionary are the same as in
every other Mac app. Misspellings get a wavy underline in `error`, painted by the editor (never a style, never in the
text or undo). Code spans, fenced code, URLs and link targets, `[[wiki links]]`, `#tags`, front matter and code
Languages are skipped. Right-click a flagged word for suggestions (one undo step), Learn Spelling, Ignore Spelling;
Edit > Spelling holds Check Spelling While Typing (a setting) and Check Document Now.

_Spike findings (arm64):_ `checkSpellingOfString:startingAt:`, `guessesForWordRange:…`, `learnWord:` and per-document
ignore with a spell-document tag all work from Racket; learned words land in the user's dictionary. NSSpellChecker
counts UTF-16 units, so characters above U+FFFF are replaced before checking. Autocorrect-listed words (`teh`) are not
reported. The batch `checkString:` API is avoided (spurious ranges, 10× CPU). Cost on a 283 KB note: whole note
≈1 s wall (≈0.1 s Racket CPU; the work is in the AppleSpell service); one paragraph 0.2–1.6 ms. Keystrokes never call
the checker: an idle timer checks marked paragraphs in ~12 ms slices. Known gaps are tracked in the follow-up issue.

### 2.6 Clipboard with Word

_Changed 2026-09-25 (new; the one part of the design that could not be verified headless)._ `text%` copies plain
text (which is Markdown, so pasting into Word gives readable text). Two things depend on a spike (`clipboard-spike`,
v0.3): whether `clipboard-client%` `add-type` and `get-clipboard-data` on the Cocoa backend can carry
`public.html` / `public.rtf` (or Word's `HTML Format`) beside `TEXT`. If yes: **Paste** from Word converts the HTML
through `pandoc -f html -t gfm --wrap=none` into Markdown, and **Copy as Rich Text** puts pandoc's HTML on the
pasteboard so Word and Outlook receive headings and lists. If no: paste stays plain text (Word always supplies it)
and Copy as Rich Text writes an HTML file and offers Reveal; both are documented in the issue's outcome.

_Spike result (#282, 2026-09-26, macOS, Racket 9.3):_ **not through racket/gui, yes through the Objective-C runtime.**
racket/gui's Cocoa clipboard maps every format name except `"TEXT"` to `org.racket-lang.<name>`
(`mred/private/wx/cocoa/clipboard.rkt`, `map-type`), so `get-clipboard-data "public.html"` always returns `#f` and a
`clipboard-client%` can only offer Racket-private types. Reading `NSPasteboard generalPasteboard`'s
`dataForType:` directly through `ffi/unsafe/objc` (in the standard distribution; gui-lib uses it itself) returns
`public.html` and `public.rtf` byte for byte, with `public.utf8-plain-text` beside them (probe:
`docs/spikes/clipboard-objc.rkt`, removed with racket/gui in #793 and kept in git at 92d3657, run after placing HTML, RTF and text on the pasteboard). Writing is the
mirror image (`clearContents`, `setData:forType:` per type), so Copy as Rich Text can put HTML and plain Markdown
together. Consequences: `paste-from-word` (#307) and `copy-rich` (#308) are built on a small `rackmac/pasteboard.rkt`
(written for macOS so far, a parameter so tests run anywhere; Windows and Linux need their own rich types behind the
same interface, plain text being only the fallback until then); this is the same kind of
narrow FFI as spell check (#351) and bundling fonts (#330). **Verify** with a real Word or Outlook copy (they add
Microsoft-specific types too) in the live check (#283).

### 2.7 Code documents

_Changed 2026-09-25 (revised from "editor" and "gutter")._ A document whose Language descends from `prog-mode`
(Racket, Python, JSON, YAML, shell):

- `mono` font, no wrapping, no centering, `line-highlight` on the current line, syntax coloring
  (Racket through `syntax-color/module-lexer`, Python through a small lexer; v0.5).
- **Gutter** (`ui-gutter`, v0.5): a 48 px `canvas%` left of the editor painting line numbers in `text-2`
  (current line `text`, 2 px `accent` bar), synced through `position-location` and `after-scroll-to`.
- **Run** appears in the toolbar (`#:mode 'racket-mode`, as built) and in Tools; ⌘↩ / ⇧⌘↩ are bound in the code
  Languages' keymaps, not globally. Python gets **Run in Terminal** (opens Terminal.app), never an embedded terminal.
- **Review (read-only)** toggle (v0.5): locks the text, shows a lock badge in the status bar, disables Save; **Add Note
  About This Line** creates or appends to a note with a `file:` link `path#L12` that ⌘-click follows back.
- Status bar shows Ln/Col, encoding, line ending, Language, zoom (all as built); prose hides the first three.
- Toggle Comment, Indent/Outdent Lines, Go to Line stay as built and are `#:when` code. _Since 2026-10-11_ so are
  Duplicate Line, Delete Line, Trim Trailing Whitespace, Swap Words, Swap Lines and Wrap to Width: the Edit menu
  shows them dimmed in a note and lit in a code file (§2.10). Move Line Up/Down stay available in notes, where ⌥↑/⌥↓
  run Move Section on a heading and fall through to them elsewhere (§2.4); Sort Lines and Change Case stay too (Word
  has both).

### 2.8 Start screen

_Changed 2026-09-25 (revised)._ A `vertical-panel%` in the editor slot when nothing is open (and reopenable from
Help): title "Rackmac", subtitle "Notes in plain Markdown files, in folders you choose.", three large `button%`s **New
Note**, **Add Folder…**, **Open…**, a `list-box%` **Recent** (double-click opens), and a text button **Get Started**
that opens the bundled `Getting started.md` (a real note with checkboxes: "Make this line bold", "Add a folder",
"Export this note to Word"). No Scratch Pad on the start screen; Tools > Scratch Pad exists for Racket users. A
setting skips the screen and opens the last note instead.

_As built (2026-09-26, after the first live look):_ one painted `canvas%` (`rackmac/ui/start-screen.rkt`, drawn by a
pure function so tests render it headless), not native controls: racket/gui panels cannot be colored, so the
buttons and list sat on the grey OS panel color with a white `list-box%` and read as a dialog. Now it is on the paper
(`surface`) like a document: title and subtitle centered, the three actions as 1 px `stroke` boxes (rounded at
`radius-md` since 2026-10-10, with rest, hover and pressed states: hover fills `line-highlight` and darkens the
label to `heading`, a held button fills `stroke`), Recent as ruled
rows (name in `text`, folder in `text-2`), and **Get Started** as an underlined `accent` link. Keyboard: New Note
has the focus first; Tab/Shift+Tab and the arrows move through the items and wrap; Return or Space activates; the
focus is a 2 px `accent` outline (or a row's left marker), a change of shape and not only of color; ⌘ shortcuts
work as from a document. **Recent shows here only while the Library sidebar is hidden**: with the sidebar showing,
its Recent section is the one list (two copies side by side read as a mistake); with it hidden, this screen is the
only way back to a recent note without a menu. (The other option, "Recent notes" cards, was not taken: cards are a
layer, and the brand wants lines.) The toolbar shows only New Note, Open and the Command Palette, and the status
bar no document segments, while this screen shows. For the owner: VoiceOver does not see painted items as
buttons (the same E10 accessibility work as the sidebar, #331).

### 2.9 As built or as planned before

_Unchanged._ **Title bar and menus** (native; title carries name and modified dot; items enable from `#:when`).
**Tabs** (`tab-panel%` `'no-border 'flat-portable 'can-reorder 'can-close 'new-button`, right-click menu,
"• " prefix). **Find row** (native, in-layout, between tabs and editor; count doubles as wrap indicator; Advanced
discloses regex and In selection; Esc closes). **Status bar** (one `canvas%`; message segment left; clickable
segments right; hover underline in `accent`; keyboard reachable, the focused segment ringed by the 2 px
`accent` focus ring of §1.4 since 2026-10-10, a 1 px dashed box before). **Command palette** (`dialog%` 640 × 440 over the
top third, Command · Category · Shortcut, recents first, `#:help` footer, empty-state row; the "Emacs:" footer line
leaves the default product). **Dialogs** (native; plain wording, platform button order). **Context menus** (native
`popup-menu%` from the registry). **Notifications** (status message for info; InfoBar row with native icon, one
sentence, Details, one action, dismiss; no floating toasts).

### 2.10 Menus

_New 2026-10-11 (toolbar-menus audit; `tests/menu-snapshot-test.rkt` holds the full golden list)._ The menu bar is
generated from `#:menu` / `#:menu-order` (`frame.rkt`): a new tens digit in the order adds a separator, submenus come
from `register-submenu!`, and every item's label carries its shortcut as text (no native key equivalent, so a key
never fires twice). Three rules, from Apple's menu-bar guidance:

1. **Disable, do not hide; hide only what belongs to another kind of document.** The menus follow the active
   tab (§2.10.1). File, Edit, View, Tools and Help are on the bar for every tab, the start screen included, and an
   item that does not apply there is dimmed, never removed ("Always show the same set of menu items. If a menu bar
   item isn't actionable, disable the action instead of hiding it"). A menu or a group of a menu that belongs to
   one kind of document -- Format (notes and Docling pages), Paragraph (Docling pages), a `.docx`'s Track Changes --
   is hidden in every other kind, and shown, with its items dimmed or lit, in its own. The same predicate dims the
   toolbar button, the context-menu item, ranks the command after the applicable ones in the palette, and since
   #398 makes its key do nothing.
2. **Standard order, standard names.** File: New…, Open…, Open Recent, Import; then Close Tab, Reopen Closed Tab, Save,
   Save As…, Save All, Export…, Reload from Disk (the "Revert To" slot), Print… last; tabs; Settings…; Quit (the last
   two belong in the App menu on macOS -- an owner decision, see the audit). Edit: Undo/Redo; clipboard and Select;
   Find; Spelling; Insert Date; Sort/Wrap/Trim/Swap/Change Case; the code editor's line commands last, dimmed in
   notes. View: Zoom; Show Toolbar, Show Library, Show Markdown Source, Word Wrap (the HIG's own View items, checked
   rather than "Toggle"); Editor Theme, the theme toggle, Full Screen; Activity Log; Command Palette…, Set Language….
   Tools (the app-specific menu, between View and Help as the HIG places it): Run, Scratch Pad, Templates, New Code
   File…, Extensions ▸, Recording, Word Count.
3. **Ellipsis means a dialog follows** (Open…, Save As…, Insert Link…, Settings…); none on items that act at once.

#### 2.10.1 Menus follow the document

_New 2026-10-20 (menus-follow-document)._ **The rule.** Every command that has a menu item has a `#:when`
that says which tabs it applies to, and the menu bar is rebuilt or refreshed whenever the active tab's kind, view or
read-only state changes. Two kinds of thing are absent from the bar, and nothing else is:

- a **top menu** that belongs to a kind of document (Format, Paragraph, an extension's own menu) is on the bar only for
  that kind. Format is registered with `register-menu-scope!` (it stays, dimmed, in a read-only note, because the tab is
  still a note); a menu with no scope, such as Paragraph, is on the bar while any of its items is usable.
- a **group** of an always-present menu that belongs to one kind (the Track Changes group a `.docx` adds to a menu) is
  registered with `register-menu-group-scope!` (frame.rkt): hidden, with its separator, in every other kind. A group is
  the tens digit of `#:menu-order`. Without a scope a group is never hidden: Edit's code-editor lines (80s) are dimmed in
  a note, not removed.

**The kinds** (`rackmac/document-kind.rkt`, one answer for `#:when`, the menu bar and the tests):

| Kind (`active-kind`) | View (`active-view`) | What it is |
|---|---|---|
| `start` | | no document: the start screen, also while "Start Screen" is brought back over open tabs |
| `markdown` | `formatted`, `source` | a Markdown note |
| `text` | | plain text |
| `code` | | Racket, Scribble, Pollen, and every Language under prog-mode |
| `docling` | `reading`, `structure`, `json` | a Docling page; its JSON source is read-only |
| `docx` | | a Word document in its native view (read-only until editing is enabled) |
| `text-first` | | Settings, Keyboard Shortcuts and Toolbar Layout (`settings.rkt`, `shortcuts.rkt`, `toolbar.rkt` in the config folder): edit like code, never run |

Two states sit on top of a kind: **read-only with a reason** (`document-read-only?`: a locked file, a `.docx`, a Docling
JSON view) and **a list that has the keyboard** (the Library's lists, the Outline, a panel: `projection-in-focus` in
commands.rkt, which turns Copy, Select All and Find to the list and turns Save and Replace off). The predicates:
`document-open?`, `editable-document?`, `text-document?` (a text% behind the tab, so not a `.docx`),
`editable-text-document?`, `line-tools-document?` (editable text, not a Docling page), `editable-code?`, `code-language?`,
`markdown-note?`, `docling-page?`, `docx-document?`, `text-first-file?`.

**The audit.** Every command in File, Edit, View, Tools and Help. "Doc" = every kind but the start screen; "text" = every
kind with a text behind the tab (all but start and `.docx`); "editable" = a document with no read-only reason (so not
the Docling JSON view, a `.docx` or a read-only file); "line tools" = editable text that is not a Docling page.

| Menu | Command | Lit in |
|---|---|---|
| File | New Note, Open…, Quick Open…, Add Folder…, Settings…, Quit | every kind, the start screen included |
| File | Import Word Document… | every kind, with pandoc installed |
| File | Remove Folder… | every kind, once the Library has a folder |
| File | Close Tab, Save As…, Print… | Doc |
| File | Save | Doc, when there is something to save (modified, or never saved); not while a list has the keyboard |
| File | Save All | any tab has unsaved changes |
| File | Export as PDF… | text |
| File | Export to Word… | text, with pandoc installed |
| File | Reload from Disk | Doc, once the file is on disk |
| File | Reopen Closed Tab | a tab was closed this session |
| File | Next Tab, Previous Tab | two or more tabs |
| (keys, palette) | Go to Tab 1-9 | any tab is open, also from the start screen brought back over tabs: the keyboard's way back |
| Edit | Spelling ▸ Check Document Now | prose, short enough to check |
| Edit | Undo, Redo | editable, and something to undo or redo |
| Edit | Cut | editable, with a selection |
| Edit | Copy | Doc, with a selection (a `.docx` always); a list that has the keyboard, with its rows |
| Edit | Paste | editable |
| Edit | Select All, Find…, Find Next, Find Previous | Doc, or a list that has the keyboard |
| Edit | Find and Replace… | editable; not while a list has the keyboard |
| Edit | Select Line | text |
| Edit | Go to Line… | code, text-first |
| Edit | Insert Date, Insert Date and Time, Sort Lines, Change Case | line tools |
| Edit | New Comment… | a selection in a document that takes comments |
| Edit | Wrap to Width, Trim Trailing Whitespace, Swap Words, Swap Lines | editable code, text-first |
| Edit | Toggle Comment, Duplicate Line, Delete Line, Move Line Up/Down, Indent/Outdent Lines | editable code, text-first |
| Format | everything (Bold … Sort Table by Column) | an editable Markdown note, Formatted or Source (table items: with the caret in a table); an editable Docling page for the inline formats. The menu itself: notes and Docling pages |
| Paragraph | everything | Docling page (Reading or Structure); the Docling work owns each item's condition |
| View | Show Toolbar, Show Library, Toggle Full Screen, Show Activity Log, Command Palette… | every kind |
| View | Zoom In/Out, Actual Size, Word Wrap, Set Language… | text |
| View | Show Markdown Source | Markdown note |
| View | Show Comments | Doc (and always to close it again) |
| View | Show Structure | Docling page |
| Tools | Scratch Pad, Edit Templates, New Code File…, Extensions ▸ | every kind |
| Tools | Run Selection, Run Document | code that runs in the app (not Scribble, which has its own Preview; not text-first) |
| Tools | Word Count | Doc |
| Tools | Start Recording, Stop Recording | not recording, recording |
| Help | What Does This Key Do?, Keyboard Shortcuts, Explain a Command…, Shortcuts as Text, Get Pollen, About Rackmac | every kind |
| Help | Start Screen | not while the start screen is up |

`tests/menu-kinds-test.rkt` is this table as data: for each of eleven tabs (start screen, note, note in Source, text, code,
Scribble, Docling page, Docling JSON, `.docx`, a text-first file, a read-only file) it opens every top menu the way the GUI
does and asks every item, and a completeness test fails for a File/Edit/View/Tools/Help command that is in neither the table
nor the always-lit or environment lists. Goldens there pin the titles on the bar and the dimmed items per kind.

**Keys.** A key bound to a command whose `#:when` fails does nothing (input.rkt, #398): it does not run the command, and on
macOS a ⌘-key is still swallowed so no stray character is typed. Typing keys with no ⌘ pass through to the text, which is
the platform's behaviour.

**When the bar is refreshed.** Which items are lit is asked each time a menu opens (`demand-callback`), so it can never be
stale. What can go stale is the bar's *shape*, and frame.rkt rebuilds it on: a tab switch or the last tab closing
(`current-buffer-changed`, `buffers-changed`), the start screen coming or going (`recompute-start-screen!`,
`show-start-screen!`), a Language change (`mode-changed`), Formatted/Source (`markdown-view-changed`), a tab turning
read-only or editable (`read-only-changed`), the window coming back to the front (`window-activated`), and after any command,
which catches the toggles that only run a command (Show JSON, Show Structure). The last four only rebuild when the shape
(`menu-shape`) changed. A list taking or losing the keyboard changes no shape, so it needs no hook; the toolbar is refreshed
on the same hooks.

Not yet: a Window menu (HIG: "Provide a Window menu even if your app has only one window"; #67), Enter/Exit Full
Screen as a changing title, Settings…/About in the macOS App menu (`application-preferences-handler` /
`application-about-handler` are available in racket/gui; needs the live check).

## 3. Modern UX practices, applied

_Unchanged, with two rows added at the end._

| Practice | Rackmac |
|---|---|
| **Discoverability three ways** | every command: menu path, toolbar or palette, shortcut shown in all three (existing metadata); shortcut cheat sheet (RM-039); one-time "Tip: ⌘S" in the status message after a menu or palette run (RM-041); which-key popup for chords (RM-040) only with the v0.8 preset, since the default has no chords |
| **Progressive disclosure** | Find shows two options, Advanced holds regex and scope; toolbar overflow when narrow; settings dialog with search and "Edit as code"; Activity has Details, not a backtrace |
| **Non-modal feedback** | status message for info, InfoBar for actionable warnings and errors; file-changed banner (RM-080) is an InfoBar; no modal error dialogs anywhere; the only modals are Save/Open/Confirm |
| **Empty states** | start screen; palette no-results with a next step; Activity "Nothing yet. Errors and messages appear here."; Recent "Files you open appear here."; Library "No folders yet…"; Outline "No headings yet…"; Backlinks "Nothing links here yet…" |
| **Select, then act** | selection-first commands, `#:when` disables Cut/Copy without a selection so the toolbar teaches the rule; Bold/Italic act on the selection or the word at the caret |
| **Safe by default** | autosave and Restore (E3) surfaced in an InfoBar on next launch; destructive confirmations name the file and offer Cancel; the recovery store never lives inside a synced folder |
| **Keyboard and accessibility** | native controls give focus rings, Tab order and VoiceOver/Narrator; the two painted pieces (status bar, gutter) are focusable, arrow-navigable and announce via the status message; 4.5:1 text contrast enforced by test; `ui-scale`; no color-only state |
| **Platform manners** | dialog button order, modifier glyphs, close-box side and Ctrl-click follow the OS (§4) |
| **The file is the truth** | what is on disk is plain Markdown a colleague can open anywhere; every decoration is a style or a snip whose text is the source, and a round-trip test proves it |
| **Office muscle memory** | ⌘B, ⌘I, ⌘K, ⌥⌘1–3, ⇧⌘L, ⌘-click follow, ⌘, Settings; nothing to unlearn from Word, Pages, Notes or Chrome |

## 4. Per-platform differences

_Unchanged. macOS is the release target; the Windows column records intent and keeps code paths compiling._

| Aspect | Windows | macOS | GNOME note (informative) |
|---|---|---|---|
| Title bar, menu bar | native in-window (light; Win32 controls do not follow dark mode) | native; menu in the system bar | header bar; not adopted |
| Tab strip | `flat-portable` (forced anyway with `can-close`) | `flat-portable` set explicitly; same strip and "+" as Windows | libadwaita tab bar looks the same |
| Chrome font | Segoe UI (auto) | SF Pro (auto) | Cantarell |
| Editor font | Cascadia Mono → Consolas 12; prose Segoe UI 11 pt | SF Mono → Menlo 14; prose system 15 | Source Code Pro → DejaVu Sans Mono |
| Accent / selection | `get-highlight-background-color` (follows Windows accent) | same (follows macOS accent) | same |
| Dark mode detection | registry `Personalize\AppsUseLightTheme` (0 = dark), polled on `on-activate`; today's panel-luminance heuristic cannot work there | `AppleInterfaceStyle` (existing), polled on `on-activate` | `color-scheme` |
| Dark-mode result | editor, gutter, status bar dark; native chrome stays light until `racket/gui`'s Win32 backend supports it | everything dark | — |
| Modifier glyphs | `Ctrl+Shift+P` | `⇧⌘P` | `Ctrl+Shift+P` |
| Menu shortcut hints | `\t` column | spaces (Cocoa ignores `\t`; existing) | — |
| Dialog button order | default first (`Save` `Don't Save` `Cancel`) | `Don't Save` … `Cancel` `Save` | like macOS |
| Context menu | right-click, Shift+F10, Menu key | right-click and Ctrl-click | right-click |
| Undo / redo, find next | Ctrl+Z / Ctrl+Y, F3 | ⌘Z / ⇧⌘Z, ⌘G | as Windows |
| Zoom gesture | Ctrl+wheel | pinch, ⌘+wheel | Ctrl+wheel |
| Status bar height | 24 | 22 | 24 |
| Synced folders | `%USERPROFILE%\OneDrive - <Org>` | `~/Library/CloudStorage/OneDrive-<Org>`, `OneDrive-SharedLibraries-<Org>`, `~/Library/Mobile Documents/com~apple~CloudDocs` | — |

## 5. Implementation strategy in Racket

### 5.1 Scope note on racket-skia

_Changed 2026-12-13:_ the owner decided to move to custom controls drawn by Rackmac with `racket/draw` instead of native
controls, and that the accessibility native controls give is not worth keeping them for (`docs/TEXT-ENGINE-DESIGN.md` §6).
It covers the chrome too ("Chrome too"): toolbar, tabs, sidebar, find row, status bar, banners and Rackmac's own
dialogs; not the macOS menu bar or the system's Open and Save panels. The chrome moves after the renderer spike passes ("After the spike"; that document's §8, "The chrome"). Skia was considered and set aside; it may come later behind Rackmac's drawing
layer if `racket/draw` proves too slow. The scope rule at the top of this page ("no custom widget toolkit") is
superseded to that extent. The note below is from 2026-09-25 and has not been re-checked.

_Unchanged (2026-09-25)._ Out of scope for this plan. `skia-natipkgs/` holds macOS-arm64 and iOS binaries only, its
`gui/COVERAGE.md` lists `editor-canvas%` as missing (Rackmac's editor is `text%`), and its own `REVIEW.md` asks for a
re-architecture. The one thing borrowed is a habit: its headless PNG tour is the model for our golden tests (§5.4).

### 5.2 Modules

_Changed 2026-09-25: notes modules added; the built ones are marked._

```
rackmac/ui/tokens.rkt       built   roles, light/dark, accent from the OS; contrast test
rackmac/ui/icons.rkt        built   (icon-bitmap name size color scale) -> bitmap%; letter-tile fallback
rackmac/ui/layout.rkt       built   metric constants; gains prose-measure-inches, sidebar-width
rackmac/ui/toolbar-panel.rkt built  button% row from the toolbar registry; #:mode groups
rackmac/ui/status-bar.rkt   built   canvas%: pure layout/render; hit-test; keyboard
rackmac/ui/find-bar.rkt     built   find/replace rows
rackmac/ui/palette.rkt      built   picker restyle; loses the Emacs footer line by default
rackmac/ui/context-menu.rkt built   popup-menu% from the registry
rackmac/ui/appearance.rkt   v0.3    dark-mode re-check on activate (macOS part of #254)
rackmac/ui/sidebar.rkt      v0.3    the Library panel: sections, hierarchical-list% tree, list-box%es, filter
rackmac/ui/start-view.rkt   v0.3    start screen panel
rackmac/ui/settings-dialog.rkt v0.3 rows generated from define-setting
rackmac/ui/infobar.rkt      v0.4    message queue row
rackmac/ui/gutter.rkt       v0.5    line numbers for code Languages
rackmac/ui/splitter.rkt     v0.6    sash between panes
rackmac/markdown/parser.rkt v0.3    pure scanner: blocks and inline spans with positions
rackmac/markdown/render.rkt v0.3    spans -> styles, paragraph margins, clickbacks; region restyle
rackmac/markdown/snips.rkt  v0.4    checkbox, rule, fold, image-preview snip classes (get-text = source)
rackmac/markdown/edit.rkt   v0.3    formatting commands, list continuation, structure editing
rackmac/library/folders.rkt v0.3    library-folders setting, scan, candidates (CloudStorage, iCloud)
rackmac/library/recents.rkt v0.3    recents.rktd via put-preferences (filename argument)
rackmac/library/watch.rkt   v0.4    filesystem-change-evt threads
rackmac/library/index.rkt   v0.4    SQLite (db) index: titles, headings, tags, links, tasks, dates; FTS5
rackmac/office/pandoc.rkt   v0.3    locate and run pandoc; docx import/export; html <-> gfm for the clipboard
rackmac/office/pdf.rkt      v0.3    print-to-dc on pdf-dc%; page setup
rackmac/settings.rkt        v0.3    define-setting, contracts, scope resolution, settings.rktd
```

`rackmac/ui/*` stays private at API version 1. The registries (`add-toolbar-item!`, `add-context-item!`,
`add-status-segment!`) and, from v0.3, `define-setting`/`setting-ref` are exported from `rackmac/api`; the Markdown
parser's span structs are exported so extensions can build on them.

### 5.3 Techniques: what `text%` can do for a notes app, and where it stops

_Changed 2026-09-25 (new). The API facts below come from the `racket/gui` and `racket/draw` references; items
marked **verify** could not be run in this session and are the first things the maintainer's live session checks._

**Capabilities we build on**

1. **Style runs.** `change-style delta start end` with a `style-delta%`: face or family (`set-delta-face`,
   `set-family 'system|'modern|'roman`), size (`set-size-add`, `set-size-mult`), weight and slant
   (`set-weight-on 'bold`, `set-style-on 'italic`), underline (`set-underlined-on`), foreground and background
   (`set-delta-foreground`, `set-delta-background`). Applied inside `begin-edit-sequence #f #f` with
   `set-modified` restored afterwards, exactly as `highlight.rkt`'s `with-styling` does, so styling is never an
   edit and never enters undo.
2. **Named, derived styles.** The shared `style-list%` already has "Standard". Notes add "Heading 1..6", "Markup",
   "Code", "Quote", "Link", "Done" as named styles created with `find-or-create-style` from Standard plus a
   delta, so a zoom change on Standard restyles everything at once (this is how zoom already works).
3. **Paragraph layout.** `set-paragraph-margins para first-left left right` (hanging indents for list items,
   indented quotes, and the page-like centering by giving every paragraph equal left and right margins) and
   `set-paragraph-alignment`. `set-line-spacing` for the whole editor. `set-max-width` and `auto-wrap` for the
   measure. Margins are per paragraph and are re-applied by the region restyle whenever an edit splits or joins
   paragraphs.
4. **Clickable spans.** `set-clickback start end proc [hilite-delta call-on-down?]` and `remove-clickbacks`.
   A clickback fires on a plain click; `buffer%`'s existing `on-event` override checks the ⌘ modifier
   (`get-meta-down` on macOS) first and lets a plain click place the caret.
5. **Snips.** Content is a sequence of snips; a `snip%` subclass overrides `get-extent`, `draw`, `on-event`,
   `get-text`, `copy`. `text%` merges only adjacent snips of the same class, so our classes stay intact. The
   rule for every decoration snip: **its `get-text` returns the source markup it replaces** (`[ ]`, `[x]`, `---`,
   the folded lines), so `get-text` on the whole document still yields the file. Inserting and removing them
   happens outside undo like styles; the user's own edits around them undo normally. Copy/Cut inside Rackmac
   converts them to their text (our `copy` command is ours to define) so nothing depends on a registered
   `snip-class%` for the clipboard.
6. **Printing and PDF.** `print` opens the native dialog (macOS offers Save as PDF); `print-to-dc` renders the
   editor into any `dc<%>`, and `racket/draw`'s `pdf-dc%` writes a PDF without pandoc or LaTeX. Page size comes from
   the `pdf-dc%`; margins via the `ps-setup%` (**verify** margin handling and page breaks across a styled note).
7. **Word count, find, undo, zoom** keep working because the document text is unchanged by rendering.
8. **The tree widget.** `mrlib/hierlist`'s `hierarchical-list%` is in the standard distribution: collapsible items,
   keyboard navigation, custom item snips for icons; no new dependency. _As built:_ replaced by a painted
   `canvas%` list (§2.1), since hierlist's selection and arrows are fixed to the OS's blue.

**Limits, and what the design does about each**

| Limit | Consequence | Design response |
|---|---|---|
| No invisible or zero-size text style | markup cannot be hidden by styling; `set-size-add`'s floor is 1 pt and still occupies width | v0.3 de-emphasized markup (`text-2`, 0.8×). The engine has a zero-width text style, and Formatted hides all markup (below) |
| No strikethrough in `style-delta%` or `font%` | done/cancelled tasks cannot be struck by a style | done tasks go `text-2`; cancelled ones are drawn through by the checkbox snip's paragraph decoration (or shown as `text-disabled`) |
| No per-paragraph spacing before/after | headings cannot get "space above" | larger size and bold carry the hierarchy; a setting adds a blank line on Enter after a heading |
| One caret per `text%` | two panes on one note share the cursor (#243) | panes (v0.6) save and restore the selection per pane |
| `editor-canvas%` children cannot overlap; no popovers | no floating link preview or inline date picker | hover text in the status message; Heading▾ and Export▾ are `popup-menu%`s; the date picker is a small `dialog%` |
| Whole-buffer restyle after each edit (as built, 120 ms timer; #244) | flicker and slowness on long notes; find highlights wiped | `md-restyle-region` (v0.3 prerequisite): restyle the edited paragraphs plus the enclosing block; other style sources survive |
| `image-snip%` `get-text` is a placeholder, not the source | saving a note with previews would corrupt it | `document-text` (v0.4) walks snips; every save/export/search path uses it; round-trip test |
| Images are drawn at bitmap size | huge photos blow the measure | scale into a bitmap at the measure width before making the snip |
| No table layout | pipe tables cannot be grid-edited | mono block with Tab alignment (v0.5); pandoc handles export |
| `find-string` and snips | search may or may not see snip text | **verify**; searching uses `document-text` offsets if not |
| Rich clipboard types on Cocoa unconfirmed | paste from Word may be plain text only | `clipboard-spike` (v0.3) decides; plain text is the documented floor |
| VoiceOver with `text%` and custom snips unknown | checkboxes may be silent to a screen reader | RM-148 investigation; the ⇧⌘U command always works without the mouse |

**Snip positions, concretely.** Every decoration snip keeps the **character count of the source it replaces**
(`set-count`: 3 for `[ ]`, 2 for `**`, the line count for a fold), so a `text%` position is always a source offset and
the parser, find row, Go to Line, clickbacks and the index never need an offset map. The cost is that a snip spans
several positions while drawing as one object; `buffer%` therefore treats a snip as **atomic**: Left/Right and
Shift-selection step over the whole snip (an override of the caret motion in `on-local-char`/`move-position`), a
click lands before or after it, and Backspace or Delete at its edge removes the whole snip, which removes the
whole marker from the file. Partial deletion inside a snip would call `snip%`'s `split`, so the atomic caret is
what keeps that path unreachable; a test asserts it. This policy is trialled first on checkboxes (v0.4
`task-checkbox`) and only then extended to hidden markup (`md-hide-markup`) and folds (`outline-fold`).

**Risks of the formatted view, and the test that covers each.** (a) *Undo:* styles and snip swaps run with
`undoable?` off, user edits stay undoable; a test performs edit → render → undo → `document-text` and expects the
pre-edit source. (b) *Copy/paste of rendered text:* `copy` reads `document-text`, so the clipboard always holds
source; a test copies across a checkbox and a bold run. (c) *Caret over hidden characters:* atomic snips as above; a
test walks a line with hidden markers key by key and checks positions. (d) *Large documents:* region restyle keeps
typing under 10 ms in a 5,000-line note; above the 500k-character guard the document opens in Source; a timing test
runs headless. (e) *Position drift:* count-preserving snips; a round-trip test over the corpus compares every
parser span with the styled range.

**Region restyle, concretely.** `after-insert`/`after-delete` record the touched paragraph range; the timer
callback asks the parser for the enclosing block range (a fenced block or list can span many paragraphs), clears
styles to "Standard" in that range only, re-applies spans, paragraph margins and clickbacks there, and leaves the
rest alone. Full restyles happen on open, on Language change and on zoom. Find highlights are applied by the find
row after the restyle (hook order), so they persist.

#### Hidden markup in Formatted (engine, 2026-12-18)

The text on disk stays plain Markdown; Formatted hides every delimiter and prefix, always (not only on inactive
lines: a word processor never shows them). Source (⌥⌘U) shows everything.

**What is hidden, what is drawn.** Emphasis, strong, strikethrough and code-span delimiters; ATX `#`s and a closing
sequence; a setext heading's underline row; a link's `[`, `](url)` and a reference's `][ref]` (the text shows in
`accent`, underlined; hover, ⌘-click and ⌘K as §2.2.1); autolink `<>`; a wiki link's `[[`, `]]` and `Target|`;
escapes' `\`; HTML comments; reference definitions. A quote's `>` becomes an indent and a 2 px left rule per level;
a bullet becomes •, ◦, ▪ by level in the margin, an ordered marker its number as written; a task marker stays a
checkbox; fence lines are hidden and the block drawn as a code box (indented code too); `---` a 1 px line. Front
matter folds as before. Tables are left as they were (mono, every pipe shown): a grid needs a layout the engine
does not have yet. Mechanism: `hidden-style` (`view-kinds.rkt`), a text style of zero width carried by the
incremental style runs (`md-engine-styles.rkt` `hidden-spans`); margin drawings are `line-layout/painted`.

**Editing rules** (`caret-stops.rkt`, `md-engine-edit.rkt`, the view's planner hook):

- **The caret** never stops strictly inside hidden markup: arrows, ⌥-arrows, Home/End, Up/Down, clicks and drags.
  Arriving at hidden text it stops before it, except at a line's start, where it stops after the line's whole
  prefix (`## `, `> - `, a task's checkbox and its space): text typed there joins the block. Skip lines (a fence,
  a setext underline, a rule, a comment block, a reference definition) are passed over whole.
- **Typing at a boundary** goes inside the span the caret is in by the rule above: at the end of a bold word,
  before its `**`, so typing continues bold; a space typed at a styled word's edge goes outside the delimiters
  (so the next word is plain). Typing `**` literally becomes formatting once it is closed, as in Source.
- **Backspace and Delete** delete one visible character, never part of a delimiter; a span whose last visible
  character goes is removed whole, delimiters included. An escaped character goes with its hidden `\`.
  Command-Backspace deletes to the line's text start and keeps its prefix (`## `, `- `). Backspace just after a line's prefix removes its
  innermost piece (`> - [ ] task` → `> - task` → `> task` → `task`); a rule goes whole; next to a fence or a
  setext underline the caret moves without deleting. A deleted line break takes the next line's prefix.
- **A selection** deleted, cut or typed over takes only what shows. When typed over, the span the new text goes
  into keeps its markup (typing over a bold word types bold); other spans the selection empties go whole, and
  replacing with nothing keeps none. The result is always valid Markdown.
- **A space at a span's edge moves outside its markers** (_2026-12-18_). Bold, italic or strikethrough text
  cannot begin or end with a space (`** word**` would show its stars), so a space that a deletion leaves at a
  span's edge moves just outside it (` **word**`). What shows does not change, and the caret stays on the same
  side of the space. The same holds for a space or line break typed or pasted at a span's edge, and a paragraph
  break pasted inside a span splits it in two (`**bQ**`, blank line, `**Rd**`).
- **Two spans of a kind that meet become one** (_2026-12-18_): deleting the space in `**a** **b**` gives one bold
  word `**ab**`, never `**a****b**`, whose stars would show.
- **A line's start never turns into a block it was not** (_2026-12-18_): deleting "Revenue " from
  "Revenue - 2026" does not make a bullet, nor `x 1. y` less `x ` a numbered item; what would begin one is
  escaped as pasted text is, and an indent of four columns left at a line's start becomes no-break spaces.
- **A code block partly selected keeps its fences** (_2026-12-18_), and the line breaks around them: deleting from
  a paragraph into a code block deletes the code selected, not the opening fence (without it the rest of the note
  would be code). Selecting the whole block deletes it.
- **Joining lines** also drops what is hidden at the first line's end: a heading's closing `##`, a hard break's
  spaces or `\`. A hard break left with no text after it goes too.
- **Option-Delete and Option-Backspace** delete by the words that show, passing over hidden markup: next to a link
  they delete the next word, never part of `](address)`.
- **A `_` span touching a letter becomes `*`** (_2026-12-18_). Underscores cannot mark emphasis next to a letter
  or digit (`_c_e` shows its underscores), so when an edit leaves a `_` span touching one, its markers become `*`,
  which can. What shows does not change.
- **Enter**: at the end of a list item a new item; on an empty item the list ends; in a quote the new line stays in
  the quote and Enter on an empty quote line ends it; at a heading's text start an empty paragraph goes above, in
  its middle the heading splits in two, at its end a plain paragraph follows.
- **Format commands** (⌘B, ⌘I, headings, lists) work as before. **⌘K** asks for the address: on a link it changes
  it (empty removes the link, keeping the text); with a selection it wraps it; at a caret the address is the text.
- **Undo** is one step per action (a planned deletion or insertion is one transaction).
- **Find** matches what shows (`bold text` across `**bold** text`; a hidden URL is not searched); **Replace** goes
  through the same planner as typing over a selection, so the markup stays valid; Replace All is one undo step.
- **Copy** gives the clipboard what shows and keeps the Markdown for Paste into a note (§2.2.1). The kept Markdown
  is balanced: spans the selection cuts are closed again, and a code fence it cuts is opened or closed again. It is
  used only while the clipboard still holds that copy: once anything else is copied, even the same words from
  another app, Paste is plain. Rackmac's own Markdown pasted into a span of its kind merges with it (bold into bold).
  Pasted inside a line, its first line joins the line, so a heading's `# ` or a quote's `> ` it carries goes (as
  Word's first pasted paragraph takes the paragraph it lands in), and a code block it begins or ends with goes on
  lines of its own.
- **Paste from another app appears exactly as pasted** (the owner's decision, 2026-12-18, as Word keeps pasted
  text as text): characters that would turn into formatting are escaped (`*`, `_`, a backtick, `~`, `[`, `]`, `<`,
  `|`, `\`, an entity's `&`, and `#` anywhere, so a pasted `#tag` is not a tag; at a line's start, or after only
  spaces, a quote's `>`, a bullet's `-` or `+`, a heading's `#`, a numbered item's `.`, a rule, an underline, a
  fence). Into a code block or code span, and in Source, the text goes in as it is. Decided with it (the owner,
  2026-12-18): an indent of four columns or a tab (which would make a code block) arrives as no-break spaces;
  dates and web addresses are still recognized, so a web address is pasted as it is (`https://x.y/a_b#sec`,
  never `a\_b`); `#` is escaped anywhere; and a copy from a Markdown note's Source view counts as Rackmac's own
  Markdown.
- **Spelling** sets aside words that start in hidden markup.

### 5.4 Headless testing

_Unchanged, plus notes tests._

- Native surfaces: as `picker-test.rkt` and `startup-test.rkt` do, build the frame unshown, drive controls with
  `set-value`/`command` and synthetic `key-event%`/`mouse-event%`, assert through hooks (`before-command`) and
  control state (`is-enabled?` after a selection change tests `#:when`). The sidebar tree and lists are driven the
  same way.
- Painted surfaces: `render` to a `bitmap-dc%` on a `make-bitmap` (verified: a 2× bitmap with the system font
  renders and pixels read back with no window); assert segment rects and pixel colors at segment centers
  (hover underline present, contrast of `text-2` on `status-bg`).
- Notes: a corpus of Markdown files; for each, parse → style → `document-text` equals the file byte for byte;
  golden bitmaps of a sample note at 1× and 2×, light and dark; a PDF written headless has the expected page count;
  pandoc tests skip cleanly when pandoc is absent.
- Goldens: a scripted tour writes PNGs of the status bar and gutter at 1× and 2×, light and dark; compared with a
  small tolerance per platform in CI (RM-017). Whole-window screenshots stay manual (RM-068 → #12).
- Contrast test over every token column, as §1.2 states.

## 6. Build plan

_Changed 2026-09-25._ The phased plan, issue keys, sizes and acceptance criteria now live in [REPLAN.md](REPLAN.md).
The E2.M0 UI foundation from the first version of this document (tokens, layout, tabs, icons, appearance, harness)
is built except #254 (appearance re-check) and #255 (harness), which REPLAN places in v0.3 and v0.4.

## 7. Wireframes

### 7.1 Notes window, macOS (light): Library, a rendered note, outline and backlinks

_Changed 2026-09-25._

```
┌────────────────────────────────────────────────────────────────────────────────────────────────┐
│ ● ● ●                          • Weekly notes.md — Rackmac                                     │  native title; menus in the system bar
├────────────────────────────────────────────────────────────────────────────────────────────────┤
│ [＋] [▭] [💾]  [↶] [↷]  [✂] [⧉] [📋]  [🔍]  [B] [I] [🔗]  [H▾] [•] [1.] [☑]  [⇪▾] [</>]  [🔍 Search commands…] │  Format group: prose only; </> = Show Markdown Source
├──────────────────────┬─────────────────────────────────────────────────────────────────────────┤
│ [ filter…          ] │ • Weekly notes.md ✕ │ Acme SPA — turn 4.md ✕ │ +                         │  tab-panel% flat-portable
│ RECENT               ├─────────────────────────────────────────────────────────────────────────┤
│  Weekly notes        │                                                                         │
│  Acme SPA — turn 4   │            # Weekly notes                          ← H1: heading color,  │  markup "#" small, text-2
│  Call with J. Roe    │                                                    1.6×, bold            │
│ FOLDERS              │            Monday                                                       │  prose 15 pt, centered 6.5 in
│  ▾ Notes             │                                                                         │
│    ▾ Matters         │            - ☑ Call the vendor about the **renewal**   ← checkbox snip, │  bold run; markers small
│       Acme SPA       │            - ☐ Draft the summary · due 2026-09-30      ← date in accent │  hanging indent
│       Roe v. Doe     │            - ☐ Send [[Acme SPA — turn 4]] to counsel   ← link: accent,  │  ⌘-click follows
│    Weekly notes      │                                                        underlined       │
│  ▸ OneDrive - Firm ☁ │            > Counsel asked for the redline by Friday.  ← quote: indent, │  text-2
│ TAGS                 │                                                                         │
│  #acme 12  #todo 4   │            ## Next week|                                                │  caret line; no line highlight in prose
│ OUTLINE              │                                                                         │
│  Weekly notes        │                                                                         │
│    Monday            │                                                                         │
│  ▸ Next week         │                                                                         │
│ BACKLINKS            │                                                                         │
│  Acme SPA — turn 4   │                                                                         │
│   "…see Weekly notes"│                                                                         │
├──────────────────────┴─────────────────────────────────────────────────────────────────────────┤
│ Saved Weekly notes.md                                  212 words   Formatted   Markdown   100%  │  prose: no Ln/Col, encoding, EOL; view segment clickable
└────────────────────────────────────────────────────────────────────────────────────────────────┘
```

### 7.2 Code window, macOS (dark): a Python script under review, with gutter

_Changed 2026-09-25._

```
┌────────────────────────────────────────────────────────────────────────────────────────────────┐
│ ● ● ●                          rename_exhibits.py — Rackmac                                    │
├────────────────────────────────────────────────────────────────────────────────────────────────┤
│ [＋] [▭] [💾]  [↶] [↷]  [✂] [⧉] [📋]  [🔍]  [🔒 Reviewing]  [▷ Run in Terminal]   [🔍 Search commands…] │  no Format group; code items
├──────────────────────┬─────────────────────────────────────────────────────────────────────────┤
│ [ filter…          ] │ Weekly notes.md ✕ │ rename_exhibits.py ✕ │ +                            │
│ RECENT               ├──────┬──────────────────────────────────────────────────────────────────┤
│  rename_exhibits.py  │  10  │ import pathlib                                                   │  mono 14, unwrapped
│  Weekly notes        │  11  │                                                                  │  gutter: text-2, current line text
│ FOLDERS              │▌ 12  │ for p in pathlib.Path("Exhibits").glob("*.pdf"):|                │  ▌ accent bar; line-highlight on
│  ▾ Scripts           │  13  │     new = p.with_name(p.stem.upper() + p.suffix)                 │  keywords, strings colored
│    rename_exhibits   │  14  │     p.rename(new)   # TODO: dry run first                        │  comment italic
│  ▾ Notes             │  15  │                                                                  │
│ OUTLINE              │      │                                                                  │
│  (no headings)       │      │                                                                  │
├──────────────────────┴──────┴──────────────────────────────────────────────────────────────────┤
│ Read-only while reviewing · Add Note About This Line          Ln 12, Col 49   UTF-8   LF   Python   100% │
└────────────────────────────────────────────────────────────────────────────────────────────────┘
```

### 7.3 Start screen (nothing open)

_Changed 2026-09-26 (painted on paper; short toolbar; no status segments)._

```
┌────────────────────────────────────────────────────────────────────────────────────────────────┐
│ ● ● ●                                Rackmac                                                   │
├────────────────────────────────────────────────────────────────────────────────────────────────┤
│ [＋] [▭]                                                                       [🔍 Search commands…] │
├──────────────────────┬─────────────────────────────────────────────────────────────────────────┤
│ [ filter…          ] │                                                                         │  paper (surface), painted
│ Recent               │                         Rackmac                                         │  title 22 bold
│  Weekly notes        │          Notes in plain Markdown files, in folders you choose.         │  subtitle, text-2
│  Acme SPA — turn 4   │                                                                         │
│ Folders              │        ┌──────────────┐  ┌──────────────┐  ┌──────────────┐             │  three 1 px stroke boxes
│  ▾ Notes             │        │   New Note   │  │ Add Folder…  │  │    Open…     │             │
│  ▸ OneDrive - Firm ☁ │        └──────────────┘  └──────────────┘  └──────────────┘             │
│                      │                                                                         │
│                      │                Get Started  ·  a short note that shows what Rackmac does │  accent link
│                      │                                                                         │
├──────────────────────┴─────────────────────────────────────────────────────────────────────────┤
│                                                                                                 │  no segments
└────────────────────────────────────────────────────────────────────────────────────────────────┘
   With the sidebar hidden, a ruled Recent list (name, folder) sits between the boxes and Get Started;
   empty, it says "Notes you open appear here."
   Empty Library: the sidebar shows "No folders yet. Add the folder where you keep your notes (OneDrive and
   SharePoint folders work)." with an Add Folder… button; the Recent list says "Notes you open appear here."
```

### 7.4 Command palette (dialog%, 640 × 440, over the top third of the window)

_Unchanged, except the footer no longer shows an Emacs name by default._

```
          ┌──────────────────────────────────────────────────────────────────┐
          │ [ bol|                                                         ] │  text-field%
          ├──────────────────────────────────────────────────────────────────┤
          │ Command                          Category          Shortcut      │  list-box% with columns
          │ ▶ Bold                           Format            ⌘B            │  selected row = OS highlight
          │   Body Text                      Format            ⌥⌘0           │
          │   Bulleted List                  Format            ⇧⌘8           │
          │   Backlinks                      View                            │
          │                                                                  │
          ├──────────────────────────────────────────────────────────────────┤
          │ Make the selection bold.                        ↑↓ move · ⏎ run · esc close │  message% footer (#:help)
          └──────────────────────────────────────────────────────────────────┘
   Empty state row: "No commands match 'xyz'. Check the spelling or open Help > Keyboard Shortcuts."
```

### 7.5 Find and Replace rows (native controls, between the tabs and the editor)

_Unchanged (built in v0.2.0)._

```
┌──────────────────────────────────────────────────────────────────────────────────────┐
│ Find    [ renewal                  ]  3 of 12   ☐ Match case  ☐ Whole word  [Advanced ▾]  [↑] [↓] [✕] │
│ Replace [ contract                 ]            [Replace] [Replace All]                                 │
│         ☐ Regular expression  ☐ In selection                     ← shown only after Advanced ▾          │
└──────────────────────────────────────────────────────────────────────────────────────┘
   Enter = next, Shift+Enter = previous, Esc = close and refocus the editor.
   Count states: "12 matches" while typing · "3 of 12" after stepping · "Wrapped · 1 of 12" · "No matches" (error color).
```

## Decisions

_Taken 2026-09-25 (v0.2.0 layer), unchanged:_ (1) the `flat-portable` tab strip on both OSes, (2) one row of
icon-only native buttons with overflow, (3) on Windows the editor follows the system theme with an "Editor theme"
setting, (4) the gutter ships for code Languages (now v0.5, code documents only).

_Open for the owner (notes layer):_ the four decisions at the end of [REPLAN.md](REPLAN.md) §9: in-house Markdown
scanner or a package; markup de-emphasized or hidden (decided 2026-12-18: hidden, always, in Formatted; §5.3); ⌘, → Settings and ⌥⌘S → Show
Library; the metadata convention (front matter plus inline tokens).
