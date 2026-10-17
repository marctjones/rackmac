# Tables: a grid editor for CSV and TSV files

_Proposal for the owner, 2026-10-17. Track 4 of the reorganized work, design only: no app code changes with this
document. It builds on DESIGN.md §1 "Shared foundations" (approved 2026-10-17, commit db866ab) and has the shape of
[MARKDOWN-DESIGN.md](MARKDOWN-DESIGN.md): decisions, measured facts, work items with sizes and acceptance criteria,
PASS/FAIL spike checks, open questions. Measurements are from this session on macOS 27.0.1, Apple M5, Racket 9.3
CS, headless (scripts summarized in §11). Numbers that are estimates rather than measurements say so. Decisions for
the owner are collected in §10._

## 0. The short version

People use Excel to bulk-edit CSV files and to keep tracking lists. Lawyers keep closing checklists, issues lists,
exhibit lists, privilege logs, contact lists and signature-packet trackers ([DESIGN.md](../DESIGN.md)`:617`, `:619`,
`:626`). Rackmac should open a `.csv` or `.tsv` file as a grid with the editing those lists need: sort and filter,
find and replace in a column, fill down, typing into many cells at once, column operations, removing duplicates,
simple column types, pasting a range from a spreadsheet, a plain-text view, and good performance on large files. It
calculates nothing.

Today a `.csv` file opens as Plain Text: no Language matches `*.csv`, so `load-path!` falls back to `text-mode`
([rackmac/buffer.rkt](../rackmac/buffer.rkt)`:201`). That means the serif Prose style, wrapped lines, and 2.4 s to
open a 100,000-row file (§1.3). The Library already lists `.csv` files
([rackmac/library/sidebar.rkt](../rackmac/library/sidebar.rkt)`:50`). This proposal supersedes REPLAN's `lang-more`
line for `.csv` ([docs/REPLAN.md](REPLAN.md)`:188`).

The recommendations:

1. **The file's text owns the document, held as a Racket string by a new `table-document%`, not a `text%`.** The
   grid is a projection: a record index computed from the text. A cell edit is a patch (`edit start end text`) at
   that cell's span, so untouched bytes never change. Undo is a log of inverse patches kept by the owner (§2).
2. **Load, save and recovery go through a table codec on Track 0's bytes-first codec.** It sniffs the dialect
   (delimiter, quoting style, BOM, encoding, final line ending) and records the line ending between records apart
   from the one inside quoted cells. With that, Excel's CRLF-plus-LF shape round-trips, which today's path cannot do
   (§3).
3. **The grid is a painted `canvas%`,** in the same style as the sidebar's `bench-list%`, with an in-cell editor
   placed over the active cell. An `NSTableView` hosted through the FFI is the measured alternative. A `WKWebView`
   grid is the fallback only. One spike with a verdict rule decides (§4, §9).
4. **Sorting rewrites the file (one undo step). Filtering is view state and is never saved** (§5.4).
5. **A column type is a way of showing text, not a different value.** Types are inferred on open, and a person's
   overrides live in machine-only state, never in the file (§5.9).
6. **The anchor for a cell is `(cell row-id column-id)`.** IDs are session-only and survive sorting and column
   moves. This extends §1 item 4 and is a decision for the owner (§2.4).
7. **Out of scope: formulas, charts, multiple sheets, cell formatting and merged cells.** `.xlsx` is import only
   and later: Rackmac never writes it (§1.2).

## 1. Scope

### 1.1 In scope

| Need | What the person does | Section |
|---|---|---|
| A grid for `.csv`, `.tsv`, `.tab` | opens the file; sees a header row that stays put, row numbers and cells | §4, §5.1 |
| Sort and filter | Sort Rows… by one or two columns; filter a column by its values or by a condition | §5.4 |
| Find and replace within a column | ⌘F / ⌥⌘F with "In: Status", Match Case, Whole Cell; Replace All is one undo step | §5.5 |
| Fill down; many cells at once | ⌘D fills down the selection; ⌘Return enters one value into every selected cell | §5.6 |
| Columns | add, delete, move, rename, split (Split Column…), merge (Merge Columns…) | §5.7 |
| Remove duplicates | Remove Duplicates… compares chosen columns, keeps the first of each, or selects them for review | §5.8 |
| Simple column types | text, date, checkbox, choice from a list | §5.9 |
| Paste a range | from Excel, Numbers or Google Sheets, filled into cells from the active cell | §5.10 |
| A plain-text view | View > Show as Text (⌥⌘U), the same command as Markdown's source view | §5.11 |
| Large files | 100,000 rows feel instant; Excel's 1,048,576-row limit still opens and edits | §5.12 |
| The assistant | reads the table in a compact projection, proposes cell edits as anchored suggestions | §7 |

### 1.2 Out of scope

- **Formulas and calculation.** Nothing is evaluated: a cell that starts with `=` is text. The Rackorg idea of
  evaluated table formulas ([DESIGN.md](../DESIGN.md)`:466`, `#+TBLFM:`) stays a separate, later idea and does not
  enter this mode.
- **Charts, multiple sheets, cell formatting** (fonts, fills, borders, number formats), **merged cells, pivot
  tables, conditional formatting, macros.** A CSV file can't hold any of these.
- **Writing `.xlsx`.** Saving to `.xlsx` would drop everything above that the workbook held.
- **`.xlsx` reading: later, import only** (`tab-xlsx-import`, §8). File > Import… or opening an `.xlsx` asks which
  sheet, then opens it as a new untitled table. Cells hold their cached values (formulas are not recomputed), dates
  are converted from serial numbers using the workbook's 1900 or 1904 epoch and `styles.xml` formats, and a merged
  range keeps its value in the first cell. Save asks where to put the `.csv`. The reading needs only base Racket
  (`file/unzip` and the `xml` collection), and if Track 1's `rackmac-docx` exports its OPC package reader, that is
  reused. `.numbers` is out: it is a proprietary format, so people export CSV from Numbers.
- **Later dialects:** Concordance and Relativity `.dat` load files (delimiter DC4 `\x14`, quote `þ`, `®` for a line
  break in a field). They matter for litigation, which [DESIGN.md](../DESIGN.md)`:627` deprioritizes. The scanner
  of §3 is written so a dialect is data, so this is a small item later (`tab-dat`).

### 1.3 Measured: today's open path on CSV files

The generated privilege-log file has 7 columns, about 120 bytes per row, quoted fields with commas, and a line
break inside one cell in every hundred rows.

| Rows | File | `decode-file` | `text%` insert (no undo) | Memory, `text%` + string | `buffer%` `load-path!` |
|---|---|---|---|---|---|
| 10,000 | 1.2 MB | 106 ms | 136 ms | +14 MB | 247 ms |
| 100,000 | 11.6 MB | 1,206 ms | 1,496 ms | +140 MB | 2,367 ms |
| 1,000,000 | 116 MB | 9,928 ms | 13,198 ms | +1,390 MB | not run |

A Racket CS string costs 4 bytes per character, so the decoded string alone is about 46 MB at 100,000 rows and
about 465 MB at a million. The `text%` costs roughly twice that again on top of the string. `load-path!` costs more
than a bare insert because `text-mode` turns wrapping on and restyles the whole document.

Most of `decode-file`'s time is line-ending bookkeeping, not decoding. Profiled on an 11.3 MB file:

| Step ([rackmac/fileio.rkt](../rackmac/fileio.rkt)) | Time |
|---|---|
| NUL scan (`:83`) | 12–13 ms |
| `bytes->string/utf-8` | 27–36 ms |
| `detect-eol`, three `regexp-match-positions*` passes building position lists (`:57`) | 561–724 ms |
| `normalize-eol`, `regexp-replace*` (`:68`), even when the file has no CR | 183–210 ms |
| the same counts in one pass with `in-string` | 14 ms |

So `decode-file` could drop from about 1.2 s to under 100 ms at this size, for every kind of document. That is a
request to Track 0 (§2.5), not a change made here.

## 2. Who owns a table's state

### 2.1 The choice

DESIGN.md §1 item 1 says every open document has exactly one in-memory owner, undo lives with it, and every other
representation is derived from it. There are two honest candidates for a CSV document.

| | **A. The file's text owns it; the grid is a projection** | **B. A table model owns it (rows of cells)** |
|---|---|---|
| Byte-exact round trip | free for every byte no edit touches: quoting style, spacing after delimiters, ragged rows and odd quoting stay as written | needs every cell's quoting, spacing and raw bytes recorded to write the file back unchanged, which means rebuilding the text inside the model |
| Edits | patches at cell spans, from the patch library (`rackmac-markdown/edits.rkt`) | model operations; the text is written only at save |
| Undo | one log of inverse patches | one log of model operations |
| Plain-text view | another projection of the same text | a second representation that, if editable, becomes a second owner (forbidden), or else read-only |
| Recovery | the codec's save half, as §1 item 2 says | the same, after serializing |
| Sort and column operations | one patch that rebuilds the body from record substrings (31 ms at 100,000 rows) | cheap in memory; the cost moves to save |
| Fit with §1 | the "text-first files" row: the file's text owns, the native controls show it | a model-owned kind, like `.docx`, without `.docx`'s reason (a format whose bytes are not the editing surface) |

**Recommendation: A.** A CSV file is text. Keeping the text as the truth makes "open and save with no edits gives
an identical file" structural, so it doesn't need re-implementing, and it lets the plain-text view be a view
instead of a second owner. It is the same choice Track 3 makes for settings files, the "text-first files" row of
§1 item 1.

### 2.2 Why the text is a string and not a `text%`

Markdown, plain text and code are owned by `buffer%`, a `text%`. A table document is not, for three measured
reasons.

1. **A `text%` cannot hold a carriage return.** Inserting `"a\r\nb\rc"` gives back `"a\n\nb\nc"`: every CR becomes
   a line break. So the owner has to hold normalized text whichever way, and the codec has to remember what the
   line breaks were (§3.2).
2. **Cost.** At 100,000 rows a `text%` takes 1.5 s to fill and adds about twice the string's memory; at a million
   rows it takes 13 s and 1.4 GB (§1.3). The grid never displays the `text%`, so paying for its line layout is
   waste.
3. **The grid reads by record, not by line.** A quoted cell can hold a line break, so a `text%` paragraph is not a
   row. The projection needs its own record index whichever object holds the text.

The string owner is cheap where the grid needs it to be:

| A similar 100,000-row file (12.4 M characters) | Time |
|---|---|
| quote-aware record-start scan into an `fxvector` | 26 ms (276 ms at 1 M rows) |
| parse every field of every record into vectors | 244 ms, +59 MB (2.4 s, +591 MB at 1 M) |
| stable sort of records by one column | 40–51 ms (0.5–0.6 s at 1 M) |
| rebuild the body from record substrings in a new order (the sort's patch) | 31 ms (0.5 s at 1 M) |
| substring filter over one parsed column | 11 ms (96 ms at 1 M) |
| duplicate check on two columns with a hash | 13 ms (121 ms at 1 M) |

### 2.3 The owner, `table-document%`

`table-document%` (`rackmac/table-document.rkt`, no GUI) holds:

- `text`: the normalized string, with `\n` for every line break, as in a `buffer%` (MARKDOWN-DESIGN §1.1's positions
  are code points of this string);
- `dialect`: what the codec found (§3.2), including the two line endings;
- `index`: record start offsets (an `fxvector`), the header flag, and the column count. Cells are parsed on demand
  for the visible rows, with a small cache. A whole column is parsed only when a command needs every value (sort,
  filter, find in a column, duplicates);
- `row-ids` and `column-ids`: fixnums assigned in file order at open (§2.4);
- `log`: undo and redo stacks. An entry is one command's list of inverse edits (`(edit s e new)` inverts to
  `(edit s (+ s (string-length new)) old)`). A sort or row move is recorded as the previous record order instead,
  so undoing a million-row sort doesn't hold a second copy of the text. Each command is one step, and so is a
  committed cell edit, as in Excel (typing inside the cell editor has the editor's own undo until it commits);
- `version` (§1 item 4's edit-version counter) and the saved version, which give the modified state.

It implements `document<%>` (§1 item 3). Selection in a table is a cell range, so it answers the interface's
selection, copy, find and insert in cell terms. That needs Track 1's `document<%>` to allow a selection that is not
an offset range (§2.5). The text view's `text%` (§5.11) is a mirror whose edits are forwarded to the owner as
patches; it keeps no undo of its own. `text-projection<%>` (§1 item 3) does not apply to the grid, which is a
document. It applies only to the mode's non-document surfaces, such as the filter dialog's list of values, if those
should support Copy and Find.

Every edit, from a grid command, the text view or an accepted suggestion, goes through one function:
`(table-apply! doc edits #:undo inverse)`. It applies the edits to the string with `apply-edits`, shifts the record
starts after the last edited record by the length change, re-scans only the records the edits touched (or, when a
quote's parity changed, everything from there to the end: 26 ms at 100,000 rows), updates the IDs, bumps the
version and repaints. `map-position` carries the caret and the active cell's offset across patches.

### 2.4 The anchor for a cell

§1 item 4 makes a place in a document `(anchor document version locator)`. The locator is an offset range in
documents a `text%` owns, and `(block-id . offset)` in documents a model owns, and an anchor whose version doesn't
match is stale. A table needs the second form even though its owner is text, because a sort moves every cell's
offset. If a sort marked every pending suggestion stale, the assistant panel would empty itself whenever someone
sorted a privilege log.

Proposed: the locator is `(cell row-id column-id)`, optionally with a character range inside the cell. Row and
column IDs are session-only fixnums, never written to the file. New rows and columns get fresh IDs; moves and sorts
permute them; deletions drop them; undo restores them. Text-view edits keep the IDs of records whose count didn't
change and give fresh IDs to the rest. The staleness rule changes from "the version differs" to "resolve the IDs
and compare": a suggestion stores the cell's old text, and at Accept it is applied only if the row still exists and
the cell still holds that text. Otherwise it is outdated and shows both. This is `(block-id . offset)` with a row as
the block, but it relaxes the version rule, so it is decision 2 for the owner (§10).

### 2.5 Ownership: a proposed Track 4 row, and requests to other tracks

DESIGN.md §1 belongs to the owner, so these rows are proposed here and not edited there.

For the table of kinds in §1 item 1:

| Kind | Owner | Derived from it |
|---|---|---|
| Tables (`.csv`, `.tsv`, `.tab`) | the file's text, a string held by `table-document%` (not a `text%`) | the record index, row and column IDs, inferred column types; the grid; the text view's `text%` mirror; the file |

For "Who owns the shared files":

| Files | Owner | Others |
|---|---|---|
| new: `table-csv.rkt`, `table-document.rkt`, `table-ops.rkt`, `table-clipboard.rkt`, `ui/grid.rkt`; the refactors of `md-table-model.rkt` and `paste-table.rkt` (§6) | Track 4 | Track 3's sidebar `table-view` may call `ui/grid.rkt`'s cell painter; neither depends on the other |

Requests, none of which this document makes:

- **Track 0 (Track 2's session, `fileio.rkt`).** (a) Count line endings in one pass (560–720 ms down to 14 ms at
  11 MB). (b) Skip `normalize-eol` when the text has no CR (183–210 ms). (c) Export the encoding step on its own, so
  a codec can see the raw line breaks before normalization. (d) Decode as Windows-1252 rather than Latin-1 when a
  non-UTF-8 file has bytes 0x80–0x9F. Today Excel's ANSI CSV with curly quotes and a € decodes to the control
  characters U+0093, U+0094 and U+0080 (measured). The round trip is byte-exact either way, but the display is
  wrong. The five bytes Windows-1252 leaves undefined (0x81, 0x8D, 0x8F, 0x90, 0x9D) map to the same C1 code points,
  so the round trip stays exact. All four help every Language. If Track 0 declines (c) or (d), the table codec does
  them itself, in its own module.
- **Track 1 (`document<%>`, `current-document`, `frame.rkt` at `rd-surface`).** `document<%>`'s selection, copy,
  find and insert should not assume an offset range, so a cell range fits. The grid tab needs `frame.rkt` to show a
  document view that is not an `editor-canvas%`, which is exactly `rd-surface`.
- **Track 3 (`store.rkt`, the annotation panel, the panel API).** Column-type overrides use `store-ref` and
  `store-set!` as they are. Suggestions on cells use the shared panel. The find bar gets a scope choice (§5.5).
- **`modes.rkt`, `app.rkt`:** one `require` line, the convention §1 already sets.

**Order.** Phase 0 (spike, corpus, scanner, owner, shared operations) touches no shared file and can start now.
The codec waits for Track 0's commit. The grid tab waits for Track 1's `rd-surface`. Suggestions wait for Track 3's
panel. So the order is §1's order with Track 4 after (6).

## 3. Load, save and recovery: the table codec

### 3.1 Measured: what today's path round-trips

Each fixture was written to disk, opened with `buffer%`'s `load-path!`, saved with `save-to!` and compared byte for
byte. `decode-file` followed by `encode-text` gave the same results.

| Fixture | Detected | Round trip |
|---|---|---|
| LF, minimal quoting, trailing newline | UTF-8, LF | identical |
| CRLF, every field quoted | UTF-8, CRLF | identical |
| **CRLF between records, a bare LF inside a quoted cell** | UTF-8, CRLF, "mixes line endings" | **differs: the cell's LF is saved as CRLF** |
| UTF-8 BOM + CRLF (Excel's "CSV UTF-8") | UTF-8 with BOM, CRLF | identical |
| no trailing newline / two trailing newlines | UTF-8, LF | identical |
| spaces after delimiters, doubled quotes | UTF-8, LF | identical |
| semicolon delimiter, decimal comma | UTF-8, LF | identical |
| Windows-1252 curly quotes and € | Latin-1 (with a note) | identical bytes; shown as U+0093, U+0094, U+0080 |
| UTF-16 LE BOM, tabs, CRLF (Excel's "Unicode Text") | UTF-16 LE, CRLF | identical |
| CR only (old Mac exports) | UTF-8, CR | identical |
| leading zeros, 20-digit IDs, `1-2` | UTF-8, LF | identical, and never converted the way Excel converts them |
| Concordance DAT (DC4 and þ) | Latin-1 | identical |
| ragged rows, an empty last field | UTF-8, LF | identical |

So 13 of 14 shapes round-trip today because nothing parses them; the text goes in and out unchanged. The one that
fails is the shape a spreadsheet writes when a cell holds a typed line break. A web search didn't settle which
bytes Excel writes for a line break inside a cell, so `tab-corpus` (§8) checks real files from Excel, Numbers and
Google Sheets.

### 3.2 The codec

The table codec is a Language's codec in the sense of §1 item 2, registered by the `table-mode` Language
(`#:files '("*.csv" "*.tsv" "*.tab")`, label "Table").

**Load half.** (1) Encoding, through Track 0's encoding step: BOM, UTF-16, the NUL check, UTF-8, then Windows-1252
or Latin-1. (2) Dialect, from up to the first 100 records. The delimiter is the candidate among `,` `;` tab `|`
whose count outside quotes is the same on most records, with the extension as a tie-breaker (`.tsv` and `.tab`
mean tab). The quote character is `"`. The quoting style is `minimal` (quotes only where the content needs them),
`all`, `text` (non-numbers quoted) or `mixed`. (3) Line endings, counted in two classes: breaks between records,
outside quotes, and breaks inside quoted fields. Each class records its majority ending. If a class itself mixes
endings, the file gets today's note ("This file mixes line endings; they will be saved as …"), and that is the
only case not byte-exact. (4) Normalize to `\n`, build the record index, assign IDs.

**Save half.** Walk the text with the quote state: a `\n` outside quotes is written as the record ending, one
inside quotes as the cell ending. Then encode, with a BOM if there was one. The final line ending (present, absent,
or doubled) is part of the text, so it survives without special handling. A sort that moves the last record
appends `\n` to it and takes the final ending off the new last record, so the file's ending stays where it was.

**Writing a cell.** A new value is written the way the old value was written, quoted or not, unless it now needs
quotes (it contains the delimiter, a quote or a line break, in which case it is quoted and its quotes doubled). New
cells follow the file's quoting style. So editing one cell changes only that cell's bytes.

**Detection.** `#:sniff` (§1 item 2's first 4 KB) is used only to refuse a bad case. A `.csv` that starts with
`PK\x03\x04` is a workbook renamed, and it opens read-only with the reason "This file is an Excel workbook named
.csv" and an Import button. Nothing else is opened as a table by content alone. A `.txt` of tab-separated columns
opens as text, and View > Open as Table re-opens any text file through the codec.

**Recovery.** A snapshot holds the bytes the save half produces and is restored through the load half (§1 item 2).
The snapshot's cursor is the active cell's text offset.

**Read-only, with a reason** (§1 item 7), and the other refusals:

| Case | What happens |
|---|---|
| a NUL byte (binary) | read-only, as today ([rackmac/fileio.rkt](../rackmac/fileio.rkt)`:83`) |
| a quote that never closes | opens in the text view with "A quote mark on line 1,203 never closes, so this file is shown as text. Fix it, then choose Show as Table." Editable, not locked |
| larger than the edit limit (proposed 256 MB, about 1 GB as a string; `tab-bench` sets it) | the grid opens read-only: "This file is too large to edit in Rackmac. Sort, filter, find and copy still work; Save Filtered Rows As… writes a smaller copy" |
| open in Excel (`~$name.csv` lock file beside it) | a note, not a lock: CSV has no co-authoring, and Excel itself warns |
| ragged rows | not a refusal. Missing cells show empty with a faint hatch and are written only if edited (the delimiters needed are appended to that record). Extra cells appear under unnamed columns |

## 4. The grid control: the main risk

### 4.1 What racket/gui has

racket/gui has no editable grid. Its `list-box%` cannot serve, for two independent reasons, read in Racket 9.3's
`gui-lib` (`mred/private/wx/cocoa/list-box.rkt`):

1. **Its cells are not editable.** The Cocoa data source implements only `numberOfRowsInTableView:` and
   `tableView:objectValueForTableColumn:row:`, which returns a fresh text `NSCell` for each call (`:56-71`). There is
   no `tableView:setObjectValue:forTableColumn:row:` and no delegate method that allows editing. The control's
   event types are `list-box`, `list-box-dclick` and `list-box-column` (`mred/private/wx/common/event.rkt:102`), so
   nothing reports a cell edit.
2. **It does not scale.** Cell text is stored as lists of lists, and `get-cell` is `(list-ref (list-ref itemss col) n)`
   (`:258-266`): 300 lookups near the end take 4 ms at 10,000 rows, 35 ms at 100,000 and 485 ms at a million.
   `append` copies every column list (`:380-387`), so building a list row by row is quadratic, and `set-string`
   rebuilds a column and reloads the whole table (`:245-253`).

### 4.2 The three options

| | **Painted `canvas%`** (like `bench-list%`) | **`NSTableView` in a `panel%`** (FFI) | **`WKWebView` grid** |
|---|---|---|---|
| Precedent | the sidebar, start screen and outline are painted ([rackmac/ui/sidebar.rkt](../rackmac/ui/sidebar.rkt)`:1-21`, decision #331); pure painters are tested on a `bitmap-dc%` | hosting proven by spike #422's technique ([docs/spikes/webview-embed.md](spikes/webview-embed.md)); `list-box.rkt` shows the data-source pattern; Track 1 hosts `NSTextView` the same way | hosting proven (#422) |
| Measured paint | 45 × 10 cells at 2× on a 1600 × 1000 bitmap: 9.5 ms a frame with a clip per cell, 4.3 ms with cached widths and truncation; 450 `get-text-extent` calls 0.9 ms | not measured (spike B2) | not measured |
| Large files | paints only visible rows; reads them from the index | virtual by design: the data source is asked for visible cells | virtual scrolling in JavaScript; every viewport change crosses a message channel |
| Rectangular selection (fill down, typing into many cells, copying a range) | ours to draw and hit-test | **not native**: rows or whole columns only; a cell range needs custom mouse tracking and drawing (spike B4) | easy in JavaScript |
| Editing a cell | an editor placed over the cell (spike A3), or a cell bar above the grid if that fails | native field editor, with input methods | native inputs |
| Keyboard, menus, shortcuts | racket/gui's own keymaps and menus, as everywhere else | open: whether ⌘S, ⌘Z and ⌘D reach racket/gui while a foreign view is first responder (Track 1's cost 4, the web-view spike's item 6) | the same open question |
| Look | tokens, light and dark, the paper surface, our focus ring | native, close to Finder's list view; grid lines by `setGridStyleMask:` | whatever CSS draws: not native |
| VoiceOver | **nothing by default.** A partial fix: set the canvas view's accessibility label and post an announcement when the active cell moves (spike A9) | native | ARIA grid, reasonable |
| Failure modes | ordinary Racket exceptions | FFI memory management, `#:async-apply` on every callback, crashes take the app down | a separate WebContent process, block shims, tens of MB |
| Testing | goldens on a `bitmap-dc%` (`tests/ui-harness.rkt`), hit-testing as pure functions | numeric FFI checks in the spike style | numeric checks through script messages |

**Lean: the painted canvas.** The core of bulk editing is the rectangular selection, which the painted grid draws
naturally and `NSTableView` lacks. Keyboard and menu routing stay inside racket/gui, and paint time already
measures under a 60 Hz frame. The costs are the in-cell editor and VoiceOver, so they are the spike's first checks.
`NSTableView` stays the alternative and is measured in the same spike, so that if the painted grid fails A1
(speed), the verdict has numbers to switch on (§9). `WKWebView` is the fallback only: it is not native, its
model-side messaging duplicates the projection, and the product prefers native controls.

**Coordination with Track 3.** Track 3's `tfs-panels` plans "a painted table for the sidebar" for its read-only
`table-view`. The table grid is an editable document view. A shared cell painter (draw a row of truncated cells
with a rule) can serve both later, but neither waits on the other.

## 5. The editor

### 5.1 Layout and look

An office look: the paper surface; cells in the UI font at the document's zoom; the header row in a medium weight
with a rule below, always visible; a row-number gutter in light ink; grid lines in the `rule` token. The selection
is an accent fill at low opacity, and the active cell gets the 2 px accent ring (`focus-ring!`,
`rackmac/ui/sidebar.rkt`). There is a ghost row "Add row" at the bottom and a ghost column "Add column" at the
right, as Numbers has.

Above the grid is a **cell bar**: the active cell's column name, then its full value, which can be edited. It
matters for privilege-log descriptions that never fit a cell. Columns resize by dragging a header edge; a
double-click on the edge fits the column to its content. Widths are view state (§5.9's store). A header click
selects the column, as in every spreadsheet. The header's ▾ button opens that column's menu: Sort A to Z, Sort Z to
A, Filter…, Column Type, Insert Left/Right, Delete, Rename.

Status bar segments: "1,204 rows · 7 columns", "Showing 37 of 1,204 · Clear Filter" when filtered, "12 cells
selected", and the existing encoding and line-ending segments. A new "Comma-separated" segment opens a menu to
re-read the file with another delimiter. That changes only how the text is read, never the file.

**Menus** (UI-DESIGN §2.10's rules). A table document has no Format menu: CSV has no formatting, the same exception
code documents already have (#335). In its place is a **Table** menu: Insert Row Above, Insert Row Below, Delete
Rows, Move Rows Up, Move Rows Down; Insert Column Left, Insert Column Right, Delete Columns, Move Column Left, Move
Column Right, Rename Column, Split Column…, Merge Columns…; Column Type ▸; Sort Rows…, Filter…, Clear Filter, Remove
Duplicates…; First Row Is Header (checked). The row and column titles are the same as the pipe-table items in a
note's Format menu ([rackmac/md-tables.rkt](../rackmac/md-tables.rkt)`:108-157`), so people learn one vocabulary.
Edit gains Fill Down, Fill Right and Clear Contents. View gains Show as Text.

### 5.2 Keys (modern conventions; nothing Emacs-shaped)

| Key | In the grid | While editing a cell |
|---|---|---|
| arrows, ⇧-arrows | move, extend the selection | move the caret |
| ⌘-arrows, ⇧⌘-arrows | to the edge of the data (and extend) | line start and end |
| Tab, ⇧Tab | next and previous cell | commit and move right or left |
| Return, ⇧Return | start editing the cell, keeping its text | commit and move down or up |
| typing | start editing and replace the cell's text | type |
| Escape | — | cancel the edit |
| ⌘Return | — | commit the value to every selected cell |
| Delete | clear the selected cells (one undo step) | delete |
| Space | toggle a checkbox cell; open a choice or date cell's list | type a space |
| ⌘D, ⌘R | Fill Down, Fill Right | — |
| ⌥↑, ⌥↓ | Move Rows Up, Move Rows Down (as Move Line and Move Section do) | — |
| ⌘A, ⌘C, ⌘X, ⌘V, ⌘Z, ⇧⌘Z | all cells, range clipboard, owner undo | the cell's own text and undo |
| ⌘F, ⌥⌘F, ⌘G | find and replace, scoped (§5.5) | — |
| ⌥⌘U | Show as Text | — |

**⌘D is a decision** (decision 4, §10). DESIGN.md §5.3 lists ⌘D as "Select next occurrence"
([DESIGN.md](../DESIGN.md)`:307`), which is a code-editor convention and isn't bound today. Excel for Mac binds ⌘D
to Fill Down, and the table keymap is a mode keymap, so it can bind ⌘D without touching the global map. The same
goes for ⌘R (Fill Right). Function keys are not used (DESIGN.md §5.3 rule 1).

### 5.3 Editing a cell

Starting an edit places a one-line editor over the cell (spike A3). It is a small `editor-canvas%` with a `text%`,
which should get racket/gui's input-method handling (spike A6 checks this) and the app's text keymap. Commit writes one patch through
`table-apply!` and is one undo step. Pasting text with line breaks while editing keeps them in the cell, which gets
quoted. If A3 fails, editing happens in the cell bar instead, with the cell showing the text live. That fallback
already exists in every spreadsheet as the formula bar.

### 5.4 Sort and filter

**Sort Rows…** sorts by one or two columns, ascending or descending, with "First row is header" respected. It is
one patch and one undo step. Comparison follows the column type: dates by date, checkboxes checked first, choices
in list order, and text with a natural comparison, so "PRIV-9" comes before "PRIV-10" and case is ignored. The sort
is stable, so ties keep their order. The header menu's Sort A to Z and Sort Z to A are one-column shortcuts for the
same command. Sorting rewrites the file because that is what Excel and Numbers do, and a person who sorts a
checklist expects the saved file to be sorted. Undo is there when they didn't mean it.

**Filter…** (header menu or Table menu) shows a checklist of the column's values with a search field and counts,
or a condition: contains, is empty, is not empty, a date range, checked or unchecked. Filters on several columns
combine with "and". A filter is view state: it is never written to the file, and the status bar says how many rows
are shown. When rows are filtered, Fill Down, typing into many cells, Clear and Delete Rows act on the visible
rows only, as in Excel. Sort sorts every row and keeps the filter. Save Filtered Rows As… writes the visible rows to
a new file.

### 5.5 Find and replace within a column

The find bar ([rackmac/ui/find-bar.rkt](../rackmac/ui/find-bar.rkt)) gains a scope choice for tables: "In: Whole
table / Status / Selection". It defaults to the selected column when one is selected. There are two options, Match
Case and Whole Cell, the second matching only cells equal to the text, which is Excel's "match entire cell
contents". ⌘G moves the active cell to the next match. Replace All is one patch and one undo step, and it reports
"Replaced 14 cells in Status". Matches inside the active cell are highlighted in the cell bar.

### 5.6 Fill down and many cells at once

Fill Down (⌘D) copies the top cell of each selected column into the selected cells below it. With one cell
selected it copies the cell above, as Excel does. Fill Right (⌘R) is the same across. Typing a value and pressing
⌘Return writes it into every selected cell. Clear Contents (Delete) empties them. Pasting one value into a selected
range fills the range. Each of these is one patch and one undo step. On a checkbox column, Space toggles every
selected cell to the active cell's new state.

### 5.7 Columns

Insert Column Left and Right, Delete Columns, Move Column Left and Right (also by dragging a header), and Rename
(editing the header cell). Each is one patch that rewrites the affected field in every record, and each is one undo
step. **Split Column…** splits on a comma, semicolon, space, " - " or a custom separator, at the first occurrence or
at every one (the "Last, First" case is "comma, first occurrence"). New columns are named "Name 1", "Name 2" and so
on, and can be renamed. **Merge Columns…** joins the selected columns with a separator (a space, ", " or a custom
one) into the first column and removes the others, or keeps them if "Keep the original columns" is ticked. Hide
Column is view state, like a filter.

### 5.8 Removing duplicates

**Remove Duplicates…** opens a dialog: which columns to compare (all are ticked by default), Ignore Case, and
Ignore Spaces at Ends. It shows its count before acting: "14 duplicate rows. The first of each is kept." It has two
buttons, **Select Them**, for a person who wants to review before deleting (a privilege log rarely wants a blind
delete), and **Remove**. Remove is one patch and one undo step. A hash pass over two columns takes 13 ms at
100,000 rows.

### 5.9 Column types

A CSV holds only text, so **a type is a way of showing and editing text, never a conversion**. A cell whose text
doesn't fit its column's type shows as plain text with a small marker, and nothing changes it unless a person edits
it.

| Type | Recognized when (inferred on open, from up to 1,000 rows) | Shown and edited as | Written back as |
|---|---|---|---|
| Text | the default | text | the text |
| Date | almost every non-empty value parses in one format: `2026-10-17`, `10/17/2026`, `17/10/2026`, `Oct 17, 2026`, `17-Oct-2026` | the text, with a date picker on Space or double-click; sorts and filters by date | **the column's own format** |
| Checkbox | the values are one of these pairs: Yes/No, Y/N, TRUE/FALSE, x/blank, ✓/blank, 1/0, Done/blank | a checkbox; Space toggles | **the column's own pair**, so "Yes"/"No" stays "Yes"/"No" |
| Choice | at most 12 distinct values over at least 20 rows, most repeated | a pop-up of the values, plus Edit Choices… | the chosen text; a value outside the list is kept and marked |

Whether `03/04/2026` is March or April is decided per column. If any value has a first part over 12, it is day
first; otherwise the macOS region setting decides, and the header menu shows "Date (MM/DD/YYYY)" so the guess is
visible and can be changed. **Where overrides live** (decision 5): inference runs on every open, and a person's
change ("Status is a choice of Open, Agreed, Closed") is stored in machine-only state through `store.rkt`, keyed by
the file's path and its header row. Nothing is written into the CSV or into a file beside it, which a colleague
would find in the deal folder. If the owner wants types to travel with the file, the durable form would be a
Frictionless Table Schema file beside it, opt-in and later.

### 5.10 Pasting from Excel, Numbers and Google Sheets

A copied range arrives as HTML (one `<table>`) and as tab-separated text. `html->table-rows` and `tsv->table-rows`
([rackmac/paste-table.rkt](../rackmac/paste-table.rkt)`:76`, `:182`) already turn either into rows, with merged
cells spread out and Excel's quoting understood. In a table document the paste fills cells from the active cell
down and right, overwriting what is there and growing the table if needed (Excel's semantics), as one undo step.
Unlike a note, a single cell or a single column is a valid range, and cells are not trimmed. That is why the
helpers get parameters (§6) and the note converter's minimum size stays where it is. Notes keep converting to pipe
tables. `paste-table.rkt` deliberately excludes `.csv` and `.tsv` from that (`:13-14`, `:243-246`), and its
exclusion stays: the grid has its own converter, registered with `add-paste-converter!` (`:273`) for table
documents only.

**Copy** puts the range on the pasteboard as tab-separated text, with Excel's quoting for cells that hold tabs or
line breaks, so Excel, Numbers and Sheets get cells. A Word-friendly HTML table needs a pasteboard writer.
`pasteboard.rkt` only reads today (`:11`), so that is a small FFI addition (`tab-clipboard`).

### 5.11 The plain-text view

View > **Show as Text** (⌥⌘U, the key Markdown's Show Markdown Source already uses,
[rackmac/md-view-commands.rkt](../rackmac/md-view-commands.rkt)`:16`) shows the file's text in the monospace
"Standard" style, without wrapping. The view is a `text%` mirror created on first use and filled from the owner:
130 ms per MB, so 1.5 s at 100,000 rows, shown with a progress note. Its own undo is off. An edit in the mirror is
forwarded from its `after-insert`/`after-delete` (with the deleted text captured in `on-delete`) to `table-apply!`
in the same edit sequence. ⌘Z goes to the owner, which applies the inverse to the string and to the mirror. The
record index is rebuilt lazily, when the person switches back to the grid. This is the same "the view forwards,
the owner decides" shape Track 1 uses for `NSTextView`, applied after the fact because a `text%` can't refuse an
edit and then take it back safely. If the forwarding proves fragile (drag and drop, input methods), the fallback is
a hand-over: Show as Text hands the text to a plain `buffer%` that becomes the owner, and switching back re-reads
it through the codec, with the undo history cut at each switch. Above the edit limit the text view is unavailable,
with its reason.

### 5.12 Large files

Budgets, measured against the fixtures of `tab-bench`:

| | 100,000 rows (12 MB) | 1,000,000 rows (120 MB) |
|---|---|---|
| open to first paint | under 1 s (decode after Track 0's fix estimated under 100 ms from §1.3's profile; index 26 ms measured) | under 5 s |
| a cell edit (patch, index shift, repaint) | under 16 ms | under 16 ms (shifting a million-entry `fxvector`: about a millisecond, estimated) |
| scrolling | every frame under 16 ms (paint 4–10 ms measured) | the same: paint reads only visible records |
| sort, filter, find in a column, duplicates | under 300 ms (measured 11–51 ms per step, plus parsing one column, estimated at well under the full parse's 244 ms) | under 2 s, with a progress note |
| undo of a sort | under 300 ms | under 2 s (it restores the record order, not a copy of the text) |
| memory | the string (about 46 MB) plus the index and one parsed column | about 500 MB as a string; see risk 3 |

## 6. What exists, and what to generalize instead of duplicating

| Existing | Today | In this design |
|---|---|---|
| [rackmac/md-table-model.rkt](../rackmac/md-table-model.rkt) | pure pipe-table model: find the table at the caret, `render-table` (`:144`), row and column inserts and deletes (`:199-235`), `sort-by-column` and its direction toggle (`:245-256`) | the structural operations move to `rackmac/table-ops.rkt`, which is format-neutral (`header`, `rows`, plus an optional `aligns` that only pipe tables carry), and `md-table-model.rkt` calls it; `md-tables-test` must stay green. What carries over to 100,000 rows is the algorithms and their tests, not the list-of-lists representation: the grid's versions work on record indexes and produce patches. The typed and natural comparator of §5.4 lives in `table-ops.rkt`, so Sort Table by Column in a note gets it too |
| [rackmac/md-tables.rkt](../rackmac/md-tables.rkt) | Format-menu commands over the model, one undo step each | unchanged; the grid's commands share their titles and help text (§5.1) |
| [rackmac/paste-table.rkt](../rackmac/paste-table.rkt) | `html->table-rows`, `tsv->table-rows`, `parse-tsv` (`:164`, private), `clipboard-table-rows` (`:219`, private), the note converter | the pure readers move to `rackmac/table-clipboard.rkt` with `#:min-rows`, `#:min-cols` and `#:trim?` (the note converter passes today's 2, 2 and `#t`); `clipboard-table-rows` and `parse-tsv` are exported; `paste-table.rkt` re-exports what it provides today, so nothing that requires it changes |
| `rackmac-markdown/edits.rkt` via §1 item 5's patch module | `edit`, `apply-edits`, `map-position`; `normalize-edits` private (`:34`) | every table edit is a list of `edit`s; Track 3 already asks for `normalize-edits` to be exported, and tables use it too |
| [rackmac/ui/sidebar.rkt](../rackmac/ui/sidebar.rkt) | painted lists: `text-width`, `truncate-to`, `line-height`, `focus-ring!`, `wheel-step`, `double-click-ms` exported for the outline | `ui/grid.rkt` uses the same helpers and the same pattern: a pure layout, a pure painter over a dc, a thin `canvas%` |
| `fileio.rkt`, `recovery.rkt`, the codec | §1 item 2 | the table codec plugs in; requests in §2.5 |
| [rackmac/ui/find-bar.rkt](../rackmac/ui/find-bar.rkt) | the find row | a scope choice for tables |
| `store.rkt` | machine-only state | column-type overrides and column widths |

New code is only what has no counterpart: the dialect sniffer and quote-aware scanner and writer
(`table-csv.rkt`, pure, an estimated 300 lines plus tests), the owner (`table-document.rkt`), and the grid
(`ui/grid.rkt`).

## 7. The assistant

The assistant reads a table through a projection and proposes edits as anchored suggestions in the shared panel
(§1 item 6), following [ASSISTANT-DESIGN.md](ASSISTANT-DESIGN.md)'s tools and privacy gate.

**Reading:** `get_table {doc, rows?, columns?, format?, include_hidden?}` returns `{version, columns: [{id, name,
type}], row_count, rows_returned, text, truncated}`. `rows` is a range, `"selection"` or `"visible"`. By default the
assistant sees the rows the person sees (the current filter), and `include_hidden` reads every row. **The first
column of every format is the row ID** (`r17`), so edits come back anchored. Measured sizes for the privilege-log
table (7 columns), in characters, as a rough proxy for tokens:

| Rows | Markdown table | Markdown-KV (one `key: value` block per record) | CSV | TOON |
|---|---|---|---|---|
| 20 | 3,049 | 4,011 | 2,731 | 2,782 |
| 200 | 29,690 | 40,372 | 26,972 | 27,384 |
| 2,000 | 297,841 | 405,723 | 271,123 | 275,136 |

Markdown-KV is about 1.35 to 1.5 times the size of CSV. TOON is CSV with a header that states the row count and
field names (about 1.5% more). The earlier research in this track's brief found Markdown tables reliable for short
tables, Markdown-KV better at keeping columns straight on long ones, and TOON and CSV the cheapest. So `format`
defaults to `auto`: a Markdown table for up to 30 rows; Markdown-KV for longer windows when the task reads or edits
values across many or long columns (a privilege log's descriptions); CSV for whole-table scans ("which rows have no
date?"). TOON is offered if evaluations show its explicit count helps, and writing it takes 20 lines with no
dependency. The 60,000-character read window holds about 440 CSV rows, 400 Markdown rows or 300 KV records of this
table, and `truncated` says when there are more.

**Proposing:** `propose_table_edits {doc, version, edits: [{row, column, old, new}], reason}`, plus
`propose_rows {doc, version, insert: […] | delete: [row-ids], reason}`. Each edit becomes a suggestion in the shared
panel, anchored at `(cell row-id column-id)` (§2.4). The grid marks a cell that has a suggestion with a small
corner mark. Accept applies the patch, and Accept All applies them as one undo step. A suggestion whose cell no
longer holds `old` is outdated. Nothing is written to the file but the accepted text, which is the Markdown rule
(§1 item 6, and item 8's proposed wording): CSV has no place for comments.

## 8. Work items

Sizes as in REPLAN (`S` under half a day, `M` one to two days, `L` three to five).

**Phase 0: no shared files; can start now.**

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `tab-spike-grid` | The spike of §9: painted grid (A1–A10) and `NSTableView` (B1–B7), `docs/spikes/table-grid.rkt` and a write-up with a verdict | L | every check prints PASS or FAIL; exit 0 only on all PASS; the verdict follows §9's rule; live checks with the owner listed | — |
| `tab-corpus` | Real files in `tests/fixtures/tables/` with a provenance README and no client data: Excel for Mac (CSV UTF-8, CSV, Tab-delimited, Unicode Text), Excel for Windows if the owner can supply one, Numbers, Google Sheets, an Outlook contacts export, a privilege-log export | S | each file's bytes and dialect are recorded; the cell line-ending question of §3.1 is answered from real files | — |
| `tab-csv` | `table-csv.rkt`: dialect sniffing, quote-aware record and field scan, cell decode, cell write by dialect and style (§3.2) | M | property tests: scan then write reproduces the input for random tables in every dialect; every corpus file round-trips byte-exact; malformed input never raises (an unclosed quote is reported with its line); 100,000-row scan under 50 ms | — |
| `tab-ops` | `table-ops.rkt` lifted from `md-table-model.rkt` (§6), natural and typed comparators | M | `md-tables-test` unchanged and green; Sort Table by Column in a note sorts "PRIV-9" before "PRIV-10"; the comparators have their own tests | — |
| `tab-model` | `table-document%` without GUI: string, index, IDs, `table-apply!`, the undo log with inverse edits and record orders, version, modified state | M | 10,000 random patches with undo and redo restore the text exactly; IDs follow sorts and moves; an index rebuilt from scratch always equals the incrementally updated one; a cell edit at 1 M rows under 5 ms | `tab-csv` |

**Phase 1: the document in the app.**

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `tab-codec` | the `table-mode` Language and codec on Track 0's API: two line-ending classes, BOM, encodings, final ending, the workbook sniff, recovery, read-only reasons (§3.2) | S | every row of §3.1's table, including the Excel shape, round-trips through open and save and through recovery; the four refusals show their reasons | Track 0, `tab-model` |
| `tab-grid` | `ui/grid.rkt`: pure layout and painter, a thin `canvas%`, header, gutter, cell bar, selection, scrolling, keys of §5.2 without editing, tokens light and dark | L | goldens at 1× and 2× in light and dark; hit-testing is pure and tested at column edges after resizes; 1 M rows scroll with every frame under 16 ms on the bench machine | `tab-spike-grid`, `tab-model` |
| `tab-surface` | the grid as a tab: `table-document%` implements `document<%>`; Save, Save As, Close, Reload; the Table menu; status segments; the Format menu absent | M | `menu-snapshot-test`, `shortcuts-test` and `vocab-test` updated; opening each corpus file shows the right columns; Save with no edits writes identical bytes | `tab-grid`, `tab-codec`, Track 1's `rd-surface` |
| `tab-cell-edit` | the cell editor of §5.3 (or the cell bar, per the spike), ⌘Return, commit as one undo step | M | spike checks A3, A4 and A6 as tests; typing into a cell of a quoted column keeps the file's quoting; IME live check with the owner | `tab-surface` |
| `tab-text-view` | Show as Text: the mirror, forwarded edits, owner undo, lazy re-indexing, the unclosed-quote path (§5.11) | M | random edits in the text view leave the owner's string equal to the mirror's text; ⌘Z in either view undoes the last step from either; a file with an unclosed quote opens as text with its reason and becomes a grid once fixed | `tab-surface` |
| `tab-bench` | 10 k, 100 k and 1 M-row fixtures; the budgets of §5.12 as tests with a 3× margin; the edit limit set from measurement | S | the numbers recorded in this document | `tab-surface` |

**Phase 2: the editing commands.** All of them are pure operations in `table-ops.rkt` with thin commands, one
patch each.

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `tab-rows-cols` | insert, delete and move rows and columns; ghost row and column; rename | M | each is one undo step; untouched cells' bytes are unchanged; IDs follow | `tab-surface`, `tab-ops` |
| `tab-clipboard` | copy as TSV and HTML (a small pasteboard writer), paste ranges with Excel's semantics, `table-clipboard.rkt` | M | ranges from Excel, Numbers and Sheets (recorded pasteboards) land cell for cell; `paste-table-test` unchanged and green; Word pastes a copied range as a table (live) | `tab-surface` |
| `tab-fill` | Fill Down, Fill Right, Clear Contents, ⌘Return, Space on checkboxes (§5.6) | S | filtered selections touch visible rows only; one undo step each | `tab-cell-edit` |
| `tab-find` | the find bar's scope, Whole Cell, Replace All in a column (§5.5) | M | Replace All on 100,000 rows under 300 ms and one undo step; the report counts cells | `tab-surface` |
| `tab-sort-filter` | Sort Rows…, the header menu, Filter… (values and conditions), Clear Filter, Save Filtered Rows As… (§5.4) | M | the sort is stable and typed; a filter never changes the file; the status bar's counts are right | `tab-ops`, `tab-surface` |
| `tab-dedupe` | Remove Duplicates… with Select Them and Remove (§5.8) | S | the count shown before acting equals the rows removed; the first of each is kept | `tab-sort-filter` |
| `tab-split-merge` | Split Column…, Merge Columns… (§5.7) | M | Split then Merge with the same separator is the identity; one undo step each | `tab-rows-cols` |
| `tab-types` | inference, the header menu, date, checkbox and choice display and editing, overrides in `store.rkt` (§5.9) | M | inference is right on the corpus; editing writes the column's own vocabulary and format; an unparseable cell is never changed | `tab-cell-edit` |

**Phase 3: later.**

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `tab-assistant` | `get_table` and `propose_table_edits`/`propose_rows` (§7) in the assistant's tool layer, suggestions in the shared panel | M | anchors survive a sort; an outdated suggestion shows both texts; Accept All is one undo step; recorded conversations replay | `as-tools-edit`, Track 3's panel, `tab-surface` |
| `tab-xlsx-import` | `.xlsx` import (§1.2) | L | the cached values of every sheet in a test workbook import exactly; dates use the right epoch; nothing is ever written to an `.xlsx` | `tab-surface` |
| `tab-dat` | Concordance and Relativity `.dat` as a dialect (§1.2) | S | a sample load file round-trips byte-exact | `tab-csv` |
| `tab-library` | tables in the Library index, for example a closing checklist's due dates in the Today view (DESIGN.md `:617` says "a live view over the same TODO/agenda machinery") | M | decision 10 first | `tab-types` |

The minimum useful release is phases 0 and 1 plus `tab-rows-cols`, `tab-clipboard`, `tab-fill` and
`tab-sort-filter`: a grid that opens, edits, pastes, fills and sorts a checklist without changing a byte it wasn't
asked to change. By the sizes above that is an estimated four weeks after Track 1's `rd-surface`, most of it
parallel with the other tracks.

## 9. The spike: `tab-spike-grid`

It follows the convention of [docs/spikes/webview-embed.md](spikes/webview-embed.md): one script
(`docs/spikes/table-grid.rkt`, with `--visible` and `--nstable`), one `PASS` or `FAIL` line per check, exit 0 only
when all pass, nothing judged by looking (geometry read back from views, pixels from bitmaps or
`cacheDisplayInRect:`, focus from `firstResponder`, releases counted in `-dealloc`), the no-front process global,
two watchdogs, and a GO or NO-GO verdict with its conditions. The data is a generated 1,000,000-row table behind the
real `table-csv.rkt` index, or a stub with the same interface if the spike runs before `tab-csv`.

**A. The painted grid**

1. **Paint budget.** In a real `canvas%` at 2× (window at alpha 0, as #422), 45 × 12 visible cells of the 1 M-row
   table: `on-paint` median under 8 ms and 95th percentile under 16 ms over 200 scroll steps spread end to end.
2. **Scrolling.** Synthetic wheel events move the view by whole rows, without drift, to the last row and back.
   Live: trackpad momentum.
3. **Overlay editor.** A `panel%` subclass whose `place-children` puts an `editor-canvas%` (a one-line `text%`)
   exactly over cell (r, c): its frame matches the painted cell rectangle within 0.5 pt at 1× and 2×, after a column
   resize and after scrolling. It is above the grid in subview order, and the pixel at the cell's center is the
   editor's background.
4. **Focus and keys.** Typing "x" in the grid opens the editor holding "x"; Return commits and moves down; Tab
   commits and moves right; Escape restores the old text; afterwards `firstResponder` is the grid canvas's view
   again, and arrow keys move the selection.
5. **Menus while editing.** ⌘Z, ⌘S and ⌘C, sent through the frame while the editor has focus, reach the frame's
   key handling and run the right commands: the cell's own undo while editing, the owner's after commit.
6. **Input methods.** Marked text set programmatically through the editor view's `NSTextInputClient` commits as one
   cell edit, and nothing reaches the owner before the commit. Live with the owner: Japanese input, the accent
   pop-up, dictation.
7. **Hit-testing and selection.** Clicks, drags and ⇧-clicks map to the right cells at column boundaries, after
   resizes and at 2×; the painted selection matches the model's range (pixels read back).
8. **Goldens.** The painter on a `bitmap-dc%` at 1× and 2×, light and dark, matches committed goldens through
   `tests/ui-harness.rkt`.
9. **VoiceOver, minimum.** When the active cell moves, the canvas's view has `accessibilityLabel` "Status, Open,
   row 12" and an announcement is posted. Read back through the accessibility API; live, the owner hears it.
10. **Release.** Twenty open-and-close cycles free every canvas and editor view; neither RSS nor the Racket heap
    trends upward.

**B. `NSTableView` in a `panel%`, the comparator**

1. **Hosting.** A view-based `NSTableView` in an `NSScrollView`, a subview of the panel's client handle with
   autoresizing mask 18, follows window and split resizes exactly.
2. **Large data.** A data source over the same 1 M-row index: scrolling end to end asks only for visible cells
   (counted); frame time recorded beside A1's.
3. **Editing.** An `NSTextField` cell edits and commits through the delegate as one owner patch; Escape cancels.
4. **Rectangular selection.** A subclass tracks a mouse drag across cells and draws a 3 × 4 range. PASS if it takes
   under about 150 lines and survives scrolling and column moves; otherwise FAIL with what broke.
5. **Keys while first responder.** ⌘Z, ⌘S and ⌘D reach racket/gui's menus and keymaps while the table view has
   focus. This is the open question Track 1 shares.
6. **VoiceOver.** The native cells expose their row, column and value (read through the accessibility API).
7. **Release.** As A10, with `-dealloc` counted.

**Verdict rule.** **GO painted** if A1, A3, A4, A5, A7 and A10 pass. If A3 or A4 fails while the rest pass, it is
still GO painted, with editing in the cell bar (§5.3). A6 and A9 failing are recorded as risks, not blockers,
since racket/gui's editors elsewhere have the same limits. **GO `NSTableView`** if A1 fails and B1 to B5 and B7
pass, with B4's custom selection in the plan. **The `WKWebView` grid** comes into question only if both fail, and
then it is an owner decision (it needs a JavaScript grid, either ours or vendored, `DEVELOPMENT.md:41`).

## 10. Decisions for the owner

| # | Decision | Options | Recommendation |
|---|---|---|---|
| 1 | Owner of a table document | the file's text as a string in `table-document%` / a `text%` (`buffer%`) / a table model | the string: byte-exact by construction, 3× less memory than a `text%`, no CR problem (§2) |
| 2 | Cell anchors and staleness | `(cell row-id column-id)` with "resolve, then compare the old text" / offsets with §1's version rule | IDs: suggestions survive sorting (§2.4); this relaxes §1 item 4 for tables only |
| 3 | The grid control | painted / `NSTableView` / `WKWebView` | painted, decided by the spike's verdict rule (§9) |
| 4 | ⌘D and ⌘R in tables | Fill Down and Fill Right / leave ⌘D for a future "select next occurrence" | Fill Down and Fill Right, in the table keymap only |
| 5 | Where column-type overrides live | machine-only state / a schema file beside the CSV / nowhere (inference only) | machine-only state; a sidecar later only if asked for |
| 6 | Menus | a Table menu in place of Format for table documents / the commands in Format | a Table menu, as Numbers has; Format is absent, as for code |
| 7 | Sorting and filtering | sort rewrites the file and filter is view state / both view state / both rewrite | sort rewrites (one undo step); filter is never saved |
| 8 | `.xlsx` | import only, later / out entirely / read and write | import only, later; never written |
| 9 | Edit limit | the proposed 256 MB, read-only above / no limit / lower | set by `tab-bench`; read-only with a reason above it |
| 10 | Tables in the Library and Today view | later item `tab-library` / never | later, once types exist |
| 11 | Concordance `.dat` | later dialect / out | later dialect, after litigation features return |
| 12 | The text view | a `text%` mirror whose edits are forwarded to the owner (undo kept across both views) / a hand-over that makes a plain `buffer%` the owner while text is shown (undo history cut at each switch) | the mirror. It is the one place the proposal bends §1 item 1's "never edited on its own": a `text%` cannot refuse an edit and take it back safely, so the mirror applies the keystroke and forwards it in the same edit sequence (§5.11, risk 5) |

## 11. Risks and open questions

1. **The overlay editor in racket/gui.** Overlapping siblings, z-order and focus between two racket/gui canvases
   are unverified. Mitigation: spike A3 and A4; the cell bar is a complete fallback.
2. **Accessibility.** A painted grid is invisible to VoiceOver without help. A9's label-and-announce is a partial
   answer. `NSTableView` is the full answer at the cost of B4 and B5. Law firms can have accessibility obligations,
   so the owner should weigh this in the verdict.
3. **Memory at a million rows.** Racket CS strings use 4 bytes per character, so a 120 MB file is about 500 MB of
   string before any column is parsed. Mitigation (reserved, not scheduled): the owner holds the UTF-8 bytes, the
   index stores byte offsets, and cells are decoded on demand. Built only if `tab-bench` shows real files at that
   size.
4. **`document<%>` scope.** A cell selection is not an offset range. If Track 1's interface hardens around offsets,
   tables need an adapter or a second interface. Mitigation: the request in §2.5, made before `rd-surface` is
   built.
5. **The text-view mirror.** Forwarding from `after-insert`/`after-delete` should catch every path into a `text%`,
   but drag and drop and input methods are where that kind of mirroring usually breaks. Mitigation: the
   random-edit property test in `tab-text-view`, and the hand-over fallback of §5.11.
6. **Wrong dialect.** A comma CSV whose text is full of semicolons could be read as semicolon-separated.
   Mitigation: consistency across 100 records, the extension as a prior, and the status segment to re-read; the
   file is never rewritten by a wrong guess.
7. **Encodings on Windows.** Excel for Windows' plain "CSV" is written in the system code page. Windows-1252 covers
   Western Europe and the US; other code pages (and old Mac Roman exports) fall back to Latin-1 with a note, as
   today. Open question for the owner: whether an encoding menu (re-open as…) is wanted now or later.
8. **Cells that start with `=`, `+`, `-` or `@`.** Rackmac never evaluates them, but Excel does when a shared CSV is
   opened ("CSV injection"). Open question: a quiet marker on such cells, or nothing.
9. **How many rows a person really has.** The budgets assume closing checklists in the hundreds, privilege logs in
   the tens of thousands, and e-discovery exports up to a million rows. If the owner's files are much larger, risk
   3's reserve comes forward.

**Scripts behind the numbers** (kept in the session scratchpad, not committed): a round trip of 14 fixtures through
`buffer%`'s `load-path!`/`save-to!` and through `decode-file`/`encode-text`; a `text%` CR probe; timings of
`decode-file`, the record scan, `text%` insert, patch, undo and `get-text` at 10 k, 100 k and 1 M rows; `list-ref`
lookups as `list-box%`'s `get-cell` does them; grid painting on a 2× `bitmap-dc%`; `decode-file`'s profile;
a full field parse, sort, filter, duplicate check and body rebuild at 100 k and 1 M rows; and the projection sizes
of §7. `tab-bench` turns the relevant ones into tests.
