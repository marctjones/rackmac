# Tables: one table model, a grid editor, and serializers for CSV, TSV, Markdown and Docling

_This page names `DESIGN.md`, which was deleted on 2026-12-24: git history has it, and [DECISIONS.md](DECISIONS.md), "Carried over", has what Marc decided in it._

_Proposal for the owner, 2026-10-17. Track 4 of the reorganized work, design only: no app code changes with this
document. It builds on DESIGN.md §1 "Shared foundations" (approved 2026-10-17, commit db866ab), and on Track 0 as
built (commits 684262e and e67ec8f, now on `main`: the codec, `document<%>`, anchors, `decode-text`). Track 2
agreed on 2026-10-17 to build Docling table editing on this model (§2.5). It has the shape of
[MARKDOWN-DESIGN.md](MARKDOWN-DESIGN.md): decisions, measured facts, work items with sizes and acceptance criteria,
PASS/FAIL spike checks, open questions. Measurements are from this session on macOS 27.0.1, Apple M5, Racket 9.3
CS, headless (scripts summarized at the end). Numbers that are estimates rather than measurements say so. Owner
decision recorded here: a generic table model owns a table, and every file format is a serializer of it (§0).
Decisions still open are in §10._

## Status 2026-12-10, after `tab-codec` and the first `tab-grid`

_A CSV, TSV or `.tab` file now opens in a grid. Built on branch `claude/tab-grid-9f3b70` (not pushed or merged). It was
tested with no person at a window: every check below that says "tested" ran headless against the real
`NSTableView` in a hidden window with `RACKMAC_NO_FRONT=1`, and none used the keyboard or mouse._

**What was built** (tests in `tests/table-codec-test.rkt`, `table-document-test.rkt`, `table-grid-test.rkt`):

| Module | What it does |
|---|---|
| `rackmac/table-codec.rkt` | `open-table-bytes` (bytes → table, encoding, or why it is not a table) and `table->file-bytes`, `rebase-table!`. Uses `decode-text`, not `decode-file`, so line endings stay as the file has them. Tested byte-identical open → save for all 16 corpus files (UTF-8, BOM, UTF-16LE, Windows-1252, CR, CRLF, mixed, ragged, no final newline) and after a save. |
| `rackmac/table-document.rkt` | `table-document%` (`document-view<%>`): rectangular selection with an active cell, every edit as one `ops.rkt` operation and one undo step, Excel's clipboard (TSV with quoting, a block pastes as a block and grows the table, one value fills a range), Find over the tab-separated projection, Save (`file-bytes` has no side effects; `note-saved!` rebases after the write). No Cocoa. |
| `rackmac/table-view.rkt` | the grid: `NSTableView` in an `NSScrollView`, columns A, B, C…, a row-number gutter, header row in a medium weight, banded rows, cell selection painted by a subclass (B4), arrow, ⇧-arrow, ⌘-arrow, Tab, Return, Delete and type-to-replace keys (§5.2), editing in a cell (B3) committing as one undo step, click on a column letter or row number selects it; command keys go to Rackmac's keymaps (B5, as `docx-view.rkt`). |
| `rackmac/lang-table.rkt` | `table-mode` (`*.csv`, `*.tsv`, `*.tab`), the codec, the **Table** menu (Insert Row Above/Below, Delete Rows, Move Rows Up/Down (⌥↑, ⌥↓), Insert Column Left/Right, Delete Columns, Move Column Left/Right, Sort A to Z / Z to A by the active column, First Row Is Header, Clear Contents), a status segment ("4 rows · 3 columns" or "12 cells selected"). Table has no Format menu. |
| shared files | `document-kind.rkt` (`table-document?`, kind `table`), `frame.rkt` (`"Table"` in `menu-titles`), `app.rkt` (requires `lang-table.rkt`). |

**Found by driving the real handlers** (`tests/table-grid-test.rkt` sends synthetic `NSEvent`s to the subclass's own `keyDown:`,
`mouseDown:` and `mouseDragged:` and forces a draw): a selector call with a wrong argument type (the guard that was added to
choose the table style) stopped the grid from being made at all; `NSTableView`'s default inset style put the first column 10 pt in, so
the gutter could not be hit at its left edge (the grid now sets the plain style); Replace All wrote the whole projection back and
mangled a table until `insert` and `delete` honoured their offset ranges (a replace inside one cell edits that cell's text; Replace All
sets the cells that differ in one undo step when the text still has the table's shape, and says so and changes nothing when it does not); an
Escape sends no end-of-edit to the delegate (spike B3), which left the grid believing it was still editing, so it now also hears the
field editor's `cancelOperation:` and checks the native editor before it starts an edit. Handlers decide synchronously and queue
their effect, as `docx-view.rkt` does.

**The refusals of §3.3**: a NUL byte opens as read-only text (Track 0's rule); a quote that never closes opens as editable
text with the sentence of §3.3 in the tab's `file-note` and the message line; a `PK` zip named `.csv` opens read-only with
"This file is an Excel workbook named .csv…"; larger than `table-edit-limit` (256 MB for now) opens read-only. An empty file opens as editable text (a grid needs one row). Not done: the
Excel owner-file note, the Import button, View ▸ Show as Table (the unclosed-quote sentence therefore says to close and open the file again; the
older `formats.rkt` sentence still says Show as Table).

**Decisions made while building** (say if one is wrong):
- **Command names are `grid-…`**, not `table-…`: `rackmac/md-tables.rkt` already owns `table-insert-row-above` and the rest, and a duplicate name
  silently replaced the Format menu's items (found by `menu-snapshot-test`).
- **The header row is shown as a body row in bold**, and columns are lettered A, B, C: the first row's text is data, as in Excel, and a header
  row's text is never lost or renamed. First Row Is Header decides only the bold and whether Sort keeps it on top.
- **The tab's own text is derived at load and after Save**, not on every edit (a million rows would cost a million cells per keystroke).
  Word count and Library indexing therefore see the saved table, not the unsaved one.
- **⌥↑ ⌥↓ are bound in `table-mode`'s keymap by name** (as Docling does), since the global map already has them for Move Line.
- **Insert Row/Column inserts as many as are selected** (Excel's rule), and the new rows are selected.

**Not built** (each is a named work item): `tab-cell-edit`'s cell bar and ⌘Return, `tab-text-view` (Show as Text), `tab-bench` (the edit
limit is a guess; no 100 k or 1 M timing of the real grid was taken), `tab-fill` (⌘D, ⌘R), `tab-find` (scope and Whole Cell),
`tab-sort-filter` (Sort Rows… with two keys, Filter), `tab-dedupe`, `tab-split-merge`, `tab-types`, `tab-hosts`, and from `tab-clipboard`
the HTML pasteboard writer and pasting Excel's rich ranges (plain TSV paste works). Merged cells are not drawn: the model has them for
Docling, B4's overlay views are not ported. Column widths are not remembered. Save As, Export and the Save As loss sheet (`save-table-as!`
exists) have no command. The status bar's encoding and line-ending segments show the file's values.

**Needs a person at a real window** (none was done; B5 still gates the grid choice):
1. B5: with the grid focused in a foreground app press ⌘Z, ⌘S, ⌘C, ⌘V, ⌘F: they must reach the menu commands (the grid forwards through the keymaps; the native key-equivalent pass was never run).
2. Click a cell, shift-click, drag a rectangle, click a column letter and a row number: the painted selection must match; a double-click edits.
3. Type over a cell: the first character must replace the text, the caret must stay after it, and Return, Tab, ⇧Tab and Escape must commit, move and cancel. (Tested only through `edit-ended!`, which is what the field's delegate calls.)
4. Input methods (Japanese Hiragana, the accent pop-up, dictation) in a cell.
5. Arrow keys while a cell is being edited must move the caret, not the selection.
6. Scrolling a 100 k and a 1 M-row file with a trackpad; the open time of a 100 MB file (`tab-bench`).
7. Light and dark appearance: the accent selection, the ring, the bold header row, the gutter's grey.
8. VoiceOver reading a cell's column, row and value.
9. Window resize and split resize; many tabs opened and closed (memory; the views are freed in the test).
10. ⌘C, ⌘V and ⌘Z while a cell is being edited (they should act on the cell's text, then on the table).
11. Open a real Excel and a Google Sheets CSV (#467).

_Cost not measured:_ opening a file scans every record and copies the whole table into the tab's derived text, so a very large file opens slowly until `tab-bench` and a lazy mirror.

## Status and next steps (2026-12-08, after `tab-delimited`, `tab-docling`, `tab-markdown` and `tab-formats`)

_(Written before the status above.) Phase 0 is built, on branch `claude/bold-lederberg-bfad68` (one commit per issue, `main` merged in, not pushed): the model, the three
readers and writers, and the registry. No grid, document or menu exists yet: `tab-codec` and `tab-grid` are next. New
files only, apart from one existing file noted below. The 2026-10-21 section after this one is kept for the model's API
and its gotchas._

**What was built** (modules under `rackmac/table/`, tests under `tests/table-*-test.rkt`):

| Issue | Commit | Module | What it does |
|---|---|---|---|
| #469 `tab-delimited` | `9a35777` | `delimited.rkt` | `read-delimited text` → `(values table problem)`; `write-delimited t` → `(values text slice)`; `sniff-dialect`; `dialect` (delimiter, quote, style `minimal`/`all`/`text`/`mixed`); `delimited-source` for `table-rebase!` |
| #470 `tab-docling` | `db3b2e6` | `docling.rkt` | `read-docling-table doc i`, `docling-table->jdoc t doc` (the table put back in its document), `table->docling-jdoc t` (Save As Docling's minimal document) |
| #471 `tab-markdown` | `e27ed54` | `markdown.rkt`, and `rackmac/md-table-model.rkt` | `read-markdown-table text`, `write-markdown-table t`, `markdown-table` and `markdown-table-parts` over lists of cell strings; `render-table` moved here and is re-exported |
| #472 `tab-formats` | `390f1bf` | `formats.rkt` | the registry (`csv`, `tsv`, `semicolon`, `markdown`, `docling`), capabilities of §3.2, `format-losses`, `loss-message`, `export-table`, `save-table-as!`, `read-format`, `write-format`, `format-for-path` |

**Decisions made while building** (each is the smallest reading of §2.3, §3.2–3.5; say if one is wrong):
- **Delimited.** A quote opens a quoted field only at the start of a field; a quote in the middle is a character. The
  scan counts delimiters outside quotes per record, so the table is as wide as the widest record (ragged rows read
  empty and are not padded when written unless edited into the gap). A cell's `extra` is `(token . text)`; a line break
  inside a cell reads as `\n` and is written with `'cell-eol` (the file's own, else the majority). The table's meta has
  `'dialect`, `'eol` (majority), `'final-eol` (`""` for none) and `'cell-eol`. The first row is a header by default
  (`#:header-rows 1`). An unclosed quote returns the table anyway (the rest of the text is the last record) with an
  `unclosed-quote` (line and position); the sentence of §3.3 is built in `formats.rkt`. Measured: a 100,000-record scan
  takes about 42 ms best of three on a machine with load average 94 (the test allows 150 ms).
- **Docling.** Rows are given directly. Each cell keeps its whole JSON object and its place in `table_cells` in a
  `dextra`; cells are written in the order read, new ones after them in grid order; `text`, offsets, spans and flags
  are set only where they differ, so key order and number lexemes stay. A slot no cell covers is kept as an empty cell
  marked `'uncovered`, written as no cell, with the class's empty cell in `grid`. New cells take the class's field order;
  a new cell in a header row is a `column_header`. Cells that overlap or lack offsets are kept in meta `'docling-lost`
  and written back as they were. A cell with a `ref` key is listed in `'docling-rich` for a host to show read-only.
  The caption is meta `'caption`; editing it writes the text item `captions` points to.
- **Markdown.** The model's cell text is decoded (`\|` → `|`, `<br>` → a line break); the source is kept in the cell and
  written back while the text is unchanged. A table read from text and unchanged since is written as the text it was
  read from; any edit writes the canonical, aligned form (what Tab already does in a note).
- **Formats.** Extras are format-specific, so every writer trusts only its own (the Markdown one has its own struct;
  the delimited one checks the source's tag). `csv` keeps a semicolon file's semicolons; `tsv` and `semicolon` force
  theirs. `save-table-as!` refuses a lossy save unless `#:confirm` is given and returns true; it rebases a lossless
  save in a delimited format (and sets meta `'dialect` through `op:set-meta` when the dialect changed, which bumps the
  version); a lossy one is not rebased, and the host reads the file's text back with `read-format`. `export-table`
  never touches the table.
- **The one existing file changed:** `rackmac/md-table-model.rkt` (the issue's scope). Its row and column commands and
  Sort Table by Column now run `table/ops.rkt` on the generic model; every signature is the same and
  `tests/md-tables-test.rkt` and `tests/paste-table-test.rkt` are unchanged and green. Sort now compares like the
  model (digit runs by value, case ignored, blanks last), so "PRIV-9" sorts before "PRIV-10" in a note, and the
  second run reverses it. `tab-hosts` can now call the same operations.

**Not settled.** docling-core is not installed on the machine this was built on, so §3.4's two questions are open:
- How docling-core fills a `grid` slot no cell covers. `tests/table-docling-test.rkt` has a probe that removes a cell
  from the 3 × 3 table, loads it with docling-core and compares that slot with what the writer assumes; it runs when
  `docling-core` imports and says so once when it does not. **Run it once** (`pip install docling-core`, then
  `raco test tests/table-docling-test.rkt`); a failure names what to change (`new-cell-obj`'s use for an uncovered slot).
- Whether docling-core writes rich table cells. No corpus file has one, so nothing can probe it.
- The oracle also checks every Docling file the tests write (untouched, edited, rows and columns added, a merge
  shrunk, a caption edited, Save As); those checks were skipped here too.

**Owner-only checks, still open** (none is done; this track cannot do them):
- [ ] #466: the grid's live checks, B5 first (native key pass of an `NSTableView`; the grid choice is provisional on it),
      then A2–A7 and A9 as the spike's write-up lists.
- [ ] #467: Excel and Sheets files for `tests/data/tabular/real/` (the line-break question for Excel; the byte order mark).
- [ ] Run the docling-core probe above.

**Next:** `tab-codec` (S, Track 0's codec and `table-mode`), `tab-grid` (L, on `NSTableView`) and the rest of phase 1.
`dl-table-edit` (Track 2) can start: `docling.rkt` reads and writes the table of a `jdoc` and `table-copy` plus
`apply-op!` edits it. `tab-bench`'s edit limit and cell-cache eviction are still open. The old tracks board was not edited
(the lead's); its Track 4 row should say phase 0 is built.

_Earlier status:_

### Status 2026-10-21, after `tab-model`

_For the session that continues this work from `main`. The spike, the corpus and `tab-model` (the model and its
operations) are done; no reader, serializer or UI exists yet._

**`tab-model` (#468), built 2026-10-21** on branch `claude/fervent-ptolemy-7b9720`: `rackmac/table/model.rkt`,
`rackmac/table/ops.rkt`, `tests/table-model-test.rkt`, `tests/table-ops-test.rkt` (the property tests and the
1 M-row timing), `tests/table-helpers.rkt` (toy tables and random tables). Commit `5e28825` (code and tests), then this section. The first commit had 43 new tests; the rebase below added 4 (47). No change to any other test. What it decided, beyond §2:

- **One mutable table, one implementation.** `apply-op! table op` changes the table in place and returns
  `(values inverse change)`; an operation fits only the state it was built on (positions are positions in that
  state). A Docling host builds ops on `table-copy` and keeps whichever table it likes; a copy shares the row
  structs (immutable) and the id counters, so ids stay unique across copies and a row keeps its id when the snip is
  replaced. Redo is the inverse of the inverse.
- **Version is monotonic and every apply is logged, undo and redo included** (`document<%>`'s `edit-version`
  "changes with every edit"; `buffer%` does the same). `table-changes-since v` returns the `change`s after `v`
  (rows and columns touched, `structure?` when the grid must lay out again), or `#f` if `v` is older than the log
  (the last 8,192). "Modified since save" is the host's: save records a version.
- **Rows are immutable structs** `(id src start end term cache extras edited? layout)`. `src` is a shared `source`
  (the text as read, the reader's `parse`, and a `tag` naming the format and dialect), so a row's provenance can
  never be stale: undo puts the old struct back. An edited row keeps its slice and gets `edited?`; a sorted or moved
  row is the same struct. `(row-verbatim? t r)` says a row may be written as its slice: it has one, is unedited, and
  its `layout` is the table's columns exactly. A writer must also compare `source-tag` with the format it writes.
- **The column map is each row's `layout`** (column id → index into the row's parsed cells, a hasheqv shared by the
  rows read together); the `columns` vector holds only ids and properties. A column the layout lacks reads from the
  row's `extras` (column id → cell), then empty. Column operations never touch or parse a row; a deleted column is
  only hidden, so undo brings it back whole. A cell past the end of a ragged row reads as the empty cell.
- **`cell-extra` is opaque to the model** and survives a text edit. The delimited reader should keep `(token . text)`
  (the token as written, the text it decoded to) and a writer uses the token only while the text is unchanged;
  Docling keeps the cell's JSON object there. Flags are `cell-column-header?`, `-row-header?`, `-row-section?`.
- **Operations** (`op:` builders; every one has an exact inverse): `set-cells` (string or cell per `(row col value)`),
  `insert-rows` (`#:texts`), `delete-rows`, `move-rows`, `sort-rows` (stable, keys `(col 'ascending|'descending
  [compare])`, blanks last, header never moved, `natural-compare` by default), `insert-columns`, `delete-columns`,
  `move-columns`, `set-header-rows`, `set-column-props` (type, align, choices, date format), `set-merges`,
  `set-meta`/`remove-meta`, `split-column`, `merge-columns`, and `compose` (many edits, one step) and `sequence`
  (steps built one from the other). Builders refuse with a reason fit to show (`exn:fail:table-refused`, or `try-op`
  → `refusal`): a sort or move through a cell merged across rows, a move across the header's edge, split or merge
  of a column a merge crosses.
- **Merges (§5.7)**: inserting inside a merge grows it, next to it shifts it; deleting shrinks it and drops it at one
  slot or none; deleting its first row or column moves its cell to the next slot it covers; a merge of one line goes
  with its line through a sort or move. Rows inserted inside the header are header rows. The merge list before and
  after is in the operation, so no inverse computes anything.
- **Anchors**: `make-cell-ref t row col [offset]` gives `(cell-ref locator text)`, the locator exactly
  `((row-id . column-id) . offset)`. `resolve-cell-ref` returns a `cell-pos`, or `'row-deleted`, `'column-deleted`
  or `'text-changed` (decision 2: resolve the ids, compare the old text); `resolve-cell-locator` checks ids only.
  `table-document%` wraps these; the model does not require `document.rkt`.

**The model's API for `tab-delimited`** (and for Track 2's `dl-table-edit`):
- Read: `(source text parse tag)` with `parse : text start end → (vectorof cell)` (cells' `extra` as above), then
  `(make-table #:rows (list (lazy-row src start end term) ...) #:columns n #:header-rows h #:meta (hasheq ...))`;
  cell i of every row is column i, with ids 0..n-1. `term` is the row's own terminator, `#f` for a last row that had none. Put the table's
  majority and final line endings in `#:meta` (`'eol`, `'final-eol`): the model keeps them, a writer reads them.
  Rows given directly, as Docling's and Markdown's readers will, are a `(vector cell ...)` in the list; merges go in
  `#:merges`, and the ids of rows and columns are 0, 1, 2 ... in order.
- Write: for each row position `(table-row t i)`: `(and (row-verbatim? t r) (equal? (source-tag (row-src r))
  my-tag))` → the slice `(substring (source-text (row-src r)) (row-start r) (row-end r))`
  plus `(row-term r)` (or `'eol` when `#f`; the last row takes `'final-eol`); otherwise cells by `(table-cell t i c)`.
- Dl-table-edit: `(table-copy t)`, `op:...`, `apply-op!`, then read the result with `table-cell`,
  `table-merges`, `table-header-rows` and the cells' flags and `extra`.
- **After a save (Save, Save As, Export that rebinds): `(table-rebase! t (source new-text parse tag) slice)`**, with
  `(slice i) → (values start end term)`, the slice of the new text that row position `i` was written as. The writer
  records these as it writes (every row's slice and terminator, the last row's `term` #f when it has none) and
  passes the new `source`, so `tab-delimited`'s writer returns `(values bytes-or-text slice)` and `tab-formats` calls
  `table-rebase!` once the write succeeded, same format or not. Afterwards every row is unedited, verbatim in the
  format just written, and its layout is the columns as written: a column added since the read is now part of the
  source, and the next save of an untouched table writes the same bytes. It is not an operation: the version and the
  log stay (the content is unchanged), and `table-content` (texts and structure, no provenance) is equal before and
  after. Undo across a rebase works: an inverse holds the old rows, each with its own source and layout, and cells of
  a column that is out of the table but that undo can bring back are carried into the rebased rows' `extras`.
  Cells' flags and `extra` are those of the new reading, so a host that keeps them (Docling) does not rebase.
  Call it only for a table that was written in full; it replaces every row struct (69 ms at a million rows, measured).
- Measured on this Mac (quiet): at 1,000,000 lazy rows a cell edit and its undo are each under 0.01 ms (the test's
  budget is 15 ms, CI's 3x margin on §8's 5 ms), a row insert in the middle about 1 ms.

**Gotchas from `tab-model`.**
- `set-cells` at a covered slot of a merge is allowed; keeping the grid from doing it is the grid's job.
- `merge-columns` joins the header rows' names too (the first column keeps the joined text), so Split then Merge with
  the same separator is the identity for the body only; the header becomes "Name 1; Name 2".
- Parsed cells are cached per row and never evicted; at a million rows that is the memory risk 3 describes. An
  eviction policy belongs in `tab-bench` if it shows up.
- The toy parser in `tests/table-helpers.rkt` splits on commas without quoting, so test data with a comma in a cell
  is two cells.
- Redo is not a separate stack: the host keeps the inverse that `apply-op!` returned for an undo.

**Next for Track 4** (as below): `tab-delimited`, `tab-docling` and `tab-markdown` can start now, in parallel (they
share nothing but the model); then `tab-formats`; Track 2's `dl-table-edit` can start once `tab-docling` exists.

_Earlier status, 2026-10-17, after the spike:_

**Owner decisions (2026-10-21).** The owner **approved this design** (§10's decisions 2–13 and 15) and its ownership
rows (§2.7), which are now in DESIGN.md §1. **Grid: `NSTableView`, provisional** on B5's native key pass in the live
checks (#466, the owner's, at the keyboard); `tab-grid` is built on it, and the painted grid stays the fallback if B5
fails. **Windows-1252** replaces Latin-1 for non-UTF-8 files with bytes 0x80–0x9F (§2.7 request d; Track 0's #434).
`tab-model` (#468) and the other phase 0 items can start now. Still the owner's: the live checks (#466) and the Excel
and Sheets files (#467).

**Done.**
- The design, in three commits on `tabular-mode-design` (229d816 first draft, superseded; 50ddf70 the revision for the
  owner's decision of one table model, formats as serializers, Docling tables as a host; e08a262 the agreements),
  merged to `main` at `d7e63d3`.
- `tab-spike-grid`, on branch `claude/busy-haibt-e86c45` (Track 4's second session): the old spike `table-grid.rkt`
  (f561da4 the painted grid A1, A2, A7, A8; 404fb47 A3–A6, A9, A10; f221e32 the `NSTableView` comparator B1–B7 and the
  verdict line; cf9ebb4 an offscreen-bitmap variant of A1; 3caef80 the write-up the old spike `table-grid.md`).
  **19 PASS, 1 FAIL (A1), 8 NOT RUN. Verdict by §9's rule: GO `NSTableView`, provisional on B5's native key pass** (§9, "Result"; the
  write-up has the numbers and "What the rule does not see"). The choice between the grids is the owner's.
- `tab-corpus`, same branch (4bdeeef): `tests/data/tabular/` with two real Numbers 14.4 exports and fourteen synthetic
  shapes. It answers the line-break question for Numbers and not for Excel (§3.1). Excel is not on the development
  Mac and Google Sheets needs the owner's account, so those files are missing; the README says how to add them.

**Next, in order** (sizes as in §8). The first three wait on the owner; none of them is started.
1. **The owner's decision on the grid** (§10, decision 3), after the live checks of `table-grid.md` (B5 gates the verdict;
   A4, A5 and A7 decide whether the painted grid stays viable; A2, A3, A6 and A9 are its other risks). `tab-grid`'s shape depends on it.
2. **Approval of this design** (§10's decisions 2–13 and 15), the ownership rows of §2.7 for DESIGN.md §1, and
   **Windows-1252** (§2.7, request d).
3. **Excel and Sheets files for `tests/data/tabular/real/`** (README), to answer the line-break question for Excel and to
   check the UTF-8 byte order mark and the "Unicode Text" shape.
4. `tab-model` (L), then `tab-delimited` (M), `tab-docling` (M) and `tab-markdown` (M), then `tab-formats` (S).
   `tab-model` and `tab-docling` must exist before Track 2 starts `dl-table-edit`. `tab-delimited` should take its
   acceptance files from `tests/data/tabular/` (the Numbers shape is now a real fixture).
5. Phase 1: `tab-codec` (S) and `tab-grid` (L) after phase 0; `tab-surface` (M) needs Track 1's `rd-surface`;
   `tab-cell-edit` (M), `tab-text-view` (M) and `tab-bench` (S) follow it.
6. Phase 2, the commands: `tab-rows-cols`, `tab-clipboard`, `tab-fill`, `tab-sort-filter`, then `tab-find`,
   `tab-dedupe`, `tab-split-merge`, `tab-types` and `tab-hosts`.

**Blocked on the owner:** only the live checks (#466) and the Excel and Sheets files (#467); the design, the grid
choice (provisional), Windows-1252 and the ownership rows were decided on 2026-10-21 (above).

**Where the other tracks stand** (unchanged): Track 0's code is on `main` (684262e, e67ec8f); only Windows-1252 waits.
Track 2 agreed to build `dl-table-edit` on `table/model.rkt` and `table/ops.rkt` (§2.7); Tracks 1 and 3 were asked and
have not answered (§2.7).

**Gotchas.**
- **Compile before testing.** Run `raco make` over the changed modules before `raco test` (DEVELOPMENT.md's "Run
  everything" line). New `rackmac/table/*.rkt` files must be added to that `raco make` list.
- **`document<%>` selections are cell ranges.** `document<%>` is offset-based; a table's positions are offsets into its
  `document-text`, the cells tab-separated with a line per row. A rectangular cell selection is not a contiguous
  offset range there, so the grid keeps the cell range itself and answers `copy` and `find-string` in cell terms.
- **A `text%` turns every CR into a line break.** Nothing that must keep a file's bytes may pass through one (§2.1).
- **Numbers writes the shape §3.1's one failing row describes:** CRLF between records, a bare LF inside a quoted
  cell, no byte order mark, no final line ending, and a narrow no-break space (U+202F) before "PM" in dates.
- **The spike's findings for the grid** (details in the old spike `table-grid.md`). Painted: `[line-count 1]` makes an
  `editor-canvas%` 26 pt tall at least; a panel lays out again only after `change-children`; wheel notches arrive as
  `key-event%` with `'wheel-down`/`'wheel-up`; racket/gui's views implement the older `NSTextInput` protocol; a
  painted frame costs about 10 ms whatever changed. Native: a plain `NSTableView` passes no key to racket/gui, so
  `keyDown:` must forward command keys; merged cells are overlay views, because the table's own `drawRect:` is painted
  under its row views; `controlTextDidEndEditing:` goes to the text field's delegate; an unrecognized selector sent
  through the FFI aborts the process (guard with `respondsToSelector:`); a global table keyed by view address must be
  cleared on close, or the frame lives on.
- **Timings move by a factor of two with the machine's load** (other sessions share it). Run the spike more than once.
- **The scratch scripts behind §1.3's numbers are not saved.** The list at the end of §11 says what each one did, and
  `tab-bench` and `tab-docling` rebuild them as tests.

## 0. The short version

People use Excel to bulk-edit CSV files and to keep tracking lists. Lawyers keep closing checklists, issues lists,
exhibit lists, privilege logs, contact lists and signature-packet trackers (DESIGN.md (git history)`:617`, `:619`,
`:626`). Rackmac should open a `.csv` or `.tsv` file as a grid with the editing those lists need: sort and filter,
find and replace in a column, fill down, typing into many cells at once, column operations, removing duplicates,
simple column types, pasting a range from a spreadsheet, a plain-text view, and good performance on large files. It
calculates nothing.

Today a `.csv` file opens as Plain Text: no Language matches `*.csv`, so `load-path!` falls back to `text-mode`
([rackmac/buffer.rkt](../rackmac/buffer.rkt)`:201`). That means the serif Prose style, wrapped lines, and 2.4 s to
open a 100,000-row file (§1.3). The Library already lists `.csv` files
([rackmac/library/sidebar.rkt](../rackmac/library/sidebar.rkt)`:50`). This proposal supersedes the old re-plan's `lang-more`
line for `.csv` (the old re-plan, line 188).

**Owner decision (2026-10-17).** A table is a generic table model, not a CSV file held in a buffer. Saving in
another format is a serializer of that model, not a conversion. The model works with Docling tables.

What follows from that decision, as proposed:

1. **One table model, `rackmac/table/`, used by three hosts.**
   - In a **table document** (`.csv`, `.tsv`, `.tab`) the model is the owner.
   - In a **Docling document** the model is a value carried by the table snip. Track 2's `text%` stays the owner,
     and an edit replaces the snip, as Track 2's other edits do.
   - In a **note** a pipe table is read into a model value for the grid and written back as one patch to the
     note's text.

   The model is a rectangular grid of text cells, with merged cells, header flags on cells, and column metadata
   (§2).
2. **Every format is a serializer with declared capabilities.** The formats are delimited text (CSV, TSV,
   semicolon), a Markdown pipe table, and Docling. A Docling serializer writes either a whole DoclingDocument with
   one table, or a table item's `data` inside a Docling document. Save As… writes the same document in another
   format and binds it to the new file. Export… writes a copy. If the target format can't hold something the table
   uses, such as merged cells in CSV, the save asks first and lists what will be lost (§3).
3. **Byte-exact round trips come from provenance.** Every row remembers the slice of the file's text it was read
   from, including its own line ending. An untouched row is written back verbatim. An edited row writes its
   untouched cells' original tokens and passes only the edited cells through the quoting rule. So even a file that
   mixes line endings comes back identical. That fixes the one shape today's path fails (§3.1). Track 2's Docling
   reader does the same with JSON lexemes.
4. **The grid is a painted `canvas%`,** in the same style as the sidebar's `bench-list%`, with an in-cell editor.
   An `NSTableView` hosted through the FFI is the measured alternative, and `WKWebView` is the fallback only. One
   spike with a verdict rule decides (§4, §9).
5. **Sorting rewrites the table (one undo step). Filtering is view state and is never saved** (§5.4).
6. **A column type is a way of showing text, not a different value.** Types are inferred on open (§5.9).
7. **A cell's anchor fits Track 0's form for model-owned documents.** It is `((row-id . column-id) . offset)`.
   Only a relaxed staleness rule needs a decision (§2.6).
8. **Out of scope: formulas, charts, multiple sheets, and cell formatting.** `.xlsx` import comes later.
   Rackmac never saves over a workbook it imported (§1.2).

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
| Saving in another format | Save As… CSV, TSV, Markdown or Docling: the same table, written by that format's serializer | §3 |
| Docling tables | edit a table inside a Docling document with the same model and operations; save a table as Docling; copy a Docling document's table into a new table document | §2.5, §3.4 |
| The assistant | reads the table in a compact projection, proposes cell edits as anchored suggestions | §7 |

### 1.2 Out of scope

- **Formulas and calculation.** Nothing is evaluated: a cell that starts with `=` is text. The Rackorg idea of
  evaluated table formulas (DESIGN.md (git history)`:466`, `#+TBLFM:`) stays a separate, later idea and does not
  enter this model.
- **Charts, multiple sheets, cell formatting** (fonts, fills, borders, number formats), **pivot tables,
  conditional formatting, macros.** The model holds one table of text cells. Merged cells are held, because
  Docling tables have them, but creating merges is out of scope (Track 2's rule for Docling, "spans are kept and
  are not created").
- **Saving over an imported workbook.** That would drop the other sheets, formatting and formulas that Rackmac
  never read. An `.xlsx` serializer that writes a **new** single-sheet workbook is just another serializer, and is
  left for later (decision 8).
- **`.xlsx` reading: later** (`tab-xlsx-import`, §8). File > Import… asks which sheet and fills a new table
  document. Cells take their cached values (formulas are not recomputed), dates are converted from serial numbers
  using the workbook's 1900 or 1904 epoch and `styles.xml` formats, and merged ranges become the model's merged
  cells. The reading needs only base Racket (`file/unzip` and the `xml` collection). If Track 1's `rackmac-docx`
  exports its OPC package reader, that is reused. `.numbers` is out: it is a proprietary format, so people export
  CSV from Numbers.
- **Later delimited dialects:** Concordance and Relativity `.dat` load files (delimiter DC4 `\x14`, quote `þ`, `®`
  for a line break in a field). They matter for litigation, which DESIGN.md (git history)`:627` deprioritizes.
  A dialect is data in the delimited reader, so this is a small item (`tab-dat`).

### 1.3 Measured: today's open path on CSV files

The generated privilege-log file has 7 columns, about 120 bytes per row, quoted fields with commas, and a line
break inside one cell in every hundred rows. The figures are on `main` (db866ab).

| Rows | File | `decode-file` | `text%` insert (no undo) | Memory, `text%` + string | `buffer%` `load-path!` |
|---|---|---|---|---|---|
| 10,000 | 1.2 MB | 106 ms | 136 ms | +14 MB | 247 ms |
| 100,000 | 11.6 MB | 1,206 ms | 1,496 ms | +140 MB | 2,367 ms |
| 1,000,000 | 116 MB | 9,928 ms | 13,198 ms | +1,390 MB | not run |

A Racket CS string costs 4 bytes per character, so the decoded string alone is about 46 MB at 100,000 rows and
about 465 MB at a million. A `text%` costs roughly twice that again on top of the string.

Most of `decode-file`'s time on `main` is line-ending bookkeeping. Profiled on an 11.3 MB file:

| Step ([rackmac/fileio.rkt](../rackmac/fileio.rkt)) | Time |
|---|---|
| NUL scan (`:83`) | 12–13 ms |
| `bytes->string/utf-8` | 27–36 ms |
| `detect-eol`, three `regexp-match-positions*` passes (`:57`) | 561–724 ms |
| `normalize-eol`, `regexp-replace*` (`:68`), even when the file has no CR | 183–210 ms |
| the same counts in one pass with `in-string` | 14 ms |

Track 0 has since fixed both on `docling-mode`, now merged to `main`. 684262e counts line endings in one pass, and e67ec8f skips the
normalization pass when the text has no CR and makes it one pass otherwise. Track 2 reports `decode-file` on 11 MB
of CSV-like text at 0.10 s with LF and 0.27 s with CRLF, about ten times faster than the 1.2 s above. Those are
their measurements, not re-run here.

## 2. The table model and who owns what

### 2.1 The decision, and what the first draft taught

The first draft of this proposal made the CSV file's text the owner, because that makes "open and save with no
edits gives an identical file" structural. The owner chose a model instead: formats are serializers, and Docling
tables share the model. Two things carry over from the first draft:

- **Not a `text%`.** A `text%` turns every carriage return into a line break (inserting `"a\r\nb\rc"` gives back
  `"a\n\nb\nc"`). It also costs about twice the string's memory, and 13 s to fill at a million rows (§1.3). The
  model holds the file's text as an immutable Racket string, and rows refer to slices of it.
- **Byte-exactness must be kept on purpose.** Provenance (§2.3) is the way, which is the rule Track 2's Docling
  reader already follows for JSON: keep each value's source lexeme, and write untouched values back verbatim
  (DOCLING-MODE-DESIGN §1.3).

A table document is therefore a model-owned kind in §1 item 1's sense, like `.docx`. The DESIGN.md §1 rule holds
as stated: one owner, undo with the owner, and everything else (the grid, the text view, the file in any format)
derived from it.

### 2.2 The model

`rackmac/table/model.rkt` is pure Racket with no GUI, like `rackmac/docling/model.rkt`.

| Part | Holds | Why |
|---|---|---|
| `table` | rows (a growable vector), columns (a vector), `header-rows` (how many leading rows are a header: 0 or 1 for CSV, any number for Docling), merges, table metadata, `source`, `version` | the one object every host holds |
| row | a session-only `id`, its `provenance` (§2.3), and its cells: parsed on demand from the provenance and cached, or held directly once edited | a million rows cost a vector of small records, not a million parsed rows |
| cell | `text` (always a string; a line break inside it is `\n`), flags `column-header`, `row-header` and `row-section` (Docling's three), and `extra`, the format-specific fields kept for writing back (Docling's `bbox`, `fillable`, unknown keys; the original token for delimited text) | Docling's flags and preserved fields fit without a Docling-only model |
| merges | `(merge row col row-span col-span)` over the grid; the covered slots hold no cell | Docling tables span cells (§3.4); CSV never produces one |
| column | a session-only `id`, `type` (§5.9), alignment (Markdown's `:--:`), choices, date format | what a serializer or a view needs to know about a column |
| table metadata | `caption` (Docling's caption text when one exists), `orientation` (Docling's `rot_0`), dialect (§3.3) | carried so the same format writes them back |

Values are always text. A type changes how a column is shown, compared and edited, never what is stored.

### 2.3 Provenance: how byte-exactness survives a model

A reader records, for every row, where it came from: a slice `(start . end)` of `source` (the decoded file text,
**before** line-ending normalization), and the row's own terminator (LF, CRLF, CR or none). That costs one fixnum
pair and one byte per row. Writing in the **same format and dialect** follows four rules:

1. An untouched row is written as its slice plus its own terminator, verbatim.
2. An edited row is re-tokenized from its slice. Each untouched cell's original token is written as it was, with
   its quoting, its spaces, and any line breaks inside it. Only edited cells pass through the dialect's quoting
   rule (§3.3).
3. A moved or sorted row is still untouched, so it is written verbatim in its new place. The table's final line
   ending (present, absent or doubled) is a table property, so moving the last row doesn't move it.
4. A new row uses the table's majority line ending.

Writing in **another format or dialect** ignores provenance and writes every cell fresh, which is what a
serializer is. After a successful Save As, the writer reports the slices of the text it just wrote, so the next
save of an unchanged row is verbatim again.

This replaces the first draft's two-class line-ending scheme. Because each row keeps its own ending, a file that
mixes LF and CRLF line by line round-trips exactly too, so the "This file mixes line endings" note never applies
to a table. It needs the decoded text before normalization, which Track 0 now provides as `decode-text` (e67ec8f).

Docling cells carry their original JSON object in `extra` (Track 2's ordered association list with number
lexemes), so an untouched cell is written back key for key. Markdown cells keep their source text, so an untouched
pipe table can be written back unchanged.

### 2.4 Operations, undo and version

Every edit is an operation in `rackmac/table/ops.rkt`, and every operation returns its inverse: set cells, insert,
delete and move rows, insert, delete and move columns, split, merge, sort, set header rows, set a column's type.
The owner's undo log is a stack of inverse operations, one entry per command. A committed cell edit is one step,
as in Excel; typing inside the cell editor has the editor's own undo until it commits.

| Operation | What changes | Cost |
|---|---|---|
| a cell edit | that row's cells (now held directly) | O(1) |
| sort, move rows | a permutation of the row vector; undo stores the old order | measured: a stable sort of 100,000 rows by one column 40–51 ms, 0.5–0.6 s at a million |
| insert or delete rows | the row vector | O(rows) shift, about a millisecond at a million (estimate) |
| column operations | a column map from display order to source columns, not every row; a new column's values are held sparsely by row ID | O(columns) (design, not measured); the cost moves to the next save, which re-tokenizes every row (a full field parse takes 244 ms at 100,000 rows) |
| save, rows untouched | concatenating slices | measured: 31 ms at 100,000 rows, 0.5 s at a million |

Every operation bumps the table's `version`, which is Track 0's `edit-version`. Each change reports which rows and
columns it touched, so the grid repaints only those.

Inside a Docling document the same operations run on the snip's table value, but Track 2's `text%` owns undo there
(§2.5). The operations are written so they can run on a copy (Docling tables are tens of rows) or in place with
an inverse (table documents with a million rows).

### 2.5 Three hosts, one model

| Host | Owner (DESIGN.md §1 item 1) | The table model there | Undo | Saved by |
|---|---|---|---|---|
| **Table document** (`.csv`, `.tsv`, `.tab`, or any table this session saved in another format) | the model, held by `table-document%` | the owner | the model's inverse log | the serializer of the document's current format |
| **Docling document** | Track 2's `text%` plus its item-head snips | a value carried by the table snip (`table-snip%`, `rackmac/docling-table.rkt`, Track 2's file), read from the item's `data` by `table/docling.rkt` | `text%`'s: an edit builds a new table value and replaces the snip, which is an ordinary `text%` edit, the pattern Track 2 uses for every non-text edit (DOCLING-MODE-DESIGN §4) | Track 2's codec, which asks `table/docling.rkt` for the item's `data` |
| **Note** (a Markdown pipe table) | `buffer%` | a value read from the pipe table by `table/markdown.rkt`, held only while Edit Table in Grid is open | `buffer%`'s: Done writes the table back as one patch with `render-table`, as the existing table commands do | the note, as today |

Moving a table between hosts is **always a copy into a new document**, never a second owner:

- **Copy Table to New Table Document**, from a Docling table snip or a note's pipe table, opens an untitled table
  document holding a copy.
- **Save As Docling** from a table document writes a DoclingDocument with one table item. Reopening that file
  opens it in Docling mode, where the table is a snip over the same model (§3.4).
- **Save As Markdown** writes a note containing the pipe table. Reopening it opens a note. Each format decides
  which host opens the file next time.

**Agreed by Track 2 (2026-10-17).** `dl-table-edit` will build on this model rather than a second set of table
operations. When it starts, `table-snip%` carries a value from `table/model.rkt` and runs `table/ops.rkt`. Each edit
replaces the snip, so `text%`'s undo stays the one undo. Untouched cells and an untouched `data` are written from
their lexemes, and spans are kept but never created. Until then, the read-only Phase 1 snip (bb19807) keeps reading
the `cell` struct of `rackmac/docling/model.rkt`, and Track 2 switches it over at `dl-table-edit`. Track 4 doesn't
wait on that.

### 2.6 The anchor for a cell

Track 0 built `(anchor document version locator)`, whose locator is `(block-id . offset)` in documents a model owns
(`rackmac/document.rkt` on `main`). A table cell is `((row-id . column-id) . offset)`, with the offset
inside the cell's text. That fits the approved form exactly. Row and column IDs are session-only fixnums, never
written to any file. New rows and columns get fresh IDs; moves and sorts permute them; deletions drop them; undo
restores them.

One relaxation needs a decision (decision 2). `anchor-stale?` is true after any edit at all. If a suggestion went
stale on every edit, the assistant panel would empty itself whenever someone sorted a privilege log. Proposed: for
tables, the panel resolves the IDs and compares the cell's stored old text before marking a suggestion outdated.

### 2.7 Ownership: proposed rows, and requests to other tracks

DESIGN.md §1 belongs to the owner, so these rows are proposed here and not edited there.

For the table of kinds in §1 item 1:

| Kind | Owner | Derived from it |
|---|---|---|
| Table documents (`.csv`, `.tsv`, `.tab`; any table saved this session in another table format) | the table model (`rackmac/table/`), held by `table-document%` | the grid; the text view; the file, written by the current format's serializer |
| Docling JSON (owner unchanged) | the `text%` plus its item-head snips; **a table item's snip carries a table-model value, replaced on each edit** | the Docling model and its tables' `data`, built at save; the file |
| Markdown, plain text, code (owner unchanged) | the `text%` (`buffer%`) | also: a pipe table's model value while Edit Table in Grid is open, written back as one patch |

For "Who owns the shared files":

| Files | Owner | Others |
|---|---|---|
| new: `rackmac/table/` (`model.rkt`, `ops.rkt`, `formats.rkt`, `delimited.rkt`, `docling.rkt`, `markdown.rkt`, `clipboard.rkt`), `table-document.rkt`, `lang-table.rkt`, `ui/grid.rkt`; the refactors of `md-table-model.rkt` and `paste-table.rkt` (§6) | Track 4 | Track 2 adopts `table/model.rkt` and `table/docling.rkt` in `docling-table.rkt` at `dl-table-edit`; Track 3's sidebar `table-view` may call `ui/grid.rkt`'s cell painter; neither waits on the other |

Requests, none of which this document makes:

- **Track 0 (`fileio.rkt`, Track 2's session).**
  - (a) Count line endings in one pass: **done** in 684262e.
  - (b) Skip `normalize-eol` when the text has no CR: **done** in e67ec8f.
  - (c) Export the encoding step on its own, so a codec gets the decoded text **before** normalization: **done** in
    e67ec8f as `decode-text`, bytes to `(values text encoding note)`. It makes the same encoding choice and leaves
    the line endings as the file has them, which per-row line endings (§2.3) need.
  - (d) Decode as Windows-1252 rather than Latin-1 when a non-UTF-8 file has bytes 0x80–0x9F: **waits for the
    owner's approval of this proposal**, because it changes what non-UTF-8 files of every kind decode to. Excel's
    ANSI CSV with curly quotes and a € decodes today to the control characters U+0093, U+0094 and U+0080
    (measured). The round trip is byte-exact either way, but the display is wrong. The five bytes Windows-1252
    leaves undefined (0x81, 0x8D, 0x8F, 0x90, 0x9D) map to U+0081 and so on, as the WHATWG encoding standard
    does, so the round trip stays exact.
- **Track 1 (`rd-surface`).** The grid tab needs `frame.rkt` to show a document view that is not an
  `editor-canvas%`. That's all. `document<%>` as built (`rackmac/document.rkt`) already fits:
  - Its positions are offsets into the table's `document-text`, which is the cells with tabs between them and a
    line per row, the same text Track 2's table snip gives (`table-plain-text`, `rackmac/docling-table.rkt`).
  - `copy` and `find-string` are separate methods, so the table answers them in cell terms.
- **Track 2 (Docling): all four agreed on 2026-10-17.**
  1. `table-snip%` adopts the table model when `dl-table-edit` starts, with edits by snip replacement.
  2. `table/docling.rkt` reads and writes through `rackmac/docling/json.rkt`, read-only use of their module, whose
     API Track 2 calls stable (§3.4).
  3. Their oracle checks the tables this writes.
  4. A DoclingDocument written by Save As Docling opens in their mode, because Docling is detected by `#:sniff` on
     its first bytes.
- **Track 3 (`store.rkt`, the annotation panel, the panel API).** Column-type overrides and column widths use
  `store-ref` and `store-set!` as they are. Suggestions on cells use the shared panel. The find bar gets a scope
  choice (§5.5).
- **`modes.rkt`, `app.rkt`:** one `require` line, the convention §1 already sets.

**Order.**
- Phase 0 (spike, corpus, model, delimited, Docling and Markdown formats, shared operations) touches no shared
  file and can start now.
- The codec builds on Track 0, already on `main`.
- The grid tab waits for Track 1's `rd-surface`.
- Docling adoption waits for Track 2's `dl-table-edit`.
- Suggestions wait for Track 3's panel.

## 3. Formats: readers and serializers

### 3.1 Measured: what today's path round-trips

Each fixture was written to disk, opened with `buffer%`'s `load-path!` on `main`, saved with `save-to!` and
compared byte for byte. `decode-file` followed by `encode-text` gave the same results.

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

So 13 of 14 shapes round-trip today because nothing parses them. The one that fails is the shape a spreadsheet
writes when a cell holds a typed line break, and provenance (§2.3) makes it exact. A web search didn't settle which
bytes Excel writes for a line break inside a cell, so `tab-corpus` (§8) checks real files. **Answered for Numbers**
(`tests/data/tabular/real/numbers-synthetic.csv`, Numbers 14.4): CRLF between records and a bare LF inside the quoted
cell, which is exactly the failing row above; also UTF-8 without a byte order mark and no final line ending.
**Unanswered for Excel** (not on the development Mac) and for Google Sheets (needs the owner's account); the README
of that folder says how to add them.

### 3.2 The format registry and capabilities

`rackmac/table/formats.rkt` registers each format as `(format name extensions reader writer capabilities)`. A
reader makes a `table` from bytes (or, for the Docling and Markdown hosts, from their parsed node). A writer makes
bytes from a `table`, using provenance when the format and dialect match. Capabilities say what a format can hold:

| Capability | Delimited (CSV, TSV, semicolon) | Markdown pipe table | Docling table | `.xlsx` (later) |
|---|---|---|---|---|
| merged cells | no | no | yes | yes |
| header rows | the first row only | exactly one | any number, per cell | the first row by convention |
| row headers, section rows | no | no | yes | no |
| column alignment | no | yes | no | yes |
| line breaks inside a cell | yes (quoted) | as `<br>` | yes | yes |
| caption | no | no | yes (a caption item) | no |
| byte-exact rewrite of untouched parts | yes (row slices) | yes (cell source) | yes (cell lexemes) | — |

**Saving where something would be lost** (decision 13). Save As to a format that lacks a capability the table uses
shows the list before writing, for example: "CSV can't hold merged cells, header cells in the first column or the
caption. 6 merged cells will be saved unmerged, with their text in the first cell." There are two buttons,
**Save** and **Cancel**. Nothing is lost silently, and nothing is refused that the person can decide.

**Save As… and Export…** (docs/PRODUCT.md, "Menus" File order). Save As… writes the document in the chosen format and
binds it to the new file, so the document goes on being edited as that file. Its file-format menu lists the
registered formats. Export… writes a copy in the chosen format and leaves the document bound to its file. Copy as
Markdown Table (Edit menu) uses the same Markdown serializer for the clipboard.

### 3.3 Delimited text (CSV, TSV and semicolon files)

The `table-mode` Language (`#:files '("*.csv" "*.tsv" "*.tab")`, label "Table") supplies a codec in Track 0's
sense: `(codec load save)` (`rackmac/mode.rkt` on `main`), whose load half fills the document from the
file's bytes and whose save half makes the bytes.

**Reading.**
1. **Encoding**, through Track 0's `decode-text` (e67ec8f): BOM, UTF-16, the NUL check, UTF-8, then Latin-1
   (Windows-1252 once request d is approved). The text keeps its line endings as the file has them.
2. **Dialect**, from up to the first 100 records:
   - The delimiter is whichever of `,` `;` tab `|` occurs the same number of times outside quotes on most
     records, with the extension as a tie-breaker (`.tsv` and `.tab` mean tab).
   - The quote character is `"`.
   - The quoting style is `minimal` (quotes only where the content needs them), `all`, `text` (everything but
     numbers quoted) or `mixed`.
3. **Records**, by one quote-aware scan of the un-normalized text. Each row gets its slice and its terminator
   (§2.3), and its cells are parsed on first use. The scan measured 26 ms at 100,000 rows and 276 ms at a million.

**Writing a cell.** An edited value is written the way its old value was written, quoted or not, unless it now
needs quotes: it contains the delimiter, a quote or a line break, in which case it is quoted and its quotes doubled.
New cells follow the file's quoting style. A line break inside a cell is written with the ending that cells of this
file already use, or else the table's majority ending.

**Detection.** `#:sniff` (the first 4 KB, Track 0) is used only to refuse a bad case. A `.csv` that starts with
`PK\x03\x04` is a workbook renamed, and it opens read-only with the reason "This file is an Excel workbook named
.csv" and an Import button. Nothing else is opened as a table by content alone. A `.txt` of tab-separated columns
opens as text, and View > Open as Table re-reads any text file with this reader.

**Recovery** goes through the codec: a snapshot holds the bytes the save half produces and is restored through the
load half. Restoring therefore loses provenance, but bytes are bytes, so the next save is still exact. The
snapshot's cursor is the active cell's offset in `document-text`.

**Read-only, with a reason** (Track 0's `read-only-reason`), and the other refusals:

| Case | What happens |
|---|---|
| a NUL byte (binary) | read-only, as Track 0 does for every binary file |
| a quote that never closes | opens in the text view with "A quote mark on line 1,203 never closes, so this file is shown as text. Fix it, then choose Show as Table." Editable, not locked |
| larger than the edit limit (proposed 256 MB, about 1 GB as a string; `tab-bench` sets it) | the grid opens read-only: "This file is too large to edit in Rackmac. Sort, filter, find and copy still work; Save Filtered Rows As… writes a smaller copy" |
| open in Excel (`~$name.csv` lock file beside it) | a note, not a lock: CSV has no co-authoring, and Excel itself warns |
| ragged rows | not a refusal. Missing cells show empty with a faint hatch, and are written only if edited (the delimiters needed are appended to that row). Extra cells appear under unnamed columns |

### 3.4 Docling tables

What Docling stores, measured in Track 2's corpus (`tests/data/docling/` on `main`, schema 1.10.0). Two
files have tables:

- A PDF page (`2305.03393v1-pg9.json`) has a 6 × 8 table of 41 cells, 6 of them spanning.
- A .docx document (`tablecell.docx.json`) has a 3 × 3 table without spans.

| Docling (`tables[i]`) | Measured | In the model |
|---|---|---|
| `data.num_rows`, `data.num_cols` | present in both | the grid's size |
| `data.table_cells` | one entry per cell, spans counted once; keys `row_span`, `col_span`, `start_/end_row_offset_idx`, `start_/end_col_offset_idx`, `text`, `column_header`, `row_header`, `row_section`, `fillable`, and `bbox` in the PDF table; not in strict row order (row 0: columns 0, 1, 2, 3, 6, 7, because column 3 spans three) | cells at their offsets; spans become merges; the three flags; `bbox`, `fillable` and any unknown key kept in `extra` with the key order read |
| `data.grid` | `num_rows × num_cols` slots, each a copy of the cell covering it (a spanning cell is repeated in every slot it covers, `bbox` and all); in both files every slot is covered by some cell | not stored: derived when writing, from the cells and merges |
| `data.orientation` | `rot_0` in both | table metadata |
| `captions`, `references`, `footnotes`, `prov`, `annotations` (item level) | the PDF table has one caption | item-level fields stay with Track 2's item; when a table document is saved as Docling, its `caption` becomes a caption text item |

**The writer's obligations.**
1. Untouched cells and an untouched `data` are written back from their stored lexemes.
2. An edited cell updates `text` (and its offsets, if rows or columns moved) inside its own key order.
3. New cells use the class's field order, as Track 2's writer does for new items.
4. `grid` is regenerated whenever any cell changed, with spans repeated in every slot they cover.
5. The bytes go through `rackmac/docling/json.rkt`, so indentation, separators, `\uXXXX` escapes and the final
   newline follow the file. Track 2 calls its API stable: `jobj` (fields as an ordered association list), `jref`,
   `jref*`, `jset`, `jnum` (a value with its source text), `jnumber`, `string->jdoc`, `jdoc->string` and
   `json-value->string`. `jset` keeps key order, replacing in place or appending. A replaced string is escaped in
   the file's style, and untouched strings keep their spelling.

**Unverified, so they are checks rather than claims:**
- How `docling-core` fills a `grid` slot that no cell covers. Both corpus tables cover every slot.
- Whether `docling-core` 2.101.1 writes rich table cells (a cell holding a `ref` to a group of items). None is in
  the corpus. If one appears, the cell shows its text read-only, with the reason.

`tab-docling` checks both against `docling-core` through Track 2's oracle.

**Save As Docling** from a table document writes a minimal DoclingDocument: `schema_name`, `version` 1.10.0, `name`
from the file name, `body` with the one table as its child, an empty `furniture`, empty arrays for the other
kinds, and a `caption` text item if the table has one. The first row becomes `column_header` cells when "First
Row Is Header" is on. Reading a Docling table into a table document goes the other way. The header rows are the
leading rows whose cells are all `column_header`.

### 3.5 Markdown pipe tables

`table/markdown.rkt` reads a table node of rackmac-markdown's tree: each cell's source text verbatim, the way
`md-table-model.rkt` already reads it (`extract-header`, `extract-rows`), with `\|` read as `|` and `<br>` as a line
break, plus the column alignments. Its writer is `render-table` (`rackmac/md-table-model.rkt:144`), with cells
written by `markdown-table-cell` (`rackmac/paste-table.rkt`). Inline Markdown inside a cell (`**bold**`) is text in
the model and is written back as it was. The model holds no formatting.

## 4. The grid control: the main risk

### 4.1 What racket/gui has

racket/gui has no editable grid. Its `list-box%` cannot serve, for two independent reasons, read in Racket 9.3's
`gui-lib` (`mred/private/wx/cocoa/list-box.rkt`):

1. **Its cells are not editable.** The Cocoa data source implements only `numberOfRowsInTableView:` and
   `tableView:objectValueForTableColumn:row:`, which returns a fresh text `NSCell` for each call (`:56-71`). There
   is no `tableView:setObjectValue:forTableColumn:row:` and no delegate method that allows editing. The control's
   event types are `list-box`, `list-box-dclick` and `list-box-column` (`mred/private/wx/common/event.rkt:102`), so
   nothing reports a cell edit.
2. **It does not scale.** Cell text is stored as lists of lists, and `get-cell` is
   `(list-ref (list-ref itemss col) n)` (`:258-266`): 300 lookups near the end take 4 ms at 10,000 rows, 35 ms at
   100,000 and 485 ms at a million. `append` copies every column list (`:380-387`), so building a list row by row is
   quadratic, and `set-string` rebuilds a column and reloads the whole table (`:245-253`).

### 4.2 The three options

| | **Painted `canvas%`** (like `bench-list%`) | **`NSTableView` in a `panel%`** (FFI) | **`WKWebView` grid** |
|---|---|---|---|
| Precedent | the sidebar, start screen and outline are painted ([rackmac/ui/sidebar.rkt](../rackmac/ui/sidebar.rkt)`:1-21`, decision #331); Track 2's table snip paints a grid with spans already; pure painters are tested on a `bitmap-dc%` | hosting proven by spike #422's technique (the old spike `webview-embed.md`); `list-box.rkt` shows the data-source pattern; Track 1 hosts `NSTextView` the same way | hosting proven (#422) |
| Measured paint | the first estimate: 45 × 10 cells at 2× on a bitmap, 4.3 ms with cached widths. **The spike (§9): 49 × 12 cells of a 1 M-row table on a real 2× canvas, 9.1–10.9 ms median, p95 11.7–12.2 ms (12–21 ms under load), about 10 ms for any frame**; 5.0 ms on a bitmap-dc% | **the spike: a 3-row wheel step 0.55 ms; a jump to unseen rows 8–32 ms median, p95 32–37 ms** | not measured |
| Large files | paints only visible rows | virtual by design: the data source is asked for visible cells | virtual scrolling in JavaScript; every viewport change crosses a message channel |
| Merged cells | ours to draw | not native: `NSTableView` has no cell spans | `colspan`, `rowspan` |
| Rectangular selection (fill down, typing into many cells, copying a range) | ours to draw and hit-test | **not native**: rows or whole columns only (spike B4) | easy in JavaScript |
| Editing a cell | an editor placed over the cell (spike A3), or a cell bar above the grid | native field editor, with input methods | native inputs |
| Keyboard, menus, shortcuts | racket/gui's own keymaps and menus, as everywhere else | open: whether ⌘S, ⌘Z and ⌘D reach racket/gui while a foreign view is first responder (Track 1's cost 4, the web-view spike's item 6) | the same open question |
| Look | tokens, light and dark, the paper surface, our focus ring | native, close to Finder's list view | whatever CSS draws: not native |
| VoiceOver | **nothing by default**; partly fixed by setting the canvas view's accessibility label and announcing the active cell (spike A9) | native | ARIA grid, reasonable |
| Failure modes | ordinary Racket exceptions | FFI memory management, `#:async-apply` on every callback, crashes take the app down | a separate WebContent process, block shims, tens of MB |
| Testing | goldens on a `bitmap-dc%` (`tests/ui-harness.rkt`), hit-testing as pure functions | numeric FFI checks in the spike style | numeric checks through script messages |

**Lean: the painted canvas.** The core of bulk editing is the rectangular selection, and Docling's tables need
merged cells. The painted grid draws both naturally, and `NSTableView` has neither. Keyboard and menu routing stay
inside racket/gui, and paint time already measures under a 60 Hz frame. The costs are the in-cell editor and
VoiceOver, so they are the spike's first checks. `NSTableView` is measured in the same spike, so that a failed
A1 (speed) has numbers to switch on (§9). `WKWebView` is the fallback only.

**One painter, several hosts.** `ui/grid.rkt` is a pure layout and painter over a dc plus a thin `canvas%`. The
same painter can draw a Docling table inside Track 2's snip (which already lays out spans and wraps text in cells)
and Track 3's read-only sidebar `table-view`. Sharing is offered, not required: neither track waits on this one.

## 5. The editor

### 5.1 Layout and look

An office look: the paper surface; cells in the UI font at the document's zoom; header rows in a medium weight
with a rule below, always visible; header cells in the first column (Docling's `row_header`) shaded like the
header; section rows (`row_section`) as a full-width band; merged cells drawn as one cell; a row-number gutter in
light ink; grid lines in the `rule` token. The selection is an accent fill at low opacity, and the active cell gets
the 2 px accent ring (`focus-ring!`, `rackmac/ui/sidebar.rkt`). There is a ghost row "Add row" at the bottom and a
ghost column "Add column" at the right, as Numbers has.

Above the grid is a **cell bar**: the active cell's column name, then its full value, which can be edited. It
matters for privilege-log descriptions that never fit a cell. Columns resize by dragging a header edge; a
double-click on the edge fits the column to its content. Widths are view state, kept in `store.rkt`. A header click
selects the column, as in every spreadsheet. The header's ▾ button opens that column's menu: Sort A to Z, Sort Z to
A, Filter…, Column Type, Insert Left/Right, Delete, Rename.

Status bar segments: "1,204 rows · 7 columns", "Showing 37 of 1,204 · Clear Filter" when filtered, "12 cells
selected", the format ("Comma-separated", "Docling"), and the existing encoding and line-ending segments for
delimited files. The format segment's menu re-reads a delimited file with another delimiter. That changes how the
text is read, never the file.

**Menus** (docs/PRODUCT.md, "Menus" rules). A table document has no Format menu, the same exception code documents already
have (#335). In its place is a **Table** menu: Insert Row Above, Insert Row Below, Delete Rows, Move Rows Up, Move
Rows Down; Insert Column Left, Insert Column Right, Delete Columns, Move Column Left, Move Column Right, Rename
Column, Split Column…, Merge Columns…; Column Type ▸; Sort Rows…, Filter…, Clear Filter, Remove Duplicates…; First
Row Is Header (checked). The row and column titles are the same as the pipe-table items in a note's Format menu
([rackmac/md-tables.rkt](../rackmac/md-tables.rkt)`:108-157`), so people learn one vocabulary. Edit gains Fill
Down, Fill Right, Clear Contents and Copy as Markdown Table. View gains Show as Text. A note's Format menu and a
Docling table snip's context menu gain **Edit Table in Grid** and **Copy Table to New Table Document**.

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
(DESIGN.md (git history)`:307`), which is a code-editor convention and isn't bound today. Excel for Mac binds ⌘D
to Fill Down, and the table keymap is a mode keymap, so it can bind ⌘D without touching the global map. The same
goes for ⌘R (Fill Right). Function keys are not used (DESIGN.md §5.3 rule 1).

### 5.3 Editing a cell

Starting an edit places a one-line editor over the cell (spike A3, which passed). It is a small `editor-canvas%` with a
`text%` created without a line count (`[line-count 1]` makes it 26 pt tall at least), placed by a panel's
`place-children` and moved with `change-children`. racket/gui's input-method handling (spike A6) works through the
older `NSTextInput` protocol, and the app's text keymap applies. Commit is one
`set cells` operation and one undo step. Pasting text with line breaks while editing keeps them in the cell. If A3
fails, editing happens in the cell bar instead, with the cell showing the text live. That fallback already exists
in every spreadsheet as the formula bar.

### 5.4 Sort and filter

**Sort Rows…** sorts by one or two columns, ascending or descending, and never moves the header rows. It is one
permutation and one undo step. Comparison follows the column type: dates by date, checkboxes checked first,
choices in list order, and text with a natural comparison, so "PRIV-9" comes before "PRIV-10" and case is ignored.
The sort is stable, so ties keep their order. A table with cells merged across rows can't be sorted, and says why
("Sorting needs every merged cell to be within one row"), as Excel does. The header menu's Sort A to Z and Sort Z
to A are one-column shortcuts for the same command. Sorting changes the table because that is what Excel and
Numbers do, and a person who sorts a checklist expects the saved file to be sorted. Undo is there when they didn't
mean it.

**Filter…** (header menu or Table menu) shows a checklist of the column's values with a search field and counts,
or a condition: contains, is empty, is not empty, a date range, checked or unchecked. Filters on several columns
combine with "and". A filter is view state: it is never written to any format, and the status bar says how many
rows are shown. When rows are filtered, Fill Down, typing into many cells, Clear and Delete Rows act on the visible
rows only, as in Excel. Sort sorts every row and keeps the filter. Save Filtered Rows As… writes the visible rows,
in any format, to a new file.

### 5.5 Find and replace within a column

The find bar ([rackmac/ui/find-bar.rkt](../rackmac/ui/find-bar.rkt)) gains a scope choice for tables: "In: Whole
table / Status / Selection". It defaults to the selected column when one is selected. There are two options, Match
Case and Whole Cell, the second matching only cells equal to the text, which is Excel's "match entire cell
contents". ⌘G moves the active cell to the next match. Replace All is one operation and one undo step, and it
reports "Replaced 14 cells in Status". Matches inside the active cell are highlighted in the cell bar.

### 5.6 Fill down and many cells at once

Fill Down (⌘D) copies the top cell of each selected column into the selected cells below it. With one cell
selected it copies the cell above, as Excel does. Fill Right (⌘R) is the same across. Typing a value and pressing
⌘Return writes it into every selected cell. Clear Contents (Delete) empties them. Pasting one value into a selected
range fills the range. Each of these is one operation and one undo step. On a checkbox column, Space toggles every
selected cell to the active cell's new state.

### 5.7 Columns, and merged cells

Insert Column Left and Right, Delete Columns, Move Column Left and Right (also by dragging a header), and Rename
(editing the header cell). Each is one operation and one undo step.

**Split Column…** splits on a comma, semicolon, space, " - " or a custom separator, at the first occurrence or at
every one (the "Last, First" case is "comma, first occurrence"). New columns are named "Name 1", "Name 2" and so
on, and can be renamed. **Merge Columns…** joins the selected columns with a separator (a space, ", " or a custom
one) into the first column and removes the others, or keeps them if "Keep the original columns" is ticked. Merge
Columns joins text; it does not create merged cells. Hide Column is view state, like a filter.

**Merged cells** (from Docling, or later from `.xlsx`) are kept and edited around, never created (Track 2's rule).
Inserting a row or column inside a merge extends it, as Word and Excel do. Deleting a row or column of a merge
shrinks it. Deleting the merge's first row or column moves its text to the next slot it covers. Split Column and
Merge Columns refuse a column that a merge crosses, and say why.

### 5.8 Removing duplicates

**Remove Duplicates…** opens a dialog: which columns to compare (all are ticked by default), Ignore Case, and
Ignore Spaces at Ends. It shows its count before acting: "14 duplicate rows. The first of each is kept." It has two
buttons, **Select Them**, for a person who wants to review before deleting (a privilege log rarely wants a blind
delete), and **Remove**. Remove is one operation and one undo step. A hash pass over two columns takes 13 ms at
100,000 rows.

### 5.9 Column types

**A type is a way of showing and editing text, never a conversion.** A cell whose text doesn't fit its column's
type shows as plain text with a small marker, and nothing changes it unless a person edits it.

| Type | Recognized when (inferred on open, from up to 1,000 rows) | Shown and edited as | Written back as |
|---|---|---|---|
| Text | the default | text | the text |
| Date | almost every non-empty value parses in one format: `2026-10-17`, `10/17/2026`, `17/10/2026`, `Oct 17, 2026`, `17-Oct-2026` | the text, with a date picker on Space or double-click; sorts and filters by date | **the column's own format** |
| Checkbox | the values are one of these pairs: Yes/No, Y/N, TRUE/FALSE, x/blank, ✓/blank, 1/0, Done/blank | a checkbox; Space toggles | **the column's own pair**, so "Yes"/"No" stays "Yes"/"No" |
| Choice | at most 12 distinct values over at least 20 rows, most repeated | a pop-up of the values, plus Edit Choices… | the chosen text; a value outside the list is kept and marked |

Whether `03/04/2026` is March or April is decided per column. If any value has a first part over 12, it is day
first; otherwise the macOS region setting decides, and the header menu shows "Date (MM/DD/YYYY)" so the guess is
visible and can be changed.

**Where overrides live** (decision 5). A column's type is part of the model, so a format that can hold types could
write them, but none of today's formats can: CSV can't, Docling has no column types, and Markdown has only
alignment. So inference runs on every open, and a person's change ("Status is a choice of Open, Agreed, Closed") is
stored in machine-only state through `store.rkt`, keyed by the file's path and its header row. Nothing is written
into a file beside the table, which a colleague would find in the deal folder.

### 5.10 Pasting from Excel, Numbers and Google Sheets

A copied range arrives as HTML (one `<table>`) and as tab-separated text. `html->table-rows` and `tsv->table-rows`
([rackmac/paste-table.rkt](../rackmac/paste-table.rkt)`:76`, `:182`) already turn either into rows, with merged
cells spread out and Excel's quoting understood. In the generalized `table/clipboard.rkt` they return a `table`, so
a pasted merge can stay a merge where the host allows it. In a table document the paste fills cells from the active
cell down and right, overwriting what is there and growing the table if needed (Excel's semantics), as one undo
step. Unlike a note, a single cell or a single column is a valid range, and cells are not trimmed. That is why the
helpers get parameters (§6) and the note converter's minimum size stays where it is.

Notes keep converting a paste to a pipe table. `paste-table.rkt` deliberately excludes `.csv` and `.tsv` from that
(`:13-14`, `:243-246`), and its exclusion stays. The grid has its own converter, registered with
`add-paste-converter!` (`:273`) for table documents only.

**Copy** puts the range on the pasteboard as tab-separated text, with Excel's quoting for cells that hold tabs or
line breaks, so Excel, Numbers and Sheets get cells. A Word-friendly HTML table needs a pasteboard writer.
`pasteboard.rkt` only reads today (`:11`), so that is a small FFI addition (`tab-clipboard`).

### 5.11 The plain-text view

View > **Show as Text** (⌥⌘U, the key Markdown's Show Markdown Source already uses,
[rackmac/md-view-commands.rkt](../rackmac/md-view-commands.rkt)`:16`) shows the document serialized in its current
format, in the monospace "Standard" style, without wrapping. It is a view of the model, never a second owner.

- **Delimited formats: editable.** The view is a `text%` mirror created on first use and filled with the
  serialization: 130 ms per MB, so 1.5 s at 100,000 rows, shown with a progress note. Its own undo is off.
  - An edit in the mirror is forwarded from its `after-insert`/`after-delete` (with the deleted text captured in
    `on-delete`) to the owner. The owner re-reads the touched rows from the mirror's text and applies them as a
    `replace rows` operation, in the same edit sequence. The new rows' provenance is the mirror's text, so what the
    person typed is what gets saved, character for character.
  - ⌘Z goes to the owner, which applies the inverse to the model and to the mirror.
  - This is Track 1's "the view forwards, the owner decides" shape, applied after the fact, because a `text%`
    can't refuse an edit and then take it back safely (decision 12).
- **Docling and Markdown formats: read-only**, as Track 2 made the Docling JSON view read-only (its decision 5). A
  hand edit there could break references or the table's shape. Edit the grid, or the file elsewhere.

If the forwarding proves fragile (drag and drop, input methods), the fallback is a hand-over. Show as Text hands the
serialized text to a plain `buffer%` that becomes the owner, and switching back reads it through the format's
reader, with the undo history cut at each switch. Above the edit limit the text view is unavailable, with its
reason.

### 5.12 Large files

Budgets, measured against the fixtures of `tab-bench`:

| | 100,000 rows (12 MB) | 1,000,000 rows (120 MB) |
|---|---|---|
| open to first paint | under 1 s (`decode-text` without a line-ending pass, e67ec8f; the record scan 26 ms, measured) | under 5 s |
| a cell edit (operation, repaint) | under 16 ms | under 16 ms |
| scrolling | every frame under 16 ms (paint 4–10 ms measured) | the same: paint reads only visible rows |
| sort, filter, find in a column, duplicates | under 300 ms (measured 11–51 ms per step, plus parsing one column, estimated at well under the full parse's 244 ms) | under 2 s, with a progress note |
| undo of a sort | under 50 ms (restoring a permutation; estimate) | under 500 ms (estimate) |
| save, rows untouched | about 31 ms of concatenation (measured) plus encoding | about 0.5 s (measured) plus encoding |
| memory | the source string (about 46 MB), the row vector, and one parsed column | about 500 MB of string; see risk 3 |

## 6. What exists, and what to generalize instead of duplicating

| Existing | Today | In this design |
|---|---|---|
| [rackmac/md-table-model.rkt](../rackmac/md-table-model.rkt) | pure pipe-table model: find the table at the caret, `render-table` (`:144`), row and column inserts and deletes (`:199-235`), `sort-by-column` and its direction toggle (`:245-256`) | the structural operations move to `table/ops.rkt` over the table model, and `md-table-model.rkt` becomes a thin adapter (read the pipe table into a model, run the operation, render it back), so the note's Format-menu commands and the grid run the same code; `md-tables-test` must stay green. The typed and natural comparator of §5.4 comes with it, so Sort Table by Column in a note sorts "PRIV-9" before "PRIV-10" too |
| [rackmac/md-tables.rkt](../rackmac/md-tables.rkt) | Format-menu commands over the model, one undo step each | unchanged in behavior; the grid's commands share their titles and help text (§5.1); Edit Table in Grid is added |
| [rackmac/paste-table.rkt](../rackmac/paste-table.rkt) | `html->table-rows`, `tsv->table-rows`, `parse-tsv` (`:164`, private), `clipboard-table-rows` (`:219`, private), `table-rows->markdown`, the note converter | the pure readers move to `table/clipboard.rkt` with `#:min-rows`, `#:min-cols` and `#:trim?` (the note converter passes today's 2, 2 and `#t`); `table-rows->markdown` becomes the Markdown serializer's simple case; `paste-table.rkt` re-exports what it provides today, so nothing that requires it changes |
| `rackmac/docling/model.rkt`, `docling-table.rkt` (Track 2, on `main`) | a `cell` struct with offsets, text and two header flags; a table snip that lays out spans and wraps cell text | agreed by Track 2: at `dl-table-edit` the snip holds a `table` value and runs `table/ops.rkt`; `table/docling.rkt` reads `data` into the model and writes it back (§3.4) |
| `rackmac/docling/json.rkt` (Track 2) | an order- and lexeme-keeping JSON reader and writer; all 218 ground-truth files round-trip | used read-only by `table/docling.rkt` |
| `rackmac-markdown/edits.rkt` via §1 item 5's patch module | `edit`, `apply-edits`, `map-position`; `normalize-edits` private (`:34`) | the note host writes its pipe table back as one `edit`; Track 3 already asks for `normalize-edits` to be exported |
| [rackmac/ui/sidebar.rkt](../rackmac/ui/sidebar.rkt) | painted lists: `text-width`, `truncate-to`, `line-height`, `focus-ring!`, `wheel-step`, `double-click-ms` exported for the outline | `ui/grid.rkt` uses the same helpers and the same pattern: a pure layout, a pure painter over a dc, a thin `canvas%` |
| Track 0's codec, `document<%>`, anchors, `read-only-reason` | built (684262e) | `table-mode`'s codec, `table-document%`'s interface, cell anchors, the refusals of §3.3 |
| [rackmac/ui/find-bar.rkt](../rackmac/ui/find-bar.rkt) | the find row | a scope choice for tables |
| `store.rkt` | machine-only state | column-type overrides and column widths |

New code is only what has no counterpart: the model and its operations (`table/model.rkt`, `table/ops.rkt`), the
format registry and the delimited reader and writer (`table/formats.rkt`, `table/delimited.rkt`, an estimated 300
lines plus tests), the Docling mapping (`table/docling.rkt`), the owner (`table-document.rkt`) and the grid
(`ui/grid.rkt`). **Where it lives** (decision 15): `rackmac/table/`, inside the app, pure and with no GUI. That is
Track 2's own rule for `rackmac/docling/`: move to a sibling package when a consumer outside the app appears.

## 7. The assistant

The assistant reads a table through a projection and proposes edits as anchored suggestions in the shared panel
(§1 item 6), following [ASSISTANT-DESIGN.md](ASSISTANT-DESIGN.md)'s tools and privacy gate. The same tools work
on a table document and on a table inside a Docling document, because both are the same model.

**Reading:** `get_table {doc, table?, rows?, columns?, format?, include_hidden?}` returns `{version, columns: [{id,
name, type}], row_count, rows_returned, text, truncated}`. `table` picks a table in a Docling document. `rows` is a
range, `"selection"` or `"visible"`. By default the assistant sees the rows the person sees (the current filter),
and `include_hidden` reads every row. **The first column of every format is the row ID** (`r17`), so edits come
back anchored. Measured sizes for the privilege-log table (7 columns), in characters, as a rough proxy for tokens:

| Rows | Markdown table | Markdown-KV (one `key: value` block per record) | CSV | TOON |
|---|---|---|---|---|
| 20 | 3,049 | 4,011 | 2,731 | 2,782 |
| 200 | 29,690 | 40,372 | 26,972 | 27,384 |
| 2,000 | 297,841 | 405,723 | 271,123 | 275,136 |

Markdown-KV is about 1.35 to 1.5 times the size of CSV. TOON is CSV with a header that states the row count and
field names (about 1.5% more). The earlier research in this track's brief found:
- Markdown tables reliable for short tables;
- Markdown-KV better at keeping columns straight on long ones;
- TOON and CSV the cheapest.

So `format` defaults to `auto`:
- a Markdown table for up to 30 rows;
- Markdown-KV for longer windows when the task reads or edits values across many or long columns (a privilege
  log's descriptions);
- CSV for whole-table scans ("which rows have no date?").

All of them are the model's serializers, with the row-ID column added. TOON is offered if evaluations show its
explicit count helps; writing it takes 20 lines and no dependency. The 60,000-character read window holds about
440 CSV rows, 400 Markdown rows or 300 KV records of this table, and `truncated` says when there are more.

**Proposing:** `propose_table_edits {doc, table?, version, edits: [{row, column, old, new}], reason}`, plus
`propose_rows {doc, table?, version, insert: […] | delete: [row-ids], reason}`. Each edit becomes a suggestion in
the shared panel, anchored at `((row-id . column-id) . 0)` (§2.6). The grid marks a cell that has a suggestion
with a small corner mark. Accept applies the operation through the host, so in a Docling document it lands in
`text%`'s undo. Accept All is one undo step. A suggestion whose cell no longer holds `old` is outdated. Nothing is
written to a CSV but the accepted text: CSV has no place for comments. In a Docling document, comments follow
Docling's own layout under §1 item 8.

## 8. Work items

Sizes as in the old re-plan (`S` under half a day, `M` one to two days, `L` three to five).

**Phase 0: no shared files; can start now.**

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `tab-spike-grid` | The spike of §9: painted grid (A1–A10) and `NSTableView` (B1–B7), the old spike `table-grid.rkt` and a write-up with a verdict | L | every check prints PASS, FAIL or NOT RUN; exit 0 when nothing FAILs; the verdict follows §9's rule; live checks with the owner listed. **Done 2026-10-17, verdict provisional (§9, "Result")** | — |
| `tab-corpus` | Real files in `tests/data/tabular/` with a provenance README and no client data: Excel for Mac (CSV UTF-8, CSV, Tab-delimited, Unicode Text), Excel for Windows if the owner can supply one, Numbers, Google Sheets, an Outlook contacts export, a privilege-log export; plus the two Docling tables of Track 2's corpus (referenced, in `tests/data/docling/`) | S | each file's bytes and dialect are recorded; the cell line-ending question of §3.1 is answered from real files. **Done for Numbers 2026-10-17 (two real exports, fourteen labelled synthetic shapes); Excel, Sheets, Outlook and the privilege log wait on the owner's programs** | — |
| `tab-model` | `table/model.rkt` and `table/ops.rkt`: rows with provenance and lazy cells, merges, flags, column metadata and the column map; every operation with its inverse; version and change reports (§2.2–2.4) | L | 10,000 random operations with undo and redo restore the table exactly; merges stay valid under every row and column operation (property test); IDs follow sorts and moves; a cell edit at 1 M rows under 5 ms | — |
| `tab-delimited` | `table/delimited.rkt`: dialect sniffing, quote-aware scan with row slices and terminators, cell decode, writing by provenance and quoting rule (§2.3, §3.3) | M | every row of §3.1's table round-trips byte-exact, the Excel shape and a line-by-line mix included; random tables in every dialect survive write then read; malformed input never raises (an unclosed quote is reported with its line); 100,000-row scan under 50 ms | `tab-model` |
| `tab-docling` | `table/docling.rkt`: Docling `data` to the model and back through `rackmac/docling/json.rkt`, `grid` regenerated, cells' keys and lexemes kept; Save As Docling's minimal document (§3.4) | M | both corpus tables round-trip byte for byte untouched; after a cell edit, Track 2's oracle accepts the file and only that cell's `text` and its `grid` copies change; the empty-slot and rich-cell questions are answered against `docling-core` 2.101.1 | `tab-model`, Track 2's `dl-json` (built) |
| `tab-markdown` | `table/markdown.rkt`; `md-table-model.rkt` becomes the adapter of §6 | M | `md-tables-test` unchanged and green; a pipe table read and written untouched is unchanged; Sort Table by Column in a note sorts "PRIV-9" before "PRIV-10" | `tab-model` |
| `tab-formats` | `table/formats.rkt`: the registry, the capabilities of §3.2, the loss list, Save As… and Export… | S | saving a Docling table with merges as CSV lists exactly what is lost; Save As re-binds and Export doesn't; the row slices reported by the writer make the next save of untouched rows verbatim | `tab-delimited`, `tab-docling`, `tab-markdown` |

**Phase 1: the document in the app.**

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `tab-codec` | the `table-mode` Language and codec, recovery, the refusals and their reasons (§3.3) | S | open and save with no edits is byte-identical for the whole corpus; recovery restores through the load half; the four refusals show their reasons | Track 0 (684262e, e67ec8f), `tab-formats` |
| `tab-grid` | `ui/grid.rkt`: pure layout and painter (merges, header flags, sections), a thin `canvas%`, header, gutter, cell bar, selection, scrolling, keys of §5.2 without editing, tokens light and dark | L | goldens at 1× and 2× in light and dark, the corpus's Docling table with spans among them; hit-testing is pure and tested at column edges after resizes and inside merges; 1 M rows scroll with every frame under 16 ms on the bench machine | `tab-spike-grid`, `tab-model` |
| `tab-surface` | the grid as a tab: `table-document%` implements `document<%>`; Save, Save As, Export, Close, Reload; the Table menu; status segments; the Format menu absent | M | `menu-snapshot-test`, `shortcuts-test` and `vocab-test` updated; opening each corpus file shows the right columns; `document-text` equals the tab-separated projection | `tab-grid`, `tab-codec`, Track 1's `rd-surface` |
| `tab-cell-edit` | the cell editor of §5.3 (or the cell bar, per the spike), ⌘Return, commit as one undo step | M | spike checks A3, A4 and A6 as tests; editing a cell in a quoted column keeps the file's quoting; IME live check with the owner | `tab-surface` |
| `tab-text-view` | Show as Text: the delimited mirror with forwarded edits and owner undo; read-only for Docling and Markdown; the unclosed-quote path (§5.11) | M | random edits in the text view leave the owner's serialization equal to the mirror's text; ⌘Z in either view undoes the last step from either; a file with an unclosed quote opens as text with its reason and becomes a grid once fixed | `tab-surface` |
| `tab-bench` | 10 k, 100 k and 1 M-row fixtures; the budgets of §5.12 as tests with a 3× margin; the edit limit set from measurement | S | the numbers recorded in this document | `tab-surface` |

**Phase 2: the editing commands.** All of them are operations in `table/ops.rkt` with thin commands, one undo
step each, and they work in every host.

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `tab-rows-cols` | insert, delete and move rows and columns around merges; ghost row and column; rename | M | each is one undo step; untouched rows save verbatim; IDs follow; merges extend and shrink as §5.7 says | `tab-surface` |
| `tab-clipboard` | copy as TSV and HTML (a small pasteboard writer), paste ranges with Excel's semantics, `table/clipboard.rkt` | M | ranges from Excel, Numbers and Sheets (recorded pasteboards) land cell for cell; `paste-table-test` unchanged and green; Word pastes a copied range as a table (live) | `tab-surface` |
| `tab-fill` | Fill Down, Fill Right, Clear Contents, ⌘Return, Space on checkboxes (§5.6) | S | filtered selections touch visible rows only; one undo step each | `tab-cell-edit` |
| `tab-find` | the find bar's scope, Whole Cell, Replace All in a column (§5.5) | M | Replace All on 100,000 rows under 300 ms and one undo step; the report counts cells | `tab-surface` |
| `tab-sort-filter` | Sort Rows…, the header menu, Filter… (values and conditions), Clear Filter, Save Filtered Rows As… (§5.4) | M | the sort is stable and typed; a table with vertical merges refuses with its reason; a filter never changes any file; the status bar's counts are right | `tab-surface` |
| `tab-dedupe` | Remove Duplicates… with Select Them and Remove (§5.8) | S | the count shown before acting equals the rows removed; the first of each is kept | `tab-sort-filter` |
| `tab-split-merge` | Split Column…, Merge Columns… (§5.7) | M | Split then Merge with the same separator is the identity; one undo step each; a column crossed by a merge refuses | `tab-rows-cols` |
| `tab-types` | inference, the header menu, date, checkbox and choice display and editing, overrides in `store.rkt` (§5.9) | M | inference is right on the corpus; editing writes the column's own vocabulary and format; an unparseable cell is never changed | `tab-cell-edit` |
| `tab-hosts` | Edit Table in Grid for a note's pipe table and for a Docling table snip, and Copy Table to New Table Document (§2.5) | M | Done on a note's table is one patch and one undo step in the note; in a Docling document it is one snip replacement in `text%`'s undo; the copy is a new untitled document | `tab-surface`, `tab-markdown`; for Docling, Track 2's `dl-table-edit` |

**Phase 3: later.**

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `tab-assistant` | `get_table` and `propose_table_edits`/`propose_rows` (§7) in the assistant's tool layer, suggestions in the shared panel | M | anchors survive a sort; an outdated suggestion shows both texts; Accept All is one undo step; recorded conversations replay; the same tools work on a Docling table | `as-tools-edit`, Track 3's panel, `tab-surface` |
| `tab-xlsx-import` | `.xlsx` import into a new table document (§1.2) | L | the cached values of every sheet in a test workbook import exactly; dates use the right epoch; merged ranges become merges; Save never writes over the imported workbook | `tab-surface` |
| `tab-xlsx-write` | an `.xlsx` serializer for a new single-sheet workbook, if decision 8 says so | M | Excel and Numbers open the file with the table's text, merges and header row | `tab-formats` |
| `tab-dat` | Concordance and Relativity `.dat` as a delimited dialect (§1.2) | S | a sample load file round-trips byte-exact | `tab-delimited` |
| `tab-library` | tables in the Library index, for example a closing checklist's due dates in the Today view (DESIGN.md `:617` says "a live view over the same TODO/agenda machinery") | M | decision 10 first | `tab-types` |

The minimum useful release is phase 0, phase 1, `tab-rows-cols`, `tab-clipboard`, `tab-fill` and
`tab-sort-filter`. That gives a table that opens, edits, pastes, fills, sorts and saves as CSV, TSV, Markdown or
Docling, without changing a byte it wasn't asked to change. By the sizes above that is an estimated five weeks after
Track 1's `rd-surface`, most of it parallel with the other tracks.

## 9. The spike: `tab-spike-grid`

It follows the convention of the old spike `webview-embed.md`:
- one script (the old spike `table-grid.rkt`, with `--visible`, `--png DIR` and `--cycles N`; the planned `--nstable`
  was not built);
- one `PASS`, `FAIL` or `NOT RUN` line per check, and exit 0 when nothing FAILs (NOT RUN is listed and marks the
  verdict provisional);
- nothing judged by looking: geometry read back from views, pixels from bitmaps or `cacheDisplayInRect:`, focus
  from `firstResponder`, releases counted in `-dealloc`;
- the no-front process global and two watchdogs;
- a GO or NO-GO verdict with its conditions.

The data is a generated 1,000,000-row table behind the real model, or a stub with the same interface if the spike
runs before `tab-model`, plus the corpus's 6 × 8 Docling table for merges.

**A. The painted grid**

1. **Paint budget.** In a real `canvas%` at 2× (window at alpha 0, as #422), 45 × 12 visible cells of the 1 M-row
   table: `on-paint` median under 8 ms and 95th percentile under 16 ms over 200 scroll steps spread end to end.
2. **Scrolling.** Synthetic wheel events move the view by whole rows, without drift, to the last row and back.
   Live: trackpad momentum.
3. **Overlay editor.** A `panel%` subclass whose `place-children` puts an `editor-canvas%` (a one-line `text%`)
   exactly over cell (r, c): its frame matches the painted cell rectangle within 0.5 pt at 1× and 2×, after a column
   resize, after scrolling, and on a merged cell. It is above the grid in subview order, and the pixel at the
   cell's center is the editor's background.
4. **Focus and keys.** Typing "x" in the grid opens the editor holding "x"; Return commits and moves down; Tab
   commits and moves right; Escape restores the old text; afterwards `firstResponder` is the grid canvas's view
   again, and arrow keys move the selection (and step over merges as one cell).
5. **Menus while editing.** ⌘Z, ⌘S and ⌘C, sent through the frame while the editor has focus, reach the frame's
   key handling and run the right commands: the cell's own undo while editing, the owner's after commit.
6. **Input methods.** Marked text set programmatically through the editor view's `NSTextInputClient` commits as one
   cell edit, and nothing reaches the owner before the commit. Live with the owner: Japanese input, the accent
   pop-up, dictation.
7. **Hit-testing and selection.** Clicks, drags and ⇧-clicks map to the right cells at column boundaries, inside
   merges, after resizes and at 2×; the painted selection matches the model's range (pixels read back).
8. **Goldens.** The painter on a `bitmap-dc%` at 1× and 2×, light and dark, the Docling table's spans and header
   cells included, matches committed goldens through `tests/ui-harness.rkt`.
9. **VoiceOver, minimum.** When the active cell moves, the canvas's view has `accessibilityLabel` "Status, Open,
   row 12" and an announcement is posted. Read back through the accessibility API; live, the owner hears it.
10. **Release.** Twenty open-and-close cycles free every canvas and editor view; neither RSS nor the Racket heap
    trends upward.

**B. `NSTableView` in a `panel%`, the comparator**

1. **Hosting.** A view-based `NSTableView` in an `NSScrollView`, a subview of the panel's client handle with
   autoresizing mask 18, follows window and split resizes exactly.
2. **Large data.** A data source over the same 1 M-row model: scrolling end to end asks only for visible cells
   (counted); frame time recorded beside A1's.
3. **Editing.** An `NSTextField` cell edits and commits through the delegate as one owner operation; Escape
   cancels.
4. **Rectangular selection and merges.** A subclass tracks a mouse drag across cells and draws a 3 × 4 range, and
   draws the Docling table's merged cells. PASS if it takes under about 150 lines and survives scrolling and column
   moves; otherwise FAIL with what broke.
5. **Keys while first responder.** ⌘Z, ⌘S and ⌘D reach racket/gui's menus and keymaps while the table view has
   focus. This is the open question Track 1 shares.
6. **VoiceOver.** The native cells expose their row, column and value (read through the accessibility API).
7. **Release.** As A10, with `-dealloc` counted.

**Verdict rule.**
- **GO painted** if A1, A3, A4, A5, A7 and A10 pass. If A3 or A4 fails while the rest pass, it is still GO
  painted, with editing in the cell bar (§5.3). A6 and A9 failing are recorded as risks, not blockers, since
  racket/gui's editors elsewhere have the same limits.
- **GO `NSTableView`** if A1 fails and B1 to B5 and B7 pass, with B4's custom selection and merges in the plan.
- **The `WKWebView` grid** comes into question only if both fail, and then it is an owner decision (it needs a
  JavaScript grid, either ours or vendored, `DEVELOPMENT.md:41`).

**Result (2026-10-17; the old spike `table-grid.md` has the measurements).** 19 PASS, 1 FAIL, 8 NOT RUN.

| | Result |
|---|---|
| A1 | **FAIL**: median 9.1–10.9 ms on a quiet machine (12–21 ms under load), budget 8; p95 11.7–12.2 ms, budget 16 |
| A2, A3, A4, A5, A6, A7, A8, A9, A10 | PASS (A2's trackpad, A3's 1×, A4's click and keys, A5's native keys, A6's real input methods, A7's real mouse, A9's spoken VoiceOver: NOT RUN) |
| B1, B2, B3, B4, B6, B7 | PASS |
| B5 | PASS with a `keyDown:` that forwards command keys to racket/gui; a plain `NSTableView` delivers none; the native pass is NOT RUN |

**By the verdict rule: GO `NSTableView`, provisional on B5's native key pass**, because A1 fails and B1–B5 and B7 pass;
A4, A5 and A7 also have a half that needs a real window, and decide whether the painted grid stays viable. The painted grid is not ruled out: A3–A10 pass and A1 misses by 1–3 ms on the median.
Facts the rule does not weigh: a 3-row wheel step costs 0.55 ms natively and about 10 ms painted, while a jump costs
8–32 ms natively; only the native table is exposed to VoiceOver as a table; rectangular selection and merged cells
fit in 74 lines of `NSTableView` subclass (merges as overlay views); the A1 threshold came from a bitmap-dc% on
repeated strings, which a real canvas on real data does not reach. The owner decides (§10, decision 3).

## 10. Decisions for the owner

| # | Decision | Options | Recommendation |
|---|---|---|---|
| 1 | Owner of a table | **decided by the owner, 2026-10-17:** a generic table model; formats are serializers; it works with Docling tables | — (recorded; §2) |
| 2 | Cell anchors and staleness | `((row-id . column-id) . offset)` with "resolve, then compare the old text" / the same locator with Track 0's `anchor-stale?` as is | resolve and compare: suggestions survive sorting (§2.6); this relaxes staleness for tables only |
| 3 | The grid control | painted / `NSTableView` / `WKWebView` | **the spike ran (§9, "Result"): by the rule, `NSTableView`, provisional on B5's live key check.** `WKWebView` is not needed. Owner's call between the two; the write-up gives the numbers and a reading |
| 4 | ⌘D and ⌘R in tables | Fill Down and Fill Right / leave ⌘D for a future "select next occurrence" | Fill Down and Fill Right, in the table keymap only |
| 5 | Where column-type overrides live | machine-only state / a schema file beside the table / nowhere (inference only) | machine-only state; a format that can carry types writes them when one exists |
| 6 | Menus | a Table menu in place of Format for table documents / the commands in Format | a Table menu, as Numbers has; Format is absent, as for code |
| 7 | Sorting and filtering | sort changes the table and filter is view state / both view state / both change it | sort changes it (one undo step); filter is never saved |
| 8 | `.xlsx` | import later and a new-workbook serializer later / import only / out entirely | import later; the serializer only if asked for; never over an imported workbook |
| 9 | Edit limit | the proposed 256 MB, read-only above / no limit / lower | set by `tab-bench`; read-only with a reason above it |
| 10 | Tables in the Library and Today view | later item `tab-library` / never | later, once types exist |
| 11 | Concordance `.dat` | later dialect / out | later dialect, after litigation features return |
| 12 | The text view of delimited files | a `text%` mirror whose edits are forwarded to the owner (undo kept across both views) / a hand-over that makes a plain `buffer%` the owner while text is shown (undo history cut at each switch) | the mirror. A `text%` cannot refuse an edit and take it back safely, so the mirror applies the keystroke and forwards it in the same edit sequence. The model stays the one owner (§5.11, risk 5) |
| 13 | Save As to a format that can't hold everything | confirm with the list of what is lost / refuse / save silently | confirm with the list (§3.2) |
| 14 | Docling table edits inside a Docling document | **agreed with Track 2, 2026-10-17:** a new table value and a snip replacement per edit | — (recorded; §2.5) |
| 15 | Where the model lives | `rackmac/table/` inside the app / a sibling package `rackmac-table/` now | inside the app, by Track 2's rule for `rackmac/docling/`; a package when a consumer outside the app appears |

## 11. Risks and open questions

1. **The overlay editor in racket/gui.** Verified by the spike (A3, A4 pass, with the traps in §5.3); a real click and
   real keys are NOT RUN. The cell bar remains a complete fallback.
2. **Accessibility.** A painted grid is invisible to VoiceOver without help. A9's label-and-announce passes but gives
   one labelled element, not rows and columns. `NSTableView` is the full answer (B6) at the cost of B4 and B5, both of
   which the spike showed are affordable. Law firms can have accessibility obligations,
   so the owner should weigh this in the verdict.
3. **Memory at a million rows.** Racket CS strings use 4 bytes per character, so a 120 MB file is about 500 MB of
   source string before any column is parsed. Mitigation (reserved, not scheduled): the model keeps the UTF-8 bytes,
   rows keep byte slices, and cells are decoded on demand. Built only if `tab-bench` shows real files at that size.
4. **Provenance bookkeeping.** Every operation must leave each row's provenance either intact or cleared, never
   stale. A stale slice would write old text over an edit. Mitigation: `tab-model`'s random-operation property
   test compares a save against a fresh serialization of the same model, cell by cell.
5. **The text-view mirror.** Forwarding from `after-insert`/`after-delete` should catch every path into a `text%`,
   but drag and drop and input methods are where that kind of mirroring usually breaks. Mitigation: the
   random-edit property test in `tab-text-view`, and the hand-over fallback of §5.11.
6. **Docling's derived `grid` and new cell kinds.** How `docling-core` fills an uncovered slot, and whether rich
   table cells appear in files people have, are unverified (§3.4). Mitigation: `tab-docling` checks them against
   `docling-core` 2.101.1 through Track 2's oracle before anything writes a Docling table.
7. **Two table representations in Docling mode for a while.** Track 2's read-only snip uses its own `cell` struct
   until `dl-table-edit`, when Track 2 has agreed to switch it to the model (§2.5). What remains is timing:
   `table/model.rkt` and `table/docling.rkt` should exist before `dl-table-edit` starts.
8. **Wrong dialect.** A comma CSV whose text is full of semicolons could be read as semicolon-separated.
   Mitigation: consistency across 100 records, the extension as a prior, and the format segment to re-read; a wrong
   guess never rewrites the file.
9. **Encodings on Windows.** Excel for Windows' plain "CSV" is written in the system code page. Windows-1252 covers
   Western Europe and the US; other code pages (and old Mac Roman exports) fall back to Latin-1 with a note, as
   today. Open question: whether an encoding menu (re-open as…) is wanted now or later.
10. **Cells that start with `=`, `+`, `-` or `@`.** Rackmac never evaluates them, but Excel does when a shared CSV
    is opened ("CSV injection"). Open question: a quiet marker on such cells, or nothing.
11. **How many rows a person really has.** The budgets assume closing checklists in the hundreds, privilege logs in
    the tens of thousands, and e-discovery exports up to a million rows. If the owner's files are much larger, risk
    3's reserve comes forward.

**Scripts behind the numbers** (kept in the session scratchpad, not committed):
- a round trip of 14 fixtures through `buffer%`'s `load-path!`/`save-to!` and through `decode-file`/`encode-text`
  on `main`;
- a `text%` CR probe;
- timings of `decode-file`, the record scan, `text%` insert, patch, undo and `get-text` at 10 k, 100 k and 1 M rows;
- `list-ref` lookups as `list-box%`'s `get-cell` does them;
- grid painting on a 2× `bitmap-dc%`;
- `decode-file`'s profile;
- a full field parse, sort, filter, duplicate check and body rebuild at 100 k and 1 M rows;
- the projection sizes of §7;
- a survey of the Docling corpus's tables (keys, spans, `grid` coverage) on `docling-mode`.

`tab-bench` and `tab-docling` turn the relevant ones into tests.
