# Docling mode: a native viewer and editor for DoclingDocument files

_Track 2's design, 2026-10-17. It answers the owner's request for "a mode that can only read and write docling using
only the features that docling supports, so a human could see exactly what a docling document is supposed to
communicate": a native, WYSIWYG view of a `DoclingDocument` JSON file that can also edit it, with nothing added that
Docling cannot express. It builds on the **Shared foundations** that the owner approved on 2026-10-17
([DESIGN.md](../DESIGN.md) §1): one owner per document, the bytes-first codec, `document<%>`, one anchor, one
annotation panel, one strikethrough painter. It does not depend on the `.docx` editor (Track 1,
[RICH-DOCUMENTS-DESIGN.md](RICH-DOCUMENTS-DESIGN.md), whose §6 explains why Docling is not a native format for
redlining). This mode adds no Docling features and no redlining. Editing comments waits on the owner's decision about
[PRODUCT.md](PRODUCT.md)`:83` (Shared foundations item 8).

Owner decisions recorded here: build Docling mode, Phase 1 first (2026-10-17, "use this session for implementing the
docling mode"); the Shared foundations (2026-10-17). **Status:** Phase 1's read-only viewer is built on branch
`docling-mode` on top of Track 0 (README, "Built vs. deferred")._

**The short version.** A Docling file becomes a new Language, like Markdown. It opens in the existing `buffer%`, which
is a `text%`, and the file stays exactly what Docling wrote, byte for byte, unless the person edits it. What the
person sees is what the file says: its labels, reading order, formatting runs, literal list markers, layers and
comments, including where Docling's model is coarse (§6). About 5 to 8 weeks of work in four phases, roughly half the
`.docx` plan's 10 to 17 weeks; the read-only viewer alone is about 2 to 3 weeks.

**Standing rules honored.** No new dependency ([DEVELOPMENT.md](DEVELOPMENT.md)`:41`): the reader, writer and view are
Racket. Python's `docling-core` and the `docling` command are optional tools, used only when installed
(`PRODUCT.md:77-78`): one as a test oracle, the other behind one menu item (§7). macOS first, native controls, office
vocabulary, v0.x, tests with every issue.

## 0. What Docling files contain

The facts below come from `docling-core` v2.101.1 (schema `CURRENT_VERSION = "1.10.0"`,
`docling_core/types/doc/common/constants.py:8`) and from the 36 ground-truth files in docling's
`tests/data/docx/groundtruth/` as of 2026-10-17. Paths below are inside `docling_core/types/doc/`.

- **Top level** (`document.py:178-205`): `schema_name` `"DoclingDocument"`, `version`, `name`, `origin` (`mimetype`,
  `binary_hash`, a `Uint64` up to 2⁶⁴−1 per `common/scalars.py:8`, and `filename`), `furniture`, `body`, then flat
  arrays `groups`, `texts`, `pictures`, `tables`, `key_value_items`, `form_items` (and in this version
  `field_regions`, `field_items`), and `pages`. The tree is expressed by `{"$ref": "#/texts/12"}` pointers.
- **Every node** (`items/node.py:22-33`) has `self_ref` (its position in its array), `parent`, `children`,
  `content_layer` (`body`, `furniture`, `background`, `invisible` or `notes`, `common/content_layer.py:9-13`) and
  `meta`. **Every content item** adds `label`, `prov` (page number, bounding box, character span), `source` and
  `comments` (`items/node.py:119-130`). Floating items (tables, pictures) add `captions`, `references`, `footnotes`
  and `image` (`:204-212`). Groups carry no `prov`.
- **Text items** (`items/text.py:19-43`) have `orig` (untreated) and `text` (sanitized), an optional `formatting`
  (`bold`, `italic`, `underline`, `strikethrough`, and `script` `baseline`/`sub`/`super`,
  `common/formatting.py:8-23`) and an optional `hyperlink`. Section headers have a `level` (`:93-97`). List items
  have `enumerated` and a literal `marker`, defaulting to `"-"` (`:141-146`); the Word reader's samples store `""`
  for bullets and `"1."`, `"1.1."` and `"a)"` for numbers (`docx_lists.docx.json`). Code items have a
  `code_language`.
- **Mixed formatting** inside a paragraph is an `inline` group (`items/group.py:55-58`) of separate text items, one
  per run. The runs store no spaces at their edges (`unit_test_formatting.docx.json`: "Normal", "italic", "bold",
  …), and Docling's own serializers join them with a space (`transforms/serializer/markdown.py:1189`). So a run
  boundary always reads as a space: "**bold**," with no space before the comma cannot be expressed.
- **Comments** are a `comment_section` group (`labels.py:99`) in the `notes` layer, holding one text item whose text
  starts `[author: Name (initials), time: ISO-8601]: `. The commented item lists the group in its `comments`.
  `docx_comments.docx.json` has three. There are no replies and no resolved state.
- **Tree shape.** The Word reader nests items under headings: in `docx_comments.docx.json` the paragraph `texts/1`
  has parent `texts/0`, the title. Reading order is a depth-first walk from `body`.
- **Writing** (`document.py:3732-3781`): `save_as_json` uses `json.dumps` with indent 2 and `ensure_ascii=True` by
  default, so non-ASCII is written as `\uXXXX`, and it adds no trailing newline. `export_to_dict` drops `None`
  values (`exclude_none`, `:3847`), but a `formatting` with every flag false is still written: the formatting sample
  has both an absent `formatting` and an all-false one.
- **References are positions.** Deleting an item renumbers every `#/…` pointer after it, across all nodes
  (`_delete_items`, `document.py:1119`, renumbering at `:1176-1179`).
- **Versions** (`check_version_is_compatible`, `document.py:5504-5516`): a file is compatible when its major version
  equals the SDK's and its minor is not newer. Docling's own loader then reports `CURRENT_VERSION`; we keep the
  file's.
- Docling's `add_*` methods set `orig` to `text` when no `orig` is given (for example `document.py:1621-1622`).

## 1. File, Language and save path

### 1.1 Detection, on bytes

A Docling file's first line is `{` and its name is usually just `.json`, so neither `#:first-line` nor `#:files` can
tell it apart. Track 0 (Shared foundations item 2) gives `define-mode` a `#:sniff`: a byte regexp, or a procedure,
that sees the first 4 KB of the file **before it is decoded**, checked after `#:first-line` and before `#:files`.
Sniffing bytes rather than text is what lets the `.docx` mode claim a zip before `decode-file` locks it as binary.
`docling-mode` sniffs `{ "schema_name": "DoclingDocument"` at the start. Any other `.json` stays Plain Text. A file
written with `sort_keys=True` puts `schema_name` far from the start and is not sniffed; Set Language reaches it.

### 1.2 The first Language whose file is not its text: the codec

Every Language before this one saved what the editor holds. A Docling buffer shows a rendering, so its file goes
through the **codec** of Shared foundations item 2, a pair the Language supplies:

- **load**, bytes to editor content: decode the UTF-8 JSON, read it losslessly (§1.3), render it (§2). `load-path!`
  sets the Language on an empty editor and hands the codec the file's bytes, so the editor never holds megabytes of
  JSON only to give them back.
- **save**, document to bytes: the model (§4) written in the file's own style.

Languages without a codec keep today's path (`decode-file`, insert, `encode-text` of `document-text`). Save and Save
As write the save half's bytes. **Recovery goes through the same codec**: a snapshot stores the save half's bytes and
is restored through the load half, so a backup of a Docling document is its JSON and never the rendering.
`document-text` keeps meaning the visible text, which is what copy, find, word count and spelling want.

A file whose version is newer than the mode knows (major differs, or minor above 10) opens **read-only, with a
reason**, the one piece of buffer state that Shared foundations item 7 gives binary files, newer schemas, a `.docx`
open in Word and Review mode alike. A file that sniffs as Docling but fails to parse opens as text, with the reason in
the Activity log.

### 1.3 Reader and writer

Racket's `read-json` returns immutable `hasheq` tables, so key order is lost. `read-json*` from
`(submod json for-extension)` (`collects/json/main.rkt:72-74`, documented since Racket 8.15.0.12) keeps it, but it
has no hook for numbers: `2.50` comes back as `2.5`, and `1e-05` is written again as `1e-5` (Python writes `1e-05`).
The mode therefore has a small reader of its own (`dl-json`). It keeps each object as an ordered association list,
each number as its source lexeme, and each value's source span.

The writer follows the file's own style: indent 2, Python's `": "` and `","` separators, `\uXXXX` escapes (lowercase
hex, surrogate pairs) when the file has no raw non-ASCII characters, and the trailing newline or its absence as found.
A string whose spelling differs from what Python would write keeps its own spelling until it is edited: one file in
Docling's corpus (`xbrl/groundtruth/mlac-20251231.xml.json`) mixes `’` escapes with a raw `●`, so it was written
in more than one pass. Built as `rackmac/docling/json.rkt`: all 218 ground-truth files in Docling's repository
round-trip byte for byte (`RACKMAC_DOCLING_CORPUS`, `tests/docling-json-test.rkt`).

The float problem disappears by construction: this mode never **creates** a float. Provenance, boxes, pages and
confidences are preserve-only, and the only numbers it writes are integers (`level`, character spans). An untouched
value is written back as its lexeme; edited items keep their fields in the order they were read; new items use the
class's field order. Absent and all-false `formatting` both survive, because an item's fields are kept as read and
edits only set keys.

## 2. Rendering

Block order is reading order, a depth-first walk from `body`. The view puts one paragraph in the `text%` per text
item (or per inline group) and draws everything else as **decoration snips**, which `rackmac/doc-text.rkt` already
separates from text: they contribute nothing to `document-text` (`doc-text.rkt:36-39`).

**Positions are not file offsets here.** UI-DESIGN §5.3 (`docs/UI-DESIGN.md:734-742`) promises that a `text%`
position is always a source offset, which is why the Markdown parser, find, Go to Line, clickbacks and the index need
no offset map. A Docling document breaks that promise: a position is an offset in the rendering, and the file is
JSON. So anything that turns a position into a place in the file goes through the Language: find, spelling and the
Formatted-view consumers read `document-text` with `#:keep-positions?` and stay in rendering offsets, and a place
that must survive saving (an assistant proposal, a comment's target) is an **anchor** (Shared foundations item 4)
whose locator is `(block-id . offset)`, not a position.

| Docling | Shown as |
|---|---|
| `title`, `section_header` (`level` n) | the Title and Heading n styles of the notes view |
| `text`, `paragraph` | body text |
| `inline` group | one paragraph of runs, each with its own formatting and link; the joining space is a decoration, not text |
| `list_item` | indented by depth, with the stored `marker` as a decoration; an empty marker on an unnumbered item shows a bullet, which Docling's own Markdown writer also adds |
| `code`, `formula` | monospace, with `code_language` in the label gutter |
| `caption`, `footnote` | smaller, below their table or picture |
| `checkbox_selected`, `checkbox_unselected` | a checkbox decoration before the text |
| `table` | a grid snip with row and column spans and header cells marked (§2.1) |
| `picture` | the embedded image (a `data:` URI) or the referenced file beside the JSON, decoded only when first drawn and sized meanwhile from the document's `image.size`; a placeholder when there is none |
| furniture layer (page headers and footers) | dimmed, behind Show Page Headers and Footers (command palette) |
| `background` layer (watermarks) | dimmed, with the page headers and footers |
| `invisible` layer | hidden (a Show Hidden Text toggle is not built yet) |
| `notes` layer comments | the shared native annotation panel (Shared foundations item 6, built by Track 3): author, initials, time and text, parsed from the prefix. Until the panel exists, Phase 1 shows each comment as a line under the paragraph it annotates |
| `key_value_items`, `form_items` | read-only blocks of key and value |
| a change of `prov` page number | a page divider, as Docling's own DocLang serializer marks page breaks (`transforms/serializer/doclang.py:134-160`) |

**Formatting.** Bold, italic and underline are `style-delta%` attributes. Strikethrough is not one
(`snip-lib/racket/snip/private/style.rkt:148-171`), so it is drawn by the **one shared strikethrough painter** of
Shared foundations item 7 (`rackmac/strike.rkt`, extracted from `md-checkbox.rkt`'s `paint-cancelled!`): each
document feeds it ranges, Docling its struck runs and Markdown its `~~strike~~` spans and cancelled tasks. Sub- and
superscript come from the same module: a smaller size with `style-delta%`'s `top`/`bottom` alignment
(`style.rkt:181-182`), an approximation, not a baseline shift. Links use the existing ⌘-click (`link-at`,
`rackmac/modes.rkt:59-60`).

**The label gutter.** As Word's style area does, each block's label (`section_header 2`, `list_item`, `caption`,
`furniture`) is named in the left margin, so a reader sees the structure Docling assigned, not only its looks. No
editor gutter exists yet (nothing in `rackmac/ui/` draws one), so the labels are painted by a `'paint-document`
listener in space that `set-paragraph-margins` reserves.

**What `text%` cannot do does not matter here.** It lacks justify and per-paragraph line spacing
(RICH-DOCUMENTS-DESIGN §4.1), but Docling has neither, so the existing `buffer%` is enough and no native text view is
needed.

**Reused pieces.** The Outline sidebar (`rackmac/library/outline.rkt`) reads headings from `rackmac/headings.rkt`,
which walks the Markdown tree. Track 3 makes headings a **Language capability** (Shared foundations, file table); this
mode implements it, listing `title` and `section_header` items. ⌥⌘U (`toggle-markdown-view`,
`rackmac/md-view-commands.rkt:11-18`) is `#:when markdown-document?` today; it needs generalizing to "a Language that
has a source view" before it can show the raw JSON, read-only (decision 5). The checkbox borrows `md-checkbox.rkt`'s drawing, but `checkbox-snip%` is a
`clickable-snip<%>` (`md-checkbox.rkt:29-30`), which is a source snip (`doc-text.rkt:20`) whose text is Markdown
`[ ]`. `snip-click-at!` only clicks those (`buffer.rkt:173-182`). A Docling checkbox is a label, not text, so
`doc-text.rkt` gains a clickable decoration kind.

### 2.1 Tables

Markdown tables in Rackmac are pipe text that commands realign (`rackmac/md-tables.rkt:1-12`), not a grid. A Docling
table has cells with row and column spans and header flags, so it needs a table snip that lays out and draws the grid.
It is read-only in Phase 1 and edits cell text in Phase 3 (§8).

## 3. Edit rules

Editing changes only what Docling can say:

1. **Typing** sets the item's `text` and `orig` to the new text, as Docling's own `add_*` methods do (decision 4).
2. **Formatting part of a paragraph** (⌘B, ⌘I, ⌘U, strikethrough, superscript, subscript) splits the item into an
   `inline` group of runs. Removing the formatting so that every run matches again merges them back into one item.
   Adding or removing a link (⌘K) works the same way. Whitespace at a new run's edges moves into the joining space,
   which the view shows.
3. **Changing the label** (Format > Paragraph Type: Title, Heading 1–6, Text, List Item, Code, Formula, Caption,
   Footnote, Checkbox) changes the item's class. A `level` appears or goes for headings, `enumerated` and `marker` for
   list items, `code_language` for code; other fields are kept.
4. **Enter** splits an item into two of the same label; the new one becomes the next sibling with the same parent.
   **Backspace** at the start of an item merges it into the previous one when their labels allow it (two text items,
   two list items); otherwise it moves the caret.
5. **List markers are literal.** A new list item gets a suggested marker (the next number in the previous marker's
   pattern, or the bullet the list uses). The **Renumber List** command rewrites a list's markers. Nothing renumbers
   silently.
6. **Moving blocks**: Move Up and Move Down (⌥↑, ⌥↓) move an item with its children; Move to Furniture and Move to
   Body change `content_layer`.
7. **Tree rules.** Changing a paragraph into a `section_header` does not re-parent what follows it, unlike the
   Markdown outline. The tree stays as Docling built it until the person moves something.
8. **Tables**: cell text, adding and deleting rows and columns; spans are kept and are not created.
9. **Comments**: add, edit and delete in Docling's own layout (a `comment_section` group in the `notes` layer, the
   `[author: …, time: …]: ` prefix, a reference in the item's `comments`), from the shared annotation panel, with the
   author from the shared `author-name` setting (Shared foundations item 6). This waits on the owner's decision about
   `PRODUCT.md:83` (item 8); until then comments are shown, never written.
10. **Decorations are guarded.** Backspace only special-cases source snips (`buffer.rkt:168-171`), so the mode
    augments `can-delete?` and `can-insert?` to keep markers, gutter labels, joining spaces and page dividers from
    being deleted or typed into.
11. **Preserved untouched**: `prov`, `pages`, `meta`, annotations, `origin`, `version`, `source` and every field the
    mode does not know.

**Splitting a paragraph with `prov`.** Groups carry no `prov`, so when a paragraph from a PDF is split into runs,
each run gets a copy of the paragraph's `prov` (same page and box) with its character span recomputed by offset. The
box is then the paragraph's for every run, an honest limit listed in §6. Merging back restores the original `prov`.

## 4. Model, undo and references

**One owner: the `text%` plus its item-head snips** (Shared foundations item 1). There is **one undo stack,
`text%`'s**, and no model that is updated beside it. Text edits are `text%` edits already. Edits that are not text
(label, level, marker, layer, moves) are made undoable by carrying each item's metadata in the decoration snip at the
start of its paragraph: the **item-head snip** holds the label, level, marker, layer, parent ID and the untouched
fields (for an `inline` group, each run's too). Changing a label replaces that snip, which is an ordinary `text%`
edit, so ⌘Z undoes it. This is the `source-snip<%>` pattern (`doc-text.rkt:17`) applied to a decoration. The
alternative, registering custom undoers with `editor<%>`'s `add-undo`, is kept in reserve.

**The Docling model is derived, at save.** The codec's save half walks the paragraphs, reads each item-head snip and
the runs after it, and builds the Docling items from them; an item whose snip and text are unchanged is written from
the fields it was read with. Nothing keeps a second copy in step while the person types.

Items get **stable internal IDs** when the file is read; `#/…` references exist only in the file. On save the writer
walks the tree, assigns positions, and rewrites every reference: `parent`, `children`, `captions`, `footnotes`,
`references` and `comments`. An untouched file therefore saves byte-identical, and an edited one is renumbered the
way Docling itself renumbers after a deletion.

## 5. The package

**Settled (decision 3): inside the app, in `rackmac/docling/`.** The reader, writer and model (`json.rkt`,
`model.rkt`) are pure Racket with no GUI and are tested headless (`tests/docling-json-test.rkt`,
`tests/docling-model-test.rkt`), which was the main reason for a sibling package. A package would also need a
sibling-or-collection loader like `rackmac/markdown-lib.rkt`, an entry in `rackmac/info.rkt` and in
`tools/build-mac-app.rkt`'s embedded libraries, all shared build files, for a single consumer. If a second consumer
appears (the `.docx` assistant projection, RICH-DOCUMENTS-DESIGN §6.2), the two modules move to `rackmac-docling/`
unchanged: they require nothing from the app. The view, Language, commands and snips are app modules
(`rackmac/docling-view.rkt`, `docling-table.rkt`, `docling-picture.rkt`, `lang-docling.rkt`).

## 6. Honest limits

What the person sees is what the Docling file says, which is not always what the source document looked like:

- **No redlining.** Docling has no tracked changes, and its Word reader keeps insertions and drops deletions, so a
  converted contract reads as if every change were accepted. The view shows exactly that; it cannot show what was
  lost.
- **No comment threads.** One text per comment; no replies, no resolved state.
- **A forced space between runs.** "**bold**," shows and saves as "bold ,".
- **List numbers are text.** A marker says what the converter saw; renumbering is an explicit command.
- **Coarse provenance after edits.** A split run carries its paragraph's box.
- **"WYSIWYG" means the file, not the PDF.** Fonts, sizes, columns and page layout of the source are not in the
  model; the page image is (Phase 4's source-page pane).
- **Labels Docling does not edit** (key-value areas, forms, charts) are shown read-only.

## 7. Optional tools

- **`docling-core` as a test oracle.** When Python and `docling-core` are installed, the test suite loads every file
  the mode saved with `DoclingDocument.load_from_json` (`document.py:3784`) and runs its validators. Without them the
  test is skipped, as `rackmac-markdown`'s `commonmark` oracle is.
- **Open with Docling….** When the `docling` command is installed, File > Open with Docling… converts a PDF or `.docx`
  to a Docling JSON file beside it and opens that. Its flags are checked against the installed version's `--help`
  when the item is built; the item is absent without the command.

## 8. Phases, checks and issues

Epic **E24 Docling mode** (the number is free). Sizes as in REPLAN: `S` under half a day, `M` one to two days, `L`
three to five. Each phase lists the checks that decide it, in the PASS/FAIL style of `docs/spikes/webview-embed.md`:
one line per check, nothing judged by looking.

**Phase 1, read-only viewer** (about 2 to 3 weeks). Checks:
- every ground-truth JSON file in docling's test data parses and, unedited, serializes byte-identical (not just
  writes its original bytes back), including files saved with `ensure_ascii=False`;
- `unit_test_formatting.docx.json` renders its runs with their formatting and the joining spaces;
- `docx_comments.docx.json` anchors its three comments to the right items;
- a generated 300-page Docling JSON opens and renders in under 1 s (measured on the built viewer: the largest corpus
  files, 4 to 7 MB, open in 0.2 to 0.3 s once `decode-file`'s line-ending count no longer builds position lists);
- Save, Save As, a backup, switching Language and back, and reloading all leave the file byte-identical.

Phase 1 as built is read-only: the document is locked once styled. Item-head snips arrive with `dl-sync`, together
with the Phase 2 check that a label change undoes in one ⌘Z and decorations survive Backspace and Delete.

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| Track 0 | Shared foundations items 2 to 4 and 7: the bytes-first codec and `#:sniff`, recovery through the codec, `document<%>` and `text-projection<%>`, the anchor and edit-version counter, read-only with a reason, the strike module, the `author-name` setting | M | Markdown, plain text and code open, save and recover exactly as before; a stand-in Language with a codec saves and recovers its bytes; the existing suite passes | — |
| `dl-json` | Order- and lexeme-preserving JSON reader; writer in the file's own style (§1.3) | M | byte-identical round trip of every ground-truth file; `\uXXXX` and literal styles both kept; integers up to 2⁶⁴−1 kept | — |
| `dl-model` | Items, tree, reading order, layers, comments, tables, pictures (reading); version gate; references rewritten on save (Phase 2) | M | every ground-truth file walks without error; an unedited round trip touches nothing; a deletion renumbers exactly as Docling's `_delete_items` does on the same file | `dl-json` |
| `dl-detect` | `docling-mode` registered with `#:sniff` and its codec | S | Docling JSON opens in Docling mode, other `.json` in Plain Text; existing Language tests pass | Track 0 |
| `dl-render` | The projection of §2: styles, runs, markers, layers, toggles, page dividers, label gutter, item-head snips, guarded decorations; struck runs fed to the shared strike module | L | goldens of three samples at 1× and 2×; `document-text` equals the items' texts in reading order; the 300-page check | `dl-model`, `dl-detect` |
| `dl-table-view` | Table snip: grid, spans, header cells, captions (read-only), always fitting its line | M | the ground-truth tables with spans draw their cells in the right places (geometry checked numerically); the grid survives line wrapping at any window width | `dl-render` |
| `dl-pictures` | Embedded and referenced images, decoded when first drawn; placeholders | S | `data:` images decode; a missing file shows the placeholder; a referenced path never leaves the document's folder | `dl-render` |
| `dl-comments-view` | Comments in the shared annotation panel, parsed from the prefix (inline lines until the panel exists) | M | the three-comment check; a comment whose prefix does not parse shows its raw text | `dl-render`, Track 3's panel API |
| `dl-outline-source` | Headings capability for the Outline; ⌥⌘U read-only JSON view once the toggle is generalized | S | the Outline lists the title and section headers; ⌥⌘U shows the file's text and back | `dl-render`, Track 3's headings capability |

**Phase 2, text editing and formatting runs** (about 1 to 1.5 weeks). Checks: bolding one word of a paragraph saves
as a three-item `inline` group; unbolding it saves as one item again; both files pass the `docling-core` oracle.

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `dl-sync` | The codec's save half derives the model from the `text%` and its item-head snips (§4): `text` and `orig`, run splits and merges, `prov` rule; nothing updated beside `text%`'s undo | L | property test: random edits, save, reload equals the editor's text and runs; undo restores the previous file | `dl-render` |
| `dl-format` | ⌘B, ⌘I, ⌘U, strikethrough, super- and subscript, ⌘K on runs | M | the Phase 2 checks; each command toggles cleanly across run boundaries | `dl-sync` |
| `dl-oracle` | The optional `docling-core` validation of saved files (§7) | S | runs when installed, skips cleanly otherwise | `dl-sync` |

**Phase 3, structural editing** (about 2 to 3 weeks). Checks: Enter and Backspace split and merge items with the
right labels and parents; a label change saves with the right class fields; Renumber List rewrites only that list's
markers; a moved heading takes its children; every result passes the oracle.

| Key | Title | Size | Acceptance | Depends |
|---|---|---|---|---|
| `dl-structure` | Enter and Backspace, Paragraph Type, Move Up and Down, Move to Furniture or Body, tree rules (§3, rules 3, 4, 6, 7) | L | the Phase 3 checks; each operation one undo step | `dl-sync` |
| `dl-lists` | List items, suggested markers, Renumber List | M | markers follow the list's pattern; no marker changes without the command | `dl-structure` |
| `dl-table-edit` | Cell text, rows and columns in the table snip | L | edited tables keep their spans; the oracle accepts them | `dl-table-view`, `dl-sync` |
| `dl-comments-edit` | Add, edit and delete comments in Docling's layout from the shared panel, author from `author-name` (decision 2) | M | new comments reload with author, initials and time; deleting one removes its group and its reference | `dl-comments-view`, `dl-structure`, the owner's decision on `PRODUCT.md:83` (Shared foundations item 8) |

**Phase 4, later** (about half a week): Open with Docling… (`dl-open-with`, S, the item absent
without the command, a sample PDF converting and opening) and a **source-page pane** (`dl-source-page`, M) that shows
the embedded page image and outlines the selected item's `prov` box on it.

## 9. Decisions for the owner

| # | Decision | Options | Recommendation |
|---|---|---|---|
| 1 | Build Docling mode | yes / no | **Decided 2026-10-17: yes**, Phase 1 first |
| 2 | Comments editable in Docling files | edit them / show them read-only | Now Shared foundations item 8, one wording for `.docx` and Docling: "writes them only as that format's own attributed revisions and comments" |
| 3 | Where the core lives | sibling package `rackmac-docling` / inside the app | **Settled: inside the app** (§5); it moves to a sibling package unchanged if a second consumer appears |
| 4 | `orig` when text is edited | set it to the new text / leave the original | Set it, as Docling's own `add_*` methods do; untouched items keep theirs |
| 5 | The ⌥⌘U JSON view | read-only / editable | Read-only: a hand-edited reference can break the tree, and Phase 1 has no validator in the app |
| 6 | Newer schema versions | read-only with an information bar / refuse to open | Read-only |
| 7 | The space between runs | show it, as Docling's serializers do / hide it | Show it: the mode exists to show what the file communicates |
| 8 | Release slot for E24 | after v0.4 / with E23 / later | After v0.4; it is independent of E23. It needs Track 0 (the codec, sniffing, recovery through the codec, read-only with a reason and the strike module) to land first |
