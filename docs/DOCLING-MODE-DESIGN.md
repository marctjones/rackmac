# Docling mode: a native viewer and editor for DoclingDocument files

_This page names `DESIGN.md`, which was deleted on 2026-12-24: git history has it, and [DECISIONS.md](DECISIONS.md), "Carried over", has what Marc decided in it._

_Track 2's design, 2026-10-17. It answers the owner's request for "a mode that can only read and write docling using
only the features that docling supports, so a human could see exactly what a docling document is supposed to
communicate": a native, WYSIWYG view of a `DoclingDocument` JSON file that can also edit it, with nothing added that
Docling cannot express. It builds on the **Shared foundations** that the owner approved on 2026-10-17
(DESIGN.md (git history) §1): one owner per document, the bytes-first codec, `document<%>`, one anchor, one
annotation panel, one strikethrough painter. It does not depend on the `.docx` editor (Track 1,
[RICH-DOCUMENTS-DESIGN.md](RICH-DOCUMENTS-DESIGN.md), whose §6 explains why Docling is not a native format for
redlining). This mode adds no Docling features and no redlining. Editing comments waits on the owner's decision about
[PRODUCT.md](PRODUCT.md)`:83` (Shared foundations item 8).

Owner decisions recorded here: build Docling mode, Phase 1 first (2026-10-17, "use this session for implementing the
docling mode"); the Shared foundations (2026-10-17); the Reading view's decisions R1 to R7 (2026-10-19, §11.8).
**Status:** Phases 1 to 4 are built (§10); the Reading view (§11) is built on branch `claude/agitated-morse-1f1536`
(§11.10), not yet merged._

**The short version.** A Docling file becomes a new Language, like Markdown. It opens in the existing `buffer%`, which
is a `text%`, and the file stays exactly what Docling wrote, byte for byte, unless the person edits it. What the
person sees is what the file says: its labels, reading order, formatting runs, literal list markers, layers and
comments, including where Docling's model is coarse (§6). About 5 to 8 weeks of work in four phases, roughly half the
`.docx` plan's 10 to 17 weeks; the read-only viewer alone is about 2 to 3 weeks.

**Standing rules honored.** No new dependency ([DEVELOPMENT.md](DEVELOPMENT.md)`:41`): the reader, writer and view are
Racket. Python's `docling-core` and the `docling` command are optional tools, used only when installed
(`PRODUCT.md:77-78`): one as a test oracle, the other behind one menu item (§7). Fully cross-platform (macOS, Windows,
Linux), office vocabulary, v0.x, tests with every issue.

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

**Positions are not file offsets here.** The old UI design §5.3 (git history, lines 734-742) promises that a `text%`
position is always a source offset, which is why the Markdown parser, find, Go to Line, clickbacks and the index need
no offset map. A Docling document breaks that promise: a position is an offset in the rendering, and the file is
JSON. So anything that turns a position into a place in the file goes through the Language: find, spelling and the
Formatted-view consumers read `document-text` with `#:keep-positions?` and stay in rendering offsets, and a place
that must survive saving (an assistant proposal, a comment's target) is an **anchor** (Shared foundations item 4)
whose locator is `(block-id . offset)`, not a position.

The table below is what Phase 1 built. §11 (Reading view, 2026-10-19) proposes how it should look to a person, from ten
real files, built on 2026-10-19 (§11.10); where the two differ, §11 is what the page does.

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
2. **Formatting part of a paragraph** (⌘B, ⌘I, ⌘U, strikethrough, superscript, subscript, ⌘K) splits the item
   into an `inline` group of runs. **It applies to whole words**: a run boundary always reads as a space (§0, §6), so
   a boundary inside a word would add a space to the text; the selection is widened to the words it touches (a caret
   takes its word), the runs are split at the spaces around those words, and the space at each split becomes the
   joining space. Merging does the reverse, so the paragraph's text, and every position in it, never changes.
   Toggling is Word's: on unless every selected word has it. Removing the formatting so that touched neighbours
   look alike again merges them, and a paragraph that is one run again is one item again. Adding or removing a link
   works the same way (`rackmac/docling/format.rkt`, `docling-view.rkt` `docling-format!`).
3. **Changing the label** (Paragraph Type: Title, Heading 1–6, Text, List Item, Code, Formula, Caption, Footnote,
   Checkbox) changes the item's class. A `level` appears or goes for headings; `enumerated` and `marker` for list
   items (a new list item has marker "" and is not enumerated, until the list commands say otherwise); a
   `code_language` ("unknown") for code; other fields are kept. Heading n is `section_header` with `level` n, as
   Docling's Word reader writes it. A paragraph that is an inline group gets a host item to carry the label.
4. **Enter** splits an item into two of the same label. The first half stays the item (so does its `prov`); the
   second is a new item that is the next sibling with the same parent, **takes over the first's children** (so the
   page's order is the tree's order) and has runs of its own (the runs after the caret, the run at the caret cut in
   two). A caret at the very end leaves the new item one empty run with the look of the last, so typing goes on
   in it. **Backspace** at the start of an item merges it into the one before it on the page when their labels allow
   it (the same label and level, or both plain text, in the same layer): the text follows without a break, the
   later item's other runs follow with their looks, its children and comments go to the earlier one and its items
   are deleted (references renumber as `_delete_items` does). Otherwise the caret moves to the end of the
   paragraph before. Each is one undo step.
5. **List markers are literal.** A new list item gets a suggested marker (the next number in the previous marker's
   pattern, or the bullet the list uses). The **Renumber List** command rewrites a list's markers. Nothing renumbers
   silently.
6. **Moving blocks**: Move Up and Move Down (⌥↑, ⌥↓) swap a block, with its children, with the sibling before or
   after it (a sibling is a block or a group, such as a list, under the same parent; one with no blocks under it
   stays in front of the sibling it preceded); at the first or last sibling they do nothing. Move to Furniture and
   Move to Body change `content_layer` of the item (and, for a paragraph of runs, its group and runs).
7. **Tree rules.** Changing a paragraph into a `section_header` does not re-parent what follows it, unlike the
   Markdown outline. The tree stays as Docling built it until the person moves something.
8. **Tables**: cell text, adding and deleting rows and columns; spans are kept and are not created.
9. **Comments**: add, edit and delete in Docling's own layout (a `comment_section` group in the `notes` layer, the
   `[author: …, time: …]: ` prefix, a reference in the item's `comments`), from the shared annotation panel, with the
   author from the shared `author-name` setting (Shared foundations item 6). Item 8 was approved on 2026-10-18 and
   `dl-comments-edit` is built (§10.7).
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

Epic **E24 Docling mode** (the number is free). Sizes as in the old re-plan: `S` under half a day, `M` one to two days, `L`
three to five. Each phase lists the checks that decide it, in the PASS/FAIL style of the old spike `webview-embed.md`:
one line per check, nothing judged by looking.

**Phase 1, read-only viewer** (about 2 to 3 weeks). Checks:
- every ground-truth JSON file in docling's test data parses and, unedited, serializes byte-identical (not just
  writes its original bytes back), including files saved with `ensure_ascii=False`;
- `unit_test_formatting.docx.json` renders its runs with their formatting and the joining spaces;
- `docx_comments.docx.json` anchors its three comments to the right items;
- a generated 300-page Docling JSON opens and renders in under 1 s (measured on the built viewer: the largest corpus
  files, 4 to 7 MB, open in 0.2 to 0.3 s once `decode-file`'s line-ending count no longer builds position lists);
- Save, Save As, a backup, switching Language and back, and reloading all leave the file byte-identical.

Phase 1 as built was read-only. `dl-sync` made the page editable (§10.1): item-head snips start every paragraph and
the document is locked only for a schema newer than the mode reads. The Phase 2 check that a label change undoes in
one ⌘Z arrives with `dl-structure`, which is the first thing that replaces a head.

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

The Reading view's decisions (R1 to R7) are in §11.8.

## 10. Status and next steps (2026-10-18)

This section is the brief for whoever continues Track 2 in a fresh session. `main` holds Phase 1, Track 0, `dl-sync`,
`dl-format`, `dl-oracle`, `dl-comments-view` and `dl-outline-source` (merged at `a87237d`/`bb9c33b`). Branch
`claude/charming-bose-9b6ab2`, cut from `main` at `bb9c33b`, adds `dl-structure`, `dl-lists`, `dl-open-with` and
`dl-source-page` (§10.1, last rows). It is unpushed and not merged: the lead merges. Only `dl-table-edit` (waits
for Track 4's table model) and `dl-comments-edit` (waits for the owner's decision, item 8) are left.

### 10.1 What is built

| Commit | What |
|---|---|
| `46e43de`, `bf9f6ba` | this document, moved to `docling-mode` and brought in line with DESIGN.md §1, Shared foundations |
| `684262e` | **Track 0**, Shared foundations items 2–4 and 7 (§10.4) |
| `900c303` | Track 0 fix: a `#lang` first line beats a codec Language that claims a file by `#:files` |
| `bb19807` | **Docling Phase 1**: the read-only viewer. `rackmac/docling/json.rkt` and `model.rkt` (pure), `rackmac/docling-view.rkt`, `docling-table.rkt`, `docling-picture.rkt`, `lang-docling.rkt`; ten Docling sample files in `tests/data/docling/` (MIT); README, DEVELOPMENT.md and CI updated |
| `e67ec8f` | Track 0 follow-up for Track 4: `decode-text` (no line-ending change), no normalize pass without a CR, a one-pass `normalize-eol` |
| `c0b54d1` | `main` merged in (Track 3's panel API and Comments panel, the Pollen test fix) |
| `8dcd005` | **`dl-comments-view`** and **`dl-outline-source`**: comments in the shared panel, the Outline capability, Show JSON; `docling-comments-test` 7, `docling-outline-test` 4 |
| `372cb06` | `define-mode` records its srcloc for Show Definition (`mode.rkt`, `register-mode! #:site`; Track 3's request) |
| `9fbe975` | **`dl-format`**: `rackmac/docling/format.rkt` (pure, whole-word toggles and links), `docling-view.rkt` `docling-format!` (one undo step), Bold/Italic/Strikethrough/Insert Link through `md-format.rkt`'s new `inline-format` local, Underline (⌘U), Superscript, Subscript; `docling-format-test` 9, `docling-format-edit-test` 8, format edits in the lens-law editor test |
| `b2742c2` | **`dl-oracle`**: `tests/docling-oracle.rkt`, `docling-oracle-test.rkt` (skips without docling-core) |
| `baf0fcb` | `main` merged in at `92e1668` (Track 1's read-only `.docx` view, the extension-guard fix, Track 4's spike) |
| `7ad8bb6` | **`dl-sync`** (branch `track-2-docling-editor`): the page is editable. `rackmac/docling-edit.rkt` (item-head and join snips, `editor-blocks`, the edit guard, the paste converter), `rackmac/docling/sync.rkt` (pure: `blocks->jdoc`, `delete-items`, `tree-problems`), the view styling from the snips, `buffer.rkt`'s `edit-guard` local and head-snip caret rule, `doc-text.rkt`'s `head-snip<%>`; the `docling-enter` command (does nothing yet). Tests: `docling-sync-test` 10, `docling-sync-law-test` 2 and `docling-edit-law-test` 2 (rackmac-lens laws on random documents from `tests/docling-gen.rkt`), `docling-edit-test` 16 |
| `d5e92cd` | **`dl-structure`, save half**: `docling/sync.rkt` writes new items, deletes merged-away ones, rewrites each parent's `children` in the page's order, relabels with the fields each label carries (§10.6, "Structure"); `docling/structure.rkt` (the pure page commands); `tests/docling-structure-law-test.rkt` and `docling-structure-model.rkt` (lens laws against a forest model) |
| `6200e66` | **`dl-structure`, editor half**: Enter (`docling-enter`), Backspace (`docling-backspace`), Paragraph Type (one command per type; since the menu commit, in the Paragraph menu), Move Up/Down (⌥↑ ⌥↓), Move to Furniture/Body; `docling-view.rkt` "structure"; undo/redo of a structural step keeps its line breaks. Tests `docling-structure-test` (28), `docling-structure-edit-law-test`, structural cases in `docling-oracle-test` |
| `79f0e51` | **`dl-lists`**: `docling/markers.rkt`, suggested markers on Enter, `docling-renumber-list`, `docling-list-numbered`, `docling-list-bulleted`; `docling-lists-test` |
| `151f60e` | **`dl-open-with`**: `docling-open.rkt`, `docling-open-test` (a stand-in `docling`); **`dl-source-page`**: `docling-source-page.rkt`, `docling-show-source-page`, `docling-source-page-test` |

Final run on the branch tip (`19dc0dd`, compiled): 1,398 app tests, 5 rackmac-lens, 158 rackmac-markdown, 103 rackmac-docx, no
failures (docx-view-test's 2 s budget passed on a quiet Mac). Tests at `c0b54d1`: `raco test tests` passes, 1142 tests, 0 failures (the whole directory, `pollen-server-test.rkt`
included). At `7ad8bb6`: 1233 app tests, 158 rackmac-markdown, 5 rackmac-lens, 103 rackmac-docx, 0 failures. Docling's own tests: `docling-json-test` 10, `docling-model-test` 10, `docling-view-test` 24; Track 0's
`codec-test` 16. All 218 ground-truth files in Docling's repository round-trip byte for byte
(`RACKMAC_DOCLING_CORPUS=<a docling checkout> raco test tests/docling-json-test.rkt`). The largest, 4 to 7 MB, open
in 0.2 to 0.3 s.

What Phase 1 shows (§2): reading order; titles and section headers in the note heading styles; runs with the five
formatting flags and links; list markers as stored; tables as a grid snip with merged cells; pictures decoded on
first draw; dimmed furniture; a "Page n" line where provenance changes page; the label gutter; comments as inline
lines under their paragraph (since `8dcd005` they are in the Comments panel). Show Block Labels and Show Page
Headers and Footers are palette commands; their settings are in Settings, category Docling. Since `7ad8bb6` the page
is editable (§10.6): text, and since `9fbe975` formatting; only a schema newer than the mode reads is read-only.
Latest full run (tip `372cb06`): 1301 app tests, 158 rackmac-markdown, 5 rackmac-lens, 103 rackmac-docx; the only
failures were environmental (below).

### 10.2 Next work items, in order

Sizes as in §8 (`S` under half a day, `M` one to two days, `L` three to five).

1. **`dl-sync`** (L): **done at `7ad8bb6`** (§10.1, §10.6).
2. **`dl-format`** (M): **done at `9fbe975`** (§3 rule 2: whole words).
3. **`dl-oracle`** (S): **done** (`tests/docling-oracle.rkt`, `docling-oracle-test.rkt`): validates saved files with
   `docling-core` when installed; skips otherwise. **Not yet run against docling-core** (not installed on the
   development Mac): the first run where it is installed is the real check.
4. **`dl-comments-view`** (M): **done** (§10.6). 
5. **`dl-outline-source`** (S): **done** (§10.6). The Outline lists titles and section headers; Show JSON (⌥⌘U) is
   its own command, `toggle-docling-source`, not a generalization of `toggle-markdown-view`: that command's menu
   title ("Show Markdown Source") is fixed text, so it cannot read right on a Docling page. If a menu entry that
   works for every Language with a source view is wanted, it needs titles that can be computed (`command.rkt`,
   Track 3) and a `source-view` local; the Docling command would then fold into it.
6. **`dl-structure`** (L): **done** (`d5e92cd`, `6200e66`; §3 rules 3, 4, 6, 7; §10.6 "Structure").
7. **`dl-lists`** (M): **done** (`79f0e51`; §3 rule 5): suggested markers, Renumber List, Make List Item
   Numbered/Bulleted. Nothing renumbers silently (`docling-lists-test`).
8. **`dl-open-with`** (S): **done** (`151f60e`; `rackmac/docling-open.rkt`). Written against the CLI as documented
   (`docling --to json --output <folder> <source>` writes `<folder>/<name>.json`); **not run against a real
   `docling`** (not installed on the development Mac); the tests use stand-in scripts. The first run with it
   installed is the real check, especially the output file name and the `--help` flag check.
9. **`dl-source-page`** (M): **done** (`151f60e`; `rackmac/docling-source-page.rkt`). It is a window of its own
   (command "Show Source Page", Paragraph menu), not a pane, because the panel API has no image view. No sample
   file has a page picture (`pages.<n>.image`), so only the outline mode was seen on real data; the picture path is
   tested with a generated PNG.
10. **`dl-table-edit`** (L): on Track 4's shared table model (§10.3). **Not started, blocked.** The snip carries a
    `rackmac/table/model.rkt` value and runs `rackmac/table/ops.rkt`; each edit replaces the snip. The structure
    machinery is ready for it: a table is a block (`entry`) like any other, a new block kind only needs a
    patch in `sync.rkt` `blocks->jdoc` (today only text blocks are patched, created and deleted).
11. **`dl-comments-edit`** (M): **done** (§10.7). Structure commands already keep a
    merged-away item's comments on the item that absorbed it (`place-absorbs`).
12. **The Reading view** (§11, 2026-10-19): thirteen issues, #508 `dl-render-tool` to #520 `dl-page-color`
    (§11.9). **Built** on branch `claude/agitated-morse-1f1536` (§11.10), not yet merged; the owner accepted
    decisions R1 to R7 (§11.8) on 2026-10-19.

**Changes outside Docling's files:** two. `frame.rkt`: "Paragraph" added to `menu-titles` (one line). `tests/menu-snapshot-test.rkt`: `snapshot-menu` leaves out an item
labelled "Open with Docling…", which exists only on a Mac that has the `docling` command. Nothing else shared was
touched (`md-format.rkt`, `commands.rkt`, `modes.rkt`, `app.rkt`, `toolbar.rkt` are as they were; `lang-docling.rkt` is required by
`modes.rkt` already). `buffer.rkt`, `mode.rkt` and `doc-text.rkt` are unchanged.

**Things that need an owner or lead decision, left open on purpose:**
- *Menus and toolbar* (done after the first report, on the owner's request). A **Paragraph** menu (Paragraph Type: Title,
  Heading 1–6, Text, List Item | Code, Formula, Caption, Footnote, Checkbox | Move Paragraph Up/Down, Move to
  Furniture/Body | Renumber List, Make List Item Numbered/Bulleted | Show Source Page), and a toolbar group scoped to
  `'docling-mode` (B, I, U, Link, a ¶▾ Paragraph Type popup, •, 1., ↑, ↓, source page, JSON toggle). The mechanism: a
  command's `#:menu "Paragraph"`; `frame.rkt` shows a top menu only while one of its commands applies, so the menu exists
  on Docling pages only; the one shared hunk is "Paragraph" in `menu-titles` (`frame.rkt`) so it sits after Format
  instead of after Help. Menu-snapshot goldens did not change. Shortcuts are not shown in the menu (only global-keymap
  bindings are; ⌥↑/⌥↓ are in the Docling keymap and in the help text). Tests: `tests/docling-menu-test.rkt`.
- *Enter at the end of a heading* makes another heading (§3 rule 4: same label), not body text as Word does.
- *Paragraph Type: List Item* on a paragraph whose parent is not a list group writes a `list_item` outside a list
  group (§3 rule 3 changes the class fields only). Not run through `docling-core`.
- *`docling-core` has still never been run* on any saved file (§10.1, `dl-oracle`), including the new structural
  cases in `docling-oracle-test.rkt`.

### 10.7 `dl-comments-edit` (#457), built 2026-12-08, branch `claude/intelligent-dewdney-ce5287`

Add, edit and delete comments in a Docling page, from the shared Comments panel. The provider's capabilities are
`'(add edit delete)`; Docling's comment has no replies, resolved state or suggestions, so the panel hides those.

- **Where the change lives.** A comment is part of its paragraph's `block` (`block-comments`), as the structure
  commands treat it. `docling-view.rkt` changes the block's comments and puts the paragraph back with
  `replace-entries!`: one edit sequence, so one undo step, and the annotations are made again from the blocks (no
  second store to keep in step). Undo and redo of the three operations are tested, down to the bytes.
  `comment-sites` is the one walk that gives each annotation its id, paragraph and comment.
- **The save half** (`docling/sync.rkt` `patch-comments!`): a block's comments are compared with the block as loaded,
  by the reference of each comment's text item. A `new:comment:N` reference is **added**: a `comment_section` group
  (`notes` layer, `name` `comment-N`, last in `#/body`'s children) with one text item whose text is
  `[author: Name (Initials), time: 2026-…T…000+00:00]: text` (`format-comment-text`, the inverse of
  `parse-comment-text`), and a reference in the item's `comments`. A loaded reference that is gone is **deleted**:
  the reference leaves the item, and the group and text go unless another item still lists them (a group of several
  texts loses only that text). Same reference, different text, is **edited**: `text` and `orig` of the text item,
  its prefix kept as read. An unedited comment writes nothing, and an add followed by a delete saves the file as it
  was read. A comment on a block made by Enter is written with the block.
- **Author, initials, time.** From the shared `author-name` setting and the clock (`new-comment!`); initials are the
  first letters of the words of the name. Only text blocks hold comments here: a comment on a table or picture is
  refused with a message (`dl-table-edit` will change that). On several paragraphs selected, the comment goes on the
  paragraph that holds the start.
- **Shared files touched, additively** (Track 3 owns them; the `.docx` side's `rd-comments-edit` #499 needs the same):
  `annotations.rkt` gains `edit-annotation!`, `delete-annotation!` and a provider keyword `#:delete!` (a session store
  implements it; the default is no deletion), and `annotation-panel.rkt` gains the **Edit…** and **Delete** actions
  (shown only where the format's capabilities say `edit` / `delete`) and the `ask-edit-text` parameter. A Docling-only
  UI would have been a second panel, which §1 item 6 rules out.
- **Tests:** `docling-comments-edit-test` (12: layout, reload with author/initials/time, edit, delete, undo/redo,
  survival through typing, Enter and re-render, a shared group, a table refused, the panel's actions, the session
  store, and docling-core when installed, skipped without it); `docling-comments-test` updated.
- **Question recorded, default taken:** should a Docling comment keep the *whole* paragraph as its anchor (the file has
  no range, so yes)? And should Reply and Resolve exist for Docling (no: the format has no thread or state, and the
  design says not to invent an encoding)? Both defaults stand until the owner says otherwise.
- **Owner-only live checks:** open `docx_comments.docx.json` (or a real Docling file) in the app; Edit > New Comment…
  on a selection, Edit… and Delete from the panel, ⌘Z after each, Save, reopen: the comment, its author and time are
  back; load the saved file with `docling-core` (`DoclingDocument.load_from_json`) once it is installed.

### 10.3 Open owner decisions, and agreements with other tracks

- **Blocked on others:** `dl-table-edit` on Track 4's `rackmac/table/model.rkt`
  and `table/docling.rkt` (not built); Windows-1252 decoding on the owner's approval of Track 4. Everything else
  in §8 is built.

- **Shared foundations item 8** (`PRODUCT.md:83`, comments and tracked changes in files): approved 2026-10-18.
- **Windows-1252 instead of Latin-1** for non-UTF-8 files with bytes 0x80–0x9F (Track 4's request (d),
  TABULAR-MODE-DESIGN §2.7): waits on the owner's approval of Track 4. When it lands, the five bytes cp1252 leaves
  undefined (0x81, 0x8D, 0x8F, 0x90, 0x9D) need a mapping that round-trips (to U+0081 and so on, as WHATWG does).
- **Agreed with Track 4** (TABULAR-MODE-DESIGN §2.5 and §3.4): `dl-table-edit` adopts `rackmac/table/model.rkt`,
  `ops.rkt` and `table/docling.rkt` (Track 4's files, not built yet). `table/docling.rkt` uses
  `rackmac/docling/json.rkt` read-only; keep its API stable (`jobj`, `jref`, `jref*`, `jset`, `jnum`, `jnumber`,
  `string->jdoc`, `jdoc->string`, `json-value->string`). Spans are kept and never created; untouched cells write
  back from their lexemes; `grid` is regenerated when any cell changes.

### 10.4 Track 0 (shared foundations): what exists and what is left

In `684262e`, `900c303` and `e67ec8f`, owned by this track (DESIGN.md §1, the file table):

- `mode.rkt`: `#:codec (codec load save)` (bytes in, bytes out) and `#:sniff` (byte regexp or procedure on the first
  `sniff-size` = 4096 bytes, before decoding; after `#:first-line`, before `#:files`); `mode-codec`.
- `buffer.rkt`: `load-path!` picks the Language from the raw bytes first; a codec Language is set on an empty
  document and its load half gets the bytes; every other file is decoded and inserted as before. `file-bytes`
  (what Save writes), `backup-contents` and `restore-backup!` (recovery through the codec), `edit-version`,
  `take-focus!`, `read-only-reason`, `set-read-only!`, `call-with-write-access`; `buffer%` implements
  `document<%>`.
- `document.rkt`: `document<%>`, `text-projection<%>`, `(anchor document version locator)` with `make-anchor` and
  `anchor-stale?`, the `author-name` setting.
- `strike.rkt`: the shared strikethrough painter (`add-strike-source!`, `strike-segments`) and `script-delta`;
  `md-checkbox.rkt` feeds cancelled tasks, `md-strike.rkt` feeds Markdown `~~strike~~`, Docling feeds struck runs.
- `recovery.rkt`: snapshots hold text, or a codec Language's bytes; both read and restore.
- `fileio.rkt`: one-pass `detect-eol` and `normalize-eol`, `decode-text`, no normalize pass without a CR.

Left: Windows-1252 (above); the `file-note` cleanup (below); `doc-text.rkt`'s clickable decoration kind, which
Docling checkboxes need once they are interactive (§2); the `.docx` view implementing `document<%>` (Track 1).

### 10.5 Gotchas for a fresh session

- **Environmental test failures, not ours:** `tests/docx-view-test.rkt:288` (a 2 s budget; fails at about 2.5 s when
  other suites load the Mac); `tests/scribble-build-test.rkt` "its child is gone too" (a leftover `sleep 4242.420`
  from an earlier killed run; `pkill -f "sleep 4242.420"` and rerun it alone); the racket/gui startup crash in
  multi-file runs. `docling-oracle-test` prints that docling-core is not installed and skips.
- **After a struct or module-interface change** (`mode.rkt` got a `#:site`), run the whole compile line first, or
  tests fail with "instantiate-linklet: mismatch" in modules that did not change.
- **`current-buffer` is not the document under test** in command tests: `set-current-buffer!` first (`docling-shown?`
  and the commands' `#:when` read it). `on-char` does not type in a window-less editor, so key tests check
  `command-enabled?` and `run-command`.

- **Test fixtures differ from what you expect:** `docx_comments.docx.json` nests its four paragraphs under the title
  (and its comment texts are `texts/5..7`), `text_document_01.odt.json` is flat (headings do not nest) with nested
  lists, and no fixture has a page picture. `tests/docling-structure-test.rkt` builds a small nested document of its own
  (`nested-json`). Random documents are `tests/docling-gen.rkt`.
- **`pgrep -f` in a Monitor matches the monitor's own shell**, so a "wait until raco is gone" loop never ends; wait on
  a background `Bash` command instead.
- **Compile before testing.** Run CI's line plus the Docling folder, `raco make -v rackmac/*.rkt rackmac/ui/*.rkt
  rackmac/lang/*.rkt rackmac/library/*.rkt rackmac/docling/*.rkt tests/*.rkt main.rkt tools/*.rkt`, then
  `raco test tests`. After a struct changes (Track 0 gave `mode` 13 fields), stale `.zo` files fail with
  "instantiate-linklet: mismatch … struct:mode" until recompiled.
- **`read-only-reason` and `file-note`.** Binary files and Docling documents set both; `open-file!` prints
  `file-note`. When Track 3's read-only display lands, it should read `read-only-reason`, and `file-note` should
  stop carrying the read-only sentence, so it is not shown twice.
- **A locked `text%` ignores `change-style`.** Only a schema newer than the mode reads is locked now; restyle or
  re-render it inside `call-with-write-access` (docling-view.rkt `with-write-access`).
- **`set-mode!` order**: on-enable, then the base restyle, then the highlighter. Styling belongs in the highlighter.
- **Wide snips must fit their line.** `text%` breaks a snip that overflows at a word break in its text (a source
  snip's `get-text`), which turned the table back into plain text. It measures from the editor's padding, not the
  paragraph margin, so `table-snip%` takes its paragraph's margin as `indent` and fits `max-width` minus `indent`.
- **Positions are rendering offsets** (§2; the item heads take one position each): anything that must survive saving uses an anchor with a
  `(block-id . offset)` locator.
- **Re-rendering replaces the whole text** (the toggles, a reload) and fires `'text-edited`; anything that tracks
  ranges (the comments session store) must be reset after it.
- **Detection** sniffs `{"schema_name": "DoclingDocument"` at the start; a file saved with `sort_keys=True` is not
  sniffed and is reached with Set Language.
- **Racket char literals** such as `#\uFFFD` written through an editing tool can arrive as the literal character
  and stop compiling; `(integer->char #xFFFD)` is safe.
- **Looking at the view without a window**: a small `editor-admin%` subclass whose `get-dc` returns a
  `bitmap-dc%`, set on the document with `set-admin`, then `(send doc refresh 0 0 w h 'no-caret bg)`, draws exactly
  as on screen, paint hooks included (`print-to-dc` does not: its paint hooks see no line metrics).

### 10.6 How editing works (`dl-sync`), and what to know before changing it

- **The page.** Every paragraph is `[head] run-0 ([join] run-k)* \n`. A paragraph that is not a text block (table,
  picture, `[label]` placeholder, "Page n" line, comment line) is `[head] its content \n`; its head says so (`hd-kind`).
  The head is one position and no text (`head-snip<%>`); the join is a source snip whose text is `" "`, so
  `document-text` reads "italic bold" with the space. The head draws the list marker or checkbox, so those are no
  longer in `document-text` (copy gives the item's text). A head carries the `block` as read, with its runs set aside,
  and the first run's formatting (`run0`); a join carries the run that follows it. Item identity is the reference the
  block had when loaded (`block-ref`, `run-ref`), kept for the session; new runs have `#f`.
- **Nothing is kept beside the `text%`.** `editor-blocks` reads the snips back into `block`s; `blocks->jdoc`
  (sync.rkt) compares them with `docling-blocks` of the document **as loaded** (`'docling-doc`, never replaced by a
  save) and patches only the differences: equal blocks keep their original objects, so an untouched document is
  returned `eq?` and a file is byte-identical. Because the base never moves, edit-then-undo gives the old file by
  construction, and a split followed by its merge restores the original item and `prov` exactly. `docling-save`
  caches its bytes by `edit-version`. The one exception is `docling-rerender!` (the Block Labels and Page Headers
  toggles): it makes the edited document the new base and wipes undo, so ⌘Z goes no further back than the toggle.
  Empty-text runs are shown now (Phase 1 hid them): a run the page cannot show cannot be edited back, so an
  inline group with an empty run shows an extra joining space.
- **Splits and merges** (sync.rkt, tested by the pure law test; `dl-format` creates the joins in the editor): a plain `text` item becomes an `inline` group that takes its place (the item is the first run); any other
  item (heading, list item, item with children) keeps its place with `text` "" and the group as its first child,
  the shape the Word reader writes for list items. New items are appended to their array; deletions renumber later
  `$ref`/`self_ref` values, as `_delete_items` does. A new run's `prov` is a copy with its `charspan` recomputed
  as `[offset, offset+length]` in the paragraph (runs joined by one space). Checked against docling-core's
  `document.py` (main, 2026-10-17, read over the web): `add_text` appends to `self.texts` and to the parent's
  `children` with `self_ref` `#/texts/<next>`; `_delete_items` also removes the items' descendants and shifts
  `self_ref`, `parent`, `children`, `captions`, `footnotes`, `references`, `comments`, table-cell and graph-cell
  references down; `add_inline_group` creates a group with `name` and no `label` argument (files in the corpus
  carry `label: "inline"` and so do ours).
- **Guards** (`docling-edit-allowed?`, the Language's `edit-guard` local, consulted by `buffer%`'s `can-insert?` and
  `can-delete?`, not during undo, redo or decoration swaps): typing and deleting only inside the text of a text
  paragraph, after its head and before its line break, and a deletion only of plain text (never a join). The view's
  own rendering bypasses the guard with `call-rendering`. `can-insert?` cannot see the text, so line breaks are kept
  out three ways: Enter is bound to `docling-enter` (it splits the item), the paste converter
  flattens them, and `docling-restyle-edit!` turns any stray one into a space (a break that ends a paragraph, with
  a head after it, is a structural undo or redo and is kept).
- **The caret** is never put before a head (`buffer.rkt` `snap-to-heads!`): after it, or at the end of the line
  above when moving left.
- **Styling** reads the snips: `restyle-paragraph!` styles a text paragraph run by run (the head with the first run,
  each join with the run it introduces, so a character typed at a run's edge takes that run's look). `restyle-edit`
  (a mode local) restyles only the paragraph an edit touched; the whole-document pass is `docling-highlight!`.
- **Switching Language** with edits puts the *edited* JSON in the editor (`docling-edited-document`), and the toggles
  (`docling-rerender!`) re-render the edited document. A reload empties the editor first, which `page-present?`
  detects.
- **Measured** (a generated 4 MB document of 3,000 paragraphs): opens in 0.63 s; Save 0.15 s (0.4 s the first time,
  which walks the loaded document once); a keystroke restyles one paragraph.
- **Not done, on purpose:** whitespace at a run boundary is never trimmed (§3 rule 2 belongs to `dl-format`, which
  creates runs); Delete (forward) at a paragraph's end does nothing; Backspace at a paragraph's start is `docling-backspace`;
  tables, pictures and comment lines are not editable.
- **Structure** (`dl-structure`, `dl-lists`). Two halves, both tested without a window.
  *The save half* (`docling/sync.rkt`): `blocks->jdoc base edited #:shown #:places`. `edited` is the sequence of blocks
  the page holds. A block whose reference is not in `base` (the editor gives new ones a key like `new:3`) is **new**; a
  reference in `#:shown` (the blocks the page was rendered with, kept in the `layout`) that is missing from `edited` is
  **gone** (hidden furniture is not shown, so it is never gone); the order of `edited` is the order of siblings.
  `#:places` maps a block reference to a `place` (`parent`, `inherits`, `template`, `absorbs`): the parent of a new item,
  the references of items whose children this block takes over (Enter: the item it was split from; Backspace: the item
  merged into it), the item whose `prov` and layer a new item copies, and the merged-away items whose comments it takes.
  Order: patch the blocks that kept their item; create new items; move taken children; link new items into their
  parents (a parent whose children were taken resolves to its heir); delete gone blocks (promoting children nobody took);
  re-order each ancestor's `children` by first appearance in the sequence (an item's own text group stays first; an
  item with no block under it stays in front of the sibling it preceded, trailing ones last; an added child never takes
  hidden siblings with it); give an emptied host a group of its own (`protect-empty-hosts!`: a text-less item
  whose first child is an inline group is *read as* that group's paragraph, the Word reader's shape). A parent's
  `children` is written only when its list differs, so an untouched document is still returned `eq?`. A label change
  sets and drops the fields the label carries (`label-fields`); an inline-group paragraph that is relabelled, or must
  take children, gets a host item (`wrap-group!`, `need-host?`). Which items a block "has children to give" is read from
  the document as loaded (`get-base`), since an item edited to empty text must not look like a host of its first child.
  *The command half* (`docling/structure.rkt`): the page as a list of `entry` (block + place); `split-entry`,
  `merge-entry`/`mergeable?`, `relabel-entry`, `move-entry` (sibling swap, by the entries' ancestry), `set-layer-entry`,
  `renumber-list`, `list-numbered`, `list-bulleted`. Run refs of moved runs are ignored by the save half (new blocks get
  new run items; the first half keeps its items), so Enter then Backspace in a paragraph of several runs writes
  equivalent items, not the original ones (a plain single-item paragraph returns to the original bytes).
  *In the editor* (`docling-view.rkt` "structure"): `page-entries` reads heads and runs; a command is
  `(entries) -> (entries)`; `replace-entries!` diffs the lists, replaces the paragraphs from the first changed entry to
  the last in one edit sequence (page lines re-derived, styles and margins redone, annotations re-made), and the
  command puts the caret back. `hd` carries the `place`. Enter on a 3,000-paragraph, 4 MB document took 72 ms.
- **Comments** (`dl-comments-view`): no comment paragraphs in the page any more. `docling-view.rkt` builds one
  annotation for each (comment, commented item) from the heads' blocks (`page-annotations`), anchored on that
  item's text `(paragraph-start+1 . paragraph-end)`, id `(group-ref . n)` where n counts the items that list the
  group in reading order (a group with several texts is named by each text's own reference). They go in Track 3's
  session store (`set-annotations!` after every render, which clears `outdated`; cleared when the Language
  changes) behind a provider whose `editable` says the document's read-only reason and whose capabilities are
  none. The store carries ranges through typing; formatting keeps them because `rebuild-paragraph!` replaces
  snips one position at a time (a join is a space that carries a run) and never deletes text. The file's notes
  layer is never touched, so comments save as read, which also keeps each comment's original JSON for
  `dl-comments-edit`: the loaded document is that record. A comment whose prefix does not parse shows its raw
  text with no author; initials are in the file but not shown (the annotation has no field for them).
- **Outline and JSON view** (`dl-outline-source`): `docling-headings` is registered with Track 3's capability
  (title level 1, section header level n shown as n + 1, as the page draws them). Show JSON replaces the page by
  the *edited* document's JSON, read-only, in the mono style; Show Page parses it again. Undo does not cross the
  switch. In the JSON view the Language's `docling-doc` local is absent, so `docling-shown?` is false and
  `docling-save` writes the editor's text, which is the same JSON.

## 11. Reading view: how a Docling document should look to a person (design, 2026-10-19)

_Written from ten real Docling files rendered in the current view, and the same files exported by docling-core's own
HTML serializer. **Built on 2026-10-19** (§11.10; issues in §11.9). **The owner accepted all seven recommendations
(R1 to R7, §11.8) on 2026-10-19**, including the shared style sheet and the Dark Mode rule (§11.7), which also affect
Markdown notes and the `.docx` page. DESIGN.md (git history) is the owner's and does not record them yet._

**The short version.** Most of the look is borrowed. Word's built-in styles and the notes view already agree on the
heading scale, and docling-core's HTML export shows what Docling means by each label. A few decisions are specific to
Docling. **Reading** becomes the default view: no label gutter, page headers and footers hidden, text that sits inside
pictures hidden, space above headings, hanging indents on list items, and captions placed with their table or picture.
**Structure** brings back the gutter, with office names ("Heading 2", "Caption") instead of raw labels, and shows
everything that Reading tucks away, so a reader can see the structure an AI will get. The look follows where the
document came from: a PDF gets page breaks and pointers to its source page, while Word, HTML and XML documents flow.
Conversion errors (headings stored as bold text, a paragraph split at a page break, an unread formula) are marked in
Structure, and each mark offers the command that fixes it. Two problems in today's view are bugs, not looks. Rich
table cells are drawn twice: in the grid and again as loose paragraphs after it (§11.1, F1). And text found inside
pictures fills whole screens as body paragraphs (F2).

### 11.1 What the ten files look like today

**Inputs.** Ten Docling files (schema 1.10.0) from docling's ground truth (MIT), kept in `~/Documents/Docling
samples/`: two arXiv papers (`2203.01017v2`, `2206.01062`), an Elsevier article (`elsevier-00`) and an IBM Redbook
(`redp5110_sampled`), all from PDF; two .docx files (`word_sample.docx`, `docx_rich_tables_01.docx`); a PLOS article
(`pone.0234687.nxml`, JATS XML); a US patent application (`ipa20180000016`, USPTO XML); an SEC 10-Q
(`grve_10q_htm.xml`, XBRL); and Wikipedia's "Duck" (`wiki_duck.html`). All ten round-trip byte for byte through
`rackmac/docling/json.rkt`.

**How the images were made.** Each file was opened with `open-file!` in a process started with
`RACKMAC_NO_FRONT=1`, so no window was shown and nothing took focus. The document was drawn through a small
`editor-admin%` whose `get-dc` returns a `bitmap-dc%` (§10.5, last gotcha) into 980 × 1400 px tiles at 2×, with the
real 80-character measure (640 px here) and the 48 px prose inset. That gives 58 tiles: every file in light with
labels on (up to six tiles each), two files in Dark Mode, two with labels off. The images, the script
(`render.rkt`), the docling-core exports (`docling-core-html/`) and the script that made them (`export_html.py`)
are in the shared notes folder of the session group that wrote this section
(`~/Library/Application Support/Claude/side-session-notes/local_6a6f1be4-2709-466b-9add-19e08b475f98/docling-reading-view/`,
images in `before/`). Tile names are
`<file>-<theme>-<labels|nolabels><n>.png`. They live outside the repository because this branch commits only this
document. `dl-render-tool` (§11.9) moves the script into `tools/` so later issues can attach before-and-after
images.

**The reference.** docling-core 2.102.0, installed in a throwaway virtual environment (not the system Python),
exported every file with `save_as_html` and `save_as_markdown` without errors. Its defaults answer several questions
for us. `HTMLParams.layers` is `{body}` (`transforms/serializer/html.py:106`), so page headers, footers and
Wikipedia's navigation are left out. `traverse_pictures` is `False` (`transforms/serializer/common.py:319`), so text
inside a picture is never shown. Section header level n becomes `<h(n+1)>` and the title becomes `<h1>`, as Rackmac
already does. A table's caption becomes an HTML `<caption>` (above the grid) and a picture's caption a `<figcaption>`
inside its `<figure>`. Rich cells are rendered inside their `<td>`. A formula with empty `text` becomes a box that
says "Formula not decoded". The single-column output has no page breaks. Its stylesheet is plain: Arial with a line
height of 1.6, an 800 px column, `h1`–`h6` with 1.5em above, captions grey and italic, key-value regions as a shaded
`<dl>`-like list.

**Findings** (F-numbers are referenced below; the images named show each one):

| # | What reads badly | Where (tile) | Cause |
|---|---|---|---|
| F1 | **Rich table cells drawn twice**: after the grid, every rich cell's text appears again as loose `text` paragraphs, empty ones included ("Feature", "Action Needed", then each bullet of a cell) | `docx_rich_tables_01.docx-light-labels2`; the 10-Q's tables too | `docling-blocks` walks a table's `children`; the Word and XBRL readers put each rich cell's `rich_cell_group_*` group there, and the grid already shows the same text through `table_cells[].ref`. Since those paragraphs can be edited, an edit there would change a cell's item behind the grid's back |
| F2 | **Text inside pictures dumped as body text**: after `[picture]`, one-line paragraphs "1", "0", "2" … "20", then a table rebuilt from a figure | `2203.01017v2-light-labels0`, `-labels1`; `2206.01062-light-nolabels0` (a whole screen of a microscope manual's text, taken from a thumbnail) | `docling-blocks` walks a picture's children: 290 such items in `2203.01017v2`, 336 in `2206.01062`, 47 in the Redbook (304, 341 and 54 children less the pictures' captions; Elsevier's 9 picture children are all captions). docling-core never shows them by default |
| F3 | **No PDF picture has an image**: `[picture]` stands in dozens of times, with no size and no way to see it | every PDF-sourced file | the ground truth has no `image` on pictures and no page images. Every picture has a `prov` box and page, so its size and place are known |
| F4 | **Captions follow reading order, not their table or picture**: Wikipedia's captions come *above* their picture, the papers' *below* their table. §2 says "below their table or picture", which is not what is built | `wiki_duck.html-light-labels0`, `2203.01017v2-light-labels1` | captions are drawn where the walk meets them; floating items list them in `captions` |
| F5 | **Headings sit flush** under the line before them, in every file: no space above a heading, none between paragraphs, so a page reads as one block | all, e.g. `ipa20180000016-light-labels0`, `2203.01017v2-light-labels0` | `text%` has no space before or after a paragraph (RICH-DOCUMENTS-DESIGN §4.1, `:723`); Markdown notes get their spacing from blank lines in the source, which a Docling page does not have |
| F6 | **Flat heading hierarchy in PDFs**: every `section_header` is level 1 and no file has a `title`, so a paper's title is the same size as "Abstract", and so is the journal's name in Elsevier | `2203.01017v2-light-labels0`, `elsevier-00-light-labels0` | the PDF layout model emits level 1 only. The mapping itself (title → Heading 1 style, level n → Heading n+1 style) matches docling-core |
| F7 | **The 10-Q has no structure at all**: "NOTE 1 - ORGANIZATION AND OPERATIONS" is `text` with bold formatting, and so is every heading; a sentence is split in two items at "and right / to notice of certain corporate actions"; its 9-column tables are half empty spacer columns | `grve_10q_htm.xml-light-labels0`, `-labels5` | the XBRL reader's output. The file also has **no `origin` at all**, so a rule that looks at `origin.mimetype` needs a fallback |
| F8 | **Furniture first**: Wikipedia's navigation (checkboxes, "Jump to content", "move to sidebar", 31 list items, two logo pictures) fills the first screen as green links before the article starts | `wiki_duck.html-light-labels0` | `docling-show-furniture` defaults to on (dimmed); docling-core leaves furniture out |
| F9 | **The label gutter**: raw labels (`section_header`, `list_item`); `checkbox_unselected` is cut to `kbox_unselected`; the label of a table or picture sits at the bottom of the block, not at its first line; turning labels off moves the text column 92 px left and re-renders, which empties undo (§10.6) | `wiki_duck.html-light-labels0`, `word_sample.docx-light-labels0` vs `-nolabels0` | the gutter is a margin inside the measure, so it takes 92 px from the 80-character column; labels are right-aligned at a fixed width; the label is drawn at the line's baseline |
| F10 | **List items wrap under their marker**, not under their text | `2203.01017v2-light-labels1`, `elsevier-00-light-labels0` | `set-paragraph-margins p left left 0`: no hanging indent |
| F11 | **Key-value region shown as `[key_value_region]`**: the 10-Q's one region holds 1,625 cells and 1,649 links (379 XBRL facts: "PreferredStockValue" → "value: 10", "period: 2025-12-31", "currency: USD") | `grve_10q_htm.xml` (last tile, beyond the six rendered) | the `'other` block kind. docling-core lists it as `<strong>key</strong>` items. Elsevier's `key_value_area` is a *group* label, a different thing (shown as its children's text). No sample has `form_items` or `field_regions` |
| F12 | **Conversion damage in the text**: "Ciˆencias", "Polit´ecnico" (an accent stored as a separate spacing character), "excep tionally", "interpup ary" (broken words), "A R T I C L E I N F O" (letter-spaced heading), the paper's title stored as a section header, "Figure 1: This is a cute duckling" stored as `text`, not `caption` | `elsevier-00-light-labels0`, `2206.01062-light-nolabels0`, `word_sample.docx-light-labels0` | what the converter read. The file says so and the view shows it, correctly; what is missing is any help seeing and fixing it |
| F13 | **Formulas look blank**: all four formulas in `2203.01017v2` have `text` "" and their OCR in `orig` | `2203.01017v2` | the converter could not read them. docling-core draws a "Formula not decoded" box |
| F14 | **Tables**: row headers are shaded like column headers, so the Redbook's table of contents (the whole first column is `row_header`) is a grey slab, its dot leaders wrapping onto second lines; spacer columns in the 10-Q are as wide as text columns | `redp5110_sampled-light-labels0`, `grve_10q_htm.xml-light-labels5` | `docling-table.rkt:208` shades both kinds; empty columns get `min-col` plus padding |
| F15 | **Long documents** have no landmarks but the "Page n" lines: `elsevier-00` is 36,580 px tall (about 26 screens), `2203.01017v2` 26,126 px; page footers ("1") sit just above the "Page 2" line | `2203.01017v2-light-labels1` | the Outline exists, but nothing on the page itself gives a sense of place |
| F16 | **Run joins in sub- and superscripts**: "CO 2 e", "lactation -1" | `pone.0234687.nxml-light-labels0` | Docling's own rule (§0, decision 7): runs are joined by a space. docling-core's HTML writes `CO <sub>2</sub> e` as well. This is the file, not the view |
| F17 | **Dark Mode**: the Docling page follows the appearance (dark paper) while the `.docx` page is always white (`docx-view.rkt:229`, `:241`) | `word_sample.docx-dark-labels0`, `2203.01017v2-dark-labels0` | two document kinds, two rules |

What already reads well, and stays: the patent (`ipa20180000016-light-labels0`): a title, levelled section headers
and paragraphs read like a document even today. The Word sample's lists, numbering and table. Nested lists keep
their depth (Wikipedia's contents list, `wiki_duck.html-light-labels0`). Merged cells sit in the right places
(`2203.01017v2-light-labels1`, the table with row and column spans). The PLOS article's italics, sub- and
superscripts. The page-number lines as such. Dark Mode colors (the tokens work).

### 11.2 A style for each label

The rule is **Word's built-in style for the same structure, at the notes view's scale**. These two already agree.
Word's default template (Office theme, 2023 on: Aptos) sets Normal at 12 pt, Title at 28, Heading 1 at 20, Heading 2
at 16, Heading 3 at 14, Heading 4 at 12 italic, Caption at 9 italic, Footnote Text at 10. Relative to Normal that is
2.3, 1.67, 1.33, 1.17 and 1.0. The notes view's `heading-sizes` (`md-style.rkt:32`) are 1.6, 1.35, 1.15, 1.0. (The
point sizes are Word's defaults as remembered; check them against Word before goldens are frozen.) So Docling keeps
the notes' scale and takes Word's *names* and *spacing*: Word puts space above headings and after paragraphs, and
lets list items sit together. The names are the ones the Paragraph menu already uses (`docling/structure.rkt:146`).

| Docling label | Name shown (gutter, menu) | Word's built-in style | Reading view | Notes view role it reuses |
|---|---|---|---|---|
| `title` | Title | Title | 1.6×, bold, `heading` color; no space above at the top, 1.0 line above otherwise | `heading-1` |
| `section_header` level 1 | Heading 1 | Heading 1 | 1.35×, bold; **1.0 line above**, 0.25 below | `heading-2` |
| `section_header` level 2 | Heading 2 | Heading 2 | 1.15×, bold; 0.8 line above | `heading-3` |
| `section_header` level 3–6 | Heading 3–6 | Heading 3–6 (Heading 4 italic) | 1.0×, bold (level 3), bold italic (4–6); 0.6 line above | `heading-4`…`heading-6` |
| `text`, `paragraph` | Text | Normal | body; **0.5 line above** when the paragraph before is also body text, as Word's 8 pt after Normal | `Prose` |
| `list_item` | List Item | List Paragraph (contextual spacing: no space between items of one list) | hanging indent: the marker in the indent, wrapped lines under the text; 0.5 line above the first item, none between items | (Markdown list indent, `indent-step`) |
| `caption` | Caption | Caption | 0.88×, italic, `text-2`; kept with its table (above) or picture (below), §11.3 | `emph` + `docling-small` |
| `footnote` | Footnote | Footnote Text | 0.88×; where the file puts it (docling-core does the same: footnotes are body items, not linked to their marks); a thin 1.5-inch rule above the first footnote of a run, as Word's footnote separator | `docling-small` |
| `page_header`, `page_footer` | Page Header, Page Footer | Header, Footer | Structure only (§11.4); there: 0.88×, `text-2` | `docling-small`, `docling-dim` |
| `code` | Code | (HTML Preformatted) | mono 0.93× on `line-highlight`, as a notes code block; language in the gutter | `code-block` |
| `formula` | Formula | (Equation) | mono italic, centered as docling-core's `.formula`; empty `text` shows "Formula not read" in `text-2` with the `orig` text beside it (§11.5) | `code` + `docling-formula` |
| `checkbox_selected`, `checkbox_unselected` | Checkbox | (content control check box) | the checkbox glyph, then body text | — |
| `table` | Table | Table Grid, with "Header Row" on | grid as today; column headers shaded and bold, row headers bold only (F14); a column whose cells are all empty drawn at its padding only | — |
| `picture` | Picture | (inline picture, centered by convention) | centered in the column; placeholder sized from the item when it has no image (§11.3) | — |
| `key_value_region`, `form_area`, `field_region` | Key-Value Region, Form | (none) | a key/value list, §11.6 | — |
| an `inline` group | (its parent's name) | (runs in a paragraph) | as today: one paragraph of runs | — |

"Line" means the body font's line height, so spacing follows zoom with the type. Colors are roles from
`ui/tokens.rkt`, so every row works in both appearances.

**How spacing is drawn without changing `text%`.** Every paragraph already starts with an item-head snip
(`docling-edit.rkt`, §10.6), one position wide and drawn by the view. A snip that reports a taller height with the
same descent raises its line's ascent, and `text%` puts the extra above the text. Checked here with a stand-alone
`text%` (`spacetest.rkt` in the notes folder): a zero-width snip that adds 18 px makes its line 34 px instead of 16,
with exactly 18 px above the text. So `docling-head%`'s `get-extent` adds the label's space-before, read from the
style sheet. `text%`, `buffer.rkt` and the save half are untouched. Two things to check while building it: the caret
on a spaced line (`text%` may draw it the full line height), and the label gutter, which must draw a label at the
text's top, not the line's. The hanging indent is `set-paragraph-margins p first-left left 0` with `left` =
`first-left` + the marker's width.

### 11.3 A look chosen by origin

A Docling file says where it came from in `origin.mimetype`, and whether it has pages in `pages` and each item's
`prov`. Two looks, chosen when the file is opened:

- **Paged** (origin `application/pdf` or `image/*`, or, when `origin` is absent as in the 10-Q, a non-empty `pages`):
  - a page break is a thin full-width rule with the page number at its right, in `text-2` (today: a centered
    "Page n" line). The number is the provenance page, so it agrees with Show Source Page;
  - a picture without an image is a placeholder box with the picture's own proportions, from its `prov` bounding
    box scaled to the column, no taller than 320 px (so a full-page figure does not fill the screen) and never
    too small for its label. It reads "Picture on page 4" and, on a second line in the accent color, "Show
    Source Page"; clicking it puts the caret on it and runs that command. Pictures are centered in the column;
  - running headers and footers are furniture. Reading hides them;
  - Go to Page (palette) jumps to a page's first item, the paged equivalent of Go to Line (F15).
- **Flowing** (Word, HTML, JATS/USPTO XML, Markdown, anything else, or no pages): no page breaks (these files have
  no `prov` pages today, so this changes nothing visible); furniture is the document's own header and footer text
  (Word) or the site's chrome (HTML), hidden in Reading; pictures draw from their image.

In both looks, captions are drawn with the item they caption. A `table`'s or `picture`'s `captions` references name
caption items. The view draws a table's captions **above** its grid and a picture's **below** it, as Word inserts
them and docling-core's HTML places them, wherever the walk would have met them (F4). This is presentation only. The
caption item keeps its place in the file. Since `blocks->jdoc` re-orders a parent's `children` by first appearance on
the page (§10.6, "Structure"), the page sequence handed to the save half must keep the caption at its read position,
or an untouched document stops being byte-identical. That is why `dl-captions` is an Opus issue.

### 11.4 Reading and Structure

One toggle, **View ▸ Show Structure** (replacing Show Block Labels, and keeping its setting), switches between:

| | Reading (default) | Structure |
|---|---|---|
| Label gutter | none | on: the office name of each block (§11.2), at the first line of its text (tables and pictures: their top), sized to the longest name in the document (no more `kbox_unselected`) |
| Page headers and footers, background | hidden | shown, dimmed (today's look) |
| Text inside a picture (F2) | hidden | shown under its picture, indented one step, dimmed, labelled "Text in Picture" |
| Empty paragraphs | an empty line, as Word shows one | an empty line, labelled "Text (empty)" |
| Conversion marks (§11.5) | none | a mark in the gutter; each opens its fix |
| Comments | the Comments panel, as today | the same |

**The text column never moves.** In Structure the gutter is added *outside* the 80-character measure (the canvas
centers measure + gutter, and the margin pushes the text right by the gutter), so text keeps its width and its
place, and line breaks are the same in both views. Today the gutter is taken from the measure (F9).

**The toggle keeps undo.** The gutter is margins and painting, so switching restyles and repaints, nothing else.
Showing or hiding hidden items (furniture, picture text) changes the page's text, which is why
`docling-rerender!` makes the edited document the new base and empties undo (§10.6). Two ways out; the issue picks
one: keep hidden blocks in the page as zero-height paragraphs that Reading does not draw (the guard already refuses
typing into some kinds of paragraph), or keep re-rendering but make it a structural edit that undo can step back
over. **As built**: neither. The toggle only re-lays margins (undo kept) when no hidden item comes or goes, which
is every Word, HTML and XML document without page furniture; when hidden items do, the page is rendered again as
before, and the person is told if that cleared edits they could have undone. A zero-height paragraph cannot be
had in `text%` (every line keeps the document's line spacing), and an undoable re-render would let ⌘Z leave the
page and the layout's `shown` list disagreeing, which the save half would read as deletions.

**Hidden is not gone.** Hidden picture text, like hidden furniture, is not in the layout's `shown` list, so the save
half never deletes it (§10.6, the `#:shown` rule).

### 11.5 Conversion errors, made visible and fixable

The file is the authority: the view never silently "corrects" what a converter wrote. In Structure, a pure checker
(`docling/check.rkt`, no GUI) reads the blocks and marks suspects. Each mark offers the fix, and most fixes are
commands that already exist (`dl-structure`, `dl-lists`). **Check Conversion** (palette, Paragraph menu) turns Structure
on, counts the marks and goes to the first; **Next Mark** and **Previous Mark** step through them and say why each
was marked; **Fix This** makes the mark's change. A marked block's name is drawn in the warning color with a dot.
Each check is cheap and runs only on request, never while typing.

| What you see | What it probably is | Check | Fix (one undo step) |
|---|---|---|---|
| A short bold line, alone in its paragraph, with no closing punctuation ("NOTE 1 - ORGANIZATION AND OPERATIONS") | a heading the converter read as text (F7) | `text` whose runs are all bold, under 12 words, not ending in `.`, `:` or `;` | Paragraph Type ▸ Heading *n* (the mark suggests the level of the nearest heading before it, or 1) |
| A paragraph ending without punctuation, followed by one starting in lower case ("and right" / "to notice") | one paragraph split at a page or column break | consecutive body items, the first not ending in `.!?:;`, the second starting with a lower-case letter | Join with Previous Paragraph (`docling-backspace`, which already merges same-kind items) |
| No title, and a heading at the top of page 1 | the document's title read as a heading (F6) | no `title` in the document; the first `section_header` on the first page | Paragraph Type ▸ Title |
| "Figure 1: …", "Table 2. …" as plain text next to a picture or table | a caption read as text (F12) | `text` matching `^(Figure|Fig\.|Table) \d+[.:]` directly before or after a picture or table | Paragraph Type ▸ Caption (relabelling only; linking it into the float's `captions` is a later, Opus-sized step) |
| "Ciˆencias", "Polit´ecnico" | an accent stored apart from its letter (F12) | a spacing modifier (U+02C6, U+00B4, U+02DC, U+00A8, U+02DD, U+0060) next to a letter | **Fix Accents**: replace each pair by the composed letter (NFC of the letter plus the combining accent), in that paragraph |
| "A R T I C L E I N F O" | a letter-spaced heading | four or more single letters separated by single spaces | **Remove Letter Spacing** |
| An empty formula | a formula the converter could not read (F13) | `formula` with `text` "" and a non-empty `orig` | **Use Original Text** (sets `text` to `orig`; the reader then corrects it); Reading shows "Formula not read" with the `orig` text in `text-2` |
| One-line paragraphs of single numbers or words under a picture | text read off a chart (F2) | children of a picture | hidden in Reading already; in Structure, **Delete Text in Picture** removes them from the file, one undo step |
| "excep tionally", "interpup ary" | a word broken by the converter | not detected (a dictionary is needed; spelling already underlines the halves) | Find and Replace, or typing |

A check that fires too often is turned off in Settings ▸ Docling (`docling-checks`, the list of checks that run).
The fixes write only what Docling can say: a label, a text, a merge, a deletion. All of them are already within
§3's rules. The join puts back the space the break took (Backspace itself joins without one).

### 11.6 Key-value and form regions

A `key_value_region` (and `form_area`, the `field_regions`/`field_items` of schema 1.10) holds a graph: cells
labelled `key` or `value` and `to_value` links between them (F11). The view draws it as a **key/value list**: each key
cell in bold at the left margin, its linked values after it, one per line, indented. Cells that no link reaches are
listed after them under "Other cells". A region with more than 20 keys starts **collapsed**, as one line ("Key-Value
Region: 379 keys, 1,246 values — Show"), because the 10-Q's XBRL facts would otherwise be about 1,600 lines.
Clicking expands it in place. It is read-only (editing a graph is not something §3 allows) and stands for its text in
`document-text`, as the table snip does, so Find sees the keys and values. Its label in Structure is "Key-Value
Region" or "Form". No sample has form items or field regions, so the tests generate them.

### 11.7 One document style sheet, and one Dark Mode rule (decided 2026-10-19: R4, R5)

**Today** three kinds of document draw text with three sets of styles. Markdown notes use `md-style.rkt`'s roles
and named styles. Docling uses those plus its own deltas (`docling-view.rkt` `own-delta`: small, dim, divider,
underline, formula). The `.docx` view uses the file's own styles on a fixed white page. **Built:** one module,
`rackmac/doc-style.rkt`, holds the **document style sheet**, keyed by role, because the kinds name the same thing
differently (a note's "#" heading and a Docling Title are both `heading-1`): size, weight, slant, face, color role
and space before, for the six heading levels, body text, lists, caption, footnote, furniture, page number, code,
scripts and placeholder labels. `md-style.rkt`'s `note-style-names` and heading sizes moved there unchanged, so
notes look exactly as they did (`md-render-test` and the other note tests pass unchanged). Docling's own roles and
its paragraph spacing read the same entries. The `.docx` view uses it only for labels it adds itself (a
placeholder's name): its unstyled text follows Word's own default (ECMA-376: 10 pt), which a shared sheet must not
override. `set-document-style!` changes an entry and every view drops its cached styles.

**Dark Mode, today:** notes and Docling follow the appearance (`'surface`, dark paper). The `.docx` page is always
white (F17). Options:

| | Rule | For | Against |
|---|---|---|---|
| A | Every page follows the appearance | one rule, simplest | a `.docx` page carries the author's colors (dark text colors, highlights, shading, pictures made for white), which can become unreadable on dark paper |
| B | Every *document page* (Docling, `.docx`) is white paper; notes follow the appearance | like Word and Pages by default; a page looks like what prints | a Docling page has no colors of its own, so it would glare in Dark Mode for no reason |
| C | **A page follows the appearance when Rackmac chooses its colors, and is white paper when the file does**: notes and Docling follow; `.docx` stays white. Plus one setting, **Always Use a Light Page**, that makes all three white | matches what each format can say; no change to today's behavior except the setting | two rules to explain, not one |

**Recommendation: C** (accepted 2026-10-19). Docling, like Markdown, stores no colors, so nothing in the file can clash with dark paper.
A `.docx` file can, so its page stays as the author saw it. The setting serves people who want Word's behavior
everywhere. Pictures need no rule: they keep their own pixels on either paper. **As built:** the rule is
`doc-style.rkt` `page-paper`, which the `.docx` view asks. The setting already existed: View ▸ Editor Theme ▸
Light keeps every page light in Dark Mode, so "Always Use a Light Page" is a palette command for that choice, not
a second setting.

**Opt-in added for `.docx` on 2026-10-20:** the owner first asked for a dark mode for every mode "including the docx
mode", then decided: **make it a setting, white by default**. Rule C stands as the default. **Settings ▸ Appearance ▸ Dark
Word pages in Dark Mode** (`docx-page-follows-theme`, off) gives the `.docx` page the dark surface in Dark Mode, with the
file's own colors kept when readable and lightened when not (`rackmac/docx-theme.rkt`, docs/PRODUCT.md, "Look"). Always Use
a Light Page still wins over it.

### 11.8 Decisions for the owner (all decided 2026-10-19)

The owner accepted every recommendation in this table on 2026-10-19 ("Accept the seven recommended defaults R1 to R7
in DOCLING-MODE-DESIGN.md §11.8"). The last column is therefore the decision.

| # | Decision | Options | Decided |
|---|---|---|---|
| R1 | The default view of a Docling document | Reading / Structure | **Reading**; Structure is one toggle away and remembered |
| R2 | Page headers and footers by default | hidden in Reading (docling-core's default) / dimmed, as now | **Hidden in Reading**, shown in Structure |
| R3 | Text that a converter found inside pictures | hidden in Reading / always shown | **Hidden in Reading** (docling-core's default), shown in Structure, deletable there |
| R4 | One document style sheet for notes, Docling and the `.docx` page's unstyled text (§11.7) | shared module / each view keeps its own | **Shared** (`rackmac/doc-style.rkt`); notes unchanged |
| R5 | The Dark Mode rule (§11.7) | A / B / C | **C**, with Always Use a Light Page |
| R6 | Spacing that Docling has no field for (space above headings, between paragraphs) | drawn by the view / none | **Drawn by the view**, from the style sheet; nothing written to the file |
| R7 | Large key-value regions | collapsed above 20 keys / always expanded | **Collapsed** |

### 11.9 Implementation steps (issues)

Filed 2026-10-19 with `track:2`, a size and a model label. The Decision column names the R-decision each step builds;
all seven were decided the same day, so none waits (`waiting:owner` was taken off #519 and #520).
Order is the suggested build order. Every step keeps the byte-identical round trip (§8, Phase 1 checks) and the lens
laws (`docling-*-law-test`).

| Key | Title | Size | Model | Decision | Issue |
|---|---|---|---|---|---|
| `dl-render-tool` | The offscreen page renderer as a tool, for before-and-after images | S | sonnet | — | #508 |
| `dl-rich-cells` | Rich table cells are drawn once, in their grid (F1) | S | sonnet | — | #509 |
| `dl-picture-text` | Text inside a picture is hidden in Reading (F2) | M | sonnet | R3 | #510 |
| `dl-structure-view` | Reading and Structure: office names in the gutter, a fixed text column, a toggle that keeps undo (F8, F9) | M | opus | R1, R2 | #511 |
| `dl-spacing` | Space above headings and between paragraphs from the head snip; hanging indents (F5, F10) | M | sonnet | R6 | #512 |
| `dl-captions` | Captions drawn with their table (above) or picture (below), file order untouched (F4) | M | opus | — | #513 |
| `dl-table-look` | Tables: row headers unshaded, empty columns narrow (F14) | S | sonnet | — | #514 |
| `dl-origin-look` | Paged and flowing looks: page rules, sized picture placeholders that open the source page, Go to Page (F3, F15) | M | sonnet | — | #515 |
| `dl-kv-view` | Key-value and form regions as a key/value list, collapsed when large (F11) | M | sonnet | R7 | #516 |
| `dl-check` | Check Conversion: the checker and the Structure marks (§11.5) | M | opus | — | #517 |
| `dl-check-fixes` | Fix Accents, Remove Letter Spacing, Use Original Text, Delete Text in Picture (F12, F13) | M | sonnet | — | #518 |
| `dl-style-sheet` | One document style sheet for notes, Docling and `.docx` (§11.7) | M | opus | R4 | #519 |
| `dl-page-color` | The Dark Mode rule and Always Use a Light Page (§11.7) | S | sonnet | R5 | #520 |

### 11.10 As built (2026-10-19)

All thirteen steps are built on branch `claude/agitated-morse-1f1536` (cut from `main` at `56f8118`), one commit
per step or pair, each with tests. Not pushed, not merged.

| Commit | Issues | What |
|---|---|---|
| `149d9c2` | #508, #509, #510 | `tools/docling-render.rkt` (tiles without a window); `docling-blocks` skips a table's rich-cell groups and walks a picture's text only when asked; `tests/docling-build.rkt` (small Docling documents for tests) |
| `a6599fd` | #511 | Show Structure (View menu; off by default, R1); office names in a gutter sized to the longest name, at each block's top; the gutter outside the measure (`measure-lead`); furniture hidden in Reading (R2), picture text in Structure only (R3) |
| `a8f5aea` | #512 | space above paragraphs through the item head's height; hanging indents |
| `737a566` | #514 | only column headers shaded; empty columns narrow; line breaks in cells |
| `e2f10a1` | #513 | `docling/floats.rkt`: captions above tables, below pictures, read back in reading order; Move takes a float's captions; the save half drops list entries that name deleted items |
| `8dcb232` | #515 | paged and flowing looks: page rules, sized picture placeholders that open the source page, Go to Page…, centered pictures |
| `a4170fe` | #516 | `docling-kv.rkt`: key-value regions and forms as a key/value list, closed above 20 keys |
| `a5abe3d` | #517, #518 | `docling/check.rkt`: Check Conversion, Next Mark, Previous Mark, Fix This; the four new fixes |
| `d599262` | #519 | `rackmac/doc-style.rkt`, the document style sheet, read by notes, Docling and the `.docx` view's labels |
| `1cc2422` | #520 | rule C as `page-paper`; Always Use a Light Page (= View ▸ Editor Theme ▸ Light) |
| `8dd5f27` | — | the save half's new text item copied an inline group's fields; found by the first real docling-core run |

**Two bugs in what was built before, found on the way.** Both were in the save half (`docling/sync.rkt`), not the
view, and both are fixed with tests. (1) Merging away an item that a float names in `captions` left the reference
pointing at nothing; the random documents never had captions until #513 added them (`tree-problems` caught it).
(2) Enter in a paragraph of several runs wrote a text item with a group's `name` and no `orig`, which docling-core
rejects; it went unnoticed because docling-core had never been run on saved files (§10.2, item 3). It now has:
docling-core 2.102.0 in a virtual environment, first on `PATH`, and `docling-oracle-test` passes (4 tests).

**Shared files touched** (outside Docling's own): `buffer.rkt` (`measure-width` adds the `measure-lead` local),
`frame.rkt` (`fit-measure!` uses `lead-inset`; a `'measure-changed` hook, removed with F5+F5b when the page moved to the engine, whose view draws the labels in its own margin), `ui/layout.rkt` (`lead-inset`),
`md-style.rkt` (heading sizes, code size and named styles from `doc-style.rkt`; caches dropped on
`'document-styles-changed`), `docx-view.rkt` (page color from `page-paper`; placeholder label color from the
sheet), `appearance.rkt` (the Always Use a Light Page command), `tests/menu-snapshot-test.rkt` (View ▸ Show
Structure in both goldens). Track 1, Track 3 and the Markdown session own some of these; each hunk is small and
says why in its comment.

**Where it differs from the plan above.** The toggle keeps undo when only the gutter changes and re-renders, with
a message, when hidden items come or go (§11.4 says why). The `.docx` view's unstyled text keeps Word's own default
rather than the sheet's (§11.7). Always Use a Light Page is the existing Editor Theme ▸ Light, not a new setting.
Enter at the end of a caption makes a new caption that its float does not name, so it is drawn where it stands.
A table's caption stays above it only while it is still labelled Caption.

**Tests.** New: `docling-reading-test` (29), `docling-check-test` (14), `docling-render-test` (2), `doc-style-test`
(5); the law harnesses now generate captioned tables and pictures in both shapes and text inside pictures. With
`RACKMAC_DOCLING_SAMPLES` set, the reading and check tests also run on the ten samples. Final run at `8dd5f27`, compiled with
CI's line, the samples set and docling-core 2.102.0 first on `PATH`: **1,464 app tests and 266 in rackmac-lens,
rackmac-markdown and rackmac-docx, no failures**. (`scribble-build-test`'s "its child is gone too" fails when the
shell command running the suite itself contains the string `sleep 4242.420`, as a `pkill` of that string does:
run the cleanup separately, §10.5.)

**After-images** are in the same notes folder as the before-images, `docling-reading-view/after/`, drawn by
`tools/docling-render.rkt` in Reading and Structure, light and dark.

**Toolbar and window, 2026-10-20** (the toolbars session, branch `claude/doc-toolbars-review-03ad50`, `cab3ba5`):
Docling's Format group drops Move Paragraph Up, Move Paragraph Down and Show Source Page, which are not formatting
and stay in the Paragraph menu and the palette (eleven buttons made the row 1,336 pt, wider than the 1,100 pt
window); the toolbar now folds what does not fit into a More menu instead of widening the window. Whole-window
before and after images (`tools/window-render.rkt`) are in the session notes folder, `doc-toolbars/`.
