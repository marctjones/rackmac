# Docling documents

Rackmac opens, edits and saves the documents that [Docling](https://github.com/docling-project/docling) makes of PDF, Word and other files, as the JSON that it saves (`DoclingDocument`, schema 1.0 to
1.13). Rackmac does not run Docling: it converts nothing. Docling's other formats, YAML, DocTags and DocLang, open as text or not at all.

## 1. What a person sees

Such a file is an ordinary `.json`. Rackmac knows it by what is in it (`"schema_name": "DoclingDocument"`), and every other `.json` opens as text, also one that says that it is Docling's and cannot be
read as one. **View > Show as Text** shows the JSON itself, and **Show as Page** the document again.

It looks as a .docx document does here, in the order in which Docling reads it: headings with the outline, paragraphs, bold and other looks, links, lists with their markers, tables with merged cells, pictures that are
in the file, captions, footnotes, formulas (as LaTeX), code, check boxes, form fields, and the headers and footers of the pages, in grey italics. Comments stand beside the text.

**What can be changed:** the words of all paragraphs and cells; bold, italic, underline, strikethrough and links; new paragraphs, and those that are deleted or joined; what a paragraph is (Format menu: normal text, title,
headings, lists); rows and columns of a table, and whole tables, which can be deleted. Enter in a cell, a caption, a formula, code or a form field makes a new line in it.

**Shown and not changed:** pictures, a cell with several paragraphs in it, a formula in a sentence, comments, key-value data of old files, and all of a document of a later schema than 1.13.
**Not shown, and kept when it is saved:** where things stood on the page, page images, words that Docling found in a picture, layers other than the text and the page headers and footers, tracks of recordings, and whatever else Rackmac does not know.
A picture that is a file beside the document or on the web is only named. Rackmac does not look for it: a document cannot make it read a file or go to an address.

Pictures and tables cannot be added, cells cannot be merged, and the letters of a cell, of code and of a formula have no looks. In a file of a schema before 1.11 a look begins and ends at a space, since Docling puts one between
any two runs there: one that begins in a word is moved to the next space when it is saved.

As with a .docx document, the file as it was is kept in Rackmac's own folder (`originals`) before it is first written over.

## 2. The file

A document is lists of items (`texts`, `groups`, `tables`, `pictures` and others) and a tree over them from `body`: an item names its parent and its children by reference, `{"$ref": "#/texts/4"}`, which is the item's
place in its list. So when an item goes, every later one has another name, wherever it stands in the file. An item with several looks has no words of its own, but an `inline` group with one text for each.

| File of `rackmac-docling/` | What it does |
|---|---|
| `json.rkt` | JSON that is written back as it was read: the order of the keys, how numbers and strings are spelled, the indents |
| `tree.rkt` | The items by their references, runs, markers of lists, versions |
| `text.rkt` | The document as a text and what is said of its places |
| `write.rkt` | A changed text back into the document |
| `main.rkt` | All of it by bytes |

`rackmac-shell/docling.rkt` offers it to parts as `rackmac/docling`, and `rackmac-parts/wordprocessor/docling.rkt` makes the kind of document, with its commands and its look. The door by which a `.json` finds its kind is `kind-by-words` in
`rackmac-shell/files.rkt`.

## 3. As a text

Each paragraph and each cell is a line, with the property names of a .docx document (`rackmac-docx/text.rkt`) where they mean the same, so that typing, looks, links and tables are the same code. A break says which item it ends
(`word-paragraph`), what that is in Docling's own word (`docling-item`), and of a list which one and how it counts (`docling-list`). The numbers of a list that counts are counted anew as one types, and saved so.

## 4. Saving

The old text is read again from the file's bytes, and only the items whose lines differ are written. Only `text` changes: `orig` is the text
as Docling found it in the source, and `charspan` counts the letters of `orig`, so both stay as they are. (Docling's own export to DocLang takes the words of a paragraph that runs over two pages from `orig`, so it does not show what was
changed there; its Markdown and HTML do.) What is typed
between two items goes after the one before it in the tree; in the middle of a list that is no item, it parts the list in two. At the end the new document is read, and unless it has the very words on the screen, nothing is saved
and a message says so. The schema version of a file is never changed, or an older Docling could not read it any more.

## 5. Tests

`rackmac-docling/tests/` changes the samples in `tests/data/docling` at random and holds words, looks and references against what is asked; `DOCLING_SAMPLES` names a folder with more, such as the `tests` of docling-core, and `DOCLING_SEED` other
changes. `rackmac-shell/tests/docling-test.rkt` does it in the app. On Marc's Mac the largest sample, 12.9 MB, is read as a text in 0.1 s (2026-12-25).
