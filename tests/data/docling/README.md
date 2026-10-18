# Docling sample documents

Ten DoclingDocument JSON files (schema 1.10.0) from the ground-truth test data of
[docling-project/docling](https://github.com/docling-project/docling) (`tests/data/*/groundtruth/`),
copied unchanged on 2026-10-17. They are © The Docling Contributors under the MIT License; the
license text is in `LICENSE.docling` next to this file.

They were picked to cover what the Docling view shows, and the JSON layouts Docling writes:

| File | Source format | What it exercises |
|---|---|---|
| `docx_comments.docx.json` | Word | comments (notes layer, author/time prefix), a title with child paragraphs |
| `unit_test_formatting.docx.json` | Word | inline groups, the five formatting flags, links, nested lists, furniture, an embedded PNG |
| `docx_list_resumed_numbering.docx.json` | Word | list markers stored as text ("1.", "2.", then "3." after a bullet list) |
| `tablecell.docx.json` | Word | a table |
| `text_document_01.odt.json` | ODT | headings, nested lists, strikethrough, superscript; raw UTF-8 (`ensure_ascii=False`) |
| `hyperlink_02.html.json` | HTML | links, a picture without image data |
| `picture_classification.json` | PDF | pictures with provenance on two pages |
| `code_and_formula.json` | PDF | code, formula, caption, page footers, two pages |
| `2305.03393v1-pg9.json` | PDF | page headers, section headers, a table with spans and its caption |
| `right_to_left_01.json` | PDF | right-to-left text written as `\uXXXX` escapes (`ensure_ascii=True`) |

Every file must open, render and save back byte for byte (`tests/docling-json-test.rkt`,
`tests/docling-view-test.rkt`).
