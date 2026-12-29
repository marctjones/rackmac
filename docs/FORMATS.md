# File formats: the order, and what each one gets

_**Decided by Marc on 2026-12-24 and 2026-12-25** ([DECISIONS.md](DECISIONS.md), entries 25, 26 and 33): the order below, with Excel, pictures and PowerPoint ahead of PDF, which waited for Rally's sandbox.
Reading first, then the editing ordinary office work needs; very good drawing, not perfect; no parity. **The plan, by Claude and not decided:** what each format gets. How common a format is, is a
judgement: a web search found no figures for ordinary office files. Lines of code were counted on 2026-12-24 and include tests where a package has them._

## The order

_Every format here opens on `develop`, PDF since 2026-12-29. The last column says where each stands._

| | Format | Why here | Where it stands |
|---|---|---|---|
| – | **Word, simple** (.docx) | Memos are what office workers write | Built, to read and edit ([WORD-PROCESSOR.md](WORD-PROCESSOR.md)) |
| 1 | **CSV, then Excel** (.xlsx) | Very common, and the code for tables was there. CSV put the grid in place that Excel needs | Built, to read and edit ([SHEETS.md](SHEETS.md)) |
| 2 | **Pictures** (PNG, JPEG, GIF, BMP) | Common and small: Rally decodes and draws them, and .docx files need them anyway | Built, with crop, turn and resize ([PICTURES.md](PICTURES.md)) |
| 3 | **PowerPoint** (.pptx) | Common, and the largest to draw well | Built, to read and edit ([SLIDES.md](SLIDES.md)) |
| 4 | **PDF** | Probably what office workers open most, but its reader has to run in the sandbox | Built on 2026-12-29 (#224, [PDF.md](PDF.md)), with Excise as the reader (entry 34) |
| – | **Then editing**, in the order Excel, PowerPoint, PDF | Reading comes before editing | Excel and PowerPoint built; PDF's highlights and notes built on 2026-12-29, waiting for the release of Excise that writes them; then forms, then pages (#961) |
| – | **Word, fuller** | After the other common formats. It does not wait for PDF (the plan) | Showing .docx in pages is being built (#981) |
| 5 | **Rarer, to read:** saved mail, RTF and HTML files, OpenDocument, old Office files, Apple's | Few files each | Built, sooner than the order asks. OpenDocument texts and RTF files can be edited too |

**PowerPoint was deferred on 2026-12-21** (#726), with Keynote and ODP. Entry 26 ended that for PowerPoint; Keynote and ODP can be read since 2026-12-24.
Markdown slides, diagrams and charts (the milestone "Later: slides from Markdown, diagrams and charts") are not files that colleagues send, so they come after, except the slide viewer (#740) and the picture view (#746), which 2 and 3 use. Markdown slides are in since 2026-12-29 ([SLIDES.md](SLIDES.md), section 6).

## What each one gets

**CSV and Excel.** Milestones: #895 and #729, then #735 and #598.

- *Read well:* every sheet, with values as Excel shows them (dates, currency, percent), column widths, merged cells, bold, fills and borders, frozen headings, and formulas with their last result. Charts stored in the file show beside the table: bars, columns, lines, areas, pies and scattered points ([CHARTS.md](CHARTS.md)).
- *Edit:* values and simple formulas, rows and columns, sort and filter, fill down, number format, bold and fill, a new sheet. Sums, averages, conditions and lookups are worked out again; a formula Rackmac cannot work out is kept and marked.
- *Left out:* pivot tables, macros, conditional formatting rules, data connections.
- *Needs:* merged and styled cells and rows of different heights (rally #105, in 0.11). A formula edited in its cell needs rally #481, which Rackmac has since Rally 0.12. Frozen columns are in Rally 0.25 (rally #478). No native library.
- *Have:* the table model (1,155 lines) and the CSV reader, writer and commands (2,150, in the old core), and `rackmac-docx`'s way of keeping a package's untouched parts. Since 2026-12-24 a CSV and Excel reader of our own, `rackmac-sheets`, and a part that shows both ([SHEETS.md](SHEETS.md)); nobody has tried it yet.

**PDF.** #224, #736.

- *Read well:* sharp pages at any zoom, quick scrolling in long files, Find, selecting and copying text, links, the outline, going to a page, printing.
- *Edit:* highlight, a note, filling in a form, and taking out, turning or joining pages.
- *Left out:* changing a PDF's text, redaction, certificates for signing, reading scans (OCR).
- *Needs:* a program made from Excise that draws pages and answers over its pipes, in a sandboxed process (rally #414), built for the three systems. Marc chose Excise in place of PDFium on 2026-12-25
  ([DECISIONS.md](DECISIONS.md), entry 34); the messages are in [PDF.md](PDF.md). Editing goes through it too (entry 45, #961).
- *Have:* writing PDF, and reading: pages, Find, copying, links, the outline, passwords, turning and printing.

**Pictures.** #746, the light edits of #747.

- *Read well:* the right size and turn, zoom, fit, next and previous in the folder. The same view in notes, .docx files and slides.
- *Edit:* crop, turn, resize.
- *Left out:* layers, filters, drawing. SVG drawings show since 2026-12-24 ([SVG.md](SVG.md)); simple diagrams can be made and changed in them since 2026-12-25 (#749).
- *Have:* since 2026-12-24 a reader with fit, zoom and actual size, and crop, turn and resize for PNG and JPEG ([PICTURES.md](PICTURES.md)).
- *Needs:* nothing new. Rally decodes pictures inside the window's process today; Rally plans to move that to a process of its own (rally #445).

**PowerPoint.** #743, #740, the smaller part of #742.

- *Read well:* each slide drawn with its theme, text in place, pictures, shapes and tables; thumbnails, notes, and showing it full screen. Charts are drawn as in Excel files. SmartArt shows the picture kept in the file where there is one, else a placeholder.
- *Edit:* the words on a slide, its notes, the order of slides, copying and deleting one, adding one from a layout, replacing a picture, words in tables, bold and other basic formatting, moving and resizing what is on a slide, adding, copying and deleting text boxes, pictures, shapes and tables, their colors, links, and the rows and columns of a table.
- *Left out:* animations and transitions, editing masters and themes, drawing shapes freely, video.
- *Needs:* to read, nothing new: Rally 0.11 shows a window full screen on a chosen display and writes PDF. To edit, text edited at its place on a drawn slide, to be checked against Rally when it comes. No native library.
- *Have:* the slide model (467 lines) and a viewer, sorter and presenter for Markdown slides (1,011, in the old core, part of it drawn with `racket/draw`). Since 2026-12-24 a PowerPoint reader of our own, `rackmac-pptx`, and slides in the new shell ([SLIDES.md](SLIDES.md)); with a slide show full screen, charts, and everything under *Edit*.

**Rarer, in this order, to read first; each can be saved as Word, Excel or a note.** None needs a native library.

| | Reading it well | Needs |
|---|---|---|
| **Saved mail** (.eml, .msg) | Sender, date, subject, the text, attachments that open. Common in some offices (#962). No sending, no mailbox. Both since 2026-12-24 ([MAIL.md](MAIL.md)) | Saving as a note, pictures in the message |
| **RTF and HTML files** (#611, #612) | Web pages: text, headings, lists, tables, links, to read; no scripts. Since 2026-12-24 ([PAGES.md](PAGES.md)). RTF: as Word, in the word processor, changed and saved since 2026-12-25 ([RTF.md](RTF.md)) | Pictures in web pages |
| **OpenDocument** (.odt #501, .ods #695, .odp #696) | As Word, Excel and PowerPoint, through the same views ([OPEN-DOCUMENT.md](OPEN-DOCUMENT.md)). All three do since 2026-12-24. Texts can be changed and saved since 2026-12-25, in the word processor, and presentations since 2026-12-29 | Saving spreadsheets |
| **Old Office** (.doc #608, .xls #609, .ppt #610) | The text, tables and values in order; not the exact look. All three since 2026-12-24, to read ([OLD-OFFICE.md](OLD-OFFICE.md)) | Files that Office itself wrote, to try them on |
| **Apple's** (.pages #605, .numbers #607, .key #606) | The text, tables and values ([IWORK.md](IWORK.md)). Apple publishes no description of these files. All three since 2026-12-24, to read | The formulas of Numbers; files that people made, to try them on |
| **Docling** (.json that Docling saved, #904) | What Docling read from a PDF or another file, with its headings, lists, tables and pictures; it can be changed and saved. Since 2026-12-25 ([DOCLING.md](DOCLING.md)) | Its YAML, DocTags and DocLang; new tables and pictures |

## Rules for all of them

- **What cannot be shown or edited stays in the file, and Rackmac says so.** A file saved without an edit keeps every part it had.
- **Readers written in Racket have limits** on size and depth (#861 for Word) and run away from typing, in a place when the file is large. **Native readers run in the sandboxed process** (entry 21).
- **Fonts decide much of the look.** Office's own fonts are missing on a computer without Office. Rackmac brings free ones of the same widths: Carlito for Calibri, Caladea for Cambria, Liberation for Arial, Times New Roman and Courier New (#330, `rackmac-elements/office-fonts.rkt`). One is used only where the font itself is not installed, and what is saved keeps the font's name. Aptos, Office's font since 2023, has none of its widths: Carlito stands in, and lines end elsewhere.
- **LibreOffice, Apple's apps and Office are references for tests only**, never needed to open a file (2026-12-20).
