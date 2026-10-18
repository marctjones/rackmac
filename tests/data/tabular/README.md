# Tabular test files

Files for the table editor (docs/TABULAR-MODE-DESIGN.md): CSV and TSV as spreadsheets write them. Collected on
2026-10-17 by Track 4 (`tab-corpus`). Nothing here came from the network and nothing holds client data: every
value is made up for this repository.

**Two folders, and the difference matters.** `real/` holds bytes a spreadsheet program wrote. `synthetic/` holds
bytes written by hand (`synthetic/generate.rkt`) to reproduce a shape the design cares about; they are *not*
evidence of what Excel or Numbers write. A test that needs "what Numbers writes" uses `real/`.

## Real files (`real/`)

| File | Program | How it was made |
|---|---|---|
| `numbers-synthetic.csv` | Numbers 14.4 for Mac (macOS 27.0.1), File > Export To > CSV | `make-numbers-synthetic.applescript` builds a 7 × 6 table of made-up matters and exports it with Numbers' own `export … as CSV` |
| `numbers-formats.csv` | the same | `make-numbers-formats.applescript`: one column each of text, number, currency, percent, date and time, checkbox, and an empty one |

Re-making them needs Numbers, and the second one writes the current time into its date column, so the committed
bytes are the reference. Numbers has no tab-delimited export (its formats are PDF, Excel, CSV and Numbers), so
there is no real TSV here.

**Not here, and why.**
- **Excel (Mac or Windows): not on the development Mac, so no file, and the questions below stay unanswered.**
  Do not infer Excel's bytes from Numbers'. To add them, the owner exports one workbook with a typed line break
  in a cell (⌥Return on Mac, Alt+Enter on Windows), a comma, a quote, a leading zero and an accent, in each of
  "CSV UTF-8 (Comma delimited)", "CSV (Comma delimited)", "Text (Tab delimited)" and "Unicode Text", and puts
  the files in `real/` with a line each in the table above.
- **Google Sheets: needs the owner's account.** File > Download > Comma-separated values (.csv) and Tab-separated
  values (.tsv), the same workbook.
- **An Outlook contacts export and a privilege-log export** (the plan's list) also need the owner's programs.

## What the real files show (hex-checked)

From `numbers-synthetic.csv` (Numbers 14.4):
- **Encoding: UTF-8 with no byte order mark.** "Müller" is `C3 BC`, "日本語" is `E6 97 A5 E6 9C AC E8 AA 9E`.
- **Records end with CRLF** (`0D 0A`), and **the last record has no line ending at all.**
- **A line break typed inside a cell is a bare LF (`0A`)**, inside a quoted field. So this is the "CRLF between
  records, a bare LF inside a cell" shape of §3.1, the one today's `buffer%` path rewrites (it saves the cell's LF
  as CRLF). This answers the plan's question *for Numbers*. For Excel it is unanswered (see above).
- **Quoting is minimal.** A field is quoted only when it holds a comma, a quote or a line break; quotes inside are
  doubled (`"Call re: ""settlement"", then email"`). A tab inside a cell is *not* quoted (`74 61 62 09 69 6E…`).
  Leading and trailing spaces are kept and not quoted (`trailing space ,`).
- **Values are not text once Numbers has them.** Setting the text `007` gave `7`: Numbers made it a number and
  the leading zeros are gone before the export. `=SUM(1,2)` became `3`: Numbers read it as a formula. That is
  what the person's file looks like after a round trip through Numbers; the editor must never do it.
- Numbers are written plainly (`1234.5`, `1000000`, `-12`, no thousands separator); dates entered as
  `2026-10-17` came back as `2026-10-17`.

From `numbers-formats.csv`:
- **Formatted cells export their display text, with the locale's format:** a percent column as `20%`, a date and
  time as `10/17/26 9:46 PM`, a checkbox as `TRUE` or `FALSE`. A currency column exported `199.98` with no
  symbol.
- **The space before "PM" is U+202F NARROW NO-BREAK SPACE** (`E2 80 AF`), not U+0020. A date parser that splits on
  a plain space misses it.
- The last field of the last record is empty and the file again ends without a line ending.

## Synthetic shapes (`synthetic/`)

One file for each row of §3.1's table, plus the Docling tables' neighbours. All written by `synthetic/generate.rkt`
(rerun it to see the bytes; the output is committed).

| File | Shape |
|---|---|
| `lf-minimal.csv` | LF, minimal quoting, trailing newline |
| `crlf-every-field-quoted.csv` | CRLF, every field quoted |
| `crlf-records-bare-lf-in-cell.csv` | CRLF between records, a bare LF inside a quoted cell (the shape Numbers writes) |
| `utf8-bom-crlf.csv` | UTF-8 byte order mark and CRLF: the shape *Excel's* "CSV UTF-8" is believed to write; **unverified** |
| `no-trailing-newline.csv`, `two-trailing-newlines.csv` | the ends of a file |
| `spaces-after-delimiters-doubled-quotes.csv` | spaces after commas, doubled quotes |
| `semicolon-decimal-comma.csv` | semicolon delimiter, decimal comma, a European date |
| `windows-1252.csv` | bytes `93 94 80` (curly quotes, euro): not UTF-8 |
| `utf-16le-bom-tab-crlf.txt` | UTF-16 LE with a byte order mark, tabs, CRLF: the shape of Excel's "Unicode Text"; **unverified** |
| `cr-only.csv` | CR only, as old Mac exports |
| `leading-zeros-long-ids.csv` | `007`, a 20-digit ID, `1-2`: values that must stay text |
| `concordance.dat` | Concordance load file: DC4 (`14`) delimiter, þ (`FE`) quote, Latin-1 |
| `ragged-rows.csv` | rows with too few and too many fields, an empty last field |
| `tab-separated.tsv` | a plain TSV |

The two Docling tables of the plan's list are Track 2's `tests/data/docling/tablecell.docx.json` (3 × 3, no
spans) and `tests/data/docling/2305.03393v1-pg9.json` (6 × 8, 6 spanning cells); they are not copied here.

## License

The values are invented for this repository and the files carry no third-party content, so the repository's own
terms apply. (The tree has no top-level license file yet; that is the owner's to add.) The two `.applescript`
files are ours.
