# The Org spike (#1016)

Code to learn from, not to build on as it is. It stays on this branch. What it found: `docs/ORG-EXTENSION-DESIGN.md` on `develop`, "What the spike found".

- `parser.rkt` reads Org text and re-reads after an edit; `edits.rkt` has the four commands. Neither knows Rackmac.
- `part/main.rkt` is the extension. `tests/part-test.rkt` puts the three together, with `#lang rackmac/part` as the first line, and loads them without a window.
- `tests/run.sh` compares with Emacs. `tests/dump.el` and `tests/commands.el` ask Emacs; run it only with `-Q --batch`.

Nobody who works on this opens Org's own code or its tests.

## What Emacs does that the syntax description does not say, or says otherwise

Seen with Emacs 31.1 and Org 9.8.7, by giving it small texts of our own.

- **Lists.** Letters are no bullets unless a setting says so. `[x]` counts as a box but has no value. A text that starts on the line of a bullet or a footnote is always a paragraph. An empty item counts its own line as blank. Blocks and drawers are skipped when a list's end is looked for, LaTeX environments are not. `:end:` opens nothing in a list.
- **Headings.** A priority may be in small letters and in the middle of the title, and what stands before it there is not in the title. Blank lines may stand between the planning line and the property drawer. Planning words are read in any case.
- **Paragraphs.** `+--+`, a lone `*` and `#+begin: x` end one. A keyword with brackets in its name does not, unless it belongs to what follows.
- **Tables.** One drawn with `+--+` needs a closing rule. Cells hold no line breaks. A `#+TBLFM` line can take the table past the end of its list item.
- **Markup.** Sub- and superscripts take brackets up to three deep. `'`, `$` and `%` count as letters of a word, and so does the edge between Chinese or Japanese and Latin letters as an edge. All white space counts at the edges, also the kinds without width.
- **Links.** No plain or angle link inside the words of a link. A plain link takes balanced brackets of any kind, two deep, and ends in a letter, `-` or `/`. Types are read in any case.
- **Dates.** A range may mix `<…>` and `[…]`.
- **Code in a line.** `src_…` and `call_…` may go over several lines.
- **Radio targets** count only where they are really read as one.
