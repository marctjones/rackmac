# What Rackmac could take from Rally instead of its own

_Review of 2026-12-30, of all of Rackmac on Rally 0.72 (`4de529f5`). Rally's public modules, manual, changelog, design and roadmap were read, and Rackmac's shell, parts and element
libraries searched for each public name of Rally's that they do not use. The replacements in section 2 are made. Marc chose both of those in section 3 on 2026-12-31 ([DECISIONS.md](DECISIONS.md), entry 48): the pictures are done, and the extensions come next. Real windows, macOS and Windows were not tried: the tests ran on Linux without a window._

## 1. In short

- **Rackmac is already built on Rally more than its own words suggest.** Files, recovery after a crash, undo's history, key profiles, printing, spelling, the clipboard, the panes, the grid and the
  connection to Claude Code all run on Rally's pieces. What stands around them is mostly Rackmac's own rules, not a second copy of the machinery.
- **What was a second copy is replaced** (section 2).
- **Two larger moves are worth making** (section 3): pictures from strangers decoded in a program of their own, and strangers' extensions run in one.
- **Undo, commands, documents, windows and the picker stay as they are** (section 4). Rally's versions are for a program that nobody changes while it runs.
- **The Rally language is no reason to rewrite a window that works** (section 5). It is worth having for the panels that people write.

## 2. Replaced on 2026-12-30

| Rackmac's own | Rally's | What it gives |
|---|---|---|
| `svg-pixels.rkt`: masks, clips of other shapes, oval gradients, turned words and pictures of an SVG drawing, worked out pixel by pixel (#1003) | `call-with-mask`, `radial-gradient` with two radii, a focus and an angle, `linear-gradient` between two points, `call-with-transform` | 185 lines less. Such a drawing at a new size: 13 to 21 ms where it took 100 to 290. Drawn again at the same size: up to 6 ms more for a mask, which is no longer kept as pixels. Sharp at every zoom, and in a PDF a turned word is text still |
| A grey command said nothing in the menus and the toolbar; only Find a Command said why | `off-because` (0.62) | The menu, the button and a screen reader say it: "Turn off Track Changes to do it." The reasons are those that a part registers as a `command-limit`, so a part has it for nothing |
| Nothing kept the display on during a talk | `keep-awake!` | It stays on until the show ends |
| `note-drawings.rkt` worked out a wide diagram anew in a smaller size | `call-with-transform` | A few lines less |

Before and after on the same cloud machine, in turn, without a window (`rackmac-shell/bench`): the start took 2.2 to 3.1 s both times, 2.66 and 2.64 s on average of four; a key in a new document 5 ms, and one in a text of 200 pages
holds the window for 1.2 to 1.6 ms, both as before.

## 3. Worth doing, and larger

| What | Now | With Rally | Costs | Recommended |
|---|---|---|---|---|
| **Pictures from strangers** (#988) | Every picture in a mail, a Word file, a slide or a note is decoded inside Rackmac, by a large C++ library. A picture made to harm could take over the program, with all of the person's files in reach. The window can stand still for a very large photo | `rally/pictures`: another program decodes, in the system's sandbox, without files and network. What comes back is pixels, and is checked | About 110 MB more while it runs, and more after a large photo, which is until half a minute after the last picture. The first picture comes a third of a second later or more. A Linux without a sandbox goes on as now, and should say so | **Done on 2026-12-31** ([PICTURES.md](PICTURES.md), section 3). PDF files are read apart for the same reason already |
| **Extensions by strangers** (#911, #860) | A part has a compartment and grants, inside the program. That stops mistakes, not somebody who means harm (docs/ELEMENTS.md, section 5) | `rally/extensions`: a process of its own in the sandbox. It sends its view as data and asks for each operation | About 130 MB and half a second to a second for each. No drawing of its own, and no wrapping or replacing of Rackmac's functions | **Done on 2026-12-31, for strangers' extensions only** ([PARTS-APART.md](PARTS-APART.md)). Rackmac's grants are the operations it may ask for. The person's own parts and the shipped ones stay in the program, where they can change it live |

## 4. Looked at, and kept

_Replaced in part on 2026-12-31: Marc decided that Rackmac adopts Rally's commands, work (undo) and kinds once Rally's redesign has finished them. For undo and commands, and for documents, [RALLY-REDESIGN.md](RALLY-REDESIGN.md) holds instead of this table._

| Rackmac's | Rally's | Why it stays |
|---|---|---|
| Undo (`rackmac-parts/history`) | `rally/work` | It is Rally's history already, fed by the kernel's commits, with a queue for each source and each step under a command's name. `rally/work` compares whole values, which suits a program's small data and not a long text |
| Commands (the kernel) | `command` and kinds of `rally/objects` | Rackmac's carry typed arguments, asking, grants, scopes, wrapping, recording and what undo takes back. Every part stands on them. Rally's would lose most of this |
| Files (`files.rkt`) | `rally/app` | They run on Rally's `document-set` already. The rest is what the kinds of files mean, encodings and grants. `rally/app` is for one value in a window, and its manual sends programs with tabs to the parts Rackmac uses |
| Windows, menus and toolbar | `rally/app` | The arrangement is a part's, from the registry. Rally draws it |
| Earlier versions (`version-store.rkt`) | `rally/platform/earlier-copies` | Rally keeps copies by age for one file. Rackmac's have names, the original, files that move, a limit on room, and forgetting |
| Key sequences (the service `keys`) | Rally's sequences and key profiles | The Emacs preset uses Rally's. The usual shortcuts go through the service, which is what lets a part bring another way of typing, such as vi's. Moving them would gain nothing now, and on a Mac would meet rally #732 |
| Picker, asker, Find a Command | `picker` and `command-palette` of rally-kit | Rackmac's picker is a replaceable part that sees titles and never what they stand for, with a menu for each row. The kit's does neither |
| Questions in a form (`blank-form.rkt`, `view-asking.rkt`) | `rally/forms`, `ask-for-record!` | The questions come from the note, not from a declaration in the program, and show in the picker's place. Parts have `record-form` already |
| Panels of rows (`panels.rkt`) | `record-table` | They are Rally's lists and trees. The rows are presentations, so that commands know what they stand for |
| Charts (`chart-paint.rkt`) | `chart` of rally-kit | Excel's charts with their axes, legends and places. The kit's is a small chart for a window |
| Diagrams in notes (`note-drawings.rkt`) | `rally/diagram` | A diagram there is an element. Rackmac's is drawn in a line of text, on paper and into a file, from what the note says |
| ### and the marks in sheets (`sheets/grid.rkt`) | The grid's own (rally #515, #500) | Rackmac first tries fewer decimals, as Excel does, and only then shows ###. The marks are frames for what Find found |
| Links in text (`link-layer.rkt`), fold triangles (`fold-mark.rkt`) | Recognizers of `rally/objects` | They come from the document's own reading and not from a pattern, and work in any editor a part brings |
| Follow Command, What Does This Do | `look-inside`, the inspector | They go from what is on the screen to the command and the part behind it. Rally knows elements only |
| The slide show's windows | Rally's show | Two displays, steps, notes and a clock, closed with the part that opened them |
| Empty line under a table in a note | `#:line-after-table?` | Tried. The height then has to come from the last cell alone, which would cut off a higher one beside it |

**Small, for when it is wanted:** `page-setup-dialog` for the paper and margins of notes, which are fixed now (rally #561); `pages->pdf-soon` for a PDF of many photos (a 77-page document takes
0.18 s as it is); an indent in the cells of Excel files and a mark on those with a comment; pictures that stand beside the text (rally #537), which belongs to the study of word processing; and lines
and the evenodd rule of SVG, which `rackmac-svg/outline.rkt` works out as outlines (about 200 lines) and `stroke-path!` and `path` with `#:rule` could draw.

## 5. The Rally language

`#lang rally` writes a window with `state`, `derived`, `part` and `each` in place of signals and procedures. Rally's own programs are 15 to 40% shorter in it, start as fast and take the same memory
(Rally's docs/LANGUAGE.md, sections 6 and 8).

- **Rackmac's own windows: no rewrite.** Settings, Parts and the permission window are 560 lines together, made from the registry's entries. Shorter by some lines, they would do nothing better. The language
  may be used for a new window of the shell where it reads better.
- **Extensions: not `#lang rally` itself.** A part is written in `#lang rackmac/part`, which lets in only what has been looked at and ties each procedure to the part's grants. `#lang rally` goes round both.
- **Its way of writing is worth having there**: `state`, `derived` and `each` as forms of `rackmac/elements`, for the panels and dialogs that people write. A small panel then needs no word about signals. It takes
  forms that Rally gives as a library, so that a language of somebody else's can hand them on (section 6).

## 6. What Rally lacks for this

For Rally's own project to decide. Nothing of it holds Rackmac up.

1. The forms of the language, as a library that another language can hand on with its own procedures around the part's.
2. Drawing: blend modes, a blur and a color matrix on a part of a drawing, and pictures made larger in squares. With them `svg-effects.rkt` (283 lines of pixel work) and most of `picture-tones.rkt` go (#1003).
3. The edges of a picture that is turned are jagged. `svg-paint.rkt` puts a clear pixel round it.
4. A text view that says how high its text is, for one that stands in another text. Tables in notes lay it out twice to learn it.
5. `pages->pdf-soon` says nothing when a page fails; a program that tells the person needs to hear it.
6. Public names for `decoration-source-key`, the reader for a pattern in a `text-search`, and `property-spec`, which `rackmac-elements` takes from Rally's private modules or reads past them.
7. A public way to have a picture decoded apart and wait for it, with its scale. `request-picture` only answers later on the window's thread, and gives the same `#f` for a damaged picture and one that is too large.
   Rackmac calls the `picture-worker` as the procedure that it is inside Rally.
8. A public way for a packaged program that runs in a namespace of its own to say that its bundle has a Racket for extensions. `rackmac-shell/apart/stand-in.rkt` calls `startable-again!` from Rally's private `own-program.rkt`.
9. Known and open: a Mac's menu bar takes later keys of a sequence (rally #732, ours #1084); undo for the language's state (rally #683).

## 7. Names of Rally's not yet offered to parts

Of the names Rally added in 0.43 and later, these would help somebody who writes a part, and none reaches past the part's view: `off-because` and its readers, `call-with-mask`, `stroke-path!`, `rally/diagram`,
`record-table`, `cell-drawing`, `cell-mark`. The rest are for the window, the program or a developer (`rally/work`, `rally/app`, `rally/web-page`, `rally/sign-in`, `rally/prompt`, `rally/extensions`,
global keys, trays) and stay out for the reasons in [ELEMENTS.md](ELEMENTS.md), section 5.
