# What parts draw with

_Built on 2026-12-24 against Rally 0.10, and on Rally 0.11 since the same day. It compiles on both; nothing was run or tested on 0.11. The design is [REDESIGN.md](REDESIGN.md) §3.4, §3.5 and §3.9, and the kernel's
side is [KERNEL.md](KERNEL.md) §9.7. The code is `rackmac-elements/` and `rackmac-shell/views.rkt`._

A part shows something in the window in one of two ways, and each view gets a place of its own that clips it.

| Library | Grant | What it is |
|---|---|---|
| `rackmac/views` | none asked: every part has `(view data)` | Rally's vocabulary for a view as data, `described-view` and `view-changed!` |
| `rackmac/elements` | `(view elements)` | Rally's elements, signals, drawing and looks, and `element-view` |
| `rackmac/editor` | `(view elements)` | The text view with its decorations, commands and document |

A view is shown as a panel that the part registers (§6), or where a service asked for one, such as the picker.

A part that was not given `(view elements)` cannot require the last two: compiling it says why. No two libraries that a part can require give
different things the same name, since the part language has no `only-in`. Nor does one of these take a name that the part language has from the kernel.

## 1. A view as data

```racket
#lang rackmac/part
(require rackmac/views rackmac/shell)
(define count 0)
(define counter
  (described-view "Counter"
                  (lambda () (column/data (text/data (number->string count)) (button/data "More" #:action 'more)))
                  #:on-event (lambda (e) (when (eq? (view-event-id e) 'more) (set! count (add1 count))))))
(provide start)
(define (start grants) (register! 'panel 'counter (panel "Counter" 'right counter)))
```

- `describe` and `on-event` run as any call of a part's: with a deadline, a memory limit and Stop, and never on the window's thread.
- The view is described when it is first shown, after each event, and after `(view-changed! counter)`. Changes that come quickly are taken together, about a frame's worth at a time.
- When `describe` fails, the view stays as it was, and the kernel reports the failure with the part's name.
- One described view is shown in one place at a time.
- **A view is shown** in a panel that the part registers (§6), or where a service asked for one.
- **New with Rally 0.11:** an editor and a grid as data, `editor/data` and `grid/data`. The words of an editor are a `shared-text`, so that the person and the part can both change them: an event brings
  `text-edited`, and `shared-text-take` puts it in. `text-selected` tells what is selected, `cells-edited` what was typed into a grid, and `cell-data` says how one cell is shown. All of `rally/describe.rkt`
  is passed on but `plain-data?`, so these need nothing from Rackmac. They ask for no grant. Rackmac's own parts do not use them yet.
- `drag-description` takes no `#:files`. A part that writes the description's value out by hand can still name a file (§7).

## 2. A view of elements

`(register! 'panel 'clock (panel "Clock" 'right (element-view "Clock" (lambda () (canvas draw-clock)))))`. The procedure makes the element, each time the view is put in a window.

- **Everything but one thing runs on the window's thread**, since Rally takes changes there alone. The exception is what a text view asks for completions, which Rally runs on a thread of its own.
  It has the same limit, and is not among the part's four threads or its share of the processor. From a command or `start-work`, use `signal-post!` or `call-soon`.
- **Each procedure a part gives runs as that part**, wherever Rally calls it: with its guard, its grants and its name on a failure. What such a procedure returns is wrapped in its turn.
- **Each such call has a price**, some hundredths of a millisecond, and a grid asks thousands of times to draw one page. `kept-while` and `cell-by-block` (`rackmac-elements/blocks.rkt`) keep a part's answers outside the part while a signal has the same value (`#:merges` too),
  and ask for the cells of a block in one call. The sheets part's grid uses both: without them Page Down in a sheet takes twice as long.
- **It has the limit of a callback, and one that hangs is ended.** A call that took too long is reported when it returns. One that has run for 2 seconds is broken off and fails, as if it had raised; making the view has 10. After three in a minute, or three that failed, the part is turned off. What Rally or the kernel does for the part in between is not counted. Stop does not reach such a call, since the window's own thread reads the key. What it allocates is not charged to the part (#940).
  The memory it takes is not charged to the part.
- **A thread, timer or subscription that a view starts** ends when the grant is taken back or the part ends, and what was put off with `call-soon` or `call-after` is then not done.

## 3. The keys

A part with `(observe-input)` registers an `input-observer`, a procedure that takes a `key-press`: its type (`'key-down` or `'key-up`), key and modifiers. `rackmac/views` has the readers.
It is told after the key went on its way, on another thread, so it can neither take a key nor slow one. It is told nothing while a field that hides what is typed has the focus.
When it falls 200 keys behind, keys are left out.

## 4. Full access

A part with `(full)` may be written in any language, such as `#lang racket/base`, and require any module. It requires `'rackmac/kernel` for what the part language has of the kernel, and exports `start`.

- It runs with Rackmac's own guard, inspector and environment. So the approval says that Rackmac cannot hold it to its list.
- It still has the deadlines, the memory limit, and an owner that can be ended; and it still needs a grant for each of the kernel's doors.
- What runs is the source that was approved. It is not kept compiled, so it loads more slowly.
- Another library that it requires is loaded as a copy of its own. It can pass Rally's values to the window only through the three libraries above, for which it needs their grants.

## 5. Rally's public names, one by one

Every public name that `rally`, `rally/element`, `rally/draw` and `rally/editor` had in 0.41 was looked at. Since 0.42 many of those of `rally` are in `rally/grid`, `rally/dock`,
`rally/documents`, `rally/print`, `rally/forms`, `rally/transfer`, `rally/system` and `rally/owners`. What Rally added since 0.43 and would help a part is in [RALLY-USE.md](RALLY-USE.md), section 7; it is not passed on yet. `rackmac-elements/elements.rkt` and `editor.rkt` write out each name that is passed on, so
**a name that Rally adds is not passed on until somebody has looked at it**. In both files `provide` passes a name on as it is: values, readers and plain drawing.
`provide-handed` is for one that takes a procedure or changes something: it wraps the part's procedures and does Rally's work with the kernel's settings.

**A wrong argument is the part's.** The message has the part's name and the function's, and a contract that was broken blames the part's module, for Rackmac's own names and for those of Rally's
that are handed on. For that `passed.rkt` writes a handed name out where the part uses it. `rackmac-elements/tests/contracts-test.rkt` holds it.

### Changed when passed on

| Name | For a part |
|---|---|
| `read-picture` | Takes bytes only. Rally's takes a path too, which would go round the grant for a file |
| `drag-data` | No `#:files` |
| `text-style` | A font of Office's in `#:family` that is not installed has a free one of the same widths in its place, or the nearest there is (`office-fonts.rkt`). `font-there?` says of a name whether it or a stand-in is there |
| `set-property!` | Refuses a signal, which is given when the element is made. A value that the property does not accept Rally refuses itself |
| `request-drag-data` | Not the form `'files`, and no folder to put them in |
| `write-picture`, `write-pdf`, `pages->pdf` | As they are: they give bytes, and keeping those takes a `file` grant |

### Left out

| Why | Names |
|---|---|
| **They reach the whole window** (rally #411) | `element-parent`, `element-ancestors`, `element-owner`, `element-root`, `element-root-of`, `make-root`, `root?` and every `root-…`, `focus-in`, `focus-in?`, `focus-in-element`, `focus-order`, `owned-view`, `owned-view?`, `owned-view-made?`, `owned-view-type`, `make-owner`, `close-owner!`, `call-as-owner`, `current-owner`, `owner?` and every `owner-…`, `fire!`, `claim-press!`, `popup-host` and every `popup-host-…`, `update-element!`, `vnode`, `vnode?` |
| **They read what is shown, for assistive technology** | every `accessibility-…`, `semantics` and every `semantics-…`, `semantic-actions/c`, `semantic-text/c`, `element-semantics`, `normalize-actions`, `read-text`, `set-element-text-range!`, `element-control`, `text-content` and every `text-content-…` but `text-content/c` and `text-content-string`, `text-run` and every `text-run-…`, `text-place` and every `text-place-…`, `live/c` |
| **They set looks or callbacks for all** | `current-theme`, `call-with-theme`, `set-theme-source!`, `has-theme-source?`, `system-theme`, `system-appearance`, `system-look` and every `system-look-…`, `make-system-look`, `style-rule` and every `style-rule-…`, `define-element-style`, `define-style-names`, `apply-style!`, `clear-style-cache!`, `tooltip-delay`, `current-invoker`, `direct-invoker`, `guarded-invoker`, `invoke-callback`, `invoker/c`, `invocation?` and every `invocation-…`, `current-caret-order`, `current-format-locale`, `current-key-os`, `current-words`, `english-words`, `words/c`, `current-watchdog-limit`, `current-watchdog-action`, `report-stall`, `end-stalled-call!`, `stall?` and every `stall-…` |
| **Windows, screens and the program** | `open-window`, `window?` and every `window-…`, `set-window-title!`, `wait-for-windows`, `screens`, `host-screen` and every `host-screen-…`, `host-offers?`, `placement` and every `placement-…`, `datum->placement`, `dialog`, `dialog?`, `dialog-shown?`, `dialog-layer-style-names`, `ask-choice`, `call-now` (it can wait for itself), `application?` and every `application-…`, `current-application`, `run-application`, `quit-application!`, `menu-bar`, `bar-menu`, `set-menu-bar!`, `edit-menu`, `edit-commands`, `set-app-name!`, `set-app-progress!`, `tray`, `tray?`, `set-tray!`, `notification` and every `notification-…`, `notify!`, `withdraw-notification!`, `set-global-key!`, `remove-global-key!` |
| **Files, documents and settings: Rackmac has its own doors and services** | `choose-file`, `as-files`, `drag-data-files`, `write-file!`, `print-pages!`, `document` and every `document-…`, `open-document-window`, `open-document-set-window`, `leave-documents!`, `note-recent-file!`, `forget-recent-files!`, `recent-files`, `recent-files-menu`, `recoveries`, `recovery?` and every `recovery-…`, `offer-recovery!`, `keep-settings!`, `setting` |
| **Reading the clipboard takes the grant `(clipboard-read)`** and the kernel's `clipboard-text` | `clipboard?`, `current-clipboard`, `memory-clipboard`, `request-clipboard`, `request-clipboard-forms`, `request-clipboard-text` |
| **They run a part's work on a thread that the part's limits do not reach** | `task-view`, `arriving-items`, `arriving-items?`, `arriving-items-state`, `items-fetch!`, `items-fetch-stop!`, `fetch-while-attached!`. A part has `start-work`, and tells its view with `signal-post!` |
| **A developer's tools**, in `rally/dev` | `open-inspector`, `element-sources`, `live-require`, `run-live`, `rally-reload!`, `reloadable`, `reloaded` and every `reloaded-…`, `define-once`, `current-live-redefinition?`, `current-source-opener`, `view-state` |
| **Only a new type of element needs them, and its layout and paint are called directly** (rally #412) | `define-control`, `define-properties`, `constructor-…`, `constructor?`, `control-procedure`, `element-type` and every `element-type-…`, `element-binding`, `element-inputs`, `element-style`, `inputs->element`, `same-inputs?`, `property-source`, `in-flow-children`, `relayout!`, `min-content-width`, `add-state!`, `remove-state!`, `set-state!`, `set-uncontrolled!`, `row-texts` and every `row-texts-…`, `element-row-texts`, `look-properties`, `resolve-look`, `moving-look`, `motion-phase`, `motion-value`, `press-behavior`, `hold-behavior`, `roving-behavior`, `roving-step`, `type-ahead-behavior`, every `text-input-…`, `draw-part!`, `draw-focus-ring!`, `ring-overflow`, `draw-progress!`, `draw-slider!`, `draw-split-pane!`, `draw-text-input!`, `drop-target-on-drop`, `drop-target-on-leave`, `drop-target-over`, `rows-arriving?`, `rows-changes!`, `rows-count`, `rows-index`, `rows-parent-index`, `rows-ref`, `rows-watch`, every `source-…`, `list-view-role`, `text-view-type` from `rally/element` (`rackmac/editor` has it), `transition-for`, `transition-value/c`, `record-field`, `form-entry-make`, `mod?`, `line-break-symbols` |
| **They make events, which only the window does** | `make-key-event`, `make-text-event`, `make-pointer-event`, `make-wheel-event`, `make-focus-event`, `make-edit-event`, `make-gesture-event`, `drop-event`, and the structs' own names (`key-event` and so on; the readers and predicates are passed on) |
| **They let a part's code into a value that others handle** | `gen:items`, `gen:change`, `prop:interpolate` |
| **The part language has that name from the kernel** | `text-type`, the element type, where the kernel's is a presentation type; `key-chord`, where the kernel's reads a key from a string |
| **Contracts that no name passed on needs** | `role/c`, `state/c`, `action-name/c`, `device/c`, `edits/c`, `gesture-phase/c`, `gesture-type/c`, `overlay-kind/c`, `pressure/c`, `swipe-direction/c`, `wheel-phase/c` |
| **A library already has them**, or they are for Rally's own tests | From `rally/editor`: the names of `rackmac/text` and `rackmac/undo`; `rope-chunk-max`, `rope-chunk-min`, `rope-chunks`, `rope-depth`, `rope-leaf-count`, `rope-shared-ends`, `rope-invariant-errors`, `decoration-set-depth`, `decoration-set-invariant-errors` |

`register-font-file!` is in none of Rally's public modules, so a part has no way to it.

### They reach past the part's place and cannot be left out

| Name | What it can do | Why it stays |
|---|---|---|
| `popup`, `choice`, `combo-box`, `menu`, a context menu, a tooltip | Draw over the rest of the window. `popup` with `#:kind 'modal` holds the window until it is closed | Hardly a control does without one. So the prompt for a part's grants has to be in a window of its own |
| `focus!` | Takes the keys from where the person types. It takes one of the part's own elements, and no window | A picker has to put the caret in its field |
| `set-clipboard!`, `set-clipboard-text!` | Replace what is on the clipboard | Copy is an action of the control's own |
| A text view or a field that has the keyboard | Gets what the person pastes. Any other paste into what a part made, from a call, a key of its own or a button, is refused without the grant `(clipboard-read)` (`rackmac-elements/pastes.rkt`, #1063) | The person's Paste goes where the person types |
| `action` with `#:edit` | On a button or in a menu, runs Copy, Paste or Undo on whatever has the focus, also outside the part's place | Only the person's click does it, and it is how a toolbar has Copy |
| Any element that Rally itself hands to a procedure of the part's | Is as the part's own: its children can be read and changed | Rally gives such procedures the element they belong to |

This keeps a part from doing harm by mistake. **It does not hold one that means harm**: names are left out, and what Rally does under an owner stops mistakes too. So only the shipped parts and Marc's own code get `(view elements)`.

### Whose code runs, for Rally

Each part has an owner in Rally (rally #411, `rackmac-elements/owners.rkt`), made for its grant `(view elements)`, and what it makes with these libraries is that owner's. Rally calls nothing of an owner's
whose part has ended, keeps the part's code from walking out of its view, and says whose element a paste goes into. The view stands in an `owned-view`, which clips it.

- **What Rackmac makes for a part is Rackmac's.** When a part calls the kernel or the shell, Rally's owner is put aside until they return (`run-outside-in!` in `rackmac-kernel/window.rkt`). `handed` is for a procedure of
  Rackmac's that a part calls on the window's thread, and `owned` for one of Rally's that makes what is the part's (`handed.rkt`).
  A procedure that looks at the window round an element, such as at what has the keyboard, has to be one of the `handed`: Rally answers a part's code only about its own view.
- **Rackmac's work on a part's element is Rackmac's too.** Rally calls what is attached to an element as its owner's code. So the shell takes `while-attached!` and `element-after-layout!` from `owners.rkt`, and
  wraps the rest with `as-rackmacs`.
- **Grants, clocks and reports stay the kernel's.** An owner has none, and Rally's own limit for a call is not set. Each procedure of a part's is still handed over, so that the kernel knows whose it is.
  An element that is made from `inputs` belongs to the part that made those, whoever shows it (rally #645), and `pastes.rkt` goes by that.

## 6. For the shell

`rackmac-shell/views.rkt` offers the libraries when it is required, which has to be before any part is loaded.

| Binding | |
|---|---|
| `(view-element view #:on-described proc)` | The element for a view that a part gave, such as the picker's. A described view is empty at first: `proc` is called when the part has described it |
| `(tell-input-observers! element)` | Once for each window, with its outermost element: tells the observers of the keys |

The picker (`rackmac-shell/picker.rkt`) is the first use, and the side panels (`rackmac-shell/panels.rkt`) the second.

The shell is the window. A part’s code runs as that part, with the grants it was given. A part reads a document and draws its look through those grants. The values that parts and the window exchange are data: the picker's
`pick-request` and `candidate`, the `key-row` and `key-step` of the keys, and the `menu-heading`, `offered` and `menu-section` of the menus and the toolbar, and the `panel-request`, `panel-row`, `panel-item`, `outline-entry` and `margin-note` of the side panels, and the `pane` of the editor. Kinds of entry that parts add to go there too, with their structs; a kind that a part declared would go with that part.

`rackmac/docx` (`rackmac-shell/docx.rkt`) is a fifth, also with no grant: `(read-docx bytes)` gives a .docx file's text and its properties, or a sentence that says why it cannot be shown, and
`(write-docx bytes text settings)` the same file with its text changed, or a sentence that says why it cannot be saved; `(new-docx)` is an empty one and `(text->docx text)` one with a paragraph for each line. `style-looks`, `list-look`, `list-kind`, `bullets-of` and `list-labels` say what the file's styles and lists make of a paragraph. `other-format->docx` makes the bytes of a .docx document of a file in another format, `'odt` or `'rtf`, and `docx->other-format` that file again with what was changed, each or a sentence that says why it cannot ([OPEN-DOCUMENT.md](OPEN-DOCUMENT.md), section 5, [RTF.md](RTF.md)); `new-in-format` is an empty one, `made-of-format` says of which format a .docx document was made, `format-of-file` which one a file is, and `docx-alone` gives it as a .docx file by itself. It takes and gives bytes, and never a path.

`rackmac/docling` (`rackmac-shell/docling.rkt`) has no grant either: `(read-docling bytes)` gives a Docling document's text and its properties, `(write-docling bytes text settings)` the same document with its text changed, each or a sentence that says why it cannot,
and `(new-docling)` an empty one. `docling-mark` finds what every such file has in it ([DOCLING.md](DOCLING.md)).

`rackmac/mail` (`rackmac-shell/mail.rkt`) needs no grant either: `read-mail-document` makes a text of a saved message, and `attachments-in`, `attachment-at` and `attachment-content` are for what came with it ([MAIL.md](MAIL.md)).

`rackmac/old-office` (`rackmac-shell/old-office.rkt`) needs no grant: `old-doc->docx` makes the bytes of a `.docx` of a .doc file, or says why it cannot ([OLD-OFFICE.md](OLD-OFFICE.md)); `copy-name` and `file-name-of` give the name for a copy and that of the file a command is about.

`rackmac/pages` (`rackmac-shell/pages.rkt`) needs none too: `read-web-page` makes a text of a file's bytes, or a sentence that says why it cannot be shown, and `page-file` gives the bytes back ([PAGES.md](PAGES.md)).

`rackmac/to-read` (`rackmac-shell/to-read.rkt`) needs none too: the formats of other programs that show in the views of .docx, .xlsx and .pptx files, to read only, each a `format-to-read` in a list ([OPEN-DOCUMENT.md](OPEN-DOCUMENT.md)).

`rackmac/days` (`rackmac-shell/days.rkt`) needs none: `day-type`, for a command's argument that is a day, asks for it in words or from a calendar and gives what was typed; `day-from-words` says which day that is, seen from `(today)`; `no-day?` whether it was none; and `not-a-day` what to tell the person of words that are no day. `(day-after "2027-01-08" 30)` is so many days on, or back with a number less than 0, and `weekday-of` is 0 for a Sunday to 6.

`rackmac/characters` (`rackmac-shell/characters.rkt`) needs none: `(named-character "alpha")` is `"α"`, by the names of the HTML standard, or `#f` where it has no such name.

`rackmac/spelling` (`rackmac-shell/spelling.rkt`) needs `(documents read)`: `misspellings-of` gives the words in a document, by its record, that the system's checker does not know, each a `misspelled` with its place, the word, the stretches that its letters are in, its language and suggestions, `misspellings-in-background` the same for a `derived` value, resting while the person types, `misspellings-in` those of a context's document, `misspellings` those of a text by itself, and `misspelled-at` the one at its caret, `prose-kind?` says whether its kind is checked at all, `correction-type` is for an argument that is a suggestion, `ignore-word!` takes a word for right while Rackmac runs, and `spelling-problem` says why nothing can be checked, or is `#f`. The command `learn-word` teaches the system a word, with its language or `#f`, and `select-range` selects a place; a part needs the grant to call them.

`rackmac/sheets` (`rackmac-shell/sheets.rkt`) needs none: it is given data and gives data, and has no window. `read-csv-sheet` and `bytes->workbook` with `read-workbook-sheets` make sheets of a text and of a .xlsx file, `area-text` and `area-html` are the words of some cells for Copy, and `sheet-search` is for Find. The sheets part has the kinds of document, draws the grid, and says which cells are chosen (`chosen-value`, [SHEETS.md](SHEETS.md)). Reading or changing a whole sheet takes as long as its file is large, so that work has not the limit of a callback.

`rackmac/sheets` also has `sheet-drawings`, the charts and pictures that lie on a sheet.

`rackmac/drawings` (`rackmac-shell/drawings.rkt`) needs `(view elements)`: `paint-chart!` draws a chart ([CHARTS.md](CHARTS.md)), and `make-slide-pictures` decodes pictures as they show. A part calls them from a canvas of its own, as the part.

`rackmac/pictures` (`rackmac-shell/pictures.rkt`) is a seventh, with the same grant: `read-shown-picture` makes a picture of a file's bytes, or a sentence that says why it cannot, `shown-picture-missing` says what
of an SVG drawing does not show, `drawing-things` and what is beside it change what is in one, and `changed-file` makes the file after a `picture-change`. The kind, the element, the frame for cropping and the commands are the pictures part's (`rackmac-parts/pictures`), so a copy of the part carries them ([PICTURES.md](PICTURES.md)).

A part with a type of element of its own has `define-element`, `properties`, `element-data`, `run-callback!`, `zoom-behavior`, `takes/c`, `intrinsic-size`, `layout-child!` and `place-child!`. What the part gives the type, such as its `#:paint`, `#:on-event` and `#:layout`, a property's default or contract, and a callback that `run-callback!` calls, runs as that part, with its grants and its time for one call (`rackmac-elements/own-element.rkt`). Drawing that takes long is a library's work, whose time is not the part's.

`rackmac/slides` (`rackmac-shell/slides.rkt`) is an eighth, with the same grant: `bytes->slide-file` and `read-slides` make slides of a .pptx or .odp file, `note-slides` those of a Markdown note, `paint-slide!` draws one, and names that start with `with-` give the file after a change. `open-full-screen!` shows elements of the part's full screen, one on each display, in windows that the shell opens, and closes them when the part ends. The slides part (`rackmac-parts/slides`) has the kind, the slides large and small, the box to type in, what is chosen, the slide show and the commands, so a copy of the part carries them ([SLIDES.md](SLIDES.md)).

`rackmac/pdf` (`rackmac-shell/pdf.rkt`) is a ninth, with the same grant: `read-shown-pdf` has the program that reads PDF files open one, or gives a sentence that says why not, `pdf-unlock!` tries a password,
`shown-pdf-text` and `shown-pdf-outline` give a page's words and the headings, `shown-pdf-read-page!` its words and links once they are there, and `shown-pdf-draw!` pictures of the areas that are wanted now. It opens no link and keeps no place.
`shown-pdf-page-name`, `shown-pdf-page-words` and `shown-pdf-page-named` go between a page and the name the file gives it, `shown-pdf-turn!` turns one for as long as the file is open, `shown-pdf-turns` and `shown-pdf-down` say what that changed, and `shown-pdf-picture` waits for a picture, for paper.
`shown-pdf-changes` says whether highlights and notes can be written, `shown-pdf-with` shows the file with a list of changes, `shown-pdf-revision` tells which pages that touched, and `write-changed-pdf` gives the bytes to save.
The view, the links, Find, the password and the commands are the PDF part's (`rackmac-parts/pdf`), so a copy of the part carries them ([PDF.md](PDF.md)). For its pages the part has `pdf-claim-press!`, `pdf-each-frame!`, `pdf-page-semantics`, `pdf-page-text` and `pdf-page-text-bounds`,
which are the window's press, each frame, and what a screen reader hears; the names of Rally's stay out.

`rackmac/markdown` (`rackmac-shell/markdown.rkt`) needs `(documents read)`. It reads a note and registers nothing. The names of `rackmac-markdown/main.rkt` start with `md:` there. `(parsed value)` is the tree of a note's value, which is
made once for each text. `link-at`, `document-footnotes` and `outline-items` find what is in one, and `chart-of`, `view-words`, `diagram-of` say what a block of code asks for that shows as something else. The kind, the look and what is drawn in a note are the Markdown part's
(`rackmac-parts/markdown`), so a copy of the part carries them, and so are its commands: tasks, formatting, links, headings, tables, blocks of code, and export and import.

`rackmac/in-text` (`rackmac-shell/in-text.rkt`) needs `(view elements)`. It is for an element of a part's own that stands in a text, in an `inline-view` of its decorations, and gives what a part has no name of Rally's for (section 5), as narrow as it can be:
`look-properties` for the front of its `#:properties`; `(picture-semantics name)` for `#:semantics`; `caret-after-click` as its `#:on-event`; `picture-in-text-type`, the element of a picture that a text names, with `names-local-picture?`; and `draw-chart!` and `draw-diagram!`
for what `rackmac/markdown` read. `(text-round-of element)` is the text that the element stands in, for one that is laid out: `text-round-record`, `text-round-selection`, `text-round-modes`, `text-round-marks`, `text-round-font` and
`text-round-line-spacing` are signals of what shows there, and `text-round-paper?` says whether it is laid out for paper. `edit-round!` types in it, for a part that also has `(documents change)`, `select-round!` says where in it the commands act while the element has the keyboard, `focus-round!` gives the keyboard
back to it, `round-focused?` and `hear-round!` say that it has it, `show-in-round!` scrolls it, and `complete-as-round!` and `menu-of-round` give a text view inside the element the text's completions and its menu. A table of a note is made with these
(`rackmac-parts/markdown/table.rkt`).

`rackmac/note-questions` (`rackmac-shell/note-questions.rkt`) needs `(notes tasks)`: what a question finds in all notes of the person's folders ([OUTLINE-FORMAT.md](OUTLINE-FORMAT.md), section 14). `(answer-element! element question take!)` gives `take!` the answer, and
the next one when the notes change, while the element is in the window. An `answer` has `group`s of rows, each with its `found-kind`, `found-fields`, `found-cells` and `found-days`; `cell-words` says a value as a person reads it. `go-to-found!` shows
one in its note, `finish-found!` ticks a task there, and `change-question!` asks the person for another question. The part opens no file and is given no path.

The same library has all files of the part's own kind in those folders (`rackmac-shell/text-readers.rkt`), for a panel over them such as an agenda. The part registers a `text-readers` entry under the name of the kind, a procedure of a file's name and text, beside
its `text-tasks` entry. `(texts-read ctx kind)`, asked in what a panel shows, gives a `read-text` for each file with what the procedure made of it, or `#f` while they are read, and the panel is asked again when a file changes. A row's value can be a
`found-in-text`, a place in one, with the panel's type `found-in-text`: a click goes there (`open-found-in-text`), and a command of the part's takes it as its argument (`found-in-text-type`, `found-in-text-in`). `change-read-text!` changes such a file, open or not. `extensions/org/agenda-panel.rkt` does all of this.

`rackmac/notes` (`rackmac-shell/note-names.rkt`) needs `(notes names)`. For a view of a document it gives `note-names`, which `[[ ]]` can name, `note-headings` of one of them, `file-target`, what a link to a file beside the
document says, and `link-refusal`, why Rackmac would not open a link. It gives names and never a path.

What is pasted or dropped into a text comes to its kind through `text-arrivals` (`rackmac-shell/brought-in.rkt`): Rackmac reads the clipboard and keeps the files beside the text, and the part says which words stand for them. The commands `bring-files`,
which asks for files, and `paste-as-markdown` do the same for a command of a part's, with the grants to call them. `select-range` can say that it is a jump, so that Go Back leads to where the caret was.

`rackmac/markdown` also has what the commands for tables, formulas and views need: the names of `rackmac-markdown/tables.rkt`, `(note-formulas value)`, which gives the edits that the formulas under a note's tables come to and what is wrong with them,
with the functions of all parts, and `view-question-type`, for an argument that is the question of a view. What needs the files of the notes is a command of the shell (`rackmac-shell/note-doors.rkt`), which a part is given to call:
`put-answer` puts what a view finds now into the note as a table, and `open-or-make-note` opens a note in the first folder of notes, and makes it when it is not there.

The commands for tasks, code, export and import need more that is Rackmac's, and `rackmac/markdown` has it as well. `task-on`, `line-edits` and the names beside them (`note-tasks.rkt`) find the task that a place is in and say what a change of it comes to.
`named-texts` (`rackmac-shell/named-texts.rkt`) gives the texts of files that the document of a context names, such as those of `#+INCLUDE:`, when they are in its folder or in a folder of notes and are not hidden. The part gets no path.

`note->word`, `note->web` and `document->note` (`rackmac-shell/note-copies.rkt`) turn a note into the bytes of a .docx file or a web page, and a word processor's document into a note. They are Rackmac's own work, in the background, and do not count
against the part, since a long note takes longer and more memory than a callback may. What is given to them and comes back are texts, bytes and places: a tree of a note cannot leave the part, because it holds tables that can still change.

What a command of a part's cannot do itself, it calls, each with its grant `(call (command …))`:

| Command | What it does |
|---|---|
| `choose-new-file` | Asks where a new file goes, and then runs a command of the part's that is given a grant to write it, and one for the folder of its pictures if it asked for that (`rackmac-shell/exporting.rkt`) |
| `write-files` | Asks for a folder and writes several files in it, each a `file-to-make` with its name, its text and whether it is a program. All stay in that folder, and the person is asked before one is replaced that Rackmac did not write (`rackmac-shell/written-files.rkt`) |
| `open-new-file` | Shows the file that the part has just written in a tab |
| `run-code-apart` | Runs a block of code (Racket, Python, JavaScript, Ruby, Perl or R) in the system's sandbox, after the person's yes for exactly that text, and then the part's command with what it printed. `stop-code-block` ends it, and `forget-allowed-code` takes every yes back (`rackmac-shell/code-apart.rkt`) |
| `run-shell-code` | The same for the code of a shell, which runs with the person's rights in the folder of the document: the question says so, and a yes is for that text in that folder (`rackmac-shell/shell-runner.rkt`) |
| `show-explanation` | Shows a title and words in a window of their own, with a button for a command if it is given one (`rackmac-shell/explanation.rkt`) |
| `record-task-move` | Writes in the log what became of a task, and says when one that repeats is due again (`rackmac-shell/note-tasks.rkt`) |

What Enter does in a list is an entry of the kind `line-break` (`rackmac-shell/commands.rkt`), so a part needs no grant to replace `edit-text` for it.

A part turns a mode of its own on and off with the command `switch-mode`, with the grant `(call (command switch-mode))`: `(run-named-command 'switch-mode ctx 'markdown-source)`.

### What a part adds to the window (#975)

Every part may add these, with nothing asked for but what the last column says. Each goes when the part does: a panel also leaves the window, unless the part is loaded again.

| Kind | Value | What it needs |
|---|---|---|
| `panel` | `(panel title place content)`: a view, or a procedure that gives a value whose parts are rows. The View menu lists it | `(view elements)` for a view of elements. For rows with a `#:type`, that the part may run the type's default command. Only the window's own panels have a procedure for the type |
| `menu`, `menu-item`, `toolbar-item` | `menu-title`, `menu-item`, `toolbar-item` | That the part may run the command: its own, registered before, one that is open, or one it was given to call. The picture is one of Rally's |
| `status-segment` | `status-segment` | The same, for the command that a click runs |
| `document-view` | A procedure from a `document-pane` to an element view: it shows the documents of a kind, given with `#:scope (in-kind 'name)`, in place of the text editor | `(documents read)`, and `(view elements)` for what it makes |
| `text-beside` | A `beside-view`: something beside the text of a document, such as the slides that a note makes | `(documents read)`, and `(view elements)` for what it makes |
| `paper-slides` | A procedure of a document's record that gives its slides, or `#f`, for Print and Export as PDF | `(documents read)` |
| `settings-item` | `settings-item` | That the setting is the part's own. Only the window's own lines have a button |

- A procedure in one of these runs as the part, with the limit of a callback, and sees the document in front and no other, as a command does.
- One that fails is reported and left out, and the rest of the window is as it was. After three late answers the part is turned off, and then its panel, items and buttons go.
- A name that Rackmac or another part has already takes the grant to replace it.

### Links

`text-links` (`rackmac-shell/links.rkt`) is how a kind of document says where its links are: a procedure of the document's record and a position, which gives a `document-link` or `#f`. It is asked when the pointer
moves over the text and when the command `open-link` looks for one at the caret, so it reads what is parsed already where it can. Where a link leads, and what may open, is decided in `links.rkt` alone: a part gives the
target as it is written and opens nothing. `link-layer.rkt` lies round the pane, so an editor of a part's own has the click too, if it draws with a text view.

A view of a document that is no text finds its links itself. When the person follows one, it calls `follow-link!` of its `document-pane` with the target and the words that show for it, and the same rules decide. Before a link that leads
to a place in the same document it calls `leaving!`, so that Go Back leads to where the person was.

### Tasks

`text-tasks` (`rackmac-shell/text-tasks.rkt`) is how a kind of text says which tasks its files have: a `task-format`, with one procedure that finds the open ones in a text and one that says what changes when one is done,
started, cancelled or given another day. It is registered under the name of a kind that the same part brought, with the grant `(notes tasks)`. Rackmac lists such files among the notes, reads them with what is open and not saved,
looks again when one changes, and writes. So a part shows tasks in Today without a grant for any file, and gets no text of a kind that is not its own.
The same `task-format` says what has a day and a time in such a file. Rackmac's reminders (`note-reminders.rkt`) and Export Dates have these with those of the notes, so a part has no timer and no notification of its own.

`text-sections` (`rackmac-shell/section-moves.rkt`) is how such a kind says what a heading has under it and how it reads under another heading: a `section-format`. The command Move Heading To offers the headings of
all listed files of the kind, and writes both files, the one that it goes to first, so that a section is never in neither. Undo Rename, Move or Replace takes it back, and only when neither file was changed since.
For Markdown notes Rackmac knows this itself (`rackmac-shell/note-sections.rkt`), with the links and footnotes.

`text-archives` (`rackmac-shell/section-archive.rkt`) says which sections are finished and where a file has its archive: an `archive-format`. That name can come from a stranger's file, so Rackmac writes only beside the file, and only to a file of its kind or one whose name begins with its own.

### The editor

The service `editor` (`rackmac-shell/text-pane.rkt`) is given a `pane` for one view of a text, and gives an `element-view`. Rackmac's own is `rackmac-parts/editor`, which has Find in it.

- **The pane is all it gets**: signals for the text, the selection, the decorations and the look, and procedures for what a person did. The document, its undo and the caret stay outside. When the provider
  changes, fails three times in a minute or cannot make its view, the pane is made again by the next one, and the text and the caret are as they were. What was typed in the Find bar is lost.
- **Its procedures run on the window's thread, as the part that owns the editor.** An edit is made or refused before the key is done.
- **`attach!`** takes the element that has the text. An element hears a key before what is round it, so the keys that are bound have to be on that one.
- **A feature’s look lives in the part that owns it.** The Markdown part computes the look of a note and gives it as decorations. A provider adds its own to them, as Find does.

## 7. What is not known

- That a grant taken back ends a view's threads is settled by reading only. The picker's elements work inside Rally's layout, without a window on the screen. A call of Rally's by a part costs about 1.5 µs, and 4.4 µs when Rally calls the part back (`rackmac-shell/bench/wrapping.rkt`). It was 1.2 and 4.3 before the part was the one to blame (#950).
- A layout or paint procedure that raises, such as `canvas`'s, may reach Rally without going through its handler for callbacks.
- A description that is malformed is reported by Rally's log, without the part's name.
- A part that writes a description's value as a prefab structure can put a file's path into a drag. Then the program it is dropped on reads that file, if the person drags it there.
- A procedure that is a transparent structure is taken for Rally's own, and is not wrapped. The part language cannot make one; a part with `(full)` can.
