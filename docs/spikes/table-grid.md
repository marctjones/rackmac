# Spike tab-spike-grid: a painted grid against an NSTableView, for the table editor

_The prototype ran on racket/gui and was removed with it (#793, 2026-12-21); the results below stand. To read or run it: `git show 92d3657:docs/spikes/table-grid.rkt`, with racket/gui installed._

_Track 4, `docs/TABULAR-MODE-DESIGN.md` §9. Prototype: `docs/spikes/table-grid.rkt`. Tested 2026-10-17 on macOS 27.0.1,
Apple Silicon, Racket 9.3 [cs], a 1470 × 923 pt display at 2×, the system in dark mode. The machine was shared with
five other Claude sessions, so timings vary from run to run; every timing below is a range over several runs._

## Verdict by §9's rule: GO `NSTableView`, provisional

The script's last line reads `VERDICT by §9's rule: GO NSTableView … PROVISIONAL on B5 …; A4, A5, A7 each have a NOT RUN
half that decides whether the other grid stays viable`. 19 PASS, 1 FAIL, 8 NOT RUN, and the one FAIL is A1, the painted grid's paint budget:

- **A1 FAILs by the written rule**, narrowly and only on the median. A real 2× canvas paints 49 × 12 cells of the
  1,000,000-row table in a median of 9.1–10.9 ms when the machine is quiet (12–21 ms under load) against the budget of
  8 ms; the 95th percentile, 11.7–12.2 ms, is inside the 16 ms budget. A3, A4, A5, A7 and A10 pass.
- **B1–B5 and B7 pass**, so the rule's second branch applies. B5 passes only because the subclass forwards command
  keys to racket/gui (a plain `NSTableView` delivers none), and B5's native half is NOT RUN.
- **The verdict is provisional on B5**, whose native key pass needs a real focused window (below). A4, A5 and A7 each
  have a half that needs one too; they decide whether the painted grid stays viable. If those pass and A1 is judged
  a near miss, the painted grid is also viable, so **the choice is the owner's**, with the numbers in "What the rule
  does not see".

The four facts that matter:

1. **Neither grid is a clear speed winner.** Painted: about 10 ms for any frame, whether a jump to rows never drawn,
   a three-row wheel step or a repaint of the same rows. Native: 0.55 ms (p95 0.9 ms) for a three-row wheel step, but
   8–32 ms (p95 32–37 ms) for a jump that fills the viewport with new cell views. Native wins the common case (wheel
   and trackpad scrolling) by 20 ×, and loses on jumps by about 3 ×.
2. **Rectangular selection and merged cells fit in `NSTableView`** in 74 lines of subclass (62 without the key
   forwarding), against the plan's "not native". Merged cells need overlay views, because a table's own `drawRect:`
   is painted under its row views. What is not built: editing a merged cell, merged cells while scrolling, header
   selection, keyboard range extension.
3. **Accessibility favours native.** The painted grid is one labelled element (A9). `NSTableView` exposes `AXTable`,
   its 1,000,000 row elements, 12 columns and every cell's row, column and value (B6).
4. **The painted editor works, with two traps** found here: `[line-count 1]` gives an `editor-canvas%` a 26 pt minimum
   height, so an 18 pt row cannot hold it, and a panel lays its children out again only after `change-children` (A3).

## How to run it

```
racket docs/spikes/table-grid.rkt            # all checks, window invisible (alpha 0, ignores the mouse); about 60 s
racket docs/spikes/table-grid.rkt --visible  # same, windows on screen but never frontmost
racket docs/spikes/table-grid.rkt --png DIR  # also write the painter's bitmaps and two NSTableView captures as PNGs
racket docs/spikes/table-grid.rkt --cycles 60
```

One `PASS`, `FAIL` or `NOT RUN` line per check of §9 (A1–A10, B1–B7), the tally, one line per section, and the verdict
line. **Exit code:** 0 when nothing FAILed, 1 when a check FAILed. NOT RUN is not a pass: it is listed, and it marks
the verdict provisional when the check gates it. §9's "exit 0 only on all PASS" would make a clean run impossible
while live checks exist, so NOT RUN does not fail the run. `--nstable` of §9 was not built: the B checks share the
helpers and take 30 s.

Nothing is judged by looking. Paint times come from inside `on-paint`, geometry from `convertRect:toView:` on the
views, pixels from bitmaps (a bitmap-dc% for the painter, `cacheDisplayInRect:` for the views), focus from
`[NSWindow firstResponder]`, native frees from an associated object whose `-dealloc` counts (so racket/gui's own view
classes need no subclass), and every edit is checked against the model. The no-front process global, the alpha-0
window and two watchdogs follow `docx-view.rkt`, and so does its rule for Cocoa: atomic mode inside a pool of its own,
and a retain for anything kept. No crash in the final runs; the one process abort on the way was an unrecognized selector
sent to an AppKit object (below).

The model is a stand-in with the interface the real one will have, not `rackmac/table/`: a text getter and a span
lookup per cell. The big table (1,000,000 rows × 12 columns) is computed on demand and never materialized; the merged
table is the 6 × 8 table of Docling's own corpus (`tests/data/docling/2305.03393v1-pg9.json`, read with `json`, 6
spanning cells).

## Results, check by check

**A1 paint budget (FAIL).** The canvas is 1249 × 895 pt (the frame asked for 1300 × 1000 and was clamped to the
display), so 49 rows × 12 columns = 588 cells, at 2×.
- 200 jumps spread end to end, every paint on rows never drawn: median 9.1–10.9 ms, p95 11.7–12.2 ms, worst 33 ms
  (quiet), 12–21 ms median under load. Where the time goes, per paint: the cells 7.6 ms (4.5 of it `draw-text`), the
  grid lines 1.2 ms (one `dc-path%`; as 600 `draw-line` calls it was 3.7 ms), the background 0.4 ms.
- 200 wheel-sized steps (3 rows): median 9.2–11.0 ms. A repaint of the same rows (a selection move): 8.9–11.4 ms.
  So a painted frame costs about 10 ms whatever changed, and a keystroke repaints as much as a scroll.
- The same painter on a 1600 × 1000 bitmap-dc% at 2×: 5.0 ms, the design's 4.3 ms estimate. The canvas's own dc is
  about twice as slow. Painting into an offscreen bitmap first and drawing it on the canvas was slower, 11.5–12.4 ms:
  the blit costs what it saves.
- Two things measured in throwaway probes (not saved): `draw-text` costs about 22 µs for a string it has not drawn
  before and 9.6 µs for one it has (racket/draw caches layouts by string), which is why the design's 4.3 ms, measured
  on repeated strings, was optimistic for real data; and under load the first drawing operation of a paint cost 4 ms
  (a full-canvas fill), against 0.4 ms when quiet.
- Untried, and what a production painter would try: blit-scrolling a backing bitmap (paint only the rows that scrolled
  in) and caching rows; both would help wheel steps and neither helps a jump.

**A2 scrolling (PASS; trackpad NOT RUN).** racket/gui delivers a wheel notch as a `key-event%` with key code
`'wheel-down` or `'wheel-up` to `on-char`, not as a `mouse-event%`. 333,322 events (3 rows each) reach the last row
exactly (top row 999,952, last visible row 999,999) and the same number bring it back to row 0, with the view's top
row equal to the expected value after every event.

**A3 overlay editor (PASS at 2×; 1× NOT RUN).** An `editor-canvas%` created after the grid canvas, inside a `panel%`
subclass whose `place-children` puts it on the active cell, sits on the cell with 0.0 pt error in position and size,
read back through `convertRect:toView:` on both views: a plain cell, after a column resize, after scrolling to row
123,460, and on a merged cell (1 × 3). It is above the grid in subview order, and the pixel at the cell's right end is
the editor's own background colour. Traps found:
- `[line-count 1]` makes the editor 26 pt tall at least and 14 pt wide at least, whatever the panel asks; 18 pt rows
  need the editor created without a line count (min width and height 1).
- `place-children` runs once at show and again only when the panel's children change. `reflow-container` does nothing
  when no child's size changed, and `get-children` includes hidden children. `(send panel change-children values)`
  makes the panel lay out again whenever the editor moves.
- This Mac has only a 2× display, so 1× is NOT RUN; the placement is in points.

**A4 focus and keys (PASS; real click and keys NOT RUN).** Typing "x" opens the editor holding "x" with focus in it;
Return commits and moves down, Tab commits and moves right, Escape leaves the old text, and afterwards the
first responder is the grid canvas's view. Arrow keys move the selection, and step over a merged cell as one cell
(right of a 1 × 3 cell is column 6, down from a 2 × 1 cell is row 2). Focus moves with `(send canvas focus)`; a
synthetic click cannot focus a view in a background window.

**A5 menus while editing (PASS through racket/gui's dispatch; native pass NOT RUN).** With the editor open,
`(send frame on-subwindow-char editor event)` for ⌘Z, ⌘C and ⌘S reaches the frame's menu-bar items: ⌘Z ran the cell's
own undo and, after commit, the owner's undo; ⌘C and ⌘S ran theirs. This exercises racket/gui's own path. In a
foreground app the native `NSMenu` key-equivalent pass runs first, and a background process has no key window: a probe
found `[NSApp mainMenu]` holding one item (not the frame's menu bar) and `performKeyEquivalent:` answering NO.

**A6 input methods (PASS programmatically; real input NOT RUN).** racket/gui's `RacketView` implements the older
`NSTextInput` protocol (`setMarkedText:selectedRange:`, `insertText:`, `firstRectForCharacterRange:`, `hasMarkedText`,
`markedRange`, `unmarkText`), not `NSTextInputClient`'s `replacementRange:` forms or
`attributedSubstringForProposedRange:`. Marked text "か" then `insertText:` "漢" left `hasMarkedText` NO, put "漢" in
the editor, and after Return gave exactly one owner edit; nothing reached the owner while composing. The accent
pop-up and dictation may use the newer methods; that is the likely trouble.

**A7 hit-testing and selection (PASS; real mouse NOT RUN).** Eleven column edges (one point inside each side), row
edges, header, gutter, corner and past-the-end resolve exactly, and still do after a column resize. A drag and a
shift-click give the right ranges, and the painted tint, read from the bitmap at 1× and 2×, matches the model's range
cell for cell (0 mismatches). In the merged table every point of a merged rectangle resolves to its origin cell, and
a range that cuts a merged cell grows to hold it.

**A8 goldens (PASS as structure).** `tests/ui-harness.rkt` says tests never compare against golden images because
font rasterization differs between machines, so A8 reads structure from pixels as that harness does: two paints
are byte-identical; at 1× and 2×, light and dark, the surface, the rule under the header and the gutter rule have the
token colours; light and dark differ; in the Docling table a merged cell has no line inside it, an ordinary edge has
one, and header cells are shaded. `tab-grid` should commit the same kind of measurement through `render-bitmap`,
`bitmap-pixel-hex` and `with-appearance`, not PNGs. `--png` writes the bitmaps for a person to look at.

**A9 VoiceOver, minimum (PASS; spoken NOT RUN).** The grid's view takes `setAccessibilityElement:` YES, role `AXGroup`
and the label of the active cell ("Status, Withheld, row 12"), read back after each move, and
`NSAccessibilityPostNotificationWithUserInfo` posts an announcement. A plain canvas view has role `AXUnknown` and no
children, so VoiceOver sees one labelled element: no rows, columns or table navigation.

**A10 release (PASS).** Twenty open-and-close cycles free all 40 native views (a counted `-dealloc`) and collect all 20
Racket frames. RSS falls from about 600–620 to 575–610 MB (trend −0.8 to −2.5 MB per cycle, with a collection and a
yield each cycle).

**B1 hosting (PASS).** A view-based `NSTableView` in an `NSScrollView`, a subview of the panel's client view
(`RacketPanelView`) with autoresizing mask 18, fills the host exactly and follows a window resize (950 → 750 pt) and a
split resize (→ 500 pt).

**B2 large data (PASS).** The data source answers `numberOfRowsInTableView:` and `tableView:viewForTableColumn:row:`
over the 1,000,000-row model. 200 jumps end to end asked for 576 cells a step at most (the viewport holds 45 × 12 =
540), none for a row outside the viewport (± 3), and reached row 999,999. Frame time (scroll, layout, display): median
7.7–31.9 ms, p95 32–37 ms (73 ms under load) for jumps; median 0.55 ms, p95 0.85–0.88 ms for three-row steps. The
jump median is bimodal between runs; the p95 is not.

**B3 editing (PASS).** Starting an edit with `editColumn:row:withEvent:select:` (the cell's field must be editable
at that moment and not otherwise, so that clicks reach the table) puts a field editor (`NSTextView`) in the cell.
Return, sent to the window as an `NSEvent`, ends it with `NSReturnTextMovement` (16) and one owner operation.
Escape ends it with nothing sent to the delegate, no owner operation, the first responder back on the table and
the old text showing. `controlTextDidEndEditing:` goes to the text field's own delegate, not the table's; the data
source sets itself as the delegate of each field it hands out.

**B4 rectangular selection and merges (PASS, 74 lines).** The subclass `RackmacGridTable` tracks `mouseDown:` and
`mouseDragged:` and fills each selected cell in `drawRect:` from AppKit's own row and column rectangles. A 3 × 4
range painted correctly; after scrolling 500,000 rows away and back; with its top row scrolled out; and after
`moveColumn:toColumn:`, with the identity of each column read from `tableColumns`. Merged cells: the table's grid
lines are drawn under its row views, so a `drawRect:` fill cannot hide them (probed). Each merge is an overlay
view above the rows, transparent to the mouse (`hitTest:` returns nil), filled with the table background and drawing
the text once, and placed again from `tile`, `layout` and `viewWillDraw`. In the capture of the Docling table a merged
cell has no line inside it and ordinary cells do. **Not done in those lines:** editing a merged cell, merged cells
while the table scrolls (the Docling table has 6 rows), selection by header, keyboard range extension. A production
version also needs the clip view's bounds-change notification, which was not exercised.

**B5 keys while first responder (PASS with forwarding; native pass NOT RUN).** With a plain `NSTableView` focused,
⌘Z, ⌘S and ⌘D delivered with `[NSWindow sendEvent:]` reach nothing: no menu callback, no `on-subwindow-char`.
The control proves the delivery is fair: the same events reach the menu when a racket/gui `editor-canvas%` has focus.
A `keyDown:` override that hands ⌘-keys to the frame's `on-subwindow-char` (the technique of `docx-view.rkt`, about a
dozen lines) makes all three reach the menu items and the frame. Whether ⌘Z, ⌘S and ⌘D reach racket/gui in a foreground
app, where the native key-equivalent pass runs first, is the NOT RUN half (as A5's).

**B6 VoiceOver (PASS).** Through the legacy accessibility attributes: the table's role is `AXTable`, it exposes
1,000,000 row elements (lazily) and 12 columns, row 14 has 12 cell elements, and each is an `AXCell` with its row and
column index range and a text field cell child whose `AXValue` is the model's text ("Review" at row 14, column 1).

**B7 release (PASS).** 40 of 40 native views freed over 20 cycles, RSS trend 0.04 MB per cycle. An earlier run grew
7 MB a cycle: the spike's own table of frames by view address was never cleared, so the frame, with its window, lived
on. The views were freed all the while; only RSS showed it.

## Crashes, leaks and limits found

- **An unrecognized selector aborts the process.** `-[NSTableRow accessibilityChildren]` does not exist (the legacy
  `accessibilityAttributeValue:` does); the Objective-C exception went through the FFI as `abort`, exit 134, with
  no Racket handler involved. Guard every selector the code is not sure of with `respondsToSelector:`.
- **A global table keyed by view address must be cleared on close** (B7's 7 MB a cycle).
- **A `bitmapImageRepForCachingDisplayInRect:` of a small `NSTableView` came back blank**, while the same capture
  of its scroll view was right. The scroll view reported flipped coordinates.
- **Text in a captured table is drawn for the app's appearance** (here dark): colour tests must compare against the
  table's own interior pixels, not fixed values.
- **Not exercised:** real input methods, dictation, trackpad momentum, a real mouse, VoiceOver spoken, a foreground
  key pass, 1× displays, older macOS, Intel, right-to-left cells, very long cell text (the editor is one line).

## What the rule does not see

- **A1's threshold came from an optimistic measurement.** The design's 4.3 ms was a bitmap-dc% on repeated strings;
  the same painter on a real canvas on real data is 2 × that, so 8 ms was never reachable by a straight port. Whether
  10 ms is acceptable depends on whether a repaint per keystroke and per scroll step at 10 ms is acceptable beside a
  16.7 ms frame: it is, with 40% headroom, on a quiet machine, and not under load (12–21 ms).
- **What `NSTableView` costs in code:** a subclass of about 75 lines plus the data source and delegate (about 40),
  three re-placement hooks for merges, `keyDown:` forwarding, the callbacks' `#:async-apply`, and the FFI rules above.
  Track 1 already hosts an `NSTextView` this way (`docx-view.md`).
- **What the painted grid costs:** the 10 ms frame (blit-scrolling untried), its own accessibility, input methods on
  the older protocol, and the editor traps of A3. It keeps tokens, light and dark by role, pure painters tested on a
  bitmap-dc% and no FFI.
- **Look.** The native table follows the system appearance and colours, not `rackmac/ui/tokens.rkt`; tokens can be
  applied to its colours but were not.

My reading: take the rule's answer, `NSTableView`, if the live checks below pass, because it scrolls at a twentieth of
the cost, is fully accessible and needs no input-method work, and B4 shows the plan's two objections (selection and
merges) cost about 60 lines. Switch to the painted grid if B5's native pass fails or merged-cell editing proves
expensive. The painted grid is not ruled out: A3–A10 all pass and A1 misses by a median of 1–3 ms.

## Live checks for the owner (NOT RUN)

Each needs a real focused window, so each stays NOT RUN until someone does it. B5 gates the verdict; A4, A5 and A7
decide whether the painted grid stays viable.

| Check | What to do |
|---|---|
| A2 trackpad | scroll the painted grid with a trackpad flick; it should stop on a whole row |
| A3 at 1× | place the editor on a non-Retina display or a scaled 1× mode |
| A4 click and keys | click a cell, type, press Return, Tab and Escape |
| A5 native keys | with the editor open in a built app press ⌘Z, ⌘S and ⌘C |
| A6 input methods | Japanese Hiragana input, the accent pop-up (hold a vowel), dictation (fn fn) in a cell |
| A7 real mouse | click, drag and shift-click cells, a column edge and a merged cell |
| A9 spoken | VoiceOver on (⌘F5), move with the arrow keys: column, value and row should be spoken |
| B5 native keys | the same three keys with the `NSTableView` focused |

## Confidence

High that the numbers are real and the checks that ran are right: every one reads back from views, bitmaps or
counters, and three full runs agree. Medium on the verdict: it rests on a written threshold that this measurement
shows was optimistic, on B5's live key check, and on one stand-in model; and the timings move by a factor of two with the
machine's load. Low on merged cells in `NSTableView` beyond drawing, which was not tried.
