# Spike rd-spike-view: an NSTextView in a Rackmac pane, following a Racket model

_The prototype ran on racket/gui and was removed with it (#793, 2026-12-21); the results below stand. To read or run it: `git show 92d3657:docs/spikes/docx-view.rkt`, with racket/gui installed._

_Track 1, `docs/RICH-DOCUMENTS-DESIGN.md` §7.1. Prototype: `docs/spikes/docx-view.rkt`. Tested 2026-10-17 on
macOS 27.0.1 (build 26A434, Darwin 27.0), Apple Silicon (arm64), Racket 9.3 [cs]._

## Verdict: GO, with conditions

An `NSTextView` can live inside a racket/gui window as a subview of an ordinary `panel%`, render everything the
legal subset needs that `text%` cannot, and follow a Racket model that stays the truth. The delegate refuses every
edit and the model re-projects; one ⌘Z undoes one action; composed input (marked text) commits as one model insert;
a 200-page document opens in about 25 ms and takes a keystroke in about 1.5 ms. Every automated check passes
repeatedly: 39 PASS on five full runs and two 60-cycle runs after the last fix. Two checks need the owner at the
keyboard and are listed as LIVE. The design's fallback (`WKWebView` with ProseMirror, §4.3) is not needed.

The four facts that decide it:

1. **Everything `text%` lacks is there and measurable.** Every line of a justified paragraph but the last ends exactly at
   the container width (700.0 pt); line heights follow each paragraph's own multiple (14.5 / 28.5 / 21.5 pt for
   single, double and 1.5 lines); 12 pt before and 6 pt after show up in the first and last line fragments; colored
   strikethrough and double underline read back from the storage and show in the view's own drawing; an
   `NSTextTable` lays out as a grid and is edited cell by cell; small caps come from the font feature where the font
   has them.
2. **The model can be the truth.** `textView:shouldChangeTextInRange:replacementString:` answering NO, the Racket
   model taking the edit, and the storage being replaced by the model's projection works for typing, deletion,
   paste, table cells and Tab. In track mode, deleted text stays visible and struck, with the storage length
   unchanged; deleting one's own insertion removes it outright. NSTextView's own undo is off and ⌘Z goes to the
   model's log.
3. **Input methods fit the plan.** While `setMarkedText:` composes, the text system edits the storage on its own (a
   subclass flag lets those edits through) and the model is untouched; the commit (`insertText:` while
   `hasMarkedText`) becomes exactly one model insert and the storage is re-projected. This was done
   programmatically; real input methods are a LIVE check.
4. **It is fast.** 5,000 paragraphs (100,000 words, 600,651 characters) with three paragraph styles, 500 revision
   runs and 100 comment highlights: projection 21 ms, open with first layout 25 ms (non-contiguous layout), full
   layout of all 200 pages 154 ms, a keystroke mid-document 1.5 ms median (model, one-paragraph re-projection and
   visible layout), a jump to the end 4 ms.

## How to run it

```
racket docs/spikes/docx-view.rkt              # all checks, window invisible (alpha 0, ignores the mouse); about 7 s
racket docs/spikes/docx-view.rkt --visible    # same, window briefly on screen (never frontmost)
racket docs/spikes/docx-view.rkt --cycles 60  # longer open/close loop (default 20)
```

One `PASS`/`FAIL` line per check, `LIVE` for checks that need a person, exit 0 only when all pass. Nothing is judged
by looking: geometry comes from `NSLayoutManager`'s line fragments and glyph rects, attributes from the text
storage, pixels from the view's own `cacheDisplayInRect:toBitmapImageRep:` (read from the bitmap's bytes), focus
from `[NSWindow firstResponder]`, releases from a subclass whose `-dealloc` counts, and every edit is checked
against the Racket model. The no-front process global keeps the app in the background; a Racket watchdog and a
libc `alarm` end a stuck run. The `--visible` run was not repeated after the last fix.

The model in the script is a stand-in (a paragraph of tracked segments, a table of cell strings), not
`rackmac-docx`: the spike asks whether the view can follow a model, not how the model works.

## The calls that worked

| Step | Call |
|---|---|
| Host view | `(send panel get-client-handle)` → `RacketPanelView`; an `NSScrollView` added with `addSubview:`, autoresizing mask 18 |
| TextKit 1, explicitly | `NSTextStorage` → `addLayoutManager:` an `NSLayoutManager` → `addTextContainer:` an `NSTextContainer` (`setWidthTracksTextView:` YES, padding 0) → `[[NSTextView alloc] initWithFrame:textContainer:]` (a `RackmacTextView` subclass) as the scroll view's document view |
| Refuse and forward edits | delegate `textView:shouldChangeTextInRange:replacementString:` → NO; the model applies the edit; `replaceCharactersInRange:withAttributedString:` (or `setAttributedString:`) with the projection, inside `beginEditing`/`endEditing`; `setSelectedRange:` |
| Commands such as Tab | delegate `textView:doCommandBySelector:`; the selector's name through `sel_getName` (not exported by `ffi/unsafe/objc`, bound with `get-ffi-obj`) |
| Command keys | the subclass's `keyDown:` hands ⌘-keys to Racket when no menu has taken them; `performKeyEquivalent:` likewise |
| Marked text | the subclass's `setMarkedText:selectedRange:replacementRange:` sets a flag the delegate honours; `insertText:replacementRange:` while `hasMarkedText` calls super, then hands the committed string and `markedRange`'s start to the model |
| Paragraph formatting | `NSMutableParagraphStyle`: `setAlignment:` 3 (justified on both ABIs), `setLineHeightMultiple:`, `setParagraphSpacingBefore:`, `setParagraphSpacing:`, `setTextBlocks:` |
| Run formatting | attribute names read from AppKit's globals (`NSStrikethroughStyleAttributeName`, `NSStrikethroughColorAttributeName`, `NSUnderlineStyleAttributeName` with 9 for double, ...) through `get-ffi-obj` |
| Small caps | `fontDescriptorByAddingAttributes:` with `NSFontFeatureSettingsAttribute` = [{type 37 (`kLowerCaseType`), selector 1 (`kLowerCaseSmallCapsSelector`)}] |
| Tables | `NSTextTable` with `setNumberOfColumns:`; one `NSTextTableBlock` per cell (`initWithTable:startingRow:rowSpan:startingColumn:columnSpan:`, border width and color) in the cell paragraph's style |
| Big documents | `setAllowsNonContiguousLayout:` YES; `ensureLayoutForBoundingRect:inTextContainer:` for the visible rect |
| Pixels | `bitmapImageRepForCachingDisplayInRect:` + `cacheDisplayInRect:toBitmapImageRep:`, then `bitmapData`, `bytesPerRow`, `samplesPerPixel` (4 samples of 8 bits at scale 2) |
| Close | delegate cleared, `removeFromSuperview`, release the scroll view (which owns the text view), the storage (which owns the layout manager and container) and the delegate |

## Results, check by check

**(1) Hosting and focus.** The scroll view fills the panel's `RacketPanelView` exactly and follows a window resize
(750 → 950 pt wide) and a split resize (950 → 700), with the text container tracking the view. `makeFirstResponder:`
moves focus in; `(send editor-canvas focus)` takes it back (first responder: `RacketView`).

**(2) Justify and line spacing.** Two justified paragraphs, one single- and one double-spaced, and a left-aligned
paragraph at 1.5 lines with 12 pt before and 6 pt after, in Times New Roman 12 pt at 700 pt width: every line but the
last of each justified paragraph ends at 700.0, and the last lines end at 698.4; fragment heights 14.51, 28.51 and 21.51 pt; the third paragraph's first fragment is 33.51 pt (21.51 + 12) and
its last 27.51 pt (21.51 + 6).

**(3) Strikethrough and double underline.** Both, with their colors, read back from the storage. In the cached
drawing (506 × 71 px), three full rows of red cross the deleted word and two separate blue bands run under the
inserted one.

**(4) Small caps.** Through the font feature: Baskerville (lowercase 113, small caps 119, capitals 184 pt wide for
"confidential") and the system font (121 / 139 / 165) give true small caps. **Times New Roman, Hoefler Text and
Courier show no change:** those fonts have no small-caps feature, and Times New Roman is the commonest font in legal
documents. See the conditions.

**(5) Table.** Nine cell paragraphs, each with its own block, lay out as a grid. Typing at the end of the middle cell
goes to that cell in the model ("Buyer Purchaser") and appears in the storage. Tab, sent as a key event, moves to the
end of the next cell through `doCommandBySelector:`. A row added in the model is projected (twelve cells).

**(6) Track mode.** Typing "all " after "pay " gives one insertion of four characters in the model, shown in blue with
a double underline. Deleting "fee" marks it deleted: still there, struck in red, storage length unchanged. Backspace
inside one's own insertion removes the character outright ("all " → "al ").

**(7) Undo.** ⌘Z, sent as a key event, undoes the backspace, then the tracked deletion, then the whole typed word in
three steps, leaving the storage exactly as it started; a paste is one step; NSTextView's `allowsUndo` is off.

**(8) Marked text.** `setMarkedText:` with "k" and then "か" shows in the storage while the model is untouched;
`insertText:` with "漢" commits: the model gains one insertion, `hasMarkedText` is NO, the storage equals the
projection, and one ⌘Z removes it. All 12 delegate callbacks ran on the main thread.

**(9) Latency.** As in fact 4, on a generated document of 5,000 paragraphs with revisions and comment highlights.

**(10) Release.** Closing frees the text view (`-dealloc` counted); 20 cycles free 20 views, and 60 cycles free 60,
with RSS flat at 372-410 MB and the Racket heap at 134 MB.

## Crashes, leaks and limits found

- **Autoreleased objects and Racket threads (two crashes).** The run died twice with `invalid memory reference`:
  partway through reading a bitmap, and partway through building the 5,000-paragraph projection. Racket's green
  threads share the main OS thread with racket/gui's event pump, whose root autorelease pool is "periodically
  destroyed and replaced" (`gui-lib/mred/private/wx/cocoa/README.txt:12-16`). An autoreleased object used across a
  Racket thread switch can be freed under the code using it. The fix is racket/gui's own rule: Cocoa work happens in
  atomic mode inside a pool of one's own (the script's `cocoa` form: `start-atomic`, an `NSAutoreleasePool`,
  `dynamic-wind`), and anything kept beyond that is retained. No crash since, in fourteen runs.
- **Memory looks like a leak in a loop that never yields.** Without `sleep/yield` between cycles, RSS climbed about
  4.5 MB per open/close cycle (377 → 642 MB over 60). racket/gui only finishes a frame's show and hide when events are
  processed. With a 10 ms yield per cycle, as an app always has, it is flat. Isolated runs (frames alone, the text
  view alone, plain text, a table) never trended.
- **Command keys sent to the window reach `keyDown:`, not `performKeyEquivalent:`.** `[NSWindow sendEvent:]` gives a
  ⌘-key to the first responder's `keyDown:`. Key equivalents are an `NSApplication` pass over the main menu and the
  key window, and a background process has no key window. The view therefore takes ⌘-keys in `keyDown:` when no menu
  claims them. Whether racket/gui's menu shortcuts (⌘S, ⌘W, ⌘Z as a menu item) win while the text view has focus is
  a LIVE check.
- **Small caps depend on the font**, as in (4).
- **A synthetic click cannot focus the view in a background test**, as the web-view spike found; focus was handed
  over with `makeFirstResponder:`.
- **Not exercised:** real input methods, dictation, autocorrect and smart quotes (both were turned off in the
  spike), trackpad scrolling, VoiceOver, printing, right-to-left text, and tables with merged cells.

## What the production view (`rd-view-read`, `rd-view-edit`) must handle

1. **The `cocoa` rule everywhere.** Every stretch of Cocoa calls that creates or holds autoreleased objects runs
   atomically in its own pool; projections are owned objects (alloc/init) handed to the storage and released; kept
   objects are retained. Callbacks hand work to Racket the same way.
2. **TextKit 1, built explicitly**, as here: tables need it, and a stack built by hand never falls back silently.
3. **Small caps for fonts without them.** Synthesize them, as Word does (capitals at a smaller size), without
   changing the storage's characters, which must stay the model's text. The likely route is TextKit 1's
   `layoutManager:shouldGenerateGlyphs:properties:characterIndexes:font:forGlyphRange:` delegate. Not built here.
4. **Numbering labels and islands.** Here storage index equals model index. Labels ("Section 1.01") and island
   placeholders are not model text, so either they are drawn without being characters (a layout manager subclass, or
   paragraph indents with the label drawn in them) or the projection keeps an offset map. Prefer drawing: copy, find
   and word count then see the model's text.
5. **Keys.** Menu shortcuts reach racket/gui's menus first in a real app (LIVE check); the view's `keyDown:` passes
   other command keys to the document's commands through `document<%>`. Undo coalescing (typing runs as one step) is
   the core's job (`rd-ops`), as the spike's stand-in model showed.
6. **Tables.** Tab moves between cells, and rows come from the model. Selection should match Word's (Tab selects the
   next cell's content), and merged cells need `rowSpan`/`columnSpan`, which the API has but the spike did not try.
7. **Lifecycle.** As in the web-view spike: clear the delegate, `removeFromSuperview`, release the scroll view,
   storage and delegate when the pane, tab or window closes. Keep the dealloc-counting loop as a regression test.
8. **Live check with the owner**: Japanese and Chinese input, the accent popup, dictation, autocorrect and smart
   quotes in track mode; a real click in and out; ⌘S and ⌘W while the text view has focus; trackpad scrolling.

## Confidence

High that the native view works on this Mac with Racket 9.3 CS. Every behaviour asked for in the design's §7.1 was
measured, not assumed, over many runs, and the two crashes were explained and fixed by racket/gui's own documented
rule. Medium on input methods and focus with a real keyboard and mouse, which a background test cannot reach. Older
macOS versions and x86_64 were not tested.
