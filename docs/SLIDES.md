# PowerPoint files: how they are shown, and in which steps

_Written by Claude on 2026-12-24, on Rally 0.11. What is decided is in [FORMATS.md](FORMATS.md): a reader first, very good and not perfect. The choices below are Claude's; Marc can overrule any of them.
The last section says what is done and what nobody has tried._

## 1. What it is

A `.pptx`, `.ppsx` or `.potx` file, or one of these with macros, opens as slides: small ones down the left, the chosen one as large as fits, and its notes below it. It is read only: a file is never written, and no macro in it runs.

- The arrow keys, Page Up and Page Down, Space, Home and End, the wheel, the two buttons and a click on a small slide go through them.
- **Find** goes to the next slide that has the words, on it or in its notes, and marks them on the slide. **Copy** takes the text of the slide.
- **A line above the slide says what it does not show**, such as a chart, and that a slide is hidden.

## 2. The choices

1. **The reader works everything out.** `rackmac-pptx` gives each shape its place, colours, line, fonts and spacing, from the slide, its layout, its master and the theme. Whoever draws needs none of those. The result is a deck of
   `rackmac-slides`, the model that Markdown's slides have too, whose text is flowing text as in a Word file.
2. **Opening looks at the list of slides only.** The rest is read in the background on another processor.
3. **A slide is laid out in its own points at every size**, and drawn as a picture as large as it shows. So lines end at the same words in the small slides and the large one.
4. **Fonts that are missing have stand-ins of the same widths** where there are any, such as Carlito for Calibri. Text that PowerPoint made fit its shape is made a little smaller where it no longer does.
5. **One package reader for Office's files**, `rackmac-docx/office-file.rkt`, is shared with Excel's reader, with its limits.

| Shown | Not shown yet, or not as it is |
|---|---|
| Backgrounds, layouts and masters, themes | Animations, transitions, sound and video |
| Text with its lists, levels, spacing, links as text | Turned text and turned pictures stand level; raised and lowered text is small and not moved |
| About 90 of PowerPoint's shapes, and shapes a file draws itself | The other shapes are boxes; shadows, glows and 3-D |
| Fills with colours, gradients and pictures, lines, dashes, arrows | A gradient goes in one of eight directions; a picture fills the shape's box and not its outline |
| Pictures, cropped (PNG, JPEG, GIF, BMP) | EMF, WMF, SVG and TIFF pictures: a box with their words |
| Tables with their styles | Charts: a box that says so |
| SmartArt, as PowerPoint drew it last | SmartArt without that drawing: a box |

## 3. Limits for hostile files

Parts are unpacked only when they are needed, each up to a limit, whatever the file says of its size. There are limits on slides (3,000), shapes, table cells and the bytes of pictures. A slide that is damaged, or goes past a limit, is empty
or as far as it goes, with a sentence; the others show. A shape that cannot be drawn is left out. No link is followed. Pictures are decoded when their slide first shows, one at a time, and the large ones take at most 48 million pixels together.

## 4. Left for later

Showing it full screen (#740), charts (#743), making a PDF or pictures of slides, zooming in on a slide, choosing text on a slide with the pointer, and editing (#743). Turned text and pictures, outlines that clip a picture, and raised text
wait for Rally's drawing.

## 5. Where the work stands

The reader is in `develop` since 2026-12-24. Its tests pass since the same day, on made-up files and without a window on the screen: `rackmac-pptx/tests/pptx-test.rkt` for what is read, with files that mean harm,
`rackmac-slides/tests/outline-test.rkt` for lines, and `rackmac-shell/tests/slides-test.rkt`, which looks at what is drawn and opens a file through the app. **No file that PowerPoint itself wrote has been opened, and nobody has looked
at slides in the window.** Copy from the menu, the wheel, right-to-left text, and large files have no test.

Where it is: `rackmac-pptx/` reads and has no window; `rackmac-shell/slides.rkt` is the library `rackmac/slides`, with `slide-paint.rkt`, `slide-text.rkt` and `slide-pictures.rkt` beside it; `rackmac-parts/slides/` is the part.
