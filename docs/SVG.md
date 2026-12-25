# SVG drawings: what shows, and how

_Written by Claude on 2026-12-24, on Rally 0.16, for #748. The choices are Claude's; Marc can overrule any of them. The last section says what is done and what nobody has tried._

## 1. What it is

An `.svg` file opens as a picture ([PICTURES.md](PICTURES.md)), and shows in a Markdown note where a picture would. It fills the pane, since a drawing is sharp at any size. It can be zoomed and moved, and not changed: Crop, Turn and Resize are
dim. OpenDocument files, and PowerPoint and Word files that hold a drawing alone, show it too. Most programs keep an ordinary picture beside a drawing in such files; then that one shows, since it is complete.

What a drawing has that does not show is said beside its size: "Not shown: shadows and other effects."

## 2. What is read

Aimed at what office workers meet: logos, icons, diagrams, and charts that other programs export.

| Shows | Does not |
|---|---|
| All shapes and paths, `use` and `symbol`, nested drawings, `switch` | Parts of other files, and anything on the web |
| Fills, lines with their ends, corners and dashes, arrowheads | Filters (shadow, blur), blend modes |
| Linear and radial gradients, patterns, clips, masks, opacity | Movement: it stands as it begins |
| Styles from attributes, `style`, and `<style>` with names, classes, ids, and one inside another | Other selectors, `@media`, `@import` |
| Text with its fonts where the computer has them, in parts, raised and lowered, turned, `text-anchor`, `textLength` | Text along a path; letters turned one by one; Inkscape's flowing text |
| PNG, JPEG, GIF and BMP pictures inside the file | Drawings inside such a picture |
| Words of web pages in a drawing (`foreignObject`), centred in their box | Their layout and look |

## 3. A stranger's file

- **Nothing runs and nothing is fetched.** Scripts are not read. A picture is taken from the file itself (`data:`) and from nowhere else, a file on this computer included.
- **A document type is allowed**, and nothing is fetched for it. Older programs write one, so refusing it would refuse many good files. Older Illustrator declares names in it for its styles, so names for plain words are put in, once, 4 MB in all.
  A name for markup, for another name or for a file is not.
- **Limits:** 32 MB, 200,000 elements counted each time one is used, a depth of 200, 1.5 million steps of outline, 4,000 tiles of a pattern, 40 million pixels for the pictures in it together. Beyond them a sentence says that the drawing has too much in it.
  Curves get fewer corners as a drawing grows, so that a large map shows before the limit is met.
- **A link in a note does not open an SVG file with the system's program**, which would be a browser, and a browser runs its scripts.

## 4. How it is drawn

`rackmac-svg/` reads a file into plain steps (`drawing.rkt`), in Racket alone: `tree.rkt` the elements, `css.rkt` and `style.rkt` how they look, `values.rkt` numbers and colours, `steps.rkt` paths and shapes, `outline.rkt` lines and the rule
evenodd as outlines to fill, `reader.rkt` the rest. `rackmac-shell/svg-paint.rkt` draws the steps with Rally at the size asked for, and keeps what it made for that size.

Rally fills paths by the nonzero rule, cuts to rectangles, and has level text (rally #491). So lines and evenodd are worked out as outlines, which stay sharp. **Clips of other shapes, masks, radial gradients, turned text and turned pictures are worked out
as pixels** in `svg-pixels.rkt`, for the screen's own pixels, again at each size. When Rally has them, that file can go.

A drawing with more than 60,000 steps, where a mask or a radial gradient counts for as many as 20,000 by how large it is, would hold the window up, so it is drawn once in the background, 3,000 pixels wide or high, and shown as a picture. It is soft when zoomed far in. Of very many masks the later ones are rougher, and layers more than 20 deep in one another are drawn as one.

## 5. Left for later

Changing drawings (#749); a drawing put into a Word document or a slide; copying one as a picture; `.svgz`; the test files of the W3C.

## 6. Where the work stands

Tests: `rackmac-svg/tests/reader-test.rkt` for what is read, hostile files too, and `rackmac-shell/tests/svg-test.rkt` for the colours at places of what is drawn, and for drawings opened and in a note, without a window on the screen.
All on files made for them. **Nobody has looked at one in the window**, and no Word or PowerPoint file that holds a drawing alone was tried.

Measured on Marc's Mac: small files are read in 1 or 2 milliseconds. At a new size, on the window's thread, 4,000 lines take half a second, and the worst that still counts as light, two
large oval gradients, 0.9. A map of 15,000 long curves opens in four seconds, in the background. A file made to be slow, 300 large oval gradients, took eleven, also there.
