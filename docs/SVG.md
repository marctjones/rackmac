# SVG drawings: what shows, and how

_Written by Claude on 2026-12-24, on Rally 0.16, for #748. The choices are Claude's; Marc can overrule any of them. The last section says what is done and what nobody has tried._

## 1. What it is

An `.svg` file opens as a picture ([PICTURES.md](PICTURES.md)), and shows in a Markdown note where a picture would. It fills the pane, since a drawing is sharp at any size. It can be zoomed and moved, and what is in it can be changed
(section 5). Crop, Turn and Resize are dim. OpenDocument files, and .pptx and .docx files that hold a drawing alone, show it too. Most programs keep an ordinary picture beside a drawing in such files; then that one shows, since it is complete.

What a drawing has that does not show is said beside its size: "Not shown: movement."

## 2. What is read

Aimed at what office workers meet: logos, icons, diagrams, and charts that other programs export.

| Shows | Does not |
|---|---|
| All shapes and paths, `use` and `symbol`, nested drawings, `switch` | Parts of other files, and anything on the web |
| Fills, lines with their ends, corners and dashes, arrowheads | Text along a path is written straight, beside the middle of it |
| Linear and radial gradients, patterns, clips, masks, opacity | Movement: it stands as it begins |
| Shadows, blur and most other filters; blend modes | Filters that make light, noise or bent pictures |
| Styles from attributes, `style`, and `<style>` with names, classes, ids, attributes, `!important`, and one inside another | Other selectors, `@media`, `@import` |
| Text with its fonts where the computer has them, in parts, raised and lowered, turned, in a gradient or pattern, `text-anchor`, `textLength` | The outline of letters; letters turned one by one; vertical writing; Inkscape's flowing text |
| PNG, JPEG, GIF, BMP and SVG pictures inside the file | |
| Words of web pages in a drawing (`foreignObject`), as draw.io writes its labels: their lines, and where they stand in their box | The rest of their layout and look |
| Any encoding that the file names and the computer knows | |

**Words are never lost.** Where the paint of some cannot be laid on them, they get one color, the one that is seen best on white. Of a `switch`, the words for a web page show when those beside them are empty, cut off with "...", or say that the viewer cannot show them.
A color that nobody knows is as if it were not said, so the one around it or black shows.

## 3. A stranger's file

- **Nothing runs and nothing is fetched.** Scripts are not read. A picture is taken from the file itself (`data:`) and from nowhere else, a file on this computer included.
- **A document type is allowed**, and nothing is fetched for it. Older programs write one, so refusing it would refuse many good files. Older Illustrator declares names in it for its styles, so names for plain words are put in, once, 4 MB in all.
  A name for markup, for another name or for a file is not.
- **Limits:** 32 MB, 200,000 elements counted each time one is used, a depth of 200, 1.5 million steps of outline, 10,000 masks, layers and effects, 4,000 tiles of a pattern, 64 million pixels for the pictures in it together. A drawing inside the drawing is counted with it, by its length too. Beyond them a sentence says that the drawing has too much in it.
  Curves get fewer corners as a drawing grows, so that a large map shows before the limit is met.
- **A link in a note does not open an SVG file with the system's program**, which would be a browser, and a browser runs its scripts.

## 4. How it is drawn

`rackmac-svg/` reads a file into plain steps (`drawing.rkt`), in Racket alone: `tree.rkt` the elements, `css.rkt` and `style.rkt` how they look, `values.rkt` numbers and colours, `steps.rkt` paths and shapes, `outline.rkt` lines and the rule
evenodd as outlines to fill, `bounds.rkt` the box round what is drawn, `effects.rkt` filters as steps, `reader.rkt` the rest. `rackmac-shell/svg-paint.rkt` draws the steps with Rally at the size asked for, and keeps what it made for that size.

Rally fills paths by the nonzero rule, cuts to rectangles, and has level text (rally #491). So lines and evenodd are worked out as outlines, which stay sharp. **Clips of other shapes, masks, radial gradients, turned text and turned pictures are worked out
as pixels** in `svg-pixels.rkt`, for the screen's own pixels, again at each size. When Rally has them, that file can go. **Shadows, blur and blend modes** are done to pixels too, in `svg-effects.rkt`: Rally can blur an
element but not a part of a drawing (#1003). What is only seen blurred is made with fewer pixels, which nobody can see.

A drawing with more than 60,000 steps, where a mask, a radial gradient or an effect counts for as many as 20,000 by how large it is, would hold the window up, so it is drawn once in the background, 3,000 pixels wide or high, and shown as a picture. It is soft when zoomed far in. Of very many masks the later ones are rougher, and layers more than 20 deep in one another are drawn as one. Effects are worked out in fewer pixels the more steps they have, and when there have been very many, the shapes that are left are drawn without theirs. A filter that lights all of a thing is left out; one that only adds a shine loses the shine.

## 5. Changing one

For a simple diagram (#749). File > New Drawing makes an empty one. A click chooses a thing, and a second click goes to the thing inside a group. Shift+click adds one or lets it go; a drag beside everything, or with Shift, chooses all that is wholly inside; Select All
chooses everything. The chosen ones have frames, and are moved, colored, copied and taken out together. One alone has places to take hold of; a line or an arrow has its two ends. It is dragged, or moved with the arrow keys: Shift changes its size, Option or Alt goes
a pixel at a time. Tab goes to the next one, Enter or a double click changes words, Delete takes it out.

- **Insert** has rectangles, ovals, diamonds, lines, arrows and words. A shape can have words of its own, which stay in its middle, in as many lines as its width needs.
- **Arrange** connects the chosen shapes, brings them to the front or the back, lines them up, makes the room between them the same, and groups them. **Picture** has the colors, the line's thickness, the words and their size, Duplicate, and Fit Page to Drawing. A right click has the most used of these.
- **A line that connects shapes stays attached**: it ends at their edges and goes along when they are moved. An end that is dragged onto a shape is attached to it, and one that is dragged away is let go. The shape that an end would be attached to is framed meanwhile.
- **What is dragged goes to the edges and the middles** of the others and of the page when it is within 6 pixels of them, and a red line shows to what. Option or Alt stops that. In a drawing with more than 400 others, the first 400 are looked at.
- **Copy, Cut and Paste** work within a drawing and between two, with the same look. Other programs, and a slide or a letter, get a picture, unless it is more than 2,000 things or 200 KB. Up to 3,000 are pasted at once. The text of an SVG file is pasted as a drawing, and other text as words.

1. **The file is changed, not written anew.** `source.rkt` knows where in the bytes each element and value stands, and `edit.rkt` puts a few other bytes there, so the comments, the spacing, and what Rackmac does not know stay as they were written.
   A change is that piece of bytes, and Undo has the piece that was there.
2. **A thing is given another place in the simplest way that holds**: numbers of its own for a plain rectangle, oval or line made larger, and else a `transform` in front of its own.
3. **A color is written where it wins**, also over a style sheet in the file. Such a sheet is left as it is, since others use it.
4. **What cannot be followed is only looked at**: a file in UTF-16, and one where Rackmac's two ways of reading it do not find the same elements. The commands say so. In one with so much in it that it is shown as pixels nothing can be chosen, and new things can be added. A thing that a style sheet has put in its place
   can be chosen, colored and taken out, and not moved; its frame has nothing to take hold of. One that others are made of goes into `defs` when it is taken out.
5. While the file is read again after a change, the old drawing stays with the frame in its new place.

6. **What is attached to what stands in the file**, as `data-rackmac`, `data-from` and `data-to` on the line and the ids of the shapes, and words in a shape are a group of the two. Any other program draws both as they are, since the line has its own path; one that moves the shape leaves the line behind until something is changed here.
7. A group is taken apart only when that changes nothing of its look; one with an opacity, a clip or an effect of its own says so.

In `rackmac-svg`, `things.rkt` finds the things, `changes.rkt` changes them, `arrange.rkt` is for several, `paste.rkt` for what comes from another drawing, and `edit.rkt` is what others use of all this. `rackmac-parts/pictures/hold.rkt` is the pointer and the keys, `snap.rkt` beside it the edges and middles, `rackmac-shell/drawing-file.rkt` what a part is offered, and `rackmac-parts/pictures/drawing.rkt` the commands.

## 6. Windows' own drawings: EMF and WMF

Old presentations and documents are full of them: clip art, logos, equations, and the picture that stands for an embedded chart or table. They open as files too, to look at only. `rackmac-svg/metafile.rkt` reads both into the same steps as an SVG file, by Microsoft's
published descriptions, [MS-WMF] and [MS-EMF]. Such a file is a list of the calls that a program made to draw it. `canvas.rkt` does them: it keeps the pen, the brush, the font, the clip and the measures that hold at each moment. `bitmap.rkt` is for the pictures inside.
`any.rkt` is what others ask, whatever the format.

- **Shown:** lines with their dashes, boxes, ovals, arcs, curves, paths, words with their fonts and turns, bitmaps, also with a mask or with opacity, clips, and an EMF that Windows put inside a WMF, which is then the one that shows.
- **Not, or only nearly:** a hatched brush is a tint, and so is a pattern; a clip that leaves a place out is not followed; words given as numbers of letter shapes are left out; EMF+, the newer form, is read only by the older records that nearly every such file has beside it. PICT, the Mac's old format, is not read.
- **A stranger's file:** 32 MB, 1.5 million steps, 48 million pixels of bitmaps, 300 clips on each other. A record that is damaged draws nothing and those after it still count, and nothing in a file can name another file.
- **Checked** on 87 such files from public documents (2026-12-25), beside LibreOffice's pictures of them, by eye: 82 are read, each in less than 0.2 seconds, and the other five have no proper head and say so.
  Then on the slides that hold them in 14 .pptx and .odp and 23 .ppt files. Nothing was compared with Office itself.

### TIFF

Skia does not decode TIFF, which presentations made on a Mac are full of. `tiff.rkt` reads the first picture of such a file, by Adobe's description of TIFF 6.0, as a drawing that holds one bitmap: strips and tiles; no packing, LZW, Deflate and PackBits;
1, 8 and 16 bits; grey, a table of colours, red, green and blue, and ink; and opacity. What it does not read, it refuses in words: fax and JPEG packing above all. A stranger's file: 25 million pixels.
**Checked** on the 83 TIFF pictures of the sample decks and documents (2026-12-28): 80 are read, the same to the pixel as in Pillow wherever Pillow opens them, and three are packed as fax.

## 7. Left for later

Of #749: moving several when a style sheet has put one of them in its place (nothing moves then, and nobody is told why), dashes, the font of words, turning a thing, and points of a path. And a drawing put into a .docx document or a slide; `.svgz`; the test files of the W3C.

## 8. Where the work stands

Tests: `rackmac-svg/tests/reader-test.rkt` for what is read, hostile files too, `metafile-test.rkt` for EMF and WMF, `tiff-test.rkt` for TIFF, and `rackmac-shell/tests/svg-test.rkt` for the colours at places of what is drawn, and for drawings opened and in a note, without a window on the screen.
`rackmac-svg/tests/edit-test.rkt` and `arrange-test.rkt` are for the changes to a file, and `rackmac-shell/tests/drawing-edit-test.rkt` for the mouse, the keys, the commands, Undo and Save.
All on files made for them. **Nobody has looked at one in the window**, and no .docx or .pptx file that holds a drawing alone was tried.

Measured on Marc's Mac: small files are read in 1 or 2 milliseconds. At a new size, on the window's thread, 4,000 lines take half a second, and the worst that still counts as light, two
large oval gradients or three full masks, half a second too. In the background, 3,000 pixels wide: a map of 15,000 long curves opens in four seconds; 60 oval gradients, 15 full masks, or 400 turned labels take one to two; eight large blurs, or a shadow made with four effects on a whole icon, half of one.

Its first version was run on 4,926 public files, not on the Mac: none was refused, and all were drawn. What differed there from Chrome is what the second version mends.
