# Pictures: how they are shown, and in which steps

_Written by Claude on 2026-12-24, on Rally 0.11. What is decided is in [FORMATS.md](FORMATS.md): a reader first, good and not perfect, then crop, turn and resize. The choices below are Claude's; Marc can overrule any of them.
The last section says what is done and what nobody has tried._

## 1. What it is

A `.png`, `.jpg`, `.gif`, `.bmp`, `.svg`, `.emf`, `.wmf` or `.tif` opens as a document that shows the picture, with its size in pixels and the zoom above it. A PNG or a JPEG can be cropped, turned and resized (section 4). An SVG drawing has [a page of its own](SVG.md), which also tells of Windows' `.emf` and `.wmf` files and of TIFF; those are only looked at.

- **Fit to Window** is how a picture opens: all of it shows, and a small one is not made larger than it is, except a drawing. It stays so while the window changes its size.
- **Zoom In** and **Zoom Out** go by steps, from 5 to 3,200 percent, with the keys that make text larger and smaller elsewhere. A pinch, and the wheel with Command or Control, zoom at the pointer. **Actual Size**
  shows a pixel of the picture as one of the window's units, as browsers do, so on a sharp screen it takes four of the screen's.
- A larger picture is moved by dragging, scrolling and the arrow keys. A double click goes between the whole picture and its actual size at that place.
- **A photo stands as its camera says.** Skia, which decodes it, turns it.

## 2. The choices

1. **The document's value is the file's bytes.** Beside them is what was done to the picture (`rackmac-shell/picture-change.rkt`). Opening looks only at how they begin, so a file with a false name is refused with a sentence.
   The pixels are read in the background and are no part of the document.
2. **Halves of the picture are kept beside it.** Rally draws a picture smaller by looking at a few pixels for each one it draws, so a large photo in a small pane would look rough. The half nearest above the size it shows
   at is drawn. They take a third more memory.
3. **The element is the pictures part's own**, `picture-view` in `rackmac-parts/pictures/view.rkt`. A canvas of Rally's that hears the pointer also takes the right click, and then the document's menu would not open. `rackmac/pictures` reads the file and offers the pane's arithmetic; the part draws it.
   It is the one shared element that #746 asks for; notes, .docx files and slides can use it.
4. **What can be seen through is on white**, as on paper, in a dark window too.
5. **File names are compared without regard to large and small letters**, for every kind of document. Before, `IMG_1.JPG` or `Budget.XLSX` opened as text.

6. **A picture in a note** is an element of its own, `rackmac-shell/text-picture.rkt`, which stands in the text. It has no zoom. It finds its file from the note's folder by the rules for links, once it is in view, reads it on a thread
   and keeps it no finer than it can show. The last twelve are kept.

## 3. Limits for hostile files

A picture may have 64 million pixels, looked at in the file's header before room is made for any; each takes four bytes while it shows. Above that a sentence gives its size. A damaged file gets a sentence too.

**Pictures are decoded in another program** (2026-12-31, #988; Marc's choice, [DECISIONS.md](DECISIONS.md) entry 48). The decoder is Skia's, a large library in C++, and a picture made to harm could take over the program it runs in. So that is
a program of its own, Rally's `rally/pictures`, which the system's sandbox keeps from the person's files and from the network. It gets the file's bytes and gives back a size and pixels, which are checked. One
that crashes, or needs more than 30 seconds for a picture or more than 2 GB of memory, is ended, and that picture is one that cannot be shown; it is not tried in Rackmac instead.

- `rackmac-elements/picture-reading.rkt` is the one place that decodes, for documents, notes, slides, drawings and the parts' `read-picture`. `rackmac-shell/pictures-apart.rkt` says which program it is.
  Pictures that are pasted and dropped go there too, through Rally.
- A picture's size is read from the start of its file in Racket (`rackmac-shell/picture-head.rkt`), so no command waits for the other program.
- The program starts with the first picture, which shows about a third of a second later for it, and ends half a minute after the last. It takes about 110 MB meanwhile, and 200 after a photo of 12 million pixels.
- **Where the system has no sandbox** (some Linux systems, [PDF.md](PDF.md)) pictures are decoded in Rackmac itself as before, and a message says so once in each run.
- **What it does not cover.** One program decodes many pictures, so one that takes it over can spoil those after it. SVG, EMF, WMF and TIFF are read by Rackmac in Racket, where a fault is an error and no way in.
  On macOS the system turns a pasted TIFF into a PNG inside Rackmac first.

**Measured** on Marc's Mac with a made-up picture of 6,000 by 4,000 pixels: a turn shows after about a second. Saving it takes 1.1 seconds as a JPEG and 4.3 as a PNG, and the window waits for that.
The copy of the unsaved work, five seconds after a change, takes as long, and the window stands still for the part of it that is Skia's, three seconds or more for that PNG. A Save after the copy takes its bytes and is quick; one during
it does the work again. A turn holds the picture in memory several times over, so one near the limit takes more than a gigabyte for a moment.

A file that is cut off after its header opens with what there is of it, and nobody is told: Skia does not say.

## 4. Changing a picture

The Picture menu has **Crop**, **Turn Left**, **Turn Right** and **Resize…**. Crop puts a frame on the picture; its sides, its corners or all of it are dragged. The arrow keys move it, and with Shift
they move its right and lower side. Enter keeps what is inside, and Escape leaves the picture as it is. Resize asks for the width, and the height follows. Undo takes back each of them.

1. **A document keeps one change, and no pixels:** what is left of the file's picture, how many quarter turns, and which size then. Each picture that shows, and the one that is saved, is made
   from the file's pixels with it. So ten changes cost no more quality than one, and Undo back to the start saves the very bytes that were opened.
2. **The file is written only by Save**, in the format it has inside, whatever its name says. What the file was before Rackmac first wrote it is kept for good among its earlier versions (`keep-original!` in `rackmac-shell/versions.rkt`; PRODUCT.md, "earlier versions").
3. **GIF and BMP can only be looked at**, since Rally 0.11 writes neither. The menu's commands are dim there. In an SVG drawing the things in it are changed instead ([SVG.md](SVG.md), section 5).
4. **What a changed file loses.** A JPEG is compressed again, at Skia's quality 90, a turn too. A photo keeps its date, camera and place (`rackmac-shell/photo-facts.rkt`), but not the small picture in the file nor the camera's own notes, which can show what was cut away. Titles and keywords that other programs wrote (XMP, IPTC) and the movement of a moving PNG are left out. A PNG is written with 8 bits for each colour, also one that had 16 or a palette.
   What it says of its colours stays (`rackmac-shell/picture-colors.rkt`), or a phone's photo would come out paler.

## 5. Left for later

Next and previous in the folder, which needs a grant for the folder; copying the picture; moving pictures in a GIF, of which the first shows; WebP, HEIC and TIFF.

## 6. Where the work stands

The reader is in `develop` since 2026-12-24. Its tests pass since the same day, on made-up files and without a window on the screen: `rackmac-shell/tests/picture-place-test.rkt` for the arithmetic, and
`rackmac-shell/tests/shown-files-test.rkt`, which opens pictures through the app, zooms them, and looks at what is drawn, a JPEG that its camera turned among them. **Nobody has looked at a picture in the window.** Pinching, scrolling, dragging,
GIF and BMP files and very large pictures have no test.

Crop, turn and resize came the same day, with `rackmac-shell/tests/picture-change-test.rkt` for the arithmetic, the pixels and the files, and `rackmac-shell/tests/picture-edit-test.rkt`, which changes pictures through the
app, takes that back and saves. **Nobody has cropped a picture by hand in the window.**

Where it is: `rackmac-shell/pictures.rkt` is the library `rackmac/pictures`, which reads, draws and writes, with `rackmac-shell/picture-made.rkt` for what a change makes of a picture. `rackmac-parts/pictures/` is the part: `place.rkt` and `crop.rkt`
have the arithmetic of the pane and the frame, `change.rkt` turning, cropping and resizing, `view.rkt` the element, and `hold.rkt` with `chosen-things.rkt` what is chosen in a drawing.
