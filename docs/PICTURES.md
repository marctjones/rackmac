# Pictures: how they are shown, and in which steps

_Written by Claude on 2026-12-24, on Rally 0.11. What is decided is in [FORMATS.md](FORMATS.md): a reader first, good and not perfect. The choices below are Claude's; Marc can overrule any of them.
The last section says what is done and what nobody has tried._

## 1. What it is

A `.png`, `.jpg`, `.gif` or `.bmp` opens as a document that shows the picture, with its size in pixels and the zoom above it. It is read only: a file is never written.

- **Fit to Window** is how a picture opens: all of it shows, and a small one is not made larger than it is. It stays so while the window changes its size.
- **Zoom In** and **Zoom Out** go by steps, from 5 to 3,200 percent, with the keys that make text larger and smaller elsewhere. A pinch, and the wheel with Command or Control, zoom at the pointer. **Actual Size**
  shows a pixel of the picture as one of the window's units, as browsers do, so on a sharp screen it takes four of the screen's.
- A larger picture is moved by dragging, scrolling and the arrow keys. A double click goes between the whole picture and its actual size at that place.
- **A photo stands as its camera says.** Skia, which decodes it, turns it.

## 2. The choices

1. **The document's value is the file's bytes.** Opening looks only at how they begin, so a file with a false name is refused with a sentence. The pixels are read in the background and are no part of the document.
2. **Halves of the picture are kept beside it.** Rally draws a picture smaller by looking at a few pixels for each one it draws, so a large photo in a small pane would look rough. The half nearest above the size it shows
   at is drawn. They take a third more memory.
3. **The element is Rackmac's own**, `picture-view` in `rackmac-shell/pictures.rkt`, offered to parts as `rackmac/pictures`. A canvas of Rally's that hears the pointer also takes the right click, and then the document's menu would not open.
   It is the one shared element that #746 asks for; notes, Word files and slides can use it.
4. **What can be seen through is on white**, as on paper, in a dark window too.
5. **File names are compared without regard to large and small letters**, for every kind of document. Before, `IMG_1.JPG` or `Budget.XLSX` opened as text.

## 3. Limits for hostile files

A picture may have 64 million pixels, looked at in the file's header before room is made for any; each takes four bytes while it shows. Above that a sentence gives its size. A damaged file gets a sentence too. The decoding is Skia's, inside
Rackmac's own process: a fault in it is a fault in Rackmac, until Rally moves it to a process of its own (rally #445).

**Known, and not measured:** Rally reads a picture in one call that nothing else can run beside, so while a very large photo is read the window stands still, though the work is on another thread.

## 4. Left for later

SVG, which Rally does not read (#748); next and previous in the folder, which needs a grant for the folder; copying the picture; moving pictures in a GIF, of which the first shows; WebP, HEIC and TIFF; crop, turn and resize (#747).

## 5. Where the work stands

The reader is in `develop` since 2026-12-24. Its tests pass since the same day, on made-up files and without a window on the screen: `rackmac-shell/tests/picture-place-test.rkt` for the arithmetic, and
`rackmac-shell/tests/shown-files-test.rkt`, which opens pictures through the app, zooms them, and looks at what is drawn, a JPEG that its camera turned among them. **Nobody has looked at a picture in the window.** Pinching, scrolling, dragging,
GIF and BMP files and very large pictures have no test.

Where it is: `rackmac-shell/pictures.rkt` reads and has the element, `rackmac-shell/picture-place.rkt` the arithmetic, `rackmac-parts/pictures/` is the part.
