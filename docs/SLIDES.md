# Slides: .pptx files and Markdown decks

_Written by Claude on 2026-12-24, on Rally 0.11. What is decided is in [FORMATS.md](FORMATS.md): a reader first, very good and not perfect. The choices below are Claude's; Marc can overrule any of them.
The last section says what is done and what nobody has tried._

## 1. What it is

A `.pptx`, `.ppsx` or `.potx` file, or one of these with macros, opens as slides: small ones down the left, the chosen one as large as fits, and its notes below it. Its words and how they look, its pictures, its notes and the order of its slides can be changed, and what is on a slide can be moved. No macro in it runs.

- The arrow keys, Page Up and Page Down, Space, Home and End, the wheel, the two buttons and a click on a small slide go through them.
- **Find** goes to the next slide that has the words, on it or in its notes, and marks them on the slide. **Copy** takes the text of the slide when nothing is chosen on it.
- **Start Slide Show** (⇧⌘Return) shows the slides full screen from the first, and **Start Slide Show from This Slide** (⌘Return, and the button Slide Show) from the one that shows. The keys are PowerPoint's on a Mac.
  A click and the keys above go on, hidden slides are left out, and after the last one the screen is black. Escape leaves, and the document is then at the slide the show came to.
- **With a second display** the slides are on that one, and the main one has the speaker's window: the slide, the next one, the notes and the time since the start, with buttons to go on, to swap the displays and to end.
- **A click on words opens them where they stand on the slide**, to type in; Escape or a click elsewhere is the end of it. The notes are typed below the slide. An empty title or text can be filled in the same way, and so can a table's cell; Tab goes on to the next cell.
- **The menu Slide** duplicates the slide that shows (⇧⌘D), deletes it, and moves it up or down. A small slide can be dragged to another place, and Delete takes it out. Undo takes back each of these, and typing in steps, one for each pause.
- **New Slide** (⌥⌘N, and the button below the slide) adds one after the slide that shows, from the layout that PowerPoint would take; the menu has one that asks for the layout.
- **A click on a shape's edge, a picture or a table chooses it**, and Escape does so from its words. Then it can be dragged, made larger or smaller at its eight grips, and moved with the arrow keys (6 points, with ⌥ one, with ⇧ its size). Tab goes to the next one.
- **The menu Insert** puts a text box, a picture, a simple shape, a line or a table in the middle of the slide. A text box opens to type in at once, and goes again when nothing was typed.
- **Delete** takes what is chosen off the slide. The menu Slide, and a right click, bring it to the front (⇧⌘]) or send it to the back (⇧⌘[), or one step either way (with ⌥ too).
- **Copy, Cut and Paste** put what is chosen on another slide, also of another presentation. It comes where it was, or a little beside something that is there already. Words from another program come in a new text box, and a picture as a picture.
- **The menu Table**, and a right click on a cell, insert a row or a column beside the cell's, and delete the cell's own.
- **Replace Picture** puts another picture in the place of the chosen one, as large as fits there.
- **The menu Format** is about the letters that are selected, the word at the caret, or all words of a chosen shape: Bold, Italic, Underline (⌘B, ⌘I, ⌘U), larger and smaller (⇧⌘. and ⇧⌘,), a size, a color, a link (⌘K), left, center and right,
  bullets and numbers (⇧⌘8, ⇧⌘7), and a list's level (⌘] and ⌘[). The toolbar has Bold, Italic and Bulleted List.
  Fill Color, Line Color and Line Width are about the chosen shape, line, picture or cell.
- **A line above the slide says what it does not show**, such as a film, and that a slide is hidden.

OpenDocument presentations (.odp) are shown and changed in the same way, with fewer commands ([OPEN-DOCUMENT.md](OPEN-DOCUMENT.md), section 6). .ppt files, from before 2007, and Keynote files are shown in the same way, to read only ([OLD-OFFICE.md](OLD-OFFICE.md), [IWORK.md](IWORK.md)).
**Export as PDF** and **Print** make a page of each slide.

## 2. The choices

1. **The reader works everything out.** `rackmac-pptx` gives each shape its place, colours, line, fonts and spacing, from the slide, its layout, its master and the theme. Whoever draws needs none of those. The result is a deck of
   `rackmac-slides`, the model that Markdown's slides have too, whose text is flowing text as in a .docx file.
2. **Opening looks at the list of slides only.** The rest is read in the background on another processor.
3. **A slide is laid out in its own points at every size**, and drawn as a picture as large as it shows. So lines end at the same words in the small slides and the large one.
4. **Fonts that are missing have stand-ins of the same widths** where there are any, which come with Rackmac, such as Carlito for Calibri ([FORMATS.md](FORMATS.md)). Text that PowerPoint made fit its shape is made a little smaller where it no longer does.
5. **One package reader for Office's files**, `rackmac-docx/office-file.rkt`, is shared with Excel's reader, with its limits.
6. **The shell opens a slide show's windows**, since a part opens none: `open-full-screen!` of `rackmac/slides`, which takes an element of the part's for each display. A part can so fill the screen. Escape always leaves, and the windows close when the part ends. What is in them, and how a show goes on, is the part's (`rackmac-parts/slides/talk.rkt`).
7. **A show goes on when its tab is left** or the file is read again, with the slides it began with. It ends when one of its two windows is closed.
8. **Charts are read and drawn by the spreadsheets' code** ([CHARTS.md](CHARTS.md)); a frame of the slide holds the chart.
9. **A changed file is the file as it was read, with other parts laid over it** (`rackmac-pptx/file.rkt`). Every part that no change touched is written as it was, Undo puts the parts of before back, and a file without changes is written byte for byte.
10. **Typing changes one stretch of letters.** The pieces and paragraphs outside it stay as the file has them, and new letters look like those they replace or follow. What PowerPoint fills in itself, such as a date, can only be taken out whole.
11. **A deleted slide leaves nothing of itself**: its notes, its charts and their workbooks go too, where no other slide has them, and so do the links to it, and the titles that PowerPoint keeps in the file's summary.
    The same goes for a picture that is replaced, with what was said of it, and for the address of a link whose words are taken out. The small picture of the first slide goes with every change, since it shows what was there before. The names of people who commented stay in the file's list of them.
12. **A copy has notes, comments and charts of its own**, and shares pictures and the layout. The copied comments and their answers get numbers or ids of their own, as PowerPoint needs.
    A file with a digital signature opens to be read, and the bar above it says that saving a change takes the signature out. After Edit Anyway a changed file is written without it (`rackmac-docx/signature.rkt`); without changes the file keeps it. Workbooks do the same. A presentation that its author marked as final, or gave a password for changing it, is changed like any other, and the bar says so (WORD-PROCESSOR.md, Restrictions).
13. **The pane stays while the file is read again** after a change, so that the keyboard stays where the person types.
14. **What a person makes bold or larger is written on those letters**, and the layout and the master stay as they are. The box that words are typed in shows bold, italic, underlined and sizes; a color is seen on the slide.
15. **A line that joins two shapes stays where it is** when one of them moves. PowerPoint would move it along.
16. **A line keeps the look of its paragraph** when the lines around it change, and a new line looks like the one above it: lines are compared as a whole first, and then the letters in those that differ.
17. **What stands on a slide is known by its id** when a command is about it, since its place changes when something comes, goes or is put on top. Animations of what is deleted go with it.
18. **A text box grows and shrinks with its words** when they are changed, if the file says that it does (`rackmac-parts/slides/growing.rkt`). The side that its words are lined up at stays. The height is that of the words in Rackmac's fonts, so PowerPoint may make it a little different when they are changed there.
19. **A copy stands by itself.** It has ids of its own, and a title or a text of the layout becomes an ordinary text box that says itself where it is and how its words look, since the other slide may have another layout. Theme colors
    become those of the presentation it comes to. A picture is in the file once however many slides show it; a chart gets numbers of its own. Diagrams and objects of other programs are refused, in words, and Cut leaves them where they are.
20. **Every row of a table has a cell for every column**, also where cells are merged. A row or column put into a merged cell makes that one larger, and one deleted from it smaller; when its first row goes, its words move to the next. A new column
    that would not fit on the slide makes the others narrower.

| Shown | Not shown yet, or not as it is |
|---|---|
| Backgrounds, layouts and masters, themes | Animations, transitions, sound and video |
| Text with its lists, levels, spacing, tabs, raised and lowered letters, links, also to other slides, in columns, turned as its shape is, and on its side in a table's cell | A link in a Keynote file to one certain slide: what Keynote writes for it is not known |
| About 120 of PowerPoint's shapes, and shapes a file draws itself | The other shapes are boxes; shadows, glows and 3-D |
| Fills with colours, gradients, pictures, stretched or repeated, and the slide's own background, lines, dashes, arrows | A gradient goes in one of eight directions |
| Pictures, cropped, turned, faded, in two colours or cut by an outline (PNG, JPEG, GIF, BMP, TIFF, SVG, EMF, WMF) | JPEG XR pictures: a box with their words |
| Tables with their styles; charts, as [CHARTS.md](CHARTS.md) says | The words in a SmartArt cannot be changed |
| SmartArt, as PowerPoint drew it last | SmartArt without that drawing: a list of its words |

## 3. Limits for hostile files

Parts are unpacked only when they are needed, each up to a limit, whatever the file says of its size. There are limits on slides (3,000), shapes, table cells and the bytes of pictures. A slide that is damaged, or goes past a limit, is empty
or as far as it goes, with a sentence; the others show. A shape that cannot be drawn is left out. A link is followed only by the person's click or command, as [links in notes](PRODUCT.md) are: a click with Command or Control on a slide that can be changed, Open Link in its menu, and a plain click in a slide show or a file that is only read. A link to another slide goes there. An address that differs from the words that show is asked about first. Pictures are decoded when their slide first shows, one at a time, and the large ones take at most 48 million pixels together.

## 4. Left for later

Making pictures of slides, zooming in on a slide, choosing text on a slide with the pointer, merging cells, and hiding a slide. After each change the whole file is read again in the background, which a large one may show.
During a show the pointer stays in sight and the computer may turn its display off, since Rally can prevent neither.

## 5. Where the work stands

The reader is in `develop` since 2026-12-24. Its tests pass since the same day, on made-up files and without a window on the screen: `rackmac-pptx/tests/pptx-test.rkt` for what is read, with files that mean harm,
`rackmac-slides/tests/outline-test.rkt` for lines, and `rackmac-shell/tests/slides-test.rkt`, which looks at what is drawn, opens a file through the app and runs a slide show,
and `rackmac-shell/tests/slide-steps-test.rkt` for the way through a show and the choice of displays. **Eight files that PowerPoint wrote** (Apache POI's test files) were each changed in some 100 to
900 ways, one at a time, by the functions that the commands call, and every saved file compared with its original by a program that shares nothing with this library (2026-12-25). The slides of 88 such files, 379 of them, were drawn and looked at beside LibreOffice's pictures of them (2026-12-25); most of what still differs is EMF and WMF pictures, shadows and rare shapes. **Nobody has looked
at slides in the window.** **A slide show has been tried on no real display:** not full screen as macOS does it, nor two displays, nor swapping them, nor the system's own way out of full screen. The tests have one display that is made up. Copy from the menu, the wheel, right-to-left text, and large files have no test.

Changing files has tests too: `rackmac-pptx/tests/edit-test.rkt` changes made-up files and looks whether the package of each still holds together and whether anything deleted can still be read in it, `objects-test.rkt`, `things-test.rkt`, `table-edit-test.rkt`, `paint-test.rkt`, `paste-test.rkt` and `look-test.rkt` do so for frames, pictures, cells, what is added and deleted, and how words look, and `slides-test.rkt` types, formats, drags, copies, deletes, undoes and saves in a window that is not on the screen. LibreOffice 24.2 opened eight changed files and showed them as they should be. **No changed file has been opened in PowerPoint**, and nobody has typed on a slide in the real window.

Where it is: `rackmac-pptx/` reads and changes files (`edit.rkt`, `objects.rkt`, `things.rkt`, `table-edit.rkt`, `paint.rkt`, `paste.rkt`, `look.rkt`) and has no window; `rackmac-shell/slides.rkt` is the library `rackmac/slides`, with `slide-reading.rkt`, `slide-paint.rkt`, `slide-text.rkt`, `slide-pictures.rkt`, `box-grips.rkt`, `photo.rkt` and `full-screen.rkt` beside it: they read, draw and open windows, and know nothing of the part. `rackmac-parts/slides/` is the part: the kind and the commands (`main.rkt`), the pane (`show.rkt`), a slide (`view.rkt`), the box for its words (`edit.rkt`), what is on a slide and what is chosen (`shown.rkt`), changes (`change.rkt`, `growing.rkt`) and the slide show (`talk.rkt`, `steps.rkt`).

## 6. Slides from Markdown

A note that says so in the fields at its top is a deck, and its slides show beside its text. `slides: true` or pandoc's `slide-level` makes one in pandoc's way, `marp: true` in Marp's ([Marc's choice](FORMATS.md), 2026-12-21). A `---` alone never does. **Make Slides of This Note** in the View menu writes the line. The conventions are in the manual of `rackmac-mdslides`.

- **Beside the text**: the slide that the caret is in, drawn again as a person types. Show Slides Beside, in the View menu, hides and shows them. The note stays a note, with its keys and its commands.
- **In place of the text**: Hide Text shows the slides alone, with small ones to drag into order at the left and the notes below. Show Text brings the text back.
- **The slide show** is the one of section 1, with the notes for the speaker, and with what comes step by step (`. . .`, and lists that build).
- **Export Slides as PowerPoint** writes a .pptx file with a master, layouts, a theme, pictures, tables and notes. **Export Slides as PDF** and **Print Slides** make a page of each slide.
- All of these are made from the same .pptx file, in memory (`rackmac-mdslides/pptx.rkt`), so they look alike. What does not fit on a slide is made smaller.

**What does not come along:** what comes step by step in a show is all there at once in the exported .pptx file. Of several backgrounds of Marp only the first shows. Marp's `style` and `math` and filters on pictures do nothing. Charts and diagrams show as their code. Slidev's slides (#744) are not read.

`rackmac-shell/markdown-slides.rkt` makes the slides of a note, `rackmac-parts/slides/note-slides.rkt` says what a note with slides has, `note-design.rkt` has the pane and `note-changes.rkt` the commands that change slides, and `rackmac-shell/slides-paper.rkt` the pages for a PDF. The tests are those of `rackmac-mdslides/tests/`, `rackmac-shell/tests/note-slides-test.rkt` and `note-design-test.rkt`. **No exported file has been opened in PowerPoint or Keynote.**

### Changing a slide

A person changes a slide of a note where it shows, as one of a .pptx file: click words and type, click a picture and drag it. The note is still all there is. **The slide is a second view of the text**, so each letter typed on it is in the note at once, what is chosen on it is chosen in the note, and there is one Undo. That is why Bold, lists, links and the rows of a table need no commands of their own: they are the note's.

1. **What is changed is changed in the text, and nothing else is.** A change is an edit of the letters it is about. Then the note is read again: the change is only taken when the slide says what it should and every other slide is as it was. Otherwise it is refused in words (`rackmac-mdslides/words.rkt`, `change.rkt`). Signs that would be marks are written with a backslash.
2. **A note has no places on a slide**, so there is a small choice. What Markdown has no words for is said as Marp says it, so that Marp shows it too, and other programs leave it alone:

| What a person does | What the note says |
|---|---|
| Layout: Title Slide | `<!-- _class: lead -->` on that slide |
| Layout: Two Columns | pandoc's `:::: columns` and `::: column`. Marp has none, so it is not offered there |
| A picture on the left or right half, or behind the words | `![bg left …]`, `![bg right …]`, `![bg …]` |
| A picture another size | `![w:300 …]`, in pixels |
| Background Color, Light on Dark | `<!-- _backgroundColor: … -->`, `<!-- _class: invert -->` |
| Look of All Slides, Slide Numbers, Footer | `theme`, `paginate` and `footer` at the top of the note |
| Notes | `::: notes`, or a comment in Marp's way |

3. **Daily things are buttons, monthly ones are in the Slide menu**, which is there only while a note's slides show.
4. **What a shape is made of** is recorded as the slides are made (`made-pptx-sources`), by the blocks of the slide, and `places.rkt` finds the letters of a block in the note.

**What it does not do:** put anything at a place of its own, text boxes, shapes, fonts and colors of words, since Markdown has no words for them. The items have no bullets while they are typed in. A picture that stands among words stays there. The title slide that the top of the note makes can be typed in, and neither moved nor laid out. Pictures are not dropped or pasted on the slide; they are in the text.

