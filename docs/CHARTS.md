# Charts stored in files

_Written by Claude on 2026-12-24 (#991). Showing the charts that .xlsx files, slides and .docx documents have, and making new ones in a .xlsx file (#750). The choices are Claude's; Marc can overrule any of them._

## 1. How it is made

A chart is a part of its own in the file, in the same format in Excel, PowerPoint and Word. So there is one reader and one painter:

- `rackmac-sheets/chart.rkt` makes a `chart` of the part, or a sentence that says why it is not shown. `chart-in-frame` takes the `graphicData` of a frame, on a sheet or on a slide.
- `rackmac-shell/chart-paint.rkt` has `paint-chart!`, which draws one in a box, on a window or in a picture. It needs no element and no theme. Parts have it in `rackmac/drawings`.
- `rackmac-sheets/chart-scale.rkt` is the arithmetic of axes and of values on top of each other.
- The colours are those of `rackmac-docx/drawing-colors.rkt`, which was `rackmac-pptx/colors.rkt` before.

The numbers are those that the program kept in the chart. No formula is worked out, and the workbook inside a slide's chart is not opened. A chart without kept numbers, as some programs write, takes them from the cells of the same
.xlsx file.

**On a sheet, the charts stand at the right of the table**, from the top one down, each under the name of the cell that it begins in, and a button hides them. In Excel they lie over the cells; Rally's grid has no place for an element that scrolls
with its cells. A sheet that is only a chart shows it as large as the pane.

**In a .docx document a chart stands in its line, as a picture does**, on white and at the size that the document gives it, and it cannot be changed. One that is not drawn says why there. The text's `word-object` has the bytes of the chart, of the
document's theme and of the chart's own colours; `chart-shown` of `rackmac-shell/docx.rkt` draws them, with `chart-of-bytes`. A Save leaves the chart and its workbook as they were, and a chart that is deleted goes from the file with them. Tried on
documents made for the tests and on two that Word wrote. Charts in .odt and .pages documents only have a name.

## 2. What is shown

| Shown | Not shown, or shown otherwise |
|---|---|
| Columns and bars, lines, areas, pies and rings, scattered points; side by side, on top of each other, and as parts of 100% | Radar, bubble, stock and surface charts, a pie with a second one, and the kinds that came with Office 2016: a sentence names the kind |
| Lines over columns, with a second axis at the right | A chart that has one kind which is not shown is not shown at all, nor one that mixes pies or scattered points with other kinds |
| Title, legend, names of axes, lines across, limits, steps, logarithmic and reversed axes | Small marks at the steps of an axis |
| Words along the lower axis side by side, on up to five lines, or turned: as far as the file asks for, and where it leaves that open and they have no room, slanted by 45 degrees or upright | The words of any other axis stand level, whatever the file asks for |
| The places of the plot, the legend and the title, and the size, colour and bold letters of each one's words, where the file says them | Places given as a move from the usual one; the font; words of several looks in one title have that of the first |
| The colours of a chart's style, and those that it brought from another document | Drawings that somebody put into the chart itself, such as an arrow |
| The series' colours, or the theme's; values, parts, names at the points | 3-D charts are flat. A gradient is one colour. Markers other than squares, diamonds and triangles are dots |
| Slices that stand apart; a pie's labels where the file puts them or beside their slices, inside the chart, with a line from the slice where they stand away from it; the frame of the chart | Labels that the file moves from their usual place; a label of one point with a look or words of its own |
| Missing values as a gap, as zero, or with a line over them | Trend lines, error bars, a table of the data; dates along an axis stand at even distances |

## 3. Making one

The **Chart** menu of a .xlsx file has Insert Column, Bar, Line and Pie Chart. With one cell chosen the chart is of the table round it, without a last row of sums; with more cells, of those. The columns of numbers are the series, the headings
their names, and the first other column, or a first column of years, the words along the axis. A pie has one column: the chosen one, or the first. The chart comes at the right of the cells, below the charts that are there, and is saved as a real Excel chart.
The button above a chart at the right deletes it, and its parts leave the file. Both are one Undo step.

- `charted` in `rackmac-sheets/actions.rkt` decides what a chart takes; `new-chart.rkt` writes its parts; `workbook.rkt` puts them into the file.
- Every series and every slice of a pie says its colour. A workbook without a theme otherwise shows no bars in LibreOffice.
- The numbers that a chart keeps are brought up to date when the file is saved, in every chart of the file, for programs that do not read the cells.
- Not there: a title of one's own, another kind or other cells for a chart that exists, moving it or changing its size, and charts in notes, which #750 stays open for.

## 4. Limits

A chart has up to 50,000 points and 256 series, a sheet 200 charts. What a file says of the number of points is not believed. A damaged chart gives a sentence, and the rest of the sheet stays.

## 5. Where the work stands

In `develop` since 2026-12-24 for .xlsx files. The tests are `rackmac-sheets/tests/chart-test.rkt` and `rackmac-shell/tests/shown-files-test.rkt`, which opens a workbook with charts in the app and looks for colours at places in drawn ones.
They pass. Charts on slides are drawn too, by the same two functions. On 2026-12-25 the ten charts of two decks that PowerPoint wrote (bars, lines, and a mix, from the test files of Apache POI) were drawn and compared with LibreOffice's pictures
of the same slides: marks, numbers, colours and places agree. So do the steps of the axes, of which there are ten at most. The outlines of bars, the places, the looks of words, the styles and the turned words were made for that. The charts of two documents that Word wrote and of five workbooks, from the same test files, were compared in the same way: bars, lines, areas, pies and scattered points. Where LibreOffice puts a pie's labels out of the chart, or hides one area behind another, the file was followed. What Word, PowerPoint and Excel themselves show was not seen. Radar and stock charts are left for later, as few files have them (#991).

## In a note

A block of code named `chart` in a Markdown note is drawn from the pipe table above it (`rackmac-shell/note-blocks.rkt` reads it, `rackmac-parts/markdown/chart.rkt` shows it), with the same painter. Its lines are `kind:`, `title:`, `stacked:` and `columns:`. It is worked out with the
note's look, so it follows every edit of the table. A CSV file or a sheet as its source, and charts in what a note is exported to, are not made yet (#750).
