# Using less: a plan for Rackmac's start, memory and speed

_2026-12-29. Marc asked for "a optimization plan to reduce the resource requirements" that keeps "the functionality and programmability". Figures are for one kind of
cloud machine (Linux, 4 processors) and are to be compared with each other, not held against a limit. "Measured" and "estimate" say which is which._

## 1. What has to stay

- Any part can be replaced, copied, changed and turned off while Rackmac runs.
- An extension has only the access that the person gave it, a limit on its memory, a deadline for each call, and Stop.
- An extension can use the libraries that it can use today, under the same names.
- No format or feature goes.

## 2. Where it goes today

### Start and memory

From source, without a screen, on Rally 0.54. Memory is Racket's heap after a full collection. The process takes more: a good part of a hundred megabytes for room between what is in use, the drawing library and fonts.

| Whose | Start | Memory | What it is |
|---|---|---|---|
| Racket | 0.1 s | 53 MB | the language, its compiler and macro expander |
| Rally | 0.7 s | 80 MB | the window toolkit |
| Rackmac's ordinary code | 0.8 s | about 100 MB | the window, menus, notes, and the names of all formats |
| The 29 built-in parts: their features | 0.3 s | about 14 MB | the word processor, sheets, slides and so on |
| Being programmable | 0.1 to 0.2 s | about 17 MB | the kernel: registry, loader, compartments, Stop |
| **Together** | **about 1.9 s** | **about 255 MB** | |

This morning the same start took about 3.4 s and 322 MB, and **being programmable was then the largest single cost of Rackmac's own: about 0.9 s and 75 MB.** Each built-in part had a namespace of its own,
into which some 700 modules were put. Racket then also unpacks the macros of all of them, which only compiling needs. Now the built-in parts share the program's namespace, and only an extension of the person's
has its own. The first extension that uses Rackmac's libraries costs 0.23 s and 31 MB, and each further one 0.04 s and 0.7 MB (measured, compiled before).

Of the 44 MB of compiled files that a start reads, 27 MB are the program itself, 11 MB are macros and their data, and 5 MB say what each module exports. The macros are kept packed and hardly cost time now.

### Working in a document

From [the comparison with LibreOffice](../studies/redesign/results/cloud-libreoffice-2026-12-29.txt), before Rally 0.54:

| | Rackmac | LibreOffice | Whose, as far as is known |
|---|---|---|---|
| A letter, 390 KB of plain text | 35 ms | 6 ms | Rally's: its own notepad takes 31, half of it waiting (rally #677, in 0.54) |
| A letter, 141-page Word file | 41 ms | 5 ms | Rally's, and some 5 ms of Rackmac's; the processor works 60 ms for a key, and most of that is Rackmac's crash-recovery copy, which writes the whole file again when the person pauses |
| Saving that file | 1.3 s | 0.3 s | Rackmac's own (99%). Half was packing parts again that nobody had changed, such as photographs. The rest is reading the file again and comparing its text with the one on the screen |
| Saving 20,000 rows | 1.5 s | 0.8 s | Rackmac's own: three quarters is packing the 10 MB of the changed sheet, which has to be done |
| Scrolling a sheet by one turn | 46 ms | 23 ms | four fifths Rally's; the rest is Rackmac's look of the cells. In a Word document or a note it is all Rally's |
| Memory after working in a deck | 1.2 GB | 0.5 GB | mostly pictures held twice (rally #675, in 0.54) |

### A letter, looked at closely

[Measured on 30 December](../studies/redesign/results/cloud-typing-2026-12-30.txt) in a real window on Linux, median of 60 letters, one machine:

| | 390 KB of plain text | 141-page Word file | Whose |
|---|---|---|---|
| The letter goes into the text | 6 ms | 16 ms | about 4 and 6 Rackmac's, the rest Rally's |
| The frame is worked out | 3 ms | 3 ms | Rally's |
| It is painted and handed over | 2 ms | 2 ms | Rally's |
| Until it is on the screen | 12 ms | 11 ms | Rally's, by way of GTK, which draws the whole window again |
| Together, with 1 ms before Rally has the key | 25 ms | 33 ms | |

In 4 of 6 runs one letter took 356 to 531 ms: nearly always Racket was collecting all memory then.
With a screen reader each letter takes 9 to 14 ms more, since the window is described to it.

What can be improved, in order of gain:

| | Gain for a letter | How sure | Whose |
|---|---|---|---|
| **Nearly done** in Rally 0.65 to 0.72. The full collection waits until the person pauses. It still meets somebody who types from the moment a long Word file opens, without a pause, once after some 30 s, on Rally 0.80 too (rally #745) | the letter of 0.3 to 0.6 s, on GitHub's Mac up to 1 s | [measured](../studies/redesign/results/cloud-typing-freezes-2026-12-30.txt) | Rally's; the garbage is in part Rackmac's copy of unsaved work |
| The first letters right after a long Word file opens (#1085): its photos are read on a processor of their own, the spelling check of the whole file rests while somebody types, for up to a second, and the look finds its paragraphs by looking through the text once | the first ten letters together 566 to 429 ms by the photos, then 725 to 470 by the spelling; the look 37 to 24 ms, also after each pause | measured on GitHub's Mac, fifteen openings each way; the look here | Done. Open: the first letter still takes 0.2 s there. What only put the work in another order gave nothing: the menus waiting for several results, all background work on ordinary threads taking one turn, the pictures waiting while somebody types |
| **Done** in Rally 0.65. GTK gets only the strips that changed | about 6 ms | measured by the Rally project, in a trial | Rally's |
| **Done** in Rally 0.68. The numbers of lists are not worked out for the whole text again | 4 ms in a Word file with 155 items | measured | Rally's |
| The page is not laid out twice, for the caret and for the frame | 1 to 2 ms on pages | estimate; the Rally project expects little | Rally's |
| **Done.** The crash-recovery copy and saving work on another processor core, and keep what they read | the slowest letters of a long Word file, 130 to 70 ms | measured | Rackmac's |
| **Done.** The copy of unsaved work makes less garbage | a sixth of the copy's | measured | Rackmac's |
| **Done.** The look of a long note waits until the person stops | 10 ms a key | measured | Rackmac's |
| **Done.** Menus and toolbar are asked once, after the letter | 1 to 3 ms | measured without a window | Rackmac's |
| Looked at again on 2026-12-30: all that Rackmac's window does for a letter while it is typed | about 4 ms on a slow machine, in small pieces: 1.3 to 1.7 ms to run the command and commit the edit, 0.6 to work out what is shown, 0.3 for the status line, the rest under 0.2 each | measured without a window; the page setup that the menus ask for takes 0.07 ms | Rackmac's, and no single piece is worth taking out |
| Tried and taken back: the status line follows after the letter too | 0.3 to 0.5 ms | measured without a window; with it the window stopped hearing keys now and then, since what a timer changes that is set in a transaction reaches nobody (Rally 0.71 and 0.72). The menus had the same fault since 9ccf1967, and it is corrected there; for so small a gain this one waits until Rally's is too | Rackmac's |
| **Done.** What is worked out after a letter, such as a Word file's looks, is handed over together, and not at all when it comes out the same | the window's thread is busy 4 ms after a letter in a long Word file, and was 27 | measured without a window, one machine that was busy too | Rackmac's |
| The round trip through the kernel | 1.4 to 2.6 ms, and not to be had | measured | Rackmac's: it lets any part see or refuse an edit, so it stays |

## 3. The steps

In order of gain for the work. Steps 1 to 8 are done or settled; step 9 is Rally's.

What stays after step 8 does not grow: the code of a format that was used, and up to 32 MB of the last Word file or deck until something else is opened.

| | Step | Gain | How sure | Risk | For extension writers |
|---|---|---|---|---|---|
| 1 | **Done.** Built-in parts share the program's namespace | 0.9 s, 60 MB | measured | What a built-in part keeps in its variables no longer counts against its memory limit. Its access, deadlines and Stop are as before | nothing changes |
| 2 | **Done.** Libraries for mail, PDF, Racket code and language models load when first used, as Word, Excel and slides did already | 18 MB | measured | the first such file opens a little later | nothing changes |
| 3 | **Done.** Rally 0.54 | about 1.2 s of the packaged start, and less memory with pictures | measured by the thread that moved to it, without 1 and 2 | none known | nothing changes |
| 4 | **Done.** Saving takes over the parts of a file that nobody changed as they stand, packed | a long Word file is saved in 0.9 s, before 2.5 (with the profiler running), since its photographs are also unpacked and in memory once; packing a deck of 19 MB 0.06 s, before 0.7 | measured | a part whose sum in the file is wrong is still packed anew when it was read; every format's round trips are tested | nothing changes |
| 5 | **Done.** The crash-recovery copy of a long Word file, and its saving: on another processor core, and the file is read once in place of up to three times | the copy takes 0.25 to 0.3 s, before 0.7, and a third of the memory | measured | what is kept between two copies takes memory | nothing changes |
| 5a | **Done.** The first file of a format opened later since steps 1 to 3: 0.6 s for a Markdown note, 0.6 to 0.7 s for a sheet or a deck, and nothing for a Word file. The formats that the last run used are loaded 2 s after the window opened | those 0.6 s, for who waits a moment before opening a file | measured, eight machines | memory comes back for the formats that are used | nothing changes |
| 6 | **Looked at, and not worth it.** More of the same as step 2: the spreadsheet functions that notes use, spelling, the door for Claude Code, copies as .docx | 0.2 to 0.6 MB of code each, not the 10 to 15 MB together that the size of the files let expect | measured, by leaving each out | | |
| 7 | **Done.** Registering commands, menus and keys: some 2,100 entries at a start. Each check of an entry went from the part to the kernel and back, on threads of its own; now two checks go together, and none is made twice | the built-in parts start in 0.31 s, before 0.42 | measured, six starts each | every check is still made, by the same owner | nothing changes; an extension that registers much starts sooner too |
| 8 | **Done.** What a closed document leaves. Each Word file that was opened and closed left 12 MB for good, through tables that could never let go | 12 MB for each Word file | measured: 434 MB after each further file, before it grew by 12 each time | a test opens, closes and looks whether the file is gone | nothing changes |
| 9 | The package keeps its code files beside the program (rally #652), so that code is not in memory twice | tens of MB | Rally's estimate | the package looks different inside | nothing changes |

### One step that would need Marc's word

**An extension that is compiled already could share the program's namespace too.** It would save the 0.23 s and 31 MB that the first one costs. But what an extension keeps in its variables would then escape its
memory limit, and in issue #947 one that only collected grew to 2 GB. I recommend against it: the cost is paid once, and only by who has an extension.

## 4. Rejected, because they cost what has to stay

- **Building the parts into the program.** It would save the kernel's 0.1 to 0.2 s, and no part could be replaced any more.
- **Leaving the compiler and macros out of the package.** Up to 11 MB of files, and extensions could no longer be written in Rackmac.
- **Starting the word processor, sheets and slides only when needed.** At most 0.25 s before step 1 and less now. Their commands and keys would have to be described a second time, outside the part that owns them.
- **No contracts where parts meet the kernel.** They say in plain words what an extension did wrong, and hold it to its access.
- **No garbage collection during the start.** Tried by the Rally project: 21 s.

## 5. What needs Rally

Rally's own costs are now the largest single share: 0.7 s and 80 MB, before a window has anything in it. In its hands already: #652 (step 9). In 0.54: #644, #675, #676, #677, #681.
For typing: the first four rows of the second table under "A letter, looked at closely".
The Rally project looked at what a start loads: grids (2 MB) and docking (0.8 MB) are all that could wait, so it plans no change. Printing, docking and grids that Rackmac itself asks for are offered to extensions
under their names, and waiting with them would gain little.

## 6. Where this leads

The packaged application, averages of eight machines with two rounds each: [29 December](../studies/redesign/results/cloud-eight-machines-2026-12-29.txt), after steps 1 to 3, and
[30 December](../studies/redesign/results/cloud-eight-machines-2026-12-30.txt), after steps 1 to 8. The other columns are from the second run, whose machines were some 6% slower.

| | 0.8.0 | 29 December | 30 December | LibreOffice | Emacs |
|---|---|---|---|---|---|
| Start, nothing open | 5.3 s | 2.2 s | 2.1 s | 1.0 s | 0.4 s |
| The first start ever | 19.1 s | 2.1 s | 2.2 s | 2.5 s | 0.5 s |
| Memory, nothing open | 626 MB | 402 MB | 398 MB | 251 MB | 103 MB |
| Memory after work in a long Word file | 950 MB | 735 MB | 640 MB | 405 MB | |
| A letter in 390 KB of plain text | 317 ms (*) | 22 ms | 22 ms | 4 ms | 5 ms |
| A letter in a long note | 163 ms (*) | 28 ms | 23 ms | | 7 ms |
| A letter in a long Word file | 87 ms (*) | 31 ms | 28 ms | 4 ms | |
| The slowest letter there | 1.4 s | 0.19 s | 0.11 s | 0.02 s | |
| Saving a long Word file | 1.7 s | 2.0 s | 0.31 s | 0.33 s | |
| Saving a deck | 1.2 s | 0.79 s | 0.19 s | 0.58 s | |
| Saving 20,000 rows | 1.7 s | 1.7 s | 2.0 s (**) | 0.7 s | |
| The first sheet opened after a start | 2.0 s | 2.5 s | 2.9 s | 1.7 s | |

(*) In the first 20 s, while 0.8.0 still works on the text. (**) Corrected since: the old sheet was unpacked for nothing, which took some 0.4 s.

The start gained less than step 7 did from source: 0.11 s there, and here no more than the machines differ. Opening the first file of a format is still slower than in 0.8.0, which loaded all formats at each
start; step 5a hides that for the formats that the person used last time, which this comparison never has.

What is left is mostly Rally's: the wait for a full collection, what GTK draws again, lists, and the code files beside the program (step 9).

Rackmac will not reach LibreOffice's start or memory this way, nor Emacs's. Racket and Rally alone take 0.8 s and 133 MB of heap. LibreOffice is compiled code without a compiler inside.
Emacs is as programmable as Rackmac, and starts from a picture of its memory that was made when it was built, and has no pages, sheets or slides.
Racket has no such picture, so its modules are loaded one by one at every start.

### Over the releases

[Measured again on 30 December](../studies/redesign/results/cloud-releases-2026-12-30.txt), each version on the same machines, with develop at b972a709 on Rally 0.72.

| | 0.3.0 | 0.4.0 | 0.8.0 | 0.9.0 test5 | Now | LibreOffice | Emacs |
|---|---|---|---|---|---|---|---|
| Start, nothing open | 1.1 s | 4.6 s | 4.8 s | 1.9 s | 1.9 s | 0.8 s | 0.3 s |
| Memory, nothing open | 318 MB | 610 MB | 627 MB | 408 MB | 390 MB | 251 MB | 103 MB |
| A letter in long plain text, usual | 65 ms | 52 ms | 42 ms | 12 ms | 12 ms | 5 ms | 5 ms |
| The slowest there | 0.33 s | 1.5 s | 1.5 s | 0.37 s | 0.05 s | 0.02 s | 0.03 s |
| A letter in a long Word file, usual | | 37 ms | 36 ms | 20 ms | 19 ms | 5 ms | |
| The slowest there | | 3.3 s | 4.4 s | 0.53 s | 0.11 s | 0.29 s | |
| Runs with a letter over 0.25 s there | | 16 of 16 | 16 of 16 | 8 of 16 | 0 of 16 | 1 of 16 | |
| Saving a long Word file | | 1.6 s | 1.4 s | 0.27 s | 0.26 s | 0.28 s | |
| Saving a deck | | 1.2 s | 1.3 s | 0.21 s | 0.21 s | 0.53 s | |
| Saving 20,000 rows | | 1.4 s | 1.5 s | 1.3 s | 1.3 s | 0.6 s | |
| The first sheet opened after a start | | 1.7 s | 1.7 s | 2.6 s | 2.1 s | 1.5 s | |
| A turn of the wheel in a long Word file | | 25 ms | 25 ms | 8 ms | 8 ms | 16 ms | |

## 7. How it was measured

`studies/office-comparison` measures any program from outside. [Eight machines](../studies/redesign/results/cloud-eight-machines-2026-12-30.txt) has the averages. [Typing](../studies/redesign/results/cloud-typing-2026-12-30.txt) has where a letter's time goes. [The parts at the start and closed documents](../studies/redesign/results/cloud-parts-and-closed-documents-2026-12-30.txt) has steps 6 to 8. [The start](../studies/redesign/results/cloud-start-2026-12-29.txt),
[Rally 0.54](../studies/redesign/results/cloud-rally-0.47-to-0.54-2026-12-29.txt) and [the comparison](../studies/redesign/results/cloud-libreoffice-2026-12-29.txt) have the figures. The split by owner is from loading one layer after another in one process.
