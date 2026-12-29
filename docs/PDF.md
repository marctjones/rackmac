# Reading PDF files

Rackmac shows PDF files, to read (#224). The pages are drawn by a separate program made from **Excise** ([DECISIONS.md](DECISIONS.md), entry 34). Rackmac starts it in the system's
sandbox, sends it a file and asks for what it needs. Section 2 is for whoever writes that program, in any language.

**Where this stands on 2026-12-29:** the app opens PDF files. It is shipped with `excise-pages` from Excise 3.36.0, which `tools/package/pdf-program.rktd` names with its sum for each system. In a checkout,
`racket tools/package/pdf-program.rkt` fetches the same program, and `rackmac-shell/tests/pdf-real-test.rkt` then reads a real file with it.

## 1. How it is run

- **One program for each open file.** It gets one file and never another. Rackmac starts it when the file is opened, ends it when nothing was asked for a minute, and starts it again when needed.
- **In the sandbox** (Rally's `launch-sandboxed-worker`): no network, no writing of files, no starting of programs, and reading only of its own program folder and of the system's. The file comes through a pipe and not
  as a path. Tables and libraries that it needs have to be in its own folder.
- **The system's fonts can be read**, and Rackmac keeps it so: a file that does not bring its fonts needs them, for Chinese, Japanese and Korean above all. On macOS that is `/System/Library` and `/Library/Fonts`, and the
  system's own way of finding a font works; tried on macOS 27 on 2026-12-25, where all three gave letters. On Linux it is `/usr` and `/etc/fonts`, by the rules of Rally's sandbox. On Windows an AppContainer may
  read what every packaged application may, the Windows folder with its fonts among it. On Linux it was tried on 2026-12-29, with Japanese letters that the file does not bring; Windows has not been tried. Excise's program also needs the system's ICU library on Linux. Fonts that the person installed in their own folder cannot be read.
- **No window**, and nothing that needs a display. It runs on macOS, Windows and Linux.
- **Nothing in the file is run or fetched:** no JavaScript, no launch actions, no addresses, no embedded files.
- **Limits:** files of up to 500 MB, 1500 MB of memory, and 30 seconds for each answer. Rackmac ends the program when it goes over either.
  The memory is that of the whole process, so a picture of 12608 by 16806 dots has to be decoded in parts or at a smaller size.
- **A crash is allowed for.** Rackmac starts it again and asks once more. A page that ends it twice is given up, and the other pages still show.

## 2. The messages

Rackmac writes questions to the program's **standard input** and reads answers from its **standard output**, both as bytes. There is one answer to each question, in the same order, and the next
question may come only after the answer. The program ends when its standard input ends.

**Standard output carries answers and nothing else.** One stray line there breaks the connection. What the program wants to log goes to standard error, of which Rackmac keeps the first 2000 bytes.

### 2.1 The form of a message

The same in both directions:

| Bytes | What |
|---|---|
| 4 | J: how many bytes of JSON follow. Unsigned, least significant byte first |
| 4 | R: how many other bytes follow the JSON. The same; 0 when there are none |
| J | One JSON object, in UTF-8, with no byte order mark |
| R | The rest: a file, pixels or places, as 2.3 says |

`{"ask":"outline"}` is 17 bytes, so that question is these 25: `11 00 00 00  00 00 00 00  7B 22 61 73 6B 22 3A 22 6F 75 74 6C 69 6E 65 22 7D`.

Flush after each answer. Names that are not known in a question or in an answer are ignored, so that more can be added later. An `ask` that is not known is answered with `{"error":"unsupported"}`.

### 2.2 Pages and places

- **Pages** count from 0.
- **Places** are in points, 72 to an inch, from the **top left** corner of the page **as it shows**: after its crop box and its rotation. x grows to the right and y **down**. A page of 612 by 792 that the
  file turns by 90 degrees is 792 wide and 612 high, and everything is measured on that.
- **Numbers** are ordinary JSON numbers, between -1,000,000,000 and 1,000,000,000. NaN and infinity are not allowed anywhere, in the rest either.
- **`page` and `level`** are whole numbers and are written without a decimal point: `4` and not `4.0`.
- **What is not there** can be left out or be `null`.
- **Text** has to be proper Unicode. A PDF file can give half of a surrogate pair; write U+FFFD, the replacement character, in its place. A lone `\ud800` makes the whole answer unreadable.

### 2.3 The questions

**`open`** is always the first. The rest is the whole file. `password` is `""` when none was given. `version` is that of these messages, 1; a program that does not know the number answers `unsupported`.

```
question  {"ask":"open","version":1,"password":""}      rest: the file
answer    {"pages":[[612,792],[792,612]],
           "program":"excise 3.30.0",
           "restricted":["copy","print"]}
          {"error":"password"}                          it needs one, or this is a wrong one
```

- `pages` has the width and height of each page.
- `program` is the program's name and version, for Rackmac's log. It can be left out.
- `restricted` says what the file's author asks readers not to do: `copy`, `print` or both. It is left out or empty when nothing is, and after the owner's password. Names that Rackmac does not know are passed over.
  It is no protection. Rackmac tells the person and refuses nothing (section 3), so the program answers every question all the same.
- A file without a page is `damaged`.

After an error Rackmac ends the program, and starts another to try a password. The user's and the owner's password both open the file.

**`draw`** draws a part of a page.

```
question  {"ask":"draw","page":0,"scale":2.6667,"x":512,"y":0,"width":512,"height":300}
answer    {}                                            rest: 4 × width × height bytes
```

- `scale` is pixels to a point. At `scale` the page is `w × scale` by `h × scale` pixels, and `x`, `y`, `width` and `height`, all whole numbers, say which of them are wanted. Tiles that lie side by side have to fit
  without a seam, so a tile is what the whole page drawn at that scale would have there.
- The rest is row by row from the top, 4 bytes a pixel: **red, green, blue, alpha**, with no padding between rows and colours not multiplied by alpha. Pages are drawn on white, so alpha is 255.
- A tile can reach past the edge of the page by a pixel. What is outside is white.
- What the file shows on the page is drawn too: pictures, form fields as they are filled in, and visible annotations.
- Rackmac asks for at most 16,000,000 pixels at once. Usually it is one picture of a whole page, up to 900 pixels on its longer side, and then tiles of up to 512 by 512.

**`words`** gives the page's text and where each letter stands.

```
question  {"ask":"words","page":0}
answer    {"text":"Hello\nworld"}                       rest: 16 bytes for each character of the text
```

- For each character, in order: left, top, right, bottom, each a 32-bit floating-point number, least significant byte first.
- **A character is a Unicode code point**, not a UTF-16 unit: `😀` counts once, though it is two `char` in C#.
- The text is in reading order, as a person would copy it. Words are parted by a space and lines by `\n`, also where the file has only a gap. A character that stands nowhere, such as `\n`, has 0, 0, 0, 0.
- A ligature that gives several letters, such as "fi", gives each a part of its box. The box is as high as the line's letters are, not as the ink of this one.
- Arabic is best given in its letters and not in their joined shapes (U+FE70 to U+FEFC and the like). Rackmac turns such shapes, and `ﬁ` as one character, into the letters that a keyboard types, and parts the box.
- A page without text, such as a scan, gives `{"text":""}` and an empty rest.

**`links`** gives the links of a page.

```
question  {"ask":"links","page":0}
answer    {"links":[{"boxes":[[72,100,180,114]],"page":4,"top":320.5},
                    {"boxes":[[72,130,200,144],[72,146,110,160]],"address":"https://example.com/"},
                    {"boxes":[[72,170,90,184]]}]}
```

- `boxes` is a list of left, top, right, bottom: one for each line that the link is on.
- A link into the file has `page` and, if the file says how far down, `top`. One to an address has `address`, exactly as the file has it. Any other, such as one that starts a program or opens another file, has neither.

**`outline`** gives the outline that is in the file, in order.

```
question  {"ask":"outline"}
answer    {"outline":[{"level":1,"title":"Summary","page":0},
                      {"level":2,"title":"Costs","page":3,"top":96}]}
```

- `level` is 1 for the outermost. A heading that leads to no page has no `page`. Without an outline the answer is `{"outline":[]}`.

### 2.4 Errors

Any question can be answered with `{"error":…}`:

| Error | When |
|---|---|
| `password` | The file needs a password, or the one given is wrong. Only for `open` |
| `damaged` | It cannot be read as a PDF file |
| `unsupported` | It is protected or written in a way that the program does not know, or the question is not known |
| `too-large` | It is over a limit of the program's own |
| `failed` | Anything else. The program goes on, and Rackmac asks for the other pages |

A page with a fault in it is best drawn as far as it goes, as other readers do.

### 2.5 What Rackmac refuses

The program reads files from strangers, so Rackmac trusts none of its answers. It ends the program when an answer is not as above, or is over one of these:

| | At most |
|---|---|
| JSON of one answer | 16 MiB |
| The rest of one answer | 64,000,000 bytes, and exactly as many as 2.3 says |
| Pages of a file | 20,000 and at least one, each side over 0 and under 200,000 points |
| Characters of a page | 2,000,000 |
| Links of a page | 20,000, each with up to 1,000 boxes |
| Headings | 50,000; of a title the first 500 characters show |
| An address | 4,000 characters; a longer one counts as no address |

A page that the file does not have, in a link or a heading, is no fault: that link or heading leads nowhere. After the program had to be ended 12 times for one file, Rackmac asks nothing more about it.

### 2.6 What it takes to be good

These matter most to the person, in this order: the first page soon after opening, then tiles soon after scrolling. So keep the file open and parsed between questions, keep the fonts and pictures of the last
pages, and read no more of the file for `open` than it takes to know the pages.

A program may draw the whole page when a scale is new and cut the tiles from that. The first tile of a heavy page may then take some seconds; the 30 seconds of section 1 allow for it, and a page that has nothing to show
after half a second says that it is loading.

### 2.7 Optional: page labels, and turning pages

A program can leave out either or both, and `version` stays 1. Without them Rackmac counts pages from 1 and offers no turning. Excise's program sends both.

**Page labels** are the names that a file gives its pages, such as iv or A-3. They come in the answer to `open`:

```
answer    {"pages":[[612,792],[612,792],[612,792]],
           "labels":["i","ii","1"]}
```

- One for each page, in order, exactly as many as `pages`. A page without a label has `""`.
- `labels` is left out when the file has none. If they are damaged, leave them out and open the file all the same.
- At most 100 characters each; cut what is longer.

**Turning** is for a page that was scanned sideways. The person turns it; the file is not changed. A program that can do it says so in the answer to `open`, with `"turns":true`. Only then are there questions with `turn`:

```
question  {"ask":"draw","page":0,"turn":90,"scale":2,"x":0,"y":0,"width":512,"height":512}
question  {"ask":"words","page":0,"turn":90}
question  {"ask":"links","page":0,"turn":90}
```

- `turn` is 90, 180 or 270: degrees **clockwise, on top of the rotation that the file gives**. Without `turn`, or with 0, the page is as it always was.
- Every question says it anew. The program keeps no turn from one to the next, and the same page can be asked for with different ones.
- **Everything about that page is then measured on it as it stands turned**, from its new top left corner: the tile's `x`, `y`, `width` and `height`, the places of the letters, and the boxes of the links. A page of 612 by 792 with
  a turn of 90 is 792 wide and 612 high. The answer to `open` keeps the sizes without a turn, and Rackmac swaps them itself.
- A letter's box is upright all the same: left is less than right and top less than bottom. The text and its order are the same at every turn.
- **`top` is the exception**, in a link and in `outline`: it is always how far down the page it leads to **without** a turn, since that page can be turned in another way than the one the link is on.
- Another `turn` than these is answered with `{"error":"unsupported"}`.

### 2.8 Changing a file

_Agreed with the Excise project on 2026-12-29, after Marc chose Excise for editing too ([DECISIONS.md](DECISIONS.md), entry 45). `version` stays 1. Excise builds highlights and notes first, for its 3.52.0, in files that are not encrypted,
signed ones too, and then restricted files, for its 3.53.0. Forms and pages have no release yet, so what is said of them here can still change._

**The idea: the file stays as it was opened, and there is a list of changes.** Rackmac keeps the list and always sends the whole of it. The program shows the file with exactly these changes. So Undo is the same list without its
last change, and when the program was ended, Rackmac opens the file again and sends the list. The program keeps nothing that Rackmac does not know.

**What it can do with this file** it says in the answer to `open`, and Rackmac offers only that: `"changes":["highlight","note","fill","pages","turn","insert"]`. It is about the one file and not about the program: a file with a
signature or a password can have fewer. Without `changes`, or with none, the file is for reading only. Whoever has `highlight` or `note` has `set-mark` and `remove-mark` too.
`restricted` can have three more names, for what the author asks readers not to do: `annotate`, `fill` and `arrange`.

**`change`** puts this list in the place of the one before.

```
question  {"ask":"change","changes":[
             {"do":"highlight","mark":"new-1","page":0,"boxes":[[72,100,180,114]],"color":"#ffe600","text":"","when":"2026-12-29T14:05:00Z"},
             {"do":"note","mark":"new-2","page":0,"x":300,"y":96,"text":"Is this the old address?","when":"2026-12-29T14:07:30Z"},
             {"do":"fill","field":"tenant.name","value":"Willow Hall"},
             {"do":"turn","pages":[3],"turn":90},
             {"do":"pages","pages":[0,1,3]}]}
answer    {"pages":[[612,792],[612,792],[792,612]],"labels":["1","2","4"],"changed":[0,1,2],"signatures":"none"}
          {"error":"failed","change":2,"why":"too-long"}
```

- The changes hold **in their order**, and `page` counts the pages as they are after the changes before it. An empty list gives the file as it was opened.
- The answer has `pages` and `labels` as in `open`, and `changed`: the pages that no longer look, read or link as they did before this question, by their numbers now. Rackmac draws these anew. Without `changed` it draws all.
- `signatures` is what would become of the signatures in the file if it were saved now, as in the answer to `save`. Rackmac warns the person **before** it saves a file whose signatures would be `broken`.
- **All or nothing.** After an error the list from before still holds. `change` says which one is at fault, from 0, and `why` is one of `no-such-page`, `no-such-mark`, `no-such-field`, `no-such-file`, `read-only`, `too-long`,
  `not-a-choice`, `no-page-left`, `unsupported` for a change that this file or field does not allow, or is left out.
- A list that begins with the whole list before it is by far the most common, so it is worth applying only what is new. The result has to be the same as from the start. For any other list the program opens the original again and
  applies all of it to that.
- `draw`, `words`, `links` and `outline` are about the changed file from then on.
- `when`, in UTC, is when the person made that change, and it stays with it: a list that is applied from the start again gives the same times. The program writes it where a time belongs, writes none for a change without it, and
  never asks the clock. A `highlight` or a `note` can have `author` in the same way. `set-mark` has none: a mark has one author in a PDF file, and stays that
  person's when somebody else changes its words. An `author` there is not written.
- Places in a change are those of the page without a `turn` of 2.7.

| `do` | What | More |
|---|---|---|
| `highlight` | Marks text. `boxes` is one for each line | `text` is a note that belongs to it, or `""` |
| `note` | A note at a place, shown as a small sign whose upper left corner is there | |
| `set-mark` | Gives a mark another `text` or `color` | `mark` is one of the file's or a new one |
| `remove-mark` | Takes a mark out, with the answers that others gave to it | |
| `fill` | Fills in a field. `value` is text; a list of texts where several can be chosen; `true` or `false` for a box to tick; `""` or `null` empties it | Its look is made anew. No script of the file runs |
| `pages` | These pages, in this order. One that is not named is taken out, one named twice is an error | What leads to a page that is gone leads nowhere |
| `turn` | Turns pages in the file by 90, 180 or 270 degrees clockwise. This is not the `turn` of 2.7, which changes nothing | |
| `insert` | `{"do":"insert","at":3,"file":"new-3","pages":[0,1]}`: pages of another file, before page 3; `at` can be the number of pages, for the end | The file was given with `file` |

**`file`** gives another file, to take pages from. The rest is the whole of it.

```
question  {"ask":"file","file":"new-3","password":""}
answer    {"pages":[[612,792]]}
```

It has the limits and the errors of `open`. Rackmac gives it again when it starts the program anew.

**`marks`** gives the marks and notes of a page, those of the file and those that were added.

```
question  {"ask":"marks","page":0}
answer    {"marks":[{"mark":"12-0","kind":"highlight","boxes":[[72,100,180,114]],"color":"#ffe600","text":"Check this","author":"B. Lane","when":"2026-11-02T09:00:00Z"},
                    {"mark":"new-2","kind":"note","boxes":[[300,96,318,114]],"text":"Is this the old address?"}]}
```

- `mark` is a name of up to 100 characters. For the file's own marks the program chooses it, the same each time the same bytes are opened. Names that begin with `new-` are Rackmac's.
  They hold until the file is saved: in the saved file, opened as a file, every mark has a name that the program chose.
- `kind` is `highlight`, `note`, `underline`, `strike` or `other`. `other` can be read and taken out.
- `reply-to` is there on a note that answers another mark of the page, and is that one's `mark`. When the other one is taken out, its answers go with it, and the answers to those. Rackmac says how many before, and Undo brings them all back.
  It names the mark that is answered directly, which can be an answer itself, and is left out when that mark is not in the list. Marks come in the file's order, so an answer can come before its mark. In a damaged file two marks can answer
  each other: neither may follow them for ever.
- Links and form fields are not among them. The question can have a `turn`, as `links` can.
- It can be asked of a file without `changes` too, so that its notes can be read.

**`fields`** gives all fields to fill in, in the order that Tab goes.

```
question  {"ask":"fields"}
answer    {"fields":[{"field":"tenant.name","kind":"text","label":"Name of the tenant","value":"","required":true,"most":40,"places":[{"page":0,"box":[72,200,300,218]}]},
                     {"field":"pets","kind":"tick","label":"Pets","value":false,"places":[{"page":0,"box":[72,230,84,242]}]},
                     {"field":"floor","kind":"one","label":"Floor","value":"2","choices":[["1","First"],["2","Second"]],
                      "places":[{"page":0,"box":[72,250,84,262],"choice":"1"},{"page":0,"box":[120,250,132,262],"choice":"2"}]}]}
```

- `field` is a name that no other field has. A PDF file can use one name twice, so the program makes it unique; where the file has no better words for a person, its own name is the `label`.
- `kind` is `text`, `lines` (text of several lines), `tick`, `one` (one of the choices, as buttons or in a list), `several`, or `other`, which shows and cannot be filled in here, such as a signature.
- `choices` has the value and the words of each. A place of a button has its `choice`; the places of a list have none. `free` is `true` where text that is not among the choices is allowed.
- `label` is what the file says for a person, or `""`. `most` is how many characters fit. `read-only`, `required` and `secret`, for a password, are left out when they are not so.
- The program works out totals and simple formulas itself, without running a script. `changed` then has the pages of those fields too. `worked-out` is `true` for a field that a script in the file would compute and the program
  cannot. Rackmac tells the person.
- A form that is only in XFA answers `{"error":"unsupported"}`, and Rackmac says that it cannot be filled in here. A file without fields gives `{"fields":[]}`.

**`save`** gives the changed file.

```
question  {"ask":"save"}
answer    {"signatures":"kept","old-content":true}      rest: the file
```

- **There are two ways to write it, and the program chooses.** A file without a signature is written anew, without what was removed or replaced. A file with signatures that allow every change has the changes added to its end, so
  that the signatures still hold. When a signature forbids one of them, or pages are taken out, added, moved or turned, it is written anew and the signatures are broken.
- `signatures` is `none`, `kept` or `broken`. `kept` says that these changes break none; it does not say that one was valid before.
- `old-content` is `true` when text or an answer that was removed or replaced **can still be read in the file**, since something was only added to its end. It is left out otherwise. Rackmac says it to the person in plain words.
- **A restricted file that opens without a password** keeps its restrictions, its encryption and the owner's password. Old RC4 encryption becomes AES-128, which keeps both passwords; with keys of 40 bits that cannot be done, and it stays as it is.
  Only a file with such a key that asks for a password would lose the owner's, and those are for reading only.
  A file that needs a password to open is for reading only: it has no `changes` and no `unrestrict`.
- **A copy without the restrictions:** `"unrestrict":true` in the answer to `open` says that the program can write one, also when `restricted` is empty, since some restrictions have no word, or since the owner's password was given. The question is then

  ```
  question  {"ask":"save","unrestrict":true}
  answer    {"unrestricted":true,"signatures":"broken"}      rest: the copy
  ```

  The copy has the changes that hold now, or none when nothing was ever changed, no restrictions and no encryption. It is always written anew, so `signatures` is `broken` for a signed file and `none` for any other, and `old-content` is never there.
  `change` goes on answering for the ordinary save. Rackmac takes the copy only with `"unrestricted":true`: an older program passes over the word and gives the restricted file. Without `unrestrict` in `open` the answer is `unsupported`.
- What is written anew loses the earlier versions kept inside the file, what nothing in it uses any more, and the arrangement for fast showing on the web. The rest stays: Excise checked attachments, answers, tags, bookmarks, scripts and the pages' text with qpdf, and
  layers and metadata only in its code.
- **Nothing about the person or the computer goes into the file:** no name, no path, no time but `when`, no author but `author`. Rackmac sends an author only when the person has set a name for it.
- The rest of this answer may be up to 1 GiB, and the answer may take 120 seconds. Excise measured 1,040 MB of memory for saving a file of 490 MB with large pictures, of the 1500 MB of section 1; a large file of many small objects was not tried. Where it is not enough, the answer is `too-large`.

**What Rackmac refuses** (2.5) goes for these too: up to 20,000 marks on a page and 20,000 fields, a text or value of up to 100,000 characters, and at most 10,000 changes in a list, of which each has to be as above.

## 3. The view

- **Pages stand one below another**, white in dark mode too. A page is an element of Rally's, so only what is in view is painted.
- **Drawing:** a rough picture of each page in view and of the ones beside it, then sharp tiles for what is in view, at the window's own number of pixels. Painting asks for nothing. After each frame the view says
  what it lacks, and that replaces what it asked before, so a quick scroll leaves nothing to catch up on. Tiles of about 32 million pixels are kept, and 60 rough pages.
- **Words** are asked for the pages in view, and one page after another for Find, for Search in Open Tabs and for a Copy over many pages. The text stays; the places of the last 60 pages do.
- **Links** are followed only when the person clicks one or presses Enter on it. One into the file goes there. One to the web or to mail opens as links in notes do, and asks first when its words name another address. An address that begins with `www.` is one to the web. Every other link is refused, also one to a file
  on this computer. The address shows above the pages while the pointer is on the link.
- **By keyboard** Tab goes through the links of the pages that show, Enter follows one, and after the last Tab leaves the pages. Where the link goes is said above them, for a screen reader too.
- **The place is kept.** A file opens again at the page and the zoom it had, with the session and when a closed tab is brought back, and the outline marks the heading that shows.
- **A password** goes to the program and is written nowhere. It stays in memory while the file is open, since the program may have to be started again.
- **A file that asks readers not to copy, print, add notes, fill in or arrange pages** says so in a line above the pages, which can be closed. All of it works all the same: the person is told and Rackmac refuses nothing.
  Marc on 2026-12-29: "I basically never want restrictions enforced by default." Who wants it otherwise turns on "Follow the author's restrictions" in Settings, one for all formats: then Copy, Print and notes are refused, with the reason.
  A password that opens the file, and the warning before a signature breaks, are no matter of this. A protected file that the program cannot change says that too.
  Marc decided this on 2026-12-25 ("Use your recommendations", project chat, 15:44 UTC, to the choice between telling and refusing).
- **The document is the file's bytes and a list of changes** (2.8). Undo and Redo put another list there. Without changes a save writes the same bytes; with them the program writes the file, and what it wrote last is kept, since a save follows
  the copy of the unsaved work.
- **Highlights and notes** (built on 2026-12-29 and tested with the stand-in; no released `excise-pages` writes them yet, so the commands are gray until one does). The Review menu highlights the selection, puts a note at it or at the place that was
  clicked last, changes and removes the chosen one, and goes to the next. A click chooses a mark; its words and who made it stand above the pages, for a screen reader too. Notes that are in a file show in any case.
- **What a save does to the file is said before it is done:** a line above the pages stands there from the first change that would break a signature. When what was removed can still be read in the saved file, a line says that after the save.
- **Remove Restriction** in the Review menu opens a copy without what the author restricted, as for a Word document, and says when a signature in it no longer holds. It is gray until a released program offers it.
- **The person's name** goes into a note only when it was set under Settings; the name of the login never does.
- Pages that a change touches keep their old picture until the new one is there.

- **Pages have the names that the file gives**, such as iv, in what is said about the page and in Go to Page, which takes a name or a number.
- **Turn Page Right and Turn Page Left** in the View menu turn the page that shows, for a scan that stands sideways. The file does not change, and it opens again as it was.
- **Print** prints every page, and **Print Pages…** those that are named, such as `2, 5-8`. Each goes to the printer as a picture, on paper of its own size and as it is turned, at 300 dots to the inch.
  A page's picture is made when its turn comes, and that of the next one meanwhile, so a file of any length can be printed at once. On macOS and Linux the system's dialog comes when all are made, on Windows before that.
  Stop ends it until then.
- **A screen reader** hears the text of the pages that have been in view, moves through it by letters and lines, and can select.
- **Read as Text** in the View menu opens the words of all pages in a tab of their own, since the pages have no place where the keyboard is. There it goes through them by letters and lines, with a screen reader or without.
  It is refused where Copy is, and says so of a file whose pages are pictures.

**Not there yet:** what #1022 still lists.

## 4. Where the code is

| | |
|---|---|
| `rackmac-pdf/wire.rkt` | The form of a message |
| `rackmac-pdf/answers.rkt` | Checks each answer |
| `rackmac-pdf/main.rkt` | Starts and ends the program, and asks it |
| `rackmac-pdf/words.rkt` | What is under the pointer, what a selection covers, and finding words |
| `rackmac-pdf/tests/stand-in.rkt` | A program of about 90 lines that speaks these messages, for tests. It reads a made-up file and no PDF |
| `rackmac-shell/pdf-program.rkt` | Which program is started, and how |
| `tools/package/pdf-program.rkt`, `.rktd` | Puts the released program into a package or a checkout |
| `rackmac-pdf/tests/sample.rkt` | A real PDF file whose content is known, for tests with the released program |
| `rackmac-shell/pdf-paper.rkt` | Its pages as pictures for the printer |
| `rackmac-shell/pdf-place.rkt` | Where the pages stand at each zoom, and which tiles show |
| `rackmac-shell/pdf.rkt` | The library `rackmac/pdf`: asking the program, and three things of an element that a part cannot name |
| `rackmac-parts/pdf/` | The part: the kind of document, the commands, Find, the password, what a link may open, the list of changes (`changes.rkt`), and the pages (`view.rkt`). |
