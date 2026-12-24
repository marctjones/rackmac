# Web pages and RTF files: how they are shown

_Written by Claude on 2026-12-24 (#611, #612). What is decided is in [FORMATS.md](FORMATS.md): to read only. The choices below are Claude's; Marc can overrule any of them._

## 1. What it is

An `.html`, `.htm`, `.xhtml` or `.rtf` file opens as a formatted text that cannot be changed: headings, bold and italic words, lists, tables and links. An RTF file also keeps its alignment, indents and the space between paragraphs. Since it is a text, Find, Copy, zoom, links and the outline work in it as in any other. Such a file that came with a saved message opens in the same way.

- **View > Show as Text** gives what is written in a web page, to be edited and saved, as for a CSV file. **Show as Page** shows it as a page again, once the changes are saved. A page that is not in UTF-8 cannot be edited, since saving would change it.
- **What does not show is said in the first lines:** pictures, and in RTF also footnotes and objects from other programs. Colours, sizes and fonts are left out without a word.
- **A file too long for all of its formatting** loses the space round its paragraphs or its tables first, then all formatting, and says so. A page past 4 million characters shows its beginning. An RTF file past that, without its pictures, is refused.

## 2. What a file cannot do

| | |
|---|---|
| Run something | Scripts, frames, styles and forms are dropped by Rally's reader |
| Load something from the internet | Nothing here can |
| Go somewhere by itself | Only links to the web and to mail work, and only a click opens one, by the same handling as in every document |
| Take all the time or memory | Files of up to 100 MB. The worst that were made up for it, 99 MB of tags, took under 4 seconds on Marc's Mac |

## 3. How it is made

Rally's readers for what is pasted, `html->styled-text` and `rtf->styled-text`, do the reading, as they do for saved mail. `rackmac-shell/pages.rkt`, the library `rackmac/pages`, does what a file needs besides: which characters it is written in, taking out the pictures that are written out in it, since Rally counts every character, and the sentences for the person. `rackmac-shell/page-words.rkt` has the words alone of a page that is past Rally's limits, for mail too. `rackmac-parts/pages/` is the part.

A kind of document whose files are text of another sort says so with a `text-source` entry, which names the kind that shows the source. Show as Text then reads the file again as that kind.

## 4. Left for later

Pictures; links to other files and to places in the page, which Rally's reader drops; writing either format; the rest is in #995.

## 5. Where the work stands

Done on 2026-12-24. Tested without a window on the screen: `rackmac-shell/tests/pages-test.rkt` and `rackmac-shell/tests/page-files-test.rkt`, and by hand with files that TextEdit's converter wrote, pages of Racket's manual and licences of Apple's.

Not tested: an RTF file that Word wrote; how a page looks to a person in the window.
