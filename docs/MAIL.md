# Saved mail: how it is shown

_Written by Claude on 2026-12-24 (#962). What is decided is in [FORMATS.md](FORMATS.md): to read only, with no sending and no mailbox. The choices below are Claude's; Marc can overrule any of them._

## 1. What it is

An `.eml` file, or Outlook's `.msg`, opens as a text that cannot be changed: the subject, who sent it to whom and when, what is attached, and the words. Since it is a text, Find, Copy, zoom and links work in it as in any other.

- **The sender's address always shows**, beside the name. When an answer would go to another address, or somebody else sent it, a line says so.
- **The date** is in the time of the person who reads it.
- **Of a message in several forms, the HTML one is read**, with its bold and italic words, headings, lists and web links. Tables are lines with tabs between the cells. Colours, sizes and pictures are left out, and a sentence says so of the pictures.
- **An attachment opens by a click with Command or Control on its name**, by the menu of a right click, or by Message > Open Attachment. It opens in a tab with its name, by whatever shows that kind of file in Rackmac: Word, Excel, CSV, PowerPoint,
  pictures, notes, other saved messages. It is a copy that is in no file until the person saves it.
- **A kind that Rackmac does not know** opens as text after it asked, when it holds nothing but words. Anything else is only saved. Rackmac never hands an attachment to another program. Saving asks for a folder, keeps the attachment's name and never writes over a file that is there.

## 2. What a message cannot do

| | |
|---|---|
| Load something from the internet | Nothing here can. Pictures, frames, styles and scripts of a page are dropped by Rally's reader for pasted HTML, which loads nothing |
| Go somewhere by itself | Only links to the web and to mail work, and only a click opens one. One whose words are another address asks first, as in every document |
| Start a program | No attachment goes to the system |
| Write where it likes | An attachment's name loses its folders, hidden characters and those that turn the direction of the text, and what a system does not allow |
| Look like something else | Headers are one line each, without such characters |
| Take all the time or memory | Files of up to 100 MB, 1,000 parts, 20 levels of parts inside parts, a megabyte of headers for each, 4 million characters of text. Past them a sentence says what is missing |

## 3. How it is made

`rackmac-mail/` reads a message and has no window: `decode.rkt` has base64, quoted-printable, character sets and the words in headers, and `main.rkt` the parts. An attachment is a place in the file until it is asked for.
`outlook.rkt` reads `.msg`, on the container reader `rackmac-compound/`, and `rich-text.rkt` the text that Outlook keeps as RTF, which is most often the message's HTML wrapped up. Both give the same `mail` value as `.eml`.
A message attached inside an Outlook message has no file of its own, so one is written for it when it is opened or saved.
`rackmac-shell/mail.rkt`, the library `rackmac/mail`, makes a text with properties of it, and `rackmac-parts/mail/` is the part. The shell's command `open-copy` opens the content of a file that is inside another one, for any part that was given it.

## 4. Left for later

Pictures in the text; saving as a note; encrypted messages, Outlook's signed ones (their words are in an attachment) and `winmail.dat`; whether a signature is good, which nothing says. A program that is saved is not marked as one from the internet, as mail
programs do, so macOS and Windows do not warn before it is started.

## 5. Where the work stands

Done on 2026-12-24. Tested with made-up messages, without a window: `rackmac-mail/tests/` and `rackmac-shell/tests/shown-files-test.rkt`. A message of 95 MB opened in 1.5 seconds on Marc's Mac.

Not tested: a message saved by Outlook, Apple Mail or Gmail; a click with a real mouse; the Message menu where it asks which attachment; a copy in a tab across a restart.
