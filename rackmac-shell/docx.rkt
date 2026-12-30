#lang racket/base
;; `(require rackmac/docx)` in a part, which takes no grant: a .docx as bytes, to a text and its properties and back. Nothing here reads
;; or writes a file. What the properties are is at the top of rackmac-docx/text.rkt. An OpenDocument text, .odt, and an .rtf file become a .docx document in memory, on
;; which all of this works, and which goes back into them (docs/OPEN-DOCUMENT.md, section 5, and docs/RTF.md).
;;
;; What does the work is in docx-work.rkt, which is loaded when the first document needs it (late.rkt), and rackmac-docx/ with it. Here is what the word processor needs to start.
(require racket/contract/base (only-in "../rally/rally/draw.rkt" picture?) "../rackmac-docx/page-setup.rkt" "late.rkt" "typed-address.rkt" (only-in "typing-first.rkt" let-typing-go-first) "word-languages.rkt" "word-pages.rkt" "word-places.rkt")
(require-late "../rackmac-docx/headers.rkt" story-kind story-type story-here? story-words)
(require-late "docx-work.rkt"
              read-docx write-docx picture-shown chart-shown drawing-shown note-label style-looks list-look list-kind bullets-of new-docx text->docx
              other-format->docx docx->other-format made-of-format format-of-file new-in-format left-out-alone docx-alone docx-compared reference-added
              old-references-in references-updated footnote-added note-changed contents-added contents-removed changes-answered all-changes-answered
              say-changes-left! pages-changed section-break-added section-break-removed page-break-added story-changed first-page-changed stories-separated
              picture-added picture-width-changed picture-description-changed story-picture-added story-picture story-picture-width-changed
              story-picture-description-changed page-start-changed page-numbers-added signatures-added docx-for-sending restriction-of asks-for-tracking? without-restriction
              time-stamp)
(define track/c (or/c #f (list/c string? string?)))
(define section/c exact-nonnegative-integer?)
(define other-format/c (or/c 'odt 'rtf))
(provide
 (struct-out page) pages-in paper-sections-in sections-in section-at (struct-out word-section) (struct-out paper) papers paper-type
 typed-address
 let-typing-go-first          ; before each picture that is read in the background: waits, no more than a second, while somebody types
 story-kind story-type story-here? story-words
 paragraph-numbers word-place-at word-place-type word-term-words word-term-definitions word-term-uses word-term-type terms-in
 word-language-tag word-language-type
 (contract-out
  ;; The text and its settings, each (list from to key value); or, in words for the person, why the file cannot be shown. The part keeps these very bytes with the
  ;; text, immutable ones: what is asked of the file later, such as style-looks and sections-in, is answered from this reading.
  [read-docx (-> bytes? (or/c string? (cons/c string? list?)))]
  ;; Of the settings, 'word-note is on the mark of a footnote and has its text, as (cons string settings).
  ;; The document of these bytes, or a new one for #f, with its text changed to this one; or, in words for the person, why it cannot be.
  [write-docx (-> (or/c #f bytes?) string? list? (or/c string? bytes?))]
  ;; The picture in these bytes, drawn anew at this size with so many pixels to a logical one, so that what is kept is no larger than what
  ;; shows. #f when it is in no format that Rally reads, is damaged or has more pixels than fit in memory.
  [picture-shown (-> bytes? (>/c 0) (>/c 0) (or/c 1 2) (or/c #f picture?))]
  ;; A chart of a document, given as the bytes that word-object has, drawn at this size, and what it says in words; #f and why not in place of a picture.
  ;; unit: how many pixels a point of its letters is.
  [chart-shown (-> bytes? (or/c #f bytes?) (or/c #f bytes?) (>/c 0) (>/c 0) (or/c 1 2) (>/c 0) (cons/c (or/c #f picture?) string?))]
  ;; A drawing of a document, as word-object has it, no larger than this in pixels: its picture, how wide and high that is, and its words; #f when nothing of it can be drawn.
  [drawing-shown (-> any/c (>/c 0) (>/c 0) (or/c 1 2) (or/c #f (list/c picture? (>/c 0) (>/c 0) string?)))]
  [note-label (-> (or/c 'footnote 'endnote) exact-positive-integer? string?)]             ; the number of the nth one
  ;; Of the styles and lists that a file has, by its bytes (rackmac-docx/looks.rkt says what each gives).
  [style-looks (-> bytes? list?)]
  [list-look (-> bytes? string? (integer-in 0 8) list?)]
  [list-kind (-> bytes? string? (integer-in 0 8) symbol?)]
  [bullets-of (-> bytes? string?)]
  [new-docx (-> bytes?)]                   ; an empty document
  [text->docx (-> string? bytes?)]         ; one with a paragraph for each line
  ;; A file in another format as a .docx document, and that one back in the file: only what is different is written anew. Or, in words for the person, why not.
  [other-format->docx (-> other-format/c bytes? (or/c string? bytes?))]
  [docx->other-format (-> bytes? (or/c string? bytes?))]
  [made-of-format (-> bytes? (or/c #f other-format/c))]         ; the format of the file that this .docx document in memory was made of
  [format-of-file (-> bytes? (or/c #f other-format/c))]         ; by how the file begins; #f for a .docx file and all others
  [new-in-format (-> other-format/c bytes?)]
  ;; What docx-alone leaves out, in words, or #f: what a file in another format has and a .docx document has not got.
  [left-out-alone (-> bytes? (or/c #f string?))]
  [docx-alone (-> bytes? bytes?)]          ; such a .docx document without the text that it is of, for a file of its own
  ;; The second document with what is different from the first as tracked changes of this author; or, in words for the person, why it cannot be made.
  [docx-compared (-> bytes? bytes? string? (or/c string? bytes?))]
  ;; The document with something done to it in a place of its text, or, in words for the person, why it cannot be. track: (list author time) when it is to be a
  ;; tracked change.
  [reference-added (-> bytes? exact-nonnegative-integer? exact-nonnegative-integer? track/c (or/c string? bytes?))]   ; target: where the break of the paragraph is
;; The cross-references in a document that say something else than what they are to says now, (list from to words) each: words are what it would say, and #f where
  ;; what it was to is gone. '() when there is none, or it cannot be known. It takes as long as saving the document does, so it is for a `derived` value.
  [old-references-in (-> any/c list?)]
  [references-updated (-> bytes? track/c (or/c string? bytes?))]
  [footnote-added (-> bytes? exact-nonnegative-integer? string? track/c (or/c string? bytes?))]
  [note-changed (-> bytes? exact-nonnegative-integer? string? (or/c string? bytes?))]                       ; at: where the mark of the note is
  [contents-added (-> bytes? exact-nonnegative-integer? (integer-in 1 9) (or/c string? bytes?))]      ; with so many levels of headings
  [contents-removed (-> bytes? (or/c string? bytes?))]
  ;; The tracked changes in these stretches, (from . to) each and each in one paragraph, accepted or rejected.
  [changes-answered (-> bytes? list? boolean? (or/c string? bytes?))]
  ;; All of them, in headers, notes and wherever else they are, and whether any is left in the file.
  ;; Takes what write-docx takes, and gives the new file, what read-docx gives for it, and whether any change is left in it; or why not in words for the person.
  [all-changes-answered (-> bytes? string? list? boolean? (or/c string? (list/c bytes? (cons/c string? list?) boolean?)))]
  [say-changes-left! (-> any)]             ; that some could not be answered, in the line of messages
  ;; Pages, breaks, headers and footers (rackmac-docx/sections.rkt and headers.rkt). Sections are counted from 0.
  [pages-changed (-> bytes? (listof section/c) (-> page? page?) (or/c string? bytes?))]
  [section-break-added (-> bytes? exact-nonnegative-integer? symbol? (or/c string? bytes?))]
  [section-break-removed (-> bytes? section/c (or/c string? bytes?))]
  [page-break-added (-> bytes? exact-nonnegative-integer? track/c (or/c string? bytes?))]
  [story-changed (-> bytes? section/c symbol? symbol? string? (or/c string? bytes?))]
  [first-page-changed (-> bytes? section/c boolean? (or/c string? bytes?))]
  [stories-separated (-> bytes? section/c (or/c string? bytes?))]
  ;; A picture from a file's bytes at a place of the text. about: what it shows, in words.
  [picture-added (-> bytes? exact-nonnegative-integer? bytes? string? track/c (or/c string? bytes?))]
  ;; wide: in pixels; the picture at the place keeps its shape. / about: "" for nothing.
  [picture-width-changed (-> bytes? exact-nonnegative-integer? (and/c rational? (>/c 0)) (or/c string? bytes?))]
  [picture-description-changed (-> bytes? exact-nonnegative-integer? string? (or/c string? bytes?))]
  ;; A picture from a file's bytes, such as a logo, before the words of a header or footer.
  [story-picture-added (-> bytes? section/c symbol? symbol? bytes? (or/c string? bytes?))]
  ;; The one there: (list width height words), in pixels, each or #f. And as for a picture in the text.
  [story-picture (-> bytes? section/c symbol? symbol? (or/c #f list?))]
  [story-picture-width-changed (-> bytes? section/c symbol? symbol? (and/c rational? (>/c 0)) (or/c string? bytes?))]
  [story-picture-description-changed (-> bytes? section/c symbol? symbol? string? (or/c string? bytes?))]
  ;; The number that the first page of a section has. #f: they go on from the section before.
  [page-start-changed (-> bytes? section/c (or/c #f exact-nonnegative-integer?) (or/c string? bytes?))]
  [page-numbers-added (-> bytes? section/c (or/c string? bytes?))]
  [signatures-added (-> bytes? exact-nonnegative-integer? (non-empty-listof string?) track/c (or/c string? bytes?))]
  ;; For somebody else: nothing that is only for the people who wrote it. keep: the tracked changes, or these and the comments, or neither, so that the changes are
  ;; accepted. -> the file, what is no longer in it, and what still is and may matter; or why not, in words for the person
  [docx-for-sending (-> bytes? (or/c 'neither 'changes 'changes-and-comments) (or/c string? (list/c bytes? (listof string?) (listof string?))))]
  ;; What its author restricted, for the commands that take it away: #f for nothing, or whether a password is needed. / A copy without that, or in words why not.
  ;; password: #f when none is needed. Where every change was to be tracked, tracking stays on in the copy, and the second is what is to be said of it, or #f.
  [restriction-of (-> bytes? (or/c #f 'free 'password))]
  [asks-for-tracking? (-> bytes? boolean?)]      ; whether its author restricted it to tracked changes
  [without-restriction (-> bytes? (or/c #f string?) (or/c string? (list/c bytes? (or/c #f string?))))]
  [time-stamp (-> string?)]))
