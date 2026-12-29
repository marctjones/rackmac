#lang racket/base
;; `(require rackmac/docx)` in a part, which takes no grant: a .docx as bytes, to a text and its properties and back. Nothing here reads
;; or writes a file. What the properties are is at the top of rackmac-docx/text.rkt. An OpenDocument text, .odt, and an .rtf file become a .docx document in memory, on
;; which all of this works, and which goes back into them (docs/OPEN-DOCUMENT.md, section 5, and docs/RTF.md).
(require racket/contract/base (only-in racket/list first fourth second third) (only-in racket/math exact-ceiling) "../rackmac-docx/main.rkt" (only-in "../rally/rally/draw.rkt" current-picture-limit draw-image-scaled! picture? read-picture render-picture)
         (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-kernel/part/text.rkt" document-properties [document-text document-rope] property-set->list rope->string) "photo.rkt" (only-in "shown-picture.rkt" draw-shown! picture-extent read-shown shown-picture-height shown-picture-width) (only-in "../rackmac-svg/main.rkt" looks-like-drawing?) "typed-address.rkt" "word-drawing.rkt" "word-languages.rkt" "word-pages.rkt" "word-places.rkt"
         (only-in "../rackmac-docx/drawings.rkt" data->drawing) "../rackmac-docx/made-of.rkt" "../rackmac-odf/main.rkt" "../rackmac-rtf/main.rkt" (only-in "chosen.rkt" [tell-person! say-what-is-left!]) (only-in "../rackmac-sheets/chart.rkt" chart-of-bytes chart-words) "chart-paint.rkt" "elsewhere.rkt")
(define track/c (or/c #f (list/c string? string?)))
(define section/c exact-nonnegative-integer?)
(define other-format/c (or/c 'odt 'rtf))
(provide
 (struct-out page) pages-in paper-sections-in sections-in section-at (struct-out word-section) (struct-out paper) papers paper-type
 typed-address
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

(define (new-docx) (plain-docx-bytes ""))
(define text->docx plain-docx-bytes)
(define docx-alone word-alone)
(define (left-out-alone bytes)
  (define n (word-alone-leaves-out bytes))
  (and (positive? n) (if (= n 1) "a shape, chart or other object that a .docx file cannot have from here" (format "~a shapes, charts or other objects that a .docx file cannot have from here" n))))
;; The other formats. name: as a sentence has it. read: file -> .docx document in memory. write: that one -> file. empty: -> file
(struct other (name read write empty) #:constructor-name make-other #:omit-define-syntaxes)
(define others
  (hasheq 'odt (make-other "an OpenDocument text" odt->word word->odt (lambda () (empty-odf-bytes 'text)))
          'rtf (make-other "an .rtf file" rtf->word word->rtf empty-rtf-bytes)))
(define (format-named format) (hash-ref others format))
(define made-of-format original-kind)
(define (format-of-file bytes)
  (define start (subbytes bytes 0 (min 100 (bytes-length bytes))))
  (cond [(regexp-match? #rx#"^PK.*mimetypeapplication/vnd.oasis.opendocument.text" start) 'odt] [(regexp-match? #px#"^\\s*\\{\\\\rtf" start) 'rtf] [else #f]))
(define (new-in-format format) ((other-empty (format-named format))))
(define (other-format->docx format bytes)
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: ~a was not read: ~a" (other-name (format-named format)) (exn-message e))
                               "This file cannot be read. It is damaged.")])
    ((other-read (format-named format)) bytes)))
(define (docx->other-format bytes)
  (define its (format-named (original-kind bytes)))
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: ~a was not written: ~a" (other-name its) (exn-message e))
                               (format "This change cannot be saved in ~a. Undo it, or choose Open a Copy as .docx and save that." (other-name its)))])
    ((other-write its) bytes)))
;; Now, as Word writes it for a comment or a change: the time where the person is, though it ends as one of Greenwich would.
(define (time-stamp)
  (define d (seconds->date (current-seconds)))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (string->immutable-string
   (format "~a-~a-~aT~a:~a:~aZ" (date-year d) (two (date-month d)) (two (date-day d)) (two (date-hour d)) (two (date-minute d)) (two (date-second d)))))

(define (docx-for-sending bytes keep)
  (with-handlers ([exn:fail:user? (lambda (e) (sentence (exn-message e)))]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a copy to send was not made: ~a" (exn-message e))
                               "A copy to send cannot be made of this document.")])
    (define-values (d gone left) (docx-to-send (open-docx bytes) #:changes (if (eq? keep 'neither) 'accept 'keep) #:comments? (eq? keep 'changes-and-comments)))
    (list (docx->bytes d) gone left)))

;; A signature is no restriction: it is broken by any change, whoever makes it.
(define (restriction-of bytes)
  (define its (docx-protection (open-docx bytes)))
  (cond [(or (protection-signed? its) (not (or (protection-enforced? its) (protection-marked-final? its) (protection-recommend-read-only? its)))) #f]
        [(protection-password? its) 'password]
        [else 'free]))
(define (asks-for-tracking? bytes) (tracked-only? (docx-protection (open-docx bytes))))
(define (without-restriction bytes password)
  (define d (open-docx bytes))
  (define its (docx-protection d))
  (define opened (or (not (protection-password? its)) (and password (protection-opened-by? d password))))
  (case opened
    [(#f) "This is not the password of the restriction."]
    [(unknown) "Rackmac cannot check the password of this restriction. Take the restriction away in Word."]
    [else
     (define tracked? (and (protection-enforced? its) (equal? (protection-edit its) "trackedChanges")))
     (list (docx->bytes (open-docx (docx->package d #:parts (remove-protection-parts d #:track-revisions (if tracked? 'on 'keep))))) (and tracked? override-warning))]))

(define (style-looks bytes) (docx-style-looks (definitions-of bytes)))
(define (list-look bytes id level) (docx-list-look (definitions-of bytes) id level))
(define (list-kind bytes id level) (docx-list-kind (definitions-of bytes) id level))
(define (bullets-of bytes) (docx-bullets (definitions-of bytes)))
(define (write-docx bytes text settings)
  (told cannot-write exn-message (lambda () (docx->bytes (as-it-is (open-docx (or bytes (new-docx))) text settings)))))
;; The document with this text, and with the headers, footers and notes that the settings have, each only where it is another.
(define (as-it-is d text settings)
  (define edges (or (for/first ([s (in-list settings)] #:when (and (eq? (third s) 'word-edges) (= (second s) (string-length text)))) (fourth s)) (hash)))
  (define-values (names texts)
    (for/fold ([names (hasheqv)] [texts (hasheqv)]) ([s (in-list settings)])
      (case (third s) [(foot) (values (hash-set names (first s) (fourth s)) texts)] [(word-note) (values names (hash-set texts (first s) (fourth s)))] [else (values names texts)])))
  (define (as-text its) (word-text (car its) (cdr its)))
  (define notes (for*/hash ([(at name) (in-hash names)] [its (in-value (hash-ref texts at #f))] #:when its) (values name (as-text its))))
  (define with-edges (for/fold ([d d]) ([(name its) (in-hash edges)]) (with-story-text d name (as-text its))))
  (docx-with-text (with-footnote-texts with-edges notes) (word-text text settings)))
;; What work gives, or in words for the person why it could not. why: of what the libraries say for the person; failure: for the log, and for the person, when it is anything else.
(define (told failure why work)
  (with-handlers ([exn:fail:user? why]
                  [exn:fail? (lambda (e) (log-warning "rackmac: ~a: ~a" (car failure) (exn-message e)) (cdr failure))])
    (work)))
(define (sentence-of e) (sentence (exn-message e)))
(define cannot-write '("a .docx was not written" . "This change cannot be saved in the .docx file. Undo it, or save the text in another format."))
(define cannot-change '("a .docx was not changed" . "This cannot be done in this document."))
(define (read-docx bytes)
  (with-handlers ([exn:fail:user? (lambda (e) (sentence (exn-message e)))]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a .docx was not read: ~a" (exn-message e))
                               "This file cannot be read. It is damaged, or it is not a .docx file.")])
    (text-of bytes (open-docx bytes))))
;; What the document d of these bytes says.
(define (text-of bytes d)
  (define t (docx->text d))
  (note-file! bytes d)
  (note-pages! bytes t)
  (cons (word-text-string t) (with-footnotes (word-text-settings t) (lambda () (docx-footnotes d)))))
;; The mark of a footnote has its text too, as 'word-note: (cons string settings).
(define (with-footnotes settings read)
  (define marks (filter (lambda (s) (eq? (third s) 'foot)) settings))
  (define notes (if (null? marks) (hash) (read)))
  (append (for*/list ([m (in-list marks)] [t (in-value (hash-ref notes (fourth m) #f))] #:when t) (list (first m) (second m) 'word-note (cons (word-text-string t) (word-text-settings t)))) settings))

;; Changes that either of them has tracked count as accepted.
(define (docx-compared earlier later author)
  (with-handlers ([exn:fail:user? (lambda (e) (sentence (exn-message e)))]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: two .docx were not compared: ~a" (exn-message e))
                               "These documents cannot be compared. One of them is damaged, or it is not a .docx file.")])
    (define (as-docx bytes) (let ([format (format-of-file bytes)]) (if format ((other-read (format-named format)) bytes) bytes)))
    (word-alone (docx->bytes (without-leftovers (compare-docx (as-docx earlier) later #:author author #:date (time-stamp)))))))

;; change: document -> document
(define (remade bytes change)
  (told cannot-change sentence-of
        (lambda ()
          (define new (docx->bytes (without-leftovers (change (open-docx bytes)))))
          (check-other-format new)
          new)))
;; What a file in another format cannot have is said now, and not when it is saved.
(define (check-other-format bytes) (let ([format (original-kind bytes)]) (when format ((other-write (format-named format)) bytes))))
(define (reference-added bytes at target track) (remade bytes (lambda (d) (with-reference d at target track))))
(define (changes-answered bytes stretches accept?) (remade bytes (lambda (d) (with-changes-answered d stretches accept?))))
;; Away from the threads that the window and the commands run on, since the whole of a long document is written and read for it. Whoever asks waits, so that nothing
;; else changes the document meanwhile, and Stop ends it. The parts of the document are kept from one step to the next, so that none is read again that is as it was.
(define all-changes-answered
  (kernels-own
   (lambda (file text settings accept?)
     (elsewhere 'answer-changes
       (lambda ()
         (define written (told cannot-write exn-message (lambda () (read-again (as-it-is (open-docx file) text settings)))))
         (if (string? written)
             written
             (told cannot-change sentence-of
                   (lambda ()
                     (cond
                       [(changes-in? written)
                        (define new (read-again (without-leftovers (with-all-answered written (if accept? 'accept 'reject)))))
                        (define bytes (bytes->immutable-bytes (docx->bytes new)))
                        (check-other-format bytes)
                        (list bytes (text-of bytes new) (changes-in? new))]
                       [else "There are no tracked changes in this document."])))))))))
;; The document as whoever opens its file has it.
(define (read-again d) (open-docx (docx->package d)))
(define (say-changes-left!) (say-what-is-left! "Some tracked changes are left that Rackmac cannot answer, such as of single cells in a table. The others are answered."))
(define (footnote-added bytes at words track) (remade bytes (lambda (d) (with-footnote d at words track))))
(define (note-changed bytes at words) (remade bytes (lambda (d) (with-note-changed d at words))))
(define (contents-added bytes at depth) (remade bytes (lambda (d) (with-contents d at depth))))
(define (contents-removed bytes) (remade bytes without-contents))
(define (pages-changed bytes which change) (remade bytes (lambda (d) (with-pages d which change))))
(define (section-break-added bytes at start) (remade bytes (lambda (d) (with-section-break d at start))))
(define (section-break-removed bytes section) (remade bytes (lambda (d) (without-section-break d section))))
(define (page-break-added bytes at track) (remade bytes (lambda (d) (with-page-break d at track))))
(define (story-changed bytes section kind type words) (remade bytes (lambda (d) (with-story d section kind type words))))
(define (first-page-changed bytes section on?) (remade bytes (lambda (d) (with-first-page d section on?))))
(define (stories-separated bytes section) (remade bytes (lambda (d) (with-own-stories d section))))
(define (picture-added bytes at picture about track) (with-upright bytes picture (lambda (d upright extent) (with-picture d at upright extent about track))))
(define (picture-width-changed bytes at wide) (remade bytes (lambda (d) (with-picture-width d at wide))))
(define (picture-description-changed bytes at about) (remade bytes (lambda (d) (with-picture-description d at about))))
(define (story-picture-added bytes section kind type picture) (with-upright bytes picture (lambda (d upright extent) (with-story-picture d section kind type upright extent))))
;; change: document, the bytes of the picture as it is to stand, how wide and high -> document
(define (with-upright bytes picture change)
  (define upright (with-handlers ([exn:fail:user? exn-message]) (picture-upright picture)))
  (define extent (and (bytes? upright) (with-handlers ([exn:fail:user? exn-message]) (picture-extent upright))))
  (cond [(string? upright) upright]
        [(string? extent) extent]
        [(not extent) "This file is not a picture that Rackmac can put in a document: PNG, JPEG, GIF or BMP."]
        [else (remade bytes (lambda (d) (change d upright extent)))]))
(define (story-picture bytes section kind type) (docx-story-picture (open-docx bytes) section kind type))
(define (story-picture-width-changed bytes section kind type wide) (remade bytes (lambda (d) (with-story-picture-width d section kind type wide))))
(define (story-picture-description-changed bytes section kind type about) (remade bytes (lambda (d) (with-story-picture-description d section kind type about))))
(define (page-start-changed bytes section n) (remade bytes (lambda (d) (with-page-start d section n))))
(define (page-numbers-added bytes section) (remade bytes (lambda (d) (with-page-numbers d section))))
(define (signatures-added bytes at parties track) (remade bytes (lambda (d) (with-signatures d at parties track))))
;; Cross-references and tables of contents. Those are made and not written by anybody, so they change also while changes are tracked, as no change of a person's.
(define (references-updated bytes track)
  (remade bytes
          (lambda (d)
            (define-values (with-references references missing) (with-references-updated d track))
            (define-values (new tables shown-only) (with-contents-updated with-references))
            (define left (+ missing shown-only))
            (when (zero? (+ references tables))
              (raise-user-error
               (cond [(zero? left) "Everything is up to date."]
                     [else (string-append (sentences missing "cross-reference is to a place that is gone, or cannot be brought up to date here." "cross-references are to places that are gone, or cannot be brought up to date here.")
                                          (sentences shown-only "table of contents can only be brought up to date in Word." "tables of contents can only be brought up to date in Word.")
                                          "Everything else is up to date.")])))
            new)))

;; What the command would do is found in the document as it would be saved, so that a mark never says anything else than the command. Those of the last documents that were
;; asked about are kept, as the marks and the panel ask for the same ones.
(define known-old (make-weak-hasheq))
(define old-references-in
  (kernels-own
   (lambda (document)
     (define settings (property-set->list (document-properties document)))
     (define (refers? s) (and (eq? (third s) 'word-field) (regexp-match? #px"^\\s*(?i:REF|PAGEREF|SEQ)\\s" (fourth s))))
     (define file (file-of document))
     (cond
       [(hash-ref known-old document #f)]
       [(not (and file (ormap refers? settings))) '()]
       [else
        (define text (word-text (rope->string (document-rope document)) settings))
        (define its (elsewhere 'old-references (lambda () (old-references (docx-with-text (open-docx file) text)))))
        (define found (if (string? its) '() its))
        (hash-set! known-old document found)
        found]))))

(define (sentences n one several) (cond [(zero? n) ""] [(= n 1) (string-append "One " one " ")] [else (format "~a ~a " n several)]))

;; Without the name of the procedure that Racket puts before a message.
(define (sentence message)
  (define s (regexp-replace #px"^[a-z][a-z>-]*: " message ""))
  (string-append (string-upcase (substring s 0 (min 1 (string-length s)))) (substring s (min 1 (string-length s))) (if (regexp-match? #rx"[.]$" s) "" ".")))

(define most-pixels 40000000)      ; four bytes each while it is read
;; A document gives a size in fractions of a pixel, and a picture has whole ones.
(define (whole-up v) (max 1 (exact-ceiling v)))
;; As the kernel, since a large photo takes more memory for a moment than a part has.
(define picture-shown
  (kernels-own
   (lambda (bytes its-width its-height scale)
     (define-values (width height) (values (whole-up its-width) (whole-up its-height)))
     (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a picture was not read: ~a" (exn-message e)) #f)])
       (cond
         [(looks-like-drawing? bytes) (let ([shown (read-shown bytes)]) (render-picture width height #:scale scale (lambda (g) (draw-shown! g shown 0 0 width height))))]
         [else
          (define its (parameterize ([current-picture-limit most-pixels]) (read-picture bytes)))
          (and its (render-picture width height #:scale scale (lambda (g) (draw-image-scaled! g its 0 0 width height))))])))))
;; What cannot be drawn keeps its name in the text.
(define drawing-shown
  (kernels-own
   (lambda (its widest tallest scale)
     (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a drawing in a .docx was not drawn: ~a" (exn-message e)) #f)])
       (draw-word-drawing (data->drawing its) widest tallest scale #:picture-of picture-whole)))))
;; A picture in a drawing, #f when it cannot be read. One that is made of lines and shapes is painted for the width that it shows at, in points.
(define (picture-whole bytes wide)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a picture in a drawing was not read: ~a" (exn-message e)) #f)])
    (cond
      [(looks-like-drawing? bytes)
       (define shown (read-shown bytes))
       (define w (max 1 (min 4000 (whole-up (* 4/3 wide)))))
       (define h (max 1 (min 4000 (whole-up (* w (/ (shown-picture-height shown) (shown-picture-width shown)))))))
       (render-picture w h #:scale 2 (lambda (g) (draw-shown! g shown 0 0 w h)))]
      [else (parameterize ([current-picture-limit most-pixels]) (read-picture bytes))])))
;; On white, as on the page that it was made for, whatever the theme is.
(define chart-shown
  (kernels-own
   (lambda (chart theme own its-width its-height scale unit)
     (define-values (width height) (values (whole-up its-width) (whole-up its-height)))
     (define its (chart-of-bytes chart theme own))
     (cons (and (not (string? its)) (render-picture width height #:scale scale (lambda (g) (paint-chart! g its 0 0 width height #:unit unit #:ground "#ffffff"))))
           (chart-words its)))))
