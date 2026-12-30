#lang racket/base
;; What docx.rkt offers to parts, done: there are the contracts, and what is said of each. It is loaded when the first document needs it.
(require racket/contract/base (only-in racket/list first fourth second third) (only-in racket/math exact-ceiling) "../rackmac-docx/main.rkt" (only-in "../rally/rally/draw.rkt" current-picture-limit draw-image-scaled! picture? read-picture render-picture)
         (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-kernel/part/text.rkt" document-properties [document-text document-rope] property-set->list rope->string) "photo.rkt" (only-in "shown-picture.rkt" draw-shown! picture-extent read-shown shown-picture-height shown-picture-width) (only-in "../rackmac-svg/main.rkt" looks-like-drawing?) "typed-address.rkt" "word-drawing.rkt" "word-languages.rkt" "word-pages.rkt" "word-places.rkt"
         (only-in "../rackmac-docx/drawings.rkt" data->drawing) "../rackmac-docx/made-of.rkt" (only-in "chosen.rkt" [tell-person! say-what-is-left!]) (only-in "../rackmac-sheets/chart.rkt" chart-of-bytes chart-words) "chart-paint.rkt" "elsewhere.rkt" "late.rkt")
(require-late "../rackmac-odf/main.rkt" empty-odf-bytes odt->word word->odt)
(require-late "../rackmac-rtf/main.rkt" empty-rtf-bytes rtf->word word->rtf)
(provide read-docx write-docx picture-shown chart-shown drawing-shown note-label style-looks list-look list-kind bullets-of new-docx text->docx
         other-format->docx docx->other-format made-of-format format-of-file new-in-format left-out-alone docx-alone docx-compared reference-added
         old-references-in references-updated footnote-added note-changed contents-added contents-removed changes-answered all-changes-answered
         say-changes-left! pages-changed section-break-added section-break-removed page-break-added story-changed first-page-changed stories-separated
         picture-added picture-width-changed picture-description-changed story-picture-added story-picture story-picture-width-changed
         story-picture-description-changed page-start-changed page-numbers-added signatures-added docx-for-sending restriction-of asks-for-tracking? without-restriction
         time-stamp)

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
(define docx->other-format
  (kernels-own
   (lambda (bytes)
     (define its (format-named (original-kind bytes)))
     (with-handlers ([exn:fail:user? exn-message]
                     [exn:fail? (lambda (e)
                                  (log-warning "rackmac: ~a was not written: ~a" (other-name its) (exn-message e))
                                  (format "This change cannot be saved in ~a. Undo it, or choose Open a Copy as .docx and save that." (other-name its)))])
       (written-elsewhere 'write-text-document (lambda () ((other-write its) bytes)))))))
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
(define write-docx
  (kernels-own
   (lambda (bytes text settings)
     (written-elsewhere 'write-docx
       (lambda () (told cannot-write exn-message (lambda () (docx->bytes (as-it-is (opened-to-write (or bytes (new-docx))) text settings)))))))))
;; The file that a document was read from, for as long as somebody has these very bytes. A document that is typed in is written every few seconds, as a copy of the unsaved
;; work, always from this file. Reading it each time made as much garbage as all the rest, and every quarter of a minute the program stood still while that was collected.
(define opened (make-ephemeron-hasheq))
(define (opened-to-write bytes)
  (or (hash-ref opened bytes #f)
      (let ([d (open-docx bytes #:read-before? #t)]) (hash-set! opened bytes d) d)))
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
(define known-old (make-ephemeron-hasheq))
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
;; As the kernel, since a large photo takes more memory for a moment than a part has. A photo is read on a processor of its own: it takes some 20 ms that nothing
;; interrupts, and the letters typed right after a document with ten of them was opened waited for all ten (#1085).
(define picture-shown
  (kernels-own
   (lambda (bytes its-width its-height scale)
     (define-values (width height) (values (whole-up its-width) (whole-up its-height)))
     (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a picture was not read: ~a" (exn-message e)) #f)])
       (cond
         [(looks-like-drawing? bytes) (let ([shown (read-shown bytes)]) (render-picture width height #:scale scale (lambda (g) (draw-shown! g shown 0 0 width height))))]
         [else
          ((if (equal? (getenv "WHICH") "old") (lambda (_name work) (work)) written-elsewhere) 'read-picture
                             (lambda ()
                               (define its (parameterize ([current-picture-limit most-pixels]) (read-picture bytes)))
                               (and its (render-picture width height #:scale scale (lambda (g) (draw-image-scaled! g its 0 0 width height))))))])))))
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
