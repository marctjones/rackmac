#lang racket/base
;; Whether a note is a deck of slides (docs/SLIDES.md, "Slides from Markdown"), for the slides part, by rackmac/slides. It is asked of every note, at each change. What makes the slides
;; (markdown-slides.rkt) is loaded when the first note is one (late.rkt).
(require racket/contract/base racket/path
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-kernel/part/text.rkt" document-text rope->string [document? text?])
         "elsewhere.rkt" "late.rkt" "slides-read.rkt")
(require-late "../rackmac-mdslides/main.rkt" markdown-deck-mode)
(require-late "markdown-slides.rkt" deck-slides-read deck-slides-file)
(provide
 (contract-out
  ;; #f for a note that is no deck, or a sentence that says why there are no slides. Each slide's attrs say 'from, where its text starts in the note.
  [note-slides (-> document-record? (or/c #f string? slides-read?))]
  ;; What gives, on a thread of the caller's, the .pptx file of the note, and sentences about what is not in it; or a sentence that says why there is none.
  [note-slides-file (-> context? (-> (or/c string? (cons/c bytes? (listof string?)))))]
  [note-title (-> context? (or/c #f string?))]          ; the name of its file without the ending; #f for one that is in no file
  ;; The text with what makes it a deck at its start: an edit (list from to words), or #f when it is one.
  [deck-edit (-> string? (or/c #f (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]))

;; Most notes are none, and their text is not even parsed.
(define front #px"^\ufeff?---[ \t]*\r?\n(.*?\r?\n)??(?:---|\\.\\.\\.)[ \t]*(?:\r?\n|$)")
(define (front-matter text) (regexp-match-positions front text))
(define (may-be-deck? text)
  (define its (front-matter text))
  (and its (cadr its) (regexp-match? #px"(?m:^(?:marp|slides|slide-level)[ \t]*:)" (substring text (caadr its) (cdadr its)))))
(define (makes-slides? record)
  (define value (document-record-value record))
  (and (text? value) (elsewhere 'read-deck (lambda () (may-be-deck? (rope->string (document-text value)))))))

(define note-slides (kernels-own (lambda (record) (let ([its (makes-slides? record)]) (if (eq? its #t) (deck-slides-read record) its)))))
(define (note-slides-file ctx)
  (define record (context-record ctx))
  (kernels-own (lambda () (let ([its (makes-slides? record)]) (or (if (eq? its #t) (deck-slides-file record) its) "This note has no slides.")))))
(define (note-title ctx)
  (define path (document-record-source (context-record ctx)))
  (and (path? path) (path->string (path-replace-extension (file-name-from-path path) #""))))

(define (deck-edit text)
  (define its (front-matter text))
  (define break (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
  (cond
    [(and (may-be-deck? text) (markdown-deck-mode text)) #f]
    ;; one that says `slides: false`, or the like, says yes instead
    [(and its (cadr its) (regexp-match-positions #px"(?m:^slides[ \t]*:[^\r\n]*)" text (caadr its) (cdadr its))) => (lambda (m) (list (caar m) (cdar m) "slides: true"))]
    [its (define at (if (cadr its) (cdadr its) (cdar (regexp-match-positions #rx"^[^\n]*\n" text)))) (list at at (string-append "slides: true" break))]
    [else (list 0 0 (string-append "---" break "slides: true" break "---" break break))]))
