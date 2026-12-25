#lang rackmac/part
;; A Word document as a file and back, and what is done to the file itself.
(require racket/list racket/string rackmac/docx rackmac/old-office rackmac/shell rackmac/text "format.rkt" "tracked.rkt" "typing.rkt")
(provide decode encode decode-open-text encode-open-text open-word-copy! remake! remade put-in-place! untracked! tracked place-for go-to!)

;; The text also says which file it is from, in 'word-file on all of it: its styles and lists are looked up there, and what is saved is that file with what was
;; changed since. 'word-open-text says that this file was made of an OpenDocument text. Typing never takes away the last break of a text, so it is always found.
(define (decode bytes)
  (define file (bytes->immutable-bytes bytes))
  (define read (read-docx file))
  (cond [(string? read) read]
        [else (define (of-all key value) (list 0 (string-length (car read)) key value))
              (make-document (string->rope (car read)) (cons (of-all 'word-file file) (append (if (of-open-text? file) (list (of-all 'word-open-text #t)) '()) (cdr read))))]))
(define (encode document)
  (define settings (property-set->list (document-properties document)))
  (write-docx (for/first ([s (in-list settings)] #:when (eq? (third s) 'word-file)) (fourth s)) (rope->string (document-text document)) settings))

(define (decode-open-text bytes)
  (define file (open-text->docx bytes))
  (if (string? file) file (decode file)))
(define (encode-open-text document)
  (define file (encode document))
  (if (string? file) (string-replace file "the Word document" "this document") (docx->open-text file)))
(define (open-word-copy! ctx)
  (define file (encode (context-value ctx)))
  (when (string? file) (error file))
  (void (run-named-command 'open-copy ctx (copy-name ctx ".docx") (docx-alone file))))

;; For what the text cannot say by itself, such as a field or a footnote: it is done to the file, and the text is read from that anew. One step of undo, which
;; also brings back the file as it was. change: the bytes -> new ones, or in words for the person why not.
(define (remake! ctx label change) (put-in-place! ctx label (remade (context-value ctx) change)))
(define (remade document change)
  (define (or-told v) (if (string? v) (error v) v))
  (or-told (decode (or-told (change (or-told (encode document)))))))
(define (put-in-place! ctx label new) (commit-structure! ctx label (document-difference (context-value ctx) new)))

;; What is only in the file, such as the words of a note, a table of contents or a header, has no tracked changes here.
(define (untracked! ctx) (when (tracking? (context-value ctx)) (error "This cannot be tracked. Turn off Track Changes to do it.")))

(define (tracked ctx) (and (tracking? (context-value ctx)) (stamp ctx)))

;; Where something is put in: the caret, or the end of what is selected, when words could be typed there.
(define (place-for ctx)
  (define document (context-value ctx))
  (define at (second (context-selection ctx)))
  (define end (paragraph-end document at))
  (unless (and (changeable? document end) (null? (filter (lambda (f) (and (memq (third f) '(word-field deleted)) (< (first f) at (second f)))) (property-set-in (document-properties document) (max 0 (sub1 at)) (add1 at)))))
    (error "Nothing can be put in here."))
  at)
(define (go-to! ctx title place) (void (run-named-command 'go-to-heading ctx (outline-entry 1 title place))))
