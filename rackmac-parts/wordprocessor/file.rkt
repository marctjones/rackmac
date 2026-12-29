#lang rackmac/part
;; A .docx document as a file and back, and what is done to the file itself.
(require racket/list racket/string rackmac/docx rackmac/old-office rackmac/shell rackmac/text "format.rkt" "page-breaks.rkt" "tracked.rkt" "typing.rkt")
(provide prepare-to-send! sending-choices remove-restriction! remove-restriction-with! unforced! decode encode decode-other encode-other open-docx-copy! remake! remade all-answered put-in-place! untracked! tracked place-for go-to!)

;; The text also says which file it is from, in 'word-file on all of it: its styles and lists are looked up there, and what is saved is that file with what was
;; changed since. 'word-other-format says of a file in which other format this one was made, 'odt or 'rtf. Typing never takes away the last break of a text, so it is always found.
(define (decode bytes)
  (define file (bytes->immutable-bytes bytes))
  (define read (read-docx file))
  (if (string? read) read (document-of file read)))
;; read: what read-docx gives for the file
(define (document-of file read)
  (define (of-all key value) (list 0 (string-length (car read)) key value))
  (with-its-page-starts
   (make-document (string->rope (car read))
                  (cons (of-all 'word-file file) (append (let ([format (made-of-format file)]) (if format (list (of-all 'word-other-format format)) '())) (cdr read))))))
(define (encode document) (with-its-file document write-docx))
;; use: is given the file, the text and the settings
(define (with-its-file document use)
  (define settings (property-set->list (document-properties document)))
  (use (for/first ([s (in-list settings)] #:when (eq? (third s) 'word-file)) (fourth s)) (rope->string (document-text document)) settings))

(define ((decode-other format) bytes)
  (define file (other-format->docx format bytes))
  (if (string? file) file (decode file)))
(define (encode-other document)
  (define file (encode document))
  (if (string? file) (string-replace file "the .docx file" "this document") (docx->other-format file)))
(define (open-docx-copy! ctx)
  (define file (its-file ctx))
  (define left (left-out-alone file))
  (define-values (name copy) (values (copy-name ctx ".docx") (docx-alone file)))
  (void (if left
            (run-named-command 'open-copy ctx name copy #f (string->immutable-string (format "This copy is without ~a." left)))
            (run-named-command 'open-copy ctx name copy))))

;; A copy for somebody else.

(define for-sending '(("The finished text, without changes and comments" . neither) ("The tracked changes, without comments" . changes) ("The tracked changes and the comments" . changes-and-comments)))
(define sending-choices (map car for-sending))
(define (prepare-to-send! ctx which)
  (define file (encode (context-value ctx)))
  (when (string? file) (error file))
  (define made (docx-for-sending (docx-alone file) (cdr (assoc which for-sending))))
  (when (string? made) (error made))
  (define-values (gone left) (values (second made) (third made)))
  (define words
    (string-append (if (null? gone) "There was nothing to take out." (format "This copy is without ~a." (listed gone)))
                   (let ([lost (left-out-alone file)]) (if lost (format " It is also without ~a." lost) ""))
                   (if (null? left) "" (format " Still in it: ~a." (string-join left "; ")))
                   (if (and (eq? (cdr (assoc which for-sending)) 'neither) (asks-for-tracking? file))
                       " The author wanted every change to be tracked, and this copy does not show them."
                       "")
                   " Save it, and send that file."))
  (void (run-named-command 'open-copy ctx (copy-name ctx " to send.docx") (first made) #f (string->immutable-string words))))
(define (listed all) (if (null? (rest all)) (first all) (format "~a; and ~a" (string-join (drop-right all 1) "; ") (last all))))

;; A copy without what its author restricted. The document itself keeps it.
(define (its-file ctx) (let ([file (encode (context-value ctx))]) (if (string? file) (error file) file)))
(define (remove-restriction! ctx)
  (define file (its-file ctx))
  (case (restriction-of file)
    [(#f) (error "There is no restriction on this document that can be removed.")]
    [(password) (make-invocation 'wordprocessor-remove-restriction-with ctx)]      ; one that comes after this can ask the person
    [else (open-unrestricted! ctx file #f)]))
(define (remove-restriction-with! ctx password)
  (define file (its-file ctx))
  (unless (restriction-of file) (error "There is no restriction on this document that can be removed."))
  (open-unrestricted! ctx file password))
(define (open-unrestricted! ctx file password)
  (define made (without-restriction (docx-alone file) password))
  (when (string? made) (error made))
  (define words (string-append "This copy is without the restriction." (if (second made) (string-append " Track Changes is on. " (second made)) "")))
  (void (run-named-command 'open-copy ctx (copy-name ctx " without restriction.docx") (first made) #f (string->immutable-string words))))

;; For what the text cannot say by itself, such as a field or a footnote: it is done to the file, and the text is read from that anew. One step of undo, which
;; also brings back the file as it was. change: the bytes -> new ones, or in words for the person why not.
(define (remake! ctx label change) (put-in-place! ctx label (remade (context-value ctx) change)))
(define (remade document change)
  (define (or-told v) (if (string? v) (error v) v))
  (tracked-as document (or-told (decode (or-told (change (or-told (encode document))))))))
;; All tracked changes answered in every part of the file. -> the document, and whether some are left
(define (all-answered document accept?)
  (define made (with-its-file document (lambda (file text settings) (all-changes-answered file text settings accept?))))
  (when (string? made) (error made))
  (values (tracked-as document (document-of (first made) (second made))) (third made)))
(define (put-in-place! ctx label new) (commit-read! ctx label (document-difference (context-value ctx) new)))

;; What is only in the file, such as the words of a note, a table of contents or a header, has no tracked changes here.
(define (untracked! ctx)
  (define document (context-value ctx))
  (when (tracking-forced? ctx) (error "This cannot be tracked, and the author of this document wants every change to be tracked."))
  (when (tracking? document) (error "This cannot be tracked. Turn off Track Changes to do it.")))
(define (unforced! ctx)
  (when (tracking-forced? ctx) (error "The author of this document wants every change to be tracked. Remove Restriction, in the Review menu, makes a copy without that.")))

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
