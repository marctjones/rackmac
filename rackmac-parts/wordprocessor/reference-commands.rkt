#lang rackmac/part
;; The References menu of a .docx document: cross-references to headings and numbered paragraphs, a table of contents, and footnotes. In the file the first two are
;; fields of Word's, which say again what is in the document when they are brought up to date, here or in Word.
(require racket/list racket/string rackmac/docx rackmac/editor rackmac/shell rackmac/text "file.rkt" "format.rkt" "look.rkt" "tracked.rkt" "typing.rkt")
(provide add-reference-commands! old-reference-marks old-reference-notes)

(define (add-reference-commands! here)
  (register! 'menu 'wordprocessor-references (menu-title "Re&ferences" 27) #:scope here)
  (add-command! here 'wordprocessor-reference "Cross-&Reference\u2026" "Puts in the number of a numbered paragraph, or the words of a heading, and follows them when they change."
                refer! #f 10 10 #:menu 'wordprocessor-references #:arguments (list (make-argument 'place word-place-type #:prompt "Refer to")))
  (add-command! here 'wordprocessor-update-references "&Update References" "Brings every cross-reference and the table of contents up to date."
                (lambda (ctx) (remake! ctx "Update References" (lambda (bytes) (references-updated bytes (tracked ctx))))) #f 10 20 #:menu 'wordprocessor-references)
  (add-command! here 'wordprocessor-contents "Table of &Contents\u2026" "Puts in a list of the headings, in front of the paragraph here. Word adds the page numbers when it opens the file."
                contents! #f 20 10 #:menu 'wordprocessor-references
                #:arguments (list (make-argument 'levels (one-of-type "number of levels" depths) #:prompt "How many levels of headings" #:default (lambda (_ctx) "3"))))
  (add-command! here 'wordprocessor-remove-contents "Re&move Table of Contents" "Takes out the table of contents."
                (lambda (ctx) (untracked! ctx) (remake! ctx "Remove Table of Contents" contents-removed)) #f 20 20 #:menu #f)
  ;; for a click on an entry of the table: a link can only name a command of the part's own
  (register! 'command 'wordprocessor-go-to-entry
             (make-command 'wordprocessor-go-to-entry go-to-entry! #:title "Go to Heading of Entry" #:help "Puts the caret at the heading that the entry of the table of contents here is about."
                           #:arguments (list (make-argument 'position number-type #:optional? #t)) #:repeatable? #f
                           #:applies (lambda (ctx) (let ([s (context-selection ctx)]) (and s (heading-of-entry (context-value ctx) (first s)) #t))))
             #:scope here)
  (add-command! here 'wordprocessor-terms "&Defined Terms\u2026" "Lists the terms that this document defines and how often each is used, and goes to the definition of the one that is chosen."
                (lambda (ctx term) (go-to! ctx (word-term-words term) (car (first (word-term-definitions term))))) #f 40 10 #:menu 'wordprocessor-references
                #:arguments (list (make-argument 'term word-term-type #:prompt "Defined term")))
  (add-command! here 'wordprocessor-definition "&Go to Definition" "Goes to where the term here is defined." definition! #f 40 20 #:menu 'wordprocessor-references)
  (add-command! here 'wordprocessor-footnote "Insert &Footnote\u2026" "Puts a footnote at the caret." footnote! "Mod+Alt+F" 30 10 #:menu 'wordprocessor-references
                #:arguments (list (make-argument 'words string-type #:prompt "Footnote")))
  (add-command! here 'wordprocessor-edit-footnote "&Edit Footnote\u2026" "Changes the words of the footnote or endnote here." edit-note! #f 30 20 #:menu 'wordprocessor-references
                #:arguments (list (make-argument 'note margin-note-type #:from-subject? #t #:optional? #t)
                                  (make-argument 'words string-type #:prompt "Footnote" #:default (lambda (ctx) (let ([n (clicked-or-here ctx)]) (and n (second (third (third n))))))))))

(define (refer! ctx place)
  (define at (place-for ctx))
  (remake! ctx "Cross-Reference" (lambda (bytes) (reference-added bytes at (word-place-at place) (tracked ctx)))))

(define depths '("1" "2" "3" "4" "5" "6"))
(define (contents! ctx levels)
  (untracked! ctx)
  (define at (first (context-selection ctx)))
  (unless (changeable? (context-value ctx) (paragraph-end (context-value ctx) at)) (error "Nothing can be put in here."))
  (remake! ctx "Table of Contents" (lambda (bytes) (contents-added bytes at (string->number levels)))))
(define (go-to-entry! ctx position)
  (define heading (or (heading-of-entry (context-value ctx) (or position (first (context-selection ctx)))) (error "This is no entry of a table of contents.")))
  (go-to! ctx (second heading) (third heading)))

;; ---- references that are out of date --------------------------------------------------------------------

(define old-mark (text-style #:color 'error #:underline 'wavy))
(define (old-reference-marks document) (decoration-set (for/list ([o (in-list (old-references-in document))]) (style-range (first o) (second o) old-mark #:priority 3))))
;; As `notes` in look.rkt gives them.
(define (old-reference-notes document)
  (for/list ([o (in-list (old-references-in document))])
    (define says (string-append "\u201C" (string-normalize-spaces (rope-ref-string (document-text document) (first o) (second o))) "\u201D"))
    (if (third o)
        (list "Reference out of date" (string-append says " would now be \u201C" (third o) "\u201D. Update References changes it.") (first o) #f)
        (list "Reference to nothing" (string-append says " refers to something that is no longer in this document.") (first o) #f))))

;; ---- defined terms ---------------------------------------------------------------------------------------

(define (definition! ctx)
  (define terms (terms-in (context-value ctx)))
  (when (null? terms) (error "This document defines no terms: it has none in quotation marks that are said to mean something."))
  (define at (first (context-selection ctx)))
  (define its (findf (lambda (t) (for/or ([p (in-list (append (word-term-uses t) (word-term-definitions t)))]) (<= (car p) at (cdr p)))) terms))
  (unless its (error "The word here is not a term that this document defines."))
  (go-to! ctx (word-term-words its) (car (first (word-term-definitions its)))))

;; ---- footnotes -----------------------------------------------------------------------------------------

(define (said typed)
  (define s (string-trim (regexp-replace* #px"[\u0000-\u001f\uFFFC]" typed " ")))
  (when (string=? s "") (error "A footnote needs some words."))
  (string->immutable-string s))
(define (footnote! ctx typed)
  (define-values (at words) (values (place-for ctx) (said typed)))
  (remake! ctx "Footnote" (lambda (bytes) (footnote-added bytes at words (tracked ctx)))))

;; The note whose mark is at one of these places, as (list from to value).
(define (note-among document places)
  (for*/first ([at (in-list places)] #:when (< -1 at (rope-length (document-text document)))
               [v (in-value (hash-ref (property-set-at (document-properties document) at) 'word-object #f))] #:when (and v (memq (first v) '(footnote endnote))))
    (list at (add1 at) v)))
(define (note-here ctx) (let ([at (first (context-selection ctx))]) (note-among (context-value ctx) (list at (sub1 at)))))
(define (clicked-or-here ctx)
  (define row (context-focus ctx))
  (if (margin-note? row) (note-among (context-value ctx) (list (margin-note-position row))) (note-here ctx)))
(define (edit-note! ctx note typed)
  (untracked! ctx)
  (define its (if note (note-among (context-value ctx) (list (margin-note-position note))) (note-here ctx)))
  (unless its (error "There is no footnote here."))
  (define words (said typed))
  (remake! ctx "Edit Footnote" (lambda (bytes) (note-changed bytes (first its) words))))
