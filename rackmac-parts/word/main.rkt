#lang rackmac/part
;; Word documents (docs/WORD-EDITOR.md). For now they are read: a .docx opens as a formatted text that cannot be changed.
(require rackmac/docx rackmac/shell rackmac/text "look.rkt")
(provide start)

(define (start _grants)
  (register! 'document-kind 'word
             (make-text-kind 'word #:files '("*.docx") #:empty "\n" #:read-only? #t
                             #:doc "A Word document: paragraphs, tables and what is in them, formatted."
                             #:decode decode #:encode encode))
  (define here (in-kind 'word))
  (register! 'change-filter 'word-read-only (lambda (_change _value) #f) #:scope here
             #:doc "Refuses every change, since none could be saved yet.")
  (register! 'derived 'word-look (derived word-look 40) #:scope here #:doc "How a Word document looks: fonts, sizes, colours, numbers.")
  (register! 'derived 'word-pictures (derived word-pictures 40) #:scope here #:doc "The pictures of a Word document.")
  (register! 'text-decorations 'word (lambda (record) (filter values (list (its 'word-look record) (its 'word-pictures record)))) #:scope here)
  (register! 'derived 'word-headings (derived headings 40) #:scope here #:doc "The headings of a Word document.")
  (register! 'text-outline 'word (lambda (record) (map (lambda (h) (apply outline-entry h)) (or (its 'word-headings record) '()))) #:scope here)
  (register! 'derived 'word-notes (derived notes 40) #:scope here #:doc "The comments and notes of a Word document.")
  (register! 'text-notes 'word (lambda (record) (map (lambda (n) (apply margin-note n)) (or (its 'word-notes record) '()))) #:scope here))

(define (its name record) (hash-ref (document-record-derived record) name #f))

(define (decode bytes)
  (define read (read-docx bytes))
  (if (string? read) read (make-document (string->rope (car read)) (cdr read))))
;; A document that was read never comes here, as none can be changed.
(define (encode document file)
  (when file (error "Changes to a Word document cannot be saved yet."))
  (plain-docx (rope->string (document-text document))))
