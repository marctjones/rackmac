#lang rackmac/part
;; Word documents (docs/WORD-EDITOR.md). A .docx opens as a formatted text and is edited as one. What is saved is the file it came from,
;; with the paragraphs that were changed.
(require racket/list racket/string rackmac/docx rackmac/shell rackmac/text "change-commands.rkt" "comment-commands.rkt" "compare-commands.rkt" "file.rkt" "format.rkt" "layout-commands.rkt" "link-commands.rkt" "look.rkt" "paragraphs.rkt" "reference-commands.rkt" "table-commands.rkt" "to-read.rkt" "typing.rkt")
(provide start)

(define (start _grants)
  (register! 'document-kind 'word
             (make-text-kind 'word #:files '("*.docx") #:empty (decode (new-docx))
                             #:doc "A Word document: paragraphs, tables and what is in them, formatted."
                             #:decode decode #:encode (lambda (document _file) (encode document))))
  (define here (in-kind 'word))
  (register! 'change-filter 'word-typing typed #:scope here
             #:doc "Gives new text the look of what is round it, and leaves what could not be saved as it is.")
  (add-commands! here)
  (add-paragraph-commands! here)
  (add-link-commands! here)
  (add-table-commands! here)
  (add-comment-commands! here)
  (add-change-commands! here)
  (add-compare-commands! here)
  (add-layout-commands! here)
  (add-reference-commands! here)
  (register! 'derived 'word-look (derived word-look 40) #:scope here #:doc "How a Word document looks: fonts, sizes, colours, numbers.")
  (register! 'derived 'word-numbers (derived word-numbers 40) #:scope here #:doc "The numbers and bullets of a Word document.")
  (register! 'derived 'word-pictures (derived word-pictures 40) #:scope here #:doc "The pictures of a Word document.")
  (register! 'text-decorations 'word (lambda (record) (filter values (list (its 'word-look record) (its 'word-numbers record) (its 'word-pictures record)))) #:scope here)
  (register! 'derived 'word-headings (derived headings 40) #:scope here #:doc "The headings of a Word document.")
  (register! 'text-outline 'word (lambda (record) (map (lambda (h) (apply outline-entry h)) (or (its 'word-headings record) '()))) #:scope here)
  (register! 'derived 'word-notes (derived notes 40) #:scope here #:doc "The comments, notes and tracked changes of a Word document.")
  (register! 'text-notes 'word (lambda (record) (map (lambda (n) (apply margin-note n)) (or (its 'word-notes record) '()))) #:scope here)
  (register! 'text-links 'word link-in #:scope here)
  (add-texts-to-read!))

(define (its name record) (hash-ref (document-record-derived record) name #f))

(define (link-in record place)
  (define document (document-record-value record))
  (define p (link-of document place))
  (define heading (and p (heading-of-entry document place)))
  (define words (and p (rope-ref-string (document-text document) (first p) (second p))))
  (cond [heading (command-link (first p) (second p) words (second heading) 'word-go-to-entry (list place))]
        [else (and p (document-link (first p) (second p) (fourth p) words))]))
