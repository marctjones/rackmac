#lang rackmac/part
;; .doc files, which Word wrote before 2007 (docs/OLD-OFFICE.md), to read. Each is made into a .docx in memory, and its kind is a child of theirs: so all that shows a .docx
;; document shows it, and nothing changes it. The file itself is never written with anything but what it had.
(require racket/list rackmac/docx rackmac/old-office rackmac/shell rackmac/text)
(provide start)

(define here (in-kind 'doc))
(define (start _grants)
  (register! 'document-kind 'doc
             (make-text-kind 'doc #:parent 'docx #:files '("*.doc") #:read-only? #t #:doc "A .doc file, as Word wrote before 2007, to read."
                             #:empty (decode (new-docx)) #:decode decode
                             #:encode (lambda (document _file) (kept document 'old-file))))
  (register! 'command 'edit-doc-copy
             (make-command 'edit-doc-copy edit-copy! #:title "Edit a &Copy" #:repeatable? #f
                           #:help "Opens a copy as a .docx file, which can be changed. The .doc file stays as it is.")
             #:scope here)
  (register! 'menu-item 'edit-doc-copy (menu-item 'edit-doc-copy 'edit 1 1) #:scope here)
  (register! 'menu-item 'edit-doc-copy-here (menu-item 'edit-doc-copy 'context 1 1) #:scope here))

;; All of the text has both files: 'word-file, where the word processor looks up its styles and lists, and 'old-file.
(define (decode bytes)
  (define made (old-doc->docx bytes))
  (define file (if (string? made) made (bytes->immutable-bytes made)))      ; the same that read-docx has, and the word processor asks about
  (define read (if (string? file) file (read-docx file)))
  (cond [(string? read) read]
        [else (define whole (lambda (key value) (list 0 (string-length (car read)) key (bytes->immutable-bytes value))))
              (make-document (string->rope (car read)) (list* (whole 'word-file file) (whole 'old-file bytes) (cdr read)))]))
(define (kept document key) (fourth (findf (lambda (p) (eq? (third p) key)) (property-set->list (document-properties document)))))

(define (edit-copy! ctx)
  (run-named-command 'open-copy ctx (copy-name ctx ".docx") (kept (context-value ctx) 'word-file)))
