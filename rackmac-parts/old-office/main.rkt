#lang rackmac/part
;; Word files from before 2007 (docs/OLD-OFFICE.md), to read. Each is made into a .docx in memory, and its kind is a child of Word's: so all that shows a Word
;; document shows it, and nothing changes it. The file itself is never written with anything but what it had.
(require racket/list rackmac/docx rackmac/old-office rackmac/shell rackmac/text)
(provide start)

(define here (in-kind 'old-word))
(define (start _grants)
  (register! 'document-kind 'old-word
             (make-text-kind 'old-word #:parent 'word #:files '("*.doc") #:read-only? #t #:doc "A Word document from before 2007, to read."
                             #:empty (decode (new-docx)) #:decode decode
                             #:encode (lambda (document _file) (kept document 'old-file))))
  (register! 'command 'edit-word-copy
             (make-command 'edit-word-copy edit-copy! #:title "Edit a &Copy" #:repeatable? #f
                           #:help "Opens a copy in the format of today's Word, which can be changed. The old file stays as it is.")
             #:scope here)
  (register! 'menu-item 'edit-word-copy (menu-item 'edit-word-copy 'edit 1 1) #:scope here)
  (register! 'menu-item 'edit-word-copy-here (menu-item 'edit-word-copy 'context 1 1) #:scope here))

;; All of the text has both files: 'word-file, where Word's part looks up its styles and lists, and 'old-file.
(define (decode bytes)
  (define made (old-word->docx bytes))
  (define file (if (string? made) made (bytes->immutable-bytes made)))      ; the same that read-docx has, and Word's part asks about
  (define read (if (string? file) file (read-docx file)))
  (cond [(string? read) read]
        [else (define whole (lambda (key value) (list 0 (string-length (car read)) key (bytes->immutable-bytes value))))
              (make-document (string->rope (car read)) (list* (whole 'word-file file) (whole 'old-file bytes) (cdr read)))]))
(define (kept document key) (fourth (findf (lambda (p) (eq? (third p) key)) (property-set->list (document-properties document)))))

(define (edit-copy! ctx)
  (run-named-command 'open-copy ctx (copy-name ctx ".docx") (kept (context-value ctx) 'word-file)))
