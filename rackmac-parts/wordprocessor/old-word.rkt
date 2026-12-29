#lang rackmac/part
;; .doc files, which Word wrote before 2007 (docs/OLD-OFFICE.md), to read. Each is made into a .docx in memory, and its kind is a child of theirs: so all that shows a .docx
;; document shows it, and nothing changes it. The file itself is never written with anything but what it had.
(require racket/list rackmac/docx rackmac/old-office rackmac/shell rackmac/text "file.rkt")
(provide add-old-word!)

(define here (in-kind 'doc))
(define (add-old-word!)
  (register! 'kind-words 'doc (kind-words ".doc" #f #f 0))
  (register! 'document-kind 'doc
             (make-text-kind 'doc #:parent 'docx #:files '("*.doc") #:read-only? #t #:doc "A .doc file, as Word wrote before 2007, to read."
                             #:empty (lambda () (decode-old (new-docx))) #:decode decode-old
                             #:encode (lambda (document _file) (kept document 'old-file))))
  (register! 'command 'edit-doc-copy
             (make-command 'edit-doc-copy edit-copy! #:title "Edit a &Copy" #:repeatable? #f
                           #:help "Opens a copy as a .docx file, which can be changed. The .doc file stays as it is.")
             #:scope here)
  (register! 'menu-item 'edit-doc-copy (menu-item 'edit-doc-copy 'edit 1 1) #:scope here)
  (register! 'menu-item 'edit-doc-copy-here (menu-item 'edit-doc-copy 'context 1 1) #:scope here))

;; All of the text has both files: 'word-file, where the word processor looks up its styles and lists, and 'old-file.
(define (decode-old bytes)
  (define made (old-doc->docx bytes))
  (define document (if (string? made) made (decode made)))
  (cond [(string? document) document]
        [else (define whole (list 0 (rope-length (document-text document)) 'old-file (bytes->immutable-bytes bytes)))
              (define-values (new _back) (change-apply (text-change document '() #:set (list whole)) document))
              new]))
(define (kept document key) (fourth (findf (lambda (p) (eq? (third p) key)) (property-set->list (document-properties document)))))

(define (edit-copy! ctx)
  (run-named-command 'open-copy ctx (copy-name ctx ".docx") (kept (context-value ctx) 'word-file)))
