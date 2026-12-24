#lang racket/base
;; `(require rackmac/old-office)` in a part, which takes no grant: an Office file from before 2007, as one of today's (docs/OLD-OFFICE.md). Nothing here
;; reads or writes a file.
(require racket/contract/base "../rackmac-kernel/main.rkt" "../rackmac-old-office/doc.rkt")
(provide (contract-out
          ;; The bytes of a .docx; or, in words for the person, why it cannot be read.
          [old-word->docx (-> bytes? (or/c string? bytes?))]
          ;; What a copy of the document is called: the name of its file, with this ending for its own.
          [copy-name (-> context? string? string?)]))

(define (old-word->docx bytes)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: an old Word file was not read: ~a" (exn-message e)) "This file cannot be read. It is damaged, or it is not a Word document.")])
    (doc->docx bytes)))
(define (copy-name ctx ending)
  (define record (context-record ctx))
  (define source (and record (document-record-source record)))
  (define name (if source (let-values ([(_folder name _dir?) (split-path source)]) (path->string name)) "Copy"))
  (string-append (regexp-replace #rx"[.][^.]*$" name "") ending))
