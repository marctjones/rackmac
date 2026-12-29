#lang racket/base
;; `(require rackmac/old-office)` in a part, which takes no grant: an Office file from before 2007, as one of today's (docs/OLD-OFFICE.md). Nothing here
;; reads or writes a file.
(require racket/contract/base "../rackmac-kernel/main.rkt" "late.rkt")
(require-late "../rackmac-old-office/doc.rkt" doc->docx)
(provide (contract-out
          ;; The bytes of a .docx; or, in words for the person, why it cannot be read.
          [old-doc->docx (-> bytes? (or/c string? bytes?))]
          ;; What a copy of the document is called: the name of its file, with this ending for its own.
          [copy-name (-> context? string? string?)]
          [file-name-of (-> context? string?)]))                 ; without its folder; "" for one that is not saved yet

(define (old-doc->docx bytes)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a .doc was not read: ~a" (exn-message e)) "This file cannot be read. It is damaged, or it is not a .doc file.")])
    (doc->docx bytes)))
(define (copy-name ctx ending)
  (define name (file-name-of ctx))
  (string-append (if (string=? name "") "Copy" (regexp-replace #rx"[.][^.]*$" name "")) ending))
(define (file-name-of ctx)
  (define record (context-record ctx))
  (define source (and record (document-record-source record)))
  (if source (let-values ([(_folder name _dir?) (split-path source)]) (path->string name)) ""))
