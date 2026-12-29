#lang racket/base
;; `(require rackmac/docling)` in a part, which takes no grant: a Docling document as bytes, to a text and its properties and back (docs/DOCLING.md). Nothing
;; here reads or writes a file. What the properties are is at the top of rackmac-docling/text.rkt.
(require racket/contract/base "../rackmac-docling/properties.rkt" "late.rkt")
(require-late "../rackmac-docling/main.rkt" docling->text docling-with-text empty-docling)
(provide
 docling-mark                    ; a regular expression that finds what the bytes of every such document have in them
 plain-paragraph outline-pairs heading-number
 (contract-out
  ;; The text and its settings, each (list from to key value); or, in words for the person, why the file cannot be shown.
  [read-docling (-> bytes? (or/c string? (cons/c string? list?)))]
  ;; The document of these bytes with its text changed to this one; or, in words for the person, why it cannot be.
  [write-docling (-> bytes? string? list? (or/c string? bytes?))]
  [new-docling (-> bytes?)]))

(define (new-docling) (empty-docling))
(define (read-docling bytes)
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e) (log-warning "rackmac: a Docling document was not read: ~a" (exn-message e)) "It is damaged, or it is not a Docling document.")])
    (docling->text bytes)))
(define (write-docling bytes text settings)
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a Docling document was not written: ~a" (exn-message e))
                               "This change cannot be saved in the Docling document. Undo it, or save the text in another format.")])
    (docling-with-text bytes text settings)))
