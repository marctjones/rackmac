#lang racket/base
;; Docling documents by their bytes (docs/DOCLING.md): the JSON that Docling saves. Whoever has bytes that are not such a document, or are damaged, gets an
;; exn:fail:user that says so.
(require racket/contract/base "json.rkt" "text.rkt" "tree.rkt" "write.rkt")
(provide (contract-out
          [docling->text (-> bytes? (cons/c string? list?))]                 ; the text and what is said of its places (text.rkt)
          [docling-with-text (-> bytes? string? list? bytes?)]               ; the document with its text changed to this one
          [docling-changeable? (-> bytes? boolean?)]                         ; whether its version is one that can be written
          [docling-mark byte-regexp?]                                        ; what the bytes of every such document have in them
          [plain-paragraph (listof pair?)]
          [heading-number (-> string? (or/c #f exact-integer?) (or/c #f exact-positive-integer?))]
          [outline-pairs (-> string? (or/c #f exact-integer?) list?)]
          [empty-docling (-> bytes?)]))

;; It can be anywhere, for the keys can be sorted.
(define docling-mark #px#"\"schema_name\"\\s*:\\s*\"DoclingDocument\"")

(define (read-document bytes)
  (define d (bytes->jdoc bytes))
  (define root (jdoc-value d))
  (unless (and (equal? (jstring (jref root "schema_name")) "DoclingDocument") (jobj? (jref root "body"))) (raise-user-error "This is not a Docling document."))
  d)
(define (docling->text bytes) (document->text (jdoc-value (read-document bytes))))
(define (docling-changeable? bytes) (changeable-version? (jdoc-value (read-document bytes))))
(define (docling-with-text bytes string settings)
  (define d (read-document bytes))
  (define new (document-with-text (jdoc-value d) string settings))
  (if (eq? new (jdoc-value d)) bytes (jdoc->bytes (struct-copy jdoc d [value new]))))

(define (empty-docling)
  (define (group ref name)
    (jobj (list (cons "self_ref" ref) (cons "children" '()) (cons "content_layer" (if (string=? name "_root_") "body" "furniture")) (cons "name" "_root_") (cons "label" "unspecified"))))
  (jdoc->bytes
   (jdoc (jobj (append (list (cons "schema_name" "DoclingDocument") (cons "version" "1.11.0") (cons "name" "Document") (cons "furniture" (group "#/furniture" "furniture")) (cons "body" (group "#/body" "_root_")))
                       (for/list ([key (in-list '("groups" "texts" "pictures" "tables" "key_value_items" "form_items"))]) (cons key '()))
                       (list (cons "pages" (jobj '())))))
         2 #"," #": " #t #"")))
