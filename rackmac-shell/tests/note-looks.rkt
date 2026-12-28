#lang racket/base
;; What the Markdown part makes of a note, asked as the window asks it: by the entries that the part registers. For tests that have called start-shell!.
(require racket/contract/base (only-in "../../rally/rally/element.rkt" element-descendants element-type element-type-name element?)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" make-document string->rope) "../entries.rkt")
(provide (contract-out
          [formatted-look (-> string? any/c)]                              ; the note's text -> the decorations of its look
          [headings (->* (string?) (#:with symbol?) list?)]                ; its outline: (list level words place) each, made from what is computed under that name
          [part-elements (-> element? symbol? (listof element?))]))        ; those in it of a type that a part has, by the type's name

(define (value-of text) (make-document (string->rope text)))
(define (computed name text) ((derived-compute (entry-value (registry-lookup 'derived name))) (value-of text)))
(define (formatted-look text) (computed 'markdown-look text))
(define (headings text #:with [name 'markdown-headings])
  (define record (new-document-record 1 'markdown (value-of text) #f))
  (define outline (entry-value (registry-lookup 'text-outline 'markdown)))
  (map (lambda (h) (list (outline-entry-level h) (outline-entry-title h) (outline-entry-position h)))
       (outline (struct-copy document-record record [derived (hash name (computed name text))]))))
(define (part-elements root name) (filter (lambda (el) (eq? (element-type-name (element-type el)) name)) (element-descendants root)))
