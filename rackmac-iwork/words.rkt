#lang racket/base
;; The words of a text without their looks.
(require racket/contract/base racket/string "main.rkt")
(provide (contract-out
          [storage-words (-> iwork? (or/c #f exact-nonnegative-integer?) string?)]        ; of a text, by the number of its object
          [plain-words (-> string? string?)]                                              ; without the signs for pictures and the like, each line on its own
          [shape-storage (-> iwork? message? (or/c #f exact-nonnegative-integer?))]       ; the number of the text in a shape
          [shape-words (-> iwork? exact-nonnegative-integer? string?)]))

(define (plain-words s)
  (string-trim (regexp-replace* #px"[\u2028\u2029\r\n\u0004\u0005\f\v]+" (regexp-replace* #px"[\uFFFC\uFFF9-\uFFFB\u0001-\u0003\u000E-\u001F]" s "") "\n")))
(define (storage-words k number) (plain-words (string-append* (strings-in (object k number) 3))))
(define (shape-storage k m)
  (or (reference-in m 4) (reference-in m 2) (let ([flow (reference-in m 3)]) (and flow (reference-in (object k flow) 1)))))
(define (shape-words k number) (storage-words k (shape-storage k (object k number))))
