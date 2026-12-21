#lang racket/base
;; gen:presentable: every value can be shown as text (docs/PRESENTATIONS.md §3).
(require racket/contract/base racket/sequence racket/treelist "private/presentable.rkt" "private/text.rkt")

(define presented-text/c (or/c string? text?))
(define one-line/c (and/c string? (lambda (s) (not (regexp-match? #rx"[\r\n]" s)))))
(define count/c exact-nonnegative-integer?)

(provide
 gen:presentable
 (contract-out
  [presentable? (-> any/c boolean?)]
  [presentable-implements? (-> presentable? symbol? ... boolean?)]
  [presented-text/c flat-contract?]
  [presented-text->string (-> presented-text/c string?)]
  [present-text (-> presentable? presented-text/c)]
  [present-title (-> presentable? one-line/c)]
  [present-parts (-> presentable? treelist?)]
  [present-key (-> presentable? any/c)]
  [present-cells (-> presentable? (listof string?))]
  [present-part-ref (-> presentable? any/c any/c)]
  [text->value (-> presentable? string? (or/c presentable? (non-empty-listof text-problem?)))]
  [parts->text (-> (sequence/c presentable?) string?)]
  [stand-in-text (-> any/c string?)]
  [stand-in-text? (-> any/c boolean?)]
  [struct text-problem ([start count/c] [end count/c] [message string?])]))
