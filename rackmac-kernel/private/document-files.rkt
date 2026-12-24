#lang racket/base
;; A document from its file's bytes and back. What a kind keeps of the file (value.rkt's keeps-file?) is dealt with here alone, so that no
;; kind has to give an unchanged file back exactly by itself (#798).
(require racket/contract/base "value.rkt" (only-in "../part/text.rkt" document? document-properties document-text property-set->list rope->bytes rope-length))
(provide read-document document->bytes same-value?)

;; -> the value, and its origin or #f. A decode that gives a string says with it why the file cannot be shown.
(define (read-document kind bytes path)
  (define v ((document-kind-decode kind) bytes #:source path))
  (cond
    [((flat-contract-predicate (document-kind-value/c kind)) v)
     (values v (and (document-kind-keeps-file? kind) (origin (bytes->immutable-bytes bytes) v)))]
    [(string? v) (raise-user-error v)]
    [else (raise-arguments-error 'read-document "the kind read something that is no value of its own" "kind" (document-kind-name kind))]))

(define (document->bytes kind value from)
  (define encode (document-kind-encode kind))
  (cond [(and from (same-value? value (origin-value from))) (origin-bytes from)]
        [(document-kind-keeps-file? kind) (encode value (and from (origin-bytes from)))]
        [else (encode value)]))

;; Whether two values of a document are the same content, also when it was changed and changed back.
(define (same-value? a b)
  (or (eq? a b)
      (if (and (document? a) (document? b))
          (and (= (rope-length (document-text a)) (rope-length (document-text b)))
               (equal? (property-set->list (document-properties a)) (property-set->list (document-properties b)))
               (equal? (rope->bytes (document-text a)) (rope->bytes (document-text b))))
          (equal? a b))))
