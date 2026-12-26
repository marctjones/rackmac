#lang racket/base
;; A text with settings, (list from to key value) each, as it is written from its beginning to its end: for readers of formats that become what a Word
;; document is as a text (text.rkt says what the keys mean).
(require racket/contract/base "office-file.rkt")
(define place/c exact-nonnegative-integer?)
(provide (contract-out
          [make-builder (-> builder?)]
          [builder? (-> any/c boolean?)]
          [builder-at (-> builder? place/c)]                                   ; how long it is so far
          [write-text! (-> builder? string? any)]                              ; exn:fail:user when it is more than Rackmac can show
          [put! (-> builder? place/c place/c any/c any/c any)]                 ; from, to, key and value, for a part that is written already
          [put-all! (-> builder? place/c place/c (listof pair?) any)]          ; (cons key value) each
          [built (-> builder? (cons/c string? (listof list?)))]))

(define most-characters 20000000)
;; Neighbours of one key with equal values become one range. open: key -> (vector from to value), its last range.
(struct builder (out [at #:mutable] open [settings #:mutable]))
(define (make-builder) (builder (open-output-string) 0 (make-hash) '()))
(define (write-text! b s)
  (write-string s (builder-out b))
  (set-builder-at! b (+ (builder-at b) (string-length s)))
  (when (> (builder-at b) most-characters) (refuse-file "it has more text than Rackmac can show.")))
(define (put! b from to key value)
  (when (< from to)
    (define last-one (hash-ref (builder-open b) key #f))
    (cond [(and last-one (= (vector-ref last-one 1) from) (equal? (vector-ref last-one 2) value)) (vector-set! last-one 1 to)]
          [else (when last-one (close-range! b key last-one))
                (hash-set! (builder-open b) key (vector from to value))])))
(define (close-range! b key r) (set-builder-settings! b (cons (list (vector-ref r 0) (vector-ref r 1) key (vector-ref r 2)) (builder-settings b))))
(define (put-all! b from to pairs) (for ([p (in-list pairs)]) (put! b from to (car p) (cdr p))))
(define (built b)
  (for ([(key r) (in-hash (builder-open b))]) (close-range! b key r))
  (cons (string->immutable-string (get-output-string (builder-out b))) (sort (builder-settings b) < #:key car)))
