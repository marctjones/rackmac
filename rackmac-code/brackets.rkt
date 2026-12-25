#lang racket/base
;; The bracket that belongs to the one at a place in a program's text.
(require racket/contract/base)
(provide (contract-out
          ;; at: where a bracket stands. outside?: whether a place is no part of a string or a comment, where brackets are only letters.
          ;; Gives where its partner stands; 'wrong when a bracket of another sort is there instead; or #f when there is none, or none in this text.
          [partner-of (-> string? exact-nonnegative-integer? (-> exact-nonnegative-integer? boolean?) (or/c #f 'wrong exact-nonnegative-integer?))]
          [bracket? (-> char? boolean?)]))

(define pairs (hasheqv #\( #\) #\[ #\] #\{ #\}))
(define openings (for/hasheqv ([(open close) (in-hash pairs)]) (values close open)))
(define (bracket? c) (or (hash-has-key? pairs c) (hash-has-key? openings c)))

(define (partner-of s at outside?)
  (define c (string-ref s at))
  (define onward? (hash-has-key? pairs c))
  (define-values (partners step end) (if onward? (values pairs 1 (string-length s)) (values openings -1 -1)))
  (define others (if onward? openings pairs))
  ;; wanted: what would end each bracket that was passed and not ended yet, the innermost first
  (let loop ([i (+ at step)] [wanted (list (hash-ref partners c))])
    (cond
      [(= i end) #f]
      [else
       (define d (string-ref s i))
       (cond
         [(not (and (bracket? d) (outside? i))) (loop (+ i step) wanted)]
         [(hash-ref partners d #f) => (lambda (its) (loop (+ i step) (cons its wanted)))]
         [(not (hash-has-key? others d)) (loop (+ i step) wanted)]
         [(not (char=? d (car wanted))) 'wrong]
         [(null? (cdr wanted)) i]
         [else (loop (+ i step) (cdr wanted))])])))
