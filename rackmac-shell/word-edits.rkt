#lang racket/base
;; What differs between two texts, by words: so that a change that a program gives as whole sentences touches, and marks, only the words that are others.
(require racket/contract/base racket/list "../rackmac-docx/diff.rkt")
(provide (contract-out
          ;; (list from to words) each, in order, in the positions of the first. Applied to it they give the second.
          [word-edits (-> string? string? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]))

;; With more words that differ than this, all between the first and the last of them is another text. The time grows with the square of it.
(define most 400)

(define (word-edits old new)
  (define-values (a b) (values (pieces old) (pieces new)))
  (define-values (va vb) (values (list->vector a) (list->vector b)))
  (define steps (diff a b #:most most))
  (cond
    [(not steps) (whole old new)]
    [else
     ;; runs of what differs, the newest first; at: the place in the old text
     (define-values (edits _at)
       (for/fold ([edits '()] [at 0]) ([s (in-list steps)])
         (define (piece v i) (vector-ref v i))
         (case (first s)
           [(equal) (values edits (+ at (string-length (piece va (second s)))))]
           [(delete) (let ([end (+ at (string-length (piece va (second s))))]) (values (joined edits at end "") end))]
           [else (values (joined edits at at (piece vb (second s))) at)])))
     (across-spaces old (reverse edits))]))

(define (joined edits from to words)
  (define last (and (pair? edits) (first edits)))
  (if (and last (= (second last) from))
      (cons (list (first last) to (string-append (third last) words)) (rest edits))
      (cons (list from to words) edits)))

;; "two words" for "a pair of terms" is one change, though the spaces between are the same. A line's end parts them.
(define (across-spaces old edits)
  (reverse
   (for/fold ([done '()]) ([e (in-list edits)])
     (define last (and (pair? done) (first done)))
     (define between (and last (substring old (second last) (first e))))
     (if (and between (regexp-match? #px"^[ \t]+$" between) (not (string=? (third last) "")) (not (string=? (third e) "")))
         (cons (list (first last) (second e) (string-append (third last) between (third e))) (rest done))
         (cons e done)))))

;; What stands in \u27e6 \u27e7 is one (document-words.rkt).
(define (pieces s) (regexp-match* #px"\u27e6[^\u27e6\u27e7\n]*\u27e7|(?:\\p{L}|\\p{M}|\\p{N})+|[ \t]+|(?s:.)" s))

(define (whole a b)
  (define-values (n m) (values (string-length a) (string-length b)))
  (define least (min n m))
  (define from (or (for/first ([i (in-range least)] #:unless (char=? (string-ref a i) (string-ref b i))) i) least))
  (define back (or (for/first ([k (in-range (- least from))] #:unless (char=? (string-ref a (- n k 1)) (string-ref b (- m k 1)))) k) (- least from)))
  (if (string=? a b) '() (list (list from (- n back) (substring b from (- m back))))))
