#lang racket/base
;; Two texts as rows that stand beside one another (rackmac #904).
(require racket/contract/base racket/list "../rackmac-docx/diff.rkt")
(provide
 (contract-out
  ;; left, right: the numbers of the lines, from 1, or #f where that side has none. same?: whether they say the same.
  [struct line-pair ([left (or/c #f exact-positive-integer?)] [right (or/c #f exact-positive-integer?)] [same? boolean?])]
  ;; most: how many lines that differ are looked at one by one. With more, all between the first and the last that differ counts as another text.
  [lines-beside (->* ((listof string?) (listof string?)) (#:most exact-nonnegative-integer?) (listof line-pair?))]
  [differences (-> (listof line-pair?) (listof exact-nonnegative-integer?))]      ; where in the list each run of lines that differ starts, from 0
  ;; Where two lines differ, between what they have in common at their start and at their end: where that starts, and where it ends in each.
  [middle (-> string? string? (values exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer?))]))

(struct line-pair (left right same?) #:transparent)

(define (lines-beside a b #:most [most 2000])
  (define steps (or (diff a b #:most most) (as-another-text a b)))
  ;; gone and come: lines of one run that differs, the last first
  (let loop ([steps steps] [gone '()] [come '()] [done '()])
    (define (with-run) (append (reverse (beside (reverse gone) (reverse come))) done))
    (cond
      [(null? steps) (reverse (with-run))]
      [else
       (define step (first steps))
       (case (first step)
         [(delete) (loop (rest steps) (cons (add1 (second step)) gone) come done)]
         [(insert) (loop (rest steps) gone (cons (add1 (second step)) come) done)]
         [else (loop (rest steps) '() '() (cons (line-pair (add1 (second step)) (add1 (third step)) #t) (with-run)))])])))
;; The first that is gone stands beside the first that came, and so on.
(define (beside gone come)
  (cond [(and (null? gone) (null? come)) '()]
        [else
         (define (next l) (if (null? l) (values #f '()) (values (first l) (rest l))))
         (define-values (g gone*) (next gone))
         (define-values (c come*) (next come))
         (cons (line-pair g c #f) (beside gone* come*))]))
(define (as-another-text a b)
  (define before (length (take-common-prefix a b)))
  (define after (length (take-common-prefix (reverse (drop a before)) (reverse (drop b before)))))
  (define-values (n m) (values (length a) (length b)))
  (append (for/list ([i (in-range before)]) (list 'equal i i))
          (for/list ([i (in-range before (- n after))]) (list 'delete i))
          (for/list ([j (in-range before (- m after))]) (list 'insert j))
          (for/list ([k (in-range after)]) (list 'equal (+ (- n after) k) (+ (- m after) k)))))

(define (differences pairs)
  (define-values (starts _same?)
    (for/fold ([starts '()] [same? #t]) ([p (in-list pairs)] [i (in-naturals)])
      (values (if (and same? (not (line-pair-same? p))) (cons i starts) starts) (line-pair-same? p))))
  (reverse starts))

(define (middle a b)
  (define-values (n m) (values (string-length a) (string-length b)))
  (define least (min n m))
  (define from (or (for/first ([i (in-range least)] #:unless (char=? (string-ref a i) (string-ref b i))) i) least))
  (define back (or (for/first ([k (in-range (- least from))] #:unless (char=? (string-ref a (- n k 1)) (string-ref b (- m k 1)))) k) (- least from)))
  (values from (- n back) (- m back)))
