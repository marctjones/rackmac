#lang racket/base
;; The edit script: valid (it turns a into b), minimal (its length matches a dynamic-programming
;; LCS), and with deletions before insertions in each changed stretch.
(require racket/list rackunit "../diff.rkt")

(define (lcs-length a b)
  (define va (list->vector a))
  (define vb (list->vector b))
  (define t (for/vector ([i (in-range (add1 (vector-length va)))]) (make-vector (add1 (vector-length vb)) 0)))
  (for* ([i (in-range (vector-length va))] [j (in-range (vector-length vb))])
    (vector-set! (vector-ref t (add1 i)) (add1 j)
                 (if (equal? (vector-ref va i) (vector-ref vb j))
                     (add1 (vector-ref (vector-ref t i) j))
                     (max (vector-ref (vector-ref t i) (add1 j)) (vector-ref (vector-ref t (add1 i)) j)))))
  (vector-ref (vector-ref t (vector-length va)) (vector-length vb)))

(define (apply-script ops a b)
  (for/list ([o (in-list ops)] #:unless (eq? (car o) 'delete))
    (if (eq? (car o) 'equal) (list-ref a (cadr o)) (list-ref b (cadr o)))))

(define (check-script a b)
  (define ops (diff a b))
  (check-equal? (apply-script ops a b) b "the script produces b")
  (check-equal? (for/list ([o ops] #:unless (eq? (car o) 'insert)) (list-ref a (cadr o))) a "it consumes a in order")
  (check-equal? (count (lambda (o) (eq? (car o) 'equal)) ops) (lcs-length a b) "it is minimal")
  (for ([o ops] #:when (eq? (car o) 'equal)) (check-equal? (list-ref a (cadr o)) (list-ref b (caddr o))))
  (check-false (for/or ([x ops] [y (if (pair? ops) (cdr ops) '())]) (and (eq? (car x) 'insert) (eq? (car y) 'delete)))
               "no insertion directly before a deletion"))

(test-case "simple cases"
  (check-equal? (diff '() '()) '())
  (check-equal? (diff '(a) '()) '((delete 0)))
  (check-equal? (diff '() '(a)) '((insert 0)))
  (check-equal? (diff '(a b c) '(a x c)) '((equal 0 0) (delete 1) (insert 1) (equal 2 2)))
  (check-script '(a b c a b b a) '(c b a b a c))
  (check-script '(the cat sat on the mat) '(the dog sat on a mat today)))

(test-case "random sequences"
  (random-seed 7)
  (for ([trial (in-range 400)])
    (define (rand-seq) (for/list ([i (in-range (random 14))]) (random 4)))
    (check-script (rand-seq) (rand-seq))))

(test-case "keys"
  (check-equal? (diff '("A" "b") '("a" "B") #:key string-downcase) '((equal 0 0) (equal 1 1))))
