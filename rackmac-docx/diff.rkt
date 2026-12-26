#lang racket/base
;; A shortest edit script between two sequences (Myers' O((N+M)D) algorithm, after trimming the
;; common prefix and suffix), used by compare for blocks, table rows and the words of a paragraph
;; (docs/RICH-DOCUMENTS-DESIGN.md §1). The result is a list of operations in order:
;;   (list 'equal i j) | (list 'delete i) | (list 'insert j)
;; with i indexing the first sequence and j the second. Within each changed stretch, deletions
;; come before insertions, the order Word writes a replacement in.
;;
;; The time and memory grow with the square of what differs. most: how many deletions and insertions are looked for; #f when it takes more.
(require racket/list)
(provide diff)

(define (diff a b #:key [key values] #:most [most #f])
  (define va (list->vector (map key a)))
  (define vb (list->vector (map key b)))
  (define n (vector-length va))
  (define m (vector-length vb))
  (define pre (let loop ([i 0]) (if (and (< i n) (< i m) (equal? (vector-ref va i) (vector-ref vb i))) (loop (add1 i)) i)))
  (define suf (let loop ([k 0]) (if (and (< (+ pre k) n) (< (+ pre k) m)
                                         (equal? (vector-ref va (- n k 1)) (vector-ref vb (- m k 1))))
                                    (loop (add1 k)) k)))
  (define middle (myers va vb pre (- n suf) pre (- m suf) most))
  (and middle
   (deletions-first
   (append (for/list ([i (in-range pre)]) (list 'equal i i))
           middle
           (for/list ([k (in-range suf)]) (list 'equal (+ (- n suf) k) (+ (- m suf) k)))))))

;; Myers on va[a0,a1) and vb[b0,b1); returns operations with absolute indices, or #f past `most`.
(define (myers va vb a0 a1 b0 b1 most)
  (define n (- a1 a0))
  (define m (- b1 b0))
  (cond
    [(zero? n) (for/list ([j (in-range b0 b1)]) (list 'insert j))]
    [(zero? m) (for/list ([i (in-range a0 a1)]) (list 'delete i))]
    [else
     (define mx (+ n m))
     (define off (add1 mx))
     (define v (make-vector (+ (* 2 mx) 3) 0))
     ;; trace: for each d, the slice v[-d..d] as it was before step d (offset by d).
     (define trace '())
     (define final-d
       (let outer ([d 0])
        (and (or (not most) (<= d most)) (begin
         (set! trace (cons (for/vector #:length (+ (* 2 d) 3) ([k (in-range (- (+ d 1)) (+ d 2))])
                             (vector-ref v (+ off k)))
                           trace))
         (or (let inner ([k (- d)])
               (cond
                 [(> k d) #f]
                 [else
                  (define x0 (if (or (= k (- d)) (and (not (= k d)) (< (vector-ref v (+ off k -1)) (vector-ref v (+ off k 1)))))
                                 (vector-ref v (+ off k 1))
                                 (add1 (vector-ref v (+ off k -1)))))
                  (define x (let snake ([x x0])
                              (define y (- x k))
                              (if (and (< x n) (< y m) (equal? (vector-ref va (+ a0 x)) (vector-ref vb (+ b0 y))))
                                  (snake (add1 x))
                                  x)))
                  (vector-set! v (+ off k) x)
                  (if (and (>= x n) (>= (- x k) m)) d (inner (+ k 2)))]))
             (outer (add1 d)))))))
     ;; Backtrack from (n, m) through the saved slices.
     (define (saved d k) (vector-ref (list-ref trace (- final-d d)) (+ k d 1)))
     (and final-d
     (let back ([d final-d] [x n] [y m] [acc '()])
       (cond
         [(zero? d)
          (append (for/list ([i (in-range x)]) (list 'equal (+ a0 i) (+ b0 i))) acc)]
         [else
          (define k (- x y))
          (define down? (or (= k (- d)) (and (not (= k d)) (< (saved d (sub1 k)) (saved d (add1 k))))))
          (define pk (if down? (add1 k) (sub1 k)))
          (define px (saved d pk))
          (define py (- px pk))
          ;; the snake from the end of the d-1 path's move back to (px', py')
          (define sx (if down? px (add1 px)))
          (define sy (if down? (add1 py) py))
          (define snake (for/list ([t (in-range (- x sx))])
                          (list 'equal (+ a0 sx t) (+ b0 sy t))))
          (define move (if down? (list 'insert (+ b0 py)) (list 'delete (+ a0 px))))
          (back (sub1 d) px py (append (list move) snake acc))])))]))

(define (deletions-first ops)
  (let loop ([ops ops] [acc '()])
    (cond
      [(null? ops) (reverse acc)]
      [(eq? (car (car ops)) 'equal) (loop (cdr ops) (cons (car ops) acc))]
      [else
       (define-values (stretch rest) (splitf-at ops (lambda (o) (not (eq? (car o) 'equal)))))
       (loop rest (append (reverse (append (filter (lambda (o) (eq? (car o) 'delete)) stretch)
                                           (filter (lambda (o) (eq? (car o) 'insert)) stretch)))
                          acc))])))
