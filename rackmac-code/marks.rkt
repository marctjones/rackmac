#lang racket/base
;; What the scanners share.
(provide merged word-char? line-end at? after)

;; Two spans of one kind that touch are one.
(define (merged spans)
  (let loop ([left spans] [done '()])
    (cond [(null? left) (reverse done)]
          [(and (pair? done) (= (cadr (car done)) (car (car left))) (eq? (caddr (car done)) (caddr (car left))))
           (loop (cdr left) (cons (list (car (car done)) (cadr (car left)) (caddr (car left))) (cdr done)))]
          [else (loop (cdr left) (cons (car left) done))])))

(define (word-char? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)))

;; Where the line that i is in ends, without its line break.
(define (line-end s i)
  (define n (string-length s))
  (let loop ([i i]) (if (or (>= i n) (char=? (string-ref s i) #\newline)) i (loop (add1 i)))))

;; Whether the text has these words at i.
(define (at? s i words)
  (define n (string-length words))
  (and (<= (+ i n) (string-length s))
       (let loop ([k 0]) (or (= k n) (and (char=? (string-ref s (+ i k)) (string-ref words k)) (loop (add1 k)))))))

;; The place behind the next `closing` from i, or the text's end. escape: a character that takes the one after it along, or #f. one-line?: it ends with the line at the latest.
(define (after s i closing #:escape [escape #f] #:one-line? [one-line? #f])
  (define n (string-length s))
  (let loop ([i i])
    (cond [(>= i n) n]
          [(at? s i closing) (+ i (string-length closing))]
          [(and one-line? (char=? (string-ref s i) #\newline)) i]
          [(and escape (char=? (string-ref s i) escape)) (loop (min n (+ i (if (and one-line? (< (add1 i) n) (char=? (string-ref s (add1 i)) #\newline)) 1 2))))]
          [else (loop (add1 i))])))
