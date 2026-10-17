#lang racket/base
;; The lens-law helper on a toy lens: a source is text like "3,1 # note", the view is the list of
;; numbers before the comment, and an edit sets the number at an index. A correct put passes every
;; law; each kind of broken one is caught, with the seed that reproduces it.
(require rackunit racket/list racket/string "../main.rkt")

(define (get s)
  (for/list ([x (in-list (string-split (car (string-split (string-append s " ") "#")) ","))])
    (string->number (string-trim x))))
(define (comment-of s) (let ([i (for/first ([c s] [k (in-naturals)] #:when (char=? c #\#)) k)]) (if i (substring s i) "")))
(define (render ns comment) (string-append (string-join (map number->string ns) ",") (if (string=? comment "") "" (string-append " " comment))))
(define (good-put s e) (render (list-set (get s) (car e) (cdr e)) (comment-of s)))
(define (expect v e) (list-set v (car e) (cdr e)))
(define (make-source rng)
  (render (for/list ([_ (in-range (add1 (random 5 rng)))]) (random 100 rng))
          (if (zero? (random 2 rng)) "" "# keep me")))
(define (make-edit rng v) (cons (random (length v) rng) (random 100 rng)))
(define (identity v) (cons 0 (car v)))

(define (laws put #:get [g get] #:undo [undo #f] #:untouched [untouched #f])
  (lens-law-failures #:seed 7 #:runs 200 #:steps 5 #:source make-source #:edit make-edit
                     #:get g #:put put #:expect expect #:identity identity #:undo undo #:untouched untouched))

(test-case "a correct lens passes every law"
  (check-equal? (laws good-put #:untouched (lambda (s s2 e) (string=? (comment-of s) (comment-of s2)))) '()))

(test-case "a put that drops the comment fails get-put, with its seed"
  (define fs (laws (lambda (s e) (render (list-set (get s) (car e) (cdr e)) ""))))
  (check-true (pair? fs))
  (check-equal? (lens-failure-law (car fs)) 'get-put)
  (check-equal? (lens-failure-seed (car fs)) 7)
  (check-regexp-match #rx"get-put at seed 7" (lens-failure->string (car fs))))

(test-case "a put that edits the wrong place fails put-get"
  (define fs (laws (lambda (s e) (render (list-set (get s) 0 (cdr e)) (comment-of s)))))
  (check-not-false (memq 'put-get (map lens-failure-law fs))))

(test-case "nondeterminism, a wrong undo, a locality break and an exception are each reported"
  (define flip #f)
  (define (flaky-get s) (set! flip (not flip)) (if flip (get s) '()))
  (check-not-false (memq 'determinism (map lens-failure-law (laws good-put #:get flaky-get))))
  (check-not-false (memq 'undo (map lens-failure-law (laws good-put #:undo (lambda (s2 e) s2)))))
  (check-not-false (memq 'locality (map lens-failure-law (laws good-put #:untouched (lambda (s s2 e) #f)))))
  (check-equal? (map lens-failure-law (laws (lambda (s e) (error 'put "boom"))))
                (make-list 10 'exception) "a raising put is a failure, and the list stops at the limit"))

(test-case "the same seed gives the same failures"
  (define (bad s e) (render (list-set (get s) (car e) (cdr e)) ""))
  (check-equal? (laws bad) (laws bad)))
