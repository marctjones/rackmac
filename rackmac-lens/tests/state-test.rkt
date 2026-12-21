#lang racket/base
;; The state-lens laws and the byte round trip on a toy format: a tree is a list of (key . value)
;; pairs in file order, its bytes "k=v" lines, the view a hash from key to value. A correct put keeps
;; the file's order and changes only the values that changed; each kind of broken one is caught.
(require rackunit racket/list racket/string "../main.rkt" "../state.rkt")

(define (read-kv bs)
  (for/list ([l (in-list (string-split (bytes->string/utf-8 bs) "\n"))])
    (define kv (string-split l "=" #:trim? #f))
    (cons (first kv) (second kv))))
(define (write-kv t) (string->bytes/utf-8 (string-join (for/list ([p (in-list t)]) (format "~a=~a" (car p) (cdr p))) "\n")))
(define (get t) (for/hash ([p (in-list t)]) (values (car p) (cdr p))))
(define (good-put t v) (for/list ([p (in-list t)]) (cons (car p) (hash-ref v (car p)))))
(define corpus (list '(("a" . "1") ("b" . "2")) '(("z" . "9") ("y" . "8") ("x" . "7")) '()))
(define (edit rng v)
  (and (positive? (hash-count v))
       (hash-set v (list-ref (hash-keys v) (random (hash-count v) rng)) (number->string (random 100 rng)))))

(define (laws put) (state-lens-law-failures #:corpus corpus #:get get #:put put #:edit edit #:seed 3))

(test-case "a correct state lens keeps every law"
  (check-equal? (laws good-put) '()))

(test-case "a put that sorts the file fails get-put"
  (define fs (laws (lambda (t v) (sort (good-put t v) string<? #:key car))))
  (check-equal? (remove-duplicates (map lens-failure-law fs)) '(get-put)))

(test-case "a put that ignores the edit fails put-get, and says which corpus entry"
  (define fs (laws (lambda (t v) t)))
  (check-not-false (memq 'put-get (map lens-failure-law fs)))
  (check-not-false (memv (lens-failure-run (car fs)) '(0 1))))

(test-case "byte round trip: exact bytes, and a writer that changes them is caught"
  (define files (list (cons "two" #"a=1\nb=2") (cons "one" #"k=v")))
  (check-equal? (round-trip-failures #:corpus files #:read read-kv #:write write-kv) '())
  (define fs (round-trip-failures #:corpus files #:read read-kv #:write (lambda (t) (bytes-append (write-kv t) #"\n"))))
  (check-equal? (map lens-failure-law fs) '(round-trip round-trip))
  (check-equal? (lens-failure-source (car fs)) "two"))
