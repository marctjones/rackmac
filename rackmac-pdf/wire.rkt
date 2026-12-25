#lang racket/base
;; The messages between Rackmac and the program that reads PDF files (docs/PDF.md, section 3), as they go through its pipes. Any language can speak them:
;;
;;   4 bytes    how many bytes of JSON follow, the least significant first
;;   4 bytes    how many other bytes follow that, likewise
;;   JSON       one object, in UTF-8
;;   the rest   a file, pixels or places, as the object says
;;
;; What comes from the program can be made to do harm by the file it reads. So nothing is taken that is longer than the caller allows, before room is made for it.
(require racket/contract/base json)
(provide
 (contract-out
  [write-message (->* (output-port? hash?) (bytes?) void?)]
  ;; The object and the other bytes; eof when there is no more. exn:fail when it is longer than that, broken off, or no JSON object.
  [read-message (-> input-port? #:json count/c #:rest count/c (values (or/c hash? eof-object?) bytes?))]
  ;; Little-endian numbers of 4 bytes each, as places are sent.
  [reals->bytes (-> (listof real?) bytes?)]
  [bytes->reals (-> bytes? (or/c #f (vectorof flonum? #:immutable #t #:flat? #t)))]))      ; #f where one is no ordinary number

(define count/c exact-nonnegative-integer?)

(define (write-message out object [rest #""])
  (define json (jsexpr->bytes object))
  (write-bytes (integer->integer-bytes (bytes-length json) 4 #f #f) out)
  (write-bytes (integer->integer-bytes (bytes-length rest) 4 #f #f) out)
  (write-bytes json out)
  (write-bytes rest out)
  (flush-output out))

(define (read-message in #:json most-json #:rest most-rest)
  (define head (read-bytes 8 in))
  (cond
    [(eof-object? head) (values eof #"")]
    [else
     (define-values (json-size rest-size) (values (length-at head 0) (length-at head 4)))
     (when (or (> json-size most-json) (> rest-size most-rest)) (error 'read-message "a message of ~a and ~a bytes is too long" json-size rest-size))
     (define json (exactly json-size in))
     (define rest (exactly rest-size in))
     (define object (bytes->jsexpr json))
     (unless (hash? object) (error 'read-message "not a JSON object"))
     (values object rest)]))
(define (length-at head at)
  (unless (= (bytes-length head) 8) (broken-off))
  (integer-bytes->integer head #f #f at (+ at 4)))
(define (exactly n in)
  (define bs (read-bytes n in))
  (unless (and (bytes? bs) (= (bytes-length bs) n)) (broken-off))
  bs)
(define (broken-off) (error 'read-message "the message is broken off"))

(define (reals->bytes ns)
  (define bs (make-bytes (* 4 (length ns))))
  (for ([n (in-list ns)] [at (in-range 0 (bytes-length bs) 4)]) (real->floating-point-bytes n 4 #f bs at))
  bs)
(define (bytes->reals bs)
  (define n (quotient (bytes-length bs) 4))
  (define v (for/vector #:length n ([at (in-range 0 (* 4 n) 4)]) (floating-point-bytes->real bs #f at (+ at 4))))
  (and (= (bytes-length bs) (* 4 n)) (for/and ([x (in-vector v)]) (< -1e9 x 1e9)) (vector->immutable-vector v)))
