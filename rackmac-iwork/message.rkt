#lang racket/base
;; Messages in the wire format of Protocol Buffers, read without their definitions: a field is asked for by its number. What nobody asks for is left alone,
;; so a file of a newer program with more fields is read as well. A message that is damaged ends where the damage is.
(require racket/contract/base racket/flonum)
(define field/c exact-positive-integer?)
(define place/c exact-nonnegative-integer?)
(provide message?
         (contract-out
          [read-message (->* (bytes?) (place/c place/c) message?)]
          [read-varint (-> bytes? place/c place/c (values (or/c #f place/c) place/c))]      ; a number, or #f for none, and where it ends
          [message-fields (-> message? (listof (cons/c field/c any/c)))]                    ; number -> a number, or bytes; for a dump
          [has? (-> message? field/c boolean?)]
          ;; The value of a field: the last where there are several. usual: for none, or for one of another kind.
          [number-in (->* (message? field/c) (any/c) any/c)]
          [signed-in (->* (message? field/c) (any/c) any/c)]                 ; an int32 or an int64
          [true-in? (->* (message? field/c) (boolean?) boolean?)]
          [float-in (->* (message? field/c) (any/c) any/c)]                   ; a float or a double, but for NaN and the infinite ones
          [bytes-in (-> message? field/c (or/c #f bytes?))]
          [string-in (->* (message? field/c) (any/c) any/c)]
          [message-in (-> message? field/c message?)]                        ; an empty one for none
          ;; of a field that is there many times
          [messages-in (-> message? field/c (listof message?))]
          [strings-in (-> message? field/c (listof string?))]
          [numbers-in (-> message? field/c (listof place/c))]
          [floats-in (-> message? field/c (listof real?))]
          [write-varint (-> place/c bytes?)]
          ;; The bytes of a message, to make a file for a test. fields: (list number value ...), each value one more field of that number. A whole number, true
          ;; and false are numbers, a flonum is a float of four bytes, one in a vector a double, and a list is a message.
          [message->bytes (-> (listof (cons/c field/c (listof (or/c place/c boolean? flonum? (vector/c flonum?) bytes? string? list?)))) bytes?)]))

(struct message (bytes parts))
;; kind: 'number, with the number as from; 'eight or 'four bytes, or 'bytes, with where they begin and end.
(struct part (field kind from to))

(define (read-varint bs i end)
  (let loop ([i i] [shift 0] [n 0])
    (cond [(or (>= i end) (> shift 63)) (values #f i)]
          [else (define b (bytes-ref bs i))
                (define all (bitwise-ior n (arithmetic-shift (bitwise-and b 127) shift)))
                (if (< b 128) (values (bitwise-and all #xFFFFFFFFFFFFFFFF) (add1 i)) (loop (add1 i) (+ shift 7) all))])))

(define (read-message bs [from 0] [to (bytes-length bs)])
  (define (field-at i)          ; the part there and where the next one is, or two #f
    (define-values (key at) (read-varint bs i to))
    (define field (and key (quotient key 8)))
    (define (long n kind from) (if (and n (<= (+ from n) to)) (values (part field kind from (+ from n)) (+ from n)) (values #f #f)))
    (if (or (not key) (zero? field))
        (values #f #f)
        (case (remainder key 8)
          [(0) (define-values (v next) (read-varint bs at to)) (if v (values (part field 'number v #f) next) (values #f #f))]
          [(1) (long 8 'eight at)]
          [(5) (long 4 'four at)]
          [(2) (define-values (n next) (read-varint bs at to)) (long n 'bytes next)]
          [else (values #f #f)])))
  (message bs (let loop ([i from] [out '()])
                (define-values (p next) (field-at i))
                (if p (loop next (cons p out)) (reverse out)))))

(define nothing (message #"" '()))
(define (parts-of m field kind) (for/list ([p (in-list (message-parts m))] #:when (and (= field (part-field p)) (eq? kind (part-kind p)))) p))
(define (last-part m field kind) (for/fold ([found #f]) ([p (in-list (message-parts m))]) (if (and (= field (part-field p)) (eq? kind (part-kind p))) p found)))
(define (content m p) (subbytes (message-bytes m) (part-from p) (part-to p)))
(define (within m p) (read-message (message-bytes m) (part-from p) (part-to p)))
(define (string-of m p) (bytes->string/utf-8 (message-bytes m) #\uFFFD (part-from p) (part-to p)))
(define (real-of m p) (let ([x (floating-point-bytes->real (message-bytes m) #f (part-from p) (part-to p))]) (and (< -inf.0 x +inf.0) x)))

(define (message-fields m) (for/list ([p (in-list (message-parts m))]) (cons (part-field p) (if (eq? 'number (part-kind p)) (part-from p) (content m p)))))
(define (has? m field) (for/or ([p (in-list (message-parts m))]) (= field (part-field p))))
(define (number-in m field [usual #f]) (let ([p (last-part m field 'number)]) (if p (part-from p) usual)))
(define (signed-in m field [usual #f]) (let ([n (number-in m field)]) (cond [(not n) usual] [(>= n #x8000000000000000) (- n #x10000000000000000)] [else n])))
(define (true-in? m field [usual #f]) (let ([n (number-in m field)]) (if n (not (zero? n)) usual)))
(define (float-in m field [usual #f]) (let ([p (or (last-part m field 'four) (last-part m field 'eight))]) (or (and p (real-of m p)) usual)))
(define (bytes-in m field) (let ([p (last-part m field 'bytes)]) (and p (content m p))))
(define (string-in m field [usual #f]) (let ([p (last-part m field 'bytes)]) (if p (string-of m p) usual)))
(define (message-in m field) (let ([p (last-part m field 'bytes)]) (if p (within m p) nothing)))
(define (messages-in m field) (for/list ([p (in-list (parts-of m field 'bytes))]) (within m p)))
(define (strings-in m field) (for/list ([p (in-list (parts-of m field 'bytes))]) (string-of m p)))
(define (numbers-in m field)      ; one by one, or all of them packed in one
  (append* (for/list ([p (in-list (message-parts m))] #:when (= field (part-field p)))
             (case (part-kind p)
               [(number) (list (part-from p))]
               [(bytes) (let loop ([i (part-from p)]) (define-values (n next) (read-varint (message-bytes m) i (part-to p))) (if n (cons n (loop next)) '()))]
               [else '()]))))
(define (floats-in m field) (filter values (for/list ([p (in-list (parts-of m field 'four))]) (real-of m p))))
(define (append* ls) (apply append ls))

(define (write-varint n) (if (< n 128) (bytes n) (bytes-append (bytes (+ 128 (remainder n 128))) (write-varint (quotient n 128)))))
(define (message->bytes fields)
  (apply bytes-append
         (for*/list ([f (in-list fields)] [v (in-list (cdr f))])
           (define (key kind) (write-varint (+ kind (* 8 (car f)))))
           (define (long b) (bytes-append (key 2) (write-varint (bytes-length b)) b))
           (cond [(exact-integer? v) (bytes-append (key 0) (write-varint v))]
                 [(boolean? v) (bytes-append (key 0) (bytes (if v 1 0)))]
                 [(flonum? v) (bytes-append (key 5) (real->floating-point-bytes v 4 #f))]
                 [(vector? v) (bytes-append (key 1) (real->floating-point-bytes (vector-ref v 0) 8 #f))]
                 [(bytes? v) (long v)]
                 [(string? v) (long (string->bytes/utf-8 v))]
                 [else (long (message->bytes v))]))))
