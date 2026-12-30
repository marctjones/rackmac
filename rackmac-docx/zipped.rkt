#lang racket/base
;; Writing a zip whose parts mostly come from another zip: a part that is the very bytes that were unpacked from a file goes into the new one as it
;; was packed there, and only the others are packed. A document with photographs is saved in a fraction of the time so. The parts stand in the order
;; given, with their sizes in the headers before them, which ODF's rule for "mimetype" and some readers need. The same parts give the same bytes.
(require racket/contract/base racket/fixnum file/gzip)
(provide
 (contract-out
  [zip-bytes (->* ((listof (cons/c string? (or/c bytes? packed?)))) (#:stored? (-> string? any/c)) bytes?)]  ; name and content, or where that stands packed; stored?: which are not packed
  [struct packed ([file bytes?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]     ; where it stands packed in the bytes of a file
                  [method (or/c 0 8)] [crc exact-nonnegative-integer?] [size exact-nonnegative-integer?])]
  [packed-parts (-> bytes? (hash/c bytes? packed?))]   ; of a zip that ends with its directory: by the names in it. What cannot be taken over is left out
  [packed-origin (-> bytes? (or/c #f packed?))]        ; what was remembered of these
  [remember-packed! (-> bytes? packed? void?)]))       ; that the first are what the second unpacks to, for as long as somebody has them

(struct packed (file from to method crc size))
;; Ephemerons, as the packed bytes are in the whole file, and somebody who keeps something by that file may have the unpacked ones in it: each would hold the other.
(define origins (make-ephemeron-hasheq))
(define (remember-packed! content its) (hash-set! origins content its))
(define (packed-origin content) (hash-ref origins content #f))

;; ---- reading the directory ----

(define (packed-parts bytes)
  (define size (bytes-length bytes))
  (define (number at count) (integer-bytes->integer bytes #f #f at (+ at count)))
  (define (there? at count) (<= (+ at count) size))
  (define end (- size 22))
  (if (< end 0)
      (hash)
      (let loop ([at (number (+ end 16) 4)] [left (number (+ end 10) 2)] [all (hash)])
        (cond
          [(or (zero? left) (not (there? at 46)) (not (= (number at 4) #x02014b50))) all]
          [else
           (define-values (bits method crc its-size whole) (values (number (+ at 8) 2) (number (+ at 10) 2) (number (+ at 16) 4) (number (+ at 20) 4) (number (+ at 24) 4)))
           (define-values (name-size more) (values (number (+ at 28) 2) (+ (number (+ at 30) 2) (number (+ at 32) 2))))
           (define local (number (+ at 42) 4))
           (define next (+ at 46 name-size more))
           (define from (and (there? local 30) (= (number local 4) #x04034b50) (+ local 30 (number (+ local 26) 2) (number (+ local 28) 2))))
           (loop next (sub1 left)
                 (if (and from (there? from its-size) (there? (+ at 46) name-size) (memv method '(0 8)) (not (bitwise-bit-set? bits 0)))
                     (hash-set all (subbytes bytes (+ at 46) (+ at 46 name-size)) (packed bytes from (+ from its-size) method crc whole))
                     all))]))))

;; ---- writing ----

(define crcs
  (for/fxvector #:length 256 ([i (in-range 256)])
    (for/fold ([n i]) ([_ (in-range 8)]) (if (fx= 1 (fxand n 1)) (fxxor #xedb88320 (fxrshift n 1)) (fxrshift n 1)))))
(define (crc-of bytes)
  (fxxor #xffffffff
         (for/fold ([crc #xffffffff]) ([b (in-bytes bytes)]) (fxxor (fxvector-ref crcs (fxand (fxxor crc b) 255)) (fxrshift crc 8)))))

;; As it was packed, when that says the truth about it: a file can give another size or sum than its part has.
(define (as-before content)
  (define its (hash-ref origins content #f))
  (and its (= (packed-size its) (bytes-length content)) (= (packed-crc its) (crc-of content)) its))
(define (stored content) (packed content 0 (bytes-length content) 0 (crc-of content) (bytes-length content)))
(define (deflated content)
  (define out (open-output-bytes))
  (define-values (size its-size crc) (deflate (open-input-bytes content) out))
  (packed (get-output-bytes out) 0 its-size 8 crc size))

;; Noon of 1 January 2020 in every file, so that nothing but the parts makes a difference.
(define its-time (arithmetic-shift 12 11))
(define its-date (bitwise-ior (arithmetic-shift 40 9) (arithmetic-shift 1 5) 1))

(define (zip-bytes parts #:stored? [stored? (lambda (_) #f)])
  ;; The pieces, the last one first, each with where it starts and ends in its bytes. They are put together once, at the end: a port that grows would copy
  ;; the whole file over and over.
  (define pieces '())
  (define size 0)
  (define (add! bytes [from 0] [to (bytes-length bytes)]) (set! pieces (cons (vector-immutable bytes from to) pieces)) (set! size (+ size (- to from))))
  (define (put . numbers) (let loop ([l numbers]) (unless (null? l) (add! (integer->integer-bytes (car l) (cadr l) #f #f)) (loop (cddr l)))))
  (define (put-what its name) (put 0 2 (packed-method its) 2 its-time 2 its-date 2 (packed-crc its) 4 (- (packed-to its) (packed-from its)) 4 (packed-size its) 4 (bytes-length name) 2))
  (define written
    (for/list ([p (in-list parts)])
      (define-values (name content) (values (string->bytes/utf-8 (car p)) (cdr p)))
      (define before (if (packed? content) content (as-before content)))
      (define its (cond [(and (bytes? content) (stored? (car p))) (if (and before (eqv? (packed-method before) 0)) before (stored content))] [else (or before (deflated content))]))
      (define at size)
      (put #x04034b50 4 20 2)
      (put-what its name)
      (put 0 2)
      (add! name)
      (add! (packed-file its) (packed-from its) (packed-to its))
      (list name its at)))
  (define directory size)
  (for ([w (in-list written)])
    (define-values (name its at) (apply values w))
    (put #x02014b50 4 20 2 20 2)
    (put-what its name)
    (put 0 2 0 2 0 2 0 2 0 4 at 4)
    (add! name))
  (define count (length written))
  (put #x06054b50 4 0 2 0 2 count 2 count 2 (- size directory) 4 directory 4 0 2)
  (define whole (make-bytes size))
  (for/fold ([end size]) ([p (in-list pieces)])
    (define start (- end (- (vector-ref p 2) (vector-ref p 1))))
    (bytes-copy! whole start (vector-ref p 0) (vector-ref p 1) (vector-ref p 2))
    start)
  whole)
