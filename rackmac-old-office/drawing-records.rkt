#lang racket/base
;; The drawings of Office 97 to 2003 ([MS-ODRAW]), which are the same in .ppt and .xls files: a tree of records, and the store of all pictures of a file.
;; A record never goes past the one it is in, and there is a limit to how many are looked at.
(require racket/list racket/string (only-in file/gunzip inflate) "../rackmac-compound/numbers.rkt" (only-in "../rackmac-svg/main.rkt" looks-like-drawing?) (only-in "../rackmac-svg/metafile.rkt" metafile-with-size))
(provide (struct-out rec) looked most-records too-much refuse charge! record-at records inside of-type all-of content long?
         settings              ; bytes, the records in a shape, and what holds already -> the number of each setting -> what it says: a number, or (from . to) of a longer one
         crop-of               ; those settings -> what is cut off a picture, left, top, right and bottom, as parts of it, or #f
         stored-picture        ; bytes and a record of a store, or of a picture itself -> bytes, or a sentence that says why it is not shown
         stored-pictures)      ; bytes, the records of the store, and the stream that pictures lie in -> number -> bytes, or a sentence that says why it is not shown

(define most-records 3000000)
(define too-much "This file has more in it than can be shown here.")
(define (refuse . said) (raise-user-error (string-append* said)))

;; from, to: of what it holds.
(struct rec (instance type from to))
(define looked (make-parameter #f))           ; a box: how many more may be looked at
(define (charge! purse n)
  (define left (- (unbox (purse)) n))
  (set-box! (purse) left)
  (when (negative? left) (refuse too-much)))
(define (record-at bs i end)
  (and (<= 0 i (- end 8))
       (let ([to (+ i 8 (u32 bs (+ i 4)))])
         (charge! looked 1)
         (and (<= to end) (rec (quotient (u16 bs i) 16) (u16 bs (+ i 2)) (+ i 8) to)))))
(define (records bs from to) (let loop ([i from]) (let ([r (record-at bs i to)]) (if r (cons r (loop (rec-to r))) '()))))
(define (inside bs r) (if r (records bs (rec-from r) (rec-to r)) '()))
(define (of-type rs type [instance #f]) (findf (lambda (r) (and (= type (rec-type r)) (or (not instance) (= instance (rec-instance r))))) rs))
(define (all-of rs type) (filter (lambda (r) (= type (rec-type r))) rs))
(define (content bs r) (subbytes bs (rec-from r) (rec-to r)))
(define (long? r n) (and r (>= (- (rec-to r) (rec-from r)) n)))

(define (settings bs k under)
  (for/fold ([h under]) ([r (in-list k)] #:when (memv (rec-type r) '(#xF00B #xF121 #xF122))) (settings-in bs r h)))
(define (settings-in bs r under)
  (define count (min (rec-instance r) (quotient (- (rec-to r) (rec-from r)) 6)))
  (for/fold ([h under] [long (+ (rec-from r) (* 6 count))] #:result h) ([i (in-range count)])
    (define at (+ (rec-from r) (* 6 i)))
    (define id (u16 bs at))
    (define key (bitwise-and id #x3FFF))
    (define v (u32 bs (+ at 2)))
    (cond [(bitwise-bit-set? id 15) (define end (min (rec-to r) (+ long v (if (array-without-head? bs long v (rec-to r)) 6 0)))) (values (hash-set h key (cons long end)) end)]
          [else (values (with-setting h key v) long)])))
;; Some lists say of themselves only how long their items are together, without the six bytes in front.
(define (array-without-head? bs at long end) (and (> long 0) (<= (+ at 6) end) (= long (* (u16 bs at) (let ([n (u16 bs (+ at 4))]) (if (= n #xFFF0) 4 n))))))
(define (with-setting h key v)
    (cond ;; switches: only those that it says something of
          [(= 63 (remainder key 64)) (let ([said (quotient v 65536)] [old (hash-ref h key 0)])
                                       (if (exact-integer? old) (hash-set h key (bitwise-ior (bitwise-and old (bitwise-not said)) (bitwise-and v #xFFFF) (arithmetic-shift (bitwise-ior said (quotient old 65536)) 16))) h))]
          [else (hash-set h key v)]))

(define (crop-of h)
  (define (part key) (define n (hash-ref h key 0)) (if (exact-integer? n) (/ (if (> n #x7FFFFFFF) (- n #x100000000) n) 65536) 0))
  (define all (map part '(258 256 259 257)))
  (and (ormap (lambda (n) (not (zero? n))) all) (andmap (lambda (n) (< -1 n 1)) all) all))

(define (stored-pictures bs store stream)
  ;; pictures lie beside each other, so all of them are no longer than where they lie
  (define left (+ (bytes-length stream) (bytes-length bs)))
  (define made (make-hash))
  (for/hasheqv ([b (in-list store)] [n (in-naturals 1)])
    (define-values (from-bs p) (picture-record bs b stream))
    (values n
            (cond
              [(not p) "A picture is missing from the file."]
              [(> (- (rec-to p) (rec-from p)) left) too-large]
              [else (hash-ref! made (cons (eq? from-bs bs) (rec-from p))
                               (lambda ()
                                 (set! left (- left (- (rec-to p) (rec-from p))))
                                 (picture-in from-bs p)))]))))
(define (stored-picture bs b) (let-values ([(from-bs p) (picture-record bs b #"")]) (if p (picture-in from-bs p) "A picture is missing from the file.")))
;; What a record of the store tells of: where the picture's own record is.
(define (picture-record bs b stream)
  (define-values (from-bs at end)
    (cond [(not (= (rec-type b) #xF007)) (values (and (<= #xF018 (rec-type b) #xF117) bs) (- (rec-from b) 8) (rec-to b))]
          [(not (long? b 36)) (values #f 0 0)]
          [(> (- (rec-to b) (rec-from b)) 44) (values bs (+ (rec-from b) 36 (bytes-ref bs (+ (rec-from b) 33))) (rec-to b))]       ; the picture stands right here
          [else (values stream (u32 bs (+ (rec-from b) 28)) (bytes-length stream))]))
  (values from-bs (and from-bs (record-at from-bs at end))))
(define too-large "A picture is too large, or damaged, and is not shown.")
(define (picture-in bs p)
  (define kind (rec-type p))
  (define from (+ (rec-from p) 17 (if (odd? (rec-instance p)) 16 0)))
  (cond
    [(= kind #xF01C) "A picture in a format that Rackmac does not show (PICT, a Mac drawing) is left out."]
    [(memv kind '(#xF01A #xF01B)) (drawing-in bs (sub1 from) (rec-to p))]
    [(>= from (rec-to p)) too-large]
    [else
     (define its (subbytes bs from (rec-to p)))
     (define picture (if (= kind #xF01F) (bitmap-file its) its))
     (if (and picture (regexp-match? #rx#"^(\211PNG|\377\330\377|GIF8|BM)" picture)) (bytes->immutable-bytes picture)
         "A picture in a format that Rackmac does not show is left out.")]))
;; [MS-ODRAW] 2.2.31: before a Windows drawing, how long it is, its box in its own units, its size (914400 to an inch), and whether it is packed.
(define most-of-drawing (* 32 1024 1024))
(define (drawing-in bs from end)
  (define packed-from (+ from 34))
  (cond
    [(> packed-from end) too-large]
    [else
     (define-values (long packed) (values (u32 bs from) (min (u32 bs (+ from 28)) (- end packed-from))))
     (define its
       (cond [(not (zero? (bytes-ref bs (+ from 32)))) (subbytes bs packed-from (+ packed-from packed))]
             [(or (> long most-of-drawing) (< packed 6)) #f]
             [else (unpacked bs (+ packed-from 2) (+ packed-from packed) long)]))       ; after the two bytes of zlib's head
     (define (s32 at) (integer-bytes->integer bs #t #f at (+ at 4)))
     (define-values (left right wide) (values (s32 (+ from 4)) (s32 (+ from 12)) (s32 (+ from 20))))
     (define sized
       (if (and its (< left right) (positive? wide)) (metafile-with-size its (list left (s32 (+ from 8)) right (s32 (+ from 16))) (/ (* 914400 (- right left)) wide)) its))
     (if (and sized (looks-like-drawing? sized)) (bytes->immutable-bytes sized) too-large)]))
;; No more than it says that it is; what was there before the damage, when it is damaged.
(define (unpacked bs from end long)
  (define out (open-output-bytes))
  (define size 0)
  (define to (make-output-port 'unpacked always-evt
                               (lambda (b from end _wait? _break?)
                                 (set! size (+ size (- end from)))
                                 (when (> size long) (error 'unpacked "too large"))
                                 (write-bytes b out from end)
                                 (- end from))
                               void))
  (with-handlers ([exn:fail? void]) (inflate (open-input-bytes (subbytes bs from end)) to))
  (get-output-bytes out))
;; A bitmap without the head that a file of its own has.
(define (bitmap-file its)
  (and (> (bytes-length its) 40)
       (let* ([head (u32 its 0)] [depth (u16 its 14)] [used (if (>= head 40) (u32 its 32) 0)] [colors (if (<= depth 8) (if (zero? used) (expt 2 depth) used) used)])
         (define (n4 n) (integer->integer-bytes (bitwise-and n #xFFFFFFFF) 4 #f #f))
         (bytes-append #"BM" (n4 (+ 14 (bytes-length its))) (n4 0) (n4 (+ 14 head (* 4 colors) (if (and (>= head 40) (= 3 (u32 its 16)) (= head 40)) 12 0))) its))))
