#lang racket/base
;; The drawings of Office 97 to 2003 ([MS-ODRAW]), which are the same in .ppt and .xls files: a tree of records, and the store of all pictures of a file.
;; A record never goes past the one it is in, and there is a limit to how many are looked at.
(require racket/list racket/string "../rackmac-compound/numbers.rkt")
(provide (struct-out rec) looked most-records too-much refuse charge! record-at records inside of-type all-of content long?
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

(define (stored-pictures bs store stream)
  ;; pictures lie beside each other, so all of them are no longer than where they lie
  (define left (+ (bytes-length stream) (bytes-length bs)))
  (define made (make-hash))
  (for/hasheqv ([b (in-list store)] [n (in-naturals 1)])
    (define-values (from-bs at end)
      (cond [(not (and (= (rec-type b) #xF007) (long? b 36))) (values #f 0 0)]
            [(> (- (rec-to b) (rec-from b)) 44) (values bs (+ (rec-from b) 36 (bytes-ref bs (+ (rec-from b) 33))) (rec-to b))]       ; the picture stands right here
            [else (values stream (u32 bs (+ (rec-from b) 28)) (bytes-length stream))]))
    (define p (and from-bs (record-at from-bs at end)))
    (values n
            (cond
              [(not p) "A picture is missing from the file."]
              [else
               (define skip (+ 17 (if (odd? (rec-instance p)) 16 0)))
               (define from (+ (rec-from p) skip))
               (define kind (rec-type p))
               (cond
                 [(memv kind '(#xF01A #xF01B #xF01C)) "A picture in a format that Rackmac does not show (a Windows or Mac drawing) is left out."]
                 [(or (>= from (rec-to p)) (> (- (rec-to p) from) left)) "A picture is too large, or damaged, and is not shown."]
                 [else
                  (hash-ref! made (cons (eq? from-bs bs) from)
                             (lambda ()
                               (set! left (- left (- (rec-to p) from)))
                               (define its (subbytes from-bs from (rec-to p)))
                               (define picture (if (= kind #xF01F) (bitmap-file its) its))
                               (if (and picture (regexp-match? #rx#"^(\211PNG|\377\330\377|GIF8|BM)" picture)) (bytes->immutable-bytes picture)
                                   "A picture in a format that Rackmac does not show is left out.")))])]))))
;; A bitmap without the head that a file of its own has.
(define (bitmap-file its)
  (and (> (bytes-length its) 40)
       (let* ([head (u32 its 0)] [depth (u16 its 14)] [used (if (>= head 40) (u32 its 32) 0)] [colors (if (<= depth 8) (if (zero? used) (expt 2 depth) used) used)])
         (define (n4 n) (integer->integer-bytes (bitwise-and n #xFFFFFFFF) 4 #f #f))
         (bytes-append #"BM" (n4 (+ 14 (bytes-length its))) (n4 0) (n4 (+ 14 head (* 4 colors) (if (and (>= head 40) (= 3 (u32 its 16)) (= head 40)) 12 0))) its))))
