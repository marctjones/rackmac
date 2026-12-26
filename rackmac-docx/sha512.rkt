#lang racket/base
;; SHA-512 and SHA-384 (FIPS 180-4), which Racket does not have and Word uses for the passwords of restrictions. A word of 64 bits is two fixnums of 32, since one of 64
;; would be allocated each time, and a password takes 100,000 rounds.
(require racket/contract/base racket/fixnum racket/list racket/math)
(provide (contract-out [sha512-bytes (-> bytes? bytes?)]
                       [sha384-bytes (-> bytes? bytes?)]))

;; ---- the constants: the first 64 bits of what follows the point in the roots of the first primes ----------

(define primes
  (let loop ([n 2] [found '()])
    (cond [(= (length found) 80) (reverse found)]
          [(for/or ([p (in-list found)]) (zero? (remainder n p))) (loop (add1 n) found)]
          [else (loop (add1 n) (cons n found))])))
(define two^64 (expt 2 64))
(define (cube-root n)          ; the largest whole number whose cube is not more than n
  (let loop ([low 0] [high (expt 2 (add1 (quotient (integer-length n) 3)))])
    (define middle (quotient (+ low high) 2))
    (cond [(= (- high low) 1) low] [(<= (expt middle 3) n) (loop middle high)] [else (loop low middle)])))
(define (high n) (arithmetic-shift n -32))
(define (low n) (bitwise-and n #xFFFFFFFF))
(define (halves words) (apply fxvector (append-map (lambda (w) (list (high w) (low w))) words)))
(define of-rounds (halves (map (lambda (p) (modulo (cube-root (* p (expt 2 192))) two^64)) primes)))
(define (roots primes) (halves (map (lambda (p) (modulo (integer-sqrt (* p (expt 2 128))) two^64)) primes)))
(define start-512 (roots (take primes 8)))
(define start-384 (roots (take (drop primes 8) 8)))

;; ---- blocks of 128 bytes ----------------------------------------------------------------------------------

(define-syntax-rule (word n) (fxand n #xFFFFFFFF))
;; The high half of (hi, lo) turned right by n bits, for n under 32; the low half is that of (lo, hi). For more than 32 the two are given the other way round.
(define-syntax-rule (turned hi lo n) (fxior (fxrshift hi n) (fxlshift (fxand lo (fx- (fxlshift 1 n) 1)) (fx- 32 n))))

(define (block! state w data at)
  (for ([i (in-range 32)])
    (fxvector-set! w i (integer-bytes->integer data #f #t (+ at (* 4 i)) (+ at (* 4 i) 4))))
  (for ([i (in-range 32 160 2)])
    (define-syntax-rule (hi back) (fxvector-ref w (fx- i (fx* 2 back))))
    (define-syntax-rule (lo back) (fxvector-ref w (fx+ 1 (fx- i (fx* 2 back)))))
    (define-values (ah al bh bl) (values (hi 15) (lo 15) (hi 2) (lo 2)))
    (define s0h (fxxor (turned ah al 1) (turned ah al 8) (fxrshift ah 7)))
    (define s0l (fxxor (turned al ah 1) (turned al ah 8) (turned al ah 7)))
    (define s1h (fxxor (turned bh bl 19) (turned bl bh 29) (fxrshift bh 6)))
    (define s1l (fxxor (turned bl bh 19) (turned bh bl 29) (turned bl bh 6)))
    (define sum (fx+ (fx+ s0l s1l) (fx+ (lo 16) (lo 7))))
    (fxvector-set! w (fx+ i 1) (word sum))
    (fxvector-set! w i (word (fx+ (fxrshift sum 32) (fx+ (fx+ s0h s1h) (fx+ (hi 16) (hi 7)))))))
  (define-syntax-rule (was i) (fxvector-ref state i))
  (let loop ([i 0] [ah (was 0)] [al (was 1)] [bh (was 2)] [bl (was 3)] [ch (was 4)] [cl (was 5)] [dh (was 6)] [dl (was 7)]
                   [eh (was 8)] [el (was 9)] [fh (was 10)] [fl (was 11)] [gh (was 12)] [gl (was 13)] [hh (was 14)] [hl (was 15)])
    (cond
      [(fx< i 160)
       (define s1h (fxxor (turned eh el 14) (turned eh el 18) (turned el eh 9)))
       (define s1l (fxxor (turned el eh 14) (turned el eh 18) (turned eh el 9)))
       (define one-l (fx+ (fx+ (fx+ hl s1l) (fxxor (fxand el fl) (fxand (fxxor el #xFFFFFFFF) gl))) (fx+ (fxvector-ref of-rounds (fx+ i 1)) (fxvector-ref w (fx+ i 1)))))
       (define one-h (fx+ (fx+ (fx+ (fx+ hh s1h) (fxxor (fxand eh fh) (fxand (fxxor eh #xFFFFFFFF) gh))) (fx+ (fxvector-ref of-rounds i) (fxvector-ref w i))) (fxrshift one-l 32)))
       (define s0h (fxxor (turned ah al 28) (turned al ah 2) (turned al ah 7)))
       (define s0l (fxxor (turned al ah 28) (turned ah al 2) (turned ah al 7)))
       (define new-el (fx+ dl (word one-l)))
       (define new-al (fx+ (word one-l) (fx+ s0l (fxxor (fxand al bl) (fxand al cl) (fxand bl cl)))))
       (loop (fx+ i 2)
             (word (fx+ (fx+ (word one-h) (fxrshift new-al 32)) (fx+ s0h (fxxor (fxand ah bh) (fxand ah ch) (fxand bh ch))))) (word new-al)
             ah al bh bl ch cl
             (word (fx+ (fx+ dh (word one-h)) (fxrshift new-el 32))) (word new-el)
             eh el fh fl gh gl)]
      [else
       (for ([now (in-list (list ah bh ch dh eh fh gh hh))] [now-low (in-list (list al bl cl dl el fl gl hl))] [i (in-range 0 16 2)])
         (define sum (fx+ (was (fx+ i 1)) now-low))
         (fxvector-set! state (fx+ i 1) (word sum))
         (fxvector-set! state i (word (fx+ (fx+ (was i) now) (fxrshift sum 32)))))])))

(define (digest data start size)
  (define n (bytes-length data))
  (define all (make-bytes (* 128 (exact-ceiling (/ (+ n 17) 128))) 0))
  (bytes-copy! all 0 data)
  (bytes-set! all n #x80)
  (integer->integer-bytes (* 8 n) 8 #f #t all (- (bytes-length all) 8))
  (define-values (state w) (values (fxvector-copy start) (make-fxvector 160)))
  (for ([at (in-range 0 (bytes-length all) 128)]) (block! state w all at))
  (define out (make-bytes 64))
  (for ([v (in-fxvector state)] [i (in-naturals)]) (integer->integer-bytes v 4 #f #t out (* 4 i)))
  (subbytes out 0 size))
(define (sha512-bytes data) (digest data start-512 64))
(define (sha384-bytes data) (digest data start-384 48))
