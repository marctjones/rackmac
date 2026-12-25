#lang racket/base
;; The bitmaps inside a metafile (metafile.rkt), which are those of a .bmp file without its first head: as a .bmp file, or as pixels that can be put together
;; with a mask. The sizes that one says are held against the bytes that it has.
(require racket/contract/base racket/fixnum racket/unsafe/ops)
(provide
 (contract-out
  [struct bitmap ([source bytes?] [head-at exact-nonnegative-integer?] [bits-at exact-nonnegative-integer?] [end exact-nonnegative-integer?]
                  [width exact-positive-integer?] [height exact-positive-integer?] [upright? boolean?] [depth exact-nonnegative-integer?] [method exact-nonnegative-integer?])
    #:omit-constructor]
  ;; The one whose head is at a place. bits-at: where its bits are, or #f where they follow the head. #f: it is damaged, or of a kind that is not known.
  [bitmap-at (-> bytes? exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?) exact-nonnegative-integer? (or/c #f bitmap?))]
  [bitmap-file (-> bitmap? bytes?)]
  ;; Four bytes each, red first, from the top left. Without opacity of its own it is 255, or what the fourth byte says with own-opacity?.
  [bitmap-pixels (->* (bitmap?) (#:own-opacity? boolean?) (or/c #f bytes?))]
  [pixels-file (-> bytes? exact-positive-integer? exact-positive-integer? bytes?)]      ; a .bmp file that keeps their opacity
  [bitmap-average (-> bitmap? (or/c #f (list/c byte? byte? byte?)))]))

(struct bitmap (source head-at bits-at end width height upright? depth method))
(define most-pixels 16000000)

(define (u16 bs at) (integer-bytes->integer bs #f #f at (+ at 2)))
(define (u32 bs at) (integer-bytes->integer bs #f #f at (+ at 4)))
(define (s32 bs at) (integer-bytes->integer bs #t #f at (+ at 4)))
(define (u32-bytes n) (integer->integer-bytes n 4 #f #f))

(define-values (plain runs-of-8 runs-of-4 with-masks jpeg png) (values 0 1 2 3 4 5))
(define (row-bytes width depth) (* 4 (quotient (+ 31 (* width depth)) 32)))
(define (old-head? b) (= (u32 (bitmap-source b) (bitmap-head-at b)) 12))
;; How many colours its table has, and where that begins, from its head.
(define (colors-of bs head-at)
  (define head (u32 bs head-at))
  (define old? (= head 12))
  (define depth (u16 bs (+ head-at (if old? 10 14))))
  (define said (if old? 0 (u32 bs (+ head-at 32))))
  (define masks (if (and (= head 40) (= (u32 bs (+ head-at 16)) with-masks)) 12 0))
  (values (if (<= depth 8) (if (<= 1 said (expt 2 depth)) said (expt 2 depth)) (min said 256)) (+ head-at head masks) (if old? 3 4)))

(define (bitmap-at bs head-at bits-at end0)
  (define end (min end0 (bytes-length bs)))
  (define head (and (<= (+ head-at 12) end) (u32 bs head-at)))
  (cond
    [(not head) #f]
    [(not (or (= head 12) (and (<= 40 head 124) (<= (+ head-at head) end)))) #f]
    [else
     (define old? (= head 12))
     (define-values (w h depth method)
       (if old?
           (values (u16 bs (+ head-at 4)) (u16 bs (+ head-at 6)) (u16 bs (+ head-at 10)) plain)
           (values (s32 bs (+ head-at 4)) (s32 bs (+ head-at 8)) (u16 bs (+ head-at 14)) (u32 bs (+ head-at 16)))))
     (define high (abs h))
     (cond
       [(not (and (> w 0) (> high 0) (<= (* w high) most-pixels) (<= method png)
                  (or (>= method jpeg) (memv depth '(1 4 8 16 24 32))))) #f]
       [else
        (define-values (colors table-at each) (colors-of bs head-at))
        (define from (or bits-at (+ table-at (* colors each))))
        (define needs (if (memv method (list plain with-masks)) (* high (row-bytes w depth)) 1))
        (and (<= (+ table-at (if (<= depth 8) (* colors each) 0)) end) (<= (+ from needs) end)
             (bitmap bs head-at from end w high (negative? h) depth method))])]))

(define (bitmap-file b)
  (define bs (bitmap-source b))
  (cond
    [(>= (bitmap-method b) jpeg) (subbytes bs (bitmap-bits-at b) (bitmap-end b))]
    [else
     (define-values (colors table-at each) (colors-of bs (bitmap-head-at b)))
     (define head (subbytes bs (bitmap-head-at b) (min (bitmap-bits-at b) (+ table-at (* colors each)))))
     (define bits (subbytes bs (bitmap-bits-at b) (bitmap-end b)))
     (define from (+ 14 (bytes-length head)))
     (bytes-append #"BM" (u32-bytes (+ from (bytes-length bits))) #"\0\0\0\0" (u32-bytes from) head bits)]))

;; ---- pixels -----------------------------------------------------------------------------------------

(define (bitmap-pixels b #:own-opacity? [own? #f])
  (define bs (bitmap-source b))
  (define-values (w h depth method) (values (bitmap-width b) (bitmap-height b) (bitmap-depth b) (bitmap-method b)))
  (define-values (colors table-at each) (colors-of bs (bitmap-head-at b)))
  (define out (make-bytes (* 4 w h) 255))
  (define (at x y) (* 4 (+ x (* w (if (bitmap-upright? b) y (- h 1 y))))))
  (define (put! x y r g b) (let ([i (at x y)]) (bytes-set! out i r) (bytes-set! out (+ i 1) g) (bytes-set! out (+ i 2) b)))
  (define (put-color! x y n)
    (define i (+ table-at (* each n)))
    (if (and (< n colors) (<= (+ i 3) (bitmap-end b))) (put! x y (bytes-ref bs (+ i 2)) (bytes-ref bs (+ i 1)) (bytes-ref bs i)) (put! x y 0 0 0)))
  (define row (row-bytes w depth))
  (define (row-at y) (+ (bitmap-bits-at b) (* y row)))
  (cond
    [(>= method jpeg) #f]
    [(memv method (list runs-of-8 runs-of-4))
     (unpack-runs bs (bitmap-bits-at b) (bitmap-end b) w h (= method runs-of-4) put-color!)
     out]
    [(<= depth 8)
     (define mask (sub1 (expt 2 depth)))
     (for* ([y (in-range h)] [from (in-value (row-at y))] [x (in-range w)])
       (define bit (* x depth))
       (put-color! x y (fxand mask (fxrshift (bytes-ref bs (+ from (fxrshift bit 3))) (- 8 depth (fxand bit 7))))))
     out]
    [(and (= depth 24) (= method plain))
     (for ([y (in-range h)])
       (define from (row-at y))
       (for ([x (in-range w)])
         (define i (unsafe-fx+ from (unsafe-fx* 3 x)))
         (put! x y (bytes-ref bs (+ i 2)) (bytes-ref bs (+ i 1)) (bytes-ref bs i))))
     out]
    [else
     ;; which bits of a pixel are red, green and blue
     (define masks-at (+ (bitmap-head-at b) 40))
     (define-values (red green blue)
       (cond [(= method with-masks) (values (part-of (u32 bs masks-at)) (part-of (u32 bs (+ masks-at 4))) (part-of (u32 bs (+ masks-at 8))))]
             [(= depth 16) (values (part-of #x7C00) (part-of #x3E0) (part-of #x1F))]
             [else (values (part-of #xFF0000) (part-of #xFF00) (part-of #xFF))]))
     (define size (quotient depth 8))
     (for ([y (in-range h)])
       (define from (row-at y))
       (for ([x (in-range w)])
         (define i (+ from (* size x)))
         (define v (if (= size 2) (u16 bs i) (u32 bs i)))
         (put! x y (red v) (green v) (blue v))
         (when (and own? (= size 4)) (bytes-set! out (+ 3 (at x y)) (bytes-ref bs (+ i 3))))))
     out]))
;; Takes the part of a number that the mask says, as 0 to 255.
(define (part-of mask)
  (define down (if (zero? mask) 0 (let loop ([n 0]) (if (bitwise-bit-set? mask n) n (loop (add1 n))))))
  (define most (arithmetic-shift mask (- down)))
  (cond [(zero? mask) (lambda (_) 0)]
        [(= most 255) (lambda (v) (fxand 255 (fxrshift v down)))]
        [else (lambda (v) (quotient (* 255 (bitwise-and most (arithmetic-shift v (- down)))) most))]))

;; Lines of equal pixels, or of ones that are said singly.
(define (unpack-runs bs from end w h halves? put!)
  (define (half b first?) (if first? (fxrshift b 4) (fxand b 15)))
  (define (put-in! x y n) (when (and (< x w) (< y h)) (put! x y n)))
  (let loop ([at from] [x 0] [y 0])
    (when (and (<= (+ at 2) end) (< y h))
      (define-values (count what) (values (bytes-ref bs at) (bytes-ref bs (add1 at))))
      (cond
        [(positive? count)
         (for ([i (in-range count)]) (put-in! (+ x i) y (if halves? (half what (even? i)) what)))
         (loop (+ at 2) (+ x count) y)]
        [(= what 0) (loop (+ at 2) 0 (add1 y))]
        [(= what 1) (void)]
        [(= what 2) (when (<= (+ at 4) end) (loop (+ at 4) (+ x (bytes-ref bs (+ at 2))) (+ y (bytes-ref bs (+ at 3)))))]
        [else
         (define long (if halves? (quotient (add1 what) 2) what))
         (when (<= (+ at 2 long) end)
           (for ([i (in-range what)]) (put-in! (+ x i) y (if halves? (half (bytes-ref bs (+ at 2 (quotient i 2))) (even? i)) (bytes-ref bs (+ at 2 i)))))
           (loop (+ at 2 long (if (odd? long) 1 0)) (+ x what) y))]))))

(define (pixels-file pixels w h)
  (define size (* 4 w h))
  (define out (make-bytes (+ 122 size) 0))
  (define (put! at v) (integer->integer-bytes v 4 #f #f out at))
  (bytes-copy! out 0 #"BM")
  (put! 2 (+ 122 size)) (put! 10 122) (put! 14 108) (put! 18 w) (integer->integer-bytes (- h) 4 #t #f out 22)
  (integer->integer-bytes 1 2 #f #f out 26) (integer->integer-bytes 32 2 #f #f out 28)
  (put! 30 with-masks) (put! 34 size)
  ;; which byte is which, and that the colours are those of a screen
  (put! 54 #xFF) (put! 58 #xFF00) (put! 62 #xFF0000) (put! 66 #xFF000000) (put! 70 #x73524742)
  (bytes-copy! out 122 pixels)
  out)

(define (bitmap-average b)
  (define pixels (and (<= (* (bitmap-width b) (bitmap-height b)) 65536) (bitmap-pixels b)))
  (define n (* (bitmap-width b) (bitmap-height b)))
  (and pixels (for/list ([part (in-range 3)]) (quotient (for/sum ([i (in-range part (bytes-length pixels) 4)]) (bytes-ref pixels i)) n))))
