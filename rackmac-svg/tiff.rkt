#lang racket/base
;; TIFF pictures (Adobe's TIFF 6.0, and its supplement for Deflate), which macOS programs put into slides, as a drawing with one picture in it, since Rally does not
;; read them. The first picture of a file is read, of 1, 8 or 16 bits for each part of a pixel: grey, with a table of colours, RGB or CMYK, with opacity or without.
;; Every place and length that a file says is held against the bytes that it has.
(require racket/contract/base racket/fixnum racket/list (only-in file/gunzip inflate) (only-in "bitmap.rkt" pixels-file) "drawing.rkt" "values.rkt")
(provide
 (contract-out
  [looks-like-tiff? (-> bytes? boolean?)]
  [read-tiff (-> bytes? drawing?)]))      ; exn:fail:user says why it cannot be shown

(define most-pixels 25000000)
(define (looks-like-tiff? bs) (regexp-match? #rx#"^(?:II\\*\0|MM\0\\*)" bs))

(define (damaged) (raise-user-error "This picture cannot be shown. The file is damaged."))
(define (unknown) (raise-user-error "This picture is of a kind of TIFF that Rackmac does not show."))

(define (read-tiff bs)
  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:user? e)))) (lambda (_) (damaged))])
    (define-values (pixels w h) (tiff-pixels bs))
    (define-values (wide high) (values (exact->inexact w) (exact->inexact h)))
    (drawing wide high #f (list (photo (shift 0.0 0.0) (list 0.0 0.0 wide high) 'fill (pixels-file pixels w h) #f)) '() 1)))

;; Four bytes for each pixel, red first, and the width and the height.
(define (tiff-pixels bs)
  (define big? (= (bytes-ref bs 0) 77))
  (define (u16 at) (integer-bytes->integer bs #f big? at (+ at 2)))
  (define (u32 at) (integer-bytes->integer bs #f big? at (+ at 4)))
  ;; what the file says of the picture: a number -> its values, whole numbers only
  (define said
    (let ([at (u32 4)])
      (for/hasheqv ([i (in-range (u16 at))])
        (define entry (+ at 2 (* 12 i)))
        (define-values (kind count) (values (u16 (+ entry 2)) (u32 (+ entry 4))))
        (define size (case kind [(1 7) 1] [(3) 2] [(4) 4] [else #f]))
        (define from (if (and size (> (* size count) 4)) (u32 (+ entry 8)) (+ entry 8)))
        (when (and size (> (+ from (* size count)) (bytes-length bs))) (damaged))
        (values (u16 entry) (if size (for/list ([k (in-range count)]) (let ([at (+ from (* size k))]) (case size [(1) (bytes-ref bs at)] [(2) (u16 at)] [else (u32 at)]))) '())))))
  (define (its tag [usual #f]) (let ([v (hash-ref said tag '())]) (if (pair? v) (car v) usual)))
  (define-values (w h) (values (or (its 256) (damaged)) (or (its 257) (damaged))))
  (unless (and (> w 0) (> h 0)) (damaged))
  (when (> (* w h) most-pixels) (raise-user-error "This picture is too large to be shown."))
  (define-values (method meaning samples depth) (values (its 259 1) (its 262 1) (its 277 1) (its 258 1)))
  (define colors (case meaning [(0 1 3) 1] [(2) 3] [(5) 4] [else (unknown)]))
  (unless (and (memv depth '(1 8 16)) (<= colors samples 8) (or (> depth 1) (= samples 1)) (= (its 284 1) 1) (= (its 266 1) 1)
               (andmap (lambda (d) (= d depth)) (hash-ref said 258 '()))
               (= (its 339 1) 1))
    (unknown))
  (define differences? (case (its 317 1) [(1) #f] [(2) (if (= depth 8) #t (unknown))] [else (unknown)]))
  ;; which part of a pixel is its opacity, and whether the colours were multiplied with it
  (define opacity (let ([more (hash-ref said 338 '())]) (index-where more (lambda (kind) (memv kind '(1 2))))))
  (define opacity-at (and opacity (< (+ colors opacity) samples) (+ colors opacity)))
  (define multiplied? (and opacity-at (= (list-ref (hash-ref said 338) opacity) 1)))
  (define table (and (= meaning 3) (list->vector (hash-ref said 320 '()))))
  (when (and table (< (vector-length table) (* 3 (expt 2 (min depth 8))))) (damaged))
  (define table-size (and table (quotient (vector-length table) 3)))

  ;; it is in pieces, strips or tiles, each packed by itself
  (define tiles? (and (its 322) #t))
  (define-values (piece-w piece-h) (if tiles? (values (its 322) (or (its 323) (damaged))) (values w (min h (max 1 (its 278 h))))))
  (unless (and (> piece-w 0) (> piece-h 0) (<= (* piece-w piece-h) (* 2 most-pixels))) (damaged))
  (define row (quotient (+ 7 (* piece-w samples depth)) 8))
  (define step (quotient depth 8))
  (define out (make-bytes (* 4 w h) 255))
  (define-syntax-rule (put! at v) (bytes-set! out at v))
  (define (put-pixel! to r g b a)
    (define (plain v) (if (and multiplied? (< 0 a 255)) (fxmin 255 (fxquotient (fx* 255 v) a)) v))
    (put! to (plain r)) (put! (fx+ to 1) (plain g)) (put! (fx+ to 2) (plain b)) (put! (fx+ to 3) a))
  (define across (quotient (+ w piece-w -1) piece-w))
  (for ([from (in-list (hash-ref said (if tiles? 324 273) '()))] [long (in-list (hash-ref said (if tiles? 325 279) (lambda () (list (bytes-length bs)))))] [k (in-naturals)])
    (define-values (left top) (values (* piece-w (remainder k across)) (* piece-h (quotient k across))))
    (when (< top h)
      (define rows (min piece-h (- h top)))
      (define piece (unpacked bs from (min (bytes-length bs) (+ from long)) method (* row rows)))
      (when differences?
        (for* ([y (in-range rows)] [i (in-range (fx+ (fx* y row) samples) (fx* (fx+ y 1) row))])
          (bytes-set! piece i (fxand 255 (fx+ (bytes-ref piece i) (bytes-ref piece (fx- i samples)))))))
      (for* ([y (in-range rows)] [x (in-range (min piece-w (- w left)))])
        (define to (fx* 4 (fx+ (fx* (fx+ top y) w) (fx+ left x))))
        (define at (fx+ (fx* y row) (if (fx= depth 1) (fxrshift x 3) (fx* (fx* x samples) step))))
        ;; of 16 bits the larger half
        (define (part i) (bytes-ref piece (fx+ at (if (fx= step 2) (fx+ (fx* 2 i) (if big? 0 1)) i))))
        (define a (if opacity-at (part opacity-at) 255))
        (case meaning
          [(2) (put-pixel! to (part 0) (part 1) (part 2) a)]
          [(5) (let ([light (fx- 255 (part 3))])
                 (define (ink v) (fxquotient (fx* light (fx- 255 v)) 255))
                 (put-pixel! to (ink (part 0)) (ink (part 1)) (ink (part 2)) a))]
          [else
           (define v (if (fx= depth 1) (fxand 1 (fxrshift (bytes-ref piece at) (fx- 7 (fxand x 7)))) (part 0)))
           (cond [table (define (of n) (fxrshift (vector-ref table (+ v (* n table-size))) 8)) (put-pixel! to (of 0) (of 1) (of 2) a)]
                 [else (define grey (let ([v (if (fx= depth 1) (fx* 255 v) v)]) (if (fx= meaning 0) (fx- 255 v) v))) (put-pixel! to grey grey grey a)])]))))
  (values out w h))

;; ---- packed bytes -----------------------------------------------------------------------------------

;; So many bytes, with zeros for those that are missing.
(define (unpacked bs from end method size)
  (define out (make-bytes size 0))
  (case method
    [(1) (bytes-copy! out 0 bs from (min end (+ from size)))]
    [(5) (unpack-lzw! bs from end out)]
    [(8 32946)
     ;; two bytes stand before what Deflate wrote; no more is kept than there is room for
     (define at 0)
     (define keep (make-output-port 'pixels always-evt (lambda (b start stop _block? _breaks?)
                                                         (define n (min (- stop start) (- size at)))
                                                         (bytes-copy! out at b start (+ start n))
                                                         (set! at (+ at n))
                                                         (when (and (< n (- stop start)) (= at size)) (raise 'full))
                                                         (- stop start))
                                    void))
     (with-handlers ([(lambda (e) (eq? e 'full)) void]) (inflate (open-input-bytes (subbytes bs (min end (+ from 2)) end)) keep))]
    [(32773) (unpack-runs! bs from end out)]
    [else (unknown)])
  out)

(define (unpack-runs! bs from end out)
  (define size (bytes-length out))
  (let next ([i from] [at 0])
    (when (and (< (add1 i) end) (< at size))
      (define n (bytes-ref bs i))
      (cond [(< n 128) (define long (min (add1 n) (- end i 1) (- size at))) (bytes-copy! out at bs (add1 i) (+ i 1 long)) (next (+ i 2 n) (+ at long))]
            [(= n 128) (next (add1 i) at)]
            [else (define long (min (- 257 n) (- size at))) (define v (bytes-ref bs (add1 i))) (for ([k (in-range at (+ at long))]) (bytes-set! out k v)) (next (+ i 2) (+ at long))]))))

;; Each code stands for some bytes that were written before: where they are in what is out, and how many.
(define-values (clear-code end-code) (values 256 257))
(define (unpack-lzw! bs from end out)
  (define size (bytes-length out))
  (define-values (starts longs) (values (make-fxvector 4096 0) (make-fxvector 4096 0)))
  (let next ([bit (* 8 from)] [width 9] [free 258] [last-at #f] [last-long 0] [at 0])      ; last: what the code before gave
    (when (and (<= (+ bit width) (* 8 end)) (< at size))
      (define i (fxrshift bit 3))
      (define (byte k) (if (< (+ i k) end) (bytes-ref bs (+ i k)) 0))
      (define code (fxand (fxrshift (fx+ (fxlshift (byte 0) 16) (fx+ (fxlshift (byte 1) 8) (byte 2))) (fx- 24 (fx+ (fxand bit 7) width))) (fx- (fxlshift 1 width) 1)))
      (define after (+ bit width))
      (cond
        [(= code clear-code) (next after 9 258 #f 0 at)]
        [(= code end-code) (void)]
        [else
         ;; a new code: what came last, and the first byte of what comes now, which follows it in what is out
         (define more (if (and last-at (< free 4096)) (begin (fxvector-set! starts free last-at) (fxvector-set! longs free (add1 last-long)) (add1 free)) free))
         (define long
           (cond [(< code 256) (bytes-set! out at code) 1]
                 [(< code more)
                  (define-values (start n) (values (fxvector-ref starts code) (min (fxvector-ref longs code) (- size at))))
                  (for ([k (in-range n)]) (bytes-set! out (fx+ at k) (bytes-ref out (fx+ start k))))      ; one by one, as they may overlap
                  n]
                 [else (damaged)]))
         (next after (cond [(>= more 2047) 12] [(>= more 1023) 11] [(>= more 511) 10] [else 9]) more at long (+ at long))]))))
