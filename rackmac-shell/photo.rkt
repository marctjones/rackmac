#lang racket/base
;; A photo as it is to be seen. A camera may write one lying down and say beside it how to turn it (Exif, tag 274). Rackmac's own drawing goes by that, and other
;; programs that show a slide do not.
(require racket/contract/base (only-in "../rackmac-kernel/window.rkt" kernels-own) "elsewhere.rkt" "picture-change.rkt" "picture-made.rkt")
(provide
 (contract-out
  [jpeg-turn (-> bytes? exact-integer?)]                     ; what the camera says: 1 for one that stands as it should, up to 8
  [picture-upright (-> bytes? (or/c string? bytes?))]))      ; the same bytes, or the photo written anew the right way up; it takes its time. A string says why not

(define (jpeg-turn bs)
  (define n (bytes-length bs))
  (define (two at) (if (<= (+ at 2) n) (integer-bytes->integer bs #f #t at (+ at 2)) 0))
  ;; the segments one after another, up to the one that begins the picture itself
  (if (not (and (> n 4) (= (two 0) #xFFD8)))
      1
      (let next ([at 2])
        (define mark (two at))
        (define long (two (+ at 2)))
        (cond
          [(or (< mark #xFFC0) (= mark #xFFDA) (< long 2) (> (+ at 4) n)) 1]
          [(and (= mark #xFFE1) (regexp-match? #rx#"^Exif\0\0" bs (+ at 4))) (turn-in bs (+ at 10) (min n (+ at 2 long)))]
          [else (next (+ at 2 long))]))))
(define (turn-in bs start end)
  (define big? (and (<= (+ start 2) end) (equal? (subbytes bs start (+ start 2)) #"MM")))
  (define (whole at size) (if (<= start at (- end size)) (integer-bytes->integer bs #f big? at (+ at size)) 0))
  (define table (+ start (whole (+ start 4) 4)))
  (or (for/first ([i (in-range (whole table 2))] #:when (= (whole (+ table 2 (* 12 i)) 2) 274))
        (let ([v (whole (+ table 10 (* 12 i)) 2)]) (if (<= 1 v 8) v 1)))
      1))

(define picture-upright
  (kernels-own
   (lambda (bytes) (if (= (jpeg-turn bytes) 1) bytes (elsewhere 'write-picture #:parallel? #f (lambda () (changed-file bytes 'jpeg no-change)))))))
