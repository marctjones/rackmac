#lang racket/base
;; What the start of a picture's file says of it: its size, and how a camera held it. It is read here, in Racket, and nothing is decoded, so a command need not wait and a
;; harmful file can do nothing.
(require racket/contract/base)
(provide
 (contract-out
  ;; Width and height as the picture shows, which is after a camera's turn, or #f when it is no PNG, JPEG, GIF or BMP.
  [picture-extent (-> bytes? (or/c #f (cons/c exact-positive-integer? exact-positive-integer?)))]
  [jpeg-turn (-> bytes? exact-integer?)]))                   ; what the camera says: 1 for one that stands as it should, up to 8

(define (picture-extent bs)
  (define n (bytes-length bs))
  (define (big at size) (and (<= (+ at size) n) (integer-bytes->integer bs #f #t at (+ at size))))
  (define (small at size [signed? #f]) (and (<= (+ at size) n) (integer-bytes->integer bs signed? #f at (+ at size))))
  (define (sized w h) (and w h (positive? w) (positive? h) (cons w h)))
  (cond
    [(regexp-match? #rx#"^\211PNG\r\n\32\n....IHDR" bs) (sized (big 16 4) (big 20 4))]
    [(regexp-match? #rx#"^GIF8[79]a" bs) (sized (small 6 2) (small 8 2))]
    ;; the oldest kind has two bytes for each; a height below zero says that the rows go from the top down
    [(regexp-match? #rx#"^BM" bs)
     (if (eqv? (small 14 4) 12) (sized (small 18 2) (small 20 2)) (let ([w (small 18 4 #t)] [h (small 22 4 #t)]) (sized w (and h (abs h)))))]
    [(regexp-match? #rx#"^\377\330\377" bs)
     (define its
       (let next ([at 2])
         (define mark (big at 2))
         (cond [(or (not mark) (< mark #xFFC0) (= mark #xFFDA)) #f]
               [(= mark #xFFFF) (next (add1 at))]          ; a filling byte
               [(and (<= #xFFC0 mark #xFFCF) (not (memv mark '(#xFFC4 #xFFC8 #xFFCC)))) (sized (big (+ at 7) 2) (big (+ at 5) 2))]
               [else (define long (big (+ at 2) 2)) (and long (>= long 2) (next (+ at 2 long)))])))
     (if (and its (> (jpeg-turn bs) 4)) (cons (cdr its) (car its)) its)]
    [else #f]))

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
