#lang racket/base
;; Numbers and words as old Office files have them, the lowest byte first. Raises exn:fail:user where the file ends before they do.
(provide u16 s16 u32 s32 utf-16->string)
(define (number bs i size signed?)
  (if (<= 0 i (- (bytes-length bs) size)) (integer-bytes->integer bs signed? #f i (+ i size)) (raise-user-error "This file is damaged.")))
(define (u16 bs i) (number bs i 2 #f))
(define (s16 bs i) (number bs i 2 #t))
(define (u32 bs i) (number bs i 4 #f))
(define (s32 bs i) (number bs i 4 #t))
;; Half of a pair without its other half is shown as what cannot be read.
(define (utf-16->string bs [from 0] [to (bytes-length bs)])
  (define end (- to (remainder (- to from) 2)))
  (define out (open-output-string))
  (let loop ([i from])
    (when (< i end)
      (define c (u16 bs i))
      (define d (if (and (<= #xD800 c #xDBFF) (<= (+ i 4) end)) (u16 bs (+ i 2)) 0))
      (cond
        [(<= #xDC00 d #xDFFF) (write-char (integer->char (+ #x10000 (* 1024 (- c #xD800)) (- d #xDC00))) out) (loop (+ i 4))]
        [else (write-char (if (<= #xD800 c #xDFFF) #\uFFFD (integer->char c)) out) (loop (+ i 2))])))
  (get-output-string out))
