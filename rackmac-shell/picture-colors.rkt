#lang racket/base
;; What a PNG or JPEG file says of its colours, put into the file that takes its place. Rally reads the numbers of the pixels as they are and writes them
;; without saying which colours they mean, so a phone's photo would come out paler. Pure.
(require racket/contract/base)
(provide (contract-out [with-colors-of (-> bytes? (or/c 'png 'jpeg) bytes? bytes?)]))   ; the old file, their format, the new file

(define (with-colors-of old format new)
  (define said (if (eq? format 'png) (png-colors old) (jpeg-colors old)))
  (define at (if (eq? format 'png) png-start (jpeg-start new)))
  (if (null? said) new (apply bytes-append (subbytes new 0 at) (append said (list (subbytes new at))))))

(define (number bs at size) (if (= size 2) (integer-bytes->integer bs #f #t at (+ at 2)) (integer-bytes->integer bs #f #t at (+ at 4))))

;; ---- PNG --------------------------------------------------------------------------------------------

;; A chunk is its length, its name, what it holds and a checksum. The first is the header, of 13 bytes.
(define png-start (+ 8 12 13))
(define color-type-at (+ 8 8 9))
(define (png-colors bs)
  (define n (bytes-length bs))
  (define gray? (and (> n png-start) (memv (bytes-ref bs color-type-at) '(0 4))))      ; its profile is for grays, and what Rally writes is in colour
  (let next ([at png-start])
    (define end (and (<= (+ at 12) n) (+ at 12 (number bs at 4))))
    (define name (and end (<= end n) (subbytes bs (+ at 4) (+ at 8))))
    (cond [(or (not name) (member name '(#"IDAT" #"IEND"))) '()]
          [(member name (if gray? '(#"pHYs") '(#"iCCP" #"sRGB" #"gAMA" #"cHRM" #"pHYs"))) (cons (subbytes bs at end) (next end))]   ; pHYs: pixels to a metre
          [else (next end)])))

;; ---- JPEG -------------------------------------------------------------------------------------------

;; A segment is 255, its kind, its length, which counts itself, and what it holds. A profile may take several, each numbered.
(define (segment-end bs at)
  (and (<= (+ at 4) (bytes-length bs)) (= (bytes-ref bs at) 255)
       (let ([end (+ at 2 (number bs (+ at 2) 2))]) (and (>= end (+ at 4)) (<= end (bytes-length bs)) end))))
(define profile-name #"ICC_PROFILE\0")
(define scan 218)
(define (jpeg-colors bs)
  (define all
    (let next ([at 2])
      (define end (segment-end bs at))
      (cond [(or (not end) (= (bytes-ref bs (add1 at)) scan)) '()]
            [(and (= (bytes-ref bs (add1 at)) 226) (regexp-match? (byte-regexp (bytes-append #"^" (regexp-quote profile-name))) bs (+ at 4) end)) (cons (subbytes bs at end) (next end))]
            [else (next end)])))
  (define colors-at (+ 4 (bytes-length profile-name) 2 16))      ; where a profile says whether it is for red, green and blue
  (if (and (pair? all) (> (bytes-length (car all)) (+ colors-at 4)) (equal? (subbytes (car all) colors-at (+ colors-at 4)) #"RGB ")) all '()))
;; After the segment that has to be the first.
(define (jpeg-start bs) (or (and (> (bytes-length bs) 4) (= (bytes-ref bs 3) 224) (segment-end bs 2)) 2))
