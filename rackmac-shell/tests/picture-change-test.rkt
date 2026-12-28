#lang racket/base
;; What a crop, a turn and a new size make of a picture: the arithmetic, the frame, and the pixels and files that come of it.
(require "isolated.rkt" "part-code.rkt" (only-in "support.rkt" start-shell!) rackunit racket/list racket/match
         (only-in "../../rally/rally/draw.rkt" picture-pixels picture-size pixels->picture read-picture write-picture)
         "../picture-change.rkt" "../picture-colors.rkt" "../photo-facts.rkt" "../picture-made.rkt" "../shown-picture.rkt")

(start-shell!)
(part-names 'pictures "change.rkt" changed-size turned cropped resized)
(part-names 'pictures "crop.rkt" crop-grip-at frame-dragged)

(define-syntax-rule (values->list e) (call-with-values (lambda () e) list))
(define (size-of c) (values->list (changed-size c 100 40)))
(define (cut c . rect) (cropped c 100 40 rect))

(test-case "turning"
  (check-equal? (size-of (turned no-change 1)) '(40 100))
  (check-equal? (size-of (turned no-change 2)) '(100 40))
  (check-equal? (for/fold ([c no-change]) ([_ 4]) (turned c 1)) no-change)
  (check-equal? (turned (turned no-change -1) 1) no-change)
  (check-equal? (size-of (turned (resized no-change 100 40 50) 1)) '(20 50)))

(test-case "a new width keeps the shape"
  (check-equal? (size-of (resized no-change 100 40 50)) '(50 20))
  (check-equal? (size-of (resized no-change 100 40 1)) '(1 1))
  (check-equal? (resized (resized no-change 100 40 50) 100 40 100) no-change "its own width is no change"))

(test-case "a crop is kept in the file's own pixels"
  (check-equal? (picture-change-crop (cut no-change 10 5 30 20)) '(10 5 30 20))
  (check-equal? (cut no-change 0 0 100 40) no-change)
  (check-equal? (picture-change-crop (cut (cut no-change 10 5 30 20) 2 3 10 10)) '(12 8 10 10))
  (check-equal? (picture-change-crop (cut no-change 90 30 50 50)) '(90 30 10 10) "no more than there is")
  ;; twice the size, and then a part of that
  (define larger (cut (resized no-change 100 40 200) 20 10 60 40))
  (check-equal? (picture-change-crop larger) '(10 5 30 20))
  (check-equal? (size-of larger) '(60 40)))

;; ---- the frame --------------------------------------------------------------------------------------

(test-case "the frame is held by a side, a corner or the middle"
  (define frame '(10 10 50 20))
  (check-equal? (crop-grip-at frame 10 20 2) '(left))
  (check-equal? (crop-grip-at frame 61 31 2) '(right bottom))
  (check-equal? (crop-grip-at frame 35 20 2) 'all)
  (check-false (crop-grip-at frame 80 20 2)))
(test-case "a drag keeps it in the picture, and at least a pixel large"
  (define frame '(10 10 50 20))
  (define (dragged grip dx dy) (frame-dragged frame grip dx dy 100 40))
  (check-equal? (dragged '(left) 5 99) '(15 10 45 20))
  (check-equal? (dragged '(left) 99 0) '(59 10 1 20))
  (check-equal? (dragged '(left) -99 0) '(0 10 60 20))
  (check-equal? (dragged '(right bottom) 99 99) '(10 10 90 30))
  (check-equal? (dragged '(right) -99 0) '(10 10 1 20))
  (check-equal? (dragged 'all 99 -99) '(50 0 50 20)))

;; ---- pixels -----------------------------------------------------------------------------------------

;; Each pixel says where it is.
(define-values (wide high) (values 7 5))
(define numbered (pixels->picture wide high (apply bytes-append (for*/list ([y high] [x wide]) (bytes (* 30 x) (* 40 y) 9 255)))))
(define (rows p)
  (define-values (w h pixels) (picture-pixels p))
  (for/list ([y h]) (for/list ([x w]) (let ([at (* 4 (+ x (* y w)))]) (list (quotient (bytes-ref pixels at) 30) (quotient (bytes-ref pixels (+ at 1)) 40))))))
;; The slow and plain way to do the same.
(define (right-turned rows) (apply map (lambda column (reverse column)) rows))
(define (part rows x y w h) (for/list ([row (take (drop rows y) h)]) (take (drop row x) w)))

(test-case "each pixel comes where it belongs, whatever the order of turns and crops"
  (define all (rows numbered))
  (for ([turns 4])
    (define c (turned no-change turns))
    (define expected (for/fold ([r all]) ([_ turns]) (right-turned r)))
    (check-equal? (rows (changed-picture numbered c)) expected)
    (check-equal? (rows (changed-picture numbered (cropped c wide high '(1 2 3 2)))) (part expected 1 2 3 2) (format "~a turns, then a crop" turns))
    (check-equal? (rows (changed-picture numbered (turned (cropped c wide high '(1 2 3 2)) 1))) (right-turned (part expected 1 2 3 2)))))

(test-case "much smaller is the mean of what was there"
  (define stripes (pixels->picture 256 256 (apply bytes-append (for*/list ([y 256] [x 256]) (if (even? x) (bytes 0 0 0 255) (bytes 255 255 255 255))))))
  (define small (changed-picture stripes (resized no-change 256 256 20)))
  (check-equal? (values->list (picture-size small)) '(20 20))
  (define-values (_w _h pixels) (picture-pixels small))
  (for ([i (in-range 0 1600 4)]) (check-true (< 110 (bytes-ref pixels i) 145))))

;; ---- files ------------------------------------------------------------------------------------------

(test-case "a PNG comes back exactly, and a JPEG as a JPEG"
  (define c (turned no-change 1))
  (check-equal? (rows (read-picture (changed-file (write-picture numbered) 'png c))) (right-turned (rows numbered)))
  (define jpeg (changed-file (write-picture numbered 'jpeg) 'jpeg c))
  (check-equal? (subbytes jpeg 0 3) #"\377\330\377")
  (check-equal? (picture-extent jpeg) '(5 . 7))
  (check-exn exn:fail:user? (lambda () (changed-file #"\377\330\377 no" 'jpeg c))))

(define (chunk name content) (bytes-append (integer->integer-bytes (bytes-length content) 4 #f #t) name content #"\0\0\0\0"))
(define (segment kind content) (bytes-append (bytes 255 kind) (integer->integer-bytes (+ 2 (bytes-length content)) 2 #f #t) content))
(define (profile space) (segment 226 (bytes-append #"ICC_PROFILE\0\1\1" (make-bytes 16 0) space (make-bytes 100 7))))
(define (after-start file at . more) (apply bytes-append (append (list (subbytes file 0 at)) more (list (subbytes file at)))))

(test-case "what a file says of its colours stays with it"
  (define png (write-picture numbered))
  (define said (chunk #"gAMA" #"\0\0\261\217"))
  (define kept (with-colors-of (after-start png 33 said (chunk #"tEXt" #"private")) 'png png))
  (check-equal? kept (after-start png 33 said) "the text is left out")
  (check-equal? (with-colors-of png 'png png) png "Rally says nothing of colours itself")
  (define jpeg (write-picture numbered 'jpeg))
  (define with-profile (with-colors-of (after-start jpeg 2 (segment 225 #"Exif\0\0") (profile #"RGB ")) 'jpeg jpeg))
  (check-equal? (bytes-length with-profile) (+ (bytes-length jpeg) (bytes-length (profile #"RGB "))))
  (check-equal? (picture-extent with-profile) '(7 . 5))
  (check-equal? (with-colors-of (after-start jpeg 2 (profile #"CMYK")) 'jpeg jpeg) jpeg "one for print does not fit what is written")
  ;; cut off anywhere it is still no error
  (for ([n (in-range 3 (bytes-length with-profile) 7)]) (check-true (bytes? (with-colors-of (subbytes with-profile 0 n) 'jpeg jpeg))))
  (for ([n (in-range 8 (bytes-length kept) 3)]) (check-true (bytes? (with-colors-of (subbytes kept 0 n) 'png png)))))

;; What a camera writes: tables of (list tag type count value), a value longer than four bytes behind its table.
(define (camera-facts big? thumbnail)
  (define (n v size) (integer->integer-bytes v size #f big?))
  (define (table at next . entries)
    (define-values (its after _end)
      (for/fold ([its #""] [after #""] [to (+ at 6 (* 12 (length entries)))]) ([e entries])
        (match-define (list tag type count v) e)
        (define here? (<= (bytes-length v) 4))
        (values (bytes-append its (n tag 2) (n type 2) (n count 4) (if here? (bytes-append v (make-bytes (- 4 (bytes-length v)) 0)) (n to 4)))
                (if here? after (bytes-append after v)) (if here? to (+ to (bytes-length v))))))
    (bytes-append (n (length entries) 2) its (n next 4) after))
  (define (first-table exif gps next)
    (table 8 next (list 271 2 6 #"Leica\0") (list 274 3 1 (n 6 2)) (list 34665 4 1 (n exif 4)) (list 34853 4 1 (n gps 4))))
  (define exif-at (+ 8 (bytes-length (first-table 0 0 0))))
  (define exif (table exif-at 0 (list 36867 2 20 #"2026:05:04 10:11:12\0") (list 37500 7 9 #"SECRETS!!") (list 40962 4 1 (n 9 4))))
  (define gps-at (+ exif-at (bytes-length exif)))
  (define gps (table gps-at 0 (list 1 2 2 #"N\0") (list 2 5 3 (apply bytes-append (map (lambda (v) (n v 4)) '(59 1 54 1 0 1))))))
  (define small-at (+ gps-at (bytes-length gps)))
  (bytes-append (if big? #"MM\0*" #"II*\0") (n 8 4) (first-table exif-at gps-at small-at) exif gps
                (table small-at 0 (list 513 4 1 (n (+ small-at 30) 4)) (list 514 4 1 (n (bytes-length thumbnail) 4))) thumbnail))

(test-case "a changed photo keeps when, where and with what it was taken, and nothing that shows what was cut away"
  (define jpeg (write-picture numbered 'jpeg))
  (for ([big? '(#t #f)])
    (define photo (after-start jpeg 2 (segment 225 (bytes-append #"Exif\0\0" (camera-facts big? #"THE WHOLE PICTURE")))))
    (define now (changed-file photo 'jpeg (turned no-change 1) #:facts? #t))
    (for ([rx '(#"Leica" #"2026:05:04 10:11:12")]) (check-true (regexp-match? rx now)))
    (check-true (regexp-match? (apply bytes-append (map (lambda (v) (integer->integer-bytes v 4 #f big?)) '(59 1 54 1 0 1))) now))
    (check-false (regexp-match? #"SECRETS|THE WHOLE" now))
    (check-equal? (picture-extent now) (picture-extent (changed-file photo 'jpeg (turned no-change 1))) "and is not turned again")
    (check-equal? (with-facts-of now jpeg (picture-extent now)) (with-facts-of (with-facts-of now jpeg (picture-extent now)) jpeg (picture-extent now)) "once more it is the same")
    (check-false (regexp-match? #"Leica" (changed-file photo 'jpeg (turned no-change 1))) "a copy in a document says nothing of it")
    ;; cut off or changed anywhere it is still no error
    (for ([n (in-range 0 (bytes-length photo))]) (check-true (bytes? (with-facts-of (subbytes photo 0 n) jpeg '(5 . 7)))))
    (for* ([n (in-range 2 330)] [v '(0 255)])
      (define bad (bytes-copy photo))
      (bytes-set! bad n v)
      (check-true (bytes? (with-facts-of bad jpeg '(5 . 7))))))
  (check-equal? (with-facts-of jpeg jpeg '(5 . 7)) jpeg))

(test-case "a file that ends before its picture does is known"
  (for ([format '(png jpeg)])
    (define its (write-picture numbered format))
    (check-false (cut-off? its))
    (check-false (cut-off? (bytes-append its #"what a phone adds")))
    (check-true (cut-off? (subbytes its 0 (- (bytes-length its) 5)))))
  (check-false (cut-off? #"GIF89a")))
