#lang racket/base
;; TIFF pictures of a few pixels, made here by the format's description, and damaged ones.
(require rackunit racket/list (only-in file/gzip deflate) "../drawing.rkt" "../main.rkt")

;; A file with these entries, (list number kind value ...), 3 for two bytes and 4 for four, and one strip.
(define (tiff entries strip #:big? [big? #f] #:tile? [tile? #f])
  (define (n2 v) (integer->integer-bytes v 2 #f big?))
  (define (n4 v) (integer->integer-bytes v 4 #f big?))
  (define all (sort (append entries `((,(if tile? 324 273) 4 8) (,(if tile? 325 279) 4 ,(bytes-length strip)))) < #:key first))
  (define at (+ 8 (bytes-length strip)))
  (define-values (heads more _end)
    (for/fold ([heads #""] [more #""] [end (+ at 2 (* 12 (length all)) 4)]) ([e (in-list all)])
      (define values-of (apply bytes-append (map (if (= (second e) 3) n2 n4) (cddr e))))
      (define head (bytes-append (n2 (first e)) (n2 (second e)) (n4 (length (cddr e)))))
      (if (<= (bytes-length values-of) 4)
          (values (bytes-append heads head values-of (make-bytes (- 4 (bytes-length values-of)))) more end)
          (values (bytes-append heads head (n4 end)) (bytes-append more values-of) (+ end (bytes-length values-of))))))
  (bytes-append (if big? #"MM" #"II") (n2 42) (n4 at) strip (n2 (length all)) heads (n4 0) more))
(define (sized w h . more) (list* (list 256 3 w) (list 257 3 h) more))
;; The pixels, as (list red green blue opacity), from the .bmp file that the drawing has.
(define (pixels bs)
  (define d (read-drawing bs))
  (define file (photo-bytes (first (drawing-ops d))))
  (for/list ([i (in-range 122 (bytes-length file) 4)]) (bytes->list (subbytes file i (+ i 4)))))
(define (refused bs) (with-handlers ([exn:fail:user? exn-message]) (read-drawing bs) #f))

(define rgb '((258 3 8 8 8) (262 3 2) (277 3 3)))
(define two (bytes 255 0 0 0 0 255))
(define red-and-blue '((255 0 0 255) (0 0 255 255)))

(test-case "colours, in either order of bytes, and how large it is"
  (define file (tiff (append (sized 2 1) rgb) two))
  (check-equal? (drawing-ending file) "tiff")
  (check-equal? (let ([d (read-drawing file)]) (list (drawing-width d) (drawing-height d))) '(2.0 1.0))
  (check-equal? (pixels file) red-and-blue)
  (check-equal? (pixels (tiff (append (sized 2 1) rgb) two #:big? #t)) red-and-blue))

;; Codes of nine bits each.
(define (nines . codes)
  (define n (for/fold ([n 0]) ([c (in-list codes)]) (+ (* 512 n) c)))
  (define-values (long over) (quotient/remainder (+ 7 (* 9 (length codes))) 8))
  (define whole (arithmetic-shift n (- (* 8 long) (* 9 (length codes)))))
  (apply bytes (for/list ([i (in-range (sub1 long) -1 -1)]) (bitwise-and 255 (arithmetic-shift whole (* -8 i))))))
(test-case "each way of packing"
  (define (packed method strip . more) (pixels (tiff (append (sized 2 1 (list 259 3 method)) more rgb) strip)))
  (define deflated (let ([o (open-output-bytes)]) (deflate (open-input-bytes two) o) (bytes-append #"\170\234" (get-output-bytes o) #"\0\0\0\0")))
  (check-equal? (packed 8 deflated) red-and-blue)
  (check-equal? (packed 32773 (bytes 0 255 253 0 0 255)) red-and-blue)
  ;; clear, 255, 0, the two zeros that are 259 by then, 0, 255, end: nine bits each
  (check-equal? (packed 5 (nines 256 255 0 259 0 255 257)) '((255 0 0 255) (0 0 255 255)))
  (check-equal? (packed 5 (nines 256 255 0 0 0 1 255 257) '(317 3 2)) '((255 0 0 255) (255 1 255 255)) "differences"))

(test-case "opacity, grey, black and white, a table of colours, ink and sixteen bits"
  (define (of samples meaning depth strip . more) (pixels (tiff (append (sized 2 1 (cons 258 (cons 3 (make-list samples depth))) (list 262 3 meaning) (list 277 3 samples)) more) strip)))
  (check-equal? (of 4 2 8 (bytes 200 100 0 128 9 9 9 0) '(338 3 2)) '((200 100 0 128) (9 9 9 0)))
  (check-equal? (of 4 2 8 (bytes 100 50 0 128 0 0 0 0) '(338 3 1)) '((199 99 0 128) (0 0 0 0)) "the colours were multiplied")
  (check-equal? (of 1 1 8 (bytes 10 250)) '((10 10 10 255) (250 250 250 255)))
  (check-equal? (of 1 0 1 (bytes #b01000000)) '((255 255 255 255) (0 0 0 255)))
  (check-equal? (of 1 3 8 (bytes 1 0) (list* 320 3 (append* (for/list ([v '(255 0 128)]) (list* 0 (* 257 v) (make-list 254 0)))))) '((255 0 128 255) (0 0 0 255)))
  (check-equal? (of 4 5 8 (bytes 0 255 255 0 0 0 0 255)) '((255 0 0 255) (0 0 0 255)))
  (check-equal? (of 1 1 16 (bytes 7 200 9 100)) '((200 200 200 255) (100 100 100 255))))

(test-case "in tiles, of which the last goes beyond the picture"
  (check-equal? (pixels (tiff (append (sized 1 1 '(322 3 2) '(323 3 2)) rgb) (bytes 1 2 3 4 5 6 7 8 9 10 11 12) #:tile? #t)) '((1 2 3 255))))

(test-case "what is damaged, too large or of another kind is refused in words"
  (define good (tiff (append (sized 2 1) rgb) two))
  (for ([n (in-range 8 (bytes-length good))]) (refused (subbytes good 0 n)))
  (check-regexp-match #rx"damaged" (refused (subbytes good 0 12)))
  (check-regexp-match #rx"too large" (refused (tiff (append (sized 60000 60000) rgb) two)))
  (check-regexp-match #rx"kind of TIFF" (refused (tiff (append (sized 2 1 '(259 3 3)) rgb) two)))
  (check-regexp-match #rx"damaged" (refused (tiff (append (sized 2 1 '(259 3 5)) rgb) (nines 256 300 1)))))
