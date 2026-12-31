#lang racket/base
;; Pictures decoded in a program of their own (rackmac-elements/picture-reading.rkt): the same pixels as Rally gives in this one, and for a picture that
;; ends the program or keeps it busy a sentence, and Rackmac goes on. Where the system has no sandbox the pictures are decoded here, and the person is told once.
(require "isolated.rkt" "support.rkt" rackunit racket/list (only-in compiler/find-exe find-exe) (only-in setup/dirs find-collects-dir)
         (only-in "../../rally/rally/draw.rkt" picture-pixels picture-scale picture-size picture? pixels->picture read-picture write-picture)
         (only-in "../../rally/rally/pictures.rkt" current-picture-worker picture-worker)
         (only-in "../../rally/rally/platform/processes.rkt" sandbox-problem)
         "../../rackmac-kernel/main.rkt" (except-in "../../rackmac-elements/picture-reading.rkt" read-picture) "../picture-head.rkt" "../shown-picture.rkt")
(start-shell!)

(define-syntax-rule (values->list e) (call-with-values (lambda () e) list))
(define wide 24) (define high 16)
(define some (pixels->picture wide high (apply bytes-append (for*/list ([y high] [x wide]) (bytes (* 10 x) (* 15 y) 90 255)))))
(define png (write-picture some))
(define jpeg (write-picture some 'jpeg))
(define (little n size) (integer->integer-bytes n size #f #f))
(define (big n size) (integer->integer-bytes n size #f #t))
;; 3 x 2, its rows from the bottom up, or from the top down
(define (bmp rows)
  (bytes-append #"BM" (little 78 4) (little 0 4) (little 54 4) (little 40 4) (little 3 4) (integer->integer-bytes rows 4 #t #f) (little 1 2) (little 24 2) (make-bytes 24 0) (make-bytes 24 200)))
;; 1 x 1, the smallest there is
(define gif (bytes-append #"GIF89a" (little 1 2) (little 1 2) (bytes 128 0 0 0 0 0 255 255 255) (bytes 44 0 0 0 0 1 0 1 0 0) (bytes 2 2 68 1 0 59)))
;; as a camera writes one that it held on its side
(define (held turn)
  (define exif (bytes-append #"Exif\0\0" #"MM\0*" (big 8 4) (big 1 2) (big 274 2) (big 3 2) (big 1 4) (big turn 2) #"\0\0" (big 0 4)))
  (bytes-append (subbytes jpeg 0 2) (bytes 255 225) (big (+ 2 (bytes-length exif)) 2) exif (subbytes jpeg 2)))
(define files (list* png jpeg gif (bmp 2) (bmp -2) (for/list ([turn (in-range 1 9)]) (held turn))))
(define (size-of p) (let ([its (values->list (picture-size p))]) (cons (first its) (second its))))

(test-case "a file's start says the size that the picture then has"
  (for ([file (in-list files)] [i (in-naturals)])
    (define its (read-picture file))
    (check-true (picture? its) (format "file ~a" i))
    (check-equal? (picture-extent file) (size-of its) (format "file ~a" i)))
  (check-equal? (picture-extent (held 6)) (cons high wide))
  (check-equal? (map picture-extent (list #"" #"not a picture" #"BM" #"GIF89a" #"\377\330\377" (subbytes png 0 20))) '(#f #f #f #f #f #f))
  ;; cut off or changed anywhere it is still no error
  (for* ([file (in-list files)] [n (in-range 0 (min 400 (bytes-length file)))])
    (picture-extent (subbytes file 0 n))
    (define bad (bytes-copy file))
    (bytes-set! bad n 255)
    (picture-extent bad)))

;; the checksum of a PNG's chunk
(define (crc bs from to)
  (bitwise-xor #xffffffff
               (for/fold ([c #xffffffff]) ([b (in-bytes bs from to)])
                 (for/fold ([c (bitwise-xor c b)]) ([_ 8]) (if (odd? c) (bitwise-xor #xedb88320 (arithmetic-shift c -1)) (arithmetic-shift c -1))))))

(define told '())
(define (tell! problem) (set! told (cons problem told)))
(define most 1000000)

(unless (sandbox-problem)
  (read-pictures-with! picture-worker tell!)
  (test-case "apart they are as they are here"
    (for ([file (in-list files)] [i (in-naturals)]) (check-equal? (decoded-picture file most) (read-picture file) (format "file ~a" i)))
    (check-equal? (decoded-picture jpeg 100) (cons wide high) "one with too many pixels says how many")
    (check-false (decoded-picture #"not a picture" most))
    (check-false (decoded-picture #"" most))
    (for ([n (in-range 0 (bytes-length jpeg) 97)]) (check-true (let ([its (decoded-picture (subbytes jpeg 0 n) most)]) (or (not its) (picture? its)))))
    (check-exn #rx"damaged" (lambda () (read-whole #"\211PNG\r\n\32\n and nothing")))
    ;; a few bytes that say they are a picture of 60,000 by 60,000
    (check-exn #rx"60000 . 60000 pixels" (lambda () (read-whole (let ([its (bytes-copy png)]) (bytes-copy! its 16 (bytes-append (big 60000 4) (big 60000 4)))
                                                                  (bytes-copy! its 29 (big (crc its 12 29) 4)) its))))
    (check-equal? told '()))
  (test-case "a part has its pictures from there, and the program does not end with the part"
    (define p
      (load-approved! (part-folder 'reads-pictures '((needs (view elements))) '(require rackmac/elements) '(provide start)
                      `(define (start grants) (lambda () (list (picture-scale (read-picture ,png #:scale 2)) (read-picture #"none") (picture-pixels-of (read-picture ,png)))))
                      '(define (picture-pixels-of p) (call-with-values (lambda () (picture-pixels p)) (lambda (w h pixels) (list w h pixels)))))))
    (check-equal? ((part-started p)) (list 2 #f (values->list (picture-pixels some))))
    (end-part! p)
    (check-equal? (decoded-picture png most) some))
  (test-case "pasted pictures go there too"
    (take-pictures-apart!)
    (check-true (and (current-picture-worker) #t)))
  (test-case "a picture that ends the program, or keeps it busy, is one that cannot be read, and it is not tried here"
    (define (doing what) (read-pictures-with! (lambda () (picture-worker #:program (find-exe) #:arguments (list "-I" "racket/base" "-e" what) #:read (list (simplify-path (build-path (find-collects-dir) 'up))) #:seconds 1)) tell!))
    (doing "(exit 3)")
    (check-exn #rx"cannot be shown" (lambda () (read-whole png)))
    (check-false (decoded-picture png most))
    ;; an answer that cannot be: 4 pixels for a picture of 2 x 1
    (doing "(begin (write-bytes (bytes 0 0 0 2 0 0 0 1 0 0 0 4)) (write-bytes (make-bytes 16)) (flush-output) (sleep 9))")
    (check-false (decoded-picture png most))
    (check-equal? told '())))

(test-case "where there is no program to keep apart they are decoded here, and that is said once"
  (set! told '())
  (read-pictures-with! (lambda () (picture-worker #:program "/there/is/none")) tell!)
  (check-equal? (decoded-picture png most) some)
  (check-equal? (decoded-picture png 10) (cons wide high))
  (check-equal? (length told) 1)
  (check-true (string? (pictures-apart-problem)))
  (take-pictures-apart!)
  (check-false (current-picture-worker) "a pasted one is decoded here too, and not lost"))
