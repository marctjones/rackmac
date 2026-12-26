#lang racket/base
;; What is drawn of .wmf and .emf files, on small ones written here record by record, and what a damaged or hostile one can do.
(require rackunit racket/list racket/match racket/string "../main.rkt" "../metafile.rkt" "../picture-size.rkt")

(define (n2 . ns) (apply bytes-append (for/list ([n (in-list ns)]) (integer->integer-bytes (bitwise-and n #xFFFF) 2 #f #f))))
(define (n4 . ns) (apply bytes-append (for/list ([n (in-list ns)]) (integer->integer-bytes (bitwise-and n #xFFFFFFFF) 4 #f #f))))
(define (even bs) (if (odd? (bytes-length bs)) (bytes-append bs #"\0") bs))
(define (wide s) (apply bytes-append (for/list ([c (in-string s)]) (n2 (char->integer c)))))

;; ---- .wmf: a record is its length in words, what it is, and what goes with it, the last first
(define (old what . parts) (let ([its (even (apply bytes-append parts))]) (bytes-append (n4 (+ 3 (quotient (bytes-length its) 2))) (n2 what) its)))
(define (bare . records) (bytes-append (n2 1 9 #x300) (n4 0) (n2 10) (n4 0) (n2 0) (apply bytes-append records) (old 0)))
(define (wmf . records) (metafile-with-size (apply bare records) '(0 0 960 480) 960))       ; 96 by 48
(define old-window (bytes-append (old #x20B (n2 0 0)) (old #x20C (n2 480 960))))
(define (old-brush color) (old #x2FC (n2 0) (n4 color) (n2 0)))
(define (old-pen style color) (old #x2FA (n2 style 0 0) (n4 color)))
(define (choose n) (old #x12D (n2 n)))
(define (old-box left top right bottom) (old #x41B (n2 bottom right top left)))

;; ---- .emf: a record is what it is, its length, and what goes with it
(define (new what . parts) (let* ([its (apply bytes-append parts)] [its (bytes-append its (make-bytes (modulo (- (bytes-length its)) 4) 0))]) (bytes-append (n4 what (+ 8 (bytes-length its))) its)))
;; 960 by 480 dots, 254 by 127 mm, which is 960 by 480 in the drawing's units too
(define (emf . records)
  (define all (apply bytes-append (append records (list (new 14 (n4 0 0 20))))))
  (bytes-append (n4 1 88 0 0 959 479 0 0 25400 12700) #" EMF" (n4 #x10000 (+ 88 (bytes-length all)) (+ 2 (length records))) (n2 1 0) (n4 0 0 0 960 480 254 127) all))
(define (new-brush n color) (new 39 (n4 n 0 color 0)))
(define (new-choose n) (new 37 (n4 n)))
(define no-pen (new-choose #x80000008))
(define (new-box left top right bottom) (new 43 (n4 left top right bottom)))

(define (ops bs) (drawing-ops (read-drawing bs)))
(define (box-of o) (map (lambda (v) (/ (round (* 10 v)) 10)) (steps-box (fill-steps o))))
(define (color-of o) (take (fill-paint o) 3))
(define (inside o) (if (group? o) (append-map inside (group-ops o)) (list o)))
(define (all bs) (append-map inside (ops bs)))
(define (refused bs) (with-handlers ([exn:fail:user? exn-message]) (read-drawing bs) #f))

(test-case "which of the formats a file is in"
  (check-equal? (map drawing-ending (list (emf) (wmf) (bare) #"<svg/>" #"\1\0\0\0" #"\327\315\306\232" #"" #"\211PNG")) '("emf" "wmf" "wmf" "svg" #f #f #f #f))
  (check-false (looks-like-drawing? #"\1\0\t\0"))
  (check-true (looks-like-drawing? (wmf))))

(test-case "how large each is"
  (define (size bs) (let ([d (read-drawing bs)]) (list (round (drawing-width d)) (round (drawing-height d)))))
  (check-equal? (size (wmf old-window)) '(96.0 48.0))
  (check-equal? (picture-points (wmf old-window)) '(72.0 . 36.0))
  (check-equal? (size (bare old-window)) '(960.0 480.0) "small numbers are dots of a screen")
  (check-equal? (size (bare (old #x20C (n2 1440 2880)))) '(192.0 96.0) "large ones are twips")
  (check-equal? (size (emf)) '(960.0 480.0))
  (check-regexp-match #rx"how large" (refused (bare (old-box 0 0 10 10))))
  (check-equal? (metafile-with-size (wmf) '(0 0 5 5) 5) (wmf) "one that says it keeps it"))

(test-case "a box in a .wmf, with the brush and the pen that were chosen"
  (define shapes (all (wmf old-window (old-brush #x0000FF) (choose 0) (old-pen 5 0) (choose 1) (old-box 0 0 480 240))))
  (check-equal? (length shapes) 1)
  (check-equal? (color-of (first shapes)) '(255 0 0))
  (check-equal? (box-of (first shapes)) '(0.0 0.0 48.0 24.0)))

(test-case "an object that is deleted leaves its number to the next"
  (define shapes (all (wmf old-window (old-pen 5 0) (choose 0) (old-brush #x0000FF) (old #x1F0 (n2 1)) (old-brush #xFF0000) (choose 1) (old-box 0 0 480 240))))
  (check-equal? (map color-of shapes) '((0 0 255))))

(test-case "a box in an .emf, moved and made larger, and put back"
  (define shapes
    (all (emf no-pen (new-brush 1 #x00FF00) (new-choose 1) (new 33)
              (new 35 (apply bytes-append (map (lambda (v) (real->floating-point-bytes v 4 #f)) '(2.0 0.0 0.0 2.0 100.0 0.0))))
              (new-box 0 0 50 50) (new 34 (n4 -1)) (new-box 0 0 50 50))))
  (check-equal? (map color-of shapes) '((0 255 0) (0 255 0)))
  (check-equal? (box-of (first shapes)) '(100.0 0.0 200.0 100.0))
  (check-equal? (box-of (second shapes)) '(0.0 0.0 50.0 50.0)))

(test-case "words"
  (define old-words (filter words? (all (wmf old-window (old #x209 (n4 #x0000FF)) (old #x521 (n2 5) #"Hello\0" (n2 100 200))))))
  (check-equal? (map (lambda (w) (map piece-text (words-pieces w))) old-words) '(("Hello")))
  (check-equal? (take (piece-color (first (words-pieces (first old-words)))) 3) '(255 0 0))
  (define s "Größe 你")
  (define new-words (filter words? (all (emf (new 84 (n4 0 0 0 0 1) (make-bytes 8 0) (n4 10 20 (string-length s) 76 0 0 0 0 0 0) (wide s))))))
  (check-equal? (string-append* (append-map (lambda (w) (map piece-text (words-pieces w))) new-words)) s))

(test-case "a clip holds until what was saved comes back"
  (define shown (ops (emf no-pen (new-brush 1 0) (new-choose 1) (new 33) (new 30 (n4 0 0 100 100)) (new-box 0 0 400 400) (new 34 (n4 -1)) (new-box 0 0 400 400))))
  (check-true (match shown [(list (group _ (list 0.0 0.0 (? (lambda (v) (<= 99 v 101))) _) _ _ _) (? fill?)) #t] [_ #f])))

;; two by two dots, 24 bits each, the lowest row first
(define dots (bytes-append (n4 40 2 2) (n2 1 24) (n4 0 16 0 0 0 0) (bytes 255 0 0 0 0 255 0 0) (bytes 0 255 0 255 255 255 0 0)))
(test-case "a bitmap"
  (define shown (filter photo? (all (wmf old-window (old #xF43 (n4 #xCC0020) (n2 0 2 2 0 0 240 480 0 0) dots)))))
  (check-equal? (length shown) 1)
  (check-equal? (subbytes (photo-bytes (first shown)) 0 2) #"BM"))

(test-case "the .emf that Windows put into a .wmf is the one that is shown"
  (define better (emf no-pen (new-brush 1 #xFF0000) (new-choose 1) (new-box 0 0 480 480)))
  (define remark (old #x626 (n2 15 (+ 34 (bytes-length better))) (n4 #x43464D57 1 #x10000) (n2 0) (n4 0 1 (bytes-length better) 0 (bytes-length better)) better))
  (check-equal? (map color-of (all (wmf old-window remark (old-box 0 0 10 10)))) '((0 0 255))))

(test-case "a damaged record draws nothing, and those after it still count"
  (define shapes (all (emf no-pen (new-brush 1 0) (new-choose 1) (new 43 (n4 1)) (new 86 (n4 0 0 0 0 #xFFFFFFFF)) (new-choose 99) (new 34 (n4 -50)) (new 9999 #"what") (new-box 0 0 50 50))))
  (check-equal? (map box-of shapes) '((0.0 0.0 50.0 50.0))))

(test-case "files cut short or changed anywhere end soon, with a drawing or a sentence"
  (define files
    (list (wmf old-window (old-brush #xFF) (choose 0) (old-box 0 0 480 240) (old #x521 (n2 5) #"Hello\0" (n2 100 200)) (old #xF43 (n4 #xCC0020) (n2 0 2 2 0 0 240 480 0 0) dots))
          (emf (new-brush 1 #xFF) (new-choose 1) (new-box 0 0 50 50) (new 30 (n4 0 0 100 100)) (new 86 (n4 0 0 0 0 3) (n2 0 0 50 0 50 50)))))
  (define began (current-inexact-milliseconds))
  (define (try bs) (when (looks-like-drawing? bs) (check-not-exn (lambda () (refused bs)))))
  (for ([bs (in-list files)])
    (for ([n (in-range 0 (bytes-length bs))]) (try (subbytes bs 0 n)))
    (for* ([at (in-range (bytes-length bs))] [v '(0 127 128 255)]) (try (let ([b (bytes-copy bs)]) (bytes-set! b at v) b))))
  (check-true (< (- (current-inexact-milliseconds) began) 60000)))

(test-case "a file with no end of boxes is refused"
  (define many (apply bytes-append (for/list ([_ 400000]) (new-box 0 0 50 50))))
  (check-regexp-match #rx"too much" (refused (emf (new-brush 1 0) (new-choose 1) many))))
