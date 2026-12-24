#lang racket/base
;; Compound files, written by the library's own writer, with what is wrong put in by hand.
(require racket/list rackunit "../main.rkt" (only-in "../parts.rkt" signature u32))

(define (some n [seed 1]) (let ([bs (make-bytes n)]) (for ([i (in-range n)]) (bytes-set! bs i (modulo (+ (* i 7) (quotient i 251) seed) 256))) bs))
(define (content c . names) (read-stream c (node-at c names)))
(define tree
  (list (cons "Small" #"abc") (cons "Empty" #"") (cons "Large" (some 10000)) (cons "Edge" (some 4096 2)) (cons "Under" (some 4095 3)) (cons "Sixty-four" (some 64 4))
        (cons "Folder" (list (cons "Inside \u00E9\U1F600" (some 700 5)) (cons "Deeper" (list (cons "Small" #"other")))))))
(define file (write-compound tree))

(test-case "every stream comes back as it was"
  (define c (open-compound file))
  (check-true (compound? c))
  (check-equal? (sort (map node-name (node-children (compound-root c))) string<?) (sort (map car tree) string<?))
  (for ([item (in-list tree)] #:when (bytes? (cdr item))) (check-equal? (content c (car item)) (cdr item) (car item)))
  (check-equal? (content c "folder" "Inside \u00E9\U1F600") (some 700 5))
  (check-equal? (content c "Folder" "Deeper" "SMALL") #"other")
  (check-false (node-at c '("Folder" "None")))
  (define n (node-at c '("Folder" "Deeper" "Small")))
  (check-equal? (node-with-id c (node-id n)) n))

(test-case "many streams, one, none, and one that needs a table of tables"
  (define many (for/list ([i (in-range 1500)]) (cons (format "s~a" i) (some (modulo (* i 37) 300) i))))
  (define c (open-compound (write-compound many)))
  (for ([m (in-list many)]) (check-equal? (content c (car m)) (cdr m)))
  (check-equal? (node-children (compound-root (open-compound (write-compound '())))) '())
  (define big (some 9000000))
  (check-equal? (content (open-compound (write-compound (list (cons "a" #"1") (cons "big" big)))) "big") big))

(test-case "what is no such file, and one that is cut off"
  (check-pred string? (open-compound #""))
  (check-pred string? (open-compound #"PK\3\4 and more"))
  (check-pred string? (open-compound signature))
  (for ([n (in-list '(100 512 1024 5000))]) (check-pred string? (open-compound (subbytes file 0 n)))))

;; ---- files made to do harm ----------------------------------------------------------------------------

(define (with bs . changes) (let ([new (bytes-copy bs)]) (for ([c (in-list changes)]) (integer->integer-bytes (cdr c) 4 #f #f new (car c))) new))
(define (place-of bs name) (caar (regexp-match-positions (regexp-quote (apply bytes-append (map (lambda (ch) (bytes (char->integer ch) 0)) (string->list name)))) bs)))

(test-case "a chain or a tree that goes round ends, and so does one that leads out of the file"
  (define table-at (* 512 (add1 (u32 file 76))))
  (define directory (u32 file 48))
  (for ([n (list directory 0 1 5000 #xFFFFFFF0)]) (check-true (string? (open-compound (with file (cons (+ table-at (* 4 directory)) n)))) (format "~a" n)))
  (define large (place-of file "Large"))
  (define start (u32 file (+ large 116)))
  ;; a stream goes on for no longer than its size
  (define round (open-compound (with file (cons (+ table-at (* 4 start)) start))))
  (check-equal? (bytes-length (content round "Large")) 10000)
  (check-exn exn:fail:user? (lambda () (content (open-compound (with file (cons (+ large 120) 4000000000))) "Large")))
  (check-exn exn:fail:user? (lambda () (content (open-compound (with file (cons (+ large 116) 77777))) "Large")))
  (for ([field '(68 72)])
    (check-pred string? (open-compound (with file (cons (+ large field) (quotient (- large (* 512 (add1 directory))) 128))))))
  (define folder (place-of file "Folder"))
  (check-pred string? (open-compound (with file (cons (+ folder 76) 0))) "a storage inside itself")
  (check-pred string? (open-compound (with file (cons 44 100000000))))
  (check-pred string? (open-compound (with file (cons 48 #xFFFFFFFF)))))

(test-case "nonsense gives a sentence or a stream, and always ends"
  (random-seed 2)
  (for ([_ (in-range 3000)])
    (define bs (bytes-copy file))
    (for ([_ (in-range (add1 (random 6)))])
      (bytes-set! bs (if (zero? (random 2)) (random 512) (random (bytes-length bs))) (random 256)))
    (define c (open-compound bs))
    (unless (string? c)
      (let visit ([n (compound-root c)])
        (when (eq? (node-kind n) 'stream) (with-handlers ([exn:fail:user? void]) (check-true (bytes? (read-stream c n)))))
        (for-each visit (node-children n))))))
