#lang racket/base
;; The files of Numbers, Pages and Keynote since 2013. Apple publishes no description of them; the numbers of the fields are those that its programs have
;; inside (docs/IWORK.md). A file is a zip package. Its parts Index/*.iwa hold objects, each with a number of its own, a type, and a message that names
;; other objects by their numbers. Data/ holds pictures and the like.
;;
;; Each part is a row of pieces: a zero, the length in three bytes, and that many bytes packed with Snappy.
(require racket/contract/base racket/list racket/string file/zip "../rackmac-docx/office-file.rkt" "message.rkt")
(provide (all-from-out "message.rkt")
         (contract-out
          ;; In words for the person, exn:fail:user, for what cannot be opened. most: bytes of all objects, unpacked.
          [open-iwork (->* (bytes?) (#:most exact-positive-integer?) iwork?)]
          [check-iwork (-> bytes? (or/c 'numbers 'pages 'keynote) any)]               ; quick: whether it can be opened, and is of this program
          [iwork? (-> any/c boolean?)]
          [iwork-program (-> iwork? (or/c 'numbers 'pages 'keynote))]
          [iwork-root (-> iwork? message?)]
          [iwork-numbers (-> iwork? (listof exact-nonnegative-integer?))]            ; of its objects
          [object-type (-> iwork? (or/c #f exact-nonnegative-integer?) (or/c #f exact-nonnegative-integer?))]
          [object (-> iwork? (or/c #f exact-nonnegative-integer?) message?)]         ; its message, an empty one for none
          [reference-in (-> message? exact-positive-integer? (or/c #f exact-nonnegative-integer?))]      ; the number of the object that a field names
          [references-in (-> message? exact-positive-integer? (listof exact-nonnegative-integer?))]
          [named-in (-> iwork? message? exact-positive-integer? message?)]           ; that object's message
          [data-name (-> iwork? (or/c #f exact-nonnegative-integer?) (or/c #f string?))]                 ; of a picture, by its number
          [data-bytes (-> iwork? (or/c #f exact-nonnegative-integer?) exact-nonnegative-integer? (or/c #f bytes?))]     ; up to so many; or exn:fail:user
          [unpack-part (->* (bytes?) (exact-nonnegative-integer?) bytes?)]
          ;; To make a file, for a test. objects: (list number type message ...), each message bytes.
          [iwork-bytes (-> (listof (cons/c string? bytes?)) bytes?)]
          [pack-objects (-> (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? bytes?)) bytes?)]))

(define most-unpacked (* 512 1024 1024))
(define most-in-a-part (* 256 1024 1024))
(define most-objects 3000000)

;; objects: number -> (vector type bytes from to). data: number -> the name of its part.
(struct iwork (file program objects data))

(define not-one "it is damaged, or it is not a file of Numbers, Pages or Keynote.")
(define (open-package bs)
  (define f (open-office-file bs #:not-one not-one #:locked "This is a file of an older Office program, and not one of Apple's."))
  (define names (office-part-names f))
  (define (any? rx) (ormap (lambda (n) (regexp-match? rx n)) names))
  (cond
    [(any? #rx"(^|/)[.]iwp[hv]") (raise-user-error "This file needs a password. Rackmac cannot open it: open it in Apple's program and save it without one.")]
    [(any? #rx"^Index/Document[.]iwa$") (void)]
    [(any? #rx"^(index[.]xml|index[.]apxl)([.]gz)?$") (raise-user-error "This file is from iWork '09 or before. Rackmac cannot read it: open it in Apple's program and save it again.")]
    [else (refuse-file not-one)])
  f)

(define (open-iwork bs #:most [most most-unpacked])
  (define f (open-package bs))
  (define objects (make-hasheqv))
  (define left most)
  (for ([name (in-list (sort (office-part-names f) string<?))] #:when (regexp-match? #rx"^Index/.*[.]iwa$" name))
    (define all (unpack-part (or (office-part f name most-in-a-part) #"") left))
    (set! left (- left (bytes-length all)))
    (read-objects! objects all))
  (define program (program-of objects))
  (unless program (refuse-file not-one))
  (iwork f program objects (data-names f objects)))

(define (check-iwork bs program)
  (define f (open-package bs))
  (define objects (make-hasheqv))
  (read-objects! objects (unpack-part (or (office-part f "Index/Document.iwa" most-in-a-part) #"") most-in-a-part))
  (define its (program-of objects))
  (cond [(not its) (refuse-file not-one)]
        [(not (eq? its program)) (refuse-file (format "it is a file of ~a, and its name says that it is one of ~a." (said its) (said program)))]))
(define (said program) (case program [(numbers) "Numbers"] [(pages) "Pages"] [else "Keynote"]))

;; The first object is the document. Its type is 10000 in Pages and 1 in the two others, which differ in the fields that they always have.
(define (program-of objects)
  (define root (hash-ref objects 1 #f))
  (define m (and root (message-of root)))
  (cond [(not root) #f]
        [(= 10000 (vector-ref root 0)) 'pages]
        [(not (= 1 (vector-ref root 0))) #f]
        [(has? m 2) 'keynote]
        [(or (has? m 1) (has? m 4)) 'numbers]
        [else #f]))

;; ---- objects ----------------------------------------------------------------------------------------

;; Each has its length, a head that says its number, and for each of its messages the type and the length; then the messages. The first is the object, and
;; what may follow are changes of it for older programs.
(define (read-objects! objects bs)
  (define end (bytes-length bs))
  (let loop ([i 0])
    (define-values (n at) (read-varint bs i end))
    (when (and n (<= (+ at n) end))
      (define head (read-message bs at (+ at n)))
      (define infos (messages-in head 2))
      (define number (number-in head 1))
      (define from (+ at n))
      (define to (+ from (for/sum ([info (in-list infos)]) (number-in info 3 0))))
      (when (and number (pair? infos))
        (define its-end (+ from (number-in (car infos) 3 0)))
        (when (<= its-end end)
          (when (>= (hash-count objects) most-objects) (refuse-file "it has too much in it."))
          (hash-set! objects number (vector (number-in (car infos) 1 0) bs from its-end))))
      (when (<= to end) (loop to)))))
(define (message-of o) (read-message (vector-ref o 1) (vector-ref o 2) (vector-ref o 3)))

(define (iwork-numbers k) (hash-keys (iwork-objects k)))
(define (object-type k n) (let ([o (hash-ref (iwork-objects k) n #f)]) (and o (vector-ref o 0))))
(define nothing (read-message #""))
(define (object k n) (let ([o (hash-ref (iwork-objects k) n #f)]) (if o (message-of o) nothing)))
(define (iwork-root k) (object k 1))
(define (reference-in m field) (number-in (message-in m field) 1))
(define (references-in m field) (filter-map (lambda (r) (number-in r 1)) (messages-in m field)))
(define (named-in k m field) (object k (reference-in m field)))

;; ---- pictures and the like --------------------------------------------------------------------------

(define package-type 11006)      ; the object that says which parts there are
(define (data-names f objects)
  (define about (for/first ([o (in-hash-values objects)] #:when (= package-type (vector-ref o 0))) (message-of o)))
  (for*/hasheqv ([d (in-list (if about (messages-in about 4) '()))] [n (in-value (number-in d 1))] [name (in-value (string-in d 4 (string-in d 3)))] #:when (and n name))
    (values n (string-append "Data/" name))))
(define (data-name k n) (hash-ref (iwork-data k) n #f))
(define (data-bytes k n most) (office-part (iwork-file k) (data-name k n) most))

;; ---- Snappy -----------------------------------------------------------------------------------------

(define (damaged) (refuse-file "it is damaged."))
(define (unpack-part bs [most most-in-a-part])
  (define end (bytes-length bs))
  ;; where each piece begins and ends, how long it will be, and whether it is packed
  (define pieces
    (let loop ([i 0])
      (cond
        [(= i end) '()]
        [(> (+ i 4) end) (damaged)]
        [else
         (define from (+ i 4))
         (define to (+ from (integer-bytes->integer (bytes-append (subbytes bs (+ i 1) from) #"\0") #f #f)))
         (when (> to end) (damaged))
         (case (bytes-ref bs i)
           [(0) (define-values (long at) (read-varint bs from to))
                (unless long (damaged))
                (cons (vector at to long #t) (loop to))]
           [(1) (cons (vector from to (- to from) #f) (loop to))]
           [else (damaged)])])))
  (define all (for/sum ([p (in-list pieces)]) (vector-ref p 2)))
  (when (> all most) (refuse-file "it is too large when it is unpacked."))
  (define out (make-bytes all))
  (for/fold ([at 0]) ([p (in-list pieces)])
    (define-values (from to long) (values (vector-ref p 0) (vector-ref p 1) (vector-ref p 2)))
    (if (vector-ref p 3) (unpack! bs from to out at (+ at long)) (bytes-copy! out at bs from to))
    (+ at long))
  out)

;; Letters as they are, or so many from so far back in what this piece has given.
(define (unpack! bs i end out start stop)
  (define (number i n) (when (> (+ i n) end) (damaged)) (for/sum ([k (in-range n)]) (arithmetic-shift (bytes-ref bs (+ i k)) (* 8 k))))
  (let loop ([i i] [at start])
    (cond
      [(= i end) (unless (= at stop) (damaged))]
      [else
       (define tag (bytes-ref bs i))
       (define high (quotient tag 4))
       (define (copy long back next)
         (define to (+ at long))
         (when (or (zero? back) (< (- at back) start) (> to stop)) (damaged))
         (if (>= back long)
             (bytes-copy! out at out (- at back) (- to back))
             (for ([k (in-range at to)]) (bytes-set! out k (bytes-ref out (- k back)))))
         (loop next to))
       (case (bitwise-and tag 3)
         [(0) (define more (max 0 (- high 59)))
              (define long (add1 (if (zero? more) high (number (add1 i) more))))
              (define from (+ i 1 more))
              (when (or (> (+ from long) end) (> (+ at long) stop)) (damaged))
              (bytes-copy! out at bs from (+ from long))
              (loop (+ from long) (+ at long))]
         [(1) (copy (+ 4 (bitwise-and high 7)) (+ (* 256 (quotient tag 32)) (number (add1 i) 1)) (+ i 2))]
         [(2) (copy (add1 high) (number (add1 i) 2) (+ i 3))]
         [else (copy (add1 high) (number (add1 i) 4) (+ i 5))])])))

;; ---- making one -------------------------------------------------------------------------------------

(define (varint n) (if (< n 128) (bytes n) (bytes-append (bytes (+ 128 (remainder n 128))) (varint (quotient n 128)))))
(define (field number b) (bytes-append (varint (+ 2 (* 8 number))) (varint (bytes-length b)) b))
(define (pack-objects objects)
  (define all
    (apply bytes-append
           (for/list ([o (in-list objects)])
             (define info (bytes-append (bytes 8) (varint (second o)) (bytes 24) (varint (bytes-length (third o)))))
             (define head (bytes-append (bytes 8) (varint (first o)) (field 2 info)))
             (bytes-append (varint (bytes-length head)) head (third o)))))
  ;; in pieces of so many letters as they are
  (apply bytes-append
         (for/list ([from (in-range 0 (bytes-length all) 60000)])
           (define its (subbytes all from (min (bytes-length all) (+ from 60000))))
           (define n (sub1 (bytes-length its)))
           (define packed (bytes-append (varint (add1 n)) (bytes (* 4 61) (remainder n 256) (quotient n 256)) its))
           (bytes-append (bytes 0) (subbytes (integer->integer-bytes (bytes-length packed) 4 #f #f) 0 3) packed))))
(define (iwork-bytes parts)
  (define out (open-output-bytes))
  (zip->output (for/list ([p (in-list parts)]) (make-zip-entry 'file (car p) (cdr p) (bytes-length (cdr p)) (hash) 0)) out #:timestamp 1577880000 #:utc-timestamps? #t)
  (get-output-bytes out))
