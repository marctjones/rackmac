#lang racket/base
;; What a camera wrote in a photo beside the picture (Exif): when it was taken, with which camera and how, and where. A changed photo gets it from the old one
;; (picture-made.rkt). It is written anew from what is known here, because the rest can show what the change took away: the small picture in it is of the whole
;; photo, and a camera's own notes may have one too. How the photo is to be turned is left out as well: the new one stands as it should. Pure.
(require racket/contract/base racket/list)
(provide (contract-out [with-facts-of (-> bytes? bytes? (cons/c exact-positive-integer? exact-positive-integer?) bytes?)]))   ; the old JPEG file, the new one, and its width and height

(define (with-facts-of old new size)
  (define exif (exif-of old))
  (define made (and exif (facts-again (car exif) (cdr exif) size)))
  ;; after the segment that has to be the first
  (define at (if (and (> (bytes-length new) 6) (= (bytes-ref new 3) #xE0)) (+ 4 (integer-bytes->integer new #f #t 4 6)) 2))
  (if (and made (<= (bytes-length made) 65000) (<= at (bytes-length new)))
      (bytes-append (subbytes new 0 at) #"\377\341" (integer->integer-bytes (+ 8 (bytes-length made)) 2 #f #t) mark made (subbytes new at))
      new))
(define mark #"Exif\0\0")

;; What the segment holds after its mark, and whether its numbers begin with the large end; or #f.
(define (exif-of bs)
  (define n (bytes-length bs))
  (define (two at) (integer-bytes->integer bs #f #t at (+ at 2)))
  (and (> n 4) (= (two 0) #xFFD8)
       (let next ([at 2])
         (cond
           [(or (> (+ at 4) n) (< (two at) #xFFC0) (= (two at) #xFFDA)) #f]
           [else
            (define end (+ at 2 (two (+ at 2))))
            (cond [(or (< end (+ at 4)) (> end n)) #f]
                  [(and (= (two at) #xFFE1) (>= end (+ at 18)) (equal? (subbytes bs (+ at 4) (+ at 10)) mark))
                   (define its (subbytes bs (+ at 10) end))
                   (cond [(equal? (subbytes its 0 4) #"MM\0*") (cons its #t)] [(equal? (subbytes its 0 4) #"II*\0") (cons its #f)] [else #f])]
                  [else (next end)])]))))

;; Facts are in tables. value: the bytes of its count things of a type.
(struct fact (tag type count value))
(define (size-of type) (case type [(1 2 6 7) 1] [(3 8) 2] [(4 9 11) 4] [(5 10 12) 8] [else #f]))
(define-values (exif-table gps-table notes wide high) (values 34665 34853 37500 40962 40963))
;; Of the first table: description, maker, model, resolution and its unit, program, time, artist, copyright.
(define first-ones '(270 271 272 282 283 296 305 306 315 33432))
(define left-out (list notes wide high 40965))      ; 40965 leads to a table about the file itself

(define (facts-again bs big? size)
  (define n (bytes-length bs))
  (define (number at size) (integer-bytes->integer bs #f big? at (+ at size)))
  (define (written v size) (integer->integer-bytes v size #f big?))
  ;; What cannot be read is left out.
  (define (table at)
    (define many (if (<= 8 at (- n 2)) (number at 2) 0))
    (for*/list ([i (in-range many)]
                [e (in-value (+ at 2 (* 12 i)))] #:break (> (+ e 12) n)
                [each (in-value (size-of (number (+ e 2) 2)))] #:when each
                [count (in-value (number (+ e 4) 4))]
                [long (in-value (* each count))]
                [from (in-value (if (<= long 4) (+ e 8) (number (+ e 8) 4)))] #:when (<= (+ from long) n))
      (fact (number e 2) (number (+ e 2) 2) count (subbytes bs from (+ from long)))))
  (define whole (table (number 4 4)))
  (define (table-at tag)
    (define f (findf (lambda (f) (and (= (fact-tag f) tag) (= (bytes-length (fact-value f)) 4))) whole))
    (if f (table (integer-bytes->integer (fact-value f) #f big?)) '()))
  (define said (filter (lambda (f) (memv (fact-tag f) first-ones)) whole))
  (define taken (filter (lambda (f) (not (memv (fact-tag f) left-out))) (table-at exif-table)))
  (define where (table-at gps-table))
  (define taken-now (if (null? taken) '() (list* (fact wide 4 1 (written (car size) 4)) (fact high 4 1 (written (cdr size) 4)) taken)))
  (define (even v) (if (odd? (bytes-length v)) (bytes-append v #"\0") v))
  (define (long facts) (+ 6 (* 12 (length facts)) (for/sum ([f (in-list facts)]) (let ([l (bytes-length (even (fact-value f)))]) (if (<= l 4) 0 l)))))
  ;; A table that begins at this place: its entries by their tags, and then the values that have no room in one.
  (define (table->bytes facts at)
    (define-values (entries values-after _next)
      (for/fold ([entries '()] [after '()] [next (+ at 6 (* 12 (length facts)))]) ([f (in-list (sort facts < #:key fact-tag))])
        (define v (even (fact-value f)))
        (define here? (<= (bytes-length v) 4))
        (define entry (bytes-append (written (fact-tag f) 2) (written (fact-type f) 2) (written (fact-count f) 4)
                                    (if here? (bytes-append v (make-bytes (- 4 (bytes-length v)) 0)) (written next 4))))
        (if here? (values (cons entry entries) after next) (values (cons entry entries) (cons v after) (+ next (bytes-length v))))))
    (apply bytes-append (written (length facts) 2) (append (reverse entries) (list (written 0 4)) (reverse values-after))))
  (cond
    [(and (null? said) (null? taken) (null? where)) #f]
    [else
     (define (leads-to tag at) (fact tag 4 1 (written at 4)))
     (define first-long (+ 8 (long said) (* 12 (+ (if (null? taken) 0 1) (if (null? where) 0 1)))))
     (define where-at (+ first-long (if (null? taken) 0 (long taken-now))))
     (define all (append said (if (null? taken) '() (list (leads-to exif-table first-long))) (if (null? where) '() (list (leads-to gps-table where-at)))))
     (bytes-append (subbytes bs 0 4) (written 8 4) (table->bytes all 8)
                   (if (null? taken) #"" (table->bytes taken-now first-long))
                   (if (null? where) #"" (table->bytes where where-at)))]))
