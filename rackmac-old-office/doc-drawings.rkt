#lang racket/base
;; The pictures and other drawings of a .doc file. One in a line of text is said by the letter that stands for it, with its place in the stream Data. One that floats has
;; a letter in the text too, and its place on the page and its shape are said by tables of their own.
(require racket/list "../rackmac-compound/numbers.rkt" "doc-parts.rkt" "drawing-records.rkt")
(provide (struct-out picture) (struct-out check-box) (struct-out floating) read-inline read-floating)

;; wide, high: in twips. crop: what is cut off, left, top, right and bottom, as parts of it, or #f.
(struct picture (bytes wide high crop) #:transparent)
(struct check-box (checked?) #:transparent)
;; picture: or #f. shape: the number that its words, if it has any, are found by. x, y: twips, from 'margin, 'page or 'text; or the words that DrawingML has for how it is aligned
;; there. wrap: 'square, 'top-and-bottom or 'none.
(struct floating (picture shape x y wide high from-x from-y wrap behind?) #:transparent)

(define most-records-of-a-document 200000)
(define most-floating 5000)
(define-syntax-rule (or-without without body ...)
  (with-handlers ([exn:fail:user? (lambda (_) without)]) (parameterize ([looked (box most-records-of-a-document)]) body ...)))
(define (twips n) (max 0 (min n 60000)))

;; ---- in a line --------------------------------------------------------------------------------------

;; What stands at a place in Data: a picture, a check box or #f.
(define (read-inline f place looks)
  (define data (file-data f))
  (or-without #f
    (define end (+ place (u32 data place)))
    (define head (u16 data (+ place 4)))
    (cond
      [(> end (bytes-length data)) #f]
      [(hash-ref looks 'form? #f) (read-check-box data (+ place head) end)]
      [else
       (define from (+ place head (if (= (u16 data (+ place 6)) #x66) (add1 (bytes-ref data (+ place head))) 0)))       ; a name of a file can stand before it
       (define shape (record-at data from end))
       (define found (and shape (record-at data (rec-to shape) end)))
       (define its-bytes (and found (stored-picture data found)))
       (define (size at by) (twips (quotient (* (u16 data (+ place at)) (u16 data (+ place by))) 1000)))
       (and (bytes? its-bytes) (picture its-bytes (size 28 32) (size 30 34) (crop-of (settings data (inside data shape) (hasheqv)))))])))
;; [MS-DOC] 2.9.78: what a field of a form is. One that says neither has what it began with.
(define (read-check-box data at end)
  (define bits (u16 data (+ at 4)))
  (define (after-text i) (+ i 2 (* 2 (add1 (u16 data i)))))
  (and (= (u32 data at) #xFFFFFFFF) (= (bitwise-and bits 3) 1)
       (let ([said (bitwise-bit-field bits 2 7)] [usual (after-text (+ at 10))])
         (check-box (if (= said 25) (and (<= (+ usual 2) end) (= 1 (u16 data usual))) (= said 1))))))

(define (crop-of h)
  (define (part key) (define n (hash-ref h key 0)) (/ (if (> n #x7FFFFFFF) (- n #x100000000) n) 65536))
  (define all (map part '(258 256 259 257)))
  (and (ormap (lambda (n) (not (zero? n))) all) (andmap (lambda (n) (< -1 n 1)) all) all))

;; ---- floating ---------------------------------------------------------------------------------------

;; The place of its letter in the text -> what floats. headers: where the text of headers begins.
(define (read-floating f headers)
  (or-without (hasheqv)
    (define table (file-table f))
    (define-values (shapes store) (read-shapes f))
    (for*/hasheqv ([part (in-list (list (cons 40 0) (cons 41 headers)))]
                   [said (in-list (take-up-to (read-places f (car part) 26) most-floating))])
      (define at (cdr said))
      (define its (hash-ref shapes (u32 table at) (hasheqv)))
      (define-values (left top right bottom) (apply values (for/list ([i 4]) (s32 table (+ at 4 (* 4 i))))))
      (define flags (u16 table (+ at 20)))
      ;; the shape can say it anew, and how it is aligned
      (define (from bits key) (vector-ref #(margin page text text) (hash-ref its key (bitwise-bit-field flags bits (+ bits 2)))))
      (define (place n key words) (let ([how (hash-ref its key 0)]) (if (<= 1 how (length words)) (list-ref words (sub1 how)) n)))
      (define-values (wide high) (values (twips (- right left)) (twips (- bottom top))))
      (define found (hash-ref store (hash-ref its 260 0) #f))
      (values (+ (cdr part) (car said))
              (floating (and (bytes? found) (picture found wide high (crop-of its))) (u32 table at)
                        (place left #x38F '("left" "center" "right" "inside" "outside")) (place top #x391 '("top" "center" "bottom" "inside" "outside"))
                        wide high (from 1 #x390) (from 3 #x392)
                        (case (bitwise-bit-field flags 5 9) [(1) 'top-and-bottom] [(3) 'none] [else 'square]) (bitwise-bit-set? flags 14))))))

;; The settings of each shape by its number, and the pictures by theirs.
(define (read-shapes f)
  (define table (file-table f))
  (define-values (at long) (part-of f 50))
  (define end (+ at long))
  (define all (and (> long 0) (record-at table at end)))
  (define shapes (make-hasheqv))
  (define (note! r)
    (case (rec-type r)
      [(#xF002 #xF003) (for-each note! (inside table r))]
      [(#xF004)
       (define k (inside table r))
       (define its (of-type k #xF00A))
       (when (long? its 4) (hash-set! shapes (u32 table (rec-from its)) (settings table k (hasheqv))))]))
  (when all
    ;; each drawing has a byte before it that says whether it is of the headers
    (let loop ([i (add1 (rec-to all))])
      (define r (record-at table i end))
      (when r (note! r) (loop (add1 (rec-to r))))))
  (values shapes (if all (stored-pictures table (inside table (of-type (inside table all) #xF001)) (file-main f)) (hasheqv))))
