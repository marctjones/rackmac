#lang racket/base
;; What stands on a page or a slide beside the text: its kind, its place and size, and the bytes of pictures.
(require racket/contract/base racket/list "main.rkt" "words.rkt")
(define number/c (or/c #f exact-nonnegative-integer?))
(provide shape-type placeholder-type image-type movie-type group-type chart-type contents-type line-types
         (contract-out
          ;; in points, from what it is in; angle: in degrees, against the clock. words: what is said of it for those who do not see it, or #f.
          [struct drawn ([x real?] [y real?] [width real?] [height real?] [angle real?] [flips exact-nonnegative-integer?] [link (or/c #f string?)] [words (or/c #f string?)])]
          [drawn-about (-> iwork? number/c drawn?)]
          [names-of (-> iwork? number/c (listof string?))]                     ; the words of its title and its caption, those that show
          [in-order (-> iwork? (listof number/c) (listof number/c))]           ; from the top to the bottom, and from left to right
          ;; Gives of a picture's number (cons name bytes), of a kind that can be shown, or #f. One that is asked for twice is read once.
          [make-pictures (-> iwork? (-> number/c (or/c #f (cons/c string? bytes?))))]
          [picture-of (-> iwork? (-> number/c (or/c #f (cons/c string? bytes?))) number/c (or/c #f (cons/c string? bytes?)))]))     ; the same of an image's or a film's object

(struct drawn (x y width height angle flips link words))
(define-values (shape-type placeholder-type image-type movie-type group-type chart-type contents-type) (values 2011 7 3005 3007 3008 5021 2240))
(define line-types (list shape-type 3004 3009))        ; a line, a line that joins two things, and a shape, without words

;; What all of them have is the first field of the first field, as deep as it goes: a shape with text is a shape, and that is something drawn.
(define (about-of k n)
  (define m (object k n))
  (define deep (case (object-type k n) [(2011) 2] [(2240 7) 3] [(3005 3007 3008 6000 3004) 1] [(3009) 2] [else 1]))
  (for/fold ([m m]) ([_ (in-range deep)]) (message-in m 1)))
(define (drawn-about k n)
  (define m (about-of k n))
  (define g (message-in m 1))
  (define-values (place size) (values (message-in g 1) (message-in g 2)))
  (define (bounded x) (max -1e6 (min 1e6 x)))
  (define words (string-in m 8))
  (drawn (bounded (float-in place 1 0.0)) (bounded (float-in place 2 0.0)) (abs (bounded (float-in size 1 0.0))) (abs (bounded (float-in size 2 0.0)))
         (bounded (float-in g 4 0.0)) (quotient (number-in g 3 0) 4) (string-in m 4) (and words (not (string=? words "")) (string->immutable-string words))))
(define (names-of k n)
  (define m (about-of k n))
  (for*/list ([fields (in-list '((10 . 12) (11 . 13)))] #:unless (true-in? m (cdr fields))
              [words (in-value (storage-words k (shape-storage k (message-in (object k (reference-in m (car fields))) 1))))] #:unless (string=? words ""))
    words))
(define (in-order k numbers)
  (define places (for/hasheqv ([n (in-list numbers)]) (define d (drawn-about k n)) (values n (list (drawn-y d) (drawn-x d)))))
  (sort numbers (lambda (a b) (or (< (first a) (first b)) (and (= (first a) (first b)) (< (second a) (second b))))) #:key (lambda (n) (hash-ref places n))))

(define most-picture-bytes (* 256 1024 1024))        ; of all pictures of a file together
(define largest-picture (* 64 1024 1024))
;; As the person sees it, then as it was, then small.
(define (candidates k n)
  (define m (object k n))
  (define fields (if (eqv? movie-type (object-type k n)) '(15 16) '(15 11 13 16 12)))
  (filter values (for/list ([f (in-list fields)]) (reference-in m f))))
(define (make-pictures k)
  (define kept (make-hasheqv))
  (define left most-picture-bytes)
  (define (bytes-of id)
    (hash-ref! kept id
               (lambda ()
                 (define bs (and (positive? left) (data-name k id) (with-handlers ([exn:fail:user? (lambda (_) #f)]) (data-bytes k id (min left largest-picture)))))
                 (cond [(and bs (regexp-match? #rx#"^(?:\211PNG|\377\330|GIF8|BM)" bs)) (set! left (- left (bytes-length bs))) (cons (string->immutable-string (data-name k id)) (bytes->immutable-bytes bs))]
                       [else #f]))))
  (lambda (id) (and id (bytes-of id))))
(define (picture-of k pictures n) (and (memv (object-type k n) (list image-type movie-type)) (for/or ([id (in-list (candidates k n))]) (pictures id))))
