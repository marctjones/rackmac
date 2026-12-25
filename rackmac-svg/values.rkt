#lang racket/base
;; What the attributes of an SVG file say: numbers, lengths, matrices and colours. The words are a stranger's, so a number is read by its own pattern,
;; never by Racket's reader, and is finite and of a size that can be reckoned with. Pure.
(require racket/contract/base racket/flonum racket/list racket/match racket/math racket/string "color-names.rkt")
(define matrix/c (vector/c flonum? flonum? flonum? flonum? flonum? flonum? #:flat? #t))
(define rgba/c (list/c byte? byte? byte? (real-in 0 1)))
(provide
 matrix/c rgba/c
 (contract-out
  [numbers-in (-> string? (listof flonum?))]
  [number-in (-> (or/c #f string?) (or/c #f flonum?))]                       ; the whole of it is a number
  ;; In units of the drawing, or #f. whole: what a percentage is of. em: the size of the words.
  [length-in (->* ((or/c #f string?)) (#:whole real? #:em real?) (or/c #f flonum?))]
  [part-in (-> (or/c #f string?) real? flonum?)]                             ; 0 to 1, as a number or a percentage; else the second
  ;; A matrix is a b c d e f: x goes to ax + cy + e, and y to bx + dy + f.
  [unmoved matrix/c]
  [matrix-times (-> matrix/c matrix/c matrix/c)]                             ; the second is done first
  [matrix-inverse (-> matrix/c (or/c #f matrix/c))]
  [matrix-at (-> matrix/c real? real? (values flonum? flonum?))]
  [matrix-growth (-> matrix/c flonum?)]                                      ; how many times as long a line becomes, about
  [shift (-> real? real? matrix/c)]
  [scaling (-> real? real? matrix/c)]
  [turning (-> real? matrix/c)]                                              ; degrees, clockwise
  [transform-in (-> (or/c #f string?) matrix/c)]
  [color-in (-> string? (or/c #f rgba/c))]
  [color-text (->* (rgba/c) (real?) string?)]))                              ; "#aarrggbb", its opacity so many times

(define number-rx #px"[-+]?(?:[0-9]+[.]?[0-9]*|[.][0-9]+)(?:[eE][-+]?[0-9]{1,3})?")
(define whole-rx (pregexp (string-append "^\\s*(" (object-name number-rx) ")\\s*(%|[a-zA-Z]*)\\s*$")))
(define most 1e9)
(define (as-number s)
  (define n (and (< (string-length s) 60) (string->number s 10 'number-or-false 'decimal-as-inexact)))
  (define v (if n (real->double-flonum n) 0.0))
  (if (rational? v) (max (- most) (min most v)) 0.0))
(define (numbers-in s) (map as-number (regexp-match* number-rx s)))
(define (number-in s) (match (and s (regexp-match whole-rx s)) [(list _ n "") (as-number n)] [_ #f]))
(define (length-in s #:whole [whole 100.0] #:em [em 16.0])
  (match (and s (regexp-match whole-rx s))
    [(list _ n unit)
     (define times
       (case (string-downcase unit)
         [("" "px") 1.0] [("pt") 4/3] [("pc") 16.0] [("in") 96.0] [("cm") (/ 96 2.54)] [("mm") (/ 96 25.4)] [("q") (/ 96 101.6)]
         [("em") em] [("rem") 16.0] [("ex" "ch") (/ em 2)] [("%") whole] [else #f]))
     (define all (and times (fl* (as-number n) (real->double-flonum times))))
     (and all (if (string=? unit "%") (fl/ all 100.0) all))]
    [_ #f]))
(define (part-in s usual) (real->double-flonum (max 0 (min 1 (or (length-in s #:whole 1.0) usual)))))

;; ---- matrices ---------------------------------------------------------------------------------------

(define (matrix . ns) (apply vector-immutable (map real->double-flonum ns)))
(define unmoved (matrix 1 0 0 1 0 0))
(define (matrix-times m n)
  (match-define (vector a b c d e f) m)
  (match-define (vector A B C D E F) n)
  (matrix (+ (* a A) (* c B)) (+ (* b A) (* d B)) (+ (* a C) (* c D)) (+ (* b C) (* d D)) (+ (* a E) (* c F) e) (+ (* b E) (* d F) f)))
(define (matrix-at m x y)
  (match-define (vector a b c d e f) m)
  (values (+ (* a x) (* c y) e) (+ (* b x) (* d y) f)))
(define (matrix-inverse m)
  (match-define (vector a b c d e f) m)
  (define by (- (* a d) (* b c)))
  (and (rational? by) (> (abs by) 1e-18)
       (matrix (/ d by) (/ (- b) by) (/ (- c) by) (/ a by) (/ (- (* c f) (* d e)) by) (/ (- (* b e) (* a f)) by))))
(define (matrix-growth m)
  (match-define (vector a b c d _ _) m)
  (sqrt (abs (- (* a d) (* b c)))))
(define (shift x y) (matrix 1 0 0 1 x y))
(define (scaling x y) (matrix x 0 0 y 0 0))
(define (turning degrees)
  (define r (degrees->radians degrees))
  ;; a quarter turn is one exactly, so that words turned so stay sharp
  (define-values (c s) (match (modulo (if (integer? degrees) (inexact->exact degrees) 1) 360) [0 (values 1 0)] [90 (values 0 1)] [180 (values -1 0)] [270 (values 0 -1)] [_ (values (cos r) (sin r))]))
  (matrix c s (- s) c 0 0))

(define (transform-in s)
  (for/fold ([m unmoved]) ([one (in-list (if s (regexp-match* #px"([a-zA-Z]+)\\s*\\(([^)]*)\\)" s #:match-select cdr) '()))])
    (matrix-times
     m
     (match (cons (string-downcase (first one)) (numbers-in (second one)))
       [(list "matrix" a b c d e f) (matrix a b c d e f)]
       [(list "translate" x) (shift x 0)]
       [(list "translate" x y) (shift x y)]
       [(list "scale" k) (scaling k k)]
       [(list "scale" x y) (scaling x y)]
       [(list "rotate" a) (turning a)]
       [(list "rotate" a x y) (matrix-times (shift x y) (matrix-times (turning a) (shift (- x) (- y))))]
       [(list "skewx" a) (matrix 1 0 (tan (degrees->radians a)) 1 0 0)]
       [(list "skewy" a) (matrix 1 (tan (degrees->radians a)) 0 1 0 0)]
       [_ unmoved]))))

;; ---- colours ----------------------------------------------------------------------------------------

(define (byte-of v) (max 0 (min 255 (exact-round v))))
(define (color-in s)
  (define t (string-downcase (string-trim s)))
  (match t
    [(pregexp #px"^#([0-9a-f]{3,8})$" (list _ digits))
     (define (hex from count) (string->number (substring digits from (+ from count)) 16))
     (define n (string-length digits))
     (case n
       [(3 4) (list (* 17 (hex 0 1)) (* 17 (hex 1 1)) (* 17 (hex 2 1)) (if (= n 4) (/ (hex 3 1) 15.0) 1))]
       [(6 8) (list (hex 0 2) (hex 2 2) (hex 4 2) (if (= n 8) (/ (hex 6 2) 255.0) 1))]
       [else #f])]
    [(pregexp #px"^(rgb|hsl)a?\\(([^)]*)\\)$" (list _ kind inside))
     (define parts (string-split inside #px"[\\s,/]+"))
     (match parts
       [(list-rest a b c more)
        (define alpha (if (pair? more) (part-in (car more) 1) 1))
        (cond
          [(string=? kind "rgb") (list* (append (for/list ([p (in-list (list a b c))]) (byte-of (or (length-in p #:whole 255.0) 0))) (list alpha)))]
          [else (append (hsl (or (number-in (string-trim a "deg")) 0.0) (part-in b 0) (part-in c 0)) (list alpha))])]
       [_ #f])]
    ["transparent" (list 0 0 0 0)]
    ;; one colour for a light window and one for a dark: a drawing is on white
    [(pregexp #px"^light-dark\\((.*)\\)$" (list _ inside)) (color-in (first-part inside))]
    [(pregexp #px"^var\\([^,]*,(.*)\\)$" (list _ usual)) (color-in usual)]
    [_ (define c (hash-ref color-names t #f)) (and c (color-in c))]))
;; Up to the first comma that is in no parentheses.
(define (first-part s)
  (let loop ([i 0] [depth 0])
    (cond [(= i (string-length s)) s]
          [else (case (string-ref s i)
                  [(#\() (loop (add1 i) (add1 depth))] [(#\)) (loop (add1 i) (sub1 depth))]
                  [(#\,) (if (zero? depth) (substring s 0 i) (loop (add1 i) depth))]
                  [else (loop (add1 i) depth)])])))
(define (hsl degrees s l)
  (define (at n)
    (define k (let ([v (+ n (/ degrees 30.0))]) (- v (* 12 (floor (/ v 12))))))
    (byte-of (* 255 (- l (* s (min l (- 1 l)) (max -1 (min (- k 3) (- 9 k) 1)))))))
  (list (at 0) (at 8) (at 4)))
(define (color-text c [opacity 1])
  (string-append* "#" (for/list ([v (in-list (list (byte-of (* 255 opacity (fourth c))) (first c) (second c) (third c)))])
                        (string-append (if (< v 16) "0" "") (number->string v 16)))))
