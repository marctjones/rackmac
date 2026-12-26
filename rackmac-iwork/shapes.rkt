#lang racket/base
;; How a shape of a slide looks, in the words of rackmac-pptx/main.rkt: its outline, what fills it, its line, and where its text goes.
(require racket/contract/base racket/list racket/math "../rackmac-pptx/geometry.rkt" "looks.rkt" "main.rkt" "message.rkt")
(provide (contract-out
          ;; What a style says, and those that it takes after, itself first: of the shape, and of the text in it.
          [struct shape-style ([shape (listof message?)] [text (listof message?)])]
          [shape-style-of (-> iwork? (or/c #f exact-nonnegative-integer?) shape-style?)]
          ;; Of a TSD.FillArchive: a colour, (list 'linear degrees stops), (list 'radial stops), (list 'picture number crop colour), or #f. width, height: of what is filled.
          ;; That colour is like the picture, for when it is not in the file: those of Keynote's own themes stay in the program.
          [fill-of (->* (message? real? real?) (real?) any/c)]
          [style-fill (-> shape-style? real? real? any/c)]
          [style-line (-> shape-style? message? (or/c #f vector?))]                          ; the message is the shape's own (TSD.ShapeArchive)
          [style-plain-line? (-> shape-style? boolean?)]                                      ; #f for a drawn or a picture frame, which is shown as a line
          [media-line (-> iwork? (or/c #f exact-nonnegative-integer?) (values (or/c #f vector?) boolean?))]      ; the same two of a picture, by its style
          ;; Of a TSD.PathSourceArchive. exact?: whether it is the shape itself, and not one that is like it.
          [path-outline (-> message? real? real? (values outline? boolean?))]
          [text-room (-> shape-style? outline? (list/c real? real? real? real?))]
          [text-anchor (-> shape-style? (or/c 'top 'middle 'bottom))]))

(struct shape-style (shape text))
(define (shape-style-of k number)
  (let loop ([n number] [left 50] [shape '()] [text '()])
    (define m (object k n))
    (define drawn (message-in m 1))
    (if (and n (positive? left) (object-type k n))
        (loop (reference-in (message-in drawn 1) 3) (sub1 left) (cons (message-in drawn 11) shape) (cons (message-in m 11) text))
        (shape-style (reverse shape) (reverse text)))))
(define (nearest parts field) (for/first ([p (in-list parts)] #:when (has? p field)) (message-in p field)))

;; ---- fills and lines ----------------------------------------------------------------------------------

(define (inked c opacity)
  (define color (color-of c))
  (define seen (* opacity (max 0.0 (min 1.0 (float-in c 6 1.0)))))
  (cond [(or (not color) (< seen 0.02)) #f]
        [(> seen 0.995) color]
        [else (define n (inexact->exact (round (* 255 seen)))) (string-append "#" (if (< n 16) "0" "") (number->string n 16) (substring color 1))]))
(define (opacity-of parts) (max 0.0 (min 1.0 (or (said parts (lambda (p) (float-in p 3))) 1.0))))

(define max-stops 100)
(define (fill-of f width height [opacity 1.0])
  (define g (message-in f 2))
  (define picture (message-in f 3))
  (define (stops)
    (define seen (* opacity (max 0.0 (min 1.0 (float-in g 3 1.0)))))
    (sort (for/list ([s (in-list (messages-in g 2))] [_ (in-range max-stops)]) (cons (max 0.0 (min 1.0 (float-in s 2 0.0))) (or (inked (message-in s 1) seen) "#00ffffff"))) < #:key car))
  (cond
    [(has? f 1) (inked (message-in f 1) opacity)]
    [(has? f 2)
     (define all (stops))
     (cond [(null? all) #f] [(null? (cdr all)) (cdar all)] [(eqv? 1 (number-in g 1 0)) (list 'radial all)] [else (list 'linear (gradient-degrees g) all)])]
    [(has? f 3) (list 'picture (reference-in picture 6) (and (eqv? 3 (number-in picture 2 1)) (cut-to-fill (message-in picture 4) width height)) (inked (message-in picture 9) opacity))]
    [else #f]))
;; Clockwise from left to right.
(define (gradient-degrees g)
  (define line (message-in g 6))
  (define degrees
    (cond [(has? g 5) (- (radians->degrees (max -1000.0 (min 1000.0 (float-in (message-in g 5) 2 0.0)))))]
          [else (define (along field) (- (float-in (message-in line 2) field 0.0) (float-in (message-in line 1) field 0.0)))
                (define-values (dx dy) (values (along 1) (along 2)))
                (if (and (zero? dx) (zero? dy)) 90.0 (radians->degrees (atan dy dx)))]))
  (- degrees (* 360 (floor (/ degrees 360)))))
;; A picture that covers all of the shape and keeps its form: the parts that are left out at the left, top, right and bottom.
(define (cut-to-fill size width height)
  (define-values (w h) (values (float-in size 1 0.0) (float-in size 2 0.0)))
  (and (> w 0) (> h 0) (> width 0) (> height 0)
       (let* ([times (max (/ width w) (/ height h))] [x (/ (- 1 (/ width (* w times))) 2)] [y (/ (- 1 (/ height (* h times))) 2)])
         (and (or (> x 0.001) (> y 0.001)) (list x y x y)))))

(define (style-fill s width height)
  (define parts (shape-style-shape s))
  (define f (nearest parts 1))
  (and f (fill-of f width height (opacity-of parts))))

(define-values (dashed-line no-line) (values 0 2))         ; kinds of a line's pattern
(define (line-of l opacity [head? #f] [tail? #f])
  (define width (min 1000.0 (float-in l 2 1.0)))
  (define color (inked (message-in l 1) opacity))
  (define pattern (message-in l 6))
  (and color (> width 0) (not (eqv? no-line (number-in pattern 1)))
       (vector (max 0.25 width) color
               (if (eqv? dashed-line (number-in pattern 1)) (let ([lengths (floats-in pattern 4)]) (cond [(null? lengths) 'solid] [(< (first lengths) 1) 'dot] [else 'dash])) 'solid)
               head? tail?)))
(define (style-line s own)
  (define parts (shape-style-shape s))
  (define l (nearest parts 2))
  (define (end? field own-field)
    (define e (if (has? own own-field) (message-in own own-field) (nearest parts field)))
    (and e (pair? (messages-in (message-in e 1) 1)) (not (equal? "none" (string-in e 5)))))
  (and l (line-of l (opacity-of parts) (end? 6 4) (end? 7 5))))
(define (plain-line? l) (not (or (has? l 7) (has? l 8))))
(define (style-plain-line? s) (let ([l (nearest (shape-style-shape s) 2)]) (or (not l) (plain-line? l))))
;; The line around a picture, by its style (TSD.MediaStyleArchive), and whether it is a plain one.
(define (media-line k number)
  (define l
    (let loop ([n number] [left 50])
      (define m (object k n))
      (cond [(or (not n) (zero? left)) #f] [(has? (message-in m 11) 1) (message-in (message-in m 11) 1)] [else (loop (reference-in (message-in m 1) 3) (sub1 left))])))
  (values (and l (line-of l 1.0)) (or (not l) (plain-line? l))))

;; ---- outlines -------------------------------------------------------------------------------------------

(define max-steps 20000)
(define (whole-box width height) (list 0 0 width height))
(define (named name width height [moved (hash)]) (preset-outline name width height moved))
(define (path-outline source width height)
  (define (point m) (cons (float-in m 1 0.0) (float-in m 2 0.0)))
  (define (drawn steps size)       ; from the size that it was made in
    (define (times to from) (if (> from 0) (/ to from) 1))
    (define-values (sx sy) (values (times width (float-in size 1 0.0)) (times height (float-in size 2 0.0))))
    (define (place x y) (list (bounded (* sx x)) (bounded (* sy y))))
    (define scaled (for/list ([s (in-list steps)]) (cons (car s) (let loop ([l (cdr s)]) (if (null? l) '() (append (place (caar l) (cdar l)) (loop (cdr l))))))))
    (outline scaled (whole-box width height) (not (assq 'close scaled)) #t))
  (define (like o) (values o #f))
  (define b (cond [(has? source 7) (message-in (message-in source 7) 1)] [else (message-in source 5)]))
  (cond
    [(pair? (messages-in (message-in b 3) 1)) (values (drawn (path-steps (messages-in (message-in b 3) 1) point) (message-in b 2)) #t)]
    [(has? source 8) (let ([e (message-in source 8)]) (values (drawn (node-steps (messages-in e 1) point) (message-in e 2)) #t))]
    [(has? source 4)
     (define s (message-in source 4))
     (define amount (float-in s 2 0.0))
     (case (number-in s 1)
       [(0) (values (if (> amount 0) (named "roundRect" width height (hash "adj" (rounding amount width height))) (named "rect" width height)) #t)]
       [(1) (values (corners width height (inexact->exact (round (max 3 (min 100 amount)))) #f) #t)]
       [(2) (like (named "chevron" width height))]
       [else (like (named "rect" width height))])]
    [(has? source 3)
     (define s (message-in source 3))
     (define at (point (message-in s 2)))
     (case (number-in s 1)
       [(0) (like (named "leftArrow" width height))] [(1) (like (named "rightArrow" width height))] [(10) (like (named "leftRightArrow" width height))]
       [(100) (like (corners width height (inexact->exact (round (max 3 (min 100 (car at))))) (max 0.0 (min 1.0 (cdr at)))))]
       [(200) (like (named "plus" width height))]
       [else (like (named "rect" width height))])]
    [(has? source 6) (like (named "roundRect" width height (hash "adj" (rounding (float-in (message-in source 6) 4 0.0) width height))))]
    [else (values (named "rect" width height) (null? (message-fields source)))]))
(define (bounded x) (max -1e6 (min 1e6 x)))
(define (rounding radius width height) (inexact->exact (round (* 100000 (min 1/2 (/ (max 0.0 radius) (max 1.0 (min width height))))))))
;; So many corners on an ellipse in the box, the first at the top; with inner, one between each two, so far from the middle.
(define (corners width height n inner)
  (define all (if inner (* 2 n) n))
  (define steps
    (for/list ([i (in-range all)])
      (define far (if (and inner (odd? i)) inner 1))
      (define a (- (/ (* 2 pi i) all) (/ pi 2)))
      (list (if (zero? i) 'move 'line) (* width 1/2 (+ 1 (* far (cos a)))) (* height 1/2 (+ 1 (* far (sin a)))))))
  (outline (append steps '((close))) (whole-box width height) #f #t))

;; Steps with points as pairs.
(define (path-steps elements point)
  (define steps
    (for/fold ([steps '()] [pen '(0.0 . 0.0)] #:result (reverse steps)) ([e (in-list elements)] [_ (in-range max-steps)])
      (define points (map point (messages-in e 2)))
      (define (with n make) (if (= n (length points)) (values (cons (make) steps) (last points)) (values steps pen)))
      (case (number-in e 1)
        [(1) (with 1 (lambda () (cons 'move points)))]
        [(2) (with 1 (lambda () (cons 'line points)))]
        [(3) (with 2 (lambda () (let ([q (first points)] [to (second points)]) (list 'curve (between pen q 2/3) (between to q 2/3) to))))]
        [(4) (with 3 (lambda () (cons 'curve points)))]
        [(5) (values (cons '(close) steps) pen)]
        [else (values steps pen)])))
  ;; a path ends with a move to where the next one would begin
  (reverse (dropf (reverse steps) (lambda (s) (eq? (car s) 'move)))))
(define (between a b part) (cons (+ (car a) (* part (- (car b) (car a)))) (+ (cdr a) (* part (- (cdr b) (cdr a))))))
(define (node-steps subpaths point)
  (append*
   (for/list ([p (in-list subpaths)])
     (define nodes (for/list ([n (in-list (messages-in p 1))] [_ (in-range max-steps)]) (map (lambda (f) (point (message-in n f))) '(1 2 3))))
     (define (to a b) (list 'curve (third a) (first b) (second b)))
     (cond [(null? nodes) '()]
           [else (append (list (list 'move (second (first nodes)))) (for/list ([a (in-list nodes)] [b (in-list (cdr nodes))]) (to a b))
                         (if (true-in? p 2) (list (to (last nodes) (first nodes)) '(close)) '()))]))))

;; ---- text -------------------------------------------------------------------------------------------------

(define (text-room s o)
  (define-values (x y w h) (apply values (outline-text o)))
  (define padding (nearest (shape-style-text s) 6))
  (define (pad field) (if padding (max 0.0 (min 1000.0 (float-in padding field 0.0))) 4.0))
  (define-values (left top right bottom) (values (pad 1) (pad 2) (pad 3) (pad 4)))
  (list (+ x left) (+ y top) (max 1.0 (- w left right)) (max 1.0 (- h top bottom))))
(define (text-anchor s) (case (said (shape-style-text s) (lambda (p) (number-in p 2))) [(1) 'middle] [(2) 'bottom] [else 'top]))
