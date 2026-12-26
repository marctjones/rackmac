#lang racket/base
;; Outlines that somebody drew freehand, as Office before 2007 keeps them ([MS-ODRAW] 2.3.6): points, and what to do with them one after the other.
(require racket/contract/base racket/list racket/math "../rackmac-pptx/geometry.rkt")
(provide (contract-out
          ;; steps: numbers that say what to do with how many of the points; none: how says it, 0 for lines, 1 for lines that end where they began, 2 and 3 the same
          ;; for curves. Two outlines, since a part may say that it is not filled, or has no line: what is filled, and what has a line. place: left, top, right and bottom of the paper that the points are on, which is stretched to width and height.
          [drawn-outline (-> (listof (cons/c real? real?)) (listof exact-nonnegative-integer?) exact-integer? (list/c real? real? real? real?) real? real? (or/c #f (cons/c outline? outline?)))]
          ;; What formulas work out, each (list kind a b c); setting: a number of the shape's own, by its key.
          [guide-values (-> (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer?)) (-> exact-integer? real?) (vectorof real?))]))

(define (drawn-outline points steps how place width height)
  (define-values (left top right bottom) (apply values place))
  (define-values (sx sy) (values (if (= left right) 0 (/ width (- right left))) (if (= top bottom) 0 (/ height (- bottom top)))))
  (define its (for/list ([p (in-list points)]) (cons (exact->inexact (* sx (- (car p) left))) (exact->inexact (* sy (- (cdr p) top))))))
  (define parts (if (null? steps) (list (cons '() (all-of its how))) (map (lambda (p) (cons (car p) (done (cdr p) (car p)))) (parts-of its steps))))
  ;; one that does not end where it began is filled all the same, unless the shape says that it is not
  (define (those-without code) (outline (append* (for/list ([p (in-list parts)] #:unless (memf (lambda (s) (= code (quotient s 256))) (car p))) (cdr p))) (list 0.0 0.0 width height) #f #t))
  (and (ormap (lambda (p) (pair? (cdr p))) parts) (cons (those-without #xAA) (those-without #xAB))))

(define (line p) (list 'line (car p) (cdr p)))
(define (move p) (list 'move (car p) (cdr p)))
(define (curve a b c) (list 'curve (car a) (cdr a) (car b) (cdr b) (car c) (cdr c)))
(define (curves points most)
  (let loop ([ps points] [n most]) (if (and (> n 0) (pair? ps) (pair? (cdr ps)) (pair? (cddr ps))) (cons (curve (first ps) (second ps) (third ps)) (loop (cdddr ps) (sub1 n))) '())))
(define (all-of points how)
  (if (null? points) '()
      (append (list (move (car points))) (if (memv how '(2 3)) (curves (cdr points) (length points)) (map line (cdr points))) (if (memv how '(1 3)) '((close)) '()))))

;; Each part of a drawing, which ends with a step of kind 4: (cons steps points).
(define (parts-of points steps)
  (let loop ([ps points] [steps steps])
    (define-values (its others) (splitf-at steps (lambda (s) (not (= 4 (kind-of s))))))
    (define used (for/sum ([s (in-list its)]) (define n (bitwise-and s #x1FFF)) (case (kind-of s) [(0) (max 1 n)] [(1) (* 3 (max 1 n))] [(2) 1] [(5) (bitwise-and s 255)] [else 0])))
    (define-values (now later) (split-at ps (length-up-to ps used)))
    (append (if (null? its) '() (list (cons its now))) (if (pair? others) (loop later (cdr others)) '()))))
(define (kind-of s) (quotient s 8192))
(define (done points steps)
  (define-values (made _points _at)
    (for/fold ([out '()] [ps points] [at #f] #:result (values (reverse out) ps at)) ([s (in-list steps)])
      (define n (bitwise-and s #x1FFF))
      (define (go steps count)
        (define-values (used left) (split-at ps (min count (length-up-to ps count))))
        (values (append (reverse steps) out) left (if (null? used) at (last used))))
      ;; a path that does not say where it begins, begins at its first point
      (case (kind-of s)
        [(0) (define its (take ps (length-up-to ps (max 1 n)))) (go (if at (map line its) (if (null? its) '() (cons (move (car its)) (map line (cdr its))))) (max 1 n))]
        [(1) (define count (* 3 (max 1 n))) (define its (take ps (length-up-to ps count))) (go (if (or at (null? its)) (curves its (max 1 n)) (cons (move (car its)) (curves its (max 1 n)))) count)]
        [(2) (if (pair? ps) (go (list (move (car ps))) 1) (values out ps at))]
        [(3) (values (if (null? out) out (cons '(close) out)) ps at)]
        [(5) (escaped (quotient (bitwise-and s #x1F00) 256) (bitwise-and s 255) ps at out)]
        [else (values out ps at)])))
  made)
(define (length-up-to l n) (let loop ([l l] [i 0]) (if (or (null? l) (= i n)) i (loop (cdr l) (add1 i)))))

;; The rarer steps: quarters of an ellipse that begin sideways or upright, arcs, and curves with one handle. The points of the others are passed over.
(define (escaped code n ps at out)
  (define count (length-up-to ps n))
  (define-values (its left) (split-at ps count))
  (define end (if (null? its) at (last its)))
  (define k 0.5522847498)
  (define (quarters sideways?)
    (for/fold ([steps '()] [at at] [sideways? sideways?] #:result steps) ([p (in-list its)])
      (define-values (dx dy) (values (- (car p) (car at)) (- (cdr p) (cdr at))))
      (values (cons (if sideways? (curve (cons (+ (car at) (* k dx)) (cdr at)) (cons (car p) (- (cdr p) (* k dy))) p) (curve (cons (car at) (+ (cdr at) (* k dy))) (cons (- (car p) (* k dx)) (cdr p)) p)) steps)
              p (not sideways?))))
  ;; along the ellipse in the box of the first two points, from the direction of the third to that of the last
  (define (arcs joined? clockwise?)
    (for/fold ([out out] [at at] #:result (values out left at)) ([four (in-list (fours its))])
      (define-values (a b from to) (apply values four))
      (define-values (cx cy rx ry) (values (/ (+ (car a) (car b)) 2) (/ (+ (cdr a) (cdr b)) 2) (abs (/ (- (car b) (car a)) 2)) (abs (/ (- (cdr b) (cdr a)) 2))))
      (define (angle p) (if (or (zero? rx) (zero? ry)) 0.0 (let ([x (/ (- (car p) cx) rx)] [y (/ (- (cdr p) cy) ry)]) (if (and (zero? x) (zero? y)) 0.0 (radians->degrees (atan y x))))))
      (define start (angle from))
      (define turn (let ([d (- (angle to) start)]) (- d (* 360 (floor (/ d 360))))))
      (define sweep (cond [clockwise? (if (zero? turn) 360 turn)] [else (- turn 360)]))
      (define (on degrees) (let ([r (degrees->radians degrees)]) (cons (+ cx (* rx (cos r))) (+ cy (* ry (sin r))))))
      (define begin (on start))
      (values (append (reverse (arc cx cy rx ry start sweep)) (cons (if (and joined? at) (line begin) (move begin)) out)) (on (+ start sweep)))))
  (cond
    [(null? its) (values out left end)]
    [(memv code '(3 5)) (arcs #t (= code 5))]
    [(memv code '(4 6)) (arcs #f (= code 6))]
    [(not at) (values out left end)]
    [(memv code '(7 8)) (values (append (quarters (= code 7)) out) left end)]
    [(memv code '(1 9)) (values (append (reverse (map line its)) out) left end)]
    [else (values out left at)]))
(define (fours l) (if (< (length-up-to l 4) 4) '() (cons (take l 4) (fours (drop l 4)))))

(define (guide-values guides setting)
  (define made (make-vector (length guides) 0))
  (define (angle v) (degrees->radians (/ v 65536)))
  (define (degrees r) (* 65536 (radians->degrees r)))
  (for ([g (in-list guides)] [i (in-naturals)])
    (define-values (kind a b c)
      (let ([said (first g)])
        ;; a number, or where to find it
        (define (value n bit)
          (cond [(not (bitwise-bit-set? said bit)) (if (> n 32767) (- n 65536) n)]
                [(>= n #x400) (if (< (- n #x400) i) (vector-ref made (- n #x400)) 0)]
                [else (setting n)]))
        (values (bitwise-and said #x1FFF) (value (second g) 13) (value (third g) 14) (value (fourth g) 15))))
    (define v
      (case kind
        [(0) (- (+ a b) c)] [(1) (if (zero? c) 0 (/ (* a b) c))] [(2) (/ (+ a b) 2)] [(3) (abs a)] [(4) (min a b)] [(5) (max a b)] [(6) (if (> a 0) b c)]
        [(7) (sqrt (+ (* a a) (* b b) (* c c)))] [(8) (if (and (zero? a) (zero? b)) 0 (degrees (atan b a)))] [(9) (* a (sin (angle b)))] [(10) (* a (cos (angle b)))]
        [(11) (if (and (zero? b) (zero? c)) 0 (* a (cos (atan c b))))] [(12) (if (and (zero? b) (zero? c)) 0 (* a (sin (atan c b))))] [(13) (sqrt (abs a))]
        [(14) (+ a (* 65536 (- b c)))] [(15) (if (zero? b) 0 (* c (sqrt (max 0 (- 1 (expt (/ a b) 2))))))] [(16) (* a (tan (angle b)))]
        [else 0]))
    (vector-set! made i (if (and (rational? v) (< (abs v) 1e12)) (exact->inexact v) 0)))
  made)
