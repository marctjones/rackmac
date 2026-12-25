#lang racket/base
;; Outlines as lists of steps, (move x y), (line x y), (curve x1 y1 x2 y2 x y) and (close), from the words of a path and from the basic shapes. Pure.
(require racket/contract/base racket/list racket/match racket/math "values.rkt")
(define step/c (cons/c (or/c 'move 'line 'curve 'close) (listof flonum?)))
(define steps/c (listof step/c))
(provide
 steps/c
 (contract-out
  ;; As far as the words can be read, as every program shows them. more: how many steps there may be.
  [path-in (->* (string?) (exact-nonnegative-integer?) steps/c)]
  [box-steps (->* (real? real? real? real?) (real? real?) steps/c)]          ; x, y, width, height, and how round its corners are across and down
  [oval-steps (-> real? real? real? real? steps/c)]                          ; the middle, and how far it is from it across and down
  [points-steps (-> (listof real?) boolean? steps/c)]                        ; x and y in turn, closed or not
  [moved-steps (-> matrix/c steps/c steps/c)]
  ;; Left, top, right and bottom of all points that are named, or #f for none.
  [steps-box (-> steps/c (or/c #f (list/c flonum? flonum? flonum? flonum?)))]
  ;; Where its corners are, for arrowheads: (vector x y from-angle to-angle), in degrees, #f where nothing comes or goes.
  [corners (-> steps/c (listof vector?))]))

(define (fl v) (real->double-flonum v))
(define (step name . ns) (cons name (map fl ns)))

;; ---- the words of a path ----------------------------------------------------------------------------

;; Each letter takes so many numbers at a time. The flags of an arc may stand without a space, as in a1 1 0 0110 10.
(define flag-rx #px"^[\\s,]*([01])")
(define number-rx #px"^[\\s,]*([-+]?(?:[0-9]+[.]?[0-9]*|[.][0-9]+)(?:[eE][-+]?[0-9]{1,3})?)")
(define letter-rx #px"^[\\s,]*([MmLlHhVvCcSsQqTtAaZz])")
(define (path-in words [more 200000])
  (define in (string->bytes/utf-8 words))
  (define end (bytes-length in))
  ;; -> the match as a string or #f, and where it ends. No number is longer than 64 characters.
  (define (take rx at)
    (define m (regexp-match-positions rx in at (min end (+ at 400))))
    (if m (values (bytes->string/latin-1 (subbytes in (caadr m) (cdadr m))) (cdadr m)) (values #f at)))
  (define (numbers count at arc?)
    (let loop ([i 0] [at at] [out '()])
      (cond [(= i count) (values (reverse out) at)]
            [else
             (define-values (s next) (take (if (and arc? (memv i '(3 4))) flag-rx number-rx) at))
             (define n (and s (number-in s)))
             (if n (loop (add1 i) next (cons n out)) (values #f at))])))
  ;; x y: where the pen is. sx sy: where this part began. cx cy: the last point that pulled a curve, and of which kind.
  (let loop ([at 0] [letter #f] [x 0.0] [y 0.0] [sx 0.0] [sy 0.0] [pull #f] [open? #f] [out '()] [left more])
    (define-values (new after) (take letter-rx at))
    (define-values (now from) (if new (values (string-ref new 0) after) (values letter at)))
    (define (done) (reverse out))
    (define what (and now (char-downcase now)))
    (define near? (and now (char-lower-case? now)))
    (define (ax v) (if near? (+ x v) v))
    (define (ay v) (if near? (+ y v) v))
    (cond
      [(or (not now) (<= left 0)) (done)]
      [(and (null? out) (not (eqv? what #\m))) (done)]
      [(eqv? what #\z)
       (if new (loop from #f sx sy sx sy #f #f (if open? (cons '(close) out) out) (sub1 left)) (done))]
      [else
       (define-values (ns next) (numbers (case what [(#\m #\l #\t) 2] [(#\h #\v) 1] [(#\s #\q) 4] [(#\c) 6] [else 7]) from (eqv? what #\a)))
       ;; after a close, the next part begins where the last one did
       (define begun (if (or open? (eqv? what #\m)) out (cons (step 'move x y) out)))
       (define (go x* y* pull steps) (loop next now x* y* (if open? sx x) (if open? sy y) pull #t (append (reverse steps) begun) (- left (length steps))))
       (match ns
         [#f (done)]
         [_ #:when (eqv? what #\m)
            (define-values (x* y*) (values (ax (first ns)) (ay (second ns))))
            (loop next (if near? #\l #\L) x* y* x* y* #f #t (cons (step 'move x* y*) out) (sub1 left))]
         [(list v) (define-values (x* y*) (if (eqv? what #\h) (values (ax v) y) (values x (ay v)))) (go x* y* #f (list (step 'line x* y*)))]
         [(list a b) #:when (eqv? what #\l) (go (ax a) (ay b) #f (list (step 'line (ax a) (ay b))))]
         [(list a b c d e f) (go (ax e) (ay f) (list 'cubic (ax c) (ay d)) (list (step 'curve (ax a) (ay b) (ax c) (ay d) (ax e) (ay f))))]
         [(list a b c d) #:when (eqv? what #\s)
          (define-values (px py) (mirrored pull 'cubic x y))
          (go (ax c) (ay d) (list 'cubic (ax a) (ay b)) (list (step 'curve px py (ax a) (ay b) (ax c) (ay d))))]
         [(list a b c d) (go (ax c) (ay d) (list 'square (ax a) (ay b)) (list (square-curve x y (ax a) (ay b) (ax c) (ay d))))]
         [(list a b)
          (define-values (px py) (mirrored pull 'square x y))
          (go (ax a) (ay b) (list 'square px py) (list (square-curve x y px py (ax a) (ay b))))]
         [(list rx ry turn large sweep a b) (go (ax a) (ay b) #f (arc-steps x y (abs rx) (abs ry) turn (= large 1) (= sweep 1) (ax a) (ay b)))])])))
(define (mirrored pull kind x y)
  (match pull [(list (== kind) px py) (values (- (* 2 x) px) (- (* 2 y) py))] [_ (values x y)]))
(define (square-curve x0 y0 px py x y)
  (define (part a b) (+ a (* 2/3 (- b a))))
  (step 'curve (part x0 px) (part y0 py) (part x px) (part y py) x y))

;; An arc of an oval, as SVG's own notes reckon it (F.6.5).
(define (arc-steps x0 y0 rx0 ry0 degrees large? sweep? x y)
  (cond
    [(and (= x0 x) (= y0 y)) '()]
    [(or (< rx0 1e-9) (< ry0 1e-9)) (list (step 'line x y))]
    [else
     (define turn (degrees->radians degrees))
     (define-values (c s) (values (cos turn) (sin turn)))
     (define-values (hx hy) (values (/ (- x0 x) 2) (/ (- y0 y) 2)))
     (define-values (px py) (values (+ (* c hx) (* s hy)) (- (* c hy) (* s hx))))
     (define grow (sqrt (max 1.0 (+ (sqr (/ px rx0)) (sqr (/ py ry0))))))
     (define-values (rx ry) (values (* grow rx0) (* grow ry0)))
     (define over (+ (sqr (* rx py)) (sqr (* ry px))))
     (define k (* (if (eq? large? sweep?) -1 1) (sqrt (max 0.0 (/ (- (sqr (* rx ry)) over) over)))))
     (define-values (mx my) (values (* k (/ (* rx py) ry)) (* k -1 (/ (* ry px) rx))))
     (define-values (cx cy) (values (+ (- (* c mx) (* s my)) (/ (+ x0 x) 2)) (+ (* s mx) (* c my) (/ (+ y0 y) 2))))
     (define from (atan (/ (- py my) ry) (/ (- px mx) rx)))
     (define to (atan (/ (- (- py) my) ry) (/ (- (- px) mx) rx)))
     (define round-it (* 2 pi))
     (define span (let ([d (- to from)]) (cond [(and sweep? (< d 0)) (+ d round-it)] [(and (not sweep?) (> d 0)) (- d round-it)] [else d])))
     (define pieces (max 1 (exact-ceiling (/ (abs span) (+ (/ pi 2) 1e-6)))))
     (define each (/ span pieces))
     (define pull (* 4/3 (tan (/ each 4))))
     (define (at u v) (values (+ cx (- (* c rx u) (* s ry v))) (+ cy (* s rx u) (* c ry v))))
     (for/list ([i (in-range pieces)])
       (define-values (a b) (values (+ from (* i each)) (+ from (* (add1 i) each))))
       (define-values (x1 y1) (at (- (cos a) (* pull (sin a))) (+ (sin a) (* pull (cos a)))))
       (define-values (x2 y2) (at (+ (cos b) (* pull (sin b))) (- (sin b) (* pull (cos b)))))
       (define-values (x3 y3) (if (= i (sub1 pieces)) (values x y) (at (cos b) (sin b))))
       (step 'curve x1 y1 x2 y2 x3 y3))]))

;; ---- shapes -----------------------------------------------------------------------------------------

(define pull 0.5522847498)      ; how far the points that pull a quarter of a circle are, in parts of its radius
(define (box-steps x y w h [rx 0] [ry 0])
  (define-values (a b) (values (min rx (/ w 2)) (min ry (/ h 2))))
  (define-values (r t) (values (+ x w) (+ y h)))
  (cond
    [(or (<= a 0) (<= b 0)) (list (step 'move x y) (step 'line r y) (step 'line r t) (step 'line x t) '(close))]
    [else
     (define-values (p q) (values (* a (- 1 pull)) (* b (- 1 pull))))
     (list (step 'move (+ x a) y) (step 'line (- r a) y) (step 'curve (- r p) y r (+ y q) r (+ y b))
           (step 'line r (- t b)) (step 'curve r (- t q) (- r p) t (- r a) t)
           (step 'line (+ x a) t) (step 'curve (+ x p) t x (- t q) x (- t b))
           (step 'line x (+ y b)) (step 'curve x (+ y q) (+ x p) y (+ x a) y) '(close))]))
(define (oval-steps cx cy rx ry)
  (define-values (p q) (values (* pull rx) (* pull ry)))
  (list (step 'move (+ cx rx) cy)
        (step 'curve (+ cx rx) (+ cy q) (+ cx p) (+ cy ry) cx (+ cy ry)) (step 'curve (- cx p) (+ cy ry) (- cx rx) (+ cy q) (- cx rx) cy)
        (step 'curve (- cx rx) (- cy q) (- cx p) (- cy ry) cx (- cy ry)) (step 'curve (+ cx p) (- cy ry) (+ cx rx) (- cy q) (+ cx rx) cy) '(close)))
(define (points-steps ns closed?)
  (define points (let loop ([ns ns]) (if (or (null? ns) (null? (cdr ns))) '() (cons (take ns 2) (loop (cddr ns))))))
  (if (null? points)
      '()
      (append (for/list ([p (in-list points)] [i (in-naturals)]) (step (if (zero? i) 'move 'line) (first p) (second p))) (if closed? '((close)) '()))))

(define (moved-steps m steps)
  (if (equal? m unmoved)
      steps
      (for/list ([s (in-list steps)])
        (cons (car s) (let loop ([ns (cdr s)]) (if (null? ns) '() (let-values ([(x y) (matrix-at m (car ns) (cadr ns))]) (list* x y (loop (cddr ns))))))))))
(define (steps-box steps)
  (define-values (l t r b)
    (for*/fold ([l +inf.0] [t +inf.0] [r -inf.0] [b -inf.0]) ([s (in-list steps)] [p (in-list (let loop ([ns (cdr s)]) (if (null? ns) '() (cons ns (loop (cddr ns))))))])
      (values (min l (car p)) (min t (cadr p)) (max r (car p)) (max b (cadr p)))))
  (and (<= l r) (list l t r b)))

;; ---- corners ----------------------------------------------------------------------------------------

(define (corners steps)
  (define (angle x0 y0 x y) (and (not (and (= x0 x) (= y0 y))) (radians->degrees (atan (- y y0) (- x x0)))))
  ;; each step as where it ends, how it leaves and how it comes in
  (define-values (out _x _y _sx _sy)
    (for/fold ([out '()] [x 0.0] [y 0.0] [sx 0.0] [sy 0.0]) ([s (in-list steps)])
      (define (left-by a) (if (null? out) out (cons (vector-set (car out) 3 a) (cdr out))))
      (match s
        [(list 'move a b) (values (cons (vector a b #f #f) out) a b a b)]
        [(list 'line a b) (define at (angle x y a b)) (values (cons (vector a b at #f) (left-by at)) a b sx sy)]
        [(list 'curve a b c d e f)
         (define leaves (or (angle x y a b) (angle x y c d) (angle x y e f)))
         (define comes (or (angle c d e f) (angle a b e f) (angle x y e f)))
         (values (cons (vector e f comes #f) (left-by leaves)) e f sx sy)]
        [_ (define at (angle x y sx sy)) (values (cons (vector sx sy at #f) (left-by at)) sx sy sx sy)])))
  (reverse out))
(define (vector-set v i new) (for/vector ([old (in-vector v)] [j (in-naturals)]) (if (= i j) new old)))
