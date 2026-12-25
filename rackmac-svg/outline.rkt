#lang racket/base
;; Whatever draws needs only to know how to fill an outline with the nonzero rule. Here a line along an outline becomes one to fill, and an outline
;; for the other rule, evenodd, becomes one for nonzero. Pure.
(require racket/contract/base racket/flonum racket/list racket/match racket/math "steps.rkt")
(provide
 (contract-out
  ;; Each part as points: (cons closed? points). near: how far a point may be from the curve.
  [flat-parts (-> steps/c (>/c 0) (listof (cons/c boolean? (listof (cons/c flonum? flonum?)))))]
  ;; The line along it. dashes: lengths drawn and left out in turn, '() for all of it; offset: how far into them it begins.
  [stroke-steps (->* (steps/c (>/c 0) #:near (>/c 0))
                     (#:cap (or/c 'butt 'round 'square) #:join (or/c 'miter 'round 'bevel) #:limit real? #:dashes (listof (>=/c 0)) #:offset real?)
                     steps/c)]
  [evenodd-steps (-> steps/c (>/c 0) steps/c)]))

(define (far a b) (let ([x (fl- (car b) (car a))] [y (fl- (cdr b) (cdr a))]) (flsqrt (fl+ (fl* x x) (fl* y y)))))
(define (between a b part) (cons (+ (car a) (* part (- (car b) (car a)))) (+ (cdr a) (* part (- (cdr b) (cdr a))))))
(define (polygon points) (append (cons (list 'move (caar points) (cdar points)) (for/list ([p (in-list (cdr points))]) (list 'line (car p) (cdr p)))) '((close))))

(define most-pieces 200)        ; of one curve
(define most-points 1000000)     ; of all of a path
(define (flat-parts steps near)
  (define (done points closed? out) (if (null? points) out (cons (cons closed? (reverse points)) out)))
  (define most (max 4 (min most-pieces (quotient most-points (max 1 (length steps))))))
  (define-values (points out)
    (for/fold ([points '()] [out '()]) ([s (in-list steps)])
      (match s
        [(list 'move x y) (values (list (cons x y)) (done points #f out))]
        [(list 'line x y) (values (cons (cons x y) points) out)]
        [(list 'curve x1 y1 x2 y2 x y)
         (define-values (x0 y0) (values (caar points) (cdar points)))
         ;; how much it bends says how many pieces look round
         (define bend (max (sqrt (+ (sqr (+ x0 (* -2 x1) x2)) (sqr (+ y0 (* -2 y1) y2)))) (sqrt (+ (sqr (+ x1 (* -2 x2) x)) (sqr (+ y1 (* -2 y2) y))))))
         (define pieces (max 1 (min most (exact-ceiling (sqrt (min 1e6 (/ (* 3/4 bend) near)))))))
         (values (for/fold ([points points] #:result (cons (cons x y) points)) ([i (in-range 1 pieces)])
                   (define t (fl/ (->fl i) (->fl pieces)))
                   (define u (fl- 1.0 t))
                   (define-values (a b c d) (values (fl* u (fl* u u)) (fl* 3.0 (fl* u (fl* u t))) (fl* 3.0 (fl* u (fl* t t))) (fl* t (fl* t t))))
                   (cons (cons (fl+ (fl+ (fl* a x0) (fl* b x1)) (fl+ (fl* c x2) (fl* d x))) (fl+ (fl+ (fl* a y0) (fl* b y1)) (fl+ (fl* c y2) (fl* d y)))) points))
                 out)]
        [_ (values '() (done points #t out))])))
  (reverse (done points #f out)))

;; ---- a line along an outline ------------------------------------------------------------------------

(define (stroke-steps steps width #:near near #:cap [cap 'butt] #:join [join 'miter] #:limit [limit 4] #:dashes [dashes '()] #:offset [offset 0])
  (define half (/ (real->double-flonum width) 2))
  (define tiny (* 1e-4 near))
  (define parts (flat-parts steps near))
  ;; too fine to be seen, or too many
  (define its (if (odd? (length dashes)) (append dashes dashes) dashes))
  (define round (apply + its))
  (define (long points) (for/sum ([a (in-list points)] [b (in-list (cdr points))]) (far a b)))
  (define pattern (and (pair? its) (> round (* 1e-3 near)) (<= (* (length its) (+ (length parts) (/ (for/sum ([p (in-list parts)]) (long (cdr p))) round))) most-dashes) its))
  (append*
   (for/list ([part (in-list parts)])
     (define points (apart (cdr part) tiny (car part)))
     (define closed? (and (car part) (pair? (cdr points))))
     (cond
       [(null? (cdr points)) (dot (car points) half cap near)]
       [(not pattern) (along points half closed? cap join limit near)]
       [else (append* (for/list ([d (in-list (dashed (if closed? (append points (list (car points))) points) pattern offset))])
                        (if (null? (cdr d)) (dot (car d) half cap near) (along d half #f cap join limit near))))]))))

(define (apart points tiny closed?)
  (define kept (reverse (for/fold ([out (list (car points))]) ([p (in-list (cdr points))]) (if (<= (far (car out) p) tiny) out (cons p out)))))
  (if (and closed? (pair? (cdr kept)) (<= (far (last kept) (car kept)) tiny)) (drop-right kept 1) kept))
(define (dot p half cap near)
  (case cap
    [(round) (polygon (round-from p (cons half 0.0) (* 2 pi) near))]
    [(square) (polygon (for/list ([c (in-list '((-1 . -1) (1 . -1) (1 . 1) (-1 . 1)))]) (cons (+ (car p) (* half (car c))) (+ (cdr p) (* half (cdr c))))))]
    [else '()]))

;; Points round p, from p + n, over an angle that rises.
(define (round-from p n angle near)
  (define r (sqrt (+ (sqr (car n)) (sqr (cdr n)))))
  (define pieces (max 2 (min 64 (exact-ceiling (/ angle (* 2 (acos (max 0.5 (- 1 (min 0.5 (/ near r)))))))))))
  (for/list ([i (in-range (add1 pieces))])
    (define a (* angle (/ i pieces)))
    (define-values (c s) (values (cos a) (sin a)))
    (cons (+ (car p) (- (* c (car n)) (* s (cdr n)))) (+ (cdr p) (* s (car n)) (* c (cdr n))))))

;; One outline: along one side, round the end, and back along the other; two when it is closed. At a bend the inner side goes through the line's own point, which keeps
;; what it winds round there from cancelling.
(define (along points half closed? cap join limit near)
  (define ends (if closed? (append (cdr points) (list (car points))) (cdr points)))
  ;; each piece: from, to, and what leads from its middle to its side, on the left as it goes with y down
  (define pieces
    (for/list ([a (in-list points)] [b (in-list ends)])
      (define d (far a b))
      (vector a b (cons (* half (/ (- (cdr b) (cdr a)) d)) (* half -1 (/ (- (car b) (car a)) d))))))
  (define (by p v k) (cons (+ (car p) (* k (car v))) (+ (cdr p) (* k (cdr v)))))
  ;; both sides, the last point first
  (define-values (left right)
    (for/fold ([left '()] [right '()]) ([p (in-list pieces)] [next (in-list (append (cdr pieces) (list (and closed? (car pieces)))))])
      (match-define (vector a b n) p)
      (define-values (more-left more-right) (if next (corner b n (vector-ref next 2) half join limit near) (values '() '())))
      (values (append (reverse more-left) (list* (by b n 1) (by a n 1) left)) (append (reverse more-right) (list* (by b n -1) (by a n -1) right)))))
  (define (end-at p n)        ; round the end, from p + n to p - n
    (case cap
      [(round) (round-from p n pi near)]
      [(square) (let ([out (cons (- (cdr n)) (car n))]) (list (by (by p n 1) out 1) (by (by p n -1) out 1)))]
      [else '()]))
  (cond
    [closed? (append (polygon (reverse left)) (polygon right))]
    [else
     (match-define (vector start _ n) (car pieces))
     (match-define (vector _ end m) (last pieces))
     (polygon (append (reverse left) (end-at end m) right (end-at start (cons (- (car n)) (- (cdr n))))))]))

;; What each side has between two pieces, as points.
(define (corner at n m half join limit near)
  (define turn (- (* (car n) (cdr m)) (* (cdr n) (car m))))
  (define angle (atan (abs turn) (+ (* (car n) (car m)) (* (cdr n) (cdr m)))))
  (cond
    [(< angle 1e-4) (values '() '())]
    [else
     (define left? (positive? turn))       ; the outer side is that of n and m
     (define (out v) (if left? v (cons (- (car v)) (- (cdr v)))))
     (define-values (a b) (if left? (values (out n) (out m)) (values (out m) (out n))))      ; so that a to b always rises
     (define sharp (/ 1 (max 1e-6 (cos (/ angle 2)))))            ; how long the mitre is, in widths
     (define slight? (< angle 0.2))        ; as where a curve is in pieces
     (define outer
       (cond
         [(and (eq? join 'round) (not slight?)) (round-from at a angle near)]
         [(or slight? (and (eq? join 'miter) (<= sharp (max 1 limit))))
          (define k (/ (sqr sharp) 2))
          (list (cons (+ (car at) (* k (+ (car a) (car b)))) (+ (cdr at) (* k (+ (cdr a) (cdr b))))))]
         [else '()]))
     (define inner (if slight? '() (list at)))
     (if left? (values outer inner) (values inner (reverse outer)))]))

(define most-dashes 40000)       ; of all of a path, the gaps too
;; The pieces that are drawn, each a list of points; one point alone is a dash of no length, which has ends all the same.
(define (dashed points lengths offset)
  (define all (list->vector (map real->double-flonum lengths)))
  (define n (vector-length all))
  (define whole (for/sum ([l (in-vector all)]) l))
  (define-values (first-i first-left)
    (let skip ([i 0] [into (let ([r (/ offset whole)]) (* whole (- r (floor r))))])
      (define l (vector-ref all i))
      (if (and (>= into l) (< i (sub1 n))) (skip (add1 i) (- into l)) (values i (max 0.0 (- l into))))))
  (let walk ([at (car points)] [rest (cdr points)] [i first-i] [left first-left] [now (list (car points))] [out '()])
    (define (with now) (if (even? i) (cons (reverse now) out) out))
    (cond
      [(null? rest) (reverse (if (pair? (cdr now)) (with now) out))]
      [else
       (define d (far at (car rest)))
       (cond
         [(<= d left) (walk (car rest) (cdr rest) i (- left d) (cons (car rest) now) out)]
         [else
          (define p (between at (car rest) (/ left d)))
          (define next (modulo (add1 i) n))
          (walk p rest next (vector-ref all next) (list p) (with (if (zero? left) now (cons p now))))])])))

;; ---- evenodd ----------------------------------------------------------------------------------------

;; Parts that do not cross are turned round, so that one inside another goes the other way, and stay curves. A few edges that do cross are cut into flat pieces.
(define most-compared 400)
(define most-looked-at 3000000)
(define (evenodd-steps steps near)
  (define parts (split-parts steps))
  (define flats (for/vector ([p (in-list parts)]) (cdar (flat-parts p near))))
  (define edges (for*/list ([f (in-vector flats)] [e (in-list (edges-of f))]) e))
  (cond
    [(and (null? (if (pair? parts) (cdr parts) '())) (<= (length edges) 3)) steps]
    [(and (<= (length edges) most-compared) (crossings edges)) => (lambda (ys) (banded edges ys))]
    [(or (null? (cdr parts)) (> (* (length parts) (length edges)) most-looked-at)) steps]
    [else
     (define boxes (for/vector ([f (in-vector flats)]) (box-of f)))
     (append*
      (for/list ([p (in-list parts)] [f (in-vector flats)] [i (in-naturals)])
        (define (inside-how-many at)
          (for/sum ([g (in-vector flats)] [b (in-vector boxes)] [j (in-naturals)])
            (if (and (not (= i j)) (<= (first b) (car at) (third b)) (<= (second b) (cdr at) (fourth b)) (inside? g at)) 1 0)))
        ;; three of its points, since one may lie on another part's edge
        (define n (length f))
        (define odd (for/sum ([k (in-list (list 0 (quotient n 3) (quotient (* 2 n) 3)))]) (modulo (inside-how-many (list-ref f k)) 2)))
        (define hole? (>= odd 2))
        (if (eq? (positive? (area f)) (not hole?)) p (reversed p))))]))

(define (split-parts steps)
  (define-values (now out)
    (for/fold ([now '()] [out '()]) ([s (in-list steps)])
      (if (eq? (car s) 'move) (values (list s) (if (null? now) out (cons (reverse now) out))) (values (cons s now) out))))
  (filter (lambda (p) (pair? (cdr p))) (reverse (if (null? now) out (cons (reverse now) out)))))
(define (edges-of points) (for/list ([a (in-list points)] [b (in-list (append (cdr points) (list (car points))))] #:unless (equal? a b)) (cons a b)))
(define (box-of points)
  (for/fold ([l +inf.0] [t +inf.0] [r -inf.0] [b -inf.0] #:result (list l t r b)) ([p (in-list points)])
    (values (min l (car p)) (min t (cdr p)) (max r (car p)) (max b (cdr p)))))
(define (area points) (for/sum ([e (in-list (edges-of points))]) (- (* (caar e) (cddr e)) (* (cadr e) (cdar e)))))
(define (inside? points at)
  (define-values (x y) (values (car at) (cdr at)))
  (for/fold ([in? #f]) ([a (in-list points)] [b (in-list (append (cdr points) (list (car points))))])
    (if (and (not (eq? (> (cdr a) y) (> (cdr b) y))) (< x (+ (car a) (/ (* (- (car b) (car a)) (- y (cdr a))) (- (cdr b) (cdr a)))))) (not in?) in?)))
(define (reversed part)
  (define body (filter (lambda (s) (not (eq? (car s) 'close))) part))
  (define ends (map (lambda (s) (take-right s 2)) body))
  (append (list (cons 'move (last ends)))
          (reverse (for/list ([s (in-list (cdr body))] [from (in-list ends)])
                     (match s [(list 'curve a b c d _ _) (list* 'curve c d a b from)] [_ (cons 'line from)])))
          '((close))))

;; Where edges cross inside both, as the heights of those points, or #f when none do.
(define (crossings edges)
  (define all (list->vector edges))
  (define ys
    (for*/list ([i (in-range (vector-length all))] [j (in-range (add1 i) (vector-length all))]
                [y (in-value (crossing (vector-ref all i) (vector-ref all j)))] #:when y)
      y))
  (and (pair? ys) ys))
(define (crossing e f)
  (match-define (cons (cons ax ay) (cons bx by)) e)
  (match-define (cons (cons cx cy) (cons dx dy)) f)
  (cond
    [(or (fl< (flmax ax bx) (flmin cx dx)) (fl< (flmax cx dx) (flmin ax bx)) (fl< (flmax ay by) (flmin cy dy)) (fl< (flmax cy dy) (flmin ay by))) #f]
    [else
     (define down (fl- (fl* (fl- bx ax) (fl- dy cy)) (fl* (fl- by ay) (fl- dx cx))))
     (cond
       [(fl= down 0.0) #f]
       [else
        (define t (fl/ (fl- (fl* (fl- cx ax) (fl- dy cy)) (fl* (fl- cy ay) (fl- dx cx))) down))
        (define u (fl/ (fl- (fl* (fl- cx ax) (fl- by ay)) (fl* (fl- cy ay) (fl- bx ax))) down))
        (and (fl< 1e-6 t 0.999999) (fl< 1e-6 u 0.999999) (fl+ ay (fl* t (fl- by ay))))])]))
;; Between two heights where nothing ends or crosses, each second gap between edges is inside.
(define (banded edges ys)
  (define heights (remove-duplicates (sort (append ys (append-map (lambda (e) (list (cdar e) (cddr e))) edges)) <)))
  (append*
   (for/list ([top (in-list heights)] [bottom (in-list (cdr heights))])
     (define middle (/ (+ top bottom) 2))
     (define (x-at e y) (+ (caar e) (/ (* (- (cadr e) (caar e)) (- y (cdar e))) (- (cddr e) (cdar e)))))
     (define here (sort (filter (lambda (e) (< (min (cdar e) (cddr e)) middle (max (cdar e) (cddr e)))) edges) < #:key (lambda (e) (x-at e middle))))
     (let pairs ([es here])
       (match es
         [(list* a b more) (append (polygon (list (cons (x-at a top) top) (cons (x-at b top) top) (cons (x-at b bottom) bottom) (cons (x-at a bottom) bottom))) (pairs more))]
         [_ '()])))))
