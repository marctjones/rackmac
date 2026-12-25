#lang racket/base
;; The outlines of OpenDocument's drawings (part 3, chapter 10): lines and polygons, paths as SVG has them, and custom shapes, which say in formulas how they
;; are drawn (19.145 and 19.171). An outline is a list of steps, (move x y), (line x y), (curve x1 y1 x2 y2 x y) and (close), in points from the top left
;; of the shape's box.
(require racket/contract/base racket/list racket/math racket/string "../rackmac-docx/xml.rkt" "package.rkt" "styles.rkt")
(define size/c (>=/c 0))
(define matrix/c (list/c real? real? real? real? real? real?))
(define box/c (list/c real? real? real? real?))
(provide
 (contract-out
  ;; What is drawn one after the other: whether it is filled, and whether a line goes round it.
  [struct piece ([steps list?] [filled? boolean?] [lined? boolean?])]
  ;; Of a draw:enhanced-geometry, with the shape's width and height: its pieces, and where its words go, as (list x y w h).
  [custom-shape (-> x? size/c size/c (values (listof piece?) box/c))]
  [path-steps (-> string? list?)]                                      ; svg:d, in its own units
  [points-steps (-> string? boolean? list?)]                           ; draw:points; whether it is closed
  [ellipse-steps (->* (size/c size/c) (#:from real? #:to real? #:kind symbol?) list?)]     ; that fills a box; the angles go against the clock. kind: full, section, cut or arc
  [rounded-steps (-> size/c size/c size/c list?)]                      ; a box with corners of this radius
  [fitted-steps (-> list? (or/c #f string?) size/c size/c list?)]      ; from an svg:viewBox into a box
  ;; (list a b c d e f): x is a·x + c·y + e, and y is b·x + d·y + f
  [transform-of (-> (or/c #f string?) matrix/c)]                       ; of a draw:transform
  [moved-steps (-> list? matrix/c list?)]
  [moved-point (-> matrix/c real? real? (values real? real?))]))

(struct piece (steps filled? lined?))

(define most-numbers 2000000)      ; of one path or list of points
(define number-pattern #px"[-+]?(?:[0-9]+[.]?[0-9]*|[.][0-9]+)(?:[eE][-+]?[0-9]{1,3})?")
(define (number-of s) (let ([n (string->number s 10 'read 'decimal-as-inexact)]) (if (and (real? n) (rational? n)) (held (exact->inexact n)) 0.0)))
(define (held v) (if (rational? v) (max -1e9 (min 1e9 v)) 0.0))
(define (numbers-in s) (for/list ([n (in-list (regexp-match* number-pattern s))] [_ (in-range most-numbers)]) (number-of n)))

;; ---- steps ------------------------------------------------------------------------------------------

(define (map-steps steps f)
  (for/list ([s (in-list steps)])
    (cons (car s) (let on ([l (cdr s)]) (if (or (null? l) (null? (cdr l))) '() (let-values ([(x y) (f (car l) (cadr l))]) (list* (held x) (held y) (on (cddr l)))))))))

(define (view-of s) (let ([v (if s (numbers-in s) '())]) (if (= (length v) 4) v '(0.0 0.0 0.0 0.0))))
(define (fitted-steps steps view w h)
  (define-values (x0 y0 vw vh) (apply values (view-of view)))
  (define-values (sx sy) (values (if (positive? vw) (/ w vw) 1.0) (if (positive? vh) (/ h vh) 1.0)))
  (map-steps steps (lambda (x y) (values (* sx (- x x0)) (* sy (- y y0))))))

;; Along an ellipse with this middle and these radii, from an angle on by so many degrees, with the clock. It starts where the pen is.
(define (arc cx cy rx ry from sweep)
  (define pieces (max 1 (min 16 (inexact->exact (ceiling (/ (abs sweep) 90))))))
  (define step (degrees->radians (/ sweep pieces)))
  (define k (* 4/3 (tan (/ step 4))))
  (for/list ([i (in-range pieces)])
    (define a (+ (degrees->radians from) (* i step)))
    (define b (+ a step))
    (define-values (ca sa cb sb) (values (cos a) (sin a) (cos b) (sin b)))
    (list 'curve (+ cx (* rx (- ca (* k sa)))) (+ cy (* ry (+ sa (* k ca)))) (+ cx (* rx (+ cb (* k sb)))) (+ cy (* ry (- sb (* k cb))))
          (+ cx (* rx cb)) (+ cy (* ry sb)))))
(define (on-ellipse cx cy rx ry angle) (let ([a (degrees->radians angle)]) (values (+ cx (* rx (cos a))) (+ cy (* ry (sin a))))))

(define (ellipse-steps w h #:from [from 0] #:to [to 360] #:kind [kind 'full])
  (define-values (rx ry) (values (/ w 2.0) (/ h 2.0)))
  (define sweep (if (eq? kind 'full) 360.0 (let ([s (- to from)]) (- s (* 360.0 (floor (/ s 360.0)))))))
  (define-values (x y) (on-ellipse rx ry rx ry (- from)))
  (append (list (list 'move x y)) (arc rx ry rx ry (- from) (- sweep))
          (case kind [(arc) '()] [(section) (list (list 'line rx ry) '(close))] [else '((close))])))
(define (rounded-steps w h radius)
  (define r (min radius (/ w 2.0) (/ h 2.0)))
  (if (positive? r)
      (append (list (list 'move r 0.0) (list 'line (- w r) 0.0)) (arc (- w r) r r r -90 90)
              (list (list 'line w (- h r))) (arc (- w r) (- h r) r r 0 90)
              (list (list 'line r h)) (arc r (- h r) r r 90 90)
              (list (list 'line 0.0 r)) (arc r r r r 180 90) '((close)))
      (list '(move 0.0 0.0) (list 'line w 0.0) (list 'line w h) (list 'line 0.0 h) '(close))))
(define (points-steps s closed?)
  (define steps (let on ([l (numbers-in s)] [kind 'move]) (if (or (null? l) (null? (cdr l))) '() (cons (list kind (car l) (cadr l)) (on (cddr l) 'line)))))
  (if (and closed? (pair? steps)) (append steps '((close))) steps))

;; ---- paths ------------------------------------------------------------------------------------------

(define (toward a b) (+ a (* 2/3 (- b a))))       ; a quadratic curve as a cubic one
(define (path-steps d)
  ;; out: the steps, the last first. x, y: the pen. x0, y0: where the part began. cx, cy: the last control point, and of which kind of curve
  (define tokens (regexp-match* (pregexp (string-append "[MmLlHhVvCcSsQqTtAaZz]|" (object-name number-pattern))) d))
  (define (needs c) (case (char-upcase c) [(#\M #\L #\T) 2] [(#\H #\V) 1] [(#\C) 6] [(#\S #\Q) 4] [(#\A) 7] [else 0]))
  (define (letter? t) (char-alphabetic? (string-ref t 0)))
  (let on ([ts tokens] [c #f] [out '()] [x 0.0] [y 0.0] [x0 0.0] [y0 0.0] [cx 0.0] [cy 0.0] [curved #f] [left most-numbers])
    (cond
      [(or (null? ts) (zero? left)) (reverse out)]
      [(and (letter? (car ts)) (memv (string-ref (car ts) 0) '(#\Z #\z))) (on (cdr ts) #f (if (null? out) out (cons '(close) out)) x0 y0 x0 y0 x0 y0 #f (sub1 left))]
      [(letter? (car ts)) (on (cdr ts) (string-ref (car ts) 0) out x y x0 y0 cx cy curved (sub1 left))]
      [(not c) (on (cdr ts) c out x y x0 y0 cx cy curved (sub1 left))]
      [else
       (define n (needs c))
       (define-values (own more) (let take ([ts ts] [n n] [own '()]) (if (or (zero? n) (null? ts) (letter? (car ts))) (values (reverse own) ts) (take (cdr ts) (sub1 n) (cons (number-of (car ts)) own)))))
       (define relative? (char-lower-case? c))
       (define (px v) (held (if relative? (+ x v) v)))
       (define (py v) (held (if relative? (+ y v) v)))
       (define (go step nx ny [ncx nx] [ncy ny] [kind #f] [c c]) (on more c (cons step out) nx ny x0 y0 ncx ncy kind (sub1 left)))
       (define (curve-to x1 y1 x2 y2 nx ny) (go (list 'curve x1 y1 x2 y2 nx ny) nx ny x2 y2 'cubic))
       (define (bent-to qx qy nx ny) (go (list 'curve (toward x qx) (toward y qy) (toward nx qx) (toward ny qy) nx ny) nx ny qx qy 'quadratic))
       (cond
         [(< (length own) n) (on more #f out x y x0 y0 cx cy curved (sub1 left))]
         [(and (null? out) (not (memv c '(#\M #\m)))) (on more c out x y x0 y0 cx cy curved (sub1 left))]      ; nothing before a place to begin
         [else
          (define (arg i) (list-ref own i))
          (case (char-upcase c)
            [(#\M) (define-values (nx ny) (values (px (arg 0)) (py (arg 1))))
                   (on more (if relative? #\l #\L) (cons (list 'move nx ny) out) nx ny nx ny nx ny #f (sub1 left))]
            [(#\L) (let ([nx (px (arg 0))] [ny (py (arg 1))]) (go (list 'line nx ny) nx ny))]
            [(#\H) (let ([nx (px (arg 0))]) (go (list 'line nx y) nx y))]
            [(#\V) (let ([ny (py (arg 0))]) (go (list 'line x ny) x ny))]
            [(#\C) (curve-to (px (arg 0)) (py (arg 1)) (px (arg 2)) (py (arg 3)) (px (arg 4)) (py (arg 5)))]
            [(#\S) (define smooth? (eq? curved 'cubic))
                   (curve-to (if smooth? (- (* 2 x) cx) x) (if smooth? (- (* 2 y) cy) y) (px (arg 0)) (py (arg 1)) (px (arg 2)) (py (arg 3)))]
            [(#\Q) (bent-to (px (arg 0)) (py (arg 1)) (px (arg 2)) (py (arg 3)))]
            [(#\T) (define smooth? (eq? curved 'quadratic))
                   (bent-to (if smooth? (- (* 2 x) cx) x) (if smooth? (- (* 2 y) cy) y) (px (arg 0)) (py (arg 1)))]
            ;; no office program writes an arc here: it is shown as a line
            [else (let ([nx (px (arg 5))] [ny (py (arg 6))]) (go (list 'line nx ny) nx ny))])])])))

;; ---- transforms -------------------------------------------------------------------------------------

(define same '(1.0 0.0 0.0 1.0 0.0 0.0))
(define (moved-point m x y)
  (define-values (a b c d e f) (apply values m))
  (values (held (+ (* a x) (* c y) e)) (held (+ (* b x) (* d y) f))))
(define (moved-steps steps m) (map-steps steps (lambda (x y) (moved-point m x y))))
(define (after m n)        ; what m does, and then n
  (define-values (a b c d e f) (apply values n))
  (define-values (a* b* c* d* e* f*) (apply values m))
  (map held (list (+ (* a a*) (* c b*)) (+ (* b a*) (* d b*)) (+ (* a c*) (* c d*)) (+ (* b c*) (* d d*)) (+ (* a e*) (* c f*) e) (+ (* b e*) (* d f*) f))))
;; They are done in the order in which they stand. Office programs write angles that go against the clock, whatever the standard says.
(define (transform-of s)
  (for/fold ([m same]) ([t (in-list (if s (regexp-match* #px"(matrix|translate|rotate|scale|skewX|skewY)\\s*\\(([^()]*)\\)" s #:match-select cdr) '()))] [_ (in-range 100)])
    (define words (string-split (string-replace (cadr t) "," " ")))
    (define (plain i usual) (if (< i (length words)) (let ([n (regexp-match (pregexp (string-append "^" (object-name number-pattern) "$")) (list-ref words i))]) (if n (number-of (car n)) usual)) usual))
    (define (long i) (or (and (< i (length words)) (points (list-ref words i))) 0.0))
    (define a (plain 0 0.0))
    (after m
           (case (car t)
             [("translate") (list 1.0 0.0 0.0 1.0 (long 0) (long 1))]
             [("rotate") (list (cos a) (- (sin a)) (sin a) (cos a) 0.0 0.0)]
             [("scale") (let ([x (plain 0 1.0)]) (list x 0.0 0.0 (plain 1 x) 0.0 0.0))]
             [("skewX") (list 1.0 0.0 (held (tan (- a))) 1.0 0.0 0.0)]
             [("skewY") (list 1.0 (held (tan (- a))) 0.0 1.0 0.0 0.0)]
             [else (list (plain 0 1.0) (plain 1 0.0) (plain 2 0.0) (plain 3 1.0) (long 4) (long 5))]))))

;; ---- formulas ---------------------------------------------------------------------------------------

(define most-formulas 5000)
(define deepest 200)
(define hundredths 35.27777777777778)      ; of a millimetre in a point

;; What gives the value of a word of a shape: a number, ?name for a formula, $0 for a modifier, or a name that the standard knows.
(define (values-of g w h x0 y0 vw vh)
  (define modifiers (list->vector (numbers-in (x-attr g 'draw:modifiers ""))))
  (define formulas
    (for/hash ([e (in-list (filter (lambda (e) (eq? (x-name e) 'draw:equation)) (x-elements g)))] [_ (in-range most-formulas)]) (values (x-attr e 'draw:name "") (x-attr e 'draw:formula ""))))
  (define known (make-hash))
  (define (value word depth)
    (define c (if (string=? word "") #\space (string-ref word 0)))
    (cond
      [(char=? c #\?)
       (define name (substring word 1))
       (hash-ref known name
                 (lambda ()
                   (hash-set! known name 0.0)      ; for one that asks for itself
                   (define v (if (< depth deepest) (worked-out (hash-ref formulas name "0") (lambda (word) (value word (add1 depth)))) 0.0))
                   (hash-set! known name v)
                   v))]
      [(char=? c #\$) (define i (string->number (substring word 1))) (if (and (exact-nonnegative-integer? i) (< i (vector-length modifiers))) (vector-ref modifiers i) 0.0)]
      [(or (char<=? #\0 c #\9) (memv c '(#\+ #\- #\.))) (number-of word)]
      [else
       (case word
         [("left") x0] [("top") y0] [("right") (+ x0 vw)] [("bottom") (+ y0 vh)] [("width") vw] [("height") vh]
         [("logwidth") (* w hundredths)] [("logheight") (* h hundredths)] [("pi") pi] [("hasfill" "hasstroke") 1.0]
         [else 0.0])]))
  (lambda (word) (value word 0)))

;; The words and signs of a formula. A file can have very many, so this is no regular expression.
(define (formula-tokens s)
  (define n (string-length s))
  (define (at i) (if (< i n) (string-ref s i) #\nul))
  (define (digit? c) (char<=? #\0 c #\9))
  (define (letter? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char=? c #\_)))
  (define (past i in?) (if (and (< i n) (in? (string-ref s i))) (past (add1 i) in?) i))
  (define (number-end i)
    (define end (past i (lambda (c) (or (digit? c) (char=? c #\.)))))
    (define power (and (memv (at end) '(#\e #\E)) (if (memv (at (add1 end)) '(#\+ #\-)) (+ end 2) (add1 end))))
    (if (and power (digit? (at power))) (past power digit?) end))
  (let on ([i 0] [out '()])
    (cond
      [(>= i n) (reverse out)]
      [else
       (define c (string-ref s i))
       (define end
         (cond [(or (digit? c) (char=? c #\.)) (number-end i)]
               [(or (letter? c) (memv c '(#\? #\$))) (past (add1 i) (lambda (c) (or (digit? c) (letter? c))))]
               [(memv c '(#\+ #\- #\* #\/ #\( #\) #\,)) (add1 i)]
               [else #f]))
       (if end (on end (cons (substring s i end) out)) (on (add1 i) out))])))
(define (worked-out formula value)
  (define ts (formula-tokens (if (> (string-length formula) 2000) "0" formula)))
  (define (next?) (and (pair? ts) (car ts)))
  (define (take!) (let ([t (car ts)]) (set! ts (cdr ts)) t))
  (define (take-if! s) (and (equal? (next?) s) (take!)))
  (define (over a b) (if (zero? b) 0.0 (/ a b)))
  (define (sum) (let on ([v (product)]) (cond [(take-if! "+") (on (+ v (product)))] [(take-if! "-") (on (- v (product)))] [else v])))
  (define (product) (let on ([v (single)]) (cond [(take-if! "*") (on (held (* v (single))))] [(take-if! "/") (on (held (over v (single))))] [else v])))
  (define (single)
    (cond
      [(not (next?)) 0.0]
      [(take-if! "-") (- (single))]
      [(take-if! "+") (single)]
      [(take-if! "(") (let ([v (sum)]) (take-if! ")") v)]
      [(member (next?) '("*" "/" "," ")")) (take!) 0.0]
      [else
       (define word (take!))
       (cond
         [(take-if! "(")
          (define args (let on ([args (list (sum))]) (cond [(take-if! ",") (on (cons (sum) args))] [else (take-if! ")") (reverse args)])))
          (define (arg i) (if (< i (length args)) (list-ref args i) 0.0))
          (define-values (a b) (values (arg 0) (arg 1)))
          (case word
            [("abs") (abs a)] [("sqrt") (sqrt (max 0.0 a))] [("sin") (sin a)] [("cos") (cos a)] [("tan") (tan a)] [("atan") (atan a)]
            [("atan2") (if (and (zero? a) (zero? b)) 0.0 (atan a b))] [("min") (min a b)] [("max") (max a b)] [("if") (if (positive? a) b (arg 2))]
            [else 0.0])]
         [else (value word)])]))
  (held (exact->inexact (sum))))

;; ---- custom shapes ----------------------------------------------------------------------------------

(define path-tokens (pregexp (string-append "[A-Z]|[?$][0-9A-Za-z_]+|[a-z]+|" (object-name number-pattern))))
(define (custom-shape g w h)
  (define-values (x0 y0 vw* vh*) (apply values (view-of (x-attr g 'svg:viewBox))))
  ;; without a size of its own it is drawn in the shape's
  (define-values (vw vh) (values (if (positive? vw*) vw* (* w hundredths)) (if (positive? vh*) vh* (* h hundredths))))
  (define value (values-of g w h x0 y0 vw vh))
  (define (mirrored? name) (equal? (x-attr g name) "true"))
  (define-values (flip-h? flip-v?) (values (mirrored? 'draw:mirror-horizontal) (mirrored? 'draw:mirror-vertical)))
  (define ((into vw vh) x y)
    (define-values (px py) (values (if (positive? vw) (* w (/ (- x x0) vw)) 0.0) (if (positive? vh) (* h (/ (- y y0) vh)) 0.0)))
    (values (if flip-h? (- w px) px) (if flip-v? (- h py) py)))
  (define path (or (x-attr g 'drawooo:enhanced-path) (x-attr g 'draw:enhanced-path)))
  (define sizes (let ([s (or (x-attr g 'drawooo:sub-view-size) (x-attr g 'draw:sub-view-size))]) (if s (numbers-in s) '())))
  (define made
    (let on ([parts (if path (enhanced-parts path value) '())] [sizes sizes])
      (cond
        [(null? parts) '()]
        [else
         (define own? (and (pair? sizes) (pair? (cdr sizes)) (positive? (car sizes)) (positive? (cadr sizes))))
         (define p (car parts))
         (cons (piece (map-steps (piece-steps p) (if own? (into (car sizes) (cadr sizes)) (into vw vh))) (piece-filled? p) (piece-lined? p))
               (on (cdr parts) (if (and (pair? sizes) (pair? (cdr sizes))) (cddr sizes) '())))])))
  (define area (map value (regexp-match* #px"[?$][0-9A-Za-z_]+|[a-z]+|[-+]?[0-9.]+" (x-attr g 'draw:text-areas ""))))
  (define words
    (or (and (>= (length area) 4)
             (let-values ([(x1 y1) ((into vw vh) (first area) (second area))] [(x2 y2) ((into vw vh) (third area) (fourth area))])
               (define-values (l r t b) (values (max 0.0 (min x1 x2)) (min w (max x1 x2)) (max 0.0 (min y1 y2)) (min h (max y1 y2))))
               (and (< l r) (< t b) (list l t (- r l) (- b t)))))
        (list 0.0 0.0 w h)))
  (values (joined made) words))

;; Pieces next to each other that are drawn alike, as one.
(define (joined pieces)
  (define (like p) (list (piece-filled? p) (piece-lined? p)))
  (for/list ([l (in-list (group-by-run pieces like))]) (piece (append-map piece-steps l) (piece-filled? (car l)) (piece-lined? (car l)))))
(define (group-by-run l key)
  (cond [(null? l) '()]
        [else (define k (key (car l)))
              (define-values (these more) (splitf-at l (lambda (e) (equal? (key e) k))))
              (cons these (group-by-run more key))]))

;; The pieces of a draw:enhanced-path, in the shape's own units.
(define (enhanced-parts path value)
  (define done '())
  (define out '())                      ; steps of this piece, the last first
  (define-values (filled? lined?) (values #t #t))
  (define-values (x y x0 y0) (values 0.0 0.0 0.0 0.0))
  (define open? #f)
  (define (add! s) (set! out (cons s out)))
  (define (to! nx ny) (set! x nx) (set! y ny))
  (define (move! nx ny) (add! (list 'move nx ny)) (to! nx ny) (set! x0 nx) (set! y0 ny) (set! open? #t))
  (define (begin!) (unless open? (move! x y)))
  (define (line! nx ny) (begin!) (add! (list 'line nx ny)) (to! nx ny))
  (define (curves! l) (begin!) (for ([c (in-list l)]) (add! c)) (when (pair? l) (let ([end (cdr (last l))]) (to! (fifth end) (sixth end)))))
  (define (end-piece!)
    (when (pair? out) (set! done (cons (piece (reverse out) filled? lined?) done)))
    (set! out '()) (set! filled? #t) (set! lined? #t) (set! open? #f))
  (define k 0.5522847498)
  ;; a quarter of an ellipse that leaves along x, or along y
  (define (quarter! along-x? nx ny)
    (curves! (list (if along-x?
                       (list 'curve (+ x (* k (- nx x))) y nx (- ny (* k (- ny y))) nx ny)
                       (list 'curve x (+ y (* k (- ny y))) (- nx (* k (- nx x))) ny nx ny)))))
  ;; along the ellipse in the box of two points, from the ray through a third to the one through a fourth
  (define (box-arc! args clockwise? move?)
    (define-values (x1 y1 x2 y2 x3 y3 x4 y4) (apply values args))
    (define-values (cx cy rx ry) (values (/ (+ x1 x2) 2) (/ (+ y1 y2) 2) (abs (/ (- x2 x1) 2)) (abs (/ (- y2 y1) 2))))
    (define (angle x y) (let ([dx (if (zero? rx) 0.0 (/ (- x cx) rx))] [dy (if (zero? ry) 0.0 (/ (- y cy) ry))]) (if (and (zero? dx) (zero? dy)) 0.0 (radians->degrees (atan dy dx)))))
    (define-values (from to) (values (angle x3 y3) (angle x4 y4)))
    (define turn (let ([s (if clockwise? (- to from) (- from to))]) (- s (* 360.0 (floor (/ s 360.0))))))
    (define sweep (if (< turn 1e-6) 360.0 turn))
    (define-values (sx sy) (on-ellipse cx cy rx ry from))
    (if move? (move! sx sy) (line! sx sy))
    (curves! (arc cx cy rx ry from (if clockwise? sweep (- sweep)))))
  (define (ellipse! args move?)
    (define-values (cx cy rx ry from to) (apply values args))
    (define sweep (let ([s (- to from)]) (if (>= (abs s) 360) 360.0 (- s (* 360.0 (floor (/ s 360.0)))))))
    (define-values (sx sy) (on-ellipse cx cy rx ry from))
    (if move? (move! sx sy) (line! sx sy))
    (curves! (arc cx cy rx ry from sweep)))
  (define (needs c) (case c [("M" "L" "X" "Y") 2] [("C") 6] [("Q" "G") 4] [("T" "U") 6] [("A" "B" "W" "V") 8] [else 0]))
  (define (letter? t) (char<=? #\A (string-ref t 0) #\Z))
  (let on ([ts (regexp-match* path-tokens path)] [c #f] [n 0] [left most-numbers])
    (cond
      [(or (null? ts) (zero? left)) (void)]
      [(letter? (car ts))
       (case (car ts)
         [("Z") (when open? (add! '(close)) (to! x0 y0) (set! open? #f))]
         [("N") (end-piece!)]
         [("F") (set! filled? #f)]
         [("S") (set! lined? #f)]
         [else (void)])
       (on (cdr ts) (and (positive? (needs (car ts))) (car ts)) 0 (sub1 left))]
      [(not c) (on (cdr ts) c n (sub1 left))]
      [else
       (define-values (own more) (let take ([ts ts] [n (needs c)] [own '()]) (if (or (zero? n) (null? ts) (letter? (car ts))) (values (reverse own) ts) (take (cdr ts) (sub1 n) (cons (value (car ts)) own)))))
       (cond
         [(< (length own) (needs c)) (on more #f 0 (sub1 left))]
         [else
          (case c
            [("M") (if (zero? n) (apply move! own) (apply line! own))]
            [("L") (apply line! own)]
            [("C") (curves! (list (cons 'curve own)))]
            [("Q") (define-values (qx qy nx ny) (apply values own))
                   (curves! (list (list 'curve (toward x qx) (toward y qy) (toward nx qx) (toward ny qy) nx ny)))]
            [("X" "Y") (quarter! (eq? (string=? c "X") (even? n)) (first own) (second own))]
            [("T" "U") (ellipse! own (string=? c "U"))]
            [("A" "B") (box-arc! own #f (string=? c "B"))]
            [("W" "V") (box-arc! own #t (string=? c "V"))]
            [("G")
             (define-values (rx ry from sweep) (apply values own))
             (define-values (ox oy) (on-ellipse 0.0 0.0 rx ry from))
             (curves! (arc (- x ox) (- y oy) rx ry from (max -360.0 (min 360.0 sweep))))])
          (on more c (add1 n) (sub1 left))])]))
  (end-piece!)
  (reverse done))
