#lang racket/base
;; The effects of an SVG drawing (rackmac-svg/drawing.rkt's `filtered` and `mixed`), done to pixels, since Rally can blur an element but not a part of a drawing
;; (rackmac #1003). In here pixels are four bytes, red, green, blue and opacity, each color already times its opacity.
(require racket/contract/base racket/fixnum racket/flonum racket/list racket/match racket/unsafe/ops
         (only-in "../rally/rally/draw.rkt" picture-pixels picture-scale picture? pixels->picture) "../rackmac-svg/main.rkt")
(provide
 (contract-out
  ;; k: how many pixels a unit of the drawing has; x, y: where the picture's top left is, in those pixels.
  [effected-picture (-> picture? (listof list?) boolean? real? real? real? picture?)]
  ;; The first, so colored that it is mixed with what is behind when it is laid on it. They have the same size.
  [mixed-picture (-> picture? picture? symbol? picture?)]))

(define-syntax-rule (at b i) (unsafe-bytes-ref b i))
(define-syntax-rule (put! b i v) (unsafe-bytes-set! b i v))
(define-syntax-rule (part a b) (let ([v (unsafe-fx+ (unsafe-fx* a b) 128)]) (unsafe-fxrshift (unsafe-fx+ v (unsafe-fxrshift v 8)) 8)))      ; a times b, of 255
(define (whole v) (fl->fx (flround (flmax 0.0 (flmin 255.0 v)))))
(define-syntax-rule (each-pixel bs (i) body ...) (let ([size (bytes-length bs)]) (let loop ([i 0]) (when (unsafe-fx< i size) body ... (loop (unsafe-fx+ i 4))))))

;; ---- light ------------------------------------------------------------------------------------------

(define to-light (apply bytes (for/list ([i 256]) (let ([v (/ (->fl i) 255.0)]) (whole (* 255.0 (if (<= v 0.04045) (/ v 12.92) (expt (/ (+ v 0.055) 1.055) 2.4))))))))
(define from-light (apply bytes (for/list ([i 256]) (let ([v (/ (->fl i) 255.0)]) (whole (* 255.0 (if (<= v 0.0031308) (* v 12.92) (- (* 1.055 (expt v (/ 2.4))) 0.055))))))))

(define (premultiplied from table)
  (define to (make-bytes (bytes-length from)))
  (each-pixel from (i)
    (define a (at from (unsafe-fx+ i 3)))
    (unless (eq? a 0)
      (let-syntax ([one (syntax-rules () [(_ k) (let ([v (at from (unsafe-fx+ i k))]) (put! to (unsafe-fx+ i k) (part (if table (at table v) v) a)))])]) (one 0) (one 1) (one 2))
      (put! to (unsafe-fx+ i 3) a)))
  to)
(define (plain from table)
  (define to (make-bytes (bytes-length from)))
  (each-pixel from (i)
    (define a (at from (unsafe-fx+ i 3)))
    (unless (eq? a 0)
      (define half (unsafe-fxrshift a 1))
      (let-syntax ([one (syntax-rules () [(_ k) (let ([v (unsafe-fxmin 255 (unsafe-fxquotient (unsafe-fx+ (unsafe-fx* 255 (at from (unsafe-fx+ i k))) half) a))]) (put! to (unsafe-fx+ i k) (if table (at table v) v)))])]) (one 0) (one 1) (one 2))
      (put! to (unsafe-fx+ i 3) a)))
  to)

;; ---- one effect after another -----------------------------------------------------------------------

(define (effected-picture p effects linear? k x y)
  (define-values (w h pixels) (picture-pixels p))
  (define source (premultiplied pixels (and linear? to-light)))
  (define size (bytes-length source))
  (define alpha #f)
  (define (shape) (unless alpha (set! alpha (make-bytes size)) (each-pixel source (i) (put! alpha (unsafe-fx+ i 3) (at source (unsafe-fx+ i 3))))) alpha)
  (define last-use (for*/hash ([(e n) (in-indexed effects)] [i (in-list (second e))]) (values i n)))       ; so that those that are done with are let go
  (define-values (_done out)
    (for/fold ([done (hash)] [out source]) ([(e n) (in-indexed effects)])
      (match-define (list* name inputs kind words) e)
      (define ins (for/list ([i (in-list inputs)]) (case i [(source) source] [(alpha) (shape)] [else (hash-ref done i source)])))
      (define its
        (match (cons kind words)
          [(list 'blur across down) (blurred (first ins) w h (* k across) (* k down))]
          [(list 'offset dx dy) (shifted (first ins) w h (fl->fx (flround (real->double-flonum (* k dx)))) (fl->fx (flround (real->double-flonum (* k dy)))))]
          [(list 'flood color box) (flooded w h color (and linear? to-light) (and box (map (lambda (v from) (- (* k v) from)) box (list x y x y))))]
          [(list 'merge) (if (null? ins) (make-bytes size) (for/fold ([under (first ins)]) ([over (in-list (rest ins))]) (composed 'over over under 0.0 0.0 0.0 0.0)))]
          [(list 'composite mode k1 k2 k3 k4) (composed mode (first ins) (second ins) k1 k2 k3 k4)]
          [(list 'blend 'normal) (composed 'over (first ins) (second ins) 0.0 0.0 0.0 0.0)]
          [(list 'blend mode) (composed 'over (mixed-pixels (first ins) (second ins) mode) (second ins) 0.0 0.0 0.0 0.0)]
          [(list 'matrix numbers) (recolored (first ins) numbers)]
          [(list 'transfer tables) (transferred (first ins) tables)]
          [(list 'grow across down more?) (grown (first ins) w h (* k across) (* k down) more?)]))
      (values (for/hash ([(i v) (in-hash (hash-set done name its))] #:when (or (equal? i name) (> (hash-ref last-use i -1) n))) (values i v)) its)))
  (pixels->picture w h (plain out (and linear? from-light)) #:scale (picture-scale p)))

;; ---- blur -------------------------------------------------------------------------------------------

;; Three times the mean of a window whose ends count in part, which is as good as the true curve at any width.
(define (blurred from w h across down)
  (define (three from lines line-step count step sigma)
    (cond
      [(< sigma 0.05) from]
      [else
       (define-values (reach inner outer) (window (real->double-flonum (min sigma 2000.0))))
       (for/fold ([from from]) ([_ (in-range 3)])
         (define to (make-bytes (bytes-length from)))
         (mean! from to lines line-step count step reach inner outer)
         to)]))
  (define wide (three from h (* 4 w) w 4 across))
  (three wide w 4 h (* 4 w) down))
(define one 65536)
(define (window sigma)
  (define each (fl/ (fl* sigma sigma) 3.0))
  (define l (flfloor (fl/ (fl- (flsqrt (fl+ (fl* 12.0 each) 1.0)) 1.0) 2.0)))
  (define count (fl+ (fl* 2.0 l) 1.0))
  (define ends (fl/ (fl* count (fl- (fl* l (fl+ l 1.0)) (fl* 3.0 each))) (fl* 6.0 (fl- each (fl* (fl+ l 1.0) (fl+ l 1.0))))))
  (define all (fl+ count (fl* 2.0 ends)))
  (values (fl->fx l) (fl->fx (flround (fl/ (->fl one) all))) (fl->fx (flround (fl/ (fl* ends (->fl one)) all)))))
;; Along each line: outside the picture there is nothing.
(define (mean! from to lines line-step count step reach inner outer)
  (define far (fx* step (fx+ reach 1)))
  (define end (fx* step count))
  (for* ([line (in-range lines)] [c (in-range 4)])
    (define start (fx+ (fx* line line-step) c))
    (define-syntax-rule (get o) (if (and (unsafe-fx>= o 0) (unsafe-fx< o end)) (at from (unsafe-fx+ start o)) 0))
    (define first-sum (for/fold ([sum 0]) ([i (in-range 0 (fxmin count (fx+ reach 1)))]) (fx+ sum (at from (fx+ start (fx* i step))))))
    (let loop ([o 0] [sum first-sum])
      (when (unsafe-fx< o end)
        (define next (get (unsafe-fx+ o far)))
        (define before (get (unsafe-fx- o far)))
        (unless (and (eq? sum 0) (eq? next 0) (eq? before 0))
          (put! to (unsafe-fx+ start o) (unsafe-fxmin 255 (unsafe-fxrshift (unsafe-fx+ 32768 (unsafe-fx+ (unsafe-fx* inner sum) (unsafe-fx* outer (unsafe-fx+ next before)))) 16))))
        (loop (unsafe-fx+ o step) (unsafe-fx- (unsafe-fx+ sum next) (get (unsafe-fx- (unsafe-fx+ o step) far))))))))

;; ---- the others -------------------------------------------------------------------------------------

(define (shifted from w h dx dy)
  (define to (make-bytes (bytes-length from)))
  (define count (- w (abs dx)))
  (when (> count 0)
    (for ([y (in-range (max 0 dy) (min h (+ h dy)))])
      (define source (* 4 (+ (* w (- y dy)) (max 0 (- dx)))))
      (bytes-copy! to (* 4 (+ (* w y) (max 0 dx))) from source (+ source (* 4 count)))))
  to)

(define (flooded w h color table box)
  (define a (whole (real->double-flonum (* 255 (fourth color)))))
  (define its (apply bytes (append (for/list ([v (in-list (take color 3))]) (let ([v (whole (real->double-flonum v))]) (part (if table (at table v) v) a))) (list a))))
  (define (inside v most) (max 0 (min most (fl->fx (flround (real->double-flonum (max -1e6 (min 1e6 v))))))))
  (match-define (list l t r b) (if box (map inside box (list w h w h)) (list 0 0 w h)))
  (define to (make-bytes (* 4 w h)))
  (when (and (< l r) (< t b))
    (define row (apply bytes-append (for/list ([_ (in-range (- r l))]) its)))
    (for ([y (in-range t b)]) (bytes-copy! to (* 4 (+ l (* y w))) row)))
  to)

(define (composed mode over under k1 k2 k3 k4)
  (define to (make-bytes (bytes-length over)))
  (define-syntax-rule (channels i (k o u) value) (let ([each (lambda (k) (let ([o (at over (unsafe-fx+ i k))] [u (at under (unsafe-fx+ i k))]) (put! to (unsafe-fx+ i k) value)))]) (each 0) (each 1) (each 2) (each 3)))
  (case mode
    [(arithmetic)
     (define-values (c1 c2 c3 c4) (values (many (/ k1 255.0)) (many k2) (many k3) (many (* 255.0 k4))))
     (each-pixel over (i)
       (define-syntax-rule (value k)
         (let ([o (at over (unsafe-fx+ i k))] [u (at under (unsafe-fx+ i k))])
           (clamped (unsafe-fx+ (unsafe-fx+ (unsafe-fx* c1 (unsafe-fx* o u)) (unsafe-fx* c2 o)) (unsafe-fx+ (unsafe-fx* c3 u) c4)))))
       (define a (value 3))
       (put! to (unsafe-fx+ i 3) a)
       (put! to i (unsafe-fxmin a (value 0)))
       (put! to (unsafe-fx+ i 1) (unsafe-fxmin a (value 1)))
       (put! to (unsafe-fx+ i 2) (unsafe-fxmin a (value 2))))]
    [else
     (each-pixel over (i)
       (define oa (at over (unsafe-fx+ i 3)))
       (define ua (at under (unsafe-fx+ i 3)))
       (case mode
         [(in) (unless (or (eq? oa 0) (eq? ua 0)) (channels i (k o u) (part o ua)))]
         [(out) (unless (or (eq? oa 0) (eq? ua 255)) (channels i (k o u) (part o (unsafe-fx- 255 ua))))]
         [(atop) (unless (eq? ua 0) (channels i (k o u) (unsafe-fxmin 255 (unsafe-fx+ (part o ua) (part u (unsafe-fx- 255 oa))))))]
         [(xor) (channels i (k o u) (unsafe-fxmin 255 (unsafe-fx+ (part o (unsafe-fx- 255 ua)) (part u (unsafe-fx- 255 oa)))))]
         [(lighter) (channels i (k o u) (unsafe-fxmin 255 (unsafe-fx+ o u)))]
         [else (channels i (k o u) (unsafe-fxmin 255 (unsafe-fx+ o (part u (unsafe-fx- 255 oa)))))]))])
  to)

;; In whole numbers, 65536 to one.
(define (many v) (fl->fx (flround (fl* 65536.0 (flmax -1e6 (flmin 1e6 (real->double-flonum v)))))))
(define-syntax-rule (clamped v) (unsafe-fxmax 0 (unsafe-fxmin 255 (unsafe-fxrshift (unsafe-fx+ v 32768) 16))))
(define (recolored from numbers)
  (define m (list->vector (map many numbers)))
  (define nothing-stays? (= 0 (vector-ref m 4) (vector-ref m 9) (vector-ref m 14) (vector-ref m 19)))
  (define p (plain from #f))
  (each-pixel p (i)
    (define a (at p (unsafe-fx+ i 3)))
    (unless (and nothing-stays? (eq? a 0))
      (define-values (r g b) (values (at p i) (at p (unsafe-fx+ i 1)) (at p (unsafe-fx+ i 2))))
      (define-syntax-rule (by k v) (unsafe-fx* (unsafe-vector-ref m k) v))
      (define-syntax-rule (row k)
        (clamped (unsafe-fx+ (unsafe-fx+ (unsafe-fx+ (by k r) (by (unsafe-fx+ k 1) g)) (unsafe-fx+ (by (unsafe-fx+ k 2) b) (by (unsafe-fx+ k 3) a))) (by (unsafe-fx+ k 4) 255))))
      (put! p i (row 0)) (put! p (unsafe-fx+ i 1) (row 5)) (put! p (unsafe-fx+ i 2) (row 10)) (put! p (unsafe-fx+ i 3) (row 15))))
  (premultiplied p #f))

(define (transferred from tables)
  (define p (plain from #f))
  (for ([table (in-list tables)] [k (in-naturals)]) (each-pixel p (i) (put! p (unsafe-fx+ i k) (at table (at p (unsafe-fx+ i k))))))
  (premultiplied p #f))

;; The most or the least in a window round each, one way and then the other. Lines are cut into parts as long as the window, and the most from each part's beginning
;; and to its end are kept, so that it takes as long for every width: a window is the end of one part and the beginning of the next.
(define (grown from w h across down more?)
  (define (along from lines line-step count step reach)
    (define n (min count (fl->fx (flround (real->double-flonum (min 1e6 reach))))))
    (cond
      [(<= n 0) from]
      [else
       (define long (fx+ 1 (fx* 2 n)))
       (define all (fx+ count (fx* 2 n)))      ; with nothing before it and after it
       (define-values (line begun ended to) (values (make-bytes all) (make-bytes all) (make-bytes all) (make-bytes (bytes-length from))))
       (define-syntax-rule (better a b) (if more? (unsafe-fxmax a b) (unsafe-fxmin a b)))
       (for* ([l (in-range lines)] [c (in-range 4)])
         (define start (fx+ (fx* l line-step) c))
         (define some?
           (let loop ([i 0] [o start] [some? #f])
             (cond [(unsafe-fx< i count) (define v (at from o)) (put! line (unsafe-fx+ i n) v) (loop (unsafe-fx+ i 1) (unsafe-fx+ o step) (or some? (not (eq? v 0))))]
                   [else some?])))
         (when some?
           (let loop ([i 0] [left 0] [best 0])
             (when (unsafe-fx< i all)
               (define v (if (eq? left 0) (at line i) (better best (at line i))))
               (put! begun i v)
               (loop (unsafe-fx+ i 1) (if (eq? left 0) (unsafe-fx- long 1) (unsafe-fx- left 1)) v)))
           (let loop ([i (fx- all 1)] [best (at line (fx- all 1))])
             (when (unsafe-fx>= i 0)
               (define v (if (eq? (unsafe-fxremainder (unsafe-fx+ i 1) long) 0) (at line i) (better best (at line i))))
               (put! ended i v)
               (loop (unsafe-fx- i 1) v)))
           (let loop ([i 0] [o start])
             (when (unsafe-fx< i count)
               (put! to o (better (at ended i) (at begun (unsafe-fx+ i (unsafe-fx* 2 n)))))
               (loop (unsafe-fx+ i 1) (unsafe-fx+ o step))))))
       to]))
  (along (along from h (* 4 w) w 4 across) w 4 h (* 4 w) down))

;; ---- mixing -----------------------------------------------------------------------------------------

(define (mixed-picture over under mode)
  (define-values (w h o) (picture-pixels over))
  (define-values (_w _h u) (picture-pixels under))
  (pixels->picture w h (plain (mixed-pixels (premultiplied o #f) (premultiplied u #f) mode) #f) #:scale (picture-scale over)))

;; over, with each color as it is to be laid on under in the plain way.
(define (mixed-pixels over under mode)
  (define to (bytes-copy over))
  (define one-by-one (separate mode))
  (each-pixel over (i)
    (define oa (at over (unsafe-fx+ i 3)))
    (define ua (at under (unsafe-fx+ i 3)))
    (unless (or (eq? oa 0) (eq? ua 0))
      (define-values (a b) (values (->fl oa) (fl/ (->fl ua) 255.0)))
      (define (color bs k of) (flmin 1.0 (fl/ (->fl (at bs (unsafe-fx+ i k))) of)))
      (define (set-it! k s v) (put! to (unsafe-fx+ i k) (whole (fl* a (fl+ (fl* (fl- 1.0 b) s) (fl* b v))))))
      (define-values (sr sg sb) (values (color over 0 a) (color over 1 a) (color over 2 a)))
      (define-values (ur ug ub) (let ([of (->fl ua)]) (values (color under 0 of) (color under 1 of) (color under 2 of))))
      (define-values (r g b*) (if one-by-one (values (one-by-one ur sr) (one-by-one ug sg) (one-by-one ub sb)) (together mode ur ug ub sr sg sb)))
      (set-it! 0 sr r) (set-it! 1 sg g) (set-it! 2 sb b*)))
  to)

;; -> what gives a color's part from the one behind and the one on top, 0 to 1; #f where the parts depend on one another.
(define (separate mode)
  (define (screen b s) (fl- (fl+ b s) (fl* b s)))
  (define (hard b s) (if (fl<= s 0.5) (fl* b (fl* 2.0 s)) (screen b (fl- (fl* 2.0 s) 1.0))))
  (case mode
    [(multiply) (lambda (b s) (fl* b s))]
    [(screen) screen]
    [(overlay) (lambda (b s) (hard s b))]
    [(darken) (lambda (b s) (flmin b s))]
    [(lighten) (lambda (b s) (flmax b s))]
    [(color-dodge) (lambda (b s) (cond [(fl= b 0.0) 0.0] [(fl>= s 1.0) 1.0] [else (flmin 1.0 (fl/ b (fl- 1.0 s)))]))]
    [(color-burn) (lambda (b s) (cond [(fl>= b 1.0) 1.0] [(fl<= s 0.0) 0.0] [else (fl- 1.0 (flmin 1.0 (fl/ (fl- 1.0 b) s)))]))]
    [(hard-light) hard]
    [(soft-light)
     (lambda (b s)
       (if (fl<= s 0.5)
           (fl- b (fl* (fl- 1.0 (fl* 2.0 s)) (fl* b (fl- 1.0 b))))
           (let ([d (if (fl<= b 0.25) (fl* b (fl+ 4.0 (fl* b (fl- (fl* 16.0 b) 12.0)))) (flsqrt b))]) (fl+ b (fl* (fl- (fl* 2.0 s) 1.0) (fl- d b))))))]
    [(difference) (lambda (b s) (flabs (fl- b s)))]
    [(exclusion) (lambda (b s) (fl- (fl+ b s) (fl* 2.0 (fl* b s))))]
    [(hue saturation color luminosity) #f]
    [else (lambda (b s) s)]))
(define (light r g b) (fl+ (fl* 0.3 r) (fl+ (fl* 0.59 g) (fl* 0.11 b))))
(define (spread r g b) (fl- (flmax r (flmax g b)) (flmin r (flmin g b))))
(define (with-light r g b want)
  (define d (fl- want (light r g b)))
  (define-values (R G B) (values (fl+ r d) (fl+ g d) (fl+ b d)))
  (define-values (low high) (values (flmin R (flmin G B)) (flmax R (flmax G B))))
  (define (in v)
    (let* ([v (if (fl< low 0.0) (fl+ want (fl/ (fl* (fl- v want) want) (flmax 1e-9 (fl- want low)))) v)])
      (if (fl> high 1.0) (fl+ want (fl/ (fl* (fl- v want) (fl- 1.0 want)) (flmax 1e-9 (fl- high want)))) v)))
  (values (in R) (in G) (in B)))
(define (with-spread r g b want)
  (define low (flmin r (flmin g b)))
  (define its (spread r g b))
  (define (to v) (if (fl> its 0.0) (fl/ (fl* (fl- v low) want) its) 0.0))
  (values (to r) (to g) (to b)))
(define (together mode ur ug ub sr sg sb)
  (case mode
    [(hue) (let-values ([(r g b) (with-spread sr sg sb (spread ur ug ub))]) (with-light r g b (light ur ug ub)))]
    [(saturation) (let-values ([(r g b) (with-spread ur ug ub (spread sr sg sb))]) (with-light r g b (light ur ug ub)))]
    [(color) (with-light sr sg sb (light ur ug ub))]
    [else (with-light ur ug ub (light sr sg sb))]))
