#lang racket/base
;; Draws an SVG file (rackmac-svg/, docs/SVG.md) with Rally's drawing calls, at any size and sharp at each. What Rally has no call for is made of pixels
;; for the size at hand (svg-pixels.rkt).
(require racket/contract/base racket/list racket/match racket/math
         (only-in "../rally/rally/draw.rkt" call-with-clip call-with-opacity call-with-translation draw-image-scaled! draw-text-layout! fill-path! font gfx-backing-scale
                  gfx-set-smoothing! gfx? lay-out-text layout-line-baseline linear-gradient path picture-size radial-gradient rect-x render-picture styled-run text-layout-caret
                  text-layout-height text-layout-lines text-layout-text)
         (except-in "../rackmac-svg/main.rkt" shift) (only-in "../rackmac-svg/main.rkt" [shift moving]) "slide-text.rkt" "svg-effects.rkt" "svg-pixels.rkt")
(provide
 (contract-out
  [svg-picture? (-> any/c boolean?)]
  ;; It takes its time. read-levels: a picture file's bytes as a picture and its halvings, or an exn:fail. exn:fail:user says why it cannot be shown.
  [read-svg-picture (-> bytes? (-> bytes? vector?) svg-picture?)]
  [svg-picture-drawing (-> svg-picture? drawing?)]
  ;; So much in it that a window should not draw it again and again.
  [svg-picture-whole? (-> svg-picture? boolean?)]          ; whether all pictures in it could be read
  [svg-picture-heavy? (-> svg-picture? boolean?)]
  ;; With its top left at x, y, and so wide, in the shape that it has.
  [paint-svg! (-> gfx? svg-picture? real? real? (>/c 0) void?)]))

;; pictures: the bytes of each that is in it -> its levels, or #f. made: (vector width scale items), of the size it was drawn at last.
(struct svg-picture (drawing pictures [made #:mutable]) #:authentic)
(define heavy 60000)
(define-values (for-all for-any) (values 20000 300))        ; what one that is worked out as pixels counts for, where it is as large as the drawing, and at the least
(define (svg-picture-heavy? p)
  (define d (svg-picture-drawing p))
  (define all (max 1e-9 (* (drawing-width d) (drawing-height d))))
  (define (part-of ops) (match (ops-box ops) [#f 1] [(list l t r b) (min 1 (/ (max 0 (* (- (min r (drawing-width d)) (max l 0)) (- (min b (drawing-height d)) (max t 0)))) all))]))
  (define pixels
    (let count ([ops (drawing-ops d)])
      (for/sum ([o (in-list ops)])
        (match o
          [(group (? (lambda (v) (< v 1))) #f #f _ ops) (+ (count ops) (* 1/100 for-all) (* 1/10 for-all (part-of ops)))]
          [(group _ _ cover _ ops) (+ (count ops) (if cover (+ (count cover) for-any (* for-all (part-of cover))) 0))]
          [(fill (? radial?) _) (+ for-any (* for-all (part-of (list o))))]
          [(mixed _ ops) (+ (count ops) for-any (* 2 for-all (part-of ops)))]
          [(filtered effects _ _ ops _) (+ (count ops) for-any (* 1/2 for-all (length effects) (part-of (list o))))]
          [_ 0]))))
  (> (+ (drawing-steps d) pixels) heavy))

(define (read-svg-picture bytes read-levels)
  (define d (read-drawing bytes))
  (define pictures (make-hasheq))
  (let look ([ops (drawing-ops d)])
    (for ([o (in-list ops)])
      (match o
        [(photo _ _ _ bytes _)
         (hash-set! pictures bytes (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a picture in a drawing: ~a" (exn-message e)) #f)]) (read-levels bytes)))]
        [(group _ _ cover _ ops) (when cover (look cover)) (look ops)]
        [(or (mixed _ ops) (filtered _ _ _ ops _)) (look ops)]
        [_ (void)])))
  (svg-picture d pictures #f))

(define (svg-picture-whole? p) (for/and ([levels (in-hash-values (svg-picture-pictures p))]) (and levels #t)))

(define (paint-svg! g p x y wide)
  (define d (svg-picture-drawing p))
  (define scale (gfx-backing-scale g))
  (define k (real->double-flonum (/ wide (drawing-width d))))
  (define high (* k (drawing-height d)))
  (define made (svg-picture-made p))
  (define items
    (cond
      [(and made (= (vector-ref made 0) wide) (= (vector-ref made 1) scale)) (vector-ref made 2)]
      [else
       (define new (made-items (drawing-ops d) (sizes k (exact-ceiling wide) (exact-ceiling high) scale (box most-pixels) (svg-picture-pictures p) 0)))
       (set-svg-picture-made! p (vector wide scale new))
       new]))
  (call-with-clip g x y wide high
    (lambda () (call-with-translation g x y (lambda () (gfx-set-smoothing! g 'smoothed) (draw-all g items))))))

;; ---- what is drawn at one size ----------------------------------------------------------------------

;; Items are procedures that take a surface, on which 0, 0 is the drawing's top left. k: how large a unit of the drawing is. wide, high: of all of it, in whole
;; units of the surface. scale: how many pixels each of those has. left: a box, how many pixels may still be made.
;; layers: how many layers this is in.
(struct sizes (k wide high scale left pictures layers))
(define most-layers 20)            ; one in another; each takes room for its pixels
(define fewest 40000)              ; of one, so that there is something of it when there have been very many
(define most-pixels 24000000)
(define most-over 40000000)        ; when so many more have been made, because each gets some, effects are left out
(define most-of-one 6000000)
(define (draw-all g items) (for ([i (in-list items)]) (i g)))
;; What is mixed with the colors behind it has those of the ones before it in the list, and is then laid over them like any other.
(define (made-items ops s)
  (reverse (for/fold ([out '()]) ([o (in-list ops)])
             (define its (guarded (lambda () (match o [(mixed mode ops) (mixed-item mode ops (reverse out) s)] [_ (item-of o s)]))))
             (if its (cons its out) out))))
(define (mixed-item mode ops behind s)
  (define items (made-items ops s))
  (define its (region (box-under ops s) s))
  (cond [(or (null? items) (not its)) #f]
        [(null? behind) (lambda (g) (draw-all g items))]
        [else (pixels-item its s (lambda (draw) (mixed-picture (draw items) (draw behind) mode)))]))
;; What cannot be drawn is left out, and the rest stays.
(define (guarded make) (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a part of a drawing was not drawn: ~a" (exn-message e)) #f)]) (make)))

(define (item-of o s)
  (define k (sizes-k s))
  (match o
    [(fill paint steps) (fill-item paint (moved-steps (scaling k k) steps) s)]
    [(words m x y anchor fit pieces) (words-item (matrix-times (scaling k k) m) x y anchor fit pieces s)]
    [(photo m box fit bytes crisp?) (photo-item (matrix-times (scaling k k) m) box fit (hash-ref (sizes-pictures s) bytes #f) crisp? s)]
    [(filtered effects box linear? ops usual)
     ;; what is outside the drawing counts too, as far as the effects bring it in
     (define far (for/sum ([e (in-list effects)]) (match e [(list _ _ (or 'blur 'offset) x y) (* 3 k (max (abs x) (abs y)))] [_ 0])))
     (define its (region (map (lambda (v) (* k v)) box) s (min far (* 2 (max (sizes-wide s) (sizes-high s))))))
     (define plenty? (< (unbox (sizes-left s)) (- most-over)))
     (define items (if plenty? '() (made-items ops s)))
     (define (its-picture draw p-scale) (effected-picture (draw items) effects linear? (* k p-scale) (* p-scale (first its)) (* p-scale (second its))))
     (cond [(not its) #f]
           [plenty? (let ([plain (made-items usual s)]) (lambda (g) (draw-all g plain)))]
           [else ;; what is only seen blurred needs no more pixels than the blur leaves
                 (define least (* k (least-blur effects)))
                 (define fine (fineness its (if (> (* least (sizes-scale s)) enough) (struct-copy sizes s [scale (/ enough least)]) s) (length effects)))
                 (define made (guarded (lambda () (pixels-item its s (lambda (draw) (its-picture draw fine)) fine))))
                 (or made (let ([plain (made-items usual s)]) (lambda (g) (draw-all g plain))))])]
    [(group opacity clip cover by-light? ops)
     (define layer? (and (not cover) (not clip)))
     (define items (made-items ops (if layer? (struct-copy sizes s [layers (add1 (sizes-layers s))]) s)))
     (cond
       [(null? items) #f]
       [cover
        (define b (region (box-under (list o) s) s))
        (and b (pixels-item b s (lambda (draw) (covered-picture (draw items) (draw (made-items cover s)) by-light?))))]
       [clip (match-define (list l t r b) (map (lambda (v) (* k v)) clip))
             (lambda (g) (call-with-clip g l t (- r l) (- b t) (lambda () (draw-all g items))))]
       [(>= (sizes-layers s) most-layers) (lambda (g) (draw-all g items))]
       ;; a layer of its own, no larger than it need be
       [(region (box-under ops s) s)
        => (lambda (b) (match-let ([(list x y w h) b]) (lambda (g) (call-with-opacity g opacity x y w h (lambda () (draw-all g items))))))]
       [else #f])]))

(define enough 4)        ; pixels of a blur's sigma
;; The least that anything of the picture itself is blurred on its way to what shows, in the drawing's units.
(define (least-blur effects)
  (define done
    (for/fold ([done (hash 'source 0 'alpha 0)]) ([e (in-list effects)])
      (match-define (list* name inputs kind words) e)
      (define before (for/fold ([least +inf.0]) ([i (in-list inputs)]) (min least (hash-ref done i 0))))
      (hash-set done name (case kind [(blur) (+ before (min (first words) (second words)))] [(flood) (if (second words) 0 +inf.0)] [else before]))))
  (define least (hash-ref done (first (last effects))))
  (if (= least +inf.0) 0 least))

;; The box round these as they are drawn, or #f where that is not known without drawing them.
(define (box-under ops s) (let ([b (ops-box ops)]) (and b (map (lambda (v) (* (sizes-k s) v)) b))))
;; A box as whole units inside the drawing, x y w h, or #f when nothing of it is. box: #f for all of the drawing. more: how far outside the drawing it may go.
(define (region box s [more 0])
  (define far (exact-ceiling more))
  (match-define (list l t r b) (or box (list 0 0 (sizes-wide s) (sizes-high s))))
  (define-values (x y) (values (max (- far) (exact-floor (sub1 l))) (max (- far) (exact-floor (sub1 t)))))
  (define-values (w h) (values (- (min (+ far (sizes-wide s)) (exact-ceiling (add1 r))) x) (- (min (+ far (sizes-high s)) (exact-ceiling (add1 b))) y)))
  (and (> w 0) (> h 0) (list x y w h)))
;; How many pixels a unit of the region gets: as many as the surface has, unless that makes too many. times: how often each is worked on.
(define (fineness region s [times 1])
  (match-define (list _ _ w h) region)
  (define left (sizes-left s))
  (define want (* w h (sqr (sizes-scale s))))
  (define may (max fewest (min most-of-one (/ (unbox left) 2 times))))
  (set-box! left (- (unbox left) (* times (min want may))))
  (if (<= want may) (sizes-scale s) (sqrt (/ may (* w h 1.0)))))

;; make: is given what draws items on a picture of the region, and gives the picture to show there.
(define (pixels-item region s make [fine (fineness region s)])
  (match-define (list x y w h) region)
  (picture-item
   (make (lambda (items) (render-picture w h #:scale fine (lambda (g) (gfx-set-smoothing! g 'smoothed) (call-with-translation g (- x) (- y) (lambda () (draw-all g items)))))))
   x y w h))
(define ((picture-item p x y w h) g) (draw-image-scaled! g p x y w h))

;; ---- fills ------------------------------------------------------------------------------------------

(define (fill-item paint steps s)
  (match paint
    [(? list?) (path-item (color-text paint) steps)]
    [(linear a b c stops spread) (linear-item (/ a (sizes-k s)) (/ b (sizes-k s)) c stops spread steps)]
    [(? radial?) (radial-item paint steps s)]))
(define (path-item paint steps)
  (define its (path steps))
  (lambda (g) (fill-path! g paint its 0 0)))

;; Rally's gradient goes from one side or corner of the box round the outline to the other. So the box is made to be one whose diagonal goes the way that this one does,
;; by points at its corners that have no area. The place at x, y is ax + by + c. One that is nearly level would need a very long box, and is drawn level.
(define (linear-item a b c stops spread steps)
  (match-define (list l t r d) (steps-box steps))
  (define-values (w h) (values (max 1e-3 (- r l)) (max 1e-3 (- d t))))
  (define-values (across down) (values (abs a) (abs b)))
  (define-values (bw bh from)
    (cond
      [(< (* down h) (* across (max 0.25 (* 0.005 w)))) (values w h (if (> a 0) 'left 'right))]
      [(< (* across w) (* down (max 0.25 (* 0.005 h)))) (values w h (if (> b 0) 'top 'bottom))]
      [else
       (define bw (max w (* h (/ across down))))
       (values bw (* bw (/ down across)) (if (> a 0) (if (> b 0) 'top-left 'bottom-left) (if (> b 0) 'top-right 'bottom-right)))]))
  (define (at x y) (+ (* a x) (* b y) c))
  (define-values (x0 y0) (values (if (> a 0) l (+ l bw)) (if (> b 0) t (+ t bh))))
  (define-values (x1 y1) (values (if (> a 0) (+ l bw) l) (if (> b 0) (+ t bh) t)))
  (define-values (from-at to-at)
    (case from [(left right) (values (at x0 t) (at x1 t))] [(top bottom) (values (at l y0) (at l y1))] [else (values (at x0 y0) (at x1 y1))]))
  (define corners (list (at l t) (at r t) (at l d) (at r d)))
  (path-item (linear-gradient (stops-between stops spread from-at to-at (apply min corners) (apply max corners)) #:from from)
             (append steps (list (list 'move l t) (list 'move (+ l bw) (+ t bh))))))

(define most-turns 60)
;; The part of a gradient from one place to another, which may lie beyond its ends, with the places from 0 to 1. Only what is between low and high is seen.
(define (stops-between stops spread from to low high)
  (define span (max 1e-9 (- to from)))
  (define all
    (cond
      [(eq? spread 'pad) stops]
      [else
       (define first-turn (exact-floor (max from low)))
       (append* (for/list ([n (in-range first-turn (max (add1 first-turn) (min (exact-ceiling (min to high)) (+ first-turn most-turns))))])
                  (define its (if (and (eq? spread 'reflect) (odd? n)) (reverse (for/list ([s (in-list stops)]) (cons (- 1 (car s)) (cdr s)))) stops))
                  (append (list (cons n (cdr (first its)))) (for/list ([s (in-list its)]) (cons (+ n (car s)) (cdr s))) (list (cons (add1 n) (cdr (last its)))))))]))
  (define kept (filter (lambda (s) (< from (car s) to)) all))
  (define its (append (list (cons from (color-between all from))) kept (list (cons to (color-between all to #f)))))
  (define (place v) (max 0 (min 1 (/ (- v from) span))))
  (for/list ([s (in-list its)]) (cons (place (car s)) (color-text (cdr s)))))

(define (radial-item g steps s)
  (match-define (radial back cx cy r fx fy stops spread) g)
  (match-define (vector a b c d _ _) back)
  (define k (sizes-k s))
  (define size (+ (sqr a) (sqr b)))
  (define round? (and (eq? spread 'pad) (< (abs (- size (+ (sqr c) (sqr d)))) (* 1e-3 size)) (< (abs (+ (* a c) (* b d))) (* 1e-3 size))
                      (< (+ (abs (- fx cx)) (abs (- fy cy))) (* 1e-3 r))))
  (match-define (list l t right bottom) (steps-box steps))
  (define-values (w h) (values (- right l) (- bottom t)))
  (cond
    [(or (<= w 0) (<= h 0)) #f]
    [round?
     (define-values (x y) (matrix-at (matrix-inverse back) cx cy))
     (define radius (* k (/ r (sqrt size))))
     (path-item (radial-gradient (for/list ([st (in-list stops)]) (cons (car st) (color-text (cdr st)))) #:center (cons (/ (- (* k x) l) w) (/ (- (* k y) t) h)) #:radius (/ radius (max w h))) steps)]
    [else
     (define its (region (list l t right bottom) s))
     (define fine (and its (fineness its s)))
     (and fine
          (let ([shape (path-item "#000000" steps)])
            (match-define (list x y w h) its)
            (define colors (radial-picture g (scaling (/ k) (/ k)) x y w h fine))
            (define cover (render-picture w h #:scale fine (lambda (g) (gfx-set-smoothing! g 'smoothed) (call-with-translation g (- x) (- y) (lambda () (shape g))))))
            (picture-item (covered-picture colors cover #f) x y w h)))]))

;; ---- pictures and words that may be turned ----------------------------------------------------------

(define (upright? m) (match-let ([(vector a b c d _ _) m]) (and (> a 0) (> d 0) (< (+ (abs b) (abs c)) (* 1e-6 (+ a d))))))

(define (photo-item m box fit levels crisp? s)
  (cond
    [(not levels) #f]
    [else
     (define-values (pw ph) (picture-size (vector-ref levels 0)))
     (match-define (list l t r b) box)
     ;; the side that is not said follows from the other
     (define-values (w h) (cond [(and (> r l) (> b t)) (values (- r l) (- b t))] [(> r l) (values (- r l) (* (- r l) (/ ph pw)))] [(> b t) (values (* (- b t) (/ pw ph)) (- b t))] [else (values pw ph)]))
     (define-values (x y wide high cut?)
       (match fit
         ['fill (values l t w h #f)]
         [(list across down whole?)
          (define k ((if whole? min max) (/ w pw) (/ h ph)))
          (values (+ l (* across (- w (* k pw)))) (+ t (* down (- h (* k ph)))) (* k pw) (* k ph) (not whole?))]))
     (define need (* wide (matrix-growth m) (sizes-scale s)))
     (define times (if crisp? (min 64 (exact-ceiling (/ need pw)) (exact-floor (sqrt (/ most-of-one 2 (max 1 (* pw ph)))))) 1))
     (define level (or (and (> times 1) (enlarged-picture (vector-ref levels 0) times)) (for/last ([p (in-vector levels)] #:when (let-values ([(w _h) (picture-size p)]) (>= w need))) p) (vector-ref levels 0)))
     (define-values (lw lh) (picture-size level))
     (define placed (matrix-times m (matrix-times (moving x y) (scaling (/ wide lw) (/ high lh)))))
     (define item
       (cond
         [(upright? m) (match-define (vector a _ _ d e f) placed) (lambda (g) (draw-image-scaled! g level e f (* a lw) (* d lh)))]
         [else (turned-item level placed lw lh s)]))
     (cond
       [(not (and cut? item)) item]
       [(upright? m) (define-values (x0 y0) (matrix-at m l t)) (define-values (x1 y1) (matrix-at m (+ l w) (+ t h))) (lambda (g) (call-with-clip g x0 y0 (- x1 x0) (- y1 y0) (lambda () (item g))))]
       [else item])]))

;; A picture of w by h units, moved by m.
(define (turned-item p m w h s)
  (define its (region (steps-box (moved-steps m (box-steps 0 0 w h))) s))
  (define fine (and its (fineness its s)))
  (and fine (match-let ([(list x y w h) its]) (picture-item (turned-picture p m x y w h fine) x y w h))))

(define smallest 0.5)
(define (words-item m x y anchor fit pieces s)
  (define grow (matrix-growth m))
  (cond
    [(< (* grow (apply max (map piece-size pieces))) smallest) #f]
    [else
     (define-values (runs wide) (laid pieces grow))
     (define too-wide? (and fit (> fit 0) (> wide (* 1.01 fit grow))))
     (define-values (its-runs its-wide) (if too-wide? (laid pieces (* grow (/ (* fit grow) wide))) (values runs wide)))
     (define back (case anchor [(start) 0] [(middle) (/ its-wide 2)] [else its-wide]))
     (define (draw-at g x y) (for ([r (in-list its-runs)]) (draw-text-layout! g (vector-ref r 0) (+ x (vector-ref r 1)) (+ y (vector-ref r 2)))))
     (cond
       [(null? its-runs) #f]
       [(upright? m) (define-values (at-x at-y) (matrix-at m x y)) (lambda (g) (draw-at g (- at-x back) at-y))]
       [else
        ;; written level on a picture of their own, which is then turned
        (define pad 4)
        (define top (- (apply min (map (lambda (r) (vector-ref r 2)) its-runs))))
        (define bottom (apply max (map (lambda (r) (+ (vector-ref r 2) (text-layout-height (vector-ref r 0)))) its-runs)))
        (define-values (w h) (values (exact-ceiling (+ its-wide pad pad)) (exact-ceiling (+ top bottom pad pad))))
        (define base (exact-ceiling (+ pad top)))
        (match-define (vector a b c d _ _) m)
        (define quarter? (or (< (+ (abs a) (abs d)) (* 1e-6 grow)) (< (+ (abs b) (abs c)) (* 1e-6 grow))))
        (define fine (min (* (sizes-scale s) (if quarter? 1 2)) (sqrt (/ most-of-one (* w h 1.0)))))
        (let ()
           (define p (render-picture w h #:scale fine (lambda (g) (draw-at g pad base))))
           (define at (matrix-times m (matrix-times (moving x y) (matrix-times (scaling (/ grow) (/ grow)) (moving (- (+ back pad)) (- base))))))
           (turned-item p (if quarter? (on-pixels at (sizes-scale s)) at) w h s))])]))
;; A quarter turn that lands on whole pixels keeps the words as sharp as they were.
(define (on-pixels m scale)
  (match-define (vector a b c d e f) m)
  (define (whole v) (/ (round (* v scale)) scale))
  (vector-immutable a b c d (real->double-flonum (whole e)) (real->double-flonum (whole f))))

;; -> each run as (vector layout x y), its top left where the line begins at 0 on its baseline, and how wide all are. Pieces that go on without a move are one run.
(define (laid pieces grow)
  (define together
    (reverse (for/fold ([out '()]) ([p (in-list pieces)])
               (if (and (pair? out) (= 0 (piece-dx p) (piece-dy p))) (cons (cons p (car out)) (cdr out)) (cons (list p) out)))))
  (for/fold ([out '()] [x 0] [y 0] #:result (values (reverse out) x)) ([run (in-list (map reverse together))])
    (define layout
      (lay-out-text
       (for/list ([p (in-list run)])
         (styled-run (piece-text p)
                     (font #:family (remove-duplicates (append (append-map families (piece-families p)) '(sans-serif))) #:size (max smallest (* grow (piece-size p)))
                           #:weight (max 100 (piece-weight p)) #:slant (if (piece-slanted? p) 'italic 'normal))
                     (color-text (piece-color p)) #:underline? (piece-underlined? p)))
       #:direction 'ltr))
    (define-values (its-x its-y) (values (+ x (* grow (piece-dx (car run)))) (+ y (* grow (piece-dy (car run))))))
    (define baseline (layout-line-baseline (car (text-layout-lines layout))))
    (values (cons (vector layout its-x (- its-y baseline)) out)
            (+ its-x (rect-x (text-layout-caret layout (string-length (text-layout-text layout)))))
            its-y)))
