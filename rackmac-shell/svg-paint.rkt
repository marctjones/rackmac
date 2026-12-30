#lang racket/base
;; Draws an SVG file (rackmac-svg/, docs/SVG.md) with Rally's drawing calls, at any size and sharp at each. What Rally has no call for, effects and mixed colors, is made of
;; pixels for the size at hand (svg-effects.rkt).
(require racket/contract/base racket/list racket/match racket/math
         (only-in "../rally/rally/draw.rkt" call-with-clip call-with-clip-path call-with-mask call-with-opacity call-with-transform call-with-translation draw-image! draw-image-scaled! draw-text-layout! fill-path! font gfx-backing-scale
                  gfx-set-smoothing! gfx? lay-out-text layout-line-baseline linear-gradient path picture-size radial-gradient rect-x render-picture styled-run text-layout-caret
                  text-layout-height text-layout-lines text-layout-text)
         (except-in "../rackmac-svg/main.rkt" shift) (only-in "../rackmac-svg/main.rkt" [shift moving]) "picture-tones.rkt" "slide-text.rkt" "svg-effects.rkt")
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
          [(group opacity _ cover _ ops) (+ (count ops) (if cover (count cover) 0) (if (or cover (< opacity 1)) (+ (* 1/100 for-all) (* 1/10 for-all (part-of (or cover ops)))) 0))]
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
     (define inside (if (and clip (not cover)) s (struct-copy sizes s [layers (add1 (sizes-layers s))])))
     (define deep? (>= (sizes-layers s) most-layers))
     (define items (made-items ops (if (and cover deep?) (struct-copy sizes s [layers 0]) inside)))
     (cond
       [(null? items) #f]
       [cover
        (define b (region (box-under (list o) s) s))
        (define covers (made-items cover (if deep? (struct-copy sizes s [layers 0]) inside)))
        (define (shows g) (match-let ([(list x y w h) b]) (call-with-mask g (lambda () (draw-all g covers)) x y w h (lambda () (draw-all g items)) #:by (if by-light? 'lightness 'alpha))))
        ;; a picture has room for its own pixels alone, however many layers are made to draw it
        (cond [(not b) #f] [deep? (pixels-item b s (lambda (draw) (draw (list shows))))] [else shows])]
       [clip (match-define (list l t r b) (map (lambda (v) (* k v)) clip))
             (lambda (g) (call-with-clip g l t (- r l) (- b t) (lambda () (draw-all g items))))]
       [deep? (lambda (g) (draw-all g items))]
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
    [(linear a b c stops spread) (path-item (linear-paint (/ a (sizes-k s)) (/ b (sizes-k s)) c stops spread) steps)]
    [(? radial?) (path-item (radial-paint paint (sizes-k s)) steps)]))
(define (path-item paint steps)
  (define its (path steps))
  (lambda (g) (fill-path! g paint its 0 0)))
(define (stops-text stops) (for/list ([s (in-list stops)]) (cons (car s) (color-text (cdr s)))))

;; The place at x, y is ax + by + c. So the gradient goes from the point nearest to 0, 0 where that is 0, straight up to where it is 1.
(define (linear-paint a b c stops spread)
  (define steep (+ (sqr a) (sqr b)))
  (cond
    [(< steep 1e-18) (color-text (color-at stops spread c))]       ; the same everywhere
    [else (define (at place) (let ([t (/ (- place c) steep)]) (cons (* t a) (* t b))))
          (linear-gradient (stops-text stops) #:from (at 0) #:to (at 1) #:units 'surface #:spread spread)]))
(define (color-at stops spread place)
  (define t (case spread [(pad) (max 0.0 (min 1.0 place))] [(repeat) (- place (floor place))] [else (let ([v (- place (* 2 (floor (/ place 2))))]) (if (> v 1) (- 2 v) v))]))
  (match (or (for/or ([s (in-list stops)] [next (in-list (cdr stops))]) (and (<= (car s) t (car next)) (< (car s) (car next)) (cons s next))) (if (<= t (caar stops)) (car stops) (last stops)))
    [(cons (cons from (list r g b a)) (cons to (list r* g* b* a*)))
     (define part (/ (- t from) (- to from)))
     (define (mix v w) (+ v (* part (- w v))))
     (append (map (lambda (v w) (exact-round (mix v w))) (list r g b) (list r* g* b*)) (list (max 0 (min 1 (mix a a*)))))]
    [(cons _ color) color]))

;; `back` takes a place of the drawing to where the gradient is a circle. What that circle is in the drawing is an oval, as wide and high as the matrix that goes there stretches,
;; and turned as that turns last.
(define (radial-paint g k)
  (match-define (radial back cx cy r fx fy stops spread) g)
  (define there (matrix-times (scaling k k) (matrix-inverse back)))
  (define-values (turned across down _first) (matrix-parts there))
  (define (point x y) (let-values ([(x y) (matrix-at there x y)]) (cons x y)))
  (define (radius stretch) (max 1e-6 (* r (abs stretch))))
  (radial-gradient (stops-text stops) #:center (point cx cy) #:radius (cons (radius across) (radius down)) #:focus (and (not (and (= fx cx) (= fy cy))) (point fx fy))
                   #:rotate turned #:units 'surface #:spread spread))

;; A matrix turns by some degrees, then stretches across and down, and turns once more: every one can be taken apart so, slanted ones too. -> the last turn, both stretches
;; and the first turn. Down is below 0 for one that mirrors.
(define (matrix-parts m)
  (match-define (vector a b c d _ _) m)
  (define-values (e f g h) (values (/ (+ a d) 2) (/ (- a d) 2) (/ (+ b c) 2) (/ (- b c) 2)))
  (define-values (both apart) (values (sqrt (+ (sqr e) (sqr h))) (sqrt (+ (sqr f) (sqr g)))))
  (define-values (one other) (values (angle-of g f) (angle-of h e)))
  (values (/ (+ other one) 2) (+ both apart) (- both apart) (/ (- other one) 2)))
(define (angle-of y x) (if (and (zero? x) (zero? y)) 0.0 (radians->degrees (atan y x))))
(define (call-with-matrix g m draw)
  (define-values (turned across down first) (matrix-parts m))
  (call-with-translation g (vector-ref m 4) (vector-ref m 5)
    (lambda () (call-with-transform g 0 0 (lambda () (call-with-transform g 0 0 draw #:rotate first)) #:rotate turned #:scale (cons across down)))))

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
         [else ;; Rally smooths no edge of a picture that is turned. With nothing round it, the edge is inside the picture, and is smoothed like the rest
               (define edged? (<= (* lw lh) most-of-one))      ; it is a copy
               (define edged (and edged? (render-picture (+ lw 2) (+ lh 2) (lambda (g) (draw-image! g level 1 1)))))
               (lambda (g) (call-with-matrix g placed (lambda () (if edged (draw-image-scaled! g edged -1 -1 (+ lw 2) (+ lh 2)) (draw-image-scaled! g level 0 0 lw lh)))))]))
     (cond
       [(not cut?) item]
       [(upright? m) (define-values (x0 y0) (matrix-at m l t)) (define-values (x1 y1) (matrix-at m (+ l w) (+ t h))) (lambda (g) (call-with-clip g x0 y0 (- x1 x0) (- y1 y0) (lambda () (item g))))]
       [else (define its (path (moved-steps m (box-steps l t w h)))) (lambda (g) (call-with-clip-path g its 0 0 (lambda () (item g))))])]))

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
       [else (define placed (matrix-times m (matrix-times (moving x y) (scaling (/ grow) (/ grow)))))
             (lambda (g) (call-with-matrix g placed (lambda () (draw-at g (- back) 0))))])]))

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
