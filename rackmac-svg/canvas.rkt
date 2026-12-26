#lang racket/base
;; What a metafile (metafile.rkt) draws on: the pens, brushes, fonts and coordinates of Windows' own drawing calls, which its records are, made into the plain steps
;; of drawing.rkt. Everything asked for is in the file's own coordinates. The work is bounded by the steps and pixels it makes.
(require racket/contract/base racket/list racket/match racket/math racket/string
         "../rackmac-docx/code-pages.rkt" "../rackmac-docx/symbols.rkt" "bitmap.rkt" "bounds.rkt" "drawing.rkt" "outline.rkt" "steps.rkt" "values.rkt")
(provide
 (struct-out pen) (struct-out brush) (struct-out face) (struct-out state)
 (contract-out
  [canvas? (-> any/c boolean?)]
  ;; base: from what its coordinates are mapped to, to the drawing's units.
  [make-canvas (-> matrix/c (>/c 0) canvas?)]
  [canvas-now (-> canvas? state?)]
  [change! (-> canvas? state? void?)]
  [save! (-> canvas? void?)]
  [restore! (-> canvas? exact-integer? void?)]                               ; -1 the last one saved, and so on; or which, from 1
  [note! (-> canvas? string? void?)]
  [canvas-result (-> canvas? (values list? (listof string?) exact-nonnegative-integer?))]
  [color-of (-> exact-nonnegative-integer? rgba/c)]                          ; of a number as Windows writes colours
  ;; outlines
  [draw-steps! (->* (canvas? steps/c) (#:fill? any/c #:line? any/c) void?)]
  [box-of (-> real? real? real? real? steps/c)]
  [oval-of (-> real? real? real? real? steps/c)]
  ;; From one ray to the other, against the clock as it is seen. how: 'open, 'pie, or 'chord.
  [arc-of (-> canvas? (or/c 'open 'pie 'chord) (listof real?) (listof real?) steps/c)]
  [move-to! (-> canvas? real? real? void?)]
  [line-to! (-> canvas? (listof (cons/c symbol? (listof real?))) void?)]     ; steps from where the pen is
  ;; paths
  [begin-path! (-> canvas? void?)] [end-path! (-> canvas? void?)] [close-figure! (-> canvas? void?)]
  [draw-path! (-> canvas? any/c any/c void?)]                                ; fill? line?
  [clip-to-path! (-> canvas? exact-integer? void?)]
  ;; clips. Those of a region are in what the coordinates are mapped to, not in them.
  [clip-to-box! (-> canvas? real? real? real? real? void?)]
  [clip-to-region! (-> canvas? (or/c #f (listof (listof real?))) boolean? void?)]     ; its boxes, or #f for no clip; whether it is beside the one before
  [fill-region! (-> canvas? (listof (listof real?)) brush? void?)]
  ;; bitmaps. place: x, y, width and height, which may be less than 0. from: the part of the bitmap, x, y, width and height from its top left, or #f for all.
  [put-bitmap! (->* (canvas? bitmap? (listof real?) (or/c #f (listof real?)) exact-nonnegative-integer?) (#:opacity (real-in 0 1) #:own-opacity? any/c #:clear (or/c #f rgba/c)) void?)]
  [paint-box! (-> canvas? (listof real?) exact-nonnegative-integer? void?)]
  [blend-box! (-> canvas? (listof real?) (listof real?) boolean? void?)]     ; left, top, right, bottom; the two colours, 0 to 255; from left to right or down
  ;; words. apart: how far each letter is from the next, or #f. box: what `ground?` fills and `within?` keeps them in, or #f.
  [put-words! (-> canvas? real? real? string? (or/c #f (listof real?)) (or/c #f (listof real?)) any/c any/c void?)]
  [letters-in (-> canvas? bytes? string?)]))

;; color: #f for one that draws nothing. A brush of a pattern in two colours has a number there: how much of it is in the colour of the ground, the rest being in that of words.
;; width: in the file's units, 0 for the thinnest. dashes: in widths.
(struct pen (color width cap join dashes) #:transparent)
(struct brush (color) #:transparent)
;; height: as Windows has it, less than 0 for the letters' own size and more for that of a line. angle: tenths of a degree.
(struct face (family height weight slanted? underlined? struck? charset angle) #:transparent)
;; world, window-*, port-*, mode: how coordinates are mapped. unit: how many of the device's units a millimetre has, across and down.
;; clip: #f, or (cons box shapes): a box or #f, and outlines that are inside each other's reach, all in the drawing's units.
(struct state (world mode window-x window-y window-wide window-high port-x port-y port-wide port-high unit
                     pen brush face ink ground ground? align evenodd? rop x y clip) #:transparent)

;; runs: (cons clip ops) each, the last first. waiting: bitmaps at one place that may belong together. path: #f, or a box of steps, the last first.
;; kept: the path that was ended. fresh?: whether the pen was moved since the last line of the path.
(struct canvas (base near thinnest [now #:mutable] [saved #:mutable] [runs #:mutable] [waiting #:mutable] [path #:mutable] [fresh? #:mutable] [kept #:mutable]
                     [steps #:mutable] [pixels #:mutable] [covers #:mutable] missing))

(define most-steps 1500000)
(define most-pixels 48000000)
(define most-covers 300)
(define most-saved 1000)
(define black '(0 0 0 1))
(define white '(255 255 255 1))
(define (fl v) (real->double-flonum v))
(define reach 1e8)
(define (sane? steps) (for*/and ([s (in-list steps)] [v (in-list (cdr s))]) (< (- reach) v reach)))

(define (make-canvas base size)
  (canvas base (/ size 4000.0) (min 0.75 (/ size 600.0))      ; a line is never thinner than a dot of a screen, where the drawing is one of a screen's size
          (state unmoved 1 0 0 1 1 0 0 1 1 '(4.0 . 4.0) (pen black 0 'round 'round '()) (brush white) (face "Arial" 0 400 #f #f #f 0 0) black white #t 0 #t 13 0.0 0.0 #f)
          '() '() '() #f #t '() 0 0 0 (make-hash)))
(define (change! c s) (set-canvas-now! c s))
(define (save! c) (when (< (length (canvas-saved c)) most-saved) (set-canvas-saved! c (cons (canvas-now c) (canvas-saved c)))))
(define (restore! c which)
  (define all (canvas-saved c))
  (define back (if (negative? which) (- which) (- (add1 (length all)) which)))
  (when (<= 1 back (length all))
    (set-canvas-now! c (list-ref all (sub1 back)))
    (set-canvas-saved! c (drop all back))))
(define (note! c what) (hash-set! (canvas-missing c) what #t))
(define (too-much) (raise-user-error "This drawing has too much in it to be shown."))
(define (count! c n)
  (set-canvas-steps! c (+ n (canvas-steps c)))
  (when (> (canvas-steps c) most-steps) (too-much)))
(define (count-pixels! c b)
  (set-canvas-pixels! c (+ (* (bitmap-width b) (bitmap-height b)) (canvas-pixels c)))
  (when (> (canvas-pixels c) most-pixels) (too-much)))
(define (color-of n) (list (bitwise-and n 255) (bitwise-and (arithmetic-shift n -8) 255) (bitwise-and (arithmetic-shift n -16) 255) 1))

(define (brush-ink b s)
  (define color (brush-color b))
  (if (real? color)
      (append (for/list ([ground (in-list (take (state-ground s) 3))] [ink (in-list (take (state-ink s) 3))]) (exact-round (+ (* color ground) (* (- 1 color) ink)))) '(1))
      color))

;; ---- coordinates ------------------------------------------------------------------------------------

;; From the file's coordinates, without those of its world, to the device's.
(define (page-matrix s)
  (match-define (cons across down) (state-unit s))
  (define-values (kx ky)
    (case (state-mode s)
      [(1) (values 1.0 1.0)]
      [(2) (values (* 0.1 across) (* -0.1 down))] [(3) (values (* 0.01 across) (* -0.01 down))]
      [(4) (values (* 0.254 across) (* -0.254 down))] [(5) (values (* 0.0254 across) (* -0.0254 down))]
      [(6) (values (* (/ 25.4 1440) across) (* (/ -25.4 1440) down))]
      [else
       (define (part a b) (if (zero? b) 1.0 (/ a b 1.0)))
       (define-values (x y) (values (part (state-port-wide s) (state-window-wide s)) (part (state-port-high s) (state-window-high s))))
       (cond [(= (state-mode s) 7) (define least (min (abs x) (abs y))) (values (if (< x 0) (- least) least) (if (< y 0) (- least) least))]
             [else (values x y)])]))
  (vector-immutable (fl kx) 0.0 0.0 (fl ky) (fl (- (state-port-x s) (* kx (state-window-x s)))) (fl (- (state-port-y s) (* ky (state-window-y s))))))
(define (matrix-of c)
  (define s (canvas-now c))
  (matrix-times (canvas-base c) (matrix-times (page-matrix s) (state-world s))))
(define (long x y) (sqrt (+ (* x x) (* y y))))
(define (across-of m) (long (vector-ref m 0) (vector-ref m 1)))
(define (down-of m) (long (vector-ref m 2) (vector-ref m 3)))

;; ---- what is drawn ----------------------------------------------------------------------------------

(define (add! c ops)
  (when (pair? ops)
    (define clip (state-clip (canvas-now c)))
    (define runs (canvas-runs c))
    (if (and (pair? runs) (equal? (caar runs) clip))
        (set-canvas-runs! c (cons (cons clip (append (reverse ops) (cdar runs))) (cdr runs)))
        (set-canvas-runs! c (cons (cons clip (reverse ops)) runs)))))
(define (canvas-result c)
  (settle! c)
  (values
   (append*
    (for/list ([run (in-list (reverse (canvas-runs c)))])
      (define ops (reverse (cdr run)))
      (match (car run)
        [#f ops]
        [(cons box shapes)
         (define inside (for/fold ([ops ops]) ([s (in-list shapes)]) (list (group 1 #f (list (fill black s)) #f ops))))
         (if box (list (group 1 box #f #f inside)) inside)])))
   (sort (hash-keys (canvas-missing c)) string<?)
   (canvas-steps c)))

;; How a pen or brush is laid on what is there, by the numbers of [MS-WMF] 2.1.1.2. #f: not at all. What turns colours round is left out, since that is for
;; frames that come and go on a screen.
(define (laid c color)
  (case (state-rop (canvas-now c)) [(1) (values black #f)] [(16) (values white #f)] [(11 6 7 10) (values #f #f)] [(9) (values color 'multiply)] [(15) (values color 'screen)] [else (values color #f)]))
(define (lay! c color steps)
  (define-values (its mode) (laid c color))
  (when (and its (pair? steps) (sane? steps))
    (count! c (length steps))
    (settle! c)
    (define ops (list (fill its steps)))
    (add! c (if mode (list (mixed mode ops)) ops))))

(define (coarse c) (* (canvas-near c) (expt 4 (quotient (canvas-steps c) 200000))))
(define (draw-steps! c steps #:fill? [fill? #t] #:line? [line? #t])
  (define s (canvas-now c))
  (cond
    [(canvas-path c) (set-canvas-path! c (append (reverse steps) (canvas-path c))) (count! c (length steps)) (set-canvas-fresh?! c #t)]
    [else (draw-moved! c (moved-steps (matrix-of c) steps) fill? line?)]))
(define (draw-moved! c steps fill? line?)
  (define s (canvas-now c))
  (when (sane? steps)
    (define ink (brush-ink (state-brush s) s))
    (when (and fill? ink)
      (define parts (count (lambda (s) (eq? (car s) 'move)) steps))
      (lay! c ink (if (and (state-evenodd? s) (or (> parts 1) (> (length steps) 5)) (< (length steps) 20000)) (evenodd-steps steps (coarse c)) steps)))
    (define p (state-pen s))
    (when (and line? (pen-color p))
      (define wide (max (canvas-thinnest c) (fl (* (pen-width p) (matrix-growth (matrix-of c))))))
      (define dashes (map (lambda (d) (fl (* d wide))) (pen-dashes p)))
      (count! c (* 2 (length steps)))
      (lay! c (pen-color p) (stroke-steps steps wide #:near (coarse c) #:cap (if (pair? dashes) 'butt (pen-cap p)) #:join (pen-join p) #:limit 10 #:dashes dashes)))))

(define (box-of l t r b) (box-steps l t (- r l) (- b t)))
(define (oval-of l t r b) (oval-steps (/ (+ l r) 2) (/ (+ t b) 2) (/ (abs (- r l)) 2) (/ (abs (- b t)) 2)))
(define (arc-of c how box rays)
  (match-define (list l t r b) box)
  (match-define (list x0 y0 x1 y1) rays)
  (define-values (cx cy rx ry) (values (/ (+ l r) 2.0) (/ (+ t b) 2.0) (max 1e-6 (/ (abs (- r l)) 2.0)) (max 1e-6 (/ (abs (- b t)) 2.0))))
  (define (angle x y) (let ([u (/ (- x cx) rx)] [v (/ (- y cy) ry)]) (if (and (zero? u) (zero? v)) 0.0 (atan v u))))
  (match-define (vector ma mb mc md _ _) (matrix-of c))
  ;; against the clock is to smaller angles where y goes down
  (define way (if (negative? (- (* ma md) (* mb mc))) 1 -1))
  (define-values (from to) (values (angle x0 y0) (angle x1 y1)))
  (define span (let ([d (* way (- to from))]) (cond [(<= d 1e-9) (+ d (* 2 pi))] [else d])))
  (define pieces (max 1 (exact-ceiling (/ span (/ pi 2)))))
  (define each (/ (* way span) pieces))
  (define pull (* 4/3 (tan (/ each 4))))
  (define (step name . ns) (cons name (map fl ns)))
  (define (at a) (values (+ cx (* rx (cos a))) (+ cy (* ry (sin a)))))
  (define-values (sx sy) (at from))
  (define curves
    (for/list ([i (in-range pieces)])
      (define-values (a b) (values (+ from (* i each)) (+ from (* (add1 i) each))))
      (define-values (ax ay) (at a))
      (define-values (bx by) (at b))
      (step 'curve (- ax (* pull rx (sin a))) (+ ay (* pull ry (cos a))) (+ bx (* pull rx (sin b))) (- by (* pull ry (cos b))) bx by)))
  (case how
    [(open) (cons (step 'move sx sy) curves)]
    [(chord) (append (list (step 'move sx sy)) curves '((close)))]
    [else (append (list (step 'move cx cy) (step 'line sx sy)) curves '((close)))]))

(define (move-to! c x y)
  (change! c (struct-copy state (canvas-now c) [x (fl x)] [y (fl y)]))
  (set-canvas-fresh?! c #t))
(define (line-to! c steps0)
  (define steps (for/list ([s (in-list steps0)]) (cons (car s) (map fl (cdr s)))))
  (when (pair? steps)
    (define s (canvas-now c))
    (define begun (list 'move (state-x s) (state-y s)))
    (cond
      [(canvas-path c)
       (count! c (length steps))
       (set-canvas-path! c (append (reverse steps) (if (canvas-fresh? c) (cons begun (canvas-path c)) (canvas-path c))))
       (set-canvas-fresh?! c #f)]
      [else (draw-steps! c (cons begun steps) #:fill? #f)])
    (match-define (list _ ... x y) (last steps))
    (change! c (struct-copy state (canvas-now c) [x x] [y y]))))

;; ---- paths ------------------------------------------------------------------------------------------

(define (begin-path! c) (set-canvas-path! c '()) (set-canvas-fresh?! c #t))
(define (end-path! c) (when (canvas-path c) (set-canvas-kept! c (moved-steps (matrix-of c) (reverse (canvas-path c)))) (set-canvas-path! c #f)))
(define (close-figure! c)
  (define its (canvas-path c))
  (when (and (pair? its) (not (eq? (caar its) 'close))) (set-canvas-path! c (cons '(close) its)) (set-canvas-fresh?! c #t)))
(define (draw-path! c fill? line?)
  (define its (canvas-kept c))
  (set-canvas-kept! c '())
  (when (pair? its) (draw-moved! c its fill? line?)))
(define (clip-to-path! c how)
  (define its (canvas-kept c))
  (set-canvas-kept! c '())
  (when (and (pair? its) (sane? its)) (clip! c its (= how 1))))

;; ---- clips ------------------------------------------------------------------------------------------

(define (common a b)
  (match* (a b)
    [((list l t r d) (list L T R D)) (let ([x (max l L)] [y (max t T)]) (list x y (max x (min r R)) (max y (min d D))))]
    [(_ _) (or a b)]))
(define (straight-box steps)
  (match steps
    [(list (list 'move x0 y0) (list 'line x1 y1) (list 'line x2 y2) (list 'line x3 y3) '(close))
     (define (near? a b) (< (abs (- a b)) 1e-6))
     (and (or (and (near? y0 y1) (near? x1 x2) (near? y2 y3) (near? x3 x0)) (and (near? x0 x1) (near? y1 y2) (near? x2 x3) (near? y3 y0)))
          (steps-box (take steps 4)))]
    [_ #f]))
;; A shape takes room for its pixels, so after very many of them the box round each has to do.
(define (clip! c steps with-old?)
  (define s (canvas-now c))
  (define old (and with-old? (state-clip s)))
  (define box (or (straight-box steps) (and (>= (canvas-covers c) most-covers) (steps-box steps))))
  (unless box (set-canvas-covers! c (add1 (canvas-covers c))))
  (change! c (struct-copy state s [clip (if box
                                            (cons (common box (and old (car old))) (if old (cdr old) '()))
                                            (cons (and old (car old)) (let ([its (if old (cdr old) '())]) (cons steps (if (> (length its) 6) '() its)))))])))
(define (clip-to-box! c l t r b)
  (define its (moved-steps (matrix-of c) (box-of l t r b)))
  (when (sane? its) (clip! c its #t)))
(define (region-steps c boxes)
  (moved-steps (canvas-base c) (append* (for/list ([b (in-list boxes)]) (apply box-of b)))))
(define (clip-to-region! c boxes with-old?)
  (cond
    [(not boxes) (change! c (struct-copy state (canvas-now c) [clip #f]))]
    [(null? boxes) (clip! c (box-of 0 0 0 0) with-old?)]
    [else (define its (region-steps c boxes)) (count! c (length its)) (when (sane? its) (clip! c its with-old?))]))
(define (fill-region! c boxes b)
  (define ink (brush-ink b (canvas-now c)))
  (when (and (pair? boxes) ink) (lay! c ink (region-steps c boxes))))

;; ---- bitmaps ----------------------------------------------------------------------------------------

(define-values (copy and-in or-in turned-in) (values #xCC0020 #x8800C6 #xEE0086 #x660046))

;; An icon is two or three bitmaps in the same place: one that makes its shape black, and one that adds its colours there. Together they are one with holes.
(define (put-bitmap! c b place from rop #:opacity [opacity 1] #:own-opacity? [own? #f] #:clear [clear #f])
  (count-pixels! c b)
  (define m (matrix-times (matrix-of c) (match-let ([(list x y w h) place]) (vector-immutable (fl w) 0.0 0.0 (fl h) (fl x) (fl y)))))
  (define waits? (and (memv rop (list and-in or-in turned-in)) (not own?) (not clear)))
  (match (canvas-waiting c)
    [(cons (list _ _ old-m _ old-clip) _) #:when (or (not waits?) (not (near-by? old-m m)) (not (equal? old-clip (state-clip (canvas-now c))))) (settle! c)]
    [_ (void)])
  (define (put-pixels! change)
    (define pixels (bitmap-pixels b #:own-opacity? own?))
    (when pixels (change pixels))
    (photo! c m (if pixels (pixels-file pixels (bitmap-width b) (bitmap-height b)) (bitmap-file b)) b from opacity))
  (cond
    [waits? (set-canvas-waiting! c (append (canvas-waiting c) (list (list rop b m from (state-clip (canvas-now c))))))]
    [own? (put-pixels! undo-premultiplied!)]
    [clear (put-pixels! (lambda (pixels)
                          (match-define (list r g b _) clear)
                          (for ([i (in-range 0 (bytes-length pixels) 4)])
                            (when (and (= (bytes-ref pixels i) r) (= (bytes-ref pixels (+ i 1)) g) (= (bytes-ref pixels (+ i 2)) b)) (bytes-set! pixels (+ i 3) 0)))))]
    [(= rop #x330008) (put-pixels! (lambda (pixels) (for ([i (in-range (bytes-length pixels))] #:unless (= (remainder i 4) 3)) (bytes-set! pixels i (- 255 (bytes-ref pixels i))))))]
    [(memv rop '(#xAA0029 #x550009)) (void)]
    [(memv rop '(#x42 #xFF0062 #xF00021)) (paint-box! c place rop)]
    [else (photo! c m (bitmap-file b) b from opacity)]))
(define (near-by? a b) (for/and ([x (in-vector a)] [y (in-vector b)]) (< (abs (- x y)) 0.5)))
;; Its colours are kept as dark as they show, and a picture file has them as they are.
(define (undo-premultiplied! pixels)
  (for ([i (in-range 0 (bytes-length pixels) 4)])
    (define a (bytes-ref pixels (+ i 3)))
    (when (< 0 a 255) (for ([j (in-range i (+ i 3))]) (bytes-set! pixels j (min 255 (quotient (* 255 (bytes-ref pixels j)) a)))))))

;; m: takes 0 to 1, across and down, to the place of the part that shows.
(define (photo! c m bytes b from opacity)
  (when (sane? (moved-steps m (box-of 0 0 1 1)))
    (count! c 20)
    (define ops (photo-ops c m bytes b from))
    (add! c (if (< opacity 1) (list (group opacity #f #f #f ops)) ops))))
(define (photo-ops c m bytes b from)
  (define-values (w h) (if b (values (bitmap-width b) (bitmap-height b)) (values 0 0)))
  (match from
    [(list x y wide high) #:when (and (> wide 0) (> high 0) (or (> x 0) (> y 0) (< wide w) (< high h)))
     (define its (photo m (map fl (list (/ (- x) wide) (/ (- y) high) (/ (- w x) wide) (/ (- h y) high))) 'fill bytes #f))
     (define shape (moved-steps m (box-of 0 0 1 1)))
     (define box (straight-box shape))
     (list (if box (group 1 box #f #f (list its)) (group 1 #f (list (fill black shape)) #f (list its))))]
    [_ (list (photo m '(0.0 0.0 1.0 1.0) 'fill bytes #f))]))

;; Draws the bitmaps that wait, now that it is known what is there with them.
(define (settle! c)
  (define its (canvas-waiting c))
  (set-canvas-waiting! c '())
  (when (pair? its)
    (define now (canvas-now c))
    (change! c (struct-copy state now [clip (fifth (first its))]))
    (define (show-part! m p) (photo! c m (pixels-file (part-pixels p) (part-width p) (part-height p)) #f #f 1))
    (define (plain! w mode)
      (match-define (list _ b m from _) w)
      (count! c 20)
      (when (sane? (moved-steps m (box-of 0 0 1 1)))
        (define ops (photo-ops c m (bitmap-file b) b from))
        (add! c (if mode (list (mixed mode ops)) ops))))
    (define-values (image mask)
      (match its
        [(or (list (list (== and-in) mask _ mask-from _) (list (or (== or-in) (== turned-in)) image _ from _))
             (list (list (== turned-in) image _ from _) (list (== and-in) mask _ mask-from _) (list (== turned-in) _ _ _ _)))
         (values (part-of image from) (part-of mask mask-from))]
        [_ (values #f #f)]))
    (cond
      [(and image mask (gray? (part-pixels mask))) (show-part! (third (first its)) (masked image mask))]
      [else
       (for ([w (in-list its)])
         (define its (part-of (second w) (fourth w)))
         (define darkens? (eqv? (first w) and-in))
         (cond [(and its (or (not darkens?) (gray? (part-pixels its)))) (show-part! (third w) ((if darkens? shadow light) its))]
               [else (plain! w (and darkens? 'multiply))]))])
    (change! c now)))

;; The pixels of the part of a bitmap that shows. #f: it is kept in a way that only a picture's reader knows.
(struct part (pixels width height))
(define (part-of b from)
  (define pixels (bitmap-pixels b))
  (define-values (w h) (values (bitmap-width b) (bitmap-height b)))
  (match (and from (map exact-round from))
    [_ #:when (not pixels) #f]
    [(list x y wide high) #:when (and (<= 0 x) (<= 0 y) (> wide 0) (> high 0) (<= (+ x wide) w) (<= (+ y high) h) (< (* wide high) (* w h)))
     (define out (make-bytes (* 4 wide high)))
     (for ([row (in-range high)]) (define at (* 4 (+ x (* w (+ y row))))) (bytes-copy! out (* 4 wide row) pixels at (+ at (* 4 wide))))
     (part out wide high)]
    [_ (part pixels w h)]))
(define (gray? pixels) (for/and ([i (in-range 0 (bytes-length pixels) 4)]) (= (bytes-ref pixels i) (bytes-ref pixels (+ i 1)) (bytes-ref pixels (+ i 2)))))
;; The image, seen where the mask is dark.
(define (masked image mask)
  (define-values (its cover) (values (bytes-copy (part-pixels image)) (part-pixels mask)))
  (define-values (w h W H) (values (part-width image) (part-height image) (part-width mask) (part-height mask)))
  (for* ([y (in-range h)] [row (in-value (* W (quotient (* y H) h)))] [x (in-range w)])
    (bytes-set! its (+ 3 (* 4 (+ x (* w y)))) (- 255 (bytes-ref cover (* 4 (+ row (quotient (* x W) w)))))))
  (part its w h))
;; A gray one that only darkens is a shadow of that strength.
(define (shadow p)
  (define its (bytes-copy (part-pixels p)))
  (for ([i (in-range 0 (bytes-length its) 4)])
    (bytes-set! its (+ i 3) (- 255 (bytes-ref its i)))
    (for ([j (in-range i (+ i 3))]) (bytes-set! its j 0)))
  (part its (part-width p) (part-height p)))

;; One that only adds its colours: black adds nothing.
(define (light p)
  (define its (bytes-copy (part-pixels p)))
  (for ([i (in-range 0 (bytes-length its) 4)]) (bytes-set! its (+ i 3) (max (bytes-ref its i) (bytes-ref its (+ i 1)) (bytes-ref its (+ i 2)))))
  (undo-premultiplied! its)
  (part its (part-width p) (part-height p)))

(define (paint-box! c place rop)
  (match-define (list x y w h) place)
  (define s (canvas-now c))
  (define color (case rop [(#x42) black] [(#xFF0062) white] [(#xF00021) (brush-ink (state-brush s) s)] [else #f]))
  (define steps (moved-steps (matrix-of c) (box-of x y (+ x w) (+ y h))))
  (when (and color (sane? steps)) (settle! c) (count! c 5) (add! c (list (fill color steps)))))
(define (blend-box! c box colors across?)
  (define steps (moved-steps (matrix-of c) (apply box-of box)))
  (define its (and (sane? steps) (steps-box steps)))
  (when its
    (match-define (list l t r b) its)
    (match-define (vector ma _ _ md _ _) (matrix-of c))
    (define-values (from long turned?) (if across? (values l (- r l) (< ma 0)) (values t (- b t) (< md 0))))
    (when (> long 0)
      (define k (/ 1.0 long))
      (define-values (one two) (let ([a (append (take colors 3) '(1))] [b (append (drop colors 3) '(1))]) (if turned? (values b a) (values a b))))
      (settle! c)
      (count! c 10)
      (add! c (list (fill (linear (if across? k 0.0) (if across? 0.0 k) (fl (- (* k from))) (list (cons 0.0 one) (cons 1.0 two)) 'pad) steps))))))

;; ---- words ------------------------------------------------------------------------------------------

(define (letters-in c bs)
  (define f (state-face (canvas-now c)))
  (or (decode bs (let ([page (code-page-of (face-charset f))]) (if (or (not page) (and (eq? page 'symbol) (not (font-sign (face-family f) #\A)))) 1252 page))) (bytes->string/latin-1 bs)))

(define-values (in-a-line above below) (values 0.87 0.9 0.21))      ; of a line's height the letters' size; of that how far it goes over and under what they stand on
(define (put-words! c x y s0 apart box ground? within?)
  (define now (canvas-now c))
  (define f (state-face now))
  (define m (matrix-of c))
  (define signs (for/list ([ch (in-string s0)]) (font-sign (face-family f) ch)))
  (define signs? (and (pair? signs) (ormap values signs)))
  (define s (list->string (for/list ([ch (in-string s0)] [sign (in-list signs)]) (cond [sign sign] [(place-in-font? ch) (integer->char (- (char->integer ch) #xF000))] [(char<? ch #\space) #\space] [else ch]))))
  (define height (face-height f))
  (define size (max 0.01 (min 5000.0 (fl (cond [(zero? height) 16] [(negative? height) (* (- height) (down-of m))] [else (* in-a-line height (down-of m))])))))
  (match-define (vector a b _ _ _ _) (state-world now))
  (define way (+ (radians->degrees (atan b (if (and (zero? a) (zero? b)) 1.0 a))) (* -1/10 (face-angle f))))
  (define dx (and apart (= (length apart) (string-length s)) (map (lambda (v) (fl (* v (across-of m)))) apart)))
  (define color (state-ink now))
  (define (piece-of s) (piece (string->immutable-string s) (if signs? '() (list (string->immutable-string (face-family f)))) size (if (zero? (face-weight f)) 400 (max 1 (min 1000 (face-weight f)))) (face-slanted? f) (face-underlined? f) color 0.0 0.0))
  (define wide (fl (if dx (apply + dx) (if (string=? s "") 0 (pieces-width (list (piece-of s)))))))
  (define align (state-align now))
  (define-values (px py) (if (bitwise-bit-set? align 0) (values (state-x now) (state-y now)) (values x y)))
  (define-values (X Y) (matrix-at m px py))
  (define anchor (case (bitwise-and align 6) [(2) 'end] [(6) 'middle] [else 'start]))
  (define left (case anchor [(end) (- wide)] [(middle) (/ wide -2)] [else 0.0]))
  (define base (fl (case (bitwise-and align 24) [(24) 0] [(8) (* -1 below size)] [else (* above size)])))
  (define turned (matrix-times (shift X Y) (turning way)))
  (define old-clip (state-clip now))
  (when (and box within?) (apply clip-to-box! c box))
  (when (and box ground? (state-ground now))
    (define steps (moved-steps m (apply box-of box)))
    (when (sane? steps) (settle! c) (add! c (list (fill (state-ground now) steps)))))
  (when (and (< (- reach) X reach) (< (- reach) Y reach) (regexp-match? #px"\\S" s))
    (settle! c)
    (count! c (+ 5 (* 5 (string-length s))))
    (when (and (state-ground? now) (not box))
      (add! c (list (fill (state-ground now) (moved-steps turned (box-of left (- base (* above size)) (+ left wide) (+ base (* below size))))))))
    (define (words-at s from room) (words turned (fl from) base 'start (fl (+ (* 1.04 room) (* 0.1 size))) (list (piece-of s))))      ; a little wider than it should be looks better than a smaller word
    (add! c
          (cond
            [(not dx) (list (words turned 0.0 base anchor #f (list (piece-of s))))]
            ;; As the letters of another font are not as wide, each word begins where it should, and so does a letter that is set far from the one before.
            [(or (face-underlined? f) (regexp-match? #px"[\u0590-\u08FF]" s)) (list (words-at s left wide))]
            [else
             (define places (let loop ([dx dx] [at left]) (cons at (if (null? dx) '() (loop (cdr dx) (+ at (car dx)))))))
             (define at (list->vector places))
             (define (far? i)
               (> (- (vector-ref at (add1 i)) (vector-ref at i)) (+ (* 0.35 size) (pieces-width (list (piece-of (string (string-ref s i))))))))
             (for*/list ([p (in-list (regexp-match-positions* #px"\\S+" s))]
                         [q (in-list (let loop ([from (car p)] [i (car p)])
                                       (cond [(= (add1 i) (cdr p)) (list (cons from (cdr p)))]
                                             [(far? i) (cons (cons from (add1 i)) (loop (add1 i) (add1 i)))]
                                             [else (loop from (add1 i))])))])
               (words-at (substring s (car q) (cdr q)) (vector-ref at (car q)) (max (* 0.3 size) (- (vector-ref at (cdr q)) (vector-ref at (car q))))))]))
    (when (face-struck? f)
      (add! c (list (fill color (moved-steps turned (box-of left (- base (* 0.3 size)) (+ left wide) (- base (* 0.25 size)))))))))
  (change! c (struct-copy state (canvas-now c) [clip old-clip]))
  (when (bitwise-bit-set? align 0)
    (define k (across-of m))
    (unless (zero? k) (change! c (struct-copy state (canvas-now c) [x (fl (+ px (/ wide k)))])))))
