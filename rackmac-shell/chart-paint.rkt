#lang racket/base
;; Draws a chart of rackmac-sheets/chart.rkt in a box: for a sheet's charts (sheets.rkt) and for those on slides. It needs no element and no theme, so it can
;; draw in a picture as well as in a window. The arithmetic of its axes is in rackmac-sheets/chart-scale.rkt.
(require racket/contract/base racket/list racket/match racket/math racket/string
         (only-in "../rally/rally/draw.rkt" call-with-clip call-with-transform draw-label! fill-path! fill-rect! fit-text font gfx? gfx-set-smoothing! path stroke-line! stroke-rect! text-size)
         "../rackmac-sheets/chart.rkt" "../rackmac-sheets/chart-scale.rkt" "../rackmac-sheets/number-format.rkt" "../rackmac-slides/outline.rkt")
(provide
 (contract-out
  ;; x, y, w, h: the box. unit: how much of what it is measured in makes a point, 1 on a slide. ground: what is behind a chart that does not say, or #f.
  ;; family: as font takes it, for the words.
  [paint-chart! (->* (gfx? chart? real? real? real? real?) (#:unit (>/c 0) #:ground (or/c #f string?) #:family any/c) void?)]))

(define leader-ink "#a6a6a6")
(define most-labels 200)         ; values written at points

;; One colour for a fill: a gradient's in its middle.
(define (plain fill [usual "#808080"])
  (cond [(string? fill) fill]
        [(and (pair? fill) (memq (car fill) '(linear radial))) (let ([stops (if (eq? (car fill) 'linear) (third fill) (second fill))]) (cdr (list-ref stops (quotient (length stops) 2))))]
        [else usual]))
(define (dark? color)
  (define digits (if (= (string-length color) 9) (substring color 3) (substring color 1)))
  (define (channel i) (string->number (substring digits i (+ i 2)) 16))
  (< (+ (* 299 (channel 0)) (* 587 (channel 2)) (* 114 (channel 4))) 140000))
(define (clear? color) (and (= (string-length color) 9) (string=? (substring color 1 3) "00")))

(struct box (x y w h) #:transparent)
(define (box-right b) (+ (box-x b) (box-w b)))
(define (box-bottom b) (+ (box-y b) (box-h b)))

(define (paint-chart! g c x y w h #:unit [unit 1] #:ground [ground #f] #:family [family 'sans-serif])
  (define behind (let ([f (chart-ground c)]) (cond [(eq? f 'none) #f] [f (plain f #f)] [else ground])))
  (when behind (fill-rect! g behind x y w h))
  (define size (* unit (chart-size c)))
  (define ink (or (chart-ink c) "#404040"))
  ;; how the words of a part of it are written: as the chart's, unless the file says more
  (define (pen-of l)
    (define f (font #:family family #:size (* unit (if l (lettering-size l) (chart-size c))) #:weight (if (and l (lettering-bold? l)) 'bold 'normal)))
    (define-values (_w line) (text-size "0" f))
    (pen f (or (and l (lettering-ink l)) ink) line))
  (define words (pen-of #f))
  (define pad (* 0.7 size))
  (define at (or (chart-places c) (places #f #f #f #f)))
  (define (part-of p) (match-let ([(list l t wide high) p]) (box (+ x (* l w)) (+ y (* t h)) (* wide w) (* high h))))
  (when (and (> w (* 4 pad)) (> h (* 4 pad)))
    (define inside (box (+ x pad) (+ y pad) (- w (* 2 pad)) (- h (* 2 pad))))
    (define big (if (chart-title-look c) (pen-of (chart-title-look c)) (pen-of (lettering #f (* 1.3 (chart-size c)) #f))))
    (define frame (chart-edge c))
    (when frame
      (define wide (* unit (max 0.5 (min 20 (vector-ref frame 0)))))
      (stroke-rect! g (plain (vector-ref frame 1)) wide (+ x (/ wide 2)) (+ y (/ wide 2)) (- w wide) (- h wide)))
    (define below (paint-title! g (chart-title c) inside (and (places-title at) (cons (+ x (* w (first (places-title at)))) (+ y (* h (second (places-title at)))))) big pad))
    (define plot (and (places-plot at) (part-of (places-plot at))))
    (define its-legend (and plot (places-legend at) (part-of (places-legend at))))
    (define small (pen-of (chart-legend-look c)))
    (define beside (if its-legend (begin (paint-placed-legend! g c its-legend small) below) (paint-legend! g c below small)))
    (define area (or plot beside))
    (when (and (> (box-w area) (* 2 size)) (> (box-h area) (* 2 size)))
      (gfx-set-smoothing! g 'smoothed)
      (if (eq? (group-kind (first (chart-groups c))) 'pie)
          (paint-pie! g c (first (chart-groups c)) area (if plot below area) (box x y w h) pen-of unit)
          (paint-axes! g c area (and plot (places-inner? at) (box x y w (- (if (and its-legend (>= (box-y its-legend) (box-bottom plot))) (box-y its-legend) (+ y h)) y))) pen-of size unit))
      (gfx-set-smoothing! g 'aligned))))

(struct pen (font ink line))      ; line: how high one is
(define (width-of s f) (let-values ([(w _h) (text-size s f)]) w))
(define (widest all f) (for/fold ([m 0]) ([s all]) (max m (width-of s f))))
(define (centred! g s x y room f ink) (let ([t (fit-text s room f)]) (draw-label! g t (- x (/ (width-of t f) 2)) y f ink)))

;; Each line in the middle at x, no more than most of them; gives how high they are.
(define (lines! g s x y room most f line ink)
  (define all (wrapped s room (lambda (t) (width-of t f))))
  (define shown (if (> (length all) most) (append (take all (sub1 most)) (list (string-join (drop all (sub1 most))))) all))
  (for ([l (in-list shown)] [i (in-naturals)]) (centred! g l x (+ y (* i line)) room f ink))
  (* line (length shown)))

;; Words turned by so many degrees clockwise, below y: they end at x, or begin there where they go down. room: how long they may be.
(define (turned! g s x y room turn f line ink)
  (define t (fit-text s room f))
  (unless (string=? t "")
    (define down (+ y (* (/ line 2) (max 0 (cos (degrees->radians turn))))))      ; so that the upper corner is at y
    (call-with-transform g x down #:rotate turn
      (lambda () (draw-label! g t (if (negative? turn) (- x (width-of t f)) x) (- down (/ line 2)) f ink)))))

;; at: where its top left is, or #f for the middle above the rest.
(define (paint-title! g title b at its pad)
  (match-define (pen f ink line) its)
  (cond
    [title
     (define wide (let ([room (if at (- (box-right b) (car at)) (box-w b))]) (max line room)))
     (define half (if at (/ (apply max 0 (map (lambda (l) (min wide (width-of l f))) (wrapped title wide (lambda (t) (width-of t f))))) 2) (/ (box-w b) 2)))
     (define high (lines! g title (+ (if at (car at) (box-x b)) half) (if at (cdr at) (box-y b)) wide (max 1 (min 4 (exact-floor (/ (box-h b) 3 line)))) f line ink))
     (box (box-x b) (+ (box-y b) high (/ pad 2)) (box-w b) (- (box-h b) high (/ pad 2)))]
    [else b]))

;; ---- the legend -------------------------------------------------------------------------------------

;; What stands for a pie's slice or a series: sign is 'square, 'dot, or 'line, and 'dotted-line for one with marks.
(struct entry (words color sign) #:transparent)
(define (legend-entries c)
  (for/list ([e (in-list (all-entries c))] [i (in-naturals)] #:unless (memv i (chart-unlisted c))) e))
(define (all-entries c)
  (define g (first (chart-groups c)))
  (if (eq? (group-kind g) 'pie)
      (let ([s (and (pair? (group-series g)) (first (group-series g)))])
        (for/list ([i (in-range (if s (vector-length (series-values s)) 0))]) (entry (category c i) (part-color s i) 'square)))
      (for*/list ([g (in-list (chart-groups c))] [s (in-list (group-series g))]) (entry (series-name s) (series-color g s) (sign-of g s)))))
(define (category c i) (if (< i (vector-length (chart-categories c))) (vector-ref (chart-categories c) i) (number->string (add1 i))))
(define (part-color s i) (plain (hash-ref (series-parts s) i (series-fill s))))
(define (series-color g s)
  (cond [(memq (group-kind g) '(bar area)) (plain (series-fill s))] [(series-line s) => (lambda (l) (plain (vector-ref l 1)))] [else (plain (series-mark-fill s))]))

(define (sign-of g s)
  (cond [(memq (group-kind g) '(bar area)) 'square] [(and (series-line s) (series-mark? s)) 'dotted-line] [(series-line s) 'line] [else 'dot]))
(define (sign-wide e line) (* line (if (memq (entry-sign e) '(line dotted-line)) 1.5 0.6)))
(define (entry-wide e its) (+ (sign-wide e (pen-line its)) (* 0.4 (pen-line its)) 1 (width-of (entry-words e) (pen-font its))))

;; Entries in rows, each with as many as fit.
(define (in-rows all wide room between)
  (for/fold ([rows '()] [now '()] [used 0] #:result (reverse (if (null? now) rows (cons (reverse now) rows)))) ([e (in-list all)])
    (define its (wide e))
    (if (and (pair? now) (> (+ used between its) room)) (values (cons (reverse now) rows) (list e) its) (values rows (cons e now) (+ used (if (null? now) 0 between) its)))))
;; wide: for its sign and its words. signs: how wide a sign's place is.
(define (legend-entry! g e x y wide its [signs (sign-wide e (pen-line its))])
  (match-define (pen f ink line) its)
  (match-define (entry words color sign) e)
  (define middle (+ y (/ line 2)))
  (define size (* 0.6 line))
  (when (memq sign '(line dotted-line)) (stroke-line! g color (* 0.15 line) x middle (+ x signs) middle))
  (when (memq sign '(dot dotted-line)) (fill-path! g color (path (slice 0 (* 0.24 line) 0 1)) (+ x (/ signs 2)) middle))
  (when (eq? sign 'square) (fill-rect! g color (+ x (/ (- signs size) 2)) (- middle (/ size 2)) size size))
  (define gap (* 0.4 line))
  (draw-label! g (fit-text words (max 1 (- wide signs gap)) f) (+ x signs gap) y f ink))
(define (widest-sign all line) (apply max (* 0.6 line) (map (lambda (e) (sign-wide e line)) all)))
;; Where the file puts it: in rows that fill its box.
(define (paint-placed-legend! g c b its)
  (define line (pen-line its))
  (define all (if (chart-legend c) (legend-entries c) '()))
  (define (wide e) (min (box-w b) (entry-wide e its)))
  (define rows (in-rows all wide (box-w b) line))
  (define step (if (null? rows) line (max line (/ (box-h b) (length rows)))))
  (define alone? (andmap (lambda (row) (null? (cdr row))) rows))      ; below each other, they begin at one place
  (define widest-row (apply max 0 (map (lambda (row) (apply + (map wide row))) rows)))
  (for ([row (in-list rows)] [i (in-naturals)] #:when (<= (* line (add1 i)) (+ (box-h b) line)))
    (define spare (/ (- (box-w b) (if alone? widest-row (apply + (map wide row)))) (add1 (length row))))
    (for/fold ([x (+ (box-x b) spare)]) ([e (in-list row)])
      (legend-entry! g e x (+ (box-y b) (* i step) (/ (- step line) 2)) (wide e) its)
      (+ x (wide e) spare))))

;; Gives what is left of the box.
(define (paint-legend! g c b its)
  (match-define (pen f _ink line) its)
  (define at (chart-legend c))
  (define all (if at (legend-entries c) '()))
  (define size (/ line 1.2))
  (define signs (widest-sign all line))
  (cond
    [(null? all) b]
    [(memq at '(left right))
     (define wide (+ signs (* 0.4 line) (min (* 0.35 (box-w b)) (+ 1 (widest (map entry-words all) f)))))
     (define fits (max 1 (quotient (exact-floor (box-h b)) (exact-ceiling (* 1.2 line)))))
     (define shown (if (> (length all) fits) (take all fits) all))
     (define x (if (eq? at 'left) (box-x b) (- (box-right b) wide)))
     (define top (+ (box-y b) (/ (- (box-h b) (* 1.2 line (length shown))) 2)))
     (for ([e (in-list shown)] [i (in-naturals)]) (legend-entry! g e x (+ top (* 1.2 line i)) wide its signs))
     (box (if (eq? at 'left) (+ (box-x b) wide size) (box-x b)) (box-y b) (- (box-w b) wide size) (box-h b))]
    [else
     (define between (* 1.2 size))
     (define (wide e) (min (box-w b) (entry-wide e its)))
     ;; rows of entries, each as many as fit; no more than a third of the box
     (define rows (in-rows all wide (box-w b) between))
     (define fits (max 1 (exact-floor (/ (box-h b) 3 1.2 line))))
     (define shown (if (> (length rows) fits) (take rows fits) rows))
     (define high (* 1.2 line (length shown)))
     (define top (if (eq? at 'top) (box-y b) (- (box-bottom b) high)))
     (for ([row (in-list shown)] [i (in-naturals)])
       (define whole (+ (apply + (map wide row)) (* between (sub1 (length row)))))
       (for/fold ([x (+ (box-x b) (/ (- (box-w b) whole) 2))]) ([e (in-list row)])
         (legend-entry! g e x (+ top (* 1.2 line i)) (wide e) its)
         (+ x (wide e) between)))
     (box (box-x b) (if (eq? at 'top) (+ top high (/ size 2)) (box-y b)) (box-w b) (- (box-h b) high (/ size 2)))]))

;; ---- pies -------------------------------------------------------------------------------------------

(define percent-format (saying-percent usual-saying))
(define (shown v format) (let-values ([(s _color) (format-number format v)]) (string-trim s)))
(define (words-at c s i v share [between ", "])
  (string-join
   (for/list ([what (in-list (series-said s))] #:unless (and (eq? what 'percent) (not share)))
     (case what [(series) (series-name s)] [(category) (category c i)] [(value) (shown v (series-format s))] [else (shown share (saying-percent (series-said-how s)))]))
   between))

;; b: the room for the pie. whole: that for its labels, which may stand beside b.
;; chart: all of it, from which the file measures where a label stands.
(define (paint-pie! g c its b whole chart pen-of unit)
  (define all (if (> (group-hole its) 0) (group-series its) (take (group-series its) (min 1 (length (group-series its))))))
  (define-values (cx cy) (values (+ (box-x b) (/ (box-w b) 2)) (+ (box-y b) (/ (box-h b) 2))))
  (define parts (append* (for/list ([s (in-list all)] [k (in-naturals)]) (slices c its s k (pen-of (series-said-look s)) unit))))
  (define apart (for/fold ([m 0]) ([p (in-list parts)]) (max m (part-apart p))))
  (define most (/ (* 1/2 (min (box-w b) (box-h b))) (+ 1 apart)))
  ;; smaller where labels need the room beside it, unless the file says how large it is
  (define radius
    (let* ([largest (* most (if (ormap (lambda (p) (part-said p)) parts) 0.86 0.98))]
           [needs (for/fold ([m 0]) ([p (in-list parts)] #:when (and (part-said p) (not (part-place p)) (not (fits-inside? p largest (length all) (group-hole its))))) (max m (widest (lines-of (part-said p)) (pen-font (part-pen p)))))])
      (cond [(= needs 0) largest] [(eq? b whole) (max (* 0.4 most) (min largest (/ (- (/ (box-w b) 2) (min needs (* 0.3 (box-w b)))) (+ 1.1 apart))))] [else largest])))
  (define hole (* radius (group-hole its)))
  (define ring (/ (- radius hole) (max 1 (length all))))
  (define (ends p) (values (+ hole (* (part-ring p) ring)) (+ hole (* (add1 (part-ring p)) ring))))
  (define (middle p) (let-values ([(dx dy) (around (/ (+ (part-from p) (part-to p)) 2))]) (values dx dy (+ cx (* dx radius (part-apart p))) (+ cy (* dy radius (part-apart p))))))
  (for ([p (in-list parts)])
    (define-values (inner outer) (ends p))
    (define-values (_dx _dy x y) (middle p))
    (fill-path! g (part-ink p) (path (slice inner outer (part-from p) (part-to p))) x y)
    (define edge (part-edge p))
    (when edge
      (define round-it (line-steps (slice inner outer (part-from p) (part-to p)) (vector-ref edge 0)))
      (when (pair? round-it) (fill-path! g (plain (vector-ref edge 1)) (path round-it) x y)))
    (when (and (not edge) (< (- (part-to p) (part-from p)) 1) (= apart 0))
      (define-values (dx dy) (around (part-from p)))
      (stroke-line! g "#ffffff" (max 0.75 (/ radius 120)) (+ cx (* inner dx)) (+ cy (* inner dy)) (+ cx (* outer dx)) (+ cy (* outer dy)))))
  (define-values (placed free) (partition part-place (filter part-said parts)))
  (define-values (within beside) (partition (lambda (p) (fits-inside? p radius (length all) (group-hole its))) free))
  (for ([p (in-list within)])
    (match-define (pen f _ink line) (part-pen p))
    (define-values (inner outer) (ends p))
    (define-values (dx dy x y) (middle p))
    (define far (label-far inner outer))
    (define all (lines-of (part-said p)))
    (for ([t (in-list all)] [i (in-naturals)])
      (draw-label! g t (- (+ x (* far dx)) (/ (width-of t f) 2)) (+ y (* far dy) (* line (- i (/ (length all) 2)))) f (or (part-own-ink p) (if (dark? (part-ink p)) "#ffffff" "#000000")))))
  (for ([p (in-list placed)]) (placed-label! g p cx cy radius chart middle))
  (define shown (filter (lambda (p) (> (- (part-to p) (part-from p)) 0.01)) beside))
  (define (side-of p) (let-values ([(dx _dy _x _y) (middle p)]) (>= dx 0)))
  (for ([right? '(#t #f)])
    (side-labels! g (filter (lambda (p) (eq? right? (side-of p))) shown) right? cx cy (* radius (+ 1 apart)) whole middle)))

;; One slice. from, to: in turns. ring: which series it is of, from the middle. said: its words, or #f. own-ink: of the words, where the file gives one.
;; place: where the file puts the words, or #f. edge: (vector width colour) of the line round it, or #f.
(struct part (from to ring ink apart said pen own-ink place edge) #:transparent)
(define (slices c its s k its-pen unit)
  (define how (series-said-how s))
  (define edge (let ([l (series-line s)]) (and l (vector (* unit (max 0.5 (min 20 (vector-ref l 0)))) (vector-ref l 1)))))
  ;; a value below zero counts as if it were above, as in Excel
  (define values-now (for/list ([v (in-vector (series-values s))]) (abs (or v 0))))
  (define whole (apply + values-now))
  (define-values (made _to)
    (for/fold ([made '()] [from (/ (group-turn its) 360)]) ([v (in-list values-now)] [i (in-naturals)] #:when (> v 0))
      (define share (/ v whole))
      (define said (words-at c s i (vector-ref (series-values s) i) (exact->inexact share) (saying-between how)))
      (values (cons (part from (+ from share) k (part-color s i) (hash-ref (series-apart s) i 0) (and (not (string=? said "")) said) its-pen
                          (and (series-said-look s) (lettering-ink (series-said-look s)))
                          (hash-ref (saying-places how) i #f) edge)
                    made)
              (+ from share))))
  (reverse made))
;; The lines that the file itself makes of a label.
(define (lines-of said) (string-split said "\n"))
(define (label-lines said room f) (append-map (lambda (l) (wrapped l room (lambda (t) (width-of t f)))) (lines-of said)))
(define (label-far inner outer) (if (> inner 0) (/ (+ inner outer) 2) (* 0.68 outer)))
(define (fits-inside? p radius count hole)
  (define ring (/ (* radius (- 1 hole)) count))
  (define inner (+ (* radius hole) (* (part-ring p) ring)))
  (< (widest (lines-of (part-said p)) (pen-font (part-pen p))) (* 1.1 (label-far inner (+ inner ring)) (min 1 (* 2 pi (- (part-to p) (part-from p)))))))

;; A label where the file puts it, but not out of the chart, with a line from its slice where it stands away from it.
(define (placed-label! g p cx cy radius chart middle)
  (match-define (pen f ink line) (part-pen p))
  (define all (label-lines (part-said p) (* 0.27 (box-w chart)) f))
  (define-values (wide high) (values (min (box-w chart) (widest all f)) (* line (length all))))
  (define x (max (box-x chart) (min (+ (box-x chart) (* (car (part-place p)) (box-w chart))) (- (box-right chart) wide (* 0.3 line)))))
  (define y (max (box-y chart) (min (+ (box-y chart) (* (cdr (part-place p)) (box-h chart))) (- (box-bottom chart) high))))
  (define-values (dx dy sx sy) (middle p))
  (define-values (from-x from-y) (values (+ sx (* dx radius)) (+ sy (* dy radius))))
  (define-values (to-x to-y) (values (max x (min from-x (+ x wide))) (max y (min from-y (+ y high)))))
  (when (> (sqrt (+ (expt (- to-x from-x) 2) (expt (- to-y from-y) 2))) line)
    (stroke-line! g leader-ink (max 0.75 (/ line 16)) from-x from-y to-x to-y))
  (for ([t (in-list all)] [i (in-naturals)]) (centred! g t (+ x (/ wide 2)) (+ y (* i line)) (+ wide 1) f (or (part-own-ink p) ink))))

;; The labels at one side of a pie, each beside its slice, in lines, and none over another: those that meet move down, and up again where the room ends.
;; A line leads to one that had to move.
(define (side-labels! g parts right? cx cy radius room middle)
  (struct beside (part lines wide high y wanted) #:transparent)
  (define-values (top bottom) (values (box-y room) (box-bottom room)))
  (define (reach y) (let ([d (- y cy)]) (if (< (abs d) radius) (sqrt (- (* radius radius) (* d d))) 0)))      ; how wide the pie is at a height
  (define placed
    (for/list ([p (in-list parts)])
      (match-define (pen f _ line) (part-pen p))
      (define-values (dx dy _x _y) (middle p))
      (define space (max (* 4 line) (- (if right? (- (box-right room) cx) (- cx (box-x room))) (* radius (abs dx)) line)))
      (define all (label-lines (part-said p) (min space (* 0.45 (box-w room))) f))
      (define high (* line (length all)))
      (define y (- (+ cy (* dy (+ radius (* 0.4 line)))) (* high (/ (- 1 dy) 2))))      ; above the pie it ends there, and below it begins
      (beside p all (widest all f) high y y)))
  (define down
    (for/fold ([done '()] [from top] #:result done) ([l (in-list (sort placed < #:key beside-y))])
      (define y (max from (beside-y l)))
      (values (cons (struct-copy beside l [y y]) done) (+ y (beside-high l)))))
  ;; from the last one up
  (define settled
    (for/fold ([done '()] [to bottom] #:result done) ([l (in-list down)])
      (define y (min (beside-y l) (- to (beside-high l))))
      (values (cons (struct-copy beside l [y y]) done) y)))
  (for ([l (in-list settled)] #:when (>= (beside-y l) (- top 1)))
    (match-define (beside p all wide high y wanted) l)
    (match-define (pen f ink line) (part-pen p))
    (define nearest (max y (min (+ y high) cy)))
    (define far (min (+ (reach nearest) (* 0.5 line)) (- (if right? (- (box-right room) cx) (- cx (box-x room))) wide)))
    (define x (if right? (+ cx far) (- cx far wide)))
    (when (> (abs (- y wanted)) (* 0.8 line))
      (define-values (dx dy _x _y) (middle p))
      (stroke-line! g leader-ink (max 0.75 (/ line 16)) (+ cx (* dx radius)) (+ cy (* dy radius)) (if right? (- x (* 0.2 line)) (+ x wide (* 0.2 line))) (+ y (/ high 2))))
    (for ([t (in-list all)] [i (in-naturals)])
      (define shown (fit-text t (max 1 (if right? (- (box-right room) x) wide)) f))
      (draw-label! g shown (if right? x (- (+ x wide) (width-of shown f))) (+ y (* i line)) f (or (part-own-ink p) ink)))))
;; Parts of a turn, from the top on to the right.
(define (around part) (let ([a (* 2 pi part)]) (values (sin a) (- (cos a)))))
(define (slice inner outer from to)
  (define n (max 2 (exact-ceiling (* 120 (- to from)))))
  (define (arc r from to) (for/list ([i (in-range (add1 n))]) (let-values ([(dx dy) (around (+ from (* (/ i n) (- to from))))]) (list 'line (* r dx) (* r dy)))))
  (define steps (append (arc outer from to) (if (> inner 0) (arc inner to from) (list (list 'line 0 0)))))
  (append (list (cons 'move (cdr (first steps)))) (rest steps) '((close))))

;; ---- axes -------------------------------------------------------------------------------------------

(define no-axis (axis #f #f #t #f #f #f #f #f #f #f #f #f #f #f #t #f))

;; b: the room for it with its words. whole: #f, or the chart as far down as its legend, when b is the plot alone and the words go round it.
(define (paint-axes! g c b whole pen-of size unit)
  (match-define (pen f ink line) (pen-of #f))
  (define groups (chart-groups c))
  (define sideways? (group-sideways? (first groups)))
  (define scatter? (eq? (group-kind (first groups)) 'scatter))
  (define count (max 1 (vector-length (chart-categories c)) (for*/fold ([n 0]) ([g (in-list groups)] [s (in-list (group-series g))]) (max n (vector-length (series-values s))))))
  (define rows (for/list ([g (in-list groups)]) (stack-values (map (lambda (s) (filled s (if (eq? (group-kind g) 'area) 'zero (chart-blanks c)) count)) (group-series g)) (group-stacked g))))
  (define to-ends? (and (> count 1) (andmap group-to-ends? groups)))
  (define across (or (group-across (first groups)) no-axis))
  (define (labels? a) (and (not (axis-hidden? a)) (axis-labels? a)))
  (define (title-pen a) (pen-of (axis-title-look a)))
  (define-values (long high) (if sideways? (values (box-h b) (box-w b)) (values (box-w b) (box-h b))))

  ;; the axis of the values, and a second one
  (define (up-axis second?)
    (define mine (for/list ([g (in-list groups)] [r (in-list rows)] #:when (eq? second? (group-second? g))) (cons g r)))
    (and (pair? mine)
         (let* ([a (or (group-up (car (first mine))) no-axis)]
                [all (for*/list ([m (in-list mine)] [r (in-list (cdr m))] [v (in-vector r)] #:when v) (cdr v))]
                [percent? (for/or ([m (in-list mine)]) (eq? (group-stacked (car m)) 'percent))]
                [its (scale-for a (if (null? all) '(0) all) (exact-floor (/ high (* (if sideways? 5 2.2) (pen-line (pen-of (axis-look a)))))) (for/or ([m (in-list mine)]) (memq (group-kind (car m)) '(area)) #t) percent? #:under? (not scatter?))]
                [format (or (axis-format a) (if percent? percent-format (let ([s (append-map (lambda (m) (group-series (car m))) mine)]) (if (null? s) general-format (series-format (first s))))))])
           (list a its (for/list ([t (in-list (scale-ticks its))]) (shown t format))))))
  (define up (or (up-axis #f) (up-axis #t)))
  (define second (and (up-axis #f) (up-axis #t)))
  (define-values (up-a up-scale up-words) (apply values up))
  (define-values (across-pen up-pen) (values (pen-of (axis-look across)) (pen-of (axis-look up-a))))
  (define second-pen (and second (pen-of (axis-look (first second)))))

  ;; that of the categories, or of the x values
  (define x-scale
    (and scatter?
         (let ([all (for*/list ([g (in-list groups)] [s (in-list (group-series g))] #:when (series-xs s) [x (in-vector (series-xs s))] #:when x) x)])
           (scale-for across (if (null? all) '(0) all) (exact-floor (/ long (* 5 (pen-line (pen-of (axis-look across)))))) #f #f))))
  (define across-words
    (if scatter? (for/list ([t (in-list (scale-ticks x-scale))]) (shown t (or (axis-format across) general-format))) (for/list ([i (in-range count)]) (category c i))))

  ;; the room of the words round the plot
  (define gap (* 0.5 size))
  (define-values (left-a left-words bottom-a) (if sideways? (values across across-words up-a) (values up-a up-words across)))
  (define-values (left-pen bottom-pen) (if sideways? (values across-pen up-pen) (values up-pen across-pen)))
  ;; the name of an upright axis, read from below beside its words, or level above it
  (define left-title (axis-title left-a))
  (define turned-name? (and left-title (axis-title-turned? left-a)))
  (define left-title-pen (title-pen left-a))
  (define left-words-room
    (cond [(labels? left-a) (+ gap (min (* 0.35 (box-w b)) (widest (if (> (length left-words) 300) (take left-words 300) left-words) (pen-font left-pen))))]
          [else 0]))
  (define usual-left (if whole (- (box-x b) (box-x whole)) (+ left-words-room (if turned-name? (* 1.3 (pen-line left-title-pen)) 0))))
  (define right-title (and second (not sideways?) (axis-title (first second))))
  (define right-words-room (if (and second (not sideways?) (labels? (first second))) (+ gap (widest (third second) (pen-font second-pen))) (* 0.5 size)))
  (define usual-right (+ right-words-room (if right-title (* 1.3 (pen-line (title-pen (first second)))) 0)))
  (define edges (or whole b))
  (define top-title (and (not turned-name?) left-title))
  (define top-room (+ (/ line 2) (if top-title (* 1.3 (pen-line left-title-pen)) 0)))
  (define bottom-title (axis-title bottom-a))
  (define bottom-title-pen (title-pen bottom-a))
  ;; the words of categories below the plot may take more than a line, or be turned
  (define (plan-within left right)
    (define wide (if whole (box-w b) (- (box-w b) left right)))
    (plan-labels (for/vector #:length count ([w (in-list across-words)]) w) (max 1/100 (/ wide (if to-ends? (sub1 count) count))) (pen-line bottom-pen)
                 (if whole (max (pen-line bottom-pen) (- (box-bottom whole) (box-bottom b) gap)) (* 0.4 (box-h b)))
                 (lambda (s) (width-of s (pen-font bottom-pen))) #:asked (axis-turn bottom-a) #:every (axis-every bottom-a)))
  (define usual-plan (and (not sideways?) (not scatter?) (labels? bottom-a) (plan-within usual-left usual-right)))
  ;; slanted words reach out beside the plot, those of the first category at the left or those of the last at the right
  (define reach
    (cond
      [(and usual-plan (not whole) (not (zero? (label-plan-turn usual-plan))))
       (define s (list-ref across-words (if (eq? (negative? (label-plan-turn usual-plan)) (axis-backwards? across)) (sub1 count) 0)))
       (define its (label-plan-aside usual-plan (min (width-of s (pen-font bottom-pen)) (label-plan-room usual-plan (pen-line bottom-pen)))))
       (min (* 0.3 (box-w b)) (- its (if to-ends? 0 (/ (- (box-w b) usual-left usual-right) count 2))))]
      [else 0]))
  (define-values (left-room right-room)
    (if (and usual-plan (positive? (label-plan-turn usual-plan))) (values usual-left (max usual-right reach)) (values (max usual-left reach) usual-right)))
  (define plan (if (and (= left-room usual-left) (= right-room usual-right)) usual-plan (plan-within left-room right-room)))
  (define bottom-room (+ (cond [plan (+ gap (label-plan-high plan))] [(labels? bottom-a) (+ gap (pen-line bottom-pen))] [else (/ line 2)]) (if bottom-title (* 1.3 (pen-line bottom-title-pen)) 0)))
  (define plot (if whole b (box (+ (box-x b) left-room) (+ (box-y b) top-room) (- (box-w b) left-room right-room) (- (box-h b) top-room bottom-room))))
  (when (and (> (box-w plot) size) (> (box-h plot) size))
    ;; a point by its parts along the two axes, each from 0 to 1
    (define (at a u) (if sideways? (cons (+ (box-x plot) (* u (box-w plot))) (- (box-bottom plot) (* a (box-h plot)))) (cons (+ (box-x plot) (* a (box-w plot))) (- (box-bottom plot) (* u (box-h plot))))))
    (when (and (chart-wall c) (not (eq? (chart-wall c) 'none))) (fill-rect! g (plain (chart-wall c)) (box-x plot) (box-y plot) (box-w plot) (box-h plot)))
    (define (rule! color a0 u0 a1 u1) (let ([p (at a0 u0)] [q (at a1 u1)]) (stroke-line! g color (max 0.75 (* 0.75 unit)) (car p) (cdr p) (car q) (cdr q))))
    (define (place-of i) (let ([p (if to-ends? (/ i (sub1 count)) (/ (+ i 1/2) count))]) (if (axis-backwards? across) (- 1 p) p)))

    (when top-title
      (match-define (pen f ink line) left-title-pen)
      (draw-label! g (fit-text top-title (box-w edges) f) (box-x edges) (if whole (- (box-y b) (* 1.3 line)) (box-y b)) f ink))
    ;; in the middle of the plot's height, where there is room for one
    (define (name! title x its)
      (match-define (pen f ink line) its)
      (turned! g title x (+ (box-y plot) (/ (- (box-h plot) (min (box-h plot) (width-of title f))) 2)) (box-h plot) -90 f line ink))
    (when turned-name?
      (define half (* 0.5 (pen-line left-title-pen)))
      (name! left-title (if whole (max (+ (box-x whole) half) (- (box-x plot) left-words-room (* 1.6 half))) (+ (box-x edges) half)) left-title-pen))
    (when right-title (name! right-title (min (- (box-right edges) (* 0.5 (pen-line (title-pen (first second))))) (+ (box-right plot) right-words-room (* 0.8 (pen-line (title-pen (first second)))))) (title-pen (first second))))
    (when bottom-title
      (match-define (pen f ink line) bottom-title-pen)
      (centred! g bottom-title (+ (box-x plot) (/ (box-w plot) 2)) (- (box-bottom edges) line) (box-w plot) f ink))
    (gfx-set-smoothing! g 'aligned)
    (when (axis-grid up-a) (for ([t (in-list (scale-ticks up-scale))]) (let ([u (scale-part up-scale t)]) (rule! (axis-grid up-a) 0 u 1 u))))
    (when (axis-grid across)
      (for ([a (in-list (if scatter? (map (lambda (t) (scale-part x-scale t)) (scale-ticks x-scale)) (for/list ([i (in-range (add1 (min count 500)))]) (/ i (min count 500)))))])
        (rule! (axis-grid across) a 0 a 1)))
    (gfx-set-smoothing! g 'smoothed)

    (define (paint-groups! kinds)
      (call-with-clip g (- (box-x plot) (* 3 unit)) (- (box-y plot) (* 3 unit)) (+ (box-w plot) (* 6 unit)) (+ (box-h plot) (* 6 unit))
        (lambda ()
          (for ([its (in-list groups)] [r (in-list rows)] #:when (memq (group-kind its) kinds))
            (define scale (if (and second (group-second? its)) (second-scale second) up-scale))
            (case (group-kind its)
              [(bar) (paint-bars! g its r scale count across at unit)]
              [(area) (paint-areas! g its r scale place-of at unit)]
              [else (paint-lines! g c its r scale x-scale place-of at unit)])))))
    ;; the axes stand before bars and areas, and behind lines and points
    (paint-groups! '(area))
    (paint-groups! '(bar))
    (gfx-set-smoothing! g 'aligned)
    (define zero (max 0 (min 1 (scale-part up-scale 0))))
    (define (line-of a) (and (not (axis-hidden? a)) (axis-line a)))
    (define beginning (if (axis-backwards? across) 1 0))
    (when (line-of across) (rule! (line-of across) 0 zero 1 zero))
    (when (line-of up-a) (rule! (line-of up-a) beginning 0 beginning 1))
    (when (and second (line-of (first second))) (rule! (line-of (first second)) (- 1 beginning) 0 (- 1 beginning) 1))
    (gfx-set-smoothing! g 'smoothed)
    (paint-groups! '(line scatter))

    (for ([its (in-list groups)] [r (in-list rows)]) (paint-said! g c its r (if (and second (group-second? its)) (second-scale second) up-scale) x-scale count across place-of at pen-of))

    ;; the words along the axes: as many as there is room for
    (define (category-words!)
      (match-define (label-plan turn each high) plan)
      (match-define (pen f ink line) bottom-pen)
      (define y (+ (box-bottom plot) gap))
      (define room (- (* each (/ (box-w plot) count)) (/ line 2)))
      (for/fold ([taken (- (box-x edges) gap)] #:result (void)) ([i (in-list (let ([shown (range 0 count each)]) (if (axis-backwards? across) (reverse shown) shown)))])
        (define s (category c i))
        (define x (car (at (place-of i) 0)))
        (cond
          [(not (zero? turn))
           (define beside (if (negative? turn) (- x (box-x edges)) (- (box-right edges) x)))
           (define aside (label-plan-aside plan 1))
           (turned! g s x y (min (label-plan-room plan line) (if (> aside 0) (max 0 (/ beside aside)) +inf.0)) turn f line ink)
           taken]
          [else
           ;; one at an end is moved in, and left out where that puts it on the one before it
           (define half (/ (min room (apply max 0 (map (lambda (l) (width-of l f)) (wrapped s room (lambda (t) (width-of t f)))))) 2))
           (define middle (max (+ (box-x edges) half) (min x (- (box-right edges) half))))
           (cond [(< (- middle half) (+ taken (/ gap 2))) taken]
                 [else (lines! g s middle y room (max 1 (exact-round (/ high line))) f line ink) (+ middle half)])])))
    (define (along-bottom! places all its)
      (match-define (pen f ink line) its)
      (define size (/ line 1.2))
      (define-values (n wide) (values (length places) (if (null? all) 0 (min (* 9 size) (widest (if (> (length all) 300) (take all 300) all) f)))))
      (define step (/ (box-w plot) (max 1 n)))
      (define each (max 1 (exact-ceiling (/ (+ wide gap) step))))
      (for ([p (in-list places)] [s (in-list all)] [i (in-naturals)] #:when (zero? (modulo i each)))
        (centred! g s (car (if sideways? (at 0 p) (at p 0))) (+ (box-bottom plot) gap) (max size (- (* each step) gap)) f ink)))
    (define (up-side! places all right? its)
      (match-define (pen f ink line) its)
      (define each (max 1 (exact-ceiling (/ (* 1.1 line) (/ (box-h plot) (max 1 (length places)))))))
      (for ([p (in-list places)] [s (in-list all)] [i (in-naturals)] #:when (zero? (modulo i each)))
        (define t (if right? s (fit-text s (max 1 (- left-room gap)) f)))
        (draw-label! g t (if right? (+ (box-right plot) gap) (- (box-x plot) gap (width-of t f))) (- (cdr (if sideways? (at p 0) (at 0 p))) (/ line 2)) f ink)))
    (define (parts-of scale) (map (lambda (t) (scale-part scale t)) (scale-ticks scale)))
    (define across-places (if scatter? (parts-of x-scale) (for/list ([i (in-range count)]) (place-of i))))
    (if plan (category-words!) (when (labels? across) ((if sideways? (lambda (p a) (up-side! p a #f across-pen)) (lambda (p a) (along-bottom! p a across-pen))) across-places across-words)))
    (when (labels? up-a) (if sideways? (along-bottom! (parts-of up-scale) up-words up-pen) (up-side! (parts-of up-scale) up-words #f up-pen)))
    (when (and second (not sideways?) (labels? (first second))) (up-side! (parts-of (second-scale second)) (third second) #t second-pen))))
(define (second-scale s) (cadr s))

;; count: how many categories there are, of which a series may have fewer.
(define (filled s blanks count)
  (define all (series-values s))
  (if (eq? blanks 'zero) (for/vector #:length count ([i (in-range count)]) (or (and (< i (vector-length all)) (vector-ref all i)) 0)) all))
(define (scale-for a all lines zero? percent? #:under? [under? #f])
  (define-values (least most) (values (apply min all) (apply max all)))
  (make-scale least (if percent? (max most (if (< least 0) 0 1)) most) (max 1 (min 10 lines)) #:zero? zero? #:under? under? #:log (axis-log a) #:backwards? (axis-backwards? a) #:step (axis-step a)
              #:low (or (axis-low a) (and percent? (if (< least 0) -1 0))) #:high (or (axis-high a) (and percent? 1))))

;; Where the bar of a series is along the axis, from and to.
(define ((bar-places its count across) i k)
  (define n (if (group-stacked its) 1 (max 1 (length (group-series its)))))
  (define overlap (if (group-stacked its) 0 (group-overlap its)))
  (define wide (/ 1 count (+ (- n (* (sub1 n) overlap)) (group-gap its))))
  (define from (+ (/ i count) (* wide (+ (/ (group-gap its) 2) (* (if (group-stacked its) 0 k) (- 1 overlap))))))
  (if (axis-backwards? across) (values (- 1 from wide) (- 1 from)) (values from (+ from wide))))
(define (inside v) (max 0 (min 1 v)))

(define (paint-bars! g its rows scale count across at unit)
  (define places (bar-places its count across))
  (for ([s (in-list (group-series its))] [r (in-list rows)] [k (in-naturals)])
    (for ([v (in-vector r)] [i (in-naturals)] #:when v)
      (define-values (a0 a1) (places i k))
      (define-values (p q) (values (at a0 (inside (scale-part scale (car v)))) (at a1 (inside (scale-part scale (cdr v))))))
      (define color (part-color s i))
      (define-values (w h) (values (abs (- (car q) (car p))) (abs (- (cdr q) (cdr p)))))
      (unless (or (eq? (hash-ref (series-parts s) i (series-fill s)) 'none) (clear? color) (= w 0) (= h 0))
        (define-values (x y) (values (min (car p) (car q)) (min (cdr p) (cdr q))))
        (fill-rect! g color x y w h)
        (define l (series-line s))
        (when l (stroke-rect! g (plain (vector-ref l 1)) (min (/ w 2) (* unit (max 0.5 (min 20 (vector-ref l 0))))) x y w h))))))

;; Each from the row that it stands on up to its own, the first one at the back.
(define (paint-areas! g its rows scale place-of at unit)
  (for ([s (in-list (group-series its))] [r (in-list rows)] #:when (> (vector-length r) 1))
    (define (edge end) (for/list ([v (in-vector r)] [i (in-naturals)]) (at (place-of i) (inside (scale-part scale (end v))))))
    (define outline (append (edge cdr) (reverse (edge car))))
    (define steps (cons (list 'move (car (first outline)) (cdr (first outline))) (for/list ([p (in-list (rest outline))]) (list 'line (car p) (cdr p)))))
    (define color (plain (series-fill s)))
    (unless (or (eq? (series-fill s) 'none) (clear? color)) (fill-path! g color (path (append steps '((close)))) 0 0))
    (define l (series-line s))
    (when l
      (define round-it (line-steps (append steps (list (cons 'line (cdr (first steps))))) (* unit (max 0.5 (min 20 (vector-ref l 0))))))
      (when (pair? round-it) (fill-path! g (plain (vector-ref l 1)) (path round-it) 0 0)))))

;; The points of a series, each a place or #f.
(define (points-of its s r scale x-scale place-of at)
  (for/list ([v (in-vector r)] [i (in-naturals)])
    (define a (if (eq? (group-kind its) 'scatter)
                  (let ([x (and (< i (vector-length (series-xs s))) (vector-ref (series-xs s) i))]) (and x (scale-part x-scale x)))
                  (place-of i)))
    (define u (and v (scale-part scale (cdr v))))
    ;; far outside is as good as outside
    (and a u (at (max -9 (min 10 a)) (max -9 (min 10 u))))))

(define (paint-lines! g c its rows scale x-scale place-of at unit)
  (for ([s (in-list (group-series its))] [r (in-list rows)])
    (define points (points-of its s r scale x-scale place-of at))
    (define runs
      (if (eq? (chart-blanks c) 'span)
          (list (filter values points))
          (for/fold ([runs '()] [now '()] #:result (cons (reverse now) runs)) ([p (in-list points)]) (if p (values runs (cons p now)) (values (cons (reverse now) runs) '())))))
    (define l (series-line s))
    (when l
      (define wide (* unit (max 0.5 (min 20 (vector-ref l 0)))))
      (define dashes (case (vector-ref l 2) [(#f solid) '()] [(dot sysDot) '(1 2)] [else '(4 3)]))
      (for ([run (in-list runs)] #:when (and (pair? run) (pair? (cdr run))))
        (define steps (line-steps (through run (series-smooth? s)) wide #:dashes dashes))
        (when (pair? steps) (fill-path! g (plain (vector-ref l 1)) (path steps) 0 0))))
    (when (series-mark? s)
      (define steps (marker-steps (marker-shape (series-marker s)) (* unit 1/2 (marker-size (series-marker s)))))
      (define edge (let ([l (marker-edge (series-marker s))]) (and l (cons (plain (vector-ref l 1)) (path (line-steps steps (* unit (max 0.25 (min 20 (vector-ref l 0))))))))))
      (for ([p (in-list points)] [i (in-naturals)] #:when p)
        (define fill (hash-ref (series-parts s) i (series-mark-fill s)))
        (unless (eq? fill 'none) (fill-path! g (plain fill) (path steps) (car p) (cdr p)))
        (when edge (fill-path! g (car edge) (cdr edge) (car p) (cdr p)))))))
;; Round 0 0, r to each side.
(define (marker-steps shape r)
  (define (through-corners . corners) (append (list (cons 'move (car corners))) (map (lambda (c) (cons 'line c)) (cdr corners)) '((close))))
  (define -r (- r))
  (case shape
    [(square) (through-corners (list -r -r) (list r -r) (list r r) (list -r r))]
    [(diamond) (through-corners (list 0 -r) (list r 0) (list 0 r) (list -r 0))]
    [(triangle) (through-corners (list 0 -r) (list r r) (list -r r))]
    [else (slice 0 r 0 1)]))
;; Through the points: straight, or as a curve that goes on at each the way from the one before it to the one after it.
(define (through points smooth?)
  (define v (list->vector points))
  (define n (vector-length v))
  (define (point i) (vector-ref v (max 0 (min (sub1 n) i))))
  (cons (list 'move (car (point 0)) (cdr (point 0)))
        (for/list ([i (in-range 1 n)])
          (define-values (o p q r) (values (point (- i 2)) (point (sub1 i)) (point i) (point (add1 i))))
          (if smooth?
              (list 'curve (+ (car p) (/ (- (car q) (car o)) 6)) (+ (cdr p) (/ (- (cdr q) (cdr o)) 6)) (- (car q) (/ (- (car r) (car p)) 6)) (- (cdr q) (/ (- (cdr r) (cdr p)) 6)) (car q) (cdr q))
              (list 'line (car q) (cdr q))))))

;; The values that a chart writes at its points.
(define (paint-said! g c its rows scale x-scale count across place-of at pen-of)
  (define places (bar-places its count across))
  (define sideways? (group-sideways? its))
  (for ([s (in-list (group-series its))] [r (in-list rows)] [k (in-naturals)] #:when (and (pair? (series-said s)) (<= (vector-length r) most-labels)))
    (match-define (pen f ink line) (pen-of (series-said-look s)))
    (define own-ink (and (series-said-look s) (lettering-ink (series-said-look s))))
    (define area? (eq? (group-kind its) 'area))
    ;; in the middle of an area, and above a point
    (define points (if (eq? (group-kind its) 'bar) #f (points-of its s (if area? (for/vector ([v (in-vector r)]) (cons 0 (/ (+ (car v) (cdr v)) 2))) r) scale x-scale place-of at)))
    (for ([v (in-vector r)] [i (in-naturals)] #:when v)
      (define said (words-at c s i (or (and (< i (vector-length (series-values s))) (vector-ref (series-values s) i)) 0) #f))
      (define wide (width-of said f))
      (cond
        [(string=? said "") (void)]
        [points (define p (list-ref points i)) (when p (draw-label! g said (- (car p) (/ wide 2)) (- (cdr p) (* (if area? 1/2 1.3) line)) f (if (and area? (not own-ink)) (if (dark? (plain (series-fill s))) "#ffffff" "#000000") ink)))]
        [else
         (define-values (a0 a1) (places i k))
         (define middle (/ (+ a0 a1) 2))
         (define-values (u0 u1) (values (inside (scale-part scale (car v))) (inside (scale-part scale (cdr v)))))
         (define side (or (saying-side (series-said-how s)) (and (group-stacked its) 'middle)))
         (define in? (and side #t))
         ;; how far along the bar, where its words are in it: from its end or its base by half of what they take
         (define half (/ (if sideways? (+ wide (/ line 2)) line) 2))
         (define p
           (cond [(memq side '(#f middle)) (at middle (if in? (/ (+ u0 u1) 2) u1))]
                 [else
                  (define-values (near far) (values (at middle (if (eq? side 'end) u1 u0)) (at middle (if (eq? side 'end) u0 u1))))
                  (define (toward a b) (+ a (cond [(< a b) half] [(> a b) (- half)] [else 0])))
                  (if sideways? (cons (toward (car near) (car far)) (cdr near)) (cons (car near) (toward (cdr near) (cdr far))))]))
         (define up? (>= u1 u0))
         (define color (if (and in? (not own-ink)) (if (dark? (part-color s i)) "#ffffff" "#000000") ink))
         (cond [in? (draw-label! g said (- (car p) (/ wide 2)) (- (cdr p) (/ line 2)) f color)]
               [sideways? (draw-label! g said (if up? (+ (car p) (/ line 4)) (- (car p) wide (/ line 4))) (- (cdr p) (/ line 2)) f color)]
               [else (draw-label! g said (- (car p) (/ wide 2)) (if up? (- (cdr p) line) (cdr p)) f color)])]))))
